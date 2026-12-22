// Post or update a CI build plan summary comment on pull requests.
//
// Called from build-publish_to_pypi.yml via actions/github-script with script-path.
// Expects detect-changes and determine_matrix outputs passed via environment variables.
//
// Environment variables (all set by the workflow step):
//   FORTRAN_CHANGED, RUST_CHANGED, PYTHON_CHANGED, UTIL_CHANGED, BUILD_CHANGED,
//   CI_CHANGED, TESTS_CHANGED, DOCS_CHANGED, SITE_CHANGED
//   FORTRAN_FILES, RUST_FILES, PYTHON_FILES, UTIL_FILES, BUILD_FILES,
//   CI_FILES, TESTS_FILES, DOCS_FILES, SITE_FILES, PYPROJECT_FILES
//   NEEDS_BUILD, TEST_TIER
//   BUILDPLAT_JSON, PYTHON_JSON
//   COMMIT_SHA
//
// The "Build Configuration" table is derived from the determine_matrix job's
// outputs (TEST_TIER, BUILDPLAT_JSON, PYTHON_JSON) so the comment always
// describes the matrix that actually runs. The draft/ready flag from the event
// payload is shown for context only; it does not drive the matrix description.
//
// Testable pieces (describeTier, describeMatrix, buildBody) are attached to the
// exported function; see post-ci-summary.test.js
// (run: node --test .github/scripts/post-ci-summary.test.js).

// Keep in sync with the test_tier values emitted by determine-matrix.sh and
// the tier -> pytest expression map in build-wheels-reusable.yml / ci_tiers.py.
const TIER_DESC = {
  'smoke': 'smoke (critical tests only)',
  'cfg': 'cfg (configuration + smoke)',
  'core': 'core (physics + smoke)',
  'physics-core': 'physics-core (smoke + exact sample-output witness; full tooling/unit/native)',
  'standard': 'standard (non-slow + core physics regressions)',
  'physics-full': 'physics-full (full physics tier incl. slow; 0-physics:change / 0-numerics:change)',
  'all': 'all (full suite)',
};

const SCHEMA_V2_LANES = Object.freeze([
  'tooling',
  'unit',
  'native',
  'physics',
  'os_compat',
  'abi3_smoke',
]);

const SCHEMA_V2_LANE_ENV = Object.freeze([
  ['tooling', 'TOOLING_RESULT'],
  ['unit', 'UNIT_RESULT'],
  ['native', 'NATIVE_RESULT'],
  ['physics', 'PHYSICS_RESULT'],
  ['os_compat', 'OS_COMPAT_RESULT'],
  ['abi3_smoke', 'ABI3_SMOKE_RESULT'],
]);

const SCHEMA_V2_LANE_SET = new Set(SCHEMA_V2_LANES);

// Resolve GATE_AXIS_SCHEMA fail-closed: unset/empty/'1' -> 1, '2' -> 2, else throw.
function resolveAxisSchema(env) {
  const raw = env && env.GATE_AXIS_SCHEMA;
  if (raw === undefined || raw === null || raw === '') return 1;
  if (raw === '1' || raw === 1) return 1;
  if (raw === '2' || raw === 2) return 2;
  throw new Error(`Invalid GATE_AXIS_SCHEMA=${JSON.stringify(raw)} (expected '1' or '2')`);
}

function parseJsonEnv(env, key, fallback) {
  const raw = env && env[key];
  if (raw === undefined || raw === null || raw === '') return fallback;
  try {
    return JSON.parse(raw);
  } catch (err) {
    throw new Error(`Invalid JSON in ${key}: ${err.message}`);
  }
}

function formatPythonList(pythons) {
  return pythons.map(v => String(v).replace(/^cp3/, '3.')).join(', ');
}

function collectSchema2LaneStatuses(env) {
  const collected = {};
  let hasAny = false;
  if (env && env.LANE_STATUSES_JSON !== undefined && env.LANE_STATUSES_JSON !== null && env.LANE_STATUSES_JSON !== '') {
    const parsed = parseJsonEnv(env, 'LANE_STATUSES_JSON', null);
    if (!parsed || typeof parsed !== 'object' || Array.isArray(parsed)) {
      throw new Error('LANE_STATUSES_JSON must be a JSON object mapping lane names to statuses');
    }
    for (const [lane, status] of Object.entries(parsed)) {
      if (!SCHEMA_V2_LANE_SET.has(lane)) {
        throw new Error(`Unknown Schema 2 lane in LANE_STATUSES_JSON: ${JSON.stringify(lane)}`);
      }
      if (typeof status !== 'string') {
        throw new Error(`Schema 2 lane status for ${lane} must be a string`);
      }
      collected[lane] = status;
      hasAny = true;
    }
  }
  for (const [lane, envKey] of SCHEMA_V2_LANE_ENV) {
    const val = env && env[envKey];
    if (val !== undefined && val !== null && val !== '') {
      collected[lane] = String(val);
      hasAny = true;
    }
  }
  return hasAny ? collected : null;
}

function formatLaneStatusBadge(status) {
  const raw = String(status).trim();
  const display = sanitiseInlineText(raw);
  if (raw === 'success') return '[OK] success';
  if (raw === 'skipped') return '[-] skipped';
  if (raw === 'failure' || raw === 'cancelled' || raw === 'timed_out') {
    return `[X] ${display}`;
  }
  return `[?] ${display || 'unknown'}`;
}

function laneStatusSection(statuses) {
  if (!statuses || typeof statuses !== 'object' || Array.isArray(statuses)) return '';
  const rows = [];
  for (const lane of SCHEMA_V2_LANES) {
    if (!Object.prototype.hasOwnProperty.call(statuses, lane)) continue;
    const raw = statuses[lane];
    if (raw === undefined || raw === null || raw === '') continue;
    rows.push(`| \`${lane}\` | ${formatLaneStatusBadge(raw)} |`);
  }
  if (rows.length === 0) return '';
  return [
    '### Schema 2 Lane Statuses',
    '',
    '| Lane | Status |',
    '|---|---|',
    ...rows,
  ].join('\n');
}

function describeSchema2PhysicsLane(testTier, trigger) {
  if (testTier === 'physics-core') {
    return 'physics-core (smoke + exact sample-output witness)';
  }
  if (testTier === 'physics-full') {
    return trigger && trigger !== 'none'
      ? `full physics incl. slow (trigger: ${sanitiseInlineText(trigger)})`
      : 'full physics incl. slow';
  }
  if (testTier === 'standard') {
    return 'standard physics (non-slow + core regressions)';
  }
  if (testTier === 'all') {
    return 'full physics (all)';
  }
  return describeTier(testTier);
}

const PLATFORM_NAMES = { 'manylinux': 'Linux', 'macosx': 'macOS', 'win': 'Windows' };
const ARCH_NAMES = { 'x86_64': 'x86_64', 'arm64': 'ARM64', 'AMD64': 'x64' };

function describeTier(testTier) {
  return TIER_DESC[testTier] || testTier;
}

// Classify the buildplat matrix by its content, mirroring the presets in
// determine-matrix.sh: MINIMAL (Linux only), PR (Linux + macOS ARM + Windows)
// and FULL (PR plus macOS Intel). Custom dispatch matrices fall through to the
// same three buckets by shape.
function describeMatrix(buildplat) {
  const n = buildplat.length;
  const hasMacIntel = buildplat.some(p => p[1] === 'macosx' && p[2] === 'x86_64');
  let preset;
  if (n === 0) {
    preset = 'none';
  } else if (n === 1) {
    preset = 'minimal';
  } else if (hasMacIntel) {
    preset = 'full';
  } else {
    preset = 'reduced';
  }
  return `${preset} (${n} platform${n !== 1 ? 's' : ''})`;
}

function platformLabels(buildplat) {
  return buildplat.map(p => {
    const os = PLATFORM_NAMES[p[1]] || p[1];
    const arch = ARCH_NAMES[p[2]] || p[2];
    return `${os} ${arch}`;
  });
}

// Pure composition of the comment body from the workflow-provided environment.
function buildBody(env, { isDraft, owner, repo }) {
  const axisSchema = resolveAxisSchema(env);

  // Collect category flags and file lists
  const categories = [
    { name: 'fortran',   label: 'Fortran source',  changed: env.FORTRAN_CHANGED,  files: JSON.parse(env.FORTRAN_FILES   || '[]') },
    { name: 'rust',      label: 'Rust bridge',     changed: env.RUST_CHANGED,     files: JSON.parse(env.RUST_FILES      || '[]') },
    { name: 'python',    label: 'Python source',   changed: env.PYTHON_CHANGED,   files: JSON.parse(env.PYTHON_FILES    || '[]') },
    { name: 'util',      label: 'Utility modules', changed: env.UTIL_CHANGED,     files: JSON.parse(env.UTIL_FILES      || '[]') },
    { name: 'build',     label: 'Build system',    changed: env.BUILD_CHANGED,    files: JSON.parse(env.BUILD_FILES     || '[]') },
    { name: 'ci',        label: 'CI/workflows',    changed: env.CI_CHANGED,       files: JSON.parse(env.CI_FILES        || '[]') },
    { name: 'tests',     label: 'Tests',           changed: env.TESTS_CHANGED,    files: JSON.parse(env.TESTS_FILES     || '[]') },
    { name: 'docs',      label: 'Documentation',   changed: env.DOCS_CHANGED,     files: JSON.parse(env.DOCS_FILES      || '[]') },
    { name: 'site',      label: 'Static site',     changed: env.SITE_CHANGED,     files: JSON.parse(env.SITE_FILES      || '[]') },
    // pyproject has no _CHANGED flag; detect-changes classifies it by content into build/python
    { name: 'pyproject', label: 'pyproject.toml',  changed: 'false',              files: JSON.parse(env.PYPROJECT_FILES  || '[]') },
  ];

  // Build the "Changed Files" section
  const changedCategories = categories.filter(c => c.changed === 'true' || c.files.length > 0);

  let filesSection = '';
  if (changedCategories.length === 0) {
    filesSection = '_No code changes detected (docs/site only or no matching paths)._\n';
  } else {
    for (const cat of changedCategories) {
      const count = cat.files.length;
      filesSection += `**${cat.label}** (${count} file${count !== 1 ? 's' : ''})\n`;
      const shown = cat.files.slice(0, 15);
      for (const f of shown) {
        filesSection += `- \`${f}\`\n`;
      }
      if (cat.files.length > 15) {
        filesSection += `- _...and ${cat.files.length - 15} more_\n`;
      }
      filesSection += '\n';
    }
  }

  // Build the "Build Configuration" section from the determine_matrix outputs
  const needsBuild = env.NEEDS_BUILD === 'true';
  const testTier = env.TEST_TIER;
  const buildplat = JSON.parse(env.BUILDPLAT_JSON || '[]');
  const platforms = platformLabels(buildplat);

  const pythonVersions = JSON.parse(env.PYTHON_JSON || '[]');
  const pyDisplay = pythonVersions.map(v => v.replace('cp3', '3.')).join(', ');

  let configSection = '';
  if (!needsBuild) {
    configSection = '**No code build required** -- changes are docs/site/non-code only.\n';
  } else {
    configSection += `| | Configuration |\n`;
    configSection += `|---|---|\n`;
    configSection += `| **Matrix** | ${describeMatrix(buildplat)} |\n`;
    configSection += `| **Platforms** | ${platforms.join(', ')} |\n`;
    configSection += `| **Python** | ${pyDisplay} |\n`;
    configSection += `| **Test tier** | ${describeTier(testTier)} |\n`;
    configSection += `| **PR status** | ${isDraft ? 'Draft' : 'Ready for review'} |\n`;
    if (axisSchema === 2) {
      const sourceLanes = parseJsonEnv(env, 'SOURCE_LANES_JSON', ['tooling', 'unit']);
      if (!Array.isArray(sourceLanes)) {
        throw new Error('SOURCE_LANES_JSON must be a JSON array');
      }
      const sourcePythons = parseJsonEnv(env, 'SOURCE_PYTHON_JSON', pythonVersions);
      if (!Array.isArray(sourcePythons)) {
        throw new Error('SOURCE_PYTHON_JSON must be a JSON array');
      }
      const nativePythons = parseJsonEnv(env, 'NATIVE_PYTHON_JSON', pythonVersions);
      if (!Array.isArray(nativePythons)) {
        throw new Error('NATIVE_PYTHON_JSON must be a JSON array');
      }
      const nativeBuildplat = parseJsonEnv(env, 'NATIVE_BUILDPLAT_JSON', buildplat);
      if (!Array.isArray(nativeBuildplat)) {
        throw new Error('NATIVE_BUILDPLAT_JSON must be a JSON array');
      }
      const abi3SmokePythons = parseJsonEnv(env, 'ABI3_SMOKE_PYTHON_JSON', null);
      if (abi3SmokePythons !== null && !Array.isArray(abi3SmokePythons)) {
        throw new Error('ABI3_SMOKE_PYTHON_JSON must be a JSON array');
      }
      const abi3SmokeBuildplat = parseJsonEnv(env, 'ABI3_SMOKE_BUILDPLAT_JSON', buildplat);
      if (!Array.isArray(abi3SmokeBuildplat)) {
        throw new Error('ABI3_SMOKE_BUILDPLAT_JSON must be a JSON array');
      }
      const osCompatBuildplat = parseJsonEnv(env, 'OS_COMPAT_BUILDPLAT_JSON', buildplat);
      if (!Array.isArray(osCompatBuildplat)) {
        throw new Error('OS_COMPAT_BUILDPLAT_JSON must be a JSON array');
      }

      const sourceDisplay = sourceLanes.map(l => sanitiseInlineText(l)).join(', ');
      const sourcePyDisplay = formatPythonList(sourcePythons);
      const nativePyDisplay = formatPythonList(nativePythons);
      const nativePlatDisplay = platformLabels(nativeBuildplat).join(', ');
      const osCompatPlatDisplay = platformLabels(osCompatBuildplat).join(', ');

      let abi3Display;
      if (abi3SmokePythons === null) {
        abi3Display = 'not specified';
      } else if (abi3SmokePythons.length === 0 || abi3SmokeBuildplat.length === 0) {
        abi3Display = 'skipped (none scheduled)';
      } else {
        abi3Display = `${formatPythonList(abi3SmokePythons)} on ${platformLabels(abi3SmokeBuildplat).join(', ')}`;
      }

      configSection += `| **Axis schema** | 2 (4+1 multi-axis) |\n`;
      configSection += `| **Source lanes (t=0)** | ${sourceDisplay} (Linux x86_64${sourcePyDisplay ? `, ${sourcePyDisplay}` : ''}) |\n`;
      configSection += `| **Native lane** | ${nativePyDisplay} on ${nativePlatDisplay} |\n`;
      configSection += `| **abi3 smoke** | ${abi3Display} |\n`;
      configSection += `| **os_compat** | ${osCompatPlatDisplay || 'skipped (none scheduled)'} |\n`;
      configSection += `| **Physics lane** | ${describeSchema2PhysicsLane(testTier, env.PHYSICS_FULL_TRIGGER)} |\n`;
    }
  }

  let laneStatusBlock = '';
  if (axisSchema === 2) {
    const statuses = collectSchema2LaneStatuses(env);
    if (statuses) {
      laneStatusBlock = laneStatusSection(statuses);
    }
  }

  // Build rationale
  const fortranChanged = env.FORTRAN_CHANGED === 'true';
  const rustChanged = env.RUST_CHANGED === 'true';
  const buildChanged = env.BUILD_CHANGED === 'true';
  const pythonChanged = env.PYTHON_CHANGED === 'true';
  const utilChanged = env.UTIL_CHANGED === 'true';
  const ciChanged = env.CI_CHANGED === 'true';
  const testsChanged = env.TESTS_CHANGED === 'true';

  let rationale = [];
  if (fortranChanged) rationale.push('Fortran source changed -> multiplatform build required');
  if (rustChanged) rationale.push('Rust bridge changed -> multiplatform build required');
  if (buildChanged) rationale.push('Build system changed -> multiplatform build required');
  if (pythonChanged) rationale.push('Python source changed -> single-platform build');
  if (utilChanged) rationale.push('Utility modules changed -> single-platform build');
  if (ciChanged) rationale.push('CI/workflow files changed -> validation build');
  if (testsChanged) rationale.push('Test files changed -> validation build');
  if (axisSchema === 2 && needsBuild && testTier === 'physics-core') {
    rationale.push('No Fortran/Rust/build or physics-label trigger -> physics-core (smoke + exact sample-output witness); full tooling/unit/native');
  } else if (axisSchema === 2 && needsBuild && testTier === 'physics-full') {
    const trigger = env.PHYSICS_FULL_TRIGGER;
    if (trigger === 'compiled_or_build_change' || (!trigger && (fortranChanged || rustChanged || buildChanged) && env.PHYSICS_CHANGE !== 'true')) {
      rationale.push('Fortran/Rust/build changed -> full physics tier (incl. slow) triggered');
    } else if (trigger === 'merge_group') {
      rationale.push('Merge queue -> full physics tier (incl. slow) triggered');
    } else {
      rationale.push('0-physics:change or 0-numerics:change label -> full physics tier (incl. slow) required before merge');
    }
  } else if (testTier === 'physics-full') {
    rationale.push('0-physics:change or 0-numerics:change label -> full physics tier (incl. slow) required before merge');
  }
  if (!needsBuild) rationale.push('No build-triggering changes detected -> builds skipped');

  const rationaleSection = rationale.map(r => `- ${r}`).join('\n');

  // Compose the comment
  const marker = '<!-- ci-build-plan -->';
  const baseBody = [
    marker,
    '## CI Build Plan',
    '',
    '### Changed Files',
    '',
    filesSection,
    '### Build Configuration',
    '',
    configSection,
    '### Rationale',
    '',
    rationaleSection,
    '',
    '---',
    `<sub>Updated by CI on each push. See <a href="https://github.com/${owner}/${repo}/blob/${env.COMMIT_SHA}/.github/path-filters.yml">path-filters.yml</a> for category definitions.</sub>`,
  ].join('\n');

  if (laneStatusBlock) {
    return withLaneStatusSection(baseBody, laneStatusBlock);
  }
  return baseBody;
}

const MARKER = '<!-- ci-build-plan -->';
const SUMMARY_BOT_LOGIN = 'github-actions[bot]';
const LANE_START = '<!-- schema2-lanes:start -->';
const LANE_END = '<!-- schema2-lanes:end -->';
const LANE_BLOCK = new RegExp(`\\n*${LANE_START}[\\s\\S]*?${LANE_END}\\n*`);

// Neutralise HTML comment delimiters so untrusted data can never forge or
// terminate the sticky comment's marker blocks.
function neutraliseHtmlComments(text) {
  let out = String(text);
  let prev;
  do {
    prev = out;
    out = out.replace(/<!--/g, '&lt;!--').replace(/-->/g, '--&gt;');
  } while (out !== prev);
  return out;
}

// Sanitise untrusted inline text before placing it in Markdown prose.
function sanitiseInlineText(text) {
  const printable = String(text)
    .replace(/[^\x20-\x7e]+/g, ' ')
    .replace(/\s+/g, ' ')
    .trim();
  return neutraliseHtmlComments(printable)
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/([\\`*_[\]~|])/g, '\\$1');
}

function isSummaryBotComment(comment) {
  return Boolean(
    comment &&
    comment.user &&
    comment.user.type === 'Bot' &&
    comment.user.login === SUMMARY_BOT_LOGIN &&
    typeof comment.body === 'string' &&
    comment.body.includes(MARKER)
  );
}

async function findSummaryComment(github, context) {
  const params = {
    owner: context.repo.owner,
    repo: context.repo.repo,
    issue_number: context.issue.number,
    per_page: 100,
  };
  if (typeof github.paginate === 'function') {
    const comments = await github.paginate(github.rest.issues.listComments, params);
    return comments.find(isSummaryBotComment);
  }
  for (let page = 1; page <= 100; page += 1) {
    const { data: comments } = await github.rest.issues.listComments({
      ...params,
      page,
    });
    const match = comments.find(isSummaryBotComment);
    if (match) return match;
    if (comments.length < params.per_page) return undefined;
  }
  return undefined;
}

// Replace (or drop, for an empty section) the Schema 2 lane-status block in a
// summary comment body, placing it just above the footer rule. Idempotent.
function withLaneStatusSection(body, section) {
  const base = body.replace(LANE_BLOCK, '\n\n');
  if (!section) return base;
  const safeSection = neutraliseHtmlComments(section);
  const block = `${LANE_START}\n${safeSection}\n${LANE_END}`;
  const footer = base.lastIndexOf('\n---\n');
  if (footer === -1) return `${base.trimEnd()}\n\n${block}\n`;
  return `${base.slice(0, footer).trimEnd()}\n\n${block}\n${base.slice(footer)}`;
}

module.exports = async ({ github, context }) => {
  const env = process.env;
  const prNumber = context.issue.number;
  const isDraft = context.payload.pull_request?.draft || false;

  const body = buildBody(env, {
    isDraft,
    owner: context.repo.owner,
    repo: context.repo.repo,
  });

  // Post or update sticky comment
  const existing = await findSummaryComment(github, context);

  if (existing) {
    await github.rest.issues.updateComment({
      owner: context.repo.owner,
      repo: context.repo.repo,
      comment_id: existing.id,
      body: body
    });
  } else {
    await github.rest.issues.createComment({
      owner: context.repo.owner,
      repo: context.repo.repo,
      issue_number: prNumber,
      body: body
    });
  }
};

module.exports.buildBody = buildBody;
module.exports.describeTier = describeTier;
module.exports.describeMatrix = describeMatrix;
module.exports.TIER_DESC = TIER_DESC;
module.exports.SCHEMA_V2_LANES = SCHEMA_V2_LANES;
module.exports.resolveAxisSchema = resolveAxisSchema;
module.exports.laneStatusSection = laneStatusSection;
module.exports.withLaneStatusSection = withLaneStatusSection;
