// Unit tests for post-ci-summary.js (no GitHub API calls).
//
// Run locally:  node --test .github/scripts/post-ci-summary.test.js
// Also run by workflow-security.yml when the script or this file changes.

const test = require('node:test');
const assert = require('node:assert/strict');

const { buildBody, describeTier, describeMatrix, TIER_DESC } = require('./post-ci-summary.js');

const MINIMAL = '[["ubuntu-latest", "manylinux", "x86_64"]]';
const PR = '[["ubuntu-latest", "manylinux", "x86_64"], ["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]';
const FULL = '[["ubuntu-latest", "manylinux", "x86_64"], ["macos-15-intel", "macosx", "x86_64"], ["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]';

function envFor(overrides) {
  return {
    FORTRAN_CHANGED: 'true',
    FORTRAN_FILES: '["src/suews/src/suews_phys_dailystate.f95"]',
    NEEDS_BUILD: 'true',
    TEST_TIER: 'standard',
    BUILDPLAT_JSON: PR,
    PYTHON_JSON: '["cp312"]',
    COMMIT_SHA: 'deadbeef',
    ...overrides,
  };
}

const ctx = { isDraft: false, owner: 'UMEP-dev', repo: 'SUEWS' };

test('every tier emitted by determine-matrix.sh has a description', () => {
  for (const tier of ['smoke', 'cfg', 'core', 'standard', 'physics-full', 'all']) {
    assert.ok(TIER_DESC[tier], `missing tier description for ${tier}`);
    assert.notEqual(describeTier(tier), tier, `tier ${tier} renders as the bare token`);
  }
});

test('physics-full renders with its description, not the bare token', () => {
  const body = buildBody(envFor({ TEST_TIER: 'physics-full' }), ctx);
  assert.match(body, /\| \*\*Test tier\*\* \| physics-full \(full physics tier incl\. slow; 0-physics:change \/ 0-numerics:change\) \|/);
  assert.match(body, /0-physics:change or 0-numerics:change label -> full physics tier/);
});

test('matrix descriptor follows buildplat, not the draft flag', () => {
  assert.equal(describeMatrix(JSON.parse(MINIMAL)), 'minimal (1 platform)');
  assert.equal(describeMatrix(JSON.parse(PR)), 'reduced (3 platforms)');
  assert.equal(describeMatrix(JSON.parse(FULL)), 'full (4 platforms)');
  assert.equal(describeMatrix([]), 'none (0 platforms)');

  // A ready python-only PR runs the minimal preset: the comment must say so.
  const ready = buildBody(envFor({ BUILDPLAT_JSON: MINIMAL, FORTRAN_CHANGED: 'false', PYTHON_CHANGED: 'true' }), ctx);
  assert.match(ready, /\| \*\*Matrix\*\* \| minimal \(1 platform\) \|/);
  assert.match(ready, /\| \*\*PR status\*\* \| Ready for review \|/);

  // A draft fortran PR runs the same three platforms as a ready one.
  const draft = buildBody(envFor({ TEST_TIER: 'core' }), { ...ctx, isDraft: true });
  assert.match(draft, /\| \*\*Matrix\*\* \| reduced \(3 platforms\) \|/);
  assert.match(draft, /\| \*\*PR status\*\* \| Draft \|/);
  assert.doesNotMatch(draft, /reduced matrix\)|standard matrix\)/);
});

test('ready physics-change fortran PR (the gh#1759 shape) renders its real plan', () => {
  const body = buildBody(envFor({ TEST_TIER: 'physics-full', TESTS_CHANGED: 'true' }), ctx);
  assert.match(body, /\| \*\*Matrix\*\* \| reduced \(3 platforms\) \|/);
  assert.match(body, /\| \*\*Platforms\*\* \| Linux x86_64, macOS ARM64, Windows x64 \|/);
  assert.match(body, /\| \*\*Python\*\* \| 3\.12 \|/);
  assert.match(body, /\| \*\*Test tier\*\* \| physics-full /);
  assert.match(body, /\| \*\*PR status\*\* \| Ready for review \|/);
  assert.match(body, /blob\/deadbeef\/\.github\/path-filters\.yml/);
});

test('no-build PRs skip the configuration table', () => {
  const body = buildBody(envFor({ NEEDS_BUILD: 'false', FORTRAN_CHANGED: 'false', FORTRAN_FILES: '[]', DOCS_CHANGED: 'true' }), ctx);
  assert.match(body, /No code build required/);
  assert.doesNotMatch(body, /\*\*Matrix\*\*/);
});

// ---- Posting the comment ----

const postSummary = require('./post-ci-summary.js');

function fakeGithub(comments, { usePaginate = false } = {}) {
  const updated = [];
  const created = [];
  const listComments = async ({ page, per_page: perPage }) => (
    { data: comments.slice((page - 1) * perPage, page * perPage) }
  );
  return {
    updated,
    created,
    rest: { issues: {
      listComments,
      updateComment: async (args) => { updated.push(args); },
      createComment: async (args) => { created.push(args); },
    } },
    ...(usePaginate ? { paginate: async () => comments } : {}),
  };
}

// The entry point reads the plan from the environment, as the workflow sets it.
async function postWith(github) {
  const saved = { ...process.env };
  Object.assign(process.env, envFor({}));
  try {
    await postSummary({
      github,
      context: { repo: { owner: 'UMEP-dev', repo: 'SUEWS' }, issue: { number: 7 }, payload: {} },
    });
  } finally {
    process.env = saved;
  }
}

test('the summary replaces its own earlier comment, on whichever page that is', async () => {
  const marked = 'text <!-- ci-build-plan -->';
  const comments = [
    { id: 1, user: { type: 'User', login: 'alice' }, body: marked },
    { id: 2, user: { type: 'Bot', login: 'other-app[bot]' }, body: marked },
    { id: 3, user: { type: 'Bot', login: 'github-actions[bot]' }, body: 'another comment of this bot' },
    ...Array.from({ length: 105 }, (_, i) => ({ id: 100 + i, user: { type: 'User', login: 'bob' }, body: `comment ${i}` })),
    { id: 999, user: { type: 'Bot', login: 'github-actions[bot]' }, body: marked },
  ];
  for (const usePaginate of [true, false]) {
    const github = fakeGithub(comments, { usePaginate });
    await postWith(github);
    assert.deepEqual(github.updated.map(c => c.comment_id), [999]);
    assert.equal(github.updated[0].body, buildBody(envFor({}), ctx));
    assert.deepEqual(github.created, []);
  }
});

test('the summary is a new comment when the pull request has none yet', async () => {
  const github = fakeGithub([{ id: 1, user: { type: 'User', login: 'alice' }, body: 'text <!-- ci-build-plan -->' }]);
  await postWith(github);
  assert.deepEqual(github.updated, []);
  assert.deepEqual(github.created.map(c => c.issue_number), [7]);
});

// ---- Dual-schema axis support (#2349 W1-3b) ----

const {
  SCHEMA_V2_LANES,
  resolveAxisSchema,
  laneStatusSection,
  withLaneStatusSection,
} = require('./post-ci-summary.js');

test('resolveAxisSchema defaults to 1, accepts 1/2, and fails closed on invalid values', () => {
  assert.equal(resolveAxisSchema({}), 1);
  assert.equal(resolveAxisSchema({ GATE_AXIS_SCHEMA: '' }), 1);
  assert.equal(resolveAxisSchema({ GATE_AXIS_SCHEMA: '1' }), 1);
  assert.equal(resolveAxisSchema({ GATE_AXIS_SCHEMA: '2' }), 2);

  for (const bad of ['0', '3', 'v2', 'true', ' 2', '2 ', 'invalid']) {
    assert.throws(
      () => resolveAxisSchema({ GATE_AXIS_SCHEMA: bad }),
      /Invalid GATE_AXIS_SCHEMA/,
      `expected schema ${JSON.stringify(bad)} to fail closed`,
    );
    assert.throws(
      () => buildBody(envFor({ GATE_AXIS_SCHEMA: bad }), ctx),
      /Invalid GATE_AXIS_SCHEMA/,
    );
  }
});

test('Schema 1 output matches pinned base rendering byte-for-byte across unset, empty, and explicit 1', () => {
  const pinnedBaseSchema1 = [
    '<!-- ci-build-plan -->',
    '## CI Build Plan',
    '',
    '### Changed Files',
    '',
    '**Fortran source** (1 file)\n- `src/suews/src/suews_phys_dailystate.f95`\n\n',
    '### Build Configuration',
    '',
    '| | Configuration |\n|---|---|\n| **Matrix** | reduced (3 platforms) |\n| **Platforms** | Linux x86_64, macOS ARM64, Windows x64 |\n| **Python** | 3.12 |\n| **Test tier** | standard (non-slow + core physics regressions) |\n| **PR status** | Ready for review |\n',
    '### Rationale',
    '',
    '- Fortran source changed -> multiplatform build required',
    '',
    '---',
    '<sub>Updated by CI on each push. See <a href="https://github.com/UMEP-dev/SUEWS/blob/deadbeef/.github/path-filters.yml">path-filters.yml</a> for category definitions.</sub>',
  ].join('\n');

  const unset = buildBody(envFor({}), ctx);
  const empty = buildBody(envFor({ GATE_AXIS_SCHEMA: '' }), ctx);
  const explicit1 = buildBody(envFor({ GATE_AXIS_SCHEMA: '1' }), ctx);
  assert.equal(unset, pinnedBaseSchema1);
  assert.equal(empty, pinnedBaseSchema1);
  assert.equal(explicit1, pinnedBaseSchema1);
  // Even if Schema 2 lane result env vars are present in Schema 1 mode, output stays untouched.
  const withUnusedV2Vars = buildBody(
    envFor({ GATE_AXIS_SCHEMA: '1', TOOLING_RESULT: 'success', UNIT_RESULT: 'success' }),
    ctx,
  );
  assert.equal(withUnusedV2Vars, pinnedBaseSchema1);
});

test('physics-core has an explicit tier description', () => {
  assert.ok(TIER_DESC['physics-core']);
  assert.notEqual(describeTier('physics-core'), 'physics-core');
  assert.match(describeTier('physics-core'), /exact sample-output witness/);
});

test('Schema 2 buildBody renders 4+1 axis configuration and physics-core rationale', () => {
  const pyPr = buildBody(
    envFor({
      GATE_AXIS_SCHEMA: '2',
      FORTRAN_CHANGED: 'false',
      FORTRAN_FILES: '[]',
      PYTHON_CHANGED: 'true',
      PYTHON_FILES: '["src/supy/_run.py"]',
      TEST_TIER: 'physics-core',
      BUILDPLAT_JSON: MINIMAL,
      PYTHON_JSON: '["cp312"]',
      SOURCE_LANES_JSON: '["tooling","unit"]',
      SOURCE_PYTHON_JSON: '["cp312"]',
      NATIVE_PYTHON_JSON: '["cp312"]',
      NATIVE_BUILDPLAT_JSON: MINIMAL,
      ABI3_SMOKE_PYTHON_JSON: '["cp315"]',
      ABI3_SMOKE_BUILDPLAT_JSON: MINIMAL,
      // determine-matrix never schedules os_compat on Linux.
      OS_COMPAT_BUILDPLAT_JSON: '[]',
      PHYSICS_FULL_TRIGGER: 'none',
    }),
    ctx,
  );
  assert.match(pyPr, /\| \*\*Axis schema\*\* \| 2 \(4\+1 multi-axis\) \|/);
  assert.match(pyPr, /\| \*\*Source lanes \(t=0\)\*\* \| tooling, unit \(Linux x86_64, 3\.12\) \|/);
  assert.match(pyPr, /\| \*\*Native lane\*\* \| 3\.12 on Linux x86_64 \|/);
  assert.match(pyPr, /\| \*\*abi3 smoke\*\* \| 3\.15 on Linux x86_64 \|/);
  assert.match(pyPr, /\| \*\*os_compat\*\* \| skipped \(none scheduled\) \|/);
  assert.match(pyPr, /\| \*\*Physics lane\*\* \| physics-core \(smoke \+ exact sample-output witness\) \|/);
  assert.match(pyPr, /No Fortran\/Rust\/build or physics-label trigger -> physics-core/);

  // Compiled change triggers full physics (physics-full, incl. slow) and multiplatform os_compat when full-matrix is active.
  const fortranPr = buildBody(
    envFor({
      GATE_AXIS_SCHEMA: '2',
      FORTRAN_CHANGED: 'true',
      TEST_TIER: 'physics-full',
      BUILDPLAT_JSON: PR,
      PYTHON_JSON: '["cp312"]',
      ABI3_SMOKE_PYTHON_JSON: '[]',
      ABI3_SMOKE_BUILDPLAT_JSON: '[]',
      OS_COMPAT_BUILDPLAT_JSON: '[["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]',
      PHYSICS_FULL_TRIGGER: 'compiled_or_build_change',
    }),
    ctx,
  );
  assert.match(fortranPr, /\| \*\*abi3 smoke\*\* \| skipped \(none scheduled\) \|/);
  assert.match(fortranPr, /\| \*\*os_compat\*\* \| macOS ARM64, Windows x64 \|/);
  assert.match(fortranPr, /\| \*\*Physics lane\*\* \| full physics incl\. slow \(trigger: compiled\\_or\\_build\\_change\) \|/);
  assert.match(fortranPr, /Fortran\/Rust\/build changed -> full physics tier \(incl\. slow\) triggered/);
  assert.doesNotMatch(fortranPr, /0-physics:change or 0-numerics:change label/);
});

test('Schema 2 lane status table renders canonical lanes, ASCII badges, and sanitises untrusted text', () => {
  assert.deepEqual(SCHEMA_V2_LANES, ['tooling', 'unit', 'native', 'physics', 'os_compat', 'abi3_smoke']);

  const body = buildBody(
    envFor({
      GATE_AXIS_SCHEMA: '2',
      TEST_TIER: 'physics-core',
      TOOLING_RESULT: 'success',
      UNIT_RESULT: 'success',
      NATIVE_RESULT: 'success',
      PHYSICS_RESULT: 'failure',
      OS_COMPAT_RESULT: 'skipped',
      ABI3_SMOKE_RESULT: 'cancelled',
    }),
    ctx,
  );
  assert.match(body, /<!-- schema2-lanes:start -->/);
  assert.match(body, /### Schema 2 Lane Statuses/);
  assert.match(body, /\| `tooling` \| \[OK\] success \|/);
  assert.match(body, /\| `unit` \| \[OK\] success \|/);
  assert.match(body, /\| `native` \| \[OK\] success \|/);
  assert.match(body, /\| `physics` \| \[X\] failure \|/);
  assert.match(body, /\| `os_compat` \| \[-\] skipped \|/);
  assert.match(body, /\| `abi3_smoke` \| \[X\] cancelled \|/);

  // Replacing or clearing statuses on a Schema 2 body produced by buildBody replaces in place
  // without leaving duplicate tables or stale failures behind.
  const updated = withLaneStatusSection(
    body,
    laneStatusSection({
      tooling: 'success',
      unit: 'success',
      native: 'success',
      physics: 'success',
      os_compat: 'success',
      abi3_smoke: 'success',
    }),
  );
  assert.equal((updated.match(/### Schema 2 Lane Statuses/g) || []).length, 1);
  assert.equal((updated.match(/<!-- schema2-lanes:start -->/g) || []).length, 1);
  assert.doesNotMatch(updated, /\[X\] failure/);
  assert.match(updated, /\| `physics` \| \[OK\] success \|/);

  const withoutStatuses = buildBody(envFor({ GATE_AXIS_SCHEMA: '2', TEST_TIER: 'physics-core' }), ctx);
  assert.equal(withLaneStatusSection(body, ''), withoutStatuses);
  assert.doesNotMatch(withLaneStatusSection(body, ''), /Schema 2 Lane Statuses/);

  // timed_out classifies as failure ([X]) even though sanitiseInlineText escapes underscores.
  const timedOut = laneStatusSection({ physics: 'timed_out' });
  assert.match(timedOut, /\| `physics` \| \[X\] timed\\_out \|/);

  // LANE_STATUSES_JSON works and sanitises untrusted values against HTML comment injection.
  const forged = laneStatusSection({
    tooling: 'success',
    unit: 'weird <!-- schema2-lanes:end --> [click](https://evil.test)',
  });
  assert.match(forged, /\| `tooling` \| \[OK\] success \|/);
  assert.match(forged, /\| `unit` \| \[\?\] /);
  assert.doesNotMatch(forged, /<!-- schema2-lanes:end -->/);
  assert.doesNotMatch(forged, /\[click\]\(https:\/\/evil\.test\)/);
  // Nor can a section end its own block early.
  const early = withLaneStatusSection(body, 'x <!-- schema2-lanes:end --> y');
  assert.equal(early.split('<!-- schema2-lanes:end -->').length, 2);

  // Unknown lanes or malformed JSON fail closed in Schema 2.
  assert.throws(
    () => buildBody(envFor({ GATE_AXIS_SCHEMA: '2', LANE_STATUSES_JSON: '{"bogus":"success"}' }), ctx),
    /Unknown Schema 2 lane/,
  );
  assert.throws(
    () => buildBody(envFor({ GATE_AXIS_SCHEMA: '2', LANE_STATUSES_JSON: 'not-json' }), ctx),
    /Invalid JSON in LANE_STATUSES_JSON/,
  );
  assert.throws(
    () => buildBody(envFor({ GATE_AXIS_SCHEMA: '2', SOURCE_LANES_JSON: '{}' }), ctx),
    /SOURCE_LANES_JSON must be a JSON array/,
  );

  // withLaneStatusSection is idempotent, sits above footer, and removes cleanly.
  const baseBody = buildBody(envFor({}), ctx);
  const withLanes = withLaneStatusSection(baseBody, forged);
  assert.ok(withLanes.includes('<!-- schema2-lanes:start -->'));
  assert.ok(withLanes.indexOf('<!-- schema2-lanes:end -->') < withLanes.lastIndexOf('\n---\n'));
  assert.equal(withLaneStatusSection(withLanes, forged), withLanes);
  assert.equal(withLaneStatusSection(withLanes, ''), baseBody);
});
