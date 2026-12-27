// Unit tests for post-ci-summary.js (no GitHub API calls).
//
// Run locally:  node --test .github/scripts/post-ci-summary.test.js
// Also run by workflow-security.yml when the script or this file changes.

const test = require('node:test');
const assert = require('node:assert/strict');
const fs = require('node:fs');
const path = require('node:path');

const { buildBody, describeTier, describeMatrix } = require('./post-ci-summary.js');

const MINIMAL = '[["ubuntu-latest", "manylinux", "x86_64"]]';
const PR = '[["ubuntu-latest", "manylinux", "x86_64"], ["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]';
const FULL = '[["ubuntu-latest", "manylinux", "x86_64"], ["macos-15-intel", "macosx", "x86_64"], ["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]';

// What the workflow passes for a Fortran pull request, which builds on Linux only.
function envFor(overrides) {
  return {
    FORTRAN_CHANGED: 'true',
    FORTRAN_FILES: '["src/suews/src/suews_phys_dailystate.f95"]',
    NEEDS_BUILD: 'true',
    TEST_TIER: 'physics-full',
    PHYSICS_FULL_TRIGGER: 'compiled_or_build_change',
    BUILDPLAT_JSON: MINIMAL,
    PYTHON_JSON: '["cp312"]',
    SOURCE_LANES_JSON: '["tooling","unit"]',
    SOURCE_PYTHON_JSON: '["cp312"]',
    NATIVE_BUILDPLAT_JSON: MINIMAL,
    NATIVE_PYTHON_JSON: '["cp312"]',
    ABI3_SMOKE_BUILDPLAT_JSON: MINIMAL,
    ABI3_SMOKE_PYTHON_JSON: '["cp315"]',
    OS_COMPAT_BUILDPLAT_JSON: '[]',
    COMMIT_SHA: 'deadbeef',
    ...overrides,
  };
}

const ctx = { isDraft: false, owner: 'UMEP-dev', repo: 'SUEWS' };

test('every tier that determine-matrix.sh gives a pull request has a description', () => {
  const script = fs.readFileSync(path.join(__dirname, 'determine-matrix.sh'), 'utf8');
  const tiers = new Set([...script.matchAll(/^ +TIER=(\S+)$/gm)].map(m => m[1]));
  assert.deepEqual([...tiers].sort(), ['physics-core', 'physics-full']);
  for (const tier of tiers) assert.notEqual(describeTier(tier), tier);
});

test('the comment for a Fortran pull request', () => {
  assert.equal(buildBody(envFor({}), ctx), [
    '<!-- ci-build-plan -->',
    '## CI Build Plan',
    '',
    '### Changed Files',
    '',
    '**Fortran source** (1 file)',
    '- `src/suews/src/suews_phys_dailystate.f95`',
    '',
    '',
    '### Build Configuration',
    '',
    '| | Configuration |',
    '|---|---|',
    '| **Matrix** | minimal (1 platform) |',
    '| **Platforms** | Linux x86_64 |',
    '| **Python** | 3.12 |',
    '| **Test tier** | physics-full (full physics tier incl. slow; 0-physics:change / 0-numerics:change) |',
    '| **PR status** | Ready for review |',
    '| **Source lanes (t=0)** | tooling, unit (Linux x86_64, 3.12) |',
    '| **Native lane** | 3.12 on Linux x86_64 |',
    '| **abi3 smoke** | 3.15 on Linux x86_64 |',
    '| **os_compat** | skipped (none scheduled) |',
    '| **Physics lane** | full physics incl. slow (trigger: compiled_or_build_change) |',
    '',
    '### Rationale',
    '',
    '- Fortran source changed -> build and tests',
    '- Fortran/Rust/build changed -> full physics tier (incl. slow) triggered',
    '',
    '---',
    '<sub>Updated by CI on each push. See <a href="https://github.com/UMEP-dev/SUEWS/blob/deadbeef/.github/path-filters.yml">path-filters.yml</a> for category definitions.</sub>',
  ].join('\n'));
});

test('a draft Python pull request runs physics-core', () => {
  const body = buildBody(envFor({
    FORTRAN_CHANGED: 'false',
    FORTRAN_FILES: '[]',
    PYTHON_CHANGED: 'true',
    PYTHON_FILES: JSON.stringify(Array.from({ length: 17 }, (_, i) => `src/supy/m${i}.py`)),
    TEST_TIER: 'physics-core',
    PHYSICS_FULL_TRIGGER: 'none',
  }), { ...ctx, isDraft: true });
  assert.match(body, /\*\*Python source\*\* \(17 files\)\n(- `src\/supy\/m\d+\.py`\n){15}- _\.\.\.and 2 more_\n/);
  assert.match(body, /\| \*\*Test tier\*\* \| physics-core \(smoke \+ exact sample-output witness; full tooling\/unit\/native\) \|/);
  assert.match(body, /\| \*\*PR status\*\* \| Draft \|/);
  assert.match(body, /\| \*\*Physics lane\*\* \| physics-core \(smoke \+ exact sample-output witness\) \|/);
  assert.match(body, /- Python source changed -> build and tests\n- No Fortran\/Rust\/build or physics-label trigger -> physics-core/);
});

test('a physics label and the full-matrix label show in the plan', () => {
  const body = buildBody(envFor({
    PHYSICS_FULL_TRIGGER: 'classification_label',
    BUILDPLAT_JSON: PR,
    NATIVE_BUILDPLAT_JSON: PR,
    ABI3_SMOKE_BUILDPLAT_JSON: '[]',
    ABI3_SMOKE_PYTHON_JSON: '[]',
    OS_COMPAT_BUILDPLAT_JSON: '[["macos-15", "macosx", "arm64"], ["windows-2025", "win", "AMD64"]]',
  }), ctx);
  assert.match(body, /\| \*\*Matrix\*\* \| reduced \(3 platforms\) \|/);
  assert.match(body, /\| \*\*Native lane\*\* \| 3\.12 on Linux x86_64, macOS ARM64, Windows x64 \|/);
  assert.match(body, /\| \*\*abi3 smoke\*\* \| skipped \(none scheduled\) \|/);
  assert.match(body, /\| \*\*os_compat\*\* \| macOS ARM64, Windows x64 \|/);
  assert.match(body, /- 0-physics:change or 0-numerics:change label -> full physics tier/);
});

test('matrix descriptor follows buildplat', () => {
  assert.equal(describeMatrix(JSON.parse(MINIMAL)), 'minimal (1 platform)');
  assert.equal(describeMatrix(JSON.parse(PR)), 'reduced (3 platforms)');
  assert.equal(describeMatrix(JSON.parse(FULL)), 'full (4 platforms)');
  assert.equal(describeMatrix([]), 'none (0 platforms)');
});

test('no-build PRs skip the configuration table', () => {
  const body = buildBody(envFor({ NEEDS_BUILD: 'false', FORTRAN_CHANGED: 'false', FORTRAN_FILES: '[]', DOCS_CHANGED: 'true' }), ctx);
  assert.match(body, /No code build required.*The tooling tests run all the same/);
  assert.match(body, /### Rationale\n\n- No build-triggering changes detected -> builds skipped; only the tooling tests and the audits run\n/);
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
