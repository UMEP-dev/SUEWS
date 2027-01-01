# CI Gate Diagnosis and Remedies

How to turn a red or pending check on a SUEWS PR into a named, actionable remedy
inside the review, instead of leaving the author to work it out.

**Origin**: gh#1642. An audit-pr pass produced good findings, the author addressed
every one of them, and the PR still sat blocked because the review never said what
the remaining red check (`Require schema version bump`) meant or how to clear it.
The author had to stop and ask a maintainer. The remedy was a bypass label, not a
code defect -- exactly the class of blocker a review is meant to name. A review that
audits the diff but ignores the checks hands back a PR that still cannot move.

---

## Step 1 -- read the checks before drafting

```bash
# All checks with their state, bucket, and originating workflow
gh pr checks {pr} --repo UMEP-dev/SUEWS --json name,state,bucket,workflow,link

# Which contexts the branch ruleset actually requires (do not assume; ask)
gh api repos/UMEP-dev/SUEWS/rulesets \
  --jq '.[] | select(.target=="branch") | .id'
gh api repos/UMEP-dev/SUEWS/rulesets/{id} \
  --jq '.rules[] | select(.type=="required_status_checks")
        | .parameters.required_status_checks[].context'

# Failure detail for a specific red check (job id is the tail of the check link)
gh run view --repo UMEP-dev/SUEWS --job {job-id} --log-failed
```

Read the failure output. Most SUEWS lint gates end with their own remediation
paragraph (`scripts/lint/check_schema_version_bump.py` and
`check_knowledge_pack_freshness.py` both name the bypass label and the fix). Where
the log supplies one, quote the operative sentence into the finding rather than
paraphrasing from memory. Some failure paths print only the cause -- there, derive
the remedy from the catalogue below, or say plainly that it needs a maintainer.

Also read the `<!-- ci-build-plan -->` bot comment and any other CI bot comments
on the PR. `<!-- ci-build-plan -->` states which platforms, Python versions, and
test tier this PR's paths selected, which explains why a check some other PR ran
is absent here; check against `.claude/rules/review-convergence.md`
("Pre-enqueue CI coverage and advisory audit") whether any target platform the
PR claims to fix was skipped, and list any non-gating advisory findings
explicitly rather than dropping them silently.

## Step 2 -- required is not the same as blocking

`gh pr checks` renders every check identically; the ruleset decides which ones
actually gate the merge, and project convention adds more:

- **Ruleset-required** -- listed under `required_status_checks` above. A red one
  blocks the merge unconditionally.
- **Convention-blocking** -- the audit-gate family: schema version, knowledge pack,
  encoding, clippy, Rust/Python alias parity, SHA-pinned actions, dependency
  intake. Some of these carry a `0-ci:*` bypass label and some have no escape at
  all. None appear in the ruleset, but the project does not merge over them. Treat
  a red one as blocking and say so.
- **Informational** -- summary/observability jobs, `skipping` entries for release
  paths, and anything `continue-on-error`. Note, do not block.

`.agents/skills/triage-pr/references/rubric.md` -> "Part C" is the canonical
green / near-green / red definition, and it keys on ruleset-required checks alone.
audit-pr's `CI gate` field applies Part C with **one named amendment**: a red
convention-blocking check counts as `red` here, where Part C alone would read it as
near-green because it is not ruleset-required.

The amendment is deliberate, because the two stages answer different questions.
Part C asks "may this PR advance towards the queue"; audit-pr asks "can this PR
merge as it stands". gh#1642 is exactly the case that separates them -- at the time
of writing the branch ruleset requires a single context (`PR build validation`), so
the schema gate is not required and Part C alone would have waved that PR through
while it sat unmergeable. Apply Part C unamended for everything else; do not
restate it.

## Step 3 -- classify each non-green check by who can clear it

This classification is the actionable part of the finding. Name it explicitly.

A remedy may be **compound**, and often is. On gh#1642 neither step alone cleared
the gate: a maintainer applied `0-ci:schema-audit-ok` (which fired no run at all;
that workflow has listened to labels only since gh#2126), and the author then
pushed a commit to regenerate the event payload. Write such a remedy as an
ordered pair with the actor named at each step (`maintainer-gated ->
re-trigger`), not as whichever half you noticed first.

- **Author-fixable** -- the check is right and the diff is wrong or incomplete.
  Remedy: a specific edit, in this PR. Example: a public field was renamed, so bump
  `CURRENT_SCHEMA_VERSION`, add the `SCHEMA_VERSIONS` entry, register the
  `_HANDLERS` migration, and touch the two schema doc pages.
- **Maintainer-gated** -- the check is a false positive for this diff and the
  documented escape is a bypass label. Remedy: state why the gate's rule exempts
  the diff, and *ask a maintainer* to apply the label.
  Never apply it yourself as the reviewer (see "Never do these" below).
- **Re-trigger mechanics** -- the code and labels are already correct and the run is
  stale. Remedy: the specific re-trigger that works for that gate (see the payload
  race below). "Re-run the job" is often the one thing that does not work.
- **Infrastructure or flake** -- runner timeout, network failure, upstream outage.
  Remedy: name it as unrelated to the diff so it is not mistaken for a code defect,
  and escalate if it recurs. There is no acknowledged flaky-check list for this
  repository; do not invent one.

## Step 4 -- severity and the draft

Fold CI findings into the same severity vocabulary as the rest of the review:

- Red ruleset-required or convention-blocking check -> `[blocking]`.
- A green gate whose bypass label was applied for a reason the diff does not
  support -> `[major]`. The label is doing work the diff has not earned.
- Red informational check -> `[minor]`, or a note. Do not use `[major]`:
  `fix-issue` step 5 treats blocking/major as must-fix-before-ready, so a `[major]`
  on a check that does not gate the merge would block the PR on nothing. Note that
  the `continue-on-error` subset of this class (zizmor in `workflow-security.yml`,
  the advisory pip-audit step) reports green regardless, so it never surfaces at
  all; the observability jobs (`Post CI summary comment`, `CI observability
  summary`) carry no such guard and can genuinely go red.
- Pending required checks at review time -> note in the summary, not a finding.
- Skipped target platform that the PR claims to fix, or an unresolved CI bot
  advisory -> surface explicitly as a named gap/disposition per
  `.claude/rules/review-convergence.md` ("Pre-enqueue CI coverage and advisory
  audit").

Each CI finding states, in one line: the check name, what it is enforcing, why it
is red *for this diff*, the remedy, and who can apply it.

---

## Gate catalogue

Workflow-to-remedy map for the gates that most often stop a SUEWS PR. Check names
are the job display names as they appear in `gh pr checks` -- which is the job's
`name:` where it has one, and the job *key* where it does not (see `validate`
below). "Fires on" lists the principal trigger paths (or notes unconditional
`pull_request` workflows where the script itself filters paths). Read the
workflow's `on:` / `paths:` rather than assuming.

- **`Require schema version bump`** (`schema-version-audit.yml`)
  - Fires on: every `pull_request` (unconditional).
  - Enforces: `CURRENT_SCHEMA_VERSION` moves when the configuration schema
    exported from the PR differs from the base in a field, type, option,
    default, unit or limit (`scripts/lint/check_schema_version_bump.py`; the log
    lists what differs); and, if the version did move, that the user-facing
    schema docs (`schema_versioning.rst` or
    `transition_guide.rst`) moved with it. Forcing and output contracts are
    outside this gate (see `Validate data-interface version histories` below).
  - Author-fixable when: the diff renames, removes, retypes, requires, or changes
    the default behaviour of a public YAML field, or restructures a nested
    section. Full checklist in `.claude/rules/python/schema-versioning.md`
    (remember to regenerate `test/fixtures/sample_short/sample_config_short.yml`
    via `python test/fixtures/sample_short/make_sample_short.py`).
  - Maintainer-gated when: `.claude/rules/python/schema-versioning.md` exempts
    the listed changes from a bump (an opt-in `Optional` field, a limit that only
    rules out impossible values), or the log says "cannot compare", the PR has to
    leave it so, and its schema stays the same. Label:
    `0-ci:schema-audit-ok`. The workflow subscribes to `labeled`/`unlabeled` and
    queries live PR labels via the API, so applying the label re-evaluates
    cleanly without a close/reopen.
- **`Validate data-interface version histories`** (`data-interface-version-audit.yml`)
  - Fires on: every `pull_request` (unconditional).
  - Enforces: append-only forcing/output semantic-version histories
    (`scripts/lint/check_data_interface_version_history.py`), output contract
    artefact parity (`scripts/lint/check_output_contract_artefacts.py`), and
    forcing contract artefact + RST parity
    (`scripts/lint/check_forcing_contract_artefacts.py`,
    `docs/generate_forcing_variable_rst.py --check`).
  - Author-fixable only (no bypass label): update the version history, regenerate
    the contract artefacts, and/or run `python docs/generate_forcing_variable_rst.py`.
- **`Require knowledge-pack rebuild`** (`knowledge-pack-audit.yml`)
  - Fires on: `src/supy/data_model/**`, `src/supy/cmd/**`, `src/supy/knowledge/**`.
  - Enforces: that a pack rebuild still succeeds and binds to the current git SHA.
    Note the asymmetry -- `_GUARDED_ROOTS` in
    `scripts/lint/check_knowledge_pack_freshness.py` is only `src/supy/data_model/`
    and `src/supy/cmd/`, so a `src/supy/knowledge/**`-only diff triggers the
    workflow and then exits 0 without checking anything.
  - The manifest is *not* committed to git (meson regenerates it per build, which
    the script calls the normal SUEWS state), so the check does a temporary rebuild
    and verifies the resulting manifest. "Rebuild and commit the pack" is therefore
    not the remedy.
  - Author-fixable when: the temporary rebuild fails, or produces a manifest that is
    incomplete or bound to a different SHA. Fix the generator input the diff broke.
  - Maintainer-gated when: the diff cannot affect pack content. Label:
    `0-ci:knowledge-pack-audit-ok`. Subject to the payload race below.
- **`Require explicit encoding on text I/O`** (`encoding-audit.yml`)
  - Fires on: any `**.py`.
  - Enforces: `ruff PLW1514` plus `scripts/lint/check_pathlib_encoding.py`
    (`read_text`/`write_text` sweep) -- no implicit locale encoding.
  - Author-fixable: add `encoding="utf-8"`. This is nearly always the right fix.
  - Bypass label `0-ci:encoding-audit-ok` is referenced by the workflow but does not
    currently exist in the repository, so proposing it means asking a maintainer to
    create the label first. Prefer the code fix.
- **`cargo clippy (suews_bridge)`** (`rust-clippy.yml`)
  - Fires on: `src/suews_bridge/**`.
  - Enforces: clippy with warnings denied (`SUEWS_BRIDGE_LINT_ONLY=1`).
  - Author-fixable: fix the lint, or justify a scoped `#[allow]`.
  - Bypass label `0-ci:clippy-ok` is likewise referenced but not yet created.
- **`cargo test (suews_bridge)`** (`rust-test.yml`)
  - Fires on: `src/suews_bridge/**`, `src/suews/src/**`, `src/suews/ext_lib/**`,
    `src/suews/Makefile*`, `.github/workflows/rust-test.yml`.
  - Enforces: builds SUEWS Fortran static libraries (`make -C src/suews all`) and
    runs Rust unit/C-API tests (`cargo test --manifest-path src/suews_bridge/Cargo.toml --features physics`).
  - Author-fixable only -- no bypass label exists. Fix the Rust unit test, C-API
    buffer/type mismatch, or Fortran dependency edge.
- **`Require Rust/Python registry parity`** (`rust-yaml-aliases-audit.yml`)
  - Fires on: `field_renames.py`, `physics_families.py`, `field_renames.rs`.
  - Enforces three independent checks, each with its own remedy -- read the failure
    message to see which one fired:
    - rename-registry parity between Python and Rust -> update whichever side is
      behind;
    - physics-family parity -> same;
    - legacy fused identifiers in Rust parameter structs -> rename the Rust struct
      field to the canonical snake_case spelling (the failure prints
      `path:line: 'legacy' -> should be 'canonical'`).
  - Same asymmetry as the knowledge pack: that third check scans the Rust parameter
    modules (`soil.rs`, `lai.rs`, `ohm_prm.rs` and siblings), none of which are
    trigger paths -- so a diff touching only those files never fires the gate.
  - Author-fixable only -- no bypass label exists.
- **`Enforce SHA-pinned actions`** (`workflow-security.yml`)
  - Fires on: `.github/workflows/**`, `.github/actions/**`.
  - Enforces: every action pinned to a full commit SHA with a version comment.
  - Author-fixable only -- no bypass. `Advisory workflow audit` (zizmor) in the same
    workflow is informational.
- **`Audit Python dependency intake (3.13)`** / **`(3.15)`** (`dependency-audit.yml`)
  - Fires on: `pyproject.toml`, `Makefile`, `scripts/security/**`, the build
    workflows. One job per Python version, because requirement markers resolve
    different pins on each.
  - Enforces (blocking): the Python startup-hook sweep and legacy `.pth` removal.
    The `pip-audit` step is explicitly advisory (`continue-on-error: true`), so
    advisories alone cannot turn this check red -- do not report them as the cause.
  - See `.claude/rules/dependency-safety.md`. A startup-hook hit is never a bypass
    case -- stop and escalate.
- **`validate`** (`validate-claude-md.yml`; the job has no display name, so it
  renders as `validate` under the "Validate shared agent instructions" workflow)
  - Fires on (pull requests and pushes to `master`): `AGENTS.md`, `CLAUDE.md`,
    `MAINTAINERS.md`, `.impeccable.md`, `.claude/README.md`,
    `.claude/settings.json`, `.claude/scripts/**`, `.claude/reference/**`,
    `.claude/hooks/**`, `.claude/agents/**`, `.claude/rules/**`,
    `.agents/skills/**/*.md`, `dev-ref/**/*.md`, and
    `.github/workflows/validate-claude-md.yml`.
  - Enforces: `.claude/scripts/test_validate_agents_md.py`,
    `.claude/scripts/validate-claude-md.py`, plus a content-reduction guard on
    `AGENTS.md` (failing only when the reduction exceeds 20% **and** one or more
    required `.claude/rules/` files is missing). The validator also fails when:
    a `.claude/rules/**/*.md` file and its `AGENTS.md` "Shared rule files" entry
    (including `paths:` scopes) are out of step; a path under `AGENTS.md`
    "References" or a `$CLAUDE_PROJECT_DIR` hook target in
    `.claude/settings.json` does not exist; a `.claude/agents/*.md` file lacks
    `name` or `description` in its frontmatter, sets `model:`, or uses `colour:`;
    a shared governance file has a non-ASCII line; or a handle listed in
    `MAINTAINERS.md` appears in `AGENTS.md`, `.claude/**/*.md` or
    `dev-ref/**/*.md`.
  - Author-fixable: fix the broken cross-reference / compatibility loader, restore
    removed content, restore missing rule files, or replace a named person with
    the role and a pointer to `MAINTAINERS.md`. The job never reads the PR
    body, so "justify it in the PR" is not a remedy.
- **`supply-proof`** and **`harness-and-history`** (`benchmark-regression.yml`,
  "Benchmark regression")
  - Fires on: `benchmark/**`, `.github/workflows/benchmark-regression.yml` (plus
    nightly schedule and `workflow_dispatch`; `supply-proof` skips on fork PRs).
  - Enforces: restricted Zenodo sandbox fetch (`benchmark/check_supply.py`),
    benchmark harness unit tests (`pytest benchmark/tests`), and historical
    sweep consistency across recorded releases (`benchmark/check_regression.py --sweep`).
  - Author-fixable when: a `benchmark/**` edit broke harness tests or violated
    `benchmark/regression_thresholds.json` sweep invariants; infrastructure when
    Zenodo sandbox is unreachable.
- **`Check pytest marker axis`** (`check_test_markers` in `build-publish_to_pypi.yml`)
  - Enforces six standalone static lints (`needs:` of `PR build validation`):
    `scripts/lint/check_test_markers.py` (each test file names one axis and lies
    in its directory, or in `test/e2e/` when it is marked `e2e` as a whole; a
    parametrised test that starts a simulation itself is listed in
    `scripts/lint/parametrised_simulation_baseline.json`),
    `scripts/lint/check_packaged_data_paths.py` (no `<module>.__file__` data
    access), `scripts/lint/check_saved_fortran_locals.py` (no implicit/explicit
    Fortran `SAVE` locals), `scripts/lint/check_fortran_literals.py` and
    `scripts/lint/check_python_literals.py` (per-file physical-constant literal
    counts equal `scripts/lint/fortran_literals_baseline.json` and
    `scripts/lint/python_literals_baseline.json`), and
    `scripts/lint/check_rust_optional_reads.py` (optional YAML readers in the
    Rust bridge equal `scripts/lint/rust_optional_reads_baseline.json`).
  - Author-fixable: add the missing pytest marker or move the file, take the output
    of a simulation from a shared fixture, switch to `importlib.resources`,
    split declaration-initialised Fortran locals into executable assignments,
    replace a new constant literal with a named `PARAMETER` in
    `suews_ctrl_const.f95` (Fortran; `.claude/rules/fortran/conventions.md`) or
    the constant from `supy.constants` (Python), or read a new YAML field with a
    `require_*` reader (Rust; "6. YAML reader" in
    `dev-ref/RUST_BRIDGE_ADD_PARAMETER.md`). When a
    count drops, lower its baseline with `--write-baseline` (the Fortran-literal,
    Python-literal and Rust-reader lints). The list of parametrised simulations is
    edited by hand: take out a test that no longer starts one, and add a test only
    with the reason in the pull request.
- **`Physics-change label`** (`check_physics_label` in `build-publish_to_pypi.yml`)
  - Enforces `.claude/rules/physics-change-evidence.md` (`needs:` of `PR build validation`):
    fails if stored reference outputs (`test/fixtures/data_test/sample_output_2012-*.csv`,
    `provenance.json`, `stebbs_test/sample_output_stebbs.csv`, `w16_most.csv`) change
    without **exactly one** of `0-physics:change` or `0-numerics:change`, fails if a PR
    carries both labels simultaneously or if a labelled PR (draft or ready) / `merge_group`
    run did not execute `test_tier=physics-full` (and `PR build validation` requires `build_wheels == success`
    whenever either label is present), and warns on unlabelled `suews_phys_*.f9*` edits.
  - Maintainer-gated + author-fixable (no bypass label): for formulation, build-environment,
    or above-threshold changes, add `## Scientific evidence` to the PR body and have a
    maintainer apply `0-physics:change`; for constant precision, unit conversion, or
    floating-point representation changes strictly below `0.5%` scale-relative and `0.5 W m-2`
    absolute flux difference, add the per-variable numerical change table and have a
    maintainer apply `0-numerics:change`. Both `determine_matrix` and `check_physics_label`
    query live PR labels via the API, and `build-publish_to_pypi.yml` does not trigger on
    label events -- so after adding or changing either label, click "Re-run all jobs" (or push
    a commit / close and reopen the PR) so `determine_matrix` and `build_wheels` run `physics-full`
    (never re-run `check_physics_label` alone).
- **`Build MCP package`** (`build_mcp` in `build-publish_to_pypi.yml`)
  - Enforces (`needs:` of `build_wheels` and `PR build validation`): runs
    `python3 get_ver_git.py` and `python -m build mcp` to produce the
    `suews-mcp-dist` artefact that the lanes behind each wheel build install
    (`native`, `os_compat`, `abi3_smoke`).
  - Author-fixable: fix packaging metadata or imports under `mcp/` (`mcp/pyproject.toml`,
    `mcp/src/suews_mcp/**`).
- **`PR build validation`** and the wheel/test matrix
  (`build-publish_to_pypi.yml`, `build-wheels-reusable.yml`,
  `test-source-lane-reusable.yml`, `test-wheel-lane-reusable.yml`)
  - The build and test lanes proper. A red one is ordinary review substance: read
    the failing job log and treat it as a code finding, not a gate finding.

Do not hardcode the required-check list or the label inventory into a review --
both change. Query them (Step 1) at review time.

---

## The bypass-label payload race

One remaining standalone gate reads its bypass label from the **static event
payload** captured when the triggering event fired --
`${{ toJSON(github.event.pull_request.labels.*.name) }}` -- and subscribes only
to the default `pull_request` types (`opened`, `synchronize`, `reopened`):

- `knowledge-pack-audit.yml` (`0-ci:knowledge-pack-audit-ok`)

So a label applied *after* the run started is invisible to it, and the gate stays
red even though the label is plainly on the PR.

- Preferred: apply the label at creation -- `gh pr create ... --label "0-ci:knowledge-pack-audit-ok"`.
- Already failed: push a commit (fires `synchronize`) or
  `gh pr close {pr} && gh pr reopen {pr}` (fires `reopened`). Either regenerates a
  payload carrying the current labels.
- **`gh run rerun` does not help** -- it replays the stale payload. Recommending it
  costs the author a cycle and looks like the fix failed.

`schema-version-audit.yml`, `encoding-audit.yml`, and `rust-clippy.yml` include
`labeled`/`unlabeled` in their trigger types and query live PR labels via the
API, so labelling those re-triggers them directly (and re-running folded jobs in
`build-publish_to_pypi.yml` also reads the current label state). Check the
workflow's `types:` line before advising a re-trigger.

---

## Never do these

- **Do not apply a bypass label as the reviewer.** It is a repo write on someone
  else's PR and a maintainer decision by policy
  (`.claude/rules/python/schema-versioning.md`: "a contributor should not add the
  label themselves"). Propose it, with the reason, and let a maintainer act. The
  autonomous tier never creates labels either -- if a bypass label does not exist,
  say so rather than creating it.
- **Do not propose a bypass to dodge a real change.** The label is for diffs that
  do not need the bump, never for diffs that need it and would rather not. Verify
  the reason against the diff and the rule yourself before writing the sentence.
- **Do not propose a bypass for `0-physics:change` or `0-numerics:change`.** Per
  `.claude/rules/physics-change-evidence.md` neither label can be waived, and `0-numerics:change`
  must never be proposed for a formulation change or an output shift at or above the numerical threshold.
- **Do not re-run, close/reopen, or push to a PR you do not own** to clear a check.
  Those are author or maintainer actions; the review names them, the review does not
  perform them.
- **Do not report "CI is red" without a remedy.** That is the failure mode gh#1642
  exposed. If the cause is not apparent from the diff and the log, say so explicitly
  and escalate -- an honest "unexplained, needs a maintainer" is actionable; a bare
  red status is not.
