# Merge Queue Guide

> **Canonical Rules Notice**
>
> Active workflow contracts, CI matrix rules, and coordination skills supersede this guide whenever details drift. Always read:
> - Rules: [`.claude/rules/autonomous-workflow.md`](../.claude/rules/autonomous-workflow.md), [`.claude/rules/ci/conventions.md`](../.claude/rules/ci/conventions.md), [`.claude/rules/physics-change-evidence.md`](../.claude/rules/physics-change-evidence.md), and [`.claude/rules/work-sizing.md`](../.claude/rules/work-sizing.md)
> - Skills: `/queue-pr` ([`.agents/skills/queue-pr/SKILL.md`](../.agents/skills/queue-pr/SKILL.md)), `/audit-pr` ([`.agents/skills/audit-pr/SKILL.md`](../.agents/skills/audit-pr/SKILL.md)), and `/triage-pr` ([`.agents/skills/triage-pr/SKILL.md`](../.agents/skills/triage-pr/SKILL.md))

## Overview

Branch protection on `UMEP-dev/SUEWS` prohibits direct pushes to `master`. **Every change to `master` -- including documentation updates, release preparation PRs, and hotfixes -- lands through a pull request and GitHub's merge queue.**

GitHub's merge queue tests each PR (or batch of PRs) against the latest `master` plus any PRs ahead of it in the queue, preventing semantic merge conflicts where two PRs pass CI individually but break when combined:
1. GitHub constructs a temporary `merge_group` commit (`master` + queued PRs).
2. CI runs against that combined state (`merge_group: types: [checks_requested]`).
3. If `pr-gate` and all required checks pass, GitHub merges the PR automatically.
4. If checks fail, GitHub removes the failing PR from the queue for diagnosis.

**Human-Gated Terminal Rule (`autonomous-workflow.md`)**: Adding a PR to the merge queue (`gh pr merge --auto` / `queue-ready-prs.sh --enqueue`) is **always human-gated**. Autonomous agents may scan, order, and preflight PRs, but never enqueue without explicit per-run human approval, and **never** pass `--admin` to bypass branch protection or the queue.

## CI Matrix Selection (`.github/scripts/determine-matrix.sh`)

`.github/scripts/determine-matrix.sh` chooses the platforms, the Python versions and the `test_tier` of every run. What each event gets, the platform presets and the reasons are stated once, in [`.claude/rules/ci/conventions.md`](../.claude/rules/ci/conventions.md) ("Test Tier Assignment by Event", "Platform presets" and "Merge Queue Coverage Policy"). For the merge queue it comes to this:

- **Package, build or CI changes, or a queued PR labelled `0-physics:change` or `0-numerics:change`**: Linux and Windows wheels. Linux runs every physics test (`physics-full`); Windows runs the smoke physics tests in its wheel build, then its `native` and `os_compat` lanes.
- **Test or other non-package changes only**: the Linux wheel, also at `physics-full`.
- **Left to the nightly and to tag builds**: macOS, Python versions above `cp312`, `qgis` tests, and `slow` tests outside `physics` that are not `core`.
- **Documentation-only PRs**: `detect-changes` skips wheel builds when no code/test/build paths changed; `pr-gate` still requires the `tooling` tests, many of which read the documentation, and the unconditional schema and data-interface audits, so docs PRs traverse the merge queue in a few minutes.
- **Consolidated `PR build validation` (`pr-gate`) checks (gh#2094)**: On both `pull_request` and `merge_group`, `build-publish_to_pypi.yml` folds nine reusable workflows into `PR build validation` with fail-closed `.github/scripts/pr-gate.sh` enforcement: unconditional `schema-version-audit.yml` and `data-interface-version-audit.yml`, plus path-filtered `rust-test.yml`, `rust-clippy.yml`, `encoding-audit.yml`, `workflow-security.yml`, `dependency-audit.yml`, `fortran-uninit.yml`, and `rust-capi-observer.yml` (unexpected `skipped` on a changed path fails closed). Standalone `merge_group` triggers are removed from folded workflows so the merge queue runs each check at most once; standalone `pull_request` triggers stay isolated by `github.workflow` concurrency until a clean follow-up removes redundant PR triggers after master verification. `benchmark-regression.yml` remains deferred because it requires restricted Zenodo sandbox credentials unavailable to fork PRs.

## Using the Merge Queue

### Coordinating Multiple PRs with `/queue-pr`

When several PRs or worktrees are ready at once, use `.agents/skills/queue-pr/SKILL.md` to detect shared high-risk files (`CHANGELOG.md`, `meson.build`, `src/supy/meson.build`, `.github/workflows/*`, generated docs/schema files, reference fixtures) and run a temporary-worktree merge preflight before queueing:

```bash
# Dry-run scan and low-risk ordering across open ready-for-review PRs
git fetch origin
.agents/skills/queue-pr/scripts/queue-ready-prs.sh --base master

# Local branch overlap & merge preflight
.agents/skills/queue-pr/scripts/preflight.sh --base origin/master branch-a branch-b

# Enqueue in coordinated order (ONLY with explicit human approval)
.agents/skills/queue-pr/scripts/queue-ready-prs.sh --base master --enqueue
```

### Enqueuing a Single Approved PR

```bash
# Enqueue with head-SHA guard (recommended -- enters merge queue when checks/reviews pass;
# the queue owns the merge strategy, so no --squash/--merge flag is passed)
gh pr merge <PR_NUMBER> --auto --match-head-commit <HEAD_SHA>

# Or via GitHub Web UI: click "Merge when ready" / "Add to merge queue"
```

### Checking and Managing Queue Status

```bash
# View PR merge state and check rollup
gh pr view <PR_NUMBER> --json mergeStateStatus,statusCheckRollup

# Watch CI checks on a PR
gh pr checks <PR_NUMBER> --watch

# List open PRs currently in the merge queue
gh pr list --state open --json number,title,mergeStateStatus | \
  jq '.[] | select(.mergeStateStatus | contains("QUEUE"))'

# Cancel a pending enqueue (auto-merge not yet fired)
gh pr merge <PR_NUMBER> --disable-auto

# Remove a PR already in the merge queue: use "Remove from queue" on the PR page,
# or the GraphQL dequeuePullRequest mutation with the PR's node ID
gh api graphql -f query='mutation { dequeuePullRequest(input: {id: "<PR_NODE_ID>"}) { clientMutationId } }'
```

## Best Practices

### Before Queueing
1. **Confirm PR CI (`pr-gate`) and reviews are complete** -- including `/audit-pr` convergence and any required `0-physics:change` domain-owner sign-off (who signs off for each module is recorded in [`MAINTAINERS.md`](../MAINTAINERS.md)).
2. **Update stale branches cleanly** (only on branches you own, or with explicit per-branch approval):
   ```bash
   git fetch origin master
   git rebase origin/master
   make test-smoke
   git push --force-with-lease
   ```
3. **Order overlapping PRs**:
   - **Independent PRs** (disjoint subsystems, no shared high-risk files): safe to batch together.
   - **CHANGELOG entries**: PRs add a fragment under `changes/` (see `changes/README.md`) instead of editing `CHANGELOG.md`, so an entry alone no longer makes two PRs overlap. A PR that still edits `CHANGELOG.md` directly is a shared-file PR; convert its entry to a fragment when rebasing.
   - **Shared-file PRs** (`CHANGELOG.md`, `meson.build`, schema/sample config, reference shards): queue sequentially, rebasing the second PR after the first lands.
   - **Stacked PRs** (`PR2` depends on `PR1`): target `PR2` at `PR1`'s branch until `PR1` merges through the queue, then rebase `PR2` onto `origin/master` and enqueue `PR2`. Never enqueue dependent stacked PRs simultaneously.

### Queue Etiquette
- **Do not push while queued**: Pushing to a queued PR branch ejects it from the queue and cancels in-flight `merge_group` runs.
- **Unblock promptly**: If a queued PR fails due to a semantic conflict with an earlier merged PR, rebase onto `origin/master`, run `make test-smoke`, wait for PR CI, and re-enqueue.
- **Never bypass branch protection**: Do not push commits directly to `master` and do not use `--admin`. (Tag pushes for formal `YYYY.M.D` releases point at commits already merged to `master` via the release PR.)

## See Also

- [`FEATURE_DEVELOPMENT_WORKFLOW.md`](FEATURE_DEVELOPMENT_WORKFLOW.md) - Stacked PRs and `git worktree` workflows
- [`REVIEW_PROCESS.md`](REVIEW_PROCESS.md) - Code governance and `0-physics:change` / `0-numerics:change` gates
- [`RELEASE_MANUAL.md`](RELEASE_MANUAL.md) - Release PR and tag workflow
- [`.github/scripts/determine-matrix.sh`](../.github/scripts/determine-matrix.sh) - Authoritative CI matrix logic
