---
paths:
  - .agents/skills/**/*
  - .claude/agents/**/*
  - .claude/rules/**/*
  - .github/ISSUE_TEMPLATE/**/*
  - .github/PULL_REQUEST_TEMPLATE.md
  - dev-ref/**/*.md
---

# Right-Sizing Issues and Pull Requests

Criteria for scoping a GitHub issue or pull request to a single, reviewable,
revertible unit of work. Used by the issue and PR skills (`triage-issue`,
`fix-issue`, `audit-pr`, `split-pr`) and applicable to any session that opens an
issue or PR. It loads automatically only when a matching skill, rule, template or
`dev-ref/` file is read; a session that opens an issue or PR without a skill reads
it directly. [decision: software maintainer, 2026-12-17]

This is guidance, not a mechanical gate. The goal is work that one person can
understand, review, and revert in isolation. Prefer small and coherent over large
and bundled.

---

## A right-sized issue

Calibrate **issues** and **pull requests** as two separate units: [decision: software maintainer, 2026-12-02]

- **Leaf issue = unit of acceptance:** one actionable concern with a single checkable "Done" reachable by one focused PR, or -- when a split is forced -- at most a 2--3 PR stack or 2 parallel independent PRs (overturn the 2--3 PR stack bound if legitimate single-concern leaves routinely need deeper stacks).
- **Umbrella issue = tracking parent:** a container with no single-PR "Done" state (for example a multi-subsystem sweep). It closes by its native sub-issues and checklist, never by a single PR, and **never takes direct partial-fix code PRs**. Prefer one umbrella level (umbrella -> leaf sub-issues); the one exception is a child that needs its own split ("Canonical decomposition table and child template" below). [decision: software maintainer, 2026-12-02; amended 2026-12-13]

A good leaf issue:

- Describes a single problem or change, not a list of separable deliverables.
- Has an acceptance criterion (or a small, coherent set) a PR author can test
  against.
- Points a contributor at the files, API, CLI, or docs area to inspect.
- Can land as one focused PR, or within the leaf split bounds defined above. [decision: software maintainer, 2026-12-02]
- Is self-contained: it does not require resolving unrelated decisions first.

### Split it (readiness `needs-split`) when

- It conflates multiple independent bugs, or a bug plus a feature.
- Its acceptance criteria read as a checklist of deliverables that could ship
  separately.
- The framing is "and also / while we are here / epic / umbrella".
- It spans several subsystems that could be fixed independently.
- The resulting PR could not be reviewed in one sitting (see PR sizing below).
- It is blocked on several unrelated decisions.

On split: keep the original issue as the parent/umbrella, decompose into focused
child issues, link them with GitHub native sub-issues (not body mentions), and
preserve the original report and raiser attribution on the parent. Creating the
children is a human-gated decision (see `triage-issue`).

### Do not over-split

- A trivial typo or one-line fix does not need its own tracking issue; just fix
  it (batch related trivia).
- Children must each be independently meaningful; do not slice one atomic change
  into fragments that cannot stand alone.

---

## A right-sized PR

A good PR is one logical change addressing one issue (or one coherent slice):

- Explainable in a sentence or two; reviewable in a single pass.
- Code, tests, and docs for that one change travel together.
- No unrelated drive-by edits, reformatting, or opportunistic refactors.
- Independently correct and revertible: it builds and passes CI on its own.
- Minimal cross-subsystem blast radius.

Soft heuristic: aim for a focused diff a reviewer can hold in their head (roughly
100--500 lines of meaningful change; overturn if reviewers report slices
routinely exceed single-sitting reviewability or create avoidable merge-queue
churn). Mechanical or generated diffs (formatting sweeps, regenerated artefacts,
large fixture updates) do not count against this, but isolate them in their own
commits or PRs so the semantic change stays small and reviewable. Batch
mechanical sweeps by **coherent slice** (one subsystem or invariant group, each
a single leaf issue) rather than per-file micro-PRs or chat-only shadow wave
labels (`Wave X-A`, `Track 3B`): if a slice is worth naming, it is either a
native GitHub sub-issue or one PR, never neither. [decision: software maintainer, 2026-12-02] (origin: legacy `Refs` buckets `#2366`, `#2309`, `#2165`, `#2188`; recognised from agent actions before PR creation).

**No drive-by fold-ins; standalone no-issue PRs:** problems found outside the goal are
never folded into an unrelated PR (`.claude/rules/autonomous-workflow.md`,
"Agents"). A standalone PR with **no issue link** is permitted only for (a)
strictly non-behavioural hygiene (typos, comments, docs wording, fixing lint
findings -- never adding or modifying `scripts/lint/**` -- and private/internal
dead code, excluding public Python API governed by `python/deprecation.md`), up
to roughly 100 meaningful lines (overturn if standalone hygiene PRs introduce
regressions or smuggle behavioural changes), still recorded under "found outside
scope", or (b) maintainer-initiated governance rule or skill proposals
(`.claude/**`, `.agents/skills/**`, templates). Any behavioural side-bug enters
the decomposition/delta table or out-of-scope batch; never mislink it via `Refs`
to an unrelated PR or pilot. [decision: software maintainer, 2026-12-02]

### Split it when

- It mixes a refactor, a behaviour change, and formatting in one diff.
- It bundles multiple unrelated fixes on one branch.
- The description needs headed sections to explain unrelated parts.
- A schema/data-model change is entangled with an unrelated feature (schema bumps
  already warrant a dedicated change; see `python/schema-versioning.md` and the
  "one PR per logical group" rule in `naming-convention.md`).
- Review stalls because the reviewer cannot assess it as a whole.

Prefer a stacked series of small PRs over one large branch: each PR independently
mergeable, all tracked under the parent issue.

### Do not over-split

- Do not break one atomic change into PRs that fail to build or test on their
  own. Each PR must leave the tree green.

### Code granularity (language-specific)

PR size is downstream of how the code is factored. A change lands small and
reviewable when functions, files, and modules are themselves right-sized, and
what "right-sized" means is language-specific. Apply the per-language size
guidance, which loads with each language's conventions:

- Fortran: `fortran/conventions.md` (one module per file, focused procedures,
  derived types over long argument lists).
- Python: `python/conventions.md` (single-responsibility functions, cohesive
  modules).
- Rust bridge: `rust/conventions.md` (one concern per module, small functions;
  `.github/workflows/rust-clippy.yml` gates PRs with `cargo clippy ... -- -D
  warnings` under `SUEWS_BRIDGE_LINT_ONLY=1`, while `src/suews_bridge/src/lib.rs`
  explicitly allows FFI-shaped lints such as `too_many_arguments` and
  `type_complexity` so those remain informal size signals). [fact: git grep -n "D warnings" .github/workflows/rust-clippy.yml src/suews_bridge/src/lib.rs && git grep -n SUEWS_BRIDGE_LINT_ONLY .github/workflows/rust-clippy.yml && git grep -n "allow(clippy::too_many_arguments)" src/suews_bridge/src/lib.rs]

If a fix only stays small by editing an oversized function or god-module, prefer a
small preparatory refactor PR first, then the fix on top.

---

## Umbrella decomposition for large splits

When a `needs-split` issue decomposes into several related children, structure it
as a parent umbrella plus native sub-issues so a human (or an automated runner
that consumes this umbrella format; any automated runner must use the repo's
tiered labels only and stop at the human merge gate in
`.claude/rules/autonomous-workflow.md`) can sweep them in order. The SUEWS
five-stage pipeline stops at "umbrella proposed" until a maintainer approves the
decomposition table below; once approved, an agent may create and link the
listed children using the child template, and each child re-enters the pipeline
as its own leaf issue. [decision: software maintainer, 2026-12-02; amended 2026-12-13] [procedure: Principle 2]

### Canonical decomposition table and child template

The parent issue carries the maintainer summary, the overall "Done", and the
preserved original report and raiser attribution. Before creating sub-issues for
a `needs-split` issue or umbrella, present one compact table together with the
body each child will get, drafted from the child template below, both
privacy-scrubbed (no private tracker IDs, local paths, private host names, or
external `@`-mentions); `triage-issue` uses this exact format. [decision: software maintainer, 2026-12-02; amended 2026-12-13]

| Column | Content |
|---|---|
| `Title` | Verbatim issue title |
| `Done` | One-line checkable acceptance criterion |
| `Wave` | Execution order (maps onto the parent checklist below, never onto GitHub issue labels) |
| `Labels` | Tiered repo labels only (`1-`, `2-`, `3-`, `4-`, and `0-` where a rule calls for them) |
| `Opens PR?` | `yes`, `no`, or `blocked` (`4-needs-science` / `4-needs-discussion`) |

A child is an ordinary issue that someone may pick up without reading the
parent, so its body follows `.github/ISSUE_TEMPLATE/general.md`, with the
approved Done cell as its acceptance criterion. Child body template (zero
`@`-mentions; one line per paragraph, as in `issue-description.md`): [decision: software maintainer, 2026-12-13]

```markdown
**Description**
<What is wrong or missing and what this issue changes, in a few sentences a contributor can act on without reading the parent.>

**Context**
<Why it matters, the maintainer decisions it carries (with links), and the code or files involved.>

**Proposed scope / acceptance criteria**

Done (approved in <link to approval comment>[, amended in <link>, <link>]):

<verbatim Done cell from the approved table, as last amended>

**Related**

- Parent: #<parent> (<wave>), in addition to the native sub-issue link
- <Depends on #N; blocks #M; related #K, where they exist.>
```

- **The approved cells stay true.** A child's title, Done text and wave always
  equal its latest approved cells: the table, or the latest approved delta
  table that names the child. Its `approved in` link points to the comment of
  the table or delta table that created it, and its `amended in` links to every
  later approved delta that changed its Done text. Every route that edits a
  child keeps this true: creation, a prose correction, bringing a child
  created under the earlier minimal body into this format (its existing links
  move into the one `approved in` line with their targets unchanged), and a
  label change. `triage-issue` never rewrites or retitles a child. An edit that
  would break the invariant is proposed as a delta table instead. A reviewer
  checks it by comparing the child with the approval comments on the parent.
  [decision: software maintainer, 2026-12-13; overturn if a child is found
  whose title, Done text or wave differs from its latest approved cells
  without a delta table]
- **The rest of the body is kept accurate.** Description, Context and Related
  explain the Done line; they are shown with the table but not frozen by it.
  Correcting them, or bringing a child created under the earlier minimal body
  into this format, is confidence-gated (`autonomous-workflow.md`, "Gating
  model"): an agent applies it unattended only when the edit keeps the
  approved cells true, adds no scope or acceptance criterion, and states no
  fact that is not in the parent, its linked decisions or the tree; otherwise
  it escalates. Where the prose and the Done line disagree, the Done line
  governs. Progress (what has landed, which PR is open) goes in comments, not
  in the body. A child is created with its table's labels, which are then kept
  current under `labels.md`; the `Opens PR?` cell is a creation-time value in
  the table, and after creation the labels are authoritative. [decision:
  software maintainer, 2026-12-13; overturn if editable prose is found to
  change what a child accepts]
- **Changes to the table go through a delta table.** A delta table uses the
  canonical columns, is approved by a maintainer before any of it is applied,
  and is recorded like the table, by posting it on the parent with approver
  name and date. That approval covers the four actions below for each new
  row, and, for each row naming an existing child, only the edits that row
  makes (title, Done text, wave or labels, with the matching parent checklist
  line); a changed Done text replaces the old one in the child, and the
  delta's link is added to the `amended in` list, the only place the body
  records amendments. A row may propose withdrawing a child; its approval
  records the proposal only, and unlinking and closing stay human-gated.
  [decision: software maintainer, 2026-12-13; overturn if delta tables are
  found to let an approved Done line change without a maintainer seeing it]
- **A child that needs its own split becomes an umbrella.** When a child's
  Done line needs more PRs than the leaf split bound allows ("A right-sized
  issue" above), decompose that child under this same procedure before work
  starts, or, if work has already begun, before its next PR, rather than
  running the split as unnamed waves. This second umbrella level is the
  accepted exception to "prefer one umbrella level". [decision: software maintainer, 2026-12-13;
  overturn if second-level umbrellas become routine rather than the exception]

(origin: the #2618 children, whose minimal bodies gave a contributor no problem statement or context, recorded amendments in two styles, and let #2622 run as unnamed waves; software maintainer decision, 13 Dec 2026; recognised from drafted or edited child bodies before `gh issue create` or a body-modifying `gh issue edit`, and during `/triage-issue`)

Maintainer approval of the table (recorded by posting the scrubbed table with
approver name and date as a comment on the parent issue) covers exactly four
actions: (1) posting that table comment on the parent, (2) creating each listed
sub-issue from the child template (its drafted body having been shown with the
table), (3) linking them via GitHub native `Sub-issues`, and (4) updating and
ticking the parent body checklist (`- [ ] #N <task-id>: <title>`) as each leaf
closes. An approved delta table covers the same four actions for its new rows
and the edits its rows name for existing children ("Changes to the table go
through a delta table" above). Approval **never** covers merging, enqueueing,
closing issues, or work outside a leaf's approved Done line (newly discovered
scope enters a delta table). A status diagram (for example a mermaid graph with todo/wip/done/blocked
classes) on the parent is optional. [decision: software maintainer, 2026-12-02; amended 2026-12-13] [procedure: Principle 2]

### Tripwire and legacy-bucket cutoff

- **3-`Refs` tripwire:** before opening a third partial-fix `Refs` PR against an
  undecomposed issue (`subIssuesSummary.total == 0`), halt and propose a
  decomposition table (overturn if genuinely single-concern leaves routinely
  require three or more non-stacked partial `Refs` PRs without benefiting from
  decomposition). Count only open or merged partial-fix PRs (Case 4 and
  undeclared partials in `.claude/rules/pr-description.md`); exclude approved
  stack non-final children (Case 1), umbrella pointers beside `Fixes #<native-leaf>`
  (Case 2), context-only mentions (Case 3), post-merge-only checks (Case 5), and
  closed-unmerged or superseded PRs. [decision: software maintainer, 2026-12-02] (origin: legacy `Refs` buckets `#2366`, `#2309`, `#2165`, `#2188`; recognised from agent actions before PR creation).
- **No direct partial-fix PRs on decomposed umbrellas:** never open a partial-fix
  `Refs` PR directly against an umbrella that already has native sub-issues
  without either `Fixes #<native-leaf>` or an approved Case 1 `Refs #<native-leaf>`
  beside it (outside Case 3 context-only mentions). [decision: software maintainer, 2026-12-02] (recognised from the PR description during `audit-pr` and agent actions before PR creation).
- **Legacy-bucket cutoff:** `#2366`, `#2309`, `#2165`, and `#2188` take no new
  partial-fix `Refs` PRs until a decomposition table is approved. Already-open
  PRs finish as they are and update their link once leaves exist to follow
  `.claude/rules/pr-description.md` (`Fixes #<leaf>`, or approved Case 1
  `Refs #<leaf>` if part of a multi-PR leaf split, subject to the `Refs` ->
  `Fixes` timing guard). [decision: software maintainer, 2026-12-02]

### Umbrella closure check

Never close an umbrella by reading only its body checklist. Before proposing or
executing closure, verify via GitHub GraphQL `subIssuesSummary { total completed }`
that `total > 0` and `total == completed`, confirm every non-native item in the
parent body checklist is ticked or accounted for, and record an explicit reason
on the parent for any sub-issue unlinked before closure. An issue with
`total == 0` is not a decomposed umbrella: either decompose it first or handle
it as a leaf issue. [procedure: Principle 1, 2] (origin: `#2083` / `#2349`; recognised from agent actions before closure).

---

## Default relationships

- One leaf issue -> one PR (`Fixes #N`) is the default. [decision: software maintainer, 2026-12-02]
- One leaf issue forced to split -> an ordered stacked series within the leaf
  stack bound ("A right-sized issue" above), final child carrying `Fixes #N`
  (retargeted to `master` before merge); parallel independent children are
  capped at 2 (more than 2 signals `needs-split`; overturn if genuinely
  single-concern issues routinely require 3+ independent parallel PRs). [decision: software maintainer, 2026-12-02]
- One large/multi-concern issue -> umbrella + native leaf sub-issues via an
  approved decomposition table ("Canonical decomposition table and child
  template" above). [decision: software maintainer, 2026-12-02; amended 2026-12-13]
- Avoid many issues -> one PR; bundle only trivially related changes within one
  coherent leaf. [decision: software maintainer, 2026-12-02]

## Where this is checked

- `triage-issue`: assigns `needs-split` and proposes the decomposition at triage
  time.
- `fix-issue`: if a fix balloons mid-implementation, stop and propose a split
  rather than growing the PR.
- `audit-pr`: assesses PR size up front (Size Gate) and recommends a split before
  reviewing an oversized or bundled PR.
- `split-pr`: executes an approved PR split, carving a fat branch into a verified
  stack of independently-green PRs (completeness-checked), then hands off to
  `queue-pr`.
