---
paths:
  - .agents/skills/**/*
  - .claude/agents/**/*
  - .claude/rules/**/*
  - .github/ISSUE_TEMPLATE/**/*
  - .github/PULL_REQUEST_TEMPLATE.md
  - dev-ref/**/*.md
---

# Review-Revise Convergence Loop

A reusable discipline for any iterative review -> revise -> re-review loop: PR
audits, skill/rule authoring, documentation review, or revision against a feedback
stream. It exists so the loop converges on a written criterion instead of running
forever or stopping by feel. An iterative loop without a defined termination
condition is a defect, not a process.

This generalises `fix-issue`'s "Audit, Address, Re-Audit" loop; that step is one
instance of the procedure below.

---

## The loop

1. **Review** -- produce findings. The reviewer may be a single pass (a human, or
   `audit-pr`) or an adversarial fan-out (several reviewers across dimensions, each
   finding independently verified by a skeptic before it counts). Every confirmed
   finding carries a severity (`blocking | major | minor | nit`) and a stable
   signature (file + location + problem).
2. **Triage and apply** -- apply confirmed blocking/major findings and cheap
   minors. For any finding needing design, scientific, or human judgement, do NOT
   guess: escalate and stop (see Escalation).
3. **Re-review** -- run the next round over the revised artefact. Mid-loop rounds (`R2..Rn-1`) may focus on prior findings plus changed hunks; final readiness requires the cold-start final pass below.
4. **Test for convergence** (below). If converged, stop and report; otherwise go
   to step 2.

---

## Convergence criterion (stop when ANY holds)

- **Clean round**: a round yields zero confirmed blocking or in-scope major
  findings (any minor or nit findings are logged for awareness and do not block
  convergence).
- **Diminishing returns**: confirmed findings strictly decrease round over round
  and the remainder are all minors/nits explicitly judged acceptable.
- **Round cap (hard three-round circuit breaker)**: `[decision: software maintainer, 2026-12-13]` `[procedure: Principle 2, 3]` hard cap of 3 rounds (2 rounds for Light-tier docs/rule PRs). If three rounds still surface confirmed `blocking` or in-scope `major` findings, stop unconditionally and examine the root cause or measurement boundary with the maintainer before starting any further round. No campaign-level "do not stop" or wave prompt overrides this per-PR stop; both the maintainer and every agent enforce it. At the cap, log every remaining finding as accepted, deferred, or escalated -- never silently. (What was known: unbounded review-fix loops burned rounds without converging when a design or measurement boundary was unsettled; overturn if evidence shows genuine high-risk PRs routinely need more than three bounded rounds after clear scoping.)
- **Escalation**: any round surfaces a finding needing human/design/scientific
  judgement -> stop and hand it back.

## Input-contract boundary and result-oriented severity rubric

`[decision: software maintainer, 2026-12-13]` `[procedure: Principle 1, 2]`
Recognised from reviewer findings during PR triage and automated review-fix loops (what was known: adversarial object-tampering findings and wording-only nits were triggering repeated fix rounds on otherwise correct behaviour; overturn if an out-of-contract class ever proves reachable through a supported public entry point or causes real user regressions).

- **Supported public inputs for runtime behaviour findings (`Out-of-contract -> Skip`):** For runtime behaviour and validation-outcome findings, only defects reachable through supported public entry points (YAML files/bytes, `suews` CLI, MCP tools, documented Python `dict` / `DataFrame` / `SUEWSConfig` APIs, or public engine/FFI boundaries) are reportable. Runtime findings requiring adversarial Python object tampering (monkeypatching instance methods or dunder hooks, mutating private `_` attributes, injecting raw illegal in-memory codepoints bypassing decoders, or passing pathological synthetic arguments directly to internal helpers) are out of contract: skip them at review and drop them at triage without code changes. Independent CI gate defects, `AGENTS.md` / rule violations, PR-evidence/documentation inaccuracies, and missing core regression tests remain reportable regardless of runtime input path.
- **Result-oriented severity:**
  - `blocking`: silent wrong scientific or numerical output, user data loss or file corruption, FFI crash or memory UB, security vulnerability, or a required/convention-blocking CI gate failing or passing false-green.
  - `major` (gates consensus): wrong behaviour or regression on supported public inputs, unhandled exception or crash on realistic malformed user input, validation false-valid or false-invalid, explicit `AGENTS.md` / rule violation (cited verbatim), or missing core regression test.
  - `minor` (logged for awareness; never blocks consensus or forces a fix round): pass/fail verdict and exit code are already correct, with only suboptimal diagnostic wording or auxiliary metadata, minor non-hot-path inefficiency, or explicitly deferred non-blocking docs.
- **Fix bar and `master` contract-test protection:** Automatic fix rounds stay localised (`<= 30` changed lines across at most 3 files when mechanical; overturn if well-scoped multi-file refactors routinely stall unnecessarily) and never rewrite or weaken an existing `master` contract test to satisfy a review comment; push back with the `master` test as evidence instead.

## Oscillation guard

Track finding signatures across rounds. If a finding with the same signature
reappears after a fix (the fix did not take, or each fix spawns the same class),
stop and escalate rather than loop -- the same signature-based early exit
`fix-issue` uses.

## Outer-boundary fix verification

[decision: software maintainer, 2026-11-22] [procedure: Principle 1]
Recognised from the diff or agent action whenever a change or review fix alters user-visible output, CLI or JSON formatting, exception wrapping, or error propagation across layers (origin: recorded incident gh#2158).

- Verify the fix through the outermost public entry point a caller invokes (installed CLI stdout/JSON/exit code, public Python API, or standalone Rust CLI), not solely through an internal helper unit test.
- Trace wrapped or re-raised exceptions across every wrapper boundary (for example `str(exc)` discarding `exc.__notes__` or structured attributes) so diagnostic detail reaches the user boundary intact. See `.claude/rules/tests/verification-methodology.md`, item 3 ("Trace every public execution path").

## Cold-start final pass

[decision: software maintainer, 2026-11-22] [procedure: Principle 1]
Recognised from the agent's actions before pushing a final revision for review or enabling auto-merge / queue entry whenever a review-fix loop ran more than one round or after rebasing onto a moved base (origin: recorded incident gh#2158).

- Mid-loop rounds (`R2..Rn-1`) may inspect targeted deltas for prior findings, but the final pre-push or pre-enqueue gate must be one blind, cold-start, unanchored full-diff review against `origin/master...HEAD`, the PR description, and base-branch rules.
- Do not pass prior-round verdicts, passing assertions, or narrow verification checklists into that final pass: the reviewer starts without expected results, matching `AGENTS.md` Principle 1.

## Pre-enqueue CI coverage and advisory audit

[decision: software maintainer, 2026-11-22] [procedure: Principle 1, 2]
Recognised from the agent's actions when reading PR workflow runs and bot comments prior to `gh pr merge --auto` or `queue-pr --enqueue` (origin: recorded incident gh#2158).

- A green `statusCheckRollup` alone is insufficient before enqueueing:
  1. Inspect workflow runs and the `<!-- ci-build-plan -->` PR comment to confirm every platform or execution path the PR claims to fix actually ran rather than being skipped by PR matrix or path filters; if a claimed target platform was skipped, run the needed workflow check or escalate with that unconfirmed gap rather than enqueueing silently.
  2. Read every CI bot comment on the PR (including non-gating sections such as `<!-- cost-markers:start -->`), resolve author-fixable advisories in scope, or record an explicit disposition in the PR body or verification record.

## No silent termination

At convergence, report: rounds run, the confirmed-per-round trend, what was
applied, the blind cold-start final pass outcome, the pre-enqueue CI platform
coverage and bot-advisory disposition, and what remains
(accepted / deferred / escalated) with reasons. A loop that ends without stating
the remainder reads as "all clean" when it may not be.

---

## Relation to other rules and skills

- `fix-issue` step 5 is the per-PR instance: `audit-pr` is the reviewer, 3
  iterations is the cap, signature recurrence is the early exit, and the
  outer-boundary, cold-start final pass, and pre-enqueue CI coverage / advisory
  checks apply before declaring ready or enqueueing.
- `audit-pr` (`references/ci-gates.md`) surfaces skipped target platforms claimed
  by the PR and non-gating CI bot advisories alongside status checks.
- `queue-pr` verifies that each queued PR cleared the cold-start final pass and
  pre-enqueue CI coverage / advisory audit before running `--enqueue`.
- `dev-ref/REGRESSION_CHECKLIST.md` indexes the outer-boundary fix check against
  diff triggers.
- For multi-artefact or skill/rule authoring, the reviewer is typically an
  adversarial fan-out (review -> independent verify -> confirmed) and the same
  criterion applies.
- In autonomous or batch mode the loop MUST be bounded by the cap and escalate
  rather than spin, matching the "bounded loops" requirement in
  `autonomous-workflow.md`.
- Smaller units converge faster: keep the artefact under review right-sized
  (`work-sizing.md`).
- This rule (`blocking | major | minor | nit`) governs iterative diff and
  artefact review loops, whereas pinned-SHA whole-repository or subsystem audits
  follow `dev-ref/CODEBASE_AUDIT_PROTOCOL.md`. [decision: software maintainer, 2026-11-17]
