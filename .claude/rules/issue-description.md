# Issue Descriptions

GitHub issues exist to frame a problem, goal, context, scope, or acceptance criteria before implementation or discussion; every issue opened on `UMEP-dev/SUEWS` (by a person or coding agent) follows this rule. [decision: software maintainer, 2026-12-03]

---

## Match an issue template

Every new GitHub issue opened on `UMEP-dev/SUEWS` MUST use the matching template in `.github/ISSUE_TEMPLATE/` (check each template file for its frontmatter labels and section layout): [decision: software maintainer, 2026-12-03]

- `.github/ISSUE_TEMPLATE/bug_report.md` -- software, physics, validator, or CLI bugs. [decision: software maintainer, 2026-12-03]
- `.github/ISSUE_TEMPLATE/docs-issue-report.md` -- documentation bugs or gaps. [decision: software maintainer, 2026-12-03]
- `.github/ISSUE_TEMPLATE/feature_request.md` -- new features or enhancements. [decision: software maintainer, 2026-12-03]
- `.github/ISSUE_TEMPLATE/general.md` -- dev tasks, maintenance, umbrellas, refactoring, CI, or discussions. [decision: software maintainer, 2026-12-03]
- `.github/ISSUE_TEMPLATE/release-checklist.md` -- releases. [decision: software maintainer, 2026-12-03]
- `.github/ISSUE_TEMPLATE/validation-rule.md` -- a new configuration check, or a deliberate change to what an existing check is meant to do; a check that misbehaves against its stated rule stays a bug report (`.claude/rules/python/validation-rules.md`, "Where a rule starts"). [decision: software maintainer, 2026-12-04]

Child sub-issues created under a maintainer-approved decomposition table follow `general.md` through the child template in `.claude/rules/work-sizing.md` ("Canonical decomposition table and child template"), with the approved Done line as their acceptance criterion. [decision: software maintainer, 2026-12-13] Maintainer-ready rewrites or minimal maintainer summaries preserve the original report under `.agents/skills/triage-issue/references/rewrite-template.md`. [decision: software maintainer, 2026-12-03]

---

## Keep issues separate from pull requests

NEVER apply pull-request description conventions (`.claude/rules/pr-description.md`: `## Why`, `## What to change`, `## What changed`, `## How to review`, `## Verification`, or a bare `Refs #N` lead line) when drafting or editing newly authored issue prose. [decision: software maintainer, 2026-12-03] (origin: `#2161`, `#2165`, `#2187`, `#2188`, `#2448`, `#2491`, `#2507`; recognised from drafted or edited issue bodies before `gh issue create` or a body-modifying `gh issue edit` and during `/triage-issue`).

An issue frames what needs to be solved, decided, or built using the chosen template's structure (`**Heading**` sections for `bug_report.md`, `docs-issue-report.md`, `feature_request.md`, `general.md`, and `validation-rule.md`; the `##` checklist sections for `release-checklist.md`; or the original-report format in `.agents/skills/triage-issue/references/rewrite-template.md`), whereas a PR explains what changed and how it was verified (`.claude/rules/pr-description.md`). [decision: software maintainer, 2026-12-03; amended 2026-12-13, 2026-12-16]

---

## Outward and formatting rules

- **Check for near-duplicates first:** Search existing open and closed issues (`gh issue list --repo UMEP-dev/SUEWS --state all --limit 50` or a targeted query) before opening a new issue, and skip near-duplicates. [procedure: Principle 1, 3]
- **Format GitHub Markdown as one line per paragraph:** In issue bodies and issue comments, do not hard-wrap prose mid-sentence or break sentences across single newlines inside a paragraph (`.claude/rules/pr-description.md`, "Writing principles"). [decision: software maintainer, 2026-12-03]
- **Keep outward text public-safe:** Apply the outward privacy invariant in `.claude/rules/autonomous-workflow.md` ("Gating model"). [procedure: Principle 2]
- **Apply tiered labels and respect the creation gate:** Assign `1-*`, `2-*`, `3-*`, and `4-*` labels per `.claude/rules/labels.md`, and respect the human gate on creating issues or parent/child links in `.claude/rules/autonomous-workflow.md` ("Gating model"). [procedure: Principle 2]

---

## Where this is checked

- **Before `gh issue create` or a body-modifying `gh issue edit`:** Agents verify alignment of newly authored body text with the chosen template (for decomposition children, the child template in `.claude/rules/work-sizing.md`; for rewrites, `.agents/skills/triage-issue/references/rewrite-template.md`), absence of the PR-style headings listed in "Keep issues separate from pull requests" above in newly authored prose while leaving any preserved original report untouched, duplicate check, one-line-per-paragraph formatting, public-safe text, and tiered labels; metadata-only edits (such as labels or title updates that leave the body unchanged) are exempt from body-format checks. [procedure: Principle 1, 2, 3]
- **During `/triage-issue`:** Flag PR-framed or untemplated issues for a template-aligned rewrite or maintainer summary, preserving the original report verbatim per `.agents/skills/triage-issue/references/rewrite-template.md`. [procedure: Principle 1, 2]

---

## Related

- `.github/ISSUE_TEMPLATE/` -- directory holding the six `.md` issue templates listed above. [fact: ls .github/ISSUE_TEMPLATE/*.md]
- `.claude/rules/pr-description.md` -- pull request descriptions (for PRs only, not issues). [decision: software maintainer, 2026-12-03]
- `.claude/rules/labels.md` -- four-tier issue and PR label hierarchy. [fact: git grep -n "four-tier hierarchy" .claude/rules/labels.md]
- `.claude/rules/work-sizing.md` -- "A right-sized issue" and "Canonical decomposition table and child template". [fact: git grep -n "A right-sized issue\|Canonical decomposition table" .claude/rules/work-sizing.md]
- `.claude/rules/autonomous-workflow.md` -- human gate on creating issues and public-safe privacy invariant. [fact: git grep -n "Creating issues, or creating or removing parent/child links\|Privacy is a hard invariant" .claude/rules/autonomous-workflow.md]
