---
paths:
  - src/supy/data_model/validation/**/*
  - src/supy/data_model/core/**/*.py
  - .github/ISSUE_TEMPLATE/validation-rule.md
---

# Validation Rules: Specified in Words, Implemented by Agents

How a configuration check (a validator rule, or a cross-field check the validator runs) is specified, implemented and confirmed.
A person states the rule in plain language on an issue; an agent writes the check; the person confirms the check does what the words say without reading the code. [decision: software maintainer, 2026-12-04]
This is a decision (Ting Sun, 4 December 2026): checks written straight into code drifted from their stated intent with nobody able to tell, and the person who knows the science should not have to read the code to know what a check does. It is overturned if issues written this way routinely fail to pin down the check, so that implementing pull requests keep going back to the author.

---

## Where a rule starts

- A new check, or a change to which configurations an existing check accepts or rejects, starts from an issue opened with `.github/ISSUE_TEMPLATE/validation-rule.md`. [decision: software maintainer, 2026-12-04]
- The issue's "What the rule says", "When it applies", severity and examples are the specification. Where the issue and the code disagree, the issue wins until its author amends it. [decision: software maintainer, 2026-12-04]
- A refactor that leaves every check's accepts and rejects unchanged, shown by the validator parity snapshot, needs no such issue. [decision: software maintainer, 2026-12-04]

## What the implementing pull request carries

1. **The issue's examples as tests, verbatim.** Each "must pass" and "must fail" configuration becomes a test that goes through a public entry point (`validate_config` or `suews validate`), following the level taxonomy in `.claude/rules/tests/patterns.md` ("Test Placement"). [procedure: Principle 1]
2. **Independent counter-examples.** A reviewer from a different model family than the implementing agent, given the issue text alone (not the diff, not the tests, not the implementer's reading), writes further passing and failing configurations. The check must classify each as the issue says, and these cases are added as tests too. A case the issue does not settle goes back to the issue author as a question; it is not settled in the code. [procedure: Principle 1, 2]
3. **The words beside the condition.** The pull request body quotes "What the rule says" and, next to it, states in words the condition the code actually checks, including what it does with missing, null and sentinel values. The issue author (or, when the author cannot be reached, the domain owner in `MAINTAINERS.md`) confirms that the two match before merge. [procedure: Principle 2]
4. **The words in the catalogue.** The rule's `RuleMetadata` carries the issue's "What the rule says" as `description` and "When it applies" as `when_description`, so that the plain statement travels with the check. [decision: software maintainer, 2026-12-04]

## Recognising a miss

- From a diff (reviewers): a change under `src/supy/data_model/validation/`, or to a cross-field validator in `src/supy/data_model/core/`, that changes which configurations are accepted or rejected, with no linked validation-rule issue; or a registered rule whose `RuleMetadata.description` is empty. [procedure: Principle 1]
- From the agent's own actions: before writing or changing the condition of a check, find the validation-rule issue that specifies it; if there is none, draft one for the person to confirm instead of choosing the condition yourself. [procedure: Principle 2]
