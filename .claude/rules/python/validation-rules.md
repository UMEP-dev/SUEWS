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

- A check's behaviour is what it applies to, what it reports and how severely, whether it blocks the run, and what correction it proposes or applies. A new check, or a change to any of these for an existing check, starts from an issue that carries the sections of `.github/ISSUE_TEMPLATE/validation-rule.md`. [decision: software maintainer, 2026-12-04]
- Which issue carries them: a new check, or a deliberate change to what a check is meant to do, is opened with that template. A check that does not do what its stated rule says is a bug and is reported with `.github/ISSUE_TEMPLATE/bug_report.md`; when fixing it changes the check's behaviour, the bug issue (or an approved child issue under `.claude/rules/work-sizing.md`) gains the template's sections in a comment confirmed by the specification's owner (below), rather than a second issue being opened. [decision: software maintainer, 2026-12-04]
- The issue's "What the rule says", "When it applies", severity and examples are the specification. Where the issue and the code disagree, the issue wins until the specification's owner amends it. [decision: software maintainer, 2026-12-04]
- The specification's owner is the issue's author; when the author cannot be reached, the domain owner in `MAINTAINERS.md` for the module the check belongs to, or a maintainer where that module has no owner. Whoever acts in the author's place records on the issue that they do so and why. Everything below that asks the author to confirm, amend or answer asks the specification's owner. [decision: software maintainer, 2026-12-04]
- Writing the specification is not the authority to settle a dispute about it. When the specification's owner and the domain owner disagree on what a check should do, the domain owner decides, or a maintainer where the module has no owner, and a disputed scientific question goes to the science maintainer, as `AGENTS.md` (Principle 2) and `MAINTAINERS.md` say. The decision is recorded on the issue and the issue is amended to match it. [procedure: Principle 2]
- A refactor needs no such issue when its diff changes no part of any check's behaviour as defined above, including what it reports (its finding codes and messages) as well as its condition, severity, blocking and correction (the reviewer reads every changed condition and finding to confirm this), and a reproducible comparison stated in the pull request, such as the validator parity snapshot (`python test/validator_parity_corpus.py`), shows no change. The comparison is supporting evidence limited to the configurations it covers; it does not prove that no other configuration changes. [decision: software maintainer, 2026-12-04]

## How the examples run

- Each example is a change to the packaged sample configuration (`src/supy/sample_data/sample_config.yml`): the YAML paths it sets and their values, the paths it removes, and the mode (`public` or `dev`) where it matters. Setting a path replaces the value there and nothing else; a list (such as `sites`) is replaced only when the example gives the whole list, and an entry of it is addressed by its index. Removing a path deletes the key, which is not the same as setting it to `null`. The sample is the baseline so that an example reaches the rule it is about instead of failing on something unrelated. [decision: software maintainer, 2026-12-04]
- "Must pass" means the rule reports nothing for that configuration. "Must fail" means the rule reports its finding, with the severity the issue states (and, for a proposed fix, the value it proposes); for a warning or a note the run may still go ahead. A test asserts each part of the behaviour the issue specifies, not only the overall verdict: the rule's own finding (its code, severity and the content of its message that the issue gives), whether the run is blocked, and, for a correction, the value proposed or, where the rule applies it, the corrected value in the updated configuration. [decision: software maintainer, 2026-12-04]

## What the implementing pull request carries

1. **The issue's examples as tests, verbatim.** Each "must pass" and "must fail" configuration becomes a test that goes through a public entry point (`validate_config` or `suews validate`), following the level taxonomy in `.claude/rules/tests/patterns.md` ("Test Placement"). [procedure: Principle 1]
2. **Independent counter-examples.** A reviewer from a different model family than the implementing agent, given the issue text alone (not the diff, not the tests, not the implementer's reading), writes further passing and failing configurations. The check must classify each as the issue says, and these cases are added as tests too. A case the issue does not settle goes back to the specification's owner as a question; it is not settled in the code. [procedure: Principle 1, 2]
3. **The words beside the condition.** The pull request body quotes "What the rule says" and, next to it, states in words the condition the code actually checks, including what it does with missing, null and sentinel values, and what follows when the condition holds: the finding it reports, whether that blocks the run, and any correction it proposes or applies. The specification's owner confirms that the two match before merge. [procedure: Principle 2]
4. **The words in the catalogue.** A catalogued rule's `RuleMetadata` carries the issue's "What the rule says" as `description` and "When it applies" as `when_description`, so that the plain statement travels with the check and into the generated rulebook (`docs/generate_rulebook_rst.py`). A check with no catalogue entry (a cross-field validator in `src/supy/data_model/core/`, or an engine guard) gains one in the same pull request where it can; where it cannot yet, its docstring quotes the two statements and the pull request says why it is not catalogued. [decision: software maintainer, 2026-12-04]

## Recognising a miss

- From a diff (reviewers): a change under `src/supy/data_model/validation/`, or to a cross-field validator in `src/supy/data_model/core/`, that changes what a check applies to, reports, blocks or corrects, with no linked issue carrying the validation-rule sections; or a rule the diff adds, or whose behaviour it changes, with an empty `RuleMetadata.description`. Existing rules with an empty description that the diff leaves unchanged in behaviour are deferred to their next behavioural change, not repaired in passing. [procedure: Principle 1]
- From the agent's own actions: before writing or changing the condition, severity or correction of a check, find the issue that specifies it; if there is none, draft one for the person to confirm instead of choosing the condition yourself. [procedure: Principle 2]
