---
name: Validation rule
about: Propose a new configuration check, or a change to an existing one, in plain language
title: 'Validation rule: '
labels: 1-feature, 2-infra:input
assignees: ''

---

<!-- Write the rule in words. You do not need to write code: the check is implemented from this issue, and its tests are built from your examples. A check that does not do what its rule already says is a bug: use the bug report template instead. If this issue corrects a check rather than adding one, a maintainer relabels it 1-bug. -->

**What the rule says**
One or two sentences a SUEWS user would understand. Example: "When STEBBS is on, the heating setpoint of each building must be below its cooling setpoint."

**When it applies**
The settings that switch the rule on, such as an enabled scheme or sites with buildings. Write "always" if it always applies.

**Why it holds**
The physical or software reason. Give a reference, or the model routine that would fail or misbehave without it, if you know one.

**Severity**
Tick one.
- [ ] Error: the run must not go ahead.
- [ ] Warning: the run can go ahead, but the result is suspect.
- [ ] Note: information only.
- [ ] Proposed fix: the validator proposes a corrected value (and applies it with `--science-fixes apply`). Say which value below.

**Configurations that must pass**
At least one example the rule applies to and reports nothing for. Write each example as a change to the packaged sample configuration (`src/supy/sample_data/sample_config.yml`): the YAML paths you set and their values, and under `remove:` any paths to delete (deleting a key is not the same as setting it to `null`). Address a site by its index, such as `sites[0]`. Say if it needs `--mode dev`.

```yaml

```

**Configurations that must fail**
At least one example, written the same way, for which the rule reports its finding, with the message a user should see. For a warning or a note, "fail" means the finding appears; the run may still go ahead.

```yaml

```

**Configurations where the rule does not apply**
Unless the rule applies always, at least one example, written the same way, where the switch in "When it applies" is off, so the rule is skipped and reports nothing.

```yaml

```

**Edge cases**
How the rule treats a missing value, `null`, a sentinel such as `-999`, several sites, and an inactive scheme, where these matter.

**How this issue becomes a check** (do not edit)
- The examples above become the rule's tests as written.
- A fresh reviewer, working from the text of this issue alone and without seeing the code, writes further configurations that must pass, must fail or do not apply, and the check must classify them as this issue says.
- The rule's entry in the generated validation rulebook carries the "What the rule says" and "When it applies" text, and the pull request shows that text beside the condition the code checks. The issue author (or, if the author cannot be reached, the person who signs off the module under `MAINTAINERS.md`, recording on this issue that they act in the author's place) reads it back and confirms they match before the pull request merges. If the author and that person disagree about what the check should do, the person who signs off the module decides and records the decision here; a disputed scientific question goes to the science maintainer.
