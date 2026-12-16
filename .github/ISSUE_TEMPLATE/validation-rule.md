---
name: Validation rule
about: Propose a new configuration check, or a change to an existing one, in plain language
title: 'Validation rule: '
labels: '1-feature,2-infra:input'
assignees: ''

---

<!-- Write the rule in words. You do not need to write code: the check is implemented from this issue, and its tests are built from your examples. Use this template for a new check, or to change what an existing check is meant to do. A check that does not do what its rule already says is a bug: use the bug report template instead. -->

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

**Proposed fix**
Should the validator propose a corrected value? If so, say which value, and whether it may be applied without asking the user. Otherwise write "none".

If any of this should differ between validator settings (for example `--mode dev`), say how.

**Configurations that must pass**
At least one example the rule applies to and reports nothing for. Write each example as a change to the packaged sample configuration (`src/supy/sample_data/sample_config.yml`): the YAML paths you set and their values, and under `remove:` any paths to delete (deleting a key is not the same as setting it to `null`). Address a site by its index, such as `sites[0]`; a list is replaced only if you give the whole list. An example runs in `public` mode with forcing checks off and fixes only suggested; if it needs other settings, such as `--mode dev` or `--science-fixes apply`, say so beside it.

```yaml
# Format only (replace with your own):
# set:
#   model.physics.stebbs.enabled: true
#   sites[0].properties.lat.value: 51.5
# remove:
#   - sites[0].properties.lng
```

**Configurations that must fail**
At least one example, written the same way, for which the rule reports its finding. For each, give what the message must tell the user (the wording can be refined), whether this finding stops the run, and for a proposed fix the value. For a warning or a note, "fail" means the finding appears; the run may still go ahead. Describe only what this rule reports, not other findings the same configuration may cause.

```yaml

```

**Configurations where the rule does not apply**
Unless the rule applies always, at least one example, written the same way, where the switch in "When it applies" is off, so the rule is skipped and reports nothing.

```yaml

```

**Edge cases**
How the rule treats a missing value, `null`, a sentinel such as `-999`, several sites, and an inactive scheme, where these matter.

**How this issue becomes a check** (do not edit)
- The examples above become the rule's tests as written. If the code cannot give an example the outcome written here, or the tests need a case this issue does not give, you are asked; the example is not changed to fit the code.
- A fresh reviewer, working from the text of this issue alone and without seeing the code, writes further examples that must pass, must fail or do not apply, and the check must give them the outcome this issue implies.
- The rule's entry in the generated validation rulebook carries the "What the rule says" and "When it applies" text, and the pull request shows that text beside the condition the code checks. The person who wrote or confirmed these sections reads it back and confirms they match before the pull request merges. If that person cannot be reached, or disagrees with a maintainer about what the check should do, who acts or decides follows `MAINTAINERS.md` and is recorded here (see `.claude/rules/python/validation-rules.md`).
