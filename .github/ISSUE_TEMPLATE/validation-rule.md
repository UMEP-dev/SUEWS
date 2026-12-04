---
name: Validation rule
about: Propose a new configuration check, or a change to an existing one, in plain language
title: 'Validation rule: '
labels: 1-feature, 2-infra:input
assignees: ''

---

<!-- Write the rule in words. You do not need to write code: the check is implemented from this issue, and its tests are built from your examples. -->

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
At least one minimal YAML fragment that satisfies the rule.

```yaml

```

**Configurations that must fail**
At least one minimal YAML fragment that breaks the rule, with the message a user should see.

```yaml

```

**Edge cases**
How the rule treats a missing value, `null`, a sentinel such as `-999`, several sites, and an inactive scheme, where these matter.

**How this issue becomes a check** (do not edit)
- The examples above become the rule's tests as written.
- A reviewer from a different model family writes further passing and failing configurations from the text of this issue alone, without seeing the code, and the check must classify them as this issue says.
- The rule's catalogue entry carries the "What the rule says" text, and the pull request shows that text beside the condition the code checks. The issue author reads it back and confirms they match before the pull request merges.
