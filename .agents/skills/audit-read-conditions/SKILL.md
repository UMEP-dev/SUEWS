---
name: audit-read-conditions
description: Check one SUEWS configuration parameter at a time against the model source. Works out from the source alone when a run has to be given a value and when it calculates with it, accounts for every place that names the parameter, then compares the answer with what the data model declares (read_when, required_when) and writes each difference as rows for the read-conditions test. Use when a parameter or its declaration is added, changed or doubted, or when a source line that it rests on has changed.
argument-hint: PARAMETER
---

# Audit read conditions, one parameter at a time

One run answers for one parameter. The data model says when a parameter must be given and when the model uses it, and every check of a user's configuration rests on that. A wrong statement there gives wrong advice without any sign of it, so the statement is worked out again here from the source alone.

If you are given several parameters, or asked for a sweep, each parameter gets a run of its own, with a fresh agent where one is available. State which parameters were covered; never report a sample as full coverage. A parameter that sits on several surfaces is one parameter: report the surfaces together, and say where they differ.

This skill reads and reports. It does not edit the data model and commits nothing. A corrected declaration is a pull request of its own, opened when someone asks for it.

Not for: validating a user's YAML (`suews`), deciding a schema version bump (`schema-migration-checker`), or judging whether the physics is right.

## Two questions, kept apart

- **Given**: in which runs does the model stop when the value is missing? Answer for the model itself, that is the bridge and the kernel. A default that the Python data model fills in first belongs to step 5.
- **Used**: in which runs does a result depend on the value?

They often differ. A reader can insist on a number that no calculation takes, and a calculation can take a value whose absence is filled by a default. Never answer one from the other.

A value that is only copied, printed or checked for its form is not used. A value that is replaced before anything reads it is not used. A value that stands in when a calculated one is invalid is a **fallback**: report it by itself, with the condition that brings it in whether any setting can reach that condition, and whether the value then changes a result. Do not count it under **Used**.

## Work blind first

Until step 5, do not open what the data model says about the parameter (`src/supy/data_model/`), its tests, the documentation, or an earlier audit. Comments and unit tests inside the source files are claims, not evidence: read the statement itself.

## Steps

### 1. Fix the scope

Write down the commit (as you were told it, if the tree has no git), the parameter with its YAML path, and the route: a fresh run from a YAML file, through the Rust bridge into the Fortran kernel. Say what differs for a run continued from a saved state if the parameter is part of a starting state.

### 2. List every place

Find every spelling: the YAML name, older fused names, the Rust member, the Fortran component, and each local name that it is given by `ASSOCIATE`, by assignment or as a dummy argument. `references/searches.md` lists where names hide. Names change between the layers: `lenday_id` in the YAML is `len_day_id` in Rust, and a search for the first never finds the second. So start with a pattern that allows an underscore anywhere, here `l_?e_?n_?d_?a_?y_?i_?d`, then search each spelling that turns up:

```bash
PATTERN=$(printf '%s' NAME | tr -d '_' | sed 's/./&_?/g; s/_?$//')
grep -rniE "$PATTERN" src/suews/src src/suews/ext_lib src/suews_bridge/src src/suews_bridge/c_api
grep -rniE "$PATTERN" src/supy --include=*.py --include=*.json --exclude-dir=data_model
```

Two kinds of place never spell the name, so follow them by hand: a value packed by position (`out[6]` in Rust, `flat(7)` in Fortran), and a copy of the whole structure that holds it (a snapshot taken before an iteration and put back in it).

Number the hits and give each one a class. No hit is left out; hits of one kind in one file may share a line if the count is given.

- `declares`: a declaration, a comment, a name table, test code
- `carries`: a copy, packing, printing, passing on under another name (then search that name too)
- `demands`: the run stops here if the value is missing
- `checks`: only the form or range is looked at
- `fallback`: read only where another value is missing or invalid
- `replaces`: the variable is given a new value here
- `calculates`: a result depends on it. A copy that only some options make (`IF (method == fixed) z0m = z0m_in`) belongs here, because that is where the value takes effect; follow the new name only far enough to see that a result is kept

Mark a hit that is not on the route of step 1, such as the old table loader, and leave it out of the answer.

### 3. Find the condition of each hit that matters

For every `demands`, `fallback`, `replaces` and `calculates`:

1. Collect every condition around the statement, then around each call that leads to it, up to the start of the run. Include early `RETURN`, `CYCLE` and `EXIT`, and area fractions that multiply the result by zero.
2. Say what order the statements run in during the first time step, and in each pass where the step is iterated. If a `replaces` comes before every `calculates`, the given value is not used.
3. Follow the result far enough to see that something is kept from it: a state, a flux or an output column. A result that is overwritten or never read is not a use.

Cite `path::symbol:line` and quote the statement. If a condition cannot be settled by reading, write `open` and say what would settle it. Do not guess.

### 4. Write the answer, before looking at the declaration

```text
[read-conditions] <YAML path>
Commit: <sha>   Route: <route>
Hits: <n> in all: <n> declares, <n> carries, <n> demands, <n> checks, <n> fallback, <n> replaces, <n> calculates
Given: always | never | when <options and areas>          <citation>
Used: always | never | when <options and areas>           <citation>
Fallback: none | when <condition>; reachable: yes | no | open; changes a result: yes | no | open   <citation>
Continued run: same | <what differs>                      <citation>
Limits the source relies on: <division, logarithm, comparison with another value>   <citation>
Open: <what could not be settled, and what would settle it>
```

The limits are candidates for rules, not rules. The source shows that a value of zero would be divided by; it rarely shows why one parameter ought to be smaller than another. That reason comes from a paper, and the audit says so instead of making one up.

### 5. Compare

Now open the declaration, and note any default that the data model fills in for a missing value. Add one line for each of the two questions:

```text
Declared given: <condition>   agrees | too wide | too narrow | open
Declared used: <condition>    agrees | too wide | too narrow | open
```

Do not change the answer of step 4 to fit. If the declaration knows something that the audit missed, keep the first answer, go back to the source and add what was found, marked as found after comparing.

`src/supy/data_model/core/read_when.py` states what the declarations mean: `read_when` covers both questions in one condition and may be too wide where the source decides on something it cannot name, and `required_when` narrows it to **Given**. Report a difference by the two questions even where that definition permits it, and say that it does.

### 6. Write each difference as a test row

A difference is worth more as a row that runs than as prose. The tables in `test/unit/test_read_conditions.py` hold them, and the comment above each table says what its rows mean:

- `_SOURCE_WITNESSES` (path, edits, read): what the source answers at a setting that the validator accepts. A row that fails is a wrong declaration.
- `_DECLARED_OVER_INCLUSIONS` (path, edits, premise, why): the declaration says read and the source does not, only because of a value that a condition cannot name. The row must pass.

Add the rows, and the corrected declaration, in a scratch copy only. No kernel build is needed:

```bash
PYTHONPATH=src python -m pytest test/unit/test_read_conditions.py -q -k "declarations_give or over_inclusions or refuses_fails"
```

With the correction in place the rows that failed must pass, and every other row must still pass. Give the rows and both results in the report. A difference that no table can hold, such as **Given** and **Used** differing under one condition, is reported in words.

## Second reader

An answer is confirmed only when a fresh agent, given this skill, the commit and the parameter, but neither the first answer nor the declaration, comes to the same **Given**, **Used** and **Fallback**. Where the two differ, neither wins by default: read the disputed statement again, and take what remains open to the domain owner in `MAINTAINERS.md`.

## When to run it again

When a cited statement, or a condition around it, changes. The citations are the list of places to watch.
