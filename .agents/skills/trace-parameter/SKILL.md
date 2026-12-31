---
name: trace-parameter
description: Trace one SUEWS configuration parameter from the YAML file to the model results. Answers, with source lines, when a run has to be given a value, when it calculates with it, what happens when it is left out, and whether the data model (read_when, required_when, default, limits) and the validation rules say the same. Use for questions such as "is this parameter needed with these options", "why does the check ask for it", "is this default sensible", and when a parameter, its declaration, its default or a rule on it is added, changed or doubted. One parameter per run; reports only.
argument-hint: PARAMETER [QUESTION]
---

# Trace one parameter

One run answers for one parameter. The data model says when a parameter must be given, when the model uses it and what is filled in when it is left out, and every check of a user's configuration rests on that. A wrong statement there gives wrong advice without any sign of it, so the conditions are worked out again here from the source alone (steps 1 to 5), and the values that the data model supplies are judged after that (step 6).

If you are given several parameters, or asked for a sweep, each parameter gets a run of its own, with a fresh agent where one is available. State which parameters were covered; never report a sample as full coverage. A parameter that sits on several surfaces is one parameter: report the surfaces together. Where their conditions or their declarations differ, write one answer block for each group that behaves alike.

This skill reads and reports. It does not edit the data model and commits nothing. A corrected declaration is a pull request of its own, opened when someone asks for it.

Not for: validating a user's YAML (`suews`), deciding a schema version bump (`schema-migration-checker`), or judging whether the equations themselves are right.

## What to ask, and how far to go

Give the YAML name or path (`wet_threshold`, `sites[].properties.z0m_in`) and, if there is one, the question. Without a question, do all the steps.

- "When is it needed, or used?", "why does the check ask for it?": steps 1 to 4, then step 5 if the answer is to be held against the check.
- "Is the declaration right?", after a change or before a rule relies on it: steps 1 to 5 and 7.
- "Is the default sensible?", "should the user give it?": steps 1 to 4 to learn where it is used, then step 6.

A question about one set of options (`with SPARTACUS and EHC`) is answered for that set first, but the conditions are still worked out in full: an answer read off one path is the usual way to miss another. Open the answer with one or two plain sentences that settle the question, then give the block. Say which steps were left out.

If a name fits several parameters, list the paths and ask which one, unless they are the same parameter on several surfaces.

## Two questions about the source, kept apart

- **Given**: in which runs does the model stop when the value is missing? Answer for the model itself, that is the bridge and the kernel. A default that the Python data model fills in first belongs to step 6.
- **Used**: in which runs does a result depend on the value?

They often differ. A reader can insist on a number that no calculation takes, and a calculation can take a value whose absence is filled by a default. Never answer one from the other.

A value that is only copied, printed or checked for its form is not used. A value that is replaced before anything reads it is not used. A value that stands in when a calculated one is invalid is a **fallback**: report it by itself, with the condition that brings it in, whether any setting can reach that condition, and whether the value then changes a result. Do not count it under **Used**.

## Work blind first

Until step 5, do not open what the data model says about the parameter (`src/supy/data_model/`), its tests, the documentation, or an earlier analysis. Comments and unit tests inside the source files are claims, not evidence, and the searches below will show you some of them: rest every line of the answer on the statement itself.

## Steps

### 1. Fix the scope

Write down the commit (as you were told it, if the tree has no git), the parameter with its YAML path, and the route: a fresh run from a YAML file, through the Rust bridge into the Fortran kernel. Say what differs for a run continued from a saved state if the parameter is part of a starting state.

### 2. List every place

Find every spelling: the YAML name, older names, the Rust member, the Fortran component, and each local name that it is given by `ASSOCIATE`, by assignment or as a dummy argument. `references/searches.md` lists where names hide. Names change between the layers in two ways, so search in two moves.

First, the older names. `src/suews_bridge/src/field_renames.rs` pairs them, and an old name can be an abbreviation that no search for the current one finds: `fraction_fossil_fuel_non_heating` in the YAML is `frfossilfuel_nonheat` to the reader in the bridge. Look the parameter up there before anything else.

Second, the underscores. `lenday_id` in the YAML is `len_day_id` in Rust. So search every name with a pattern that allows an underscore anywhere, here `l_?e_?n_?d_?a_?y_?i_?d`:

```bash
PATTERN=$(printf '%s' NAME | tr -d '_' | sed 's/./&_?/g; s/_?$//')
grep -rniE "$PATTERN" src/suews/src src/suews/ext_lib src/suews_bridge/src src/suews_bridge/c_api
grep -rniE "$PATTERN" src/supy --include=*.py --include=*.json --exclude-dir=data_model
```

Build the pattern again for each new spelling that turns up, until a round brings no new one. If no hit is a Fortran calculation or a parse in the bridge, assume that a spelling is still missing, not that the parameter is unused, and search one more round. If that finds none either, the answer in step 4 is `never`, with the searches made; in step 5, look whether the name was retired (kind `retire` in `core/field_names.tsv`).

Two kinds of place never spell the name, so follow them by hand: a value packed by position (`out[6]` in Rust, `flat(7)` in Fortran), and a copy of the whole structure that holds it (a snapshot taken before an iteration and put back in it).

Number the hits and give each one a class. No hit of these searches is left out; hits of one kind in one file may share a line if the count is given.

- `declares`: a declaration, a comment, a name table, test code
- `carries`: a copy, packing, printing, passing on under another name (then search that name too)
- `demands`: the run stops here if the value is missing
- `checks`: only the form or range is looked at
- `fallback`: read only where another value is missing or invalid
- `replaces`: the variable is given a new value here
- `calculates`: a result depends on it. A copy that only some options make (`IF (method == fixed) z0m = z0m_in`) belongs here, because that is where the value takes effect; follow the new name only far enough to see that a result is kept

Mark a hit that is not on the route of step 1, such as the old table loader. It is counted, and the answer does not rest on it.

### 3. Find the condition of each hit that matters

For every `demands`, `fallback`, `replaces` and `calculates`:

1. Collect every condition around the statement, then around each call that leads to it, up to the start of the run. Include early `RETURN`, `CYCLE` and `EXIT`, and the land-cover fraction (`sfr`) of the surface where it multiplies the result: a surface without area does not use its values.
2. Say what order the statements run in during the first time step, and in each pass where the step is iterated. If a `replaces` overwrites the given value itself, or the only copy of it, before every `calculates`, the given value is not used. A local variable that is set to zero and then receives the given value is not such a case.
3. Follow the result far enough to see that something is kept from it: a state, a flux or an output column. A result that is overwritten or never read is not a use, and neither is one that reaches only the `debug` output group; mention that one on the line `No effect`.
4. Any other input whose value makes the result zero or without effect, for example an irrigated fraction of zero, does not change **Used**; it goes on the line `No effect`. **Used** is stated in options, in `sfr`, and in the other conditions of item 1.

Cite `path::symbol:line` and quote the statement. If a condition cannot be settled by reading, write `open` and say what would settle it. Do not guess.

### 4. Write the answer, before looking at the declaration

```text
[trace-parameter] <YAML path>
Commit: <sha>   Route: <route>
Hits: <n> in all: <n> declares, <n> carries, <n> demands, <n> checks, <n> fallback, <n> replaces, <n> calculates
Given: always | never | when <options and areas>          <citation>
Used: always | never | when <options and areas>           <citation>
Fallback: none | when <condition>; reachable: yes | no | open; changes a result: yes | no | open   <citation>
No effect: none | when <another input has which value>      <citation>
Continued run: same | <what differs>                      <citation>
Limits the source relies on: <division, logarithm, comparison with another value>   <citation>
Open: <what could not be settled, and what would settle it>
```

The limits are candidates for rules, not rules. The source shows that a value of zero would be divided by; it rarely shows why one parameter ought to be smaller than another. That reason comes from a paper, and the analysis says so instead of making one up.

### 5. Compare

Now open the declaration. A field that says nothing itself takes its condition from its class or from the field that holds it, so do not read the condition off the field alone: ask the compiled graph (`compile_activation_graph()` in `src/supy/data_model/validation/read_conditions.py`, with `is_read` and `is_required`), at each option where the answer could change. Then search `src/supy/data_model/` for code that fills in, copies or overwrites the value before the run (a relation such as `core/building_facet_water.py`, a validator, the export): the blind part cannot see it, and it can make a value count that the bridge and the kernel alone would ignore. Then the checks on the value. Search the whole of `src/supy/data_model/` with the pattern of step 2 (`grep -rniE "$PATTERN" src/supy/data_model --include=*.py --include=*.yml --include=*.tsv`; the JSON files there are long single lines) and say where each check stands. Most are in `validation/catalogue/`, Python functions that decide by default, and in `rules/`, YAML rules that are read only with `SUEWS_VALIDATOR=graph`. Others are validators beside the fields in `core/` (`core/physics_orthogonal.py` is one) or structure checks in `validation/pipeline/`, and need not have an entry in the other two. A rule that judges the value in runs that do not use it is a difference, and a limit from step 4 that no rule holds is worth naming. Add one line for each of the two questions, and one for the rules:

```text
Declared given: <condition>   agrees | too wide | too narrow | open
Declared used: <condition>    agrees | too wide | too narrow | open
Rules on it: by default: none | <names>; with the graph: none | <names>; judged where the value is not used: no | <which>; limits without a rule: none | <which>
```

Do not change the answer of step 4 to fit. If the declaration knows something that the analysis missed, keep the first answer, go back to the source and add what was found, marked as found after comparing.

`src/supy/data_model/core/read_when.py` states what the declarations mean: `read_when` covers both questions in one condition and may be too wide where the source decides on something it cannot name, and `required_when` narrows it to **Given**. Report a difference by the two questions even where that definition permits it, and say that it does.

### 6. Judge what the data model gives

The source shows when a value is needed. It does not show who should supply it, or whether the number that stands in for a missing one is any good. Judge that here, and add:

```text
Supplied by: user | standard set | model | open  <reason and evidence>
Default: none | <value and unit>                 <citation>
Left out: the run stops | <value> is used | not needed here; the report says: nothing | a note | a warning
Default reasonable: yes | no | open | no default          <paper, page, table or equation>
Declared limits: none | <limits>; fit the source and the physical range: yes | no | open
Unit and description: agree with the use | <difference>
Finding: none | <what is wrong, in one sentence>
```

**Supplied by.** Ask two things: would two correct configurations of two different places give different numbers because the places differ, and could the person who sets up the site find the number, by measuring it, looking it up or asking?

- `user`: yes to both, for example the albedo of the buildings, a height, a population. Left out where it is used, the run should stop.
- `standard set`: it belongs to a scheme, or nobody setting up a site could find it, for example the parameters of the surface conductance. A published set applies when it is left out, and the report should name the set and its paper. One number for all surface types, where the paper gives one for each, is a finding.
- `model`: a physical constant, the same everywhere.
- `open`: the evidence points both ways. Give both sides; the domain owner in `MAINTAINERS.md` decides.

Do not take the answer from the default: that a number is there does not make it a constant.

**Left out.** Find out by trying, at a setting where the value is used (`--set PATH=VALUE` chooses it, with options as the YAML writes them, for example `--set 'model.physics.net_radiation={spartacus: {ldown: air}}' --set model.physics.storage_heat=ehc`; in the sample, SPARTACUS needs the second one). No kernel build is needed, so the script ends where the configuration is handed to the bridge. Where it prints `None` there, what happens next is the missing-key branch of the bridge that step 3 found: it stops, or puts in a number of its own.

The script takes the path as the YAML writes it:

```bash
PYTHONPATH=src python .agents/skills/trace-parameter/scripts/leave_out.py 'sites[0].properties.land_cover.grass.wet_threshold'
```

A value that the user has to supply, that the run uses, and that is filled in when it is left out is always a finding, however good the number: a necessary value is replaced and the run goes on. So is a standard set that is filled in without being named. Say how visible the replacement is in the report.

**Default reasonable.** The evidence is the paper behind the number or the formulation. Read the original and cite the page and the table, figure or equation. A reference beside the number in the code, the description or the sample is a claim until the paper has been read; if it could not be read, write `open` and name it. The sample configuration describes one site and justifies no default. If no paper is behind the number, say so. Never offer a better number without a source.

**Limits.** Compare the declared limits with the limits that step 4 found in the source (a value of zero that is divided by, say) and with what is physically possible.

This step finds and reports. How the data model should state it, and any change of a default, is a separate decision with a named owner.

### 7. Write each difference as a test row

A difference is worth more as a row that runs than as prose. The tables in `test/unit/test_read_conditions.py` hold them, and the comment above each table says what its rows mean:

- `_SOURCE_WITNESSES` (path, edits, read): what the source answers at a setting that the validator accepts; options are written here as code numbers or names, as the rows beside it do. `read` means **Used**, or the run stops when the value is missing. A row that fails is a wrong declaration.
- `_DECLARED_OVER_INCLUSIONS` (path, edits, premise, why): the declaration says read and the source does not, only because of a value that a condition cannot name. The row must pass.

A setting where the value has no effect only because of another input (`No effect` in step 4), but where leaving it out still stops the run, is no difference and gets no row.

Write the corrected declaration so that the stored condition is the one the code tests. A condition that differs by surface goes on that position (`read_when_fields` on the field that holds the surface, or the field of the subclass), not on the shared class. A sum lists its paths in the order the code adds them. A threshold that the code compares in single precision uses the helper `f32`.

Add the rows, and the corrected declaration, in a scratch copy only. No kernel build is needed, only `pytest` and the packages that `pyproject.toml` lists as dependencies:

```bash
PYTHONPATH=src python -m pytest test/unit/test_read_conditions.py -q -k "declarations_give or over_inclusions or refuses_fails"
```

With the correction in place the rows that failed must pass, and every other row must still pass. One exception: a declaration that is made narrower can fail a row of `_DECLARED_OVER_INCLUSIONS`, and that row then moves to `_SOURCE_WITNESSES`. Then run the test files that name the parameter or a rule that uses it (`grep -rlE NAME test/unit`, with the older names too), because a rule may judge a value only where it is declared as read. A test that fails there is reported with its cause, not repaired. Give the rows and both results in the report. A row shows what the declaration answers at a setting that the validator accepts; what the source does there still rests on reading, so do not call it observed or confirmed. A difference that no table can hold is reported in words: **Given** and **Used** differing under one condition, or a wrong `required_when`.

## Second reader

An answer is confirmed only when a fresh agent, given this skill, the commit and the parameter, but neither the first answer nor the declaration, comes to the same **Given**, **Used** and **Fallback**. For step 6 the second reader is told neither the first judgement nor its papers, and has to come to the same **Supplied by** and **Default reasonable**. Where the two differ, neither wins by default: read the disputed statement again, and take what remains open to the domain owner in `MAINTAINERS.md`.

## When to run it again

When a cited statement, or a condition around it, changes. The citations are the list of places to watch. Step 6 is done again when the default, the limits or the paper behind them changes.
