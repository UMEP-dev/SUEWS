---
name: audit-read-conditions
description: Check the read conditions declared on SUEWS schema fields (read_when) against what the model source actually reads, in the Python data model, the Rust bridge, the Fortran kernel and Python consumers. Use when a PR adds or changes a read_when declaration, changes a consumer of a config field, when the validator engine and the Phase A pre-check disagree on a field, or for a maintenance sweep. Read-only; reports, never edits or posts.
---

# Audit Read Conditions

A schema field is not always read: whether it is depends on model switches and
sometimes on site data. Those conditions are declared on the schema
(`json_schema_extra["read_when"]`, gh#2672). A declaration is a claim, and the
source it describes moves. This skill checks declarations, and the validator's
own activation predicates, against the code that consumes each field, and
reports where they agree and where they do not, path by path. It is read-only:
it never edits a declaration, the source, a test or a fixture, and never posts.

Origin: the source adjudication of the nine field families on which the
validator engine and the Phase A pre-check disagreed (gap ledger of gh#2665,
6 Dec 2026), and two cold reviews of this skill, which found that each of that
adjudication's family-level verdicts could hide a disagreement on some path.
The code patterns that misled it are in `references/traps.md`; the verdicts
are not kept here, because a verdict about a field is a claim about one
revision and belongs in the report that makes it. The skill was requested by
the software maintainer for future maintenance.

## When to use

- A PR adds, changes or removes a `read_when` (or presence) declaration.
- A PR changes a consumer of a config field: a Fortran gate or call site, a
  bridge parse, a field rename, or a Python consumer outside the bridge.
- The engine predicate and the Phase A pre-check disagree on a field.
- A periodic sweep. State the sample and its bound; never report a sample as
  full coverage.

Not for: validating a user's YAML (`suews`), deciding a schema version bump
(`schema-migration-checker`), or judging whether the physics is right.

## Definitions (fix these before reading any code)

For one field path, one entry point and one setting (the switches and site
data that matter), record these facts separately:

- **A, output sensitivity**: some admissible change to the supplied value
  changes at least one named output column, diagnostic columns included.
- **B, bridge presence**: omitting the field makes the bridge load fail.
- **U, upstream rejection**: the Python data model or validator rejects the
  omission or the value before the bridge sees it. U is reported; it is not a
  read.
- **C, form check**: a supplied value of the wrong type, range or length
  raises. C alone is not a read. A form check can itself be gated, so record
  where it runs rather than assuming every setting.

The field is **read** when A or B holds. Report A and B, not only their
union: a value the bridge demands and the kernel then discards (B without A)
and a value that changes output but may be omitted (A without B) are
different findings. The **read layer** is the condition for A or B; the
**presence layer** is the condition for B. The schema key for the presence
layer is set by the PR that introduces it; until then report presence in the
record only.

Name the contract each declared side claims at the pinned revision, from its
own docstring. At gh#2678 the `read_when` declarations state that they mirror
the validator engine's activation, not the kernel. A declaration can then
match its stated contract and still disagree with source: report both.

## Inputs

- Scope: one path pattern, a family (a class and its subclasses, or one gate),
  the declarations a diff touches, or a sweep sample.
- Revision: a commit SHA. Every finding is tied to it.

## Procedure

Work in a detached worktree of the pinned commit, so a moving branch cannot
change the answer:

```bash
git fetch origin <ref> && git worktree add --detach /tmp/rc-<sha> <sha>
```

### 1. Name the entry points

A field can be loaded by more than one route. For the fields in scope, list
the routes that reach them and say which ones the findings cover:

- The Python in-process run: data model validation, `validate_for_engine()`
  (`src/supy/data_model/core/config.py`), then
  `src/supy/_run_rust.py::_grid_config_jsons` (one JSON document per site,
  native grid IDs) into the bridge.
- File export for the engine: `src/supy/_run_rust.py::config_to_engine_yaml`,
  which differs from the in-process route (it fills an omitted output
  directory, for example).
- The standalone engine CLI (`src/suews_bridge/src/main.rs`), which calls
  `load_run_config` on a YAML file with no Python validation in front.
- The validator's own transformations, where a route uses them: Phase B's
  planned adjustments
  (`validation/pipeline/phase_b.py::adjust_model_dependent_nullification`)
  can remove or replace values before anything downstream reads them. Record
  what the planner keeps, replaces or removes for the fields in scope.
- A run continued from a checkpoint (`src/suews_bridge/src/sim.rs`), which
  loads the YAML and then applies saved state; this matters for any
  `initial_states` field.
- Any route that has appeared since (grep the bridge's `pyfunction`s and the
  `run_suews*` calls).

Say where omission is tested (public YAML through Python, or resolved YAML
straight into the bridge) and whether the trace covers a fresh run, a restart
or both.

### 2. Read the declared side

First check what exists at the pinned commit:

```bash
git ls-files src/supy/data_model/core/read_when.py \
  src/supy/data_model/validation/read_conditions.py
```

If the declarations exist, compile them (no kernel build needed; the data
model needs `pydantic`, `numpy`, `pandas`, `pyyaml` and `pytz`). The format
and how declarations compose are documented in the module docstring of
`read_when.py`, and what an unreadable switch evaluates to in the docstring of
`ActivationGraph.is_read`; read them there.

```bash
PYTHONPATH=src python -c "
from supy.data_model.validation.read_conditions import compile_activation_graph
g = compile_activation_graph()
for p, n in g.nodes.items():
    if p.endswith('<field>'):
        print(p, n.condition, n.site.name if n.site else None,
              n.override.name if n.override else None)
"
```

Record per path pattern the effective condition, the declaration site, and
any per-child override.

While the validator carries its own activation predicates, also record, for
each of the engine (`src/supy/data_model/validation/engine.py`,
`_is_live_model_field_inactive`, `_is_live_model_entirely_inactive`, and the
shape walker that calls them) and the Phase A pre-check
(`src/supy/data_model/validation/pipeline/phase_a.py::_is_phase_a_field_inactive`):

- the predicate's answer for the path and setting;
- whether the walker reaches the path at all (an Optional parent that is
  supplied is still traversed, and its children can be rejected);
- what that side does when the field is omitted.

Do not summarise an Optional field as "the engine has no opinion" without
these three facts, and record reachability per setting: a walker that skips
an ancestor block never asks about the leaves under it. If the declarations do
not exist at the pinned commit, the predicates are the declared side; say that
the comparison covers them and not the Phase B planner. If the predicates have
been removed, skip them.

### 3. List every spelling

A field reaches the bridge and the kernel under more than one name. Collect:

- the public YAML name and its legacy fused names
  (`src/supy/data_model/core/field_renames.py`,
  `src/suews_bridge/src/field_renames.rs`; the bridge often reads the old
  name, for example `snowpacklimit` for `snowpack_limit`);
- folds of a block into one code (for example the `stebbs` block into
  `stebbsmethod`);
- the Rust struct field, and the Fortran TYPE component it is copied into
  (`src/suews_bridge/c_api/*.f95`, `src/suews/src/suews_type_*.f95`);
- derived values: a field that feeds another value (for example,
  `temperature[0]` also supplies `tin_surf`).

### 4. Bridge: what omission does

Grep `src/suews_bridge/src/` for every spelling and open every hit. Helper
names are search hints, not verdicts: `require_optional_doy_i32` returns
nothing on omission, `require_anohm_field` takes its own `required` flag, and
some parses reject an absent mapping through an explicit `match`. For each
hit, read:

- the missing-key branch: an error (B), a `None`, a default, or a fallback to
  another field;
- any flag the caller passes that turns the requirement on, traced to the
  switch or site data it comes from;
- the form checks on a supplied value (C), and whether they are gated;
- every use of the parsed value, including copies into state structures.

A length check by `require_list_length` is a minimum ("at least N values").

### 5. Consumers: follow every use

From each parsed value, follow its uses across module and directory
boundaries, through renamed arguments and derived values:

- the kernel (`src/suews/src/`) and vendored code it calls
  (`src/suews/ext_lib/`, for example SPARTACUS). Grep case-insensitively
  (`git grep -in`), include `%<component>` accesses, and expand `ASSOCIATE`
  aliases;
- from each use, walk up to every enclosing `IF` / `SELECT CASE` and to the
  caller's gate. Guards can be commented out; the real gate may be elsewhere;
- output routines are consumers: a value that reaches an output column, for
  example through `SUEWS_update_outputLine` or `EHC_update_outputLine` in
  `src/suews/src/suews_ctrl_driver.f95`, is A.

A zero `sfr` weight, a `CYCLE` on zero fraction, a skipped physics call or an
overwrite before use settles only the path it sits on. Before calling a field
not A, check the other paths: state copies, diagnostics, outputs, restarts.

Keep the precision the code compares in: a threshold held as `0.01_f32`
differs from `0.01` at the boundary (`read_when.py` has an `f32` helper for
this).

### 6. Python consumers and gates

Grep all of `src/supy/` for the field and its df_state column names,
including `data_model/`:

- consumers that turn config into model input (forcing preparation such as
  `src/supy/util/_forcing.py`, df_state converters, `src/supy/_run_rust.py`)
  count like kernel consumers;
- model validators and `validate_for_engine()` are gates: record what they
  reject as U.

### 7. Adjudicate, path by path

For each path and each declared side (the declaration, and each validator
predicate while it exists), write the condition found in source for both
layers in the same terms (switches, site data), then give a directional
verdict:

- **agrees**: same condition.
- **over-includes**: the side says read where source does not read it.
- **under-includes**: source reads it where the side says unread.
- **both directions**: it over-includes in one setting and under-includes in
  another.
- **unsettled**: a gate could not be traced to a conclusion; say which and why.

Witnesses: over-includes and under-includes each carry one counterexample
(a concrete setting and path where the side and source differ); both
directions carries two; unsettled names the evidence that is missing instead.
A setting that upstream validation rejects is not a counterexample: record it
as unreachable on that route. A family summary covers only the paths that
agree; list the rest separately.

Cite every consumer and gate as `path::symbol`, with the line at the pinned
SHA. A claim that something is absent gives the exact grep command, the
directories searched and the SHA.

### 8. Evidence: inferred or observed, claim by claim

A verdict from reading code is **inferred**. Evidence attaches to one claim,
one path and one setting, and observations are one-directional:

- A paired run (two configurations differing only in the field's value, over a
  period where the consumer's code runs, every output column diffed) that
  shows a difference observes A at that setting. One that shows no difference
  observes nothing general: another admissible pair may differ. "Not A" stays
  inferred.
- A load with the field removed that fails, where the same input with the
  field present loads, observes B for that input. A load that succeeds
  observes "not B" for that input only. Use the loader of the route being
  adjudicated: `load_run_config` (file, engine CLI) and
  `load_run_config_from_str` (string) do not check the same things.
- So an observation can witness an under-inclusion (the side says unread,
  the field changed output or its omission failed), but not an
  over-inclusion, which rests on "not A" and stays inferred.

A claim that two conditions are equal over a domain stays inferred unless the
observations cover that domain. Name the run that would settle each inferred
claim, even when it is not run.

## Without a kernel build

When no kernel or bridge build is available (most cloud sessions):

- Do steps 1 to 7 by reading code only. Compiling the declarations in step 2
  still works.
- Mark every verdict **inferred, not observed**, with the confidence and the
  premise it rests on. Never write "verified", "confirmed" or "observed" of a
  source reading.
- For each verdict, name the paired run or bridge load (step 8) that would
  settle it. Where it should run is the repository's choice of CI tier and
  test location, not this skill's.
- Do not substitute a different source (documentation, a docstring, the
  validator's messages) for the consumer code. If the consumer cannot be
  found, the verdict is unsettled.

## Output

One record per path pattern (group paths into a family only where every
field below is the same), in a form a PR body or a review comment can carry.
This format is provisional until the first PR that completes the declarations
settles where source evidence is kept; citations stay out of the schema.

```text
[read-conditions] <path pattern>
SHA: <commit>    Entry points: <covered>    Run: fresh | restart | both
Declared (read_when): <condition, or "none"> at <declaration site>
Engine: <answer; reached by walker?; on omission>
Phase A: <answer; reached by walker?; on omission>
Phase B planner: <keeps | replaces | removes | not on this route>
Source, A (output): <condition>
Source, B (presence): <condition, or "never required">
Source, U (upstream): <what Python rejects, or "none">
Consumers: <layer (Python | bridge | kernel | vendored)> <path::symbol:line>, ...
Gates: <path::symbol:line>, ...
Verdicts: declaration <verdict>; engine <verdict>; Phase A <verdict>
Counterexamples: <setting -> side says X, source does Y>, ...
Evidence: <claim>: observed (<steps, result>) | inferred (<premise>; settle by <run>)
Confidence: high | medium | low
```

End with a summary: scope and sample bound, entry points covered, counts per
verdict, what was not checked, and anything found outside the scope
(reported, not fixed).

## What follows from a finding

- A declaration that disagrees with source is fixed in its own PR, with this
  report as its evidence. This skill does not make that change.
- Who accepts such a fix is set by `.claude/rules/autonomous-workflow.md`
  ("Gates"); a change to what a user must supply, or to what the validator
  reports, is one a user of the model sees.
- A finding that the source itself is wrong (a field required but never used,
  a dead gate) is a separate issue.

## References

- `references/traps.md` - code patterns that have misled a reading, each
  with a symbol or search that finds it; read before step 3.
- `src/supy/data_model/core/read_when.py` - the declaration format (single
  source).
- `src/supy/data_model/validation/read_conditions.py` - the compiler.
