---
name: audit-read-conditions
description: Check the read conditions declared on SUEWS schema fields (read_when) against what the model source actually reads, in the Python data model, the Rust bridge, the Fortran kernel and Python consumers. Use when a PR adds or changes a read_when declaration, changes a consumer of a config field, when the validator engine and the Phase A pre-check disagree on a field, or for a maintenance sweep. Read-only; reports, never edits or posts.
---

# Audit Read Conditions

A schema field is not always read: whether it is depends on model switches and
sometimes on site data. Those conditions are declared on the schema
(`json_schema_extra["read_when"]`, gh#2672). A declaration is a claim about the
model source, and source moves. This skill checks the claim against the code
that consumes the field and reports, per field family, where the two agree and
where they do not. It is read-only: it never edits a declaration, the source,
a test or a fixture, and never posts.

Origin: the source adjudication of the nine field families on which the
validator engine and the Phase A pre-check disagreed (gap ledger of gh#2665,
6 Dec 2026); its worked cases are in `references/worked-example.md`.
The skill was requested by the software maintainer for future maintenance.

## When to use

- A PR adds, changes or removes a `read_when` (or presence) declaration.
- A PR changes a consumer of a config field: a Fortran gate or call site, a
  bridge `require_*` / `parse_optional_*` call, a field rename, or a Python
  consumer outside the bridge (df_state converters, forcing preparation).
- The engine predicate and the Phase A pre-check disagree on a field.
- A periodic sweep. State the sample and its bound; never report a sample as
  full coverage.

Not for: validating a user's YAML (`suews`), deciding a schema version bump
(`schema-migration-checker`), or judging whether the physics is right.

## Definitions (fix these before reading any code)

A field is **read** under a configuration when either holds:

- **(A)** a supplied value changes model output, including any output column
  (diagnostic columns count); or
- **(B)** omitting the field raises when the bridge loads the configuration.

**(C)** A malformed value raising, with no (A) or (B), is **not** a read: a
type, range or length check runs in every setting and says nothing about use.

Two layers are reported separately:

- **Read layer**: the condition under which (A) or (B) holds.
- **Presence layer**: the condition under which (B) holds, that is, the field
  must be supplied. A field can be read but not required (supplied values
  change output, omission falls back) and required but not otherwise read (the
  bridge demands it, the kernel weights it by zero).

The read layer is the `read_when` declaration. The schema key for the presence
layer is set by the PR that introduces it; until then report presence findings
in the record only.

Selector states: `ActivationGraph.is_read` returns `None` when a switch it
depends on is missing or malformed. Record what each side does for such a
value; do not fold `None` into true or false.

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

### 1. Confirm the run path

Confirm that a run goes data model -> YAML dump -> Rust bridge -> Fortran
kernel, and that no second path exists (an empty `git grep -n f2py -- src/supy`
and the `run_suews*` calls in `src/supy/_run_rust.py`). If a second path has
appeared, every step below must be done for it too; say so in the report.

### 2. Read the declared side

The declaration format, its atoms and how declarations compose (field over
class default, `read_when_fields` per child, AND down the path) are documented
once, in the module docstring of `src/supy/data_model/core/read_when.py`. Read
it there; do not rely on a copy.

Compile the declarations (no kernel build needed; the data model needs
`pydantic`, `numpy`, `pandas`, `pyyaml` and `pytz`):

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

Record, per path pattern: the effective condition, the declaration site that
supplied it, any per-child override, and the inherited conditions above it.

While the validator still carries its own activation predicates, record theirs
too: the engine (`validation/engine.py::_is_live_model_field_inactive`,
`::_is_live_model_entirely_inactive`) and the Phase A pre-check
(`validation/pipeline/phase_a.py::_is_phase_a_field_inactive`). If
`core/read_when.py` does not exist at the pinned commit, the two predicates
are the declared side. If the predicates have been removed, skip them.

A field the engine never rejects (an `Optional` field, and its children) gets
no verdict from the engine: record "engine has no opinion", not agreement.

### 3. List every spelling

A field reaches the bridge and the kernel under more than one name. Collect:

- the public YAML name and its legacy fused names
  (`src/supy/data_model/core/field_renames.py`,
  `src/suews_bridge/src/field_renames.rs`; the bridge often reads the old
  name, for example `snowpacklimit` for `snowpack_limit`);
- folds of a block into one code (for example the `stebbs` block into
  `stebbsmethod`);
- the Rust struct field and the Fortran TYPE component it is copied into
  (`src/suews_bridge/c_api/*.f95`, `src/suews/src/suews_type_*.f95`).

### 4. Bridge: presence and parsing

Grep `src/suews_bridge/src/` for every spelling and open every hit.

- `require_*` (for example `require_numeric`, `require_mapping`,
  `require_sized_numeric_sequence`) raises on omission: (B), unconditionally
  unless an enclosing branch gates it.
- `require_if_active_*` raises on omission only when its flag argument is true:
  (B) under that flag. Trace the flag to the switch it comes from.
- `parse_optional_*` and `validate_optional_*` raise only on a malformed value:
  (C) for presence. The value they return may still be used, so follow it to
  the kernel before calling the field unread.
- A value read for one purpose may also feed another (in the worked example,
  `temperature[0]` also supplies `tin_surf`). Follow each parsed value to all
  its uses.

### 5. Kernel: uses and gates

Grep `src/suews/src/` for each Fortran spelling, case-insensitively
(`git grep -in`), and for `%<component>` accesses.

- Expand `ASSOCIATE` aliases, and grep the alias names too.
- From each use, walk up to every enclosing `IF` / `SELECT CASE` and to the
  caller's gate. Watch for commented-out guards: the real gate may be
  elsewhere.
- Check `sfr == 0` handling: a `CYCLE` on zero fraction, or a value weighted
  by `sfr`, means no output change for an absent surface.
- A value overwritten on every path before any use is unread.
- Output routines are consumers: a value that only reaches an output column
  (for example through `SUEWS_update_outputLine` in
  `suews_ctrl_driver.f95`) is read under (A).

### 6. Python consumers outside the bridge

Grep `src/supy/` outside `data_model/` for the field and its df_state column
names: forcing preparation (`src/supy/util/_forcing.py`), df_state converters,
and any pre-processing in `src/supy/_run_rust.py`. A Python consumer counts
like a kernel one (in the worked example, `soil_field_capacity` is read only
by Python).

### 7. Adjudicate

For each path pattern, write the condition found in source in the same terms
as the declaration (switches, site data), for both layers, then give one
verdict:

- **agrees**: declared condition equals the one found in source.
- **over-includes**: declared read where source never reads it.
- **under-includes**: source reads it where the declaration says unread.
- **neither**: both directions differ.
- **unsettled**: a gate could not be traced to a conclusion; say which and why.

Cite every consumer and gate as `path::symbol` with the line at the pinned SHA.
A claim that a field is not read anywhere is an absence claim: give the exact
grep commands, the directories searched and the SHA.

### 8. Settle by observation, where a build exists

A verdict from reading code is **inferred**. It becomes **observed** only from
a run made by stated steps at the pinned SHA:

- (A): a paired run. Two configurations that differ only in the field's value,
  in a setting where the condition says read (and one where it says unread),
  over a period where the consumer's code path executes (snow fields need
  snow). Diff every output column. A zero difference shows only that this pair
  did not differ; it does not prove the field unread.
- (B): load a configuration with the field removed through the bridge directly
  (`load_run_config_from_str` in a Rust test, or `run_suews*` from Python with
  a hand-edited engine YAML), so the Python validator cannot reject it first.

Name the paired run that would settle each inferred verdict, even when it is
not run.

## Without a kernel build

When no kernel or bridge build is available (most cloud sessions):

- Do steps 1 to 7 by reading code only. Compiling the declarations in step 2
  still works.
- Mark every verdict **inferred, not observed**, with the confidence and the
  premise it rests on. Never write "verified", "confirmed" or "observed".
- For each verdict, name the paired run or bridge load (step 8) that would
  settle it, and where it can run: a local build, or a test added to the PR
  that changes the declaration, which CI then runs on a built kernel. A run
  longer than about ten minutes goes on CI, not in the session.
- Do not substitute a different source (documentation, a docstring, the
  validator's own messages) for the consumer code. If the consumer cannot be
  found, the verdict is unsettled.

## Output

One record per family, in a form a PR body or a review comment can carry
(this format is provisional until the first PR that completes the declarations
settles where source evidence is kept; citations stay out of the schema
itself):

```text
[read-conditions] <family name>
SHA: <commit>
Paths: <path patterns>
Declared (read_when): <condition, or "none"> at <declaration site>
Engine / Phase A: <their answers, or "removed">
Found in source, read layer: <condition>
Found in source, presence layer: <condition, or "never required">
Consumers: <layer (Python | bridge | kernel)> <path::symbol:line>, ...
Gates: <path::symbol:line>, ...
Verdict: agrees | over-includes | under-includes | neither | unsettled
Evidence: observed (<steps, result>) | inferred (<premise>; settle by <run>)
Confidence: high | medium | low
```

End with a summary: scope and sample bound, counts per verdict, what was not
checked, and anything found outside the scope (reported, not fixed).

## What follows from a finding

- A declaration that disagrees with source is fixed in its own PR, with this
  report as its evidence. This skill does not make that change.
- A fix that changes what a user must supply, or what the validator reports,
  changes what a user of the model sees: a named person accepts it
  (`.claude/rules/autonomous-workflow.md`, "Gates").
- A finding that the source itself is wrong (a field required but never used,
  a dead gate) is a separate issue.

## References

- `references/worked-example.md` - the nine families adjudicated at
  `c5ffa8b`, as calibration cases and examples of each verdict.
- `src/supy/data_model/core/read_when.py` - the declaration format (single
  source).
- `src/supy/data_model/validation/read_conditions.py` - the compiler.
