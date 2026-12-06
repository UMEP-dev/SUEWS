---
name: audit-read-conditions
description: Check the read conditions declared on SUEWS schema fields (read_when) against what the model source actually reads, in the Python data model, the Rust bridge, the Fortran kernel and Python consumers, and propose the corrected declaration for each finding. Use when a PR adds or changes a declaration, changes a consumer of a config field, when the validator engine and the Phase A pre-check disagree on a field, or for a maintenance sweep.
---

# Audit Read Conditions

A schema field is not always read: whether it is depends on model switches and
sometimes on site data. The schema declares this (`read_when`;
gh#2672). A declaration is a claim about the
model source, and the source moves. This skill checks declarations against
the code that consumes each field and ends with findings and, where a
declaration is wrong, the declaration it proposes. It does not edit the
schema: a declaration change is a separate, separately requested PR.

What "read" means, which route counts as "the running model",
and the declaration format are stated once, in the module docstring of
`src/supy/data_model/core/read_when.py`. Read it at the pinned revision before
anything else and apply it as written; this skill does not restate it. If the
docstring at that revision defines no meaning of "read", stop and report that
the audit has no target.

Origin: written from its first real use, completing the declarations in the
PR for graph step 2a (6 Dec 2026), after a first draft designed ahead of use
went three outside review rounds without converging. The code patterns that
misled earlier readings are in `references/traps.md`.

## When to use

- A PR adds, changes or removes a `read_when` declaration.
- A PR changes a consumer of a config field: a Fortran gate or call site, a
  bridge parse, a field rename, or a Python step that prepares kernel inputs.
- The engine predicate and the Phase A pre-check disagree on a field.
- A periodic sweep. State the sample and its bound; never report a sample as
  full coverage.

Not for: validating a user's YAML (`suews`), deciding a schema version bump
(`schema-migration-checker`), or judging whether the physics is right.

## Scope you state up front

- **Revision**: a commit SHA. Work in a detached worktree of it.
- **Fields**: path patterns or families.
- **Route**: the route the `read_when.py` definition names. This skill adds
  one limit of its own: a fresh run. A restart from a checkpoint, and any route
  the definition does not name (for example the standalone engine CLI, or the
  validator's Phase B adjustments), are out of scope unless traced; list them
  as not covered.

## Procedure

### 1. Read what is declared

Compile the declarations with `compile_activation_graph()` from
`src/supy/data_model/validation/read_conditions.py` (no kernel build needed;
the data model needs `pydantic`, `numpy`, `pandas`, `pyyaml` and `pytz`; run
with `PYTHONPATH=src`). Use the attributes and methods that module documents
at the pinned revision to record, per path pattern:

- the effective read condition (or that none is declared), as compiled, not
  as written on one field: a condition
  can come from the field, its class default, a per-child entry on the
  holding field, or an ancestor;
- every declaration site that contributes to it, so that a proposed change
  is made at the right site.

While the validator keeps its own predicates, note their answers too, each
for what it is. The parity test (`test/unit/test_read_conditions.py`) compares
the compiled read answers with the in-memory engine on the settings it
enumerates; cite it for that comparison only. It does not measure the Phase A
pre-check: for that, trace the predicate at the counterexample
setting, or run it there, and report its answer separately.

### 2. List every spelling

Collect the public YAML name, legacy fused names
(`src/supy/data_model/core/field_renames.py`,
`src/suews_bridge/src/field_renames.rs`), folds of a block into one code (for
example `stebbs` into `stebbsmethod`), flat keys the bridge reads, and the
Rust and Fortran component names. Grep for all of them in every later step.

### 3. What omission does

Under the definition, a field whose omission stops the run is read there, so
omission is part of the read condition. Follow omission to every consumer on the route in scope, not only the bridge:
Python steps that prepare kernel inputs can stop a run too (for example
`src/supy/util/_forcing.py`). In the bridge, grep `src/suews_bridge/src/` for
every spelling and open every hit; helper names are hints only (see
`references/traps.md`). For each consumer record the missing-key branch
(error, `None`, default, or a fallback to another field) and the flag that
makes a stop happen, traced to its switch or site data. Whether a given stop
counts is the definition's call.

### 4. Kernel and Python consumers: follow every use

From each parsed value, follow its uses through `src/suews/src/`, vendored
code in `src/suews/ext_lib/`, and the Python steps that prepare kernel inputs
(for example `src/supy/util/_forcing.py`). Grep case-insensitively, include
`%<component>` accesses and `ASSOCIATE` aliases, and walk up from each use to
every enclosing gate and the caller's gate; guards can be commented out.

Classify each use with the definition in `read_when.py`. Where a value reaches
an output column or a saved state, decide whether it changes a computed
quantity on the way or is only carried through, and say which. A zero `sfr`
weight, a skipped call or an overwrite settles only the path it sits on;
check the other uses before calling a field unread.

### 5. Adjudicate

For each path pattern, write the condition found in source, in the same terms
as the declaration (switches, site data), and compare:

- **agrees**;
- **over-includes**: declared read where source does not read it;
- **under-includes**: source reads it where the declaration does not;
- **both directions**: each includes settings the other misses;
- **unsettled**: a gate could not be traced; say which and what is missing.

Each direction claimed names one counterexample setting (two for both
directions). Not every direction is a defect: the definition in `read_when.py`
says which way a declaration may err (for example, that it may over-include
but must not under-include). Report every disagreement, and mark as a defect
only those the definition rules out; list the permitted ones as such, and
check each against the list of over-inclusions the test keeps
(`_DECLARED_OVER_INCLUSIONS` at the time of writing): one the list lacks is
reported for adding. Cite consumers and gates as `path::symbol` with the line at the pinned SHA. A claim that a field has no
consumer gives the grep command, the directories searched and the SHA.

### 6. Propose the declaration

When a finding is a defect under the definition, propose the corrected
declaration in the findings, written so the stored condition is the one the code tests:

- **Per surface or per position**: a condition that differs by surface goes
  on that position (`read_when_fields` on the holding field, or the field of
  the subclass), not on the shared class; fields read only on one surface
  (for example evergreen-only) are declared there.
- **Sums** list their paths in the order the code adds them; the compiler
  adds left to right.
- **Thresholds** the code compares in single precision are written with the
  `f32` helper.
- **Validator predicates**: where a proposed declaration would differ from
  the engine's answer, say so and give the source lines, so the change can
  record it where the parity test lists known differences
  (`_SOURCE_DIFFERENCES` at the time of writing).

Making the change is a separate PR, opened when someone asks for it, with the
findings as evidence. Who accepts a change to what the validator reports, is set by `.claude/rules/autonomous-workflow.md`
("Gates").

## Evidence

A finding from reading code is **inferred**. Label evidence at the layer it
was exercised: a Python step can be run without a kernel build (for example
calling `convert_observed_soil_moisture` twice with one value changed), and
that observes the Python layer only; effects further down stay inferred.
Without a kernel build, every finding about the bridge or the kernel is
inferred: say so, give the premise, and name the run that would test it. Never write "verified", "confirmed" or "observed"
of a source reading, and never substitute documentation or validator messages
for the consumer code; if the consumer cannot be found, the finding is
unsettled.

With a build, observations run one way. A paired run (values differing only
in the field) that changes an output shows a read only once the differing
column is traced to a computed quantity that changed: a value copied into an
output column changes that column without being read under the definition. A
run that stops when the field is removed from the document actually loaded,
where the same document with the field present runs, shows a read through
omission for that input. No
difference, or a load that succeeds, shows nothing beyond that pair or that
input. A claim that a field is unread, or that two conditions are equal over a
domain, stays inferred unless the observations cover it.

## Output

Group paths into a family where they share every entry below; split only
where they differ. Records go in the PR body or a review comment, not on the
schema.

```text
[read-conditions] <family or path pattern>
SHA: <commit>   Route covered: <route>   Not covered: <routes>
Declared: read <condition or "not declared"> at <site>
Source: read <condition>
Consumers: <layer> <path::symbol:line>, ...
Gates: <path::symbol:line>, ...
Verdict: <verdict>, defect or permitted   Counterexamples: <settings>
Proposed declaration: <read_when at <site>, or "none">
Evidence: inferred (<premise>; test by <run>) | observed (<steps, result>)
```

End with a summary: scope and sample bound, counts per verdict, what was not
covered, and anything found outside the scope (reported, not fixed).

## References

- `references/traps.md` - code patterns that have misled a reading, each with
  a symbol or search that finds it; read before step 2.
- `src/supy/data_model/core/read_when.py` - the definition of read and
  the declaration format (single source).
- `src/supy/data_model/validation/read_conditions.py` - the compiler.
- `test/unit/test_read_conditions.py` - the parity test, its record of
  known differences from the validator, and the list of declared
  over-inclusions.
