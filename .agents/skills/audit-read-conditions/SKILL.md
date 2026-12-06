---
name: audit-read-conditions
description: Check the read conditions declared on SUEWS schema fields (read_when) against what the model source actually reads, in the Python data model, the Rust bridge, the Fortran kernel and Python consumers, and write each finding as proposed rows for the read-conditions test, with the corrected declaration where one is wrong. Use when a PR adds or changes a declaration, changes a consumer of a config field, or for a maintenance sweep.
---

# Audit Read Conditions

A schema field is not always read: whether it is depends on model switches and
sometimes on site data. The schema declares this (`read_when`; gh#2672). A
declaration is a claim about the model source, and the source moves. This
skill checks declarations against the code that consumes each field.

Its output is executable. Each finding is written as proposed rows for the
tables in `test/unit/test_read_conditions.py`, and those rows are run. The
test then checks what a prose report could only assert: that the setting is
one the validator accepts, and what the declaration answers there. What stays
a reading of code is the source side, and each row cites it.

The audit does not commit rows or edit the schema. A declaration change, with
its rows, is a separate PR, opened when someone asks for it.

What "read" means, which route counts as "the running model", and the
declaration format are stated once, in the module docstring of
`src/supy/data_model/core/read_when.py`. What a row in each table means is
stated in the comment above that table and in the test module's docstring.
Read both at the pinned revision and apply them as written; this skill does
not restate them. If `read_when.py` defines no meaning of "read", or the test
has no table for a kind of finding, stop and report that.

Origin: written from its first real use, completing the declarations in the
PR for graph step 2a (6 Dec 2026). Two earlier versions, written as prose
procedures, went five outside review rounds without converging; most findings
were places where the prose restated, less exactly, a check the test already
made. This version hands those checks to the test.

## When to use

- A PR adds, changes or removes a `read_when` declaration.
- A PR changes a consumer of a config field: a Fortran gate or call site, a
  bridge parse, a field rename, or a Python step that prepares kernel inputs.
- A periodic sweep. State the sample and its bound; never report a sample as
  full coverage.

Not for: validating a user's YAML (`suews`), deciding a schema version bump
(`schema-migration-checker`), judging whether the physics is right, or
comparing the validator's own predicates with the declarations (the parity
tests do that; run them rather than reasoning about a predicate).

## Scope you state up front

- **Revision**: a commit SHA. Work in a detached worktree of it.
- **Fields**: path patterns or families.
- **Route**: the route the `read_when.py` definition names, on a fresh run.
  A restart from a checkpoint, and any route the definition does not name,
  are listed as not covered unless traced.

## Setup

No kernel build is needed. With `pydantic`, `numpy`, `pandas`, `pyyaml`,
`pytz` and `f90nml` installed and `PYTHONPATH=src`, the row tests run alone:

```bash
PYTHONPATH=src python -m pytest test/unit/test_read_conditions.py -q \
  -k "declarations_give or over_inclusions or refuses_fails"
```

Run this once before changing anything; every row should pass. Add proposed
rows in a scratch copy of the worktree, never on a branch you will push.

## Procedure

### 1. Read what is declared

Compile with `compile_activation_graph()` from
`src/supy/data_model/validation/read_conditions.py` and record, per path
pattern, the effective condition as compiled (it can come from the field, its
class default, a per-child entry on the holding field, or an ancestor) and
every declaration site that contributes, so that a proposed change goes to
the right site.

### 2. List every spelling

Public YAML name, legacy fused names, folds of a block into one code, flat
keys the bridge reads, and the Rust and Fortran component names. Grep for all
of them in every later step. `references/searches.md` lists where to look.

### 3. Find what the source reads

Follow the field to every consumer on the route in scope: the bridge, the
kernel and vendored code, and the Python steps that prepare kernel inputs.
Include omission: open each consumer's missing-key branch, since the
definition counts a stop on omission as a read. Grep case-insensitively,
follow `%component` accesses and `ASSOCIATE` aliases, and walk up from each
use to every enclosing gate and its caller's gate. Classify each use with the
definition.

Write the source condition as found, before translating it: the switches and
site data it tests, and separately any value it tests that the declaration
vocabulary cannot name (a sentinel, a validity check, a list position, a
default the bridge fills in). Cite each gate and use as `path::symbol:line`.
A claim that a field has no consumer gives the grep command, the directories
searched and the SHA.

### 4. Choose the settings

For each disagreement you suspect, and for each answer worth pinning, choose
a concrete setting: edits to the sample, written as the test writes them.
Use the test's helpers for coupled values (balanced land-cover fractions, the
switches STEBBS storage heat needs); the test's `_admissible` refuses a
setting the validator rejects and fails with its reasons. A setting it
refuses does not reach the code you read, so it cannot carry a finding.

### 5. Write the rows and run them

Write each finding as rows for the table whose comment describes it (names at
the time of writing):

- **Source witness** (`_SOURCE_WITNESSES`: path, edits, read): the answer the
  source gives at an admissible setting. A row that passes pins an agreement.
  A row that fails is a disagreement on the declaration side, shown by the
  run.
- **Declared over-inclusion** (`_DECLARED_OVER_INCLUSIONS`: path, edits,
  premise, why): the declaration says read, and the source does not read the
  field there only because of a value the vocabulary cannot name. The premise
  is the source line that decides. The row must pass.
- **Engine difference** (`_SOURCE_DIFFERENCES`): where a declaration that
  follows the source differs from the engine's predicate. Read the parity
  test's docstring for which direction the table can hold; a difference in
  the other direction is reported as one the test cannot record yet.

Classify by the definition:

- The source reads where the declaration says unread: a defect (a witness
  row that fails).
- The declaration says read where switches and site data alone mean the
  source does not read: not what the definition permits, so a defect (a
  witness row that fails).
- The declaration says read where only an unnameable value stops the read:
  permitted (an over-inclusion row that passes).

Report every disagreement, each with its row and run result.

### 6. Propose the declaration

For each defect, propose the corrected declaration, apply it in the scratch
copy, and rerun: the witness rows that failed must now pass, and every other
row must still pass. Write it so the stored condition is the one the code
tests:

- A condition that differs by surface goes on that position
  (`read_when_fields` on the holding field, or the field of the subclass),
  not on the shared class.
- Sums list their paths in the order the code adds them.
- Thresholds the code compares in single precision use the `f32` helper.
- If the change alters the engine parity answer, say so and propose the
  difference entry with its source lines. The parity test needs the whole
  module and takes much longer than the row tests; state whether it was run.

## Evidence

Say what each part of a finding rests on:

- **Run** (reported): the row's pass or fail, which shows the declaration's
  answer at a setting the validator accepts. The validator's boundary is not
  the model's: checks the bridge and kernel make after loading are not run
  without a build.
- **Read** (inferred): the source condition and premise. Never write
  "verified", "confirmed" or "observed" of a source reading, and never
  substitute documentation or validator messages for consumer code; if the
  consumer cannot be found, the finding is unsettled.
- **Observed** (with a build, or for a Python step that runs without one):
  a paired run that changes a computed quantity shows a read once the change
  is traced to it; a load that stops when the field is removed from the
  document actually loaded shows a read through omission. Either shows
  nothing beyond that pair or that input.

## Output

Group paths into a family where every entry below is shared.

```text
[read-conditions] <family or path pattern>
SHA: <commit>   Route covered: <route>   Not covered: <routes>
Declared: <compiled condition> at <site>
Source: <condition over switches and site data>; premise: <value tests or "none">
Consumers and gates: <path::symbol:line>, ...
Rows: <table>: <row as a Python literal> -> <pass | fail: message>
Verdict: agrees | defect | permitted over-inclusion | unsettled
Proposed declaration: <read_when at <site>; rows after it: pass> | none
Evidence: run (<command>); read (<premise>; test by <run>); observed (<steps>)
```

End with a summary: scope and sample bound, counts per verdict, what was not
covered, and anything found outside the scope (reported, not fixed).

## References

- `references/searches.md` - where consumers hide, as searches; read before
  step 2.
- `src/supy/data_model/core/read_when.py` - the definition of read and the
  declaration format (single source).
- `src/supy/data_model/validation/read_conditions.py` - the compiler.
- `test/unit/test_read_conditions.py` - the tables, their meanings, and the
  helpers that build admissible settings.
