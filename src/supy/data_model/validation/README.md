# SUEWS validation

This package checks a SUEWS YAML configuration. It serves `suews validate`,
`supy.validate_config()`, the check that `SUEWSSimulation` makes before a run,
and the `validate_config` tool of the MCP server. Loading a configuration
(`SUEWSConfig`) asks only some of the rules: those in the `*_RULES` lists of
`model_judge.py` and of the snow, STEBBS and required-input files in
`catalogue/`, and a few that `core/config.py` names. A file can therefore load
and still fail validation.

This page is for people who change the code. For users there are
`docs/source/inputs/yaml/validation.rst` and the rulebook, which
`docs/generate_rulebook_rst.py` writes from the rule catalogue.

## How a configuration is checked

`engine.py` takes these steps in memory, in this order:

1. **Entry.** The source is read. A file labelled with an older schema version
   is converted, so the later steps meet current names only. A file that fits no
   release is refused, and where possible the other checks still run on a copy
   read as its closest release (`closest_release.py`). An experimental scheme is
   an error with `mode="public"` and a warning with `mode="dev"`.
2. **Structure** (`pipeline/structure_checks.py`). The keys are compared with
   the data model: what is missing, what is unknown, which layer lists have the
   wrong length. The forcing files are checked here when forcing is on and the
   configuration comes from a file.
3. **Science** (`pipeline/science_checks.py`). The rules in `catalogue/` run,
   except those of level `run_ready`: the one on forcing belongs to step 2, the
   others to step 5. If no rule reports an error, the scientific fixes are worked
   out (`pipeline/patches.py`) and proposed, applied or left out, as
   `science_fixes` says. After an error in an earlier step, `apply` neither
   applies nor proposes any; `suggest` still proposes them.
4. **Model** (`pipeline/consistency_checks.py`). `SUEWSConfig` is built, and its
   errors become findings.
5. **Run** (`readiness.py`, `engine_contract.py`). The rest of what a run needs
   is checked, as far as it was asked for: its period, a saved state to continue
   from, and what the engine accepts.

The report and many names in the code call steps 2, 3 and 4 by the letters A, B
and C. The report lists what step 1 finds under A, and what step 5 finds under
the last of the three that ran.

An error does not stop steps 2 to 4, so that one run lists as much as possible;
`continue_on_error=False` stops at the first step with an error. Step 5 differs:
after an error only the rules on what the engine accepts run, unless a saved
state was given. The others are listed as blocked if they were asked for. A rule
does not run either when a field that it waits for (`waits_for`) was found wrong;
it is then listed as blocked too.

A finding names its rule, a problem code (`problem_codes.py`) and a place in the
file. When two rules or two steps find the same problem at the same place, it is
listed once (`merge_phase_findings` in `pipeline/report_schema.py`).

`validate_config()` writes nothing unless `write_outputs=True`; the command
writes unless it is given `--dry-run`. `pipeline/orchestrator.py` then writes the
updated YAML, the text report and the JSON report as one set.

## Adding a rule

A rule starts from an issue (`.github/ISSUE_TEMPLATE/validation-rule.md`) that
gives its words and its examples. `.claude/rules/python/validation-rules.md` says
what the issue and the pull request must hold.

1. Add the function to the fitting file in `catalogue/`. A new file there also
   needs a line in `catalogue/__init__.py` and in `src/supy/meson.build`.
2. Declare it with `RulesRegistry.add_rule`: its title, whether its errors stop a
   run (`blocking_class`; left out, they do), the fields it reads and judges, when
   it applies, the problem codes it introduces (`own_codes`) and which fields must
   be usable before it runs (`waits_for`). The docstring of
   `catalogue/rules_core.py` shows an example.
3. Return `ValidationResult` objects with stable severity values. A rule never
   changes the configuration.
4. Give the rule a row in `RULE_CASES` in `test/unit/test_validator_rule_catalogue.py`:
   a configuration with the problem, what is reported and where, one without the
   problem, and what switches the rule off. Put the examples of its issue into
   `EXAMPLES` in `test/unit/test_validator_rule_examples.py`. Add its limits to
   `LIMITS` in `test/unit/test_validator_rule_limits.py`, or its name to
   `NO_LIMITS` there.
5. If loading must refuse such a file too, the rule must be of the class
   `invariant`, the default. Add it to the fitting list, for example `RANGE_RULES`
   in `model_judge.py`.
6. Rebuild the rulebook pages with `python docs/generate_rulebook_rst.py`.

## Adding a scientific fix

1. Declare it in `STATIC_RULE_CATALOGUE` in `catalogue/rules_core.py`, with the
   kind of fix (`fix`), the fields it reads, judges and writes, the rule whose
   finding it corrects (`depends_on`) and a `description` for the rulebook.
2. Write its planner in `pipeline/patches.py`, below `@_guard_science_plan`. A
   planner reads the configuration, changes nothing in it and returns a
   `PatchPlan`. Record a `PlannedAdjustment` that gives the reason for each
   change: a change without one is dropped.
3. List the planner in `_plan_all_scientific_patches` in
   `pipeline/science_checks.py`.
4. Give it a row in `RULE_CASES` as above, and one in `RAW_CHECKS` in
   `test/validator_field_reads.py`, which finds the fields that it reads without
   declaring them. Fixes that depend on each other are tested in
   `test/unit/test_validator_science_fixes.py`.
5. Rebuild the rulebook pages, as for a rule.

## Tests

```bash
pytest test/unit/test_validator_rule_catalogue.py -k your_rule_id
pytest test/unit/test_validator_rule_examples.py -k your_rule_id
pytest test/unit/test_validator_rule_limits.py -n auto
make test-smoke
```
