# SUEWS Validation Module

This package implements the three-phase validation system used by
`suews-validate`.

## Module Structure

```text
validation/
|-- engine.py                  # Unified ValidationEngine and supy.validate_config()
|-- required_fields.py         # Conditionally required fields: messages and documentation texts
|-- core/
|   |-- utils.py               # Shared utility functions
|   `-- yaml_helpers.py        # YAML scalar/RefValue helpers and CRU/DLS lookup
|-- catalogue/                 # Unified validator rule catalogue and rules
|-- rules/
|   |-- typed_view.py          # Deeply immutable typed view over YAML mappings
|   |-- hard_invariants.py     # Tier-1 hard invariants shared with Pydantic models
|   `-- advisory.py            # Tier-2 scientific advisories
`-- pipeline/
    |-- document.py            # RefValue helpers, frozen views, ConfigPatch
    |-- patch_normaliser.py    # Strict value comparison and patch conflicts
    |-- orchestrator.py        # Input file check and output publication
    |-- patches.py             # Pure scientific patch planners
    |-- structure_checks.py    # Schema-driven structural completeness
    |-- science_checks.py      # Scientific validation and patch application
    |-- consistency_checks.py  # Single-pass Pydantic model validation
    |-- renderers.py           # Pure structured text report renderer
    |-- report_schema.py       # Canonical Issue / PhaseReport / ValidationReport
    `-- report_writer.py       # Report file I/O
```

## Three-Phase Validation System

### Phase A: Completeness Check

- Introspects `SUEWSConfig` directly to detect missing critical physics options
  and undeclared extra parameters (without padding omitted optional fields with
  nulls).
- Updates deprecated parameter names to current snake_case names.
- Validates forcing data unless `--forcing off` is selected.
- Leaves blocking missing physics options for the report.

### Phase B: Scientific Validation

- Runs deterministic validation rules for physics parameters, option
  dependencies, land cover, geography, irrigation, STEBBS, radiation/albedo,
  emissivity, and forcing height.
- Collects scientific initialisation suggestions by default.
- Applies scientific transformations only when `--science-fixes apply` is used.

Scientific transformations include CRU-derived initial temperatures, annual and
monthly temperature metrics, DLS/timezone suggestions, deciduous LAI seasonality,
vegetation albedo, snow albedo nullification, CO2/STEBBS nullification,
setpoint/profile cleanup, WWR-dependent nullification, and small land-cover
fraction normalisation within `1e-4`.

### Phase C: Model Compatibility

- Validates the YAML against the SUEWS data model.
- Checks runtime blockers and critical null physics parameters.
- Produces the final YAML/report when used in a combined pipeline.

## Public Interfaces

The preferred Python entry point is `supy.validate_config()` (or
`ValidationEngine` directly), which runs in memory with zero disk writes by
default and supports `write_outputs=True` for staged file publication:

```python
import supy

report = supy.validate_config("config.yml")
if not report.is_valid:
    print(report.to_text())
```

## CLI Integration

`suews-validate config.yml` runs the ABC pipeline and writes:

- `updated_config.yml`
- `report_config.txt`

Phase B scientific transformations are controlled by:

```bash
suews-validate --science-fixes suggest config.yml  # default
suews-validate --science-fixes apply config.yml
suews-validate --science-fixes off config.yml
```

Reports use `ACTION NEEDED`, `REVIEW ADVISED`, `SUGGESTED UPDATES`,
`APPLIED UPDATES`, and `INFO`.

## Development Guidelines

### Adding Catalogue Rules

1. Add the rule implementation to the appropriate file in `catalogue/`.
2. Declare it with `RulesRegistry.add_rule`: its title, the fields it reads and
   judges, when it applies, the problem codes it introduces (`own_codes`) and
   which fields must be usable before it runs (`waits_for`). The docstring of
   `catalogue/rules_core.py` shows an example. No other source file needs an entry.
3. Return `ValidationResult` objects with stable severity values.
4. Give the rule a row in `RULE_CASES` in `test/unit/test_validator_rule_catalogue.py`:
   a configuration with the problem, what is reported and where, one without the
   problem, and what switches the rule off. Put the examples of its issue into
   `EXAMPLES` in `test/unit/test_validator_rule_examples.py`, add its limits to
   `test/unit/test_validator_rule_limits.py`, and rebuild the rulebook pages
   with `python docs/generate_rulebook_rst.py`.

### Adding Scientific Transformations

Keep validation checks and transformations separate:

- validation checks return `ValidationResult`;
- transformations should be exposed through `collect_science_suggestions`;
- YAML mutation belongs behind `run_scientific_adjustment_pipeline`, or behind
  `run_accepted_suggestions` when the user chooses the suggestions.

### Testing

Run the rule tables and the targeted validation tests first:

```bash
pytest test/unit/test_validator_rule_catalogue.py test/unit/test_validator_rule_examples.py test/unit/test_validation.py test/unit/test_yaml_processing.py -v
```

Finish with:

```bash
make test-smoke
```
