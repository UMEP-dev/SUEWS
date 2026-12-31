# Searches: where a consumer of a config field hides

Each entry names a place to look and the search that finds it. None says what
the code there does: read it at your own revision and record what you find
with `path::symbol:line`. Run the searches from the repository root; each
returned at least one hit at `af9853135d`. If one returns nothing at your
revision, say so in the report and search for the replacement.

Origin: the places that a code-reading adjudication of nine field families
(6 Dec 2026), the first use of this skill and its outside reviews had to find.
An earlier version of this file also stated what each place does; outside
review found some of those statements wrong or incomplete, so they were cut.

Pick the entries that fit the parameter; most concern one family of fields.
Entries under `src/supy/data_model/` and the last section are for step 5 and
later, not for the blind part: there, take the older names from
`src/suews_bridge/src/field_renames.rs` alone.

## Options

- Codes and names of the method options:
  `src/suews_bridge/src/option_codes.rs`,
  `src/suews_bridge/src/written_options.json`,
  `grep -n "PARAMETER.*::.*=" src/suews/src/suews_ctrl_const.f95`.
  Two options can share a value name such as `variable`: always name the option.

## Spellings

- Field-name ledger and rename tables, Python and Rust:
  `src/supy/data_model/core/field_names.tsv`,
  `src/supy/data_model/core/field_names.py`,
  `src/suews_bridge/src/field_renames.rs`. A rename table maps names; it is
  not itself a consumer, so grep the renamed spelling too.
- Legacy fused names the bridge parses, for example:
  `grep -rn "snowpacklimit" src/suews_bridge/src`.
- Blocks folded into one method code, for example:
  `grep -n "stebbsmethod" src/suews_bridge/src/field_renames.rs`.

## Bridge (`src/suews_bridge/src/`)

- Parse helpers. Read each body's missing-key branch; a helper's name does
  not tell you what omission does:
  `grep -n "^fn require\|^fn parse_optional" src/suews_bridge/src/yaml_config.rs`.
- List-length checks (exact or minimum):
  `grep -n "fn require_list_length" src/suews_bridge/src/yaml_config.rs`.
- Fallbacks from one field to another (fixed-string search):
  `grep -nF "fallback to temperature[0]" src/suews_bridge/src/yaml_config.rs`,
  then read the neighbouring parses for others.
- Validity tests that run before a method test:
  `grep -n "require_option" src/suews_bridge/src/yaml_config.rs`.
- Single-precision thresholds:
  `grep -n "_f32 as f64" src/suews_bridge/src/yaml_config.rs`.
- Optional values and where they are copied:
  `grep -n "parse_optional_numeric" src/suews_bridge/src/yaml_config.rs`;
  follow each parsed value to its first use.
- The loaders, which differ by route:
  `grep -n "fn load_run_config" src/suews_bridge/src/*.rs`.

## Kernel (`src/suews/src/`, `src/suews/ext_lib/`)

- Every use of a component, case-insensitive, including `%component` and
  `ASSOCIATE` aliases: `grep -rin "<component>" src/suews/src src/suews/ext_lib`.
- Commented-out gates near live ones, for example:
  `grep -in "^ *! *IF *(.*SnowUse" src/suews/src/suews_ctrl_driver.f95`.
- Output routines, where a value can reach an output column:
  `grep -in "update_outputLine" src/suews/src/suews_ctrl_driver.f95`.
- Value tests that choose a branch (sentinels, validity):
  `grep -in "is_valid_bioco2_val\|all_veg_present\|iv_first" src/suews/src/suews_phys_biogenco2.f95`,
  `grep -n "\-999" src/suews/src/suews_phys_ehc.f95`. A branch chosen by a
  value is a candidate premise for a declared over-inclusion only after
  verifying that no enclosing switch or site-data gate already settles the
  read.
- Arrays assigned before use: `grep -in "OHM_coef" src/suews/src/suews_phys_ohm.f95`.
- Zero-fraction handling: `grep -in "subroutine ReDistributeWater" src/suews/src/suews_phys_waterdist.f95`,
  and the `sfr` weighting at each other use.
- Vendored code: `ls src/suews/ext_lib`; follow arguments into it.

## Python

- Python steps that prepare kernel inputs, for example:
  `grep -rn "soil_field_capacity" src/supy/util/_forcing.py`.
- The two serialisations of a configuration:
  `grep -n "def _grid_config_jsons\|def config_to_engine_yaml" src/supy/_run_rust.py`.
- Validator transforms that change input before the model sees it (out of
  scope unless traced):
  `grep -n "^def plan_.*_patches" src/supy/data_model/validation/pipeline/patches.py`.

## The test's tables and helpers

`grep -n "^_SOURCE_WITNESSES\|^_DECLARED_OVER_INCLUSIONS\|^def _admissible\|^def _balanced\|^_STEBBS_STORAGE" test/unit/test_read_conditions.py`.
The comment above each table states what a row means; it is the source.
