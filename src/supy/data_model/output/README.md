# SUEWS output-variable definitions

## Overview

`OUTPUT_REGISTRY` is the source of truth for Python-side output labels and
metadata. It supplies variable names, units, descriptions, temporal aggregation
rules, groups, and selection levels. The compiled model still produces the
numerical arrays; separate checks compare its per-group column counts with the
registry. A count match does not by itself prove the scientific meaning of each
compiled column.

Query the live registry size with `len(OUTPUT_REGISTRY.variables)` rather than
copying the count into code or documentation.

## Groups and contract scope

The output contract classifies groups according to their current intended
stability:

| Scope | Groups |
|-------|--------|
| coordinate | `datetime` |
| stable | `SUEWS`, `snow`, `ESTM`, `RSL`, `BL`, `DailyState` |
| provisional | `EHC`, `BEERS`, `SPARTACUS`, `STEBBS`, `NHood` |
| internal | `debug` |

These classifications are exposed by `OUTPUT_GROUP_SCOPES`. Output contract
`1.0.0` freezes the registry projection after the observable layouts were
validated. Output contract `1.1.0` adds the supported saved-output timestamp
references, with `follow` retaining the forcing clock by default. Output
contract `1.1.1` corrects the descriptions of `Drainage`, `ROSoil`, `ROImp`,
`ROVeg` and `ROWater` to match what the kernel computes, leaving every name,
unit, group and layout unchanged. Output contract `1.1.2` corrects further
descriptions found to disagree with the kernel, among them `flag_RSL`, the RSL
profiles, the BEERS sunlit fractions and the DailyState water use and OHM
coefficients, and the units of `beta`, `DecidCap` and the DailyState water use,
leaving every name, group, aggregation and layout unchanged. Output contract
`1.1.3` rewords descriptions for clarity and consistency, among them the
truncated-looking `flag_RSL` text, and corrects six that disagreed with the
kernel (`HDD1_h` to `HDD4_T5d`, `UStar_heat`, debug `vsmd` and `dsp`). Output contract `1.1.6` corrects the units of
`Sd_*` (m), `Tsnow_*` (K) and `LAIlumps` (-), and the descriptions of `Ts`, `Tsurf`, the
BEERS `Tg`, `Tw` and `SVF_BdVeg`, `AddWater`, NHood `iter_count` and the RSL
parameters missing under MOST. Output contract `1.1.7` describes the debug
`x_exp` column as `G_sm*(vsmd - dsp)`, the expression the kernel now writes
after a sign error in `S2` was corrected. Output contract `1.1.8` describes the
BEERS `DirectRad` (direct beam normal to the sun) and `DiffuseRad` (diffuse on
the horizontal) columns as the kernel now writes them, after their values were
found swapped. Output contract `1.1.9` writes every unit in the CF notation
of `supy.units` (water stores in `kg m-2`), leaving every value, name, group
and layout unchanged. Output contract `2.0.0` converts written water fluxes to
interval-mean `kg m-2 s-1` rates. Output contract `2.1.0` appends seven EHC
diagnostics to the end of the EHC group (`dUdt_EHC`, `QBot_EHC`, `QIndoor_EHC`,
`QF_Bldg`, `QF_Air`, `T_Indoor_EHC`, `T_Deep_EHC`); existing columns are
unchanged. Output contract `3.0.0` marks `Tsurf` as deprecated, moves it from the
default to the extended output level (so legacy `output_level=2` text files drop
`Tsurf`, making this a major release), and describes `Ts` as the aerodynamic
surface temperature (with EHC, the area-weighted solved surface temperature);
`output_level=0` and `output_level=1` text layouts, OOP DataFrame columns,
values, names, units, groups and catalogue ordinals are unchanged. Output contract `3.1.0`
appends nine explicitly named DailyState water-use columns (`WU_<veg>_total`,
`WU_<veg>_auto`, `WU_<veg>_manual` for `EveTr`, `DecTr` and `Grass`) with the
same values as `WU_<veg>1..3`, and marks the numbered columns as deprecated in
their descriptions; existing columns, ordinals, levels and values are
unchanged. Output contract `3.1.1` describes the STEBBS `QEC_bldg_FA` column as
the energy consumption plus sensible occupant metabolism, with latent
metabolism not included, as the kernel computes it; every name, unit, group,
ordinal, level and value is unchanged. Output contract `4.0.0` removes the
`Tsurf` column from the `SUEWS` group (breaking change; use `Ts`), shifting
subsequent `SUEWS` column ordinals by one while leaving all remaining column
names, units, levels and values unchanged. Output contract `4.0.1` states in
the description of every STEBBS `_FA` column that it is a flux per building
footprint area, as the kernel computes it; every name, unit, group, ordinal,
level and value is unchanged. Output contract `5.0.0` renames four
DailyState columns in place (breaking change): `HDD3_Tmean` to `Tmean`,
`HDD4_T5d` to `Tmean_5d`, `P_day` to `Rain_daily` and `DaysSR` to
`DaysSinceRain`, with descriptions that state what each holds; ordinals, units,
levels and values are unchanged. `former_names.py` maps each retired name to its
replacement so that a lookup of the old name names the new one. Output contract `6.0.0`
removes the nine numbered DailyState water-use columns `WU_<veg>1..3`
(breaking change; use `WU_<veg>_total`, `WU_<veg>_auto` and `WU_<veg>_manual`,
which hold the same values), shifting later DailyState ordinals by nine. Output contract `7.0.0`
removes the `QHinit` column from the `SUEWS` group (breaking change; use `QH`,
which it always equalled at output), shifting later `SUEWS` ordinals by one.
Output contract `8.0.0-dev.1` (development; heading for `8.0.0`) replaces the
DailyState mean departures `HDD1_h` and `HDD2_c` in place with daily heating
and cooling degree days (`HDD_daily`, `CDD_daily`, `K d`, `time: sum`, `SUM`
aggregation); inactive terms are missing and active zero remains zero. See the
[migration guide](../../../../docs/source/outputs/index.rst#daily-heating-and-cooling-degree-days).

A group is covered when that group is
present; the contract does not promise that every optional group is emitted by
every run.

## Architecture

```text
Per-group OutputVariable definitions
    |
    v
OUTPUT_REGISTRY
    |-- pandas labels and aggregation rules
    |-- generated RST reference
    `-- get_output_contract_catalogue()
```

`get_output_contract_catalogue()` returns a cached, in-memory deterministic
projection of the registry. The catalogue is constructed only when requested.
Each variable is identified by `(group, name)`, and its zero-based ordinal is
derived from registry order. The catalogue does not create a second registry.

Common value metadata is recorded once for the catalogue. It describes the
missing-value encoding when a group is present in each representation; the
format-specific placement of coordinate fields is handled separately:

- values are numeric scalars;
- pandas output uses `NaN` for missing values;
- text output uses the `-999.0` sentinel;
- Parquet uses null values.

The representation metadata also declares `follow` as the default timestamp
reference and lists the supported `follow`, `utc`, `local_standard_time`, and
`daylight` policies.

`output_contract_json_schema()` returns the JSON Schema for this in-memory
catalogue. Each registered version, frozen release or development version
(`X.Y.Z-dev.N`, see `dev-ref/schema/data_interface_versioning.rst`), stores
`catalogue.json`, `catalogue.schema.json`, and `manifest.json` under
`artefacts/<version>/`.
`OUTPUT_VERSIONS` records the SHA-256 digest of the exact canonical manifest
bytes, which in turn contain the catalogue and schema digests.

## Core models

- `OutputVariable`: metadata for one registry entry.
- `OutputVariableRegistry`: ordered collection and query methods.
- `AggregationMethod`: resampling behaviour (`T`, `A`, `S`, or `L`).
- `OutputGroup`: logical output group.
- `OutputLevel`: variable-selection level used by SUEWS text output.

Definitions are organised in one module per group, such as `suews_vars.py`,
`snow_vars.py`, and `dailystate_vars.py`. Add new variables to the appropriate
group module; do not edit the contract catalogue directly.

## Usage

```python
from supy.data_model.output import (
    OUTPUT_REGISTRY,
    OutputGroup,
    get_output_contract_catalogue,
)

suews_variables = OUTPUT_REGISTRY.by_group(OutputGroup.SUEWS)
qh = OUTPUT_REGISTRY.by_name("QH")
aggregation_rules = OUTPUT_REGISTRY.get_aggregation_rules()

first_contract_entry = get_output_contract_catalogue().variables[0]
print(first_contract_entry.group, first_contract_entry.name)
```

`by_name()` returns the first matching name across all groups. Use a group
filter when the same variable name occurs in more than one group.

The compatibility DataFrame is available through `OUTPUT_REGISTRY.to_dataframe()`.
It has a `(group, var)` index and `aggm`, `outlevel`, and `func` columns.

## Documentation and tests

Generate the RST reference from the repository root with:

```bash
python docs/generate_output_variable_rst.py
```

Check the stored release against the registry with:

```bash
python scripts/lint/check_output_contract_artefacts.py
```

The generator preserves registry order so that the reference agrees with
contract ordinals. Focused registry and contract tests live under
`test/data_model/`.

## Files

```text
src/supy/data_model/output/
|-- __init__.py          # Public exports
|-- variables.py         # Registry models and enums
|-- contract.py          # Output-owned contract projection
|-- registry.py          # Registry assembly
|-- version.py           # Output contract version history
|-- artefacts/           # Immutable versioned catalogues and manifests
|-- *_vars.py            # Per-group variable definitions
`-- README.md
```

Related integration points are `src/supy/_post.py`, `src/supy/_save.py`, and
`docs/generate_output_variable_rst.py`.
