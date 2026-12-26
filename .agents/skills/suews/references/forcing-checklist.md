# Forcing data checklist

> CLI: this reference uses unified `suews <subcommand>` syntax. If your install only has the legacy hyphenated entry points (`suews-validate`, `suews-inspect`, `suews-convert`, `suews-schema`, `suews-run`), substitute accordingly. See `../SKILL.md` for the rule.

Before running, verify these eight properties of the forcing file (space- or
tab-delimited text, usually `.txt`, declared at `model.control.forcing.file`;
comma-separated files are rejected by the loaders).

1. **Required columns present** (canonical headers per
   `src/supy/data_model/forcing/variables.py`; file headers are matched
   case-insensitively, but in-memory `pd.DataFrame` forcing needs the canonical
   case):
   - Baseline time coordinates: `iy`, `id`, `it`, `imin` (interval-end timestamp).
   - Baseline meteorological drivers: `U`, `RH`, `Tair` (legacy file alias
     `temp_c`), `pres` (spelled `pres` -- `Press` is rejected because of the
     spelling, not the case), `rain`, `kdown`.
   - Conditional / optional columns: `ldown`, `fcld`,
     `qn` (legacy file alias `qn1_obs`), `qs` (legacy alias `qs_obs`), `qf`
     (legacy alias `qf_obs`), `snow` (legacy alias `snowfrac`), `Wuh` (legacy
     aliases `wu_mm`, `wuh`), `sm` (legacy `xsmd`: rename it if entirely missing,
     otherwise convert with `suews convert --forcing`), `lai`, `kdiff`, `kdir`, `wdir`.
2. **Time index regular** -- same delta between every row. No missing rows.
   Use `pandas.infer_freq` on the parsed index; it should return a fixed
   frequency string.
3. **Time zone consistent** -- pick **UTC** or **local standard time**
   (no DST). Mixing the two within a single run is a hidden
   showstopper.
4. **Units match SUEWS expectations** -- see
   `variable-glossary.md`. Common traps: `pres` in Pa not kPa, `kdown`
   in J/m^2 not W/m^2, `Tair` in K not deg C.
5. **No physically impossible values** -- `RH` in [0.0001, 105] %, `pres` in
   [68, 130] kPa, `Tair` in [-60, 90] deg C, `kdown` in [0, 1400] W/m^2,
   `rain >= 0` mm.
6. **NaN proportion < 1%** per variable. Higher proportions hide silent
   gap-filling failures. `suews diagnose --format json <run_dir>` reports NaN
   proportions in the standard envelope.
7. **Spin-up adequacy** -- at least one full year of forcing prior to
   the analysis window, otherwise soil moisture has not equilibrated.
   For multi-year studies, two-year spin-up is conservative.
8. **Site time zone matches forcing** -- `sites[*].properties.timezone` (UTC
   offset in hours) and `model.control.forcing.timestamp_reference` must match
   the forcing file's local standard time or UTC (there is no `Country` field
   in the YAML schema).

Quick check from the command line:

```bash
suews validate --format json config.yml | jq '.data.verdict, .warnings, .errors'
suews inspect --format json config.yml | jq '.data.forcing_summary'
```

`suews validate` reads the forcing file and writes a report and an updated YAML
next to the config. `--dry-run` applies the same rules to the configuration and
writes nothing, but it leaves out the forcing file, the run period and the
installed engine. Its best `data.verdict` is therefore `config_runnable`, not
`run_ready`. Add `--forcing on` to check these too. Where no engine can run, the
verdict then stays `config_runnable` without a warning; the entry
`backend_readiness` in `data.files[0].rule_evaluations` gives the reason. A saved
state to continue from is not checked by this command, but by the run that starts
from it.

Run `python .agents/skills/suews/scripts/check_forcing_columns.py <forcing>`
(or `plugins/suews/skills/suews/scripts/check_forcing_columns.py` when installed
as a plugin) to verify required headers; it exits non-zero when baseline columns
are missing.

## Where to get forcing data

A fresh user usually has no forcing file. Point them at a source, state exactly
what each needs, and **record the choice in the assumption ledger** (it is a
high-impact input). Reanalysis is a proxy, not site observations -- say so.

- **ERA5 (recommended default reanalysis).** Global hourly, ~1979-present.
  - *Single point / time series*: CDS dataset
    `reanalysis-era5-single-levels-timeseries` -- the cheapest pull for one site
    (give lat/lon + period). Use this for a single SUEWS site.
  - *Gridded*: `reanalysis-era5-single-levels` (hourly) when several sites or a
    region are needed.
  - Needs: a (free) CDS API key, the site **lat/lon**, the analysis period, and
    at least a year of lead-in for spin-up. Variables map to SUEWS forcing as in
    `variable-glossary.md` (2 m air temp, dewpoint -> RH, surface pressure, wind
    components -> U, downward shortwave, total precipitation; optional downward
    longwave).
  - Caveat: reanalysis is coarse (~9-31 km) and *not urban-aware* -- it gives the
    background meteorology, not the local microclimate. Flag this to the user.
- **Local observations** (flux tower, weather station) -- always preferred when
  available; the user supplies the CSV and the checklist above applies directly.
- **Anonymised / synthetic site** (e.g. a hackathon case): the model still needs
  real **lat/lon** for the meteorology. Sue's method -- shift by a latitude band
  (~5 deg) and scatter points roughly near, not on, the real site: "a real case,
  but not a particular case." Never strip the coordinates entirely.

For **site-descriptor** data (land-cover fractions, building morphology,
population) -- as opposed to forcing -- use the authorised registry in
`data-sources.md` (GLAMOUR, ESA WorldCover, GEDI, GHSL). Recommend only those by
name; do not name other GIS datasets from memory.

> Status: SUEWS does not currently ship an automated ERA5 fetch in the public
> tool surface. Until one exists, treat the above as a guided recipe (the agent
> tells the user the dataset, key, and variables; the user runs the pull). An
> integrated fetch is tracked in the MCP next-stage backlog.

## Forcing / measurement height (`z`)

`sites[i].properties.z` is the height the forcing represents. Three rules judge it.
Two findings are errors and stop the run:

- `forcing.height_below_canopy`: `z` is not above the mean building height
  (`land_cover.bldgs.bldgh`, where the site has buildings), not above the canopy
  height that the roughness sublayer scheme works out from buildings and trees
  (where that scheme is active), or not above the displacement height by more than
  the roughness length (where the model computes the two).
- `value.wrong_order`: with `roughness_length_momentum: fixed`, `z` is not above
  `zdm_in` by more than `z0m_in`.

One is a warning, because `z` should sit above the roughness sublayer:

- `forcing.height_unusual`: `z` is below 2x or above 5x the mean building height.
  The lower factor is 1.5 where the building fraction `bldgs.sfr` is 0.35 or more.
  The tallest building height that the active schemes know is compared in the same
  way. A `z` below the buildings gives this warning beside the error.

Why this bites a fresh user:

- Tall buildings with a low `z`: the run stops where `z` is not above `bldgh`.
  Higher up it goes ahead without a word; only `suews validate` gives the warning
  `... is below the minimum allowed (<factor>* mean building height = <n>)`. Check
  whether `z` or `bldgh` is wrong; if both are right, the forcing may come from
  inside the roughness sublayer: record that in the assumption ledger.
- A **scenario edit that changes land cover** (e.g. greening) can change the
  outcome for the same `z`. The lower factor rises from 1.5 to 2 when `bldgs.sfr`
  falls below 0.35, which can bring the warning. Trees taller than the present
  canopy raise the canopy height, which can bring the error. Re-validate after any
  land-cover change.
- If you raise `z` only to clear validation, it no longer matches the height the
  forcing data represents -- record that in the assumption ledger.

> The full rules are the three rulebook entries on the forcing height, which are
> generated from the code: `docs/source/inputs/yaml/rulebook/site.rst`, or
> https://docs.suews.io/latest/inputs/yaml/rulebook/site.html. The page
> `PHASE_B_DETAILED.md`, which a knowledge query may return, gives an older rule
> (an error below 2x). Do not use it.
