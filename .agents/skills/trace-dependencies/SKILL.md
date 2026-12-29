---
name: trace-dependencies
description: Follow a SUEWS value, option, process or output through the data model and check a dependency against source. Use for a scientist's question or to review a changed transfer. For a systematic read_when audit with executable witness rows use audit-read-conditions. This skill neither validates YAML nor establishes physical sensitivity.
---

# Trace dependencies

Work at a stated revision. Use the checkout's Python environment from its
root, on the designated test host. No simulation is needed. Define this
shell function once. Append `--json` to any query for all output names and
structured results. Text abbreviates long output lists and conditions.

```sh
deps() { PYTHONPATH=src python -m scripts.data_model.trace_dependencies "$@"; }
sample=src/supy/sample_data/sample_config.yml
deps value paved.alb --config "$sample"
deps value bldgh --next
deps value narp_emissivity_snow --option snow_use disabled
deps process leaf_area.growth
deps output DailyState.LAI_Grass
deps path storage_heat.ehc storage_heat.ohm
deps path soil_moisture water_use.modelled
deps switch laimethod modelled observed
deps config "$sample"
deps source narp_emissivity_snow
deps source 'anthropogenic_co2>biogenic_co2'
deps drift
deps export before.json
# After editing the declarations, with the same Python environment
deps diff before.json
```

Use a unique dotted suffix for a value or output. Qualify ambiguous names
with the surface or output group. Use exact process names. From an output
ask for its writer with `output`, then use `process` on that name and on one
input process at a time. Use `process` on an input containing @ for its
calculation and `value` for fields. In a path, start at a value
or process and finish at a process or output. Quote links so the shell
leaves `>` alone. Use the pair to see all transfers or copy the exact
declaration key from a process input to select one.

## Interpret the answer

Read the direct recipients first. A value enters a calculation, a choice
controls it and a demand means omission can stop the run. A demand gives
no evidence of a physical effect. The shipped read condition and the one
derived from recipients (including demands) can differ. A missing active
use leaves the effect unknown. Check the code even if both conditions agree.

Outputs belong to the process. Its inputs need not change every output.
`--next` adds one transfer. Beyond the first process every route is only
possible. Check its quantity, delay in steps, pass and run-time gate.
A field can name checked outputs with outputs=only(...) or NONE. Without
a scope, even the first receipt lists candidates. A demand can coexist
with a value printed by the same process. A path gives one compatible
witness. Read arrival_step as the cumulative delay. A pass is one trip
through the surface-temperature iteration. A reader whose phase has
passed can take a saved result next step. Setup and run start never repeat.
A cut search leaves absence unknown. Increase `--links 4`, `--steps 2` or
`--limit 4000` (receipts and pairs of condition alternatives joined at
transfers) as needed. Conditions cannot settle run-time gates.

With a file, read the per-site answer before the general routes. With one
option, the remaining conditions still apply. A switch compares reads,
uses and process runs separately. Inspect conditional changes too. These
are declarations for the selected options, without checking admissibility.
Config lists given but unread and read but omitted values by the declarations
after schema conversion. Defaults can supply omissions.

## Review a change

Export the clean graph to a new file outside the source tree, then diff
that file against the working graph. Read new, gone and changed entries
by process, including step, phase, run-time gates and output scope.
The comparison uses the current schema to test condition equivalence.
It compares declarations. Use drift separately for source changes.

## Check a dependency

1. Use `source` to put the declaration beside the code. Open the numbered
   lines. Name matches include declarations and unrelated components.
   Missing names leave a question open. For process links inspect both
   sides of the evidence from `dev-ref/process-links.json`.
2. Run `deps drift` after a source change, or pass changed repository-relative
   paths, for example `deps drift src/suews/src/suews_ctrl_driver.f95`.
   Check the count. A missing or edited statement in its named routine
   gives a warning and a successful exit. Unchanged text cannot establish
   that a surrounding guard, caller or array index is still right.
3. Follow the actual value from Python and the Rust bridge into the kernel.
   Track defaults, renamed members, packing order, units, array bounds and
   surface indices. Match actual to dummy arguments and resolve ASSOCIATE
   names. Find the first expression or branch that consumes the value.
   A copy or a matching name alone settles nothing. Separate a requirement
   on omission from consumption. For a transfer trace the writer's result
   to the reader before another assignment can replace it.
4. Check switches on both sides and at callers. Try a valid setting on
   either side of the condition. Check zero area, fallback values and
   masking separately. Distinguish fresh starts from restarts. Follow
   lenday_id and qn_av through the first step, where new assignments can
   replace the starting values before a later read. Check the step and
   convergence pass on feedback links.
5. Report **agrees**, **wrong** or **open** for each claim. Give revision,
   route, settings, declaration, exact statement with path, symbol and line,
   guards, inference and what remains unchecked. Reserve agreement for a
   traced use and matching condition. State what would settle an open case.
6. For a correction, change the owning field's provides_to or per-child
   override, the calculation's value_uses, or the process transfer in
   core/links_*.py and its evidence together. Check runs and output scope.
   For read_when hand the case to audit-read-conditions. Add a regression
   for the disputed setting, rerun the question, drift and
   `python -m pytest test/unit/test_process_links.py test/tooling/test_trace_dependencies.py test/tooling/test_check_against_source.py`.
   A second reader who did not write the change confirms it independently
   from the steps without being told the expected answer.
