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
deps process
deps switch stebbs.enabled false true
deps output DailyState.LAI_Grass
deps path process:soil_moisture water_use.modelled
deps switch laimethod modelled observed
deps config "$sample"
deps source narp_emissivity_snow
deps source 'anthropogenic_co2>biogenic_co2'
deps drift
deps export before.json
deps diff before.json
```

Use a unique dotted suffix for a value or output. Qualify ambiguous names
with the surface or output group. `walls.emis` also accepts `walls.*.emis`.
`process` lists names. Distinguish process:soil_moisture from model.physics.soil_moisture. From an output
ask for its writer with `output`, then use `process` on that name and on one
input process at a time. Use `process` on an input containing @ for its
calculation and `value` for fields. In a path, start at a value
or process and finish at a process or output. Quote links so the shell
leaves `>` alone. Use the pair to see all transfers or copy the exact
declaration key from a process input to select one.

Read the direct recipients first. A value enters a calculation, a choice
can also enable other uses there. Read its role separately from value outputs.
A demand alone shows no physical use. The shipped read condition and the one
derived from recipients (including demands) can differ. A missing active
use leaves the effect unknown. Check the code even if both conditions agree.

`affects` limits onward quantities. Omission allows all, an empty list stops here.
`--next` adds one transfer. Beyond the first process every route is only
possible. Check its quantity, delay in steps, pass and run-time gate.
A field can name checked outputs with outputs=only(...) or NONE. Without
a scope, even the first receipt lists candidates. A demand can coexist
with a value printed by the same process. A path prefers the earliest step, then fewest links, then direct inputs
before starting values. For a value to an output read each first recipient's
line, then the first route in detail. Its condition applies to that route alone.
Read arrival_step as cumulative delay. A pass is one trip
through the surface-temperature iteration. A reader whose phase has
passed can take a saved result next step. Setup and run start never repeat.
A cut leaves absence unknown. Raise the named limit among `--links 4`, `--steps 2` or
`--limit 4000` (receipts and pairs of condition alternatives joined at
transfers) as needed. Internal delays and run-time gates can remain unknown.

Try the new settings in a copy. Check each site and missing block in
`config` and `value --config`. A single option leaves other
conditions open. Config lists unread inputs and omissions by the declarations
after conversion. A switch compares reads, uses, process runs and what has
to be given (authored_when and demands). Inspect conditional changes and link gates
(count in text, list in JSON). Defaults can supply omissions. Missing
requirements in the graph cannot establish that omission will work.

## Review a change

For one changed routine treat the process as an upper bound. Use source
to narrow inputs to the routine. Trace the variable through each caller
and assignment before naming outputs. For update_snow_dens follow density
into snow depth and water holding capacity. A same-step route
from snow through SnowAlb alone says nothing about density.

Export the clean graph to a new file outside the source tree, then diff
that file against the working graph. Read new, gone and changed entries
by process, including affects, step, phase, run-time gates and output scope.
The comparison uses the current schema to test condition equivalence.
It compares declarations. Use drift separately for source changes.

## Check a dependency

1. Use `source` to put the declaration beside the code. Open the numbered
   lines. Separate exact from similar names. Neither proves consumption.
   Missing names leave a question open. For process links inspect both
   sides of the evidence from `dev-ref/process-links.json`.
2. Run `deps drift` or `python -S scripts/data_model/drift.py` before a build.
   Optionally pass changed paths. Check coverage and inspect each nearest
   line. Changed or fewer recorded statements (times defaults to one)
   warn without failing. Only process links are covered. Check field uses,
   statement order, later assignments and preprocessor branches yourself.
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
