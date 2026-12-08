# Probes for freezing one configuration schema per release (#2733)

Starting material only. Fold these into the generator and delete this
directory before the pull request is opened.

- `export_inner.py OUT.json` -- run with a release's own Python environment.
  Exports `SUEWSConfig.model_json_schema()`, sets
  `additionalProperties: false` on every object schema with `properties`
  (recording the ones the export left open), and lists the before, wrap and
  plain validators found through `__pydantic_decorators__`.
- `core_walk.py OUT.json [SOURCES.txt]` -- the complete enumeration: walks
  the validation side of `SUEWSConfig.__pydantic_core_schema__` (skipping
  `serialization`) and records every `function-before`, `function-wrap` and
  `function-plain` node plus enum `missing` hooks, with module, qualified
  name, a hash of the source and the owning models. With a second argument
  it writes every function's source.
- `check_sample.py ARTEFACT.json SAMPLE.yml` -- validates a release sample
  against the closed export with `jsonschema` (Draft 2020-12) and groups the
  errors by path.

Release environments used on 8 Dec 2026: `uv venv --python 3.12`, then
`uv pip install --exclude-newer <last wheel upload time + 1 h> supy==<release> jsonschema pyyaml`
(upload times from `https://pypi.org/pypi/supy/<release>/json`).
