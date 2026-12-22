:doc-source: hand-written

Configuration Schema Development
================================

.. note::
   This page is for developers working on the SUEWS data model. Users
   should refer to :ref:`schema_versioning` for the user-facing
   policy and to :ref:`transition_guide` for YAML upgrade paths.

Configuration Schema Versioning Basics
--------------------------------------

- Released schema labels are **CalVer** (``YYYY.M``), aligned with the
  SUEWS release in which each shape first shipped. Between releases the
  label carries a ``.devN`` suffix (``YYYY.M.devN``) that moves once per
  structural PR and is dropped when the release collapses the cycle. The
  current label lives in ``CURRENT_SCHEMA_VERSION`` in
  ``src/supy/data_model/configuration/version.py``.
- SUEWS model versions (for example ``2026.4.3``) track code; schema
  versions track the YAML structure. One schema usually spans several
  SUEWS releases.
- The registry in ``src/supy/util/converter/yaml_upgrade.py::_HANDLERS``
  is the single source of truth for compatibility:
  ``is_schema_compatible(old, current)`` returns ``True`` iff
  ``(old, current)`` has a registered handler (or the labels match).
  There is no separate compatibility table.

When a Configuration Schema Bump Is Required
--------------------------------------------

Bump when a PR changes a YAML-owned model under
``src/supy/data_model/core/`` in a way that prevents a previously valid
YAML from round-tripping:

- Rename a public field (for example ``DeepSoilTemperature`` ->
  ``AnnualMeanAirTemperature``).
- Remove a public field (for example ``MinimumVolumeOfDHWinUse``).
- Change a public field's type or shape (scalar -> profile dict; make a
  previously optional field required).
- Add a required field without a sensible default.
- Restructure a nested section (split, merge, or re-key).
- Tighten an enum or literal so a previously accepted value is now
  rejected.
- Change what an existing valid YAML does even though it still loads:
  a new field whose default changes the outcome of settings users
  already have, or a changed default for an existing field.

Do **not** bump for:

- Adding an ``Optional`` field whose default reproduces the previous
  behaviour for every YAML that was valid before.
- Adding an output variable under ``src/supy/data_model/output/``.
- Validator rule tightening that rejects scientifically wrong but
  structurally valid YAMLs (the shape is unchanged).
- Internal refactors that leave the YAML surface identical.

Bump Procedure
--------------

When a bump is required, touch every item below in the same PR. The
definitive checklist is in
``.claude/rules/python/schema-versioning.md``.

1. Edit ``src/supy/data_model/configuration/version.py``: move
   ``CURRENT_SCHEMA_VERSION`` to the next label -- ``"<target>.dev1"``
   for the first structural PR after a release, the next ``.devN`` for
   later PRs, and the plain CalVer label (shortest form, ``"YYYY.M"``)
   only in the release PR that collapses the cycle -- and add a
   ``SCHEMA_VERSIONS`` entry describing precisely what changed, with
   issue / PR links.
2. Bump ``schema_version`` in
   ``src/supy/sample_data/sample_config.yml`` to match, then regenerate
   the one-month test sample carved from it with
   ``python test/fixtures/sample_short/make_sample_short.py`` and commit
   the result (a test compares the committed sample with a fresh
   regeneration).
3. Register a handler in
   ``src/supy/util/converter/yaml_upgrade.py::_HANDLERS`` keyed by
   ``(previous_schema, new_schema)``. Express deltas through the
   rename / drop tables plus any bespoke reshaping. Every drop must
   carry a ``reason`` so Pydantic's ``extra="ignore"`` does not
   silently swallow the user's value.
4. If the bump rides a formal release (never on a ``.devN`` bump),
   vendor a fixture at
   ``test/fixtures/release_configs/<release-tag>.yml`` capturing the
   outgoing shape. ``test/unit/test_release_compat.py`` picks it
   up automatically via ``_PACKAGE_TO_SCHEMA``.
5. If the bump rides a formal release, record the release tag and its
   schema label in the model-version registry,
   ``src/supy/_model_registry/registry.yaml``.
   ``_PACKAGE_TO_SCHEMA`` in ``src/supy/util/converter/yaml_upgrade.py``
   is derived from that registry; its literal fallback,
   ``_PACKAGE_TO_SCHEMA_FALLBACK``, and the expected map in
   ``test/unit/test_package_to_schema_derived.py`` must be extended to
   match.
6. Sync user-facing documentation: update
   :ref:`schema_versioning` (version history and illustrative
   labels), add a per-release entry in :ref:`transition_guide`
   (rename/drop summary + the ``suews schema migrate`` command), and
   if a release is involved, note the migration chain in the
   matching ``.github/releases/<release>.md`` release notes (which
   feed both GitHub Releases and ``https://suews.io/releases/``).

Freezing a Release's Schema
---------------------------

Each formal release keeps a frozen copy of its configuration schema,
exported from its own published wheel, under
``src/supy/data_model/configuration/artefacts/<lineage>/<release>/``
(``schema.json`` and ``manifest.json``, indexed by
``artefacts/index.json``). The lineage label is the release's
``schema_version`` in ``registry.yaml``. Freezing installs the published
wheel, so it happens after the release, in two PRs; the release manual
(``dev-ref/RELEASE_MANUAL.md``, steps 4 and 8) holds the authoritative
steps and checklist:

1. In the release PR of every formal release, whether or not the release
   bumps the schema: vendor the release's sample to
   ``test/fixtures/release_configs/<tag>.yml`` and add the tag with its
   ``schema_version`` to ``registry.yaml``. Steps 4 and 5 above describe
   both, but only for a bump that rides a release; the freezer needs them
   for every formal release (it freezes only releases with a
   ``schema_version`` in the registry, and its tests read each formal
   release's vendored sample). Then add the tag
   to ``CURRENT_SCHEMA_VERSIONS`` in
   ``scripts/data_model/freeze_configuration_schema.py``, and run
   ``python scripts/data_model/freeze_configuration_schema.py
   --mark-pending <tag>``, which adds the tag to ``pending`` in
   ``index.json`` and runs ``--check``.
2. Once the wheel is on PyPI, in a follow-up PR run
   ``python scripts/data_model/freeze_configuration_schema.py --release
   <tag>``, which installs the wheel in its own environment, exports the
   schema twice, writes the leaf and drops the tag from ``pending``.
   Measure the supplement as described below, then add the release's pins in
   ``test/unit/test_frozen_configuration_schema.py`` as the manual says.

For each measurement, install the exact wheel file from the manifest
into a fresh environment with the recorded Python, Pydantic, pydantic-core
and dependency cut-off. Include ``jsonschema``. Outside the checkout, set
``repo`` to its absolute path, ``leaf`` to the frozen release directory,
``tag`` to the release tag and ``evidence`` to a fresh directory. Run
the following with the wheel environment's interpreter.

.. code-block:: bash

   python "$repo/scripts/data_model/freeze_configuration_inputs.py" \
     --schema "$leaf/schema.json" --out "$evidence/$tag.json" \
     --evidence "$evidence" --audit-singletons

Repeat in a second fresh environment and compare both supplements and
``saved.yml`` byte for byte. The generator inventories reachable before
validators and checks the sample and saved configuration through the runtime
matcher. Review each new validator and record its measured operation or
explicit exclusion. Copy the supplement to ``artefacts/input_forms/<tag>.json``,
add its ``sha256:<hex>`` digest under the tag in ``input_forms/index.json``
and copy ``saved.yml`` to ``test/fixtures/release_configs/saved/<tag>.yml``.
Run the freezer with ``--append-only origin/master`` as well as ``--check``.

``python scripts/data_model/freeze_configuration_schema.py --check``
verifies the tree without installing anything, including the supplement
vocabulary, field paths and wheel and schema pins. It also checks the digest chain, the
canonical bytes, the closure of every object schema, the pending rule and
agreement with ``registry.yaml``. A released leaf never changes; ``--release``
refuses to rewrite one whose ``schema.json`` or manifest differs, apart
from the manifest's record of the freezing environment (which is kept as
committed), unless ``--force`` is given,
which is meant only for fixing the generator.

Each manifest records ``source``, the commit the schema is exported from
(a full SHA), and the evidence for it. ``wheel-commit-hash`` (the wheel's
``supy/_version_scm.py`` names it) and ``release-build-run`` (the release
workflow's run on the tag built from it) name the build commit.
``wheel-build-time`` names a build commit inferred, not proven, from the
build time of the release's manylinux x86_64 wheel on PyPI (the cp312
wheel, or the abi3 one), whatever platform the freezer runs on: the files
of a manylinux wheel carry one zip timestamp, the build time on the
runner's UTC clock, while macOS and Windows wheels carry several. The
inferred commit is the newest first-parent commit of ``origin/master`` (or
``--base-ref``) committed at or before that time, the first such commit met
walking first-parent history from the tip (``git rev-list --first-parent
--min-age -n 1``), not a date sort. The timestamp rule carries the
inference: it was checked against the two releases with a direct record of
their build commit, 2026.4.3 and 2026.6.5, on their manylinux wheels. It
rests on two premises: that the release was built from the first-parent
tip of the base ref, and that committer dates order commits as they
landed (merge-queue commits are dated when queued, not when they land).
It names the wrong commit if either fails, for example when a commit that
leaves the packaged sources unchanged is dated at or before the build
time but landed after the checkout, or when the release was built from a
commit behind the tip; it also needs the base ref fetched before the
freeze (the freezer warns when the inferred commit is the tip of the base
ref). A workflow run record or a commit hash in the wheel would settle it. The inferred
commit is also required to match the manylinux wheel's package sources,
apart from files generated at build time, but that check only guards
against a commit with different sources: several consecutive commits match
each wheel. ``sources-match-wheel`` names a commit
given with ``--source-commit`` whose sources match the wheel but which is
not the build-time commit, so it is not necessarily the build commit;
several commits can match, and the schema export is the same from any of
them. The comparison runs from the wheel to the commit only: a commit
holds package files the wheel does not ship. ``--release`` records
``wheel-commit-hash`` when the wheel names a commit and ``wheel-build-time``
otherwise, refusing a manylinux wheel whose files carry more than one
timestamp;
``--source-commit <sha>`` overrides the inference. For a release already
frozen it carries the committed ``source`` forward and refuses another
commit unless ``--force`` is given.
``--reexport [<tag> ...]`` fails closed: the commit must already be in the
clone (nothing is fetched by SHA) and an ancestor of ``origin/master``, or
of ``--base-ref``, or none of its code is imported. It then rebuilds the
release's dependency environment, exports the schema from ``git archive``
of that commit and fails unless the export and the committed
``schema.json`` match the manifest's digest; it needs the network, ``uv``
and the base ref's full history. ``--append-only <base>`` fails if a file
of a release frozen at the tip of ``<base>`` changed in any byte or
vanished, so a branch behind a base that has since gained a leaf must be
rebased first. ``--check`` also refuses any file in a leaf other than
``schema.json`` and ``manifest.json``.

Each manifest also records ``bases``, a map from every configuration model
of the release that has a pydantic base other than ``BaseModel`` to its base
models, taken from the release's own installed package; a model absent from
the map has none. It is keyed by class ``__name__``, not by the ``$defs`` keys of
``schema.json``: a generic parametrisation is a model of its own, such as
``RefValue[EmissionsMethod]`` with base ``RefValue``. The export refuses a
release in which two different models share a class name, because the map
could not tell them apart.

The loader, converter and migrator use the frozen schemas and measured
supplements for :ref:`configuration source resolution <configuration_source_resolution>`. Schema display,
export, validation and the MCP ``suews://schema/{version}`` resource
continue to generate schemas from the current models.

Audit Gates
-----------

Two automated gates defend the invariant that a schema bump lands
with everything it needs:

**CI workflow: schema-version-audit**
   ``.github/workflows/schema-version-audit.yml`` runs on every PR. It
   invokes ``scripts/lint/check_schema_version_bump.py``, which exports the
   configuration schema from the base and from the PR, compares the two and
   fails if either (a) they differ in a field, type, option, default, unit or
   limit but ``CURRENT_SCHEMA_VERSION`` did not move, or (b)
   ``CURRENT_SCHEMA_VERSION`` moved but neither
   ``dev-ref/schema/schema_versioning.rst`` nor
   ``docs/source/inputs/transition_guide.rst`` was touched. The failure
   lists each YAML path that differs. A change that leaves the schema alone
   but alters how a file is read or run does not show here; the reviewer
   decides whether it needs a bump.

**Bypass label: 0-ci:schema-audit-ok**
   When a schema change needs no bump (an optional field whose default
   leaves existing files as they were, a limit that only rules out
   impossible values) a maintainer can attach the
   ``0-ci:schema-audit-ok`` label to the PR.
   The workflow reads labels before running and short-circuits when
   the label is present. Contributors should **not** add the label
   themselves -- the failure message is the prompt to open a review
   conversation.

The ``prep-release`` and ``audit-pr`` skills (under
``.agents/skills/``) encode the same checklist so a release or a review-in-progress cannot silently drift
past a missing bump.

Forcing and output version histories follow the independent semantic-version
policy in :ref:`data_interface_versioning`. The
``data-interface-version-audit`` workflow checks that those histories remain
valid, that frozen releases stay append-only and that at most one development
version follows them; contract-specific checks own content drift.

Configuration Schema Management Commands
----------------------------------------

The ``suews schema`` command exposes the schema management
operations (``info``, ``version``, ``migrate``, ``export``). See
:ref:`schema_cli` for how they fit together and the generated
:ref:`api_command_line` reference for every option.

Generating JSON Schema
----------------------

JSON Schema files can be generated from the Pydantic models for IDE
autocomplete and external validation. The authoritative validation
is always performed by the Pydantic models at runtime.

Generate locally with the installed package:

.. code-block:: bash

   suews schema export -o schema.json

``python .github/scripts/generate_schema.py`` is a thin wrapper around
``python -m supy.data_model.configuration.exporter``, which writes the
versioned schema files intended for publication rather than a single
schema file.

Python API
----------

.. code-block:: python

   import yaml

   from supy.data_model.configuration import generate_json_schema
   from supy.data_model.configuration.migration import SchemaMigrator

   # The published JSON Schema (what ``suews schema export`` writes)
   schema = generate_json_schema()

   # Migrate a YAML mapping to the current schema via the registered
   # handler chain; the source version is read from ``schema_version``
   with open("old_config.yml", encoding="utf-8") as f:
       old_config = yaml.safe_load(f)
   upgraded = SchemaMigrator().migrate(old_config)

Implementation Map
------------------

- ``src/supy/data_model/configuration/`` -- configuration schema version registry and
  compatibility helpers.
- ``src/supy/data_model/forcing/version.py`` -- forcing contract version
  ownership and release history.
- ``src/supy/data_model/output/version.py`` -- output contract version
  ownership and release history.
- ``src/supy/data_model/configuration/migration.py`` -- ``SchemaMigrator``
  that consults the handler registry.
- ``src/supy/util/converter/yaml_upgrade.py`` -- migration handlers
  and the ``release-tag -> schema`` mapping derived from the registry.
- ``src/supy/_model_registry/registry.yaml`` -- the model-version
  registry: every release tag with the schema label it shipped.
- ``src/supy/data_model/configuration/frozen_schema.py`` and
  ``src/supy/data_model/configuration/artefacts/`` -- the frozen
  configuration schema of each formal release and its reader,
  ``schema(label)``.
- ``scripts/data_model/freeze_configuration_schema.py`` (with
  ``freeze_configuration_schema_inner.py``, which runs inside each
  release's environment) -- writes and checks the frozen schemas.
- ``src/supy/util/converter/`` -- the converters behind
  ``suews convert`` (CLI in ``src/supy/cmd/table_converter.py``),
  covering legacy table conversion and cross-release YAML upgrades.
- ``src/supy/cmd/schema_cli.py`` -- ``suews schema`` CLI entry
  point.
