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

Audit Gates
-----------

Two automated gates defend the invariant that a schema bump lands
with everything it needs:

**CI workflow: schema-version-audit**
   ``.github/workflows/schema-version-audit.yml`` runs on every PR and
   fast-skips when no YAML-owned model under ``src/supy/data_model/core/``
   or shipped sample configuration changed. It invokes
   ``scripts/lint/check_schema_version_bump.py``, which fails if
   either (a) the YAML configuration shape changed but
   ``CURRENT_SCHEMA_VERSION`` did not, or (b)
   ``CURRENT_SCHEMA_VERSION`` moved but neither
   ``dev-ref/schema/schema_versioning.rst`` nor
   ``docs/source/inputs/transition_guide.rst`` was touched.

**Bypass label: 0-ci:schema-audit-ok**
   For genuinely cosmetic diffs (docstring edits, comment
   reformatting, non-structural ``sample_config.yml`` tweaks) a
   maintainer can attach the ``0-ci:schema-audit-ok`` label to the PR.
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
valid and append-only; contract-specific checks own content drift.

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
- ``src/supy/util/converter/`` -- the converters behind
  ``suews convert`` (CLI in ``src/supy/cmd/table_converter.py``),
  covering legacy table conversion and cross-release YAML upgrades.
- ``src/supy/cmd/schema_cli.py`` -- ``suews schema`` CLI entry
  point.
