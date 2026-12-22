:doc-source: hand-written

.. _data_interface_versioning:

Data-interface versioning
=========================

SUEWS has three independently governed data interfaces:

``YAML configuration schema``
   Describes the structure accepted by ``SUEWSConfig``. Its CalVer version and
   migration chain remain under :ref:`schema_versioning`.

``Forcing contract``
   Describes the forcing data accepted by SUEWS. It owns
   ``src/supy/data_model/forcing/version.py``.

``Output contract``
   Describes the output data produced by SUEWS. It owns
   ``src/supy/data_model/output/version.py``.

A change to one interface does not consume a version of either of the others.

Current status
--------------

The current versions are ``CURRENT_FORCING_VERSION`` in
``src/supy/data_model/forcing/version.py`` and ``CURRENT_OUTPUT_VERSION`` in
``src/supy/data_model/output/version.py``; ``suews contracts info`` prints both
with their digests. At the time of writing forcing is ``2.1.0`` and output is ``8.0.0-dev.1`` (last frozen release ``7.0.0``). The paragraph
below summarises each release; the version histories themselves
(``FORCING_VERSIONS`` and ``OUTPUT_VERSIONS`` in the same files) are the
authoritative list. The output history has no ``1.1.4`` or ``1.1.5`` entry.
Forcing ``2.1.0`` adds a canonical declared water-rate unit while retaining legacy undeclared amounts.
Forcing ``1.1.0`` added UTC as an opt-in timestamp reference while
retaining local standard time as the default; ``1.2.0`` corrects snow-cover
requiredness to reflect its physics-dependent use. Forcing ``2.0.0`` replaces
selector-dependent ``xsmd`` with instantaneous liquid content ``sm`` in
``kg m-2`` at the same position 20. The internal deficit is derived from
field capacity and available water capacity after content interpolation. Output ``1.1.0`` adds
configurable saved-output timestamp references while retaining the forcing
clock by default; ``1.1.1`` corrects the descriptions of five water-balance
variables to match what the kernel computes, leaving every name, unit, group
and layout unchanged; ``1.1.2`` corrects further descriptions, and the units of
``beta``, ``DecidCap`` and the DailyState water use, again leaving every name,
group, aggregation and layout unchanged; ``1.1.3`` rewords descriptions for
clarity and consistency and corrects six that disagreed with the kernel; ``1.1.6`` corrects the units of the snow depth, snow surface
temperature and LUMPS phenology factor, and the descriptions of further
columns that disagreed with the kernel; ``1.1.7`` describes the debug ``x_exp``
column as ``G_sm*(vsmd - dsp)``, the expression the kernel now writes;
``1.1.8`` describes the BEERS ``DirectRad`` and ``DiffuseRad`` columns as the
kernel now writes them, after their values were found swapped; ``1.1.9``
writes every unit in the CF notation of ``supy.units`` (water stores in
``kg m-2``) and adds CF ``cell_methods`` and ``units_metadata`` to every catalogue entry.
This single output version combines the CF unit relabelling with time-base and temperature metadata, including DailyState means, totals and extrema and the BEERS ``Tg`` and ``Tw`` temperature differences above air temperature.
It preserves numerical values, names, groups, aggregation codes, layouts and all released bundles through ``1.1.8``.
Output ``2.0.0`` converts written water fluxes to interval-mean ``kg m-2 s-1`` rates and changes their ``cell_methods`` to ``time: mean``.
The registry aggregation codes continue to describe native kernel amounts; the external boundary divides their interval sums by the written duration.
DailyState ``P_day`` and ``WU_EveTr1-3``, ``WU_DecTr1-3`` and ``WU_Grass1-3`` remain daily totals in ``mm`` with ``time: sum`` and sum aggregation.
Their model sums, including a partial first day, are written unchanged (a run ending part-way through a day writes no row for that day); coverage remains informational in attrs and sidecars and never divides these totals.
When these daily totals are converted to other units, only amount units (``mm``, ``m``, ``kg m-2``) are accepted; rate units are rejected.
Per-step water fluxes are written as ``kg m-2 s-1`` rates.
Output ``2.0.0`` is frozen like every earlier version: its digest is immutable, and any later correction needs a new version.
Output ``2.1.0`` appends seven EHC diagnostics to the end of the EHC group (``dUdt_EHC``, ``QBot_EHC``, ``QIndoor_EHC``, ``QF_Bldg``, ``QF_Air``, ``T_Indoor_EHC``, ``T_Deep_EHC``), leaving every existing column, ordinal, unit and description unchanged.
Output ``3.0.0`` marks ``Tsurf`` as deprecated and moves it from the default to the extended output level (so legacy ``output_level=2`` text files drop ``Tsurf``, making this a major release), and describes ``Ts`` as the aerodynamic surface temperature (with EHC, the area-weighted solved surface temperature); ``output_level=0`` and ``output_level=1`` text layouts, OOP DataFrame columns, values, names, units, groups and catalogue ordinals remain unchanged.
Output ``3.1.0`` appends nine DailyState columns with explicit names for the modelled daily irrigation water use (``WU_EveTr_total``, ``WU_EveTr_auto``, ``WU_EveTr_manual`` and the same for ``DecTr`` and ``Grass``), carrying the same values, units and aggregation as ``WU_EveTr1-3``, ``WU_DecTr1-3`` and ``WU_Grass1-3``, and marks those numbered columns as deprecated in their descriptions; every existing column, ordinal, unit, level and value is unchanged.
Output ``3.1.1`` states in the description of the STEBBS ``QEC_bldg_FA`` column that it holds the energy consumption plus the sensible part of occupant metabolism, with latent metabolism not included, as the kernel computes it; every name, unit, group, ordinal, level and value is unchanged.
Output ``4.0.0`` removes the ``Tsurf`` column from the ``SUEWS`` output group (breaking change; use ``Ts``), shifting subsequent ``SUEWS`` column ordinals by one while leaving every remaining column name, unit, level and value unchanged.
Output ``4.0.1`` states in the description of each of the 57 STEBBS ``_FA`` columns that it is a flux per building footprint area (the archetype ``footprint_area``), as the kernel computes it; every name, unit, group, ordinal, level and value is unchanged.
Output ``5.0.0`` renames four DailyState columns in place (breaking change): ``HDD3_Tmean`` becomes ``Tmean``, ``HDD4_T5d`` becomes ``Tmean_5d``, ``P_day`` becomes ``Rain_daily`` and ``DaysSR`` becomes ``DaysSinceRain``; their descriptions now state what each column holds, and every ordinal, unit, level, aggregation and value is unchanged. Output written under an earlier contract keeps its column names; requesting a retired name from newer output raises an error that names the replacement (``supy.data_model.output.former_names``).
Output ``6.0.0`` removes the nine numbered DailyState water-use columns ``WU_EveTr1-3``, ``WU_DecTr1-3`` and ``WU_Grass1-3`` (breaking change; use ``WU_<veg>_total``, ``WU_<veg>_auto`` and ``WU_<veg>_manual``, added in ``3.1.0`` with the same values), shifting later DailyState ordinals by nine while leaving every remaining column name, unit, level and value unchanged; requesting a removed name names the column to use.
Output ``7.0.0`` removes the ``QHinit`` column from the ``SUEWS`` output group (breaking change; use ``QH``): the stability seed it reported is set to ``QH`` at the end of each sensible-heat calculation, so the two columns were identical at output. Later ``SUEWS`` ordinals shift by one; every remaining column name, unit, level and value is unchanged.
Output ``8.0.0-dev.1`` (development; heading for ``8.0.0``) replaces DailyState ``HDD1_h`` and ``HDD2_c`` in place with ``HDD_daily`` and ``CDD_daily``. These amounts in ``K d`` use ``time: sum``, ``temperature: difference`` and sum aggregation. An inactive term is missing; active zero remains zero; partial days scale by represented duration. The model state, J11 heat calculations, layout width and timestamps stay the same. The registry descriptions of the two columns give the definition, and requesting an old name from newer output raises an error that states the change in quantity, unit and aggregation (``supy.data_model.output.former_names``).
Native in-memory amounts remain available, with their actual units exposed by the output accessor.
:ref:`units_migration_guide` describes what these forcing and output versions change for users.
Each forcing release is stored as an immutable canonical
registry projection under ``src/supy/data_model/forcing/artefacts/``. The
output contract's immutable bundles are stored under
``src/supy/data_model/output/artefacts/`` after the registry projection and
observable output layouts were validated.

The first public version of each contract must be ``1.0.0``. Later releases use
stable ``MAJOR.MINOR.PATCH`` semantic versions independently:

- ``MAJOR`` for changes that require consumers to adapt;
- ``MINOR`` for backwards-compatible additions;
- ``PATCH`` for non-breaking corrections.

Development versions
--------------------

A SuPy release ships at most one new version of each contract. Between
releases a contract change does not freeze a new version. It sets the current
version to a development version of the release it is heading for,
``MAJOR.MINOR.PATCH-dev.N`` (for example ``4.1.0-dev.1``), in the same way
that the YAML schema carries ``.devN`` labels between releases:

- the first change after a release starts the cycle at ``-dev.1`` and names
  the next version from the size of that change;
- every later change in the cycle raises the counter (``-dev.2``,
  ``-dev.3``, ...), and raises the target when the change is larger than any
  before it (a breaking change in a ``4.1.0`` cycle moves it to
  ``5.0.0-dev.N``), so the target is always the largest change of the cycle;
- the release PR replaces the development version with its target, which
  becomes the frozen, append-only entry for that release.

The development version is the last history entry and the only mutable one.
Its digest pins the committed development artefacts like any other entry, so
the artefact freshness checks apply to it unchanged.

A development version is packaged and usable but never published.
``suews contracts show`` and ``suews contracts export`` serve it by default,
and written output records it as ``output_contract_version``.
``suews contracts info`` marks it as a development version with no URLs, and
names the last frozen release as the latest published one. The contract site
under ``https://suews.io/contracts/`` holds only frozen releases, and its
``latest`` aliases mirror the last frozen release. A reader treats a
development version like any other version label: parts of a streamed
dataset written under different versions, development or not, are refused as
a mixed dataset, which the per-change counter makes reliable.

The versions frozen before development versions came into use were each
frozen by the pull request that changed the contract, and none of them
shipped in a formal SuPy release. They remain frozen and immutable.

Release map
-----------

The model registry (``src/supy/_model_registry/registry.yaml``) records which
contract versions each SuPy release ships, in the optional fields
``forcing_contract_version`` and ``output_contract_version`` of its entry.
They hold frozen ``MAJOR.MINOR.PATCH`` versions only; the registry loader
refuses a development version. Releases cut before the contracts existed,
up to ``2026.6.5``, leave them out.

The map is published three ways:

- the root ``index.json`` of the contract site carries ``releases``, one
  entry per release (``supy_release``, ``released``, ``forcing``,
  ``output``), oldest first, and ``index.html`` lists it;
- each version entry in ``<interface>/index.json`` carries
  ``first_release``, the first release that ships it, or ``null`` for a
  version that has not shipped in a formal release, such as the versions
  frozen before development versions existed;
- ``suews contracts info`` reports the same, in its JSON envelope
  (``releases`` and each version's ``first_release``) and in its text output.

The map comes from the registry packaged with the running SuPy, so
``suews contracts validate`` checks a published site's ``releases`` and
``first_release`` against that registry: an older SuPy that lacks a later
release's entry reports a mismatch for a site published by the newer one.

A version with ``first_release: null`` is frozen but unshipped; it is not a
development version (``development`` stays ``false``, as in
``suews contracts info``). Only ``MAJOR.MINOR.PATCH-dev.N`` entries are
development versions, and they are never published.

Written output names the release that wrote it as well as the contract it
follows: the text sidecar (``<file>.units.json``) and the Parquet schema
metadata record ``supy_version`` beside ``output_contract_version``. Readers
do not compare ``supy_version``: the contract version is the compatibility
promise, so parts of one dataset written by different releases under the
same contract version are read together.

``test/unit/test_contract_release_map.py`` holds the map to the rule through
``audit_contract_release_map`` in ``src/supy/data_model/contracts.py``: every
release after ``2026.6.5`` names a frozen version of each contract, the
versions a release ships never fall from one release to the next, and every
version frozen after ``CONTRACTS_FROZEN_BEFORE_RELEASE_MAP`` (forcing
``2.1.0``, output ``7.0.0``) is shipped by a release. The last condition is
what ties freezing to a release: a plain version appended outside the
release PR, with no registry entry naming it, fails the test.

Version histories
-----------------

Each released version is paired with a lowercase SHA-256 digest. The forcing
and output contract implementations define which canonical bytes it identifies.
For forcing, the digest identifies the exact canonical registry JSON bytes.
For output, it identifies the exact canonical ``manifest.json`` bytes; that
manifest records the digests of ``catalogue.json`` and
``catalogue.schema.json``.

The frozen histories are append-only. A contributor may append a newer
version and digest, but must not edit, reorder, or remove a frozen entry. The
one exception is the development version at the end of the history, which
each later change replaces and the release replaces with its frozen target.
The current version pointer must name the last entry, and the pointer and
history must move together.

Output time and temperature metadata
------------------------------------

``cell_methods`` describes the time operation represented by a value.
The default mapping is ``A`` to ``time: mean``, ``S`` to ``time: sum`` and
``L`` to ``time: point``; datetime coordinates (``T``) use the empty string.
A variable definition can override this mapping where the producer has already
performed a time operation before Python selects the last row.
The closed vocabulary also includes ``time: minimum`` and ``time: maximum``
for the daily temperature extrema; these are neither means nor totals.

DailyState records are sparse daily summaries.
Daily means, daylight duration and extrema retain ``L`` resampling; precipitation,
irrigation and the ``8.0.0-dev.1`` heating/cooling amounts use ``S``. Their CF metadata
identifies the daily statistic produced by the kernel.
``Tmean_5d`` (``HDD4_T5d`` before output ``5.0.0``) is an exponentially
smoothed daily mean, with its update rule described in the variable
description; GDD and SDD are accumulated phenological states sampled
at the day end, rather than sums over the current output interval.
These attributes describe the registry's native output quantities, not a new
aggregation policy for arbitrary multi-day resampling.

``units_metadata`` is ``temperature: on_scale`` for temperatures and
``temperature: difference`` for temperature differences (such as BEERS ``Tg``
and ``Tw``), turbulent temperature scales (``TStar``), degree-day indices,
gradients and coefficients involving temperature differences.
It is JSON ``null`` for variables whose units contain no temperature.
The temperature-kind metadata itself does not convert values. Output ``8.0.0-dev.1``'s
two daily degree-day amounts use ``K d``: the kernel multiplies the daily mean
departure by the fraction of a day covered when it writes the output copy.
This distinction follows the `CF units guidance
<https://cfconventions.org/Data/cf-conventions/cf-conventions-1.13/cf-conventions.html#units>`_.

CI enforcement
--------------

The ``data-interface-version-audit`` workflow runs
``scripts/lint/check_data_interface_version_history.py`` against the pull
request's merge base. It checks that:

- frozen versions use stable SemVer and increase monotonically;
- at most one development version ``MAJOR.MINOR.PATCH-dev.N`` exists, as the
  last entry, targeting a version above the last frozen one;
- the first public version is ``1.0.0``;
- digests have the expected SHA-256 form;
- frozen history remains unchanged;
- a development version that changes content raises its counter, its counter
  never falls and its target never falls;
- freezing a development version appends exactly its target;
- the current pointer and history are updated together.

The audit does not decide whether a change requires a major, minor, or patch
release. Forcing and output freshness are checked separately by
``scripts/lint/check_forcing_contract_artefacts.py`` and
``scripts/lint/check_output_contract_artefacts.py`` in the same workflow.
Each regenerates the current registry projection for a byte-for-byte
comparison with its immutable release. The release map is checked by a unit
test rather than by this workflow (see "Release map").

Contributor workflow
--------------------

A release PR freezes each contract that carries a development version, by
the steps below with the plain target version, and names the version of each
contract the release ships in its new ``registry.yaml`` entry
(``forcing_contract_version`` and ``output_contract_version``), so that
``test/unit/test_contract_release_map.py`` passes. A contract with no change
in the cycle ships its last frozen version.

For a forcing change between releases, use the development version
``<next>-dev.<N>`` (see "Development versions") as ``<version>`` in the steps
below; the writers replace the previous development artefacts, so replace its
entries in ``FORCING_VERSIONS`` and ``FORCING_PUBLISHED_MANIFEST_DIGESTS``
instead of appending. The release PR repeats the steps with the plain target
version.

For a new forcing release:

1. Choose the SemVer change from the forcing compatibility policy.
2. Generate the artefact and note the printed digest:

   .. code-block:: bash

      python scripts/lint/check_forcing_contract_artefacts.py --write <version>

3. Append the version and digest to ``FORCING_VERSIONS``, then move
   ``CURRENT_FORCING_VERSION`` to the new last entry.
4. Generate the schema and manifest snapshot for static publication
   and append the printed manifest digest to
   ``FORCING_PUBLISHED_MANIFEST_DIGESTS`` in ``src/supy/data_model/contracts.py``:

   .. code-block:: bash

      python scripts/suews/publish_contracts.py --write-forcing-snapshot <version>

5. Run the forcing artefact, reference, and history audits:

   .. code-block:: bash

      python scripts/lint/check_forcing_contract_artefacts.py
      python docs/generate_forcing_variable_rst.py --check
      python scripts/lint/check_data_interface_version_history.py --base origin/master

For an output change between releases, use the development version
``<next>-dev.<N>`` as ``<version>`` in the same way, replacing the previous
development entry in ``OUTPUT_VERSIONS``. The release PR repeats the steps
with the plain target version.

For a new output release:

1. Choose the SemVer change from the output compatibility policy. This remains
   a maintainer decision; the audit does not infer compatibility.
2. Generate the bundle and note the printed manifest digest:

   .. code-block:: bash

      python scripts/lint/check_output_contract_artefacts.py --write <version>

3. Append that version and digest to ``OUTPUT_VERSIONS``, then move
   ``CURRENT_OUTPUT_VERSION`` to the new last entry.
4. Run both audits:

   .. code-block:: bash

      python scripts/lint/check_output_contract_artefacts.py
      python scripts/lint/check_data_interface_version_history.py --base origin/master

The writers refuse to replace different bytes in a frozen release. Never
edit or regenerate a released artefact in place. After updating the version
registry and running the audits above, verify the static contract publication
layout locally:

.. code-block:: bash

   make contracts-site

This builds both versioned and ``latest`` artefacts under
``build/contracts-site/contracts/``, validates every catalogue against its
JSON Schema, verifies SHA-256 digests and ``latest`` byte-for-byte parity, and
checks every generated relative link. Pass
``CONTRACTS_PRESERVE_FROM=<previous-contracts-dir>`` to verify preservation of
historical releases across deployments without overwriting existing bytes.

Never rewrite a released entry.

CLI discovery and published URLs
--------------------------------

Users and automated clients can inspect and export any published forcing or
output contract release directly through the ``suews contracts`` CLI:

.. code-block:: bash

   # List available interfaces, current versions, digests and published URLs
   suews contracts info
   suews contracts info --format json

   # Inspect a contract catalogue, JSON Schema or manifest
   suews contracts show forcing --format json
   suews contracts show output --version <version> --artefact schema --format json

   # Export raw canonical JSON to stdout or files, or write a full release bundle
   suews contracts export forcing > forcing-catalogue.json
   suews contracts export output --artefact bundle -o ./output-contract

Static site builds materialise deterministic, version-addressed directories
alongside moving ``latest`` aliases and publish them to GitHub Pages at
`https://suews.io/contracts/ <https://suews.io/contracts/>`_ via
``.github/workflows/pages-deploy.yml``. On each deployment, the workflow
fetches the previously published ``/contracts/`` tree from ``https://suews.io``
so historical versions remain retrievable (failing closed on HTTP 404 unless an
initial bootstrap or verified recovery is explicitly authorised via
``workflow_dispatch`` with ``allow_contracts_bootstrap=true`` and no partial
interface indices remain). Pull-request and merge-queue CI validate the
published layout offline in ``.github/workflows/data-interface-version-audit.yml``.
Locally, ``make contracts-site`` builds and validates the packaged releases;
pass ``CONTRACTS_PRESERVE_FROM=<previous-contracts-dir>`` pointing to a local
snapshot of the prior ``/contracts/`` tree to reproduce CI's cross-deployment
preservation, or inspect releases directly through ``suews contracts``:

- `https://suews.io/contracts/index.json <https://suews.io/contracts/index.json>`_
  and `https://suews.io/contracts/index.html <https://suews.io/contracts/index.html>`_:
  top-level machine-readable and HTML discovery indices.
- `https://suews.io/contracts/forcing/ <https://suews.io/contracts/forcing/>`_
  (``<version>/``) and
  `https://suews.io/contracts/output/ <https://suews.io/contracts/output/>`_
  (``<version>/``): immutable release bundles containing ``catalogue.json``,
  ``catalogue.schema.json`` and ``manifest.json``. Frozen forcing schema and
  manifest snapshots live under
  ``src/supy/data_model/contract_artefacts/forcing/<version>/`` alongside the
  canonical forcing catalogues under ``src/supy/data_model/forcing/artefacts/``.
  Previously published versions are preserved across deployments and never
  modified in place.
- `https://suews.io/contracts/forcing/latest/catalogue.json <https://suews.io/contracts/forcing/latest/catalogue.json>`_
  and
  `https://suews.io/contracts/output/latest/catalogue.json <https://suews.io/contracts/output/latest/catalogue.json>`_
  (under ``forcing/latest/`` and ``output/latest/``): moving aliases that mirror
  the current release bundle byte-for-byte.

To reproduce publication and validation outside ``make``:

.. code-block:: bash

   python scripts/suews/publish_contracts.py --output-dir build/contracts-site/contracts
   suews contracts validate build/contracts-site/contracts --base-url https://suews.io

``suews contracts publish --output-dir DIRECTORY`` performs the same publication
from an installed SuPy. The options of every ``suews contracts`` subcommand are
listed in the generated :ref:`api_command_line` reference.

YAML audit boundary
-------------------

``schema-version-audit`` watches the Pydantic models that own the public YAML
shape under ``src/supy/data_model/core/`` and the shipped sample
configuration. Contract definitions under ``data_model/forcing/`` and
``data_model/output/`` are outside that boundary, while YAML-owned
``ForcingControl`` and ``OutputControl`` remain inside it. Contract-only changes
therefore do not spuriously require a YAML configuration schema bump.
