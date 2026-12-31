:doc-source: hand-written

.. _schema_versioning:

YAML Configuration Schema Versioning
====================================

.. note::
   Schema versioning tracks changes to the YAML configuration
   *structure* independently of model code releases. The first released
   schema, ``2025.10``, shipped with SUEWS 2025.10.15 (a label added
   retrospectively; the release itself carried ``CURRENT_SCHEMA_VERSION``
   ``0.1``). The concrete version labels use SUEWS' CalVer convention
   (``YYYY.M``), aligned with the release that first shipped each
   shape.

Schema Versioning Overview
--------------------------

SUEWS YAML configurations carry a ``schema_version`` field that tracks
the structure and format of the configuration file:

- **Tracks structure only**: schema versions change when public fields
  are added, removed, renamed, restructured, or have their type
  changed.
- **Independent of model versions**: SUEWS can ship many model updates
  without disturbing the schema; conversely one schema version usually
  spans several model releases.
- **Enables migration**: each transition is backed by a concrete
  migration handler that upgrades older YAMLs to the current shape.
- **Simplifies compatibility checks**: a single label, not a
  compatibility matrix.

Schema version is distinct from the SUEWS model version. A line such as
``schema_version: "2026.6.dev40"`` describes the shape of the configuration
file, while the SUEWS version you installed (for example
``2026.4.3``) describes the model code. One schema may validate many
model releases.

Schema Version Field
--------------------

Add the ``schema_version`` field to the top level of your configuration:

.. code-block:: yaml

   name: my_urban_config
   schema_version: "2026.6.dev40"
   description: Urban climate simulation for central London
   model:
     # ... model configuration ...
   sites:
     # ... site configuration ...

Strict loading reads an unlabelled file as current. Conversion and
migration infer the source of an unlabelled file. See
:ref:`configuration source resolution <configuration_source_resolution>` for the selection rule.
Record the schema version in files you keep or share.

Schema Version Policy
---------------------

Schema labels use **CalVer** (``YYYY.M``, with ``.devN`` labels during
development), aligned with the SUEWS release in which that shape first
ships. The next label is chosen from the current month, not incremented
as a floating-point number. Released labels so far run ``2025.10``,
``2025.11``, ``2026.1``, ``2026.4``, ``2026.5``; between releases a ``.devN`` suffix
counts the structural changes of the cycle (``2026.6.dev1``,
``2026.6.dev2``, ...), and the release PR collapses them into one plain
label. The :ref:`version history <schema_version_history>` below lists
every label.

A bump happens when a PR changes a YAML-owned model under
``src/supy/data_model/core/`` in a way that makes a previously valid user YAML
no longer round-trip, or makes it load but behave differently. In practice
that means any of:

- a public field is **renamed** (for example ``DeepSoilTemperature`` ->
  ``AnnualMeanAirTemperature``)
- a public field is **removed** (for example
  ``MinimumVolumeOfDHWinUse``)
- a public field **changes type or shape** (scalar becomes profile
  dict; optional becomes required-with-no-default)
- a **new required field** without a sensible default is added
- a nested section is **restructured** (split, merged, or re-keyed)
- an accepted selector is **renamed or removed**, rejecting previously valid YAML
- an enum or literal is **tightened** so that a previously accepted
  value is now rejected
- a new field's default, or a changed default, makes an existing valid
  YAML **behave differently**

Additive, backward-compatible changes (new ``Optional`` fields with
defaults, new output variables, tightened validator ranges) do *not*
bump the schema, provided every previously valid YAML behaves as before.

.. important::
   Schema versions change when the code needs them to. If you are
   pinning to a specific SUEWS release, pin ``schema_version`` to the
   label listed for that release in the :ref:`version history
   <schema_version_history>` below.

Compatibility Checking
----------------------

A file label identifies what its writer recorded. Several releases can
write the same label even when their inputs differ. The loader resolves
the source as described under :ref:`configuration source resolution <configuration_source_resolution>`.
For an older, supported source it runs the registered migration in memory
before validating against the current model. The original file stays
unchanged. Run ``suews schema migrate`` to save an upgraded copy.

The migration registry (``_HANDLERS`` in
``src/supy/util/converter/yaml_upgrade.py``) determines which conversions
are available. A registered route alone cannot identify the source of
a particular file. Loading refuses an unknown or newer label, an
unresolved source or an older schema without a migration path.

Migration
---------

When schema versions change, migration tools upgrade existing YAMLs to
the current shape. See :ref:`transition_guide` for a user-facing walk
through of each release's delta, and :doc:`/inputs/converter` for
conversions that combine version migration with legacy table-to-YAML
rewriting.

Command-line migration (preferred entry point)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. code-block:: bash

   # Upgrade a YAML to the current schema; the input is left unchanged
   # and the result is written to old_config.migrated.yml
   suews schema migrate old_config.yml

   # Migrate to a specific target schema
   suews schema migrate config.yml --target-version <schema-version>

   # Dry-run to preview the rename/drop deltas
   suews schema migrate config.yml --dry-run

Python API
~~~~~~~~~~

.. code-block:: python

   import yaml

   from supy.data_model.configuration.migration import SchemaMigrator

   with open("old_config.yml", encoding="utf-8") as f:
       old_config = yaml.safe_load(f)

   # Migrate to the current schema (pass to_version=... for another target)
   upgraded = SchemaMigrator().migrate(old_config)

   from supy.data_model.configuration.version import is_schema_compatible
   if is_schema_compatible("2026.4"):
       print("2026.4 has a registered migration path to current")

.. _schema_version_history:

Version History
---------------

The lineage below mirrors ``SCHEMA_VERSIONS`` in
``src/supy/data_model/configuration/version.py``. Each release tag maps to
the schema that shipped with it in the model-version registry,
``src/supy/_model_registry/registry.yaml`` (queryable with
``supy.schema_for``; see :ref:`benchmark_drift`).

**Schema 2026.6.dev40** (current development version)

   The five snow values of ``initial_states.roofs`` are removed (#3572):
   ``snowfrac``, ``snowpack``, ``icefrac``, ``snowwater`` and ``snowdens`` of each
   roof layer. They were emptied on load, so results do not change. The snow on
   buildings at the start is that of ``initial_states.bldgs``, which stays.
   In Python, a roof layer is a ``RoofInitialState``; ``SurfaceInitialState`` is for
   land covers only, and its ``tsfc`` needs a number.

   The ``2026.6.dev39 -> 2026.6.dev40`` migration drops the values and names each
   field. A file labelled dev40 that still has one is refused.

**Schema 2026.6.dev39**

   17 more values that no calculation uses are removed (#3561). Results do not change.

   - ``snow.ohm_coef``: ``summer_dry``, ``summer_wet`` and ``winter_dry``, with
     ``a1``, ``a2`` and ``a3`` each. The model takes ``winter_wet`` for snow at any
     time of the year, and that set stays.
   - ``land_cover.water.storage_drain_params``: ``drain_coef_1`` and
     ``drain_coef_2``. Water does not drain.
   - ``lai.gdd_full`` and ``lai.sdd_full`` of ``evetr``, ``dectr`` and ``grass``.
     The fixed growing seasons use ``gdd_base`` and ``sdd_base``.

   Fields of the same name stay on the surfaces that use them. The
   ``2026.6.dev38 -> 2026.6.dev39`` migration drops the 17 values and names each
   field. A file labelled dev39 that still has one is refused.

**Schema 2026.6.dev38**

   24 fields that no calculation uses are removed (#3556). Results do not change.

   - ``initial_states.walls``: ``snowfrac``, ``snowpack``, ``icefrac``,
     ``snowwater`` and ``snowdens`` of each wall. The model calculates no snow on
     walls. The roofs lost these fields in dev40.
   - ``land_cover``: ``ohm_threshold_wet_dry`` of ``paved``, ``bldgs`` and
     ``water``; ``snowpack_limit``, ``irrigation_fraction`` and
     ``storage_drain_params.drain_eq`` of ``water``;
     ``storage_drain_params.store_min`` of all seven surfaces; ``lai.lai_type`` of
     ``evetr``, ``dectr`` and ``grass``.
   - ``snow``: ``ohm_threshold_summer_winter`` and ``ohm_threshold_wet_dry``.
   - ``model.control.diag_qs``, together with the debugging print it switched.

   Fields of the same name stay on the surfaces that use them. The
   ``2026.6.dev37 -> 2026.6.dev38`` migration drops the 24 fields and names each
   one. A file labelled dev38 that still has one is refused.

**Schema 2026.6.dev37**

   The values that describe the buildings, the heat of people and the layers of a
   site have no default any more. Before, a file that left one out ran with a fixed
   number and did not say so. Each is needed where the chosen scheme uses it. Where
   one is missing, validation and a run stop and name it; loading does so too, but
   not for a site without the block ``anthropogenic_emissions``.

   - **Buildings and hot water**, needed where STEBBS is on and its options read
     them: 45 values of ``building_archetype`` (geometry, materials, radiative
     properties, heating power and setpoints) and 25 of ``stebbs`` (ventilation,
     lighting, cooling, shading, efficiencies and hot water). The window values are
     needed only with windows, the outer layers only with
     ``capacitance: parameterise``, the wall values with walls or (all but the
     conductivity) with that option, a setpoint or an efficiency only for a system
     with power, and the shading values by ``internal_shading``. Before, the
     height was 10 m and a roof 20 m thick. As before, ``area_footprint`` and
     ``area_wall_external`` are also needed without STEBBS where EHC storage heat,
     without SPARTACUS, takes the walls and the roof from ``envelope``. Values that
     came after an old release, such as ``power_density_lighting``, have to be added
     too where STEBBS is on.
   - **Heat, population and traffic**, needed where the method in
     ``model.physics.emissions`` uses them. In ``heat``: ``baset_heating``,
     ``baset_cooling``, ``qf_a``, ``qf_b``, ``qf_c``, ``ah_min``,
     ``ah_slope_heating``, ``ah_slope_cooling``, ``qf0_beu``, ``popdensdaytime``,
     ``popdensnighttime``, ``ahprof_24hr`` and ``popprof_24hr``. In ``co2``:
     ``traffic_rate``, ``emission_factor_co2_vehicle``, ``profile_traffic_24hr`` and
     ``profile_human_activity_24hr``. Before, they were 1 on working days and 0 on
     days off, 10 people per hectare or a flat profile. ``qf0_beu`` is also needed
     with observed heat and ``ehc``, whose output shows the share of buildings.
   - **Layers of SPARTACUS**, needed only where SPARTACUS is on. In
     ``vertical_layers``: ``height`` and ``building_frac`` always; ``building_scale``,
     the lists ``roofs`` and ``walls``, and ``alb`` and ``emis`` of each roof and wall
     with buildings; ``veg_frac`` and ``veg_scale`` with trees. In ``spartacus``:
     ``veg_contact_fraction_const`` with trees and buildings, and ``veg_fsd_const``
     with trees whose vegetation has two regions. With EHC storage heat as well, the
     two lists are needed also without buildings. Before, there were three layers of
     10 m with fixed numbers.

   No field changes. The ``2026.6.dev36 -> 2026.6.dev37`` migration changes no value
   and fills in none.

**Schema 2026.6.dev36**

   The values that describe the vegetation have no default any more: ``alb_min``,
   ``alb_max``, ``max_conductance``, ``lai.lai_min``, ``lai.gdd_base`` and
   ``lai.sdd_base`` of ``evetr``, ``dectr`` and ``grass``, and the limits of the
   porosity and the storage capacity of ``dectr``. Before, a file that left them
   out ran with 0.2, 0.3, 0.5 mm s-1, 0.1, 0, 0, 0.2 to 0.6 and 10 to 100 mm and
   did not say so. A surface with an area needs them, ``gdd_base`` and
   ``sdd_base`` only where the leaf area is modelled. Where one is missing,
   validation, loading and a run stop and name it. No field changes. The
   ``2026.6.dev35 -> 2026.6.dev36`` migration changes no value and fills in none.
   ``gdd_base`` and ``sdd_base`` came with dev23, so a file older than that
   cannot give them: its migration to dev23 now writes 0, which means no
   threshold, as such a file ran before.

**Schema 2026.6.dev35**

   The values that describe a land cover have no default any more: ``sfr`` of
   all seven surfaces, ``emis`` of all seven, ``alb`` of ``paved``, ``bldgs``,
   ``bsoil`` and ``water``, and ``state_limit`` of ``water``. Before, a file that
   left them out ran with 1/7, 0.95, 0.1 and 10 mm and did not say so. ``sfr`` is
   needed in every run; the others where the run uses them, so a surface
   without an area can leave them out. Where one is missing, validation,
   loading and a run stop and name it. At a site with buildings ``paved`` needs
   its ``emis`` and ``alb`` also with an area of zero, because the model takes
   the ground between buildings to be paved. No field changes. The
   ``2026.6.dev34 -> 2026.6.dev35`` migration changes no value and fills in
   none: as with the site values of dev29, the author adds those that are
   missing.

**Schema 2026.6.dev34**

   A roof or wall layer without its own ``state_limit`` or ``wet_threshold``
   takes the value of ``land_cover.bldgs`` (#2933). Before, it took a fixed
   default (10 and 0.5 mm). This holds where the layers carry the building's
   water: EHC storage heat with SPARTACUS radiation and snow off. Files that
   give the values for every layer, or use other schemes, give the same
   fluxes as before. No field changes, and the
   ``2026.6.dev33 -> 2026.6.dev34`` migration changes no value.

**Schema 2026.6.dev33**

   Physics options under ``model.physics`` are written by name only (#2913).
   The loader refuses a numeric option code, bare (``stability: 3``) or as
   ``stability: {value: 3}``, with a message that shows the name to write and
   points to ``suews convert``. The keys are unchanged. The
   ``2026.6.dev32 -> 2026.6.dev33`` migration writes every option in its
   written form (the name table agreed on #2890) and keeps its ``ref``;
   ``ohm_inc_qf`` moves under ``storage_heat.ohm`` when OHM is selected. The
   reserved codes ``stability`` 0 and 1 and ``roughness_length_momentum`` 5
   have no method behind them, so the converter reports them with the options
   to choose from and writes no file; the author chooses one. The retired
   methods AnOHM and ESTM are refused in the same way, as before. Unlike
   earlier steps, ``suews convert`` and ``suews schema migrate`` also rewrite
   a file already labelled with this version, because the loader sends such a
   file there. Files labelled with an older version are still converted when
   they are loaded, so their codes keep working. Python objects and
   ``df_state`` hold the codes as before.

   Emissions with detailed anthropogenic CO2 and no biogenic model (codes 4
   to 6) had no nested form; they are written
   ``emissions: {heat: J11, co2: {anthropogenic: detailed}}``.

**Schema 2026.6.dev32**

   The ``2026.6.dev31 -> 2026.6.dev32`` migration moves
   ``temperature_air_annual_mean`` and
   ``temperature_air_month_mean_diffmax`` from ``sites[*].properties.stebbs``
   to ``sites[*].properties``. The names are unchanged. Each value moves as
   written, including null, with its ``ref``. A file that gives the two places
   different values is refused. A saved ``stebbs.deep_soil_temperature`` is
   dropped when it equals the annual mean and refused otherwise.
   ``temperature_air_indoor_initial`` stays under ``stebbs``.

**Schema 2026.6.dev31**

   The ``2026.6.dev30 -> 2026.6.dev31`` migration replaces ``rst`` and
   ``t19`` with ``HF08`` for ``model.physics.roughness_sublayer`` (method 1).
   It ignores case and surrounding whitespace when matching either name.
   It preserves the ``ref`` of a wrapped value and leaves numeric codes
   unchanged. Only migrations crossing this step rewrite the names.

**Schema 2026.6.dev30**

   Retires AnOHM, storage-heat method 3 (#2907). The kernel no longer has an
   AnOHM branch, so ``model.physics.storage_heat`` set to ``3`` (or its
   ``anohm`` / ``s17`` tokens) is refused at validation with a message naming
   OHM (1), EHC (5) and DyOHM (6) as replacements. The land-cover fields
   ``ch_anohm``, ``rho_cp_anohm`` and ``k_anohm``, read only by AnOHM, are
   removed. The ``2026.6.dev29 -> 2026.6.dev30`` migration drops them (and
   their fused legacy spellings ``chanohm`` / ``cpanohm`` / ``kkanohm``) from
   every land-cover surface with an explicit log, and warns when the file
   selects method 3; output for every other storage-heat method is unchanged.

**Schema 2026.6.dev29**

   Removes hardcoded London/site defaults from ``SiteProperties`` scalars
   (``lat``, ``lng``, ``alt``, ``timezone``, ``surfacearea``, ``z``,
   ``z0m_in``, ``zdm_in``, ``pipecapacity``, ``runofftowater``) (#2856).
   Omitting a required or active scheme-gated site scalar now fails validation
   explicitly instead of silently substituting placeholder London values;
   inactive scheme-gated scalars remain omissible. The ``2026.6.dev28 ->
   2026.6.dev29`` migration preserves authored fields unchanged without
   fabricating site coordinates; configurations that relied on any of the
   removed defaults fail migration validation until the missing site scalar(s)
   are supplied explicitly.

**Schema 2026.6.dev28**

   Retires ``model.physics.stebbs.parameters`` and its public alias
   ``parameter_source`` (#2694). The kernel runs YAML building parameters
   identically for ``default`` and ``provided``, so STEBBS activation is now
   controlled solely by ``model.physics.stebbs.enabled``; legacy table
   ``stebbsmethod`` codes 1 and 2 both map to ``stebbs.enabled: true``. All
   STEBBS validation checks now run whenever STEBBS is enabled, with finite
   numeric scheduled heating (>= 30 degC) and cooling (<= 15 degC) setpoint
   bounds reported as warnings instead of errors. The ``2026.6.dev27 ->
   2026.6.dev28`` migration drops ``parameters`` / ``parameter_source`` from
   ``model.physics.stebbs`` with an explicit log; model output is unchanged.

**Schema 2026.6.dev27**

   Deprecates the four unread STEBBS physics switches ``same_albedo_wall``,
   ``same_albedo_roof``, ``same_emissivity_wall`` and
   ``same_emissivity_roof`` as optional, nullable fields (#2695). Enabling
   any of them emits a ``FutureWarning`` and retains the vertical-layer
   consistency check until removal via ``yaml_upgrade`` at the next formal
   release; omitted, ``null`` and disabled values do not warn. Migration
   from ``2026.6.dev26`` preserves configurations unchanged.

**Schema 2026.6.dev26** (development)

   Removes the unused site property ``narp_trans_site`` (#2651). The kernel
   read it only in unreachable NARP longwave options 4 and 5. Migration from
   2026.6.dev25 drops ``sites[*].properties.narp_trans_site`` with an explicit
   log; model output is unchanged. Run ``suews schema migrate config.yml``
   to save a configuration without the retired field.

.. _configuration_source_resolution:

**Schema 2026.6.dev25** (development)

   **Configuration source resolution.** Strict loading treats unlabelled
   input as current. For a release writer's label, loading, conversion and
   migration consider only the releases that wrote that label. Conversion
   and migration also infer unlabelled input against all frozen releases.
   Exactly one release must match. If none or several fit, supply the
   source release tag explicitly, for example ``suews convert -f 2026.1.28``
   or ``suews schema migrate -f 2026.1.28 config.yml``. A release tag selects
   its lineage directly. Development labels retain their registered routes.

   ``matching_releases()`` checks each closed frozen schema together with
   the input forms measured from that wheel's model and field validators
   in before mode and the bookkeeping keys it writes on save.
   ``input_schema()`` is a structural projection. JSON Schema alone cannot
   distinguish integer and floating-point tokens or reproduce Python
   profile parsing and precedence across nested fields. Subsequent
   scientific and whole-configuration checks, including bounds
   (``ge``/``le``) outside the schema, 24-hour profile completeness and
   output group names, belong to the target validation engine.

   The strict loader accepts only current keys, including inside ``ref``
   and profile blocks. The converter applies historical renames and moves.
   Two steps move from the loader to the converter's 2026.5
   route: the 2026.5 ``storage_heat.ohm_inc_qf`` and the
   ``sites[*].properties.spartacus.sw_dn_direct_frac`` copy into
   ``model.physics``. The (2026.6.dev24 -> 2026.6.dev25) migration applies
   exactly the repairs the 2026.6.dev24 loader made without saying so (the
   per-class older spellings, flat or scalar STEBBS switches, the nested
   OHMIncQF, the ``model.control`` ``forcing_file``/``output_file`` forms and
   the site SPARTACUS direct fraction), so a dev24 file that relied on them
   still loads; a file already in current spellings is unchanged. The checks
   of schema 2026.6.dev24 run before it, as for every earlier label (gh#3055).
   ``sites[*].properties.spartacus.sw_dn_direct_frac`` is retired: the
   direct fraction is written once, under ``model.physics``. The dev24
   loader overwrote the site value with the ``model.physics`` one, so the
   migration removes the site copy (moving it to ``model.physics`` first
   when ``model.physics`` had none) and runs use the same value. See
   :ref:`schema_dev25_strict_loader`.

**Schema 2026.6.dev24** (development)

   Aligns population (``popprof_24hr``) and human-activity
   (``profile_human_activity_24hr``) 24-hour profiles with the kernel's raw
   ``[1.0, 2.0]`` night-to-day transition scale (``1.0`` = night, ``2.0`` =
   day, values in between = transition). Omitted fields now default to
   uniform ``1.0`` (night level) instead of ``1/24``, values outside
   ``[1.0, 2.0]`` are rejected by both the Pydantic data model and the Rust
   bridge, and shipped configurations replace the off-scale London QF profile
   (legacy ``661``/``662``) with the canonical ``[1.0, 2.0]`` legacy population
   (``801``/``802``) and UK human-activity (``55663``/``55664``) profiles.
   Migration preserves profiles already in ``[1.0, 2.0]``, upgrades legacy
   uniform ``1/24`` defaults to uniform ``1.0``, replaces known shipped
   ``661``/``662`` profiles with ``801``/``802`` and ``55663``/``55664`` with
   explicit logs, and raises ``YamlUpgradeError`` for custom out-of-range
   profiles. See :ref:`schema_dev24_day_night_profile_scale`.

**Schema 2026.6.dev23** (development)

   Computes modelled LAI from daily GDD/SDD increments within fixed growth and
   senescence seasons (reset before accumulation on DOY 15 and DOY 196,
   swapped in the southern hemisphere), gating leaf growth and leaf off on
   ``gdd_base`` and ``sdd_base`` (#2346, #2066, #2078). Legacy compatibility
   fields ``gdd_full``, ``sdd_full``, and ``lai_type`` remain accepted prior
   to removal but are ignored by the kernel, and the sample configuration
   adopts retuned daily-increment rates and thresholds
   (``base_temperature: 6.5``, ``base_temperature_senescence: 22.0``,
   ``gdd_base: 120.0``, ``sdd_base: -240.0``,
   ``lai_power: (-0.02, 0.04, -1.0, 0.02)``, initial ``sdd_id: 0.0``) while
   preserving per-surface ``lai_min`` / ``lai_max`` envelopes. Migration
   preserves existing user values unchanged and logs an advisory for sites
   using modelled LAI so users know to retune legacy ``lai_power``
   coefficients and review initial ``sdd_id``. See
   :ref:`schema_dev23_lai_daily_increment`.

**Schema 2026.6.dev22** (development)

   Splits facet-specific SPARTACUS optical properties out of
   ``BuildingLayer`` so ``roof_albedo_dir_mult_fact`` lives exclusively on
   ``RoofLayer`` (``sites[*].properties.vertical_layers.roofs[*]``, default
   ``1.0``) and ``wall_specular_frac`` lives exclusively on ``WallLayer``
   (``sites[*].properties.vertical_layers.walls[*]``, default ``0.0``),
   aligning Pydantic defaults with the Rust bridge, sample configuration, and
   legacy tables, with each owning field enforced as non-optional
   ``FlexibleRefValue(float)``. Migration drops legacy cross-facet keys
   (``roofs[*].wall_specular_frac`` and
   ``walls[*].roof_albedo_dir_mult_fact``) with explicit log notices, rejects
   explicit ``null`` or ``{value: null}`` on owning fields with
   ``YamlUpgradeError`` (while preserving pre-``2026.6.dev22`` historical
   targets), and runtime loading strips cross-facet keys with a
   ``DeprecationWarning`` while rejecting explicit owning nulls with Pydantic
   ``ValidationError``. See :ref:`schema_dev22_building_layer_split`.

**Schema 2026.6.dev21** (development)

   Centralises required physics options in ``core.model``, enforces blocking
   Phase B validation for half-specified daylight saving (``startdls`` /
   ``enddls``), and shares one three-band land-cover surface fraction sum
   kernel across Phase B, Phase C, ``SUEWSConfig.validate_for_engine()``, and
   ``SUEWSSimulation.run()``. Sums within ``1e-6`` pass, small drift between
   ``1e-6`` and ``1e-4`` is auto-normalisable under
   ``--science-fixes apply`` (or reported as a warning), and deviations
   exceeding ``1e-4`` (or all-zero/invalid fractions) are rejected while raw
   ``SUEWSConfig`` loading continues to accept off-sum configurations for
   inspection. Migration preserves existing values and logs advisories for
   affected sites. See :ref:`schema_dev21_land_cover_sum_and_dst`.

**Schema 2026.6.dev20** (development)

   Aligns Python ``TenMinuteProfile`` (``HeatingSetpointProfile``,
   ``CoolingSetpointProfile``) and Rust ``apply_day_profile_overrides`` key
   validation for 10-minute STEBBS profiles. Step keys in
   ``working_day`` and ``holiday`` accept canonical strings ``"1"``..``"144"``,
   zero-padded ASCII-digit strings, and plain integers ``1``..``144``,
   normalising to canonical ``"1"``..``"144"`` strings while strictly rejecting
   malformed keys and canonical collisions. Migration normalises valid
   non-canonical 10-minute profile keys and refuses malformed or colliding
   keys explicitly. See :ref:`schema_dev20_ten_minute_profile_keys`.

**Schema 2026.6.dev19** (development)

   Aligns irrigation ``WeeklyProfile`` fields (``daywat`` and ``daywatper``)
   with the Sunday-first calendar convention used by legacy
   ``SUEWS_Irrigation.txt`` tables, ``df_state`` arrays (``0=sunday`` ..
   ``6=saturday``), and the Fortran kernel (#2049, #2324). Existing YAML files
   remain structurally valid and migration leaves weekday keys unchanged,
   logging an advisory when a site defines an asymmetric irrigation weekday
   schedule. See :ref:`schema_dev19_irrigation_weekdays`.

**Schema 2026.6.dev18** (development)

   Defaults ``model.physics.storage_heat: ehc`` (method 5) to implicit surface
   coupling (``ehc_surface_coupling: implicit``) and adds optional implicit EHC
   controls (``control_ehc_stability``, ``control_ehc_initial_profile``,
   ``resistance_ehc_indoor_roof``, ``resistance_ehc_indoor_wall``). Existing
   method-5 YAMLs that omit ``ehc_surface_coupling`` now use implicit coupling;
   set ``ehc_surface_coupling: explicit`` to retain legacy explicit coupling.
   See :ref:`schema_dev18_ehc_implicit`.

**Schema 2026.6.dev17** (development)

   Irrigation day-of-year bounds (``ie_start``, ``ie_end``) and daylight saving
   time day-of-year bounds (``startdls``, ``enddls``) now require whole integers
   in ``1..366`` or ``null``/omission to disable the window. Exact whole-number
   floats such as ``86.0`` are normalised to ``86`` during migration;
   fractional, boolean, non-finite and out-of-range values are rejected rather
   than truncated or zeroed. See :ref:`schema_dev17_integer_doy`.

**Schema 2026.6.dev16** (development)

   Initial senescence degree days for evergreen trees, deciduous trees and
   grass accept any finite value in K d. Omission initialises the accumulator
   at zero. Migration reports each invalid site and vegetation type so that
   the initial condition can be recovered from the original record.
   See :ref:`schema_dev16_vegetation_senescence`.

**Schema 2026.6.dev15** (development)
   Active non-water surfaces using drainage equations 1, 2 or 3 require both
   finite drainage coefficients. The migration preserves supplied values and
   retains omitted blocks for partial configuration work; engine export requires
   those blocks. Declared equations with missing coefficients stop migration.
   Explicit zero remains accepted; water and zero-area surfaces are exempt.
   Active native and mutable inputs require an exact integer selector,
   preserving whole-number floats and existing integer codes.
   See :ref:`schema_dev15_drainage_coefficients`.

**Schema 2026.6.dev14** (development)
   Removes the remaining 17 continuation-only ``initial_states`` inputs from
   fresh runs: ``evetr.wu``, ``dectr.wu`` and ``grass.wu`` (``wu_total``,
   ``wu_auto``, ``wu_manual``), plus ``dt_since_start``, ``tair_av``,
   ``tstep_prev``, ``l_mod``, ``ustar``, ``ra_h``, ``rb`` and ``rs``. Older
   cold-start placeholders are removed with a migration message; non-placeholder
   values require an explicit choice of cold start or checkpoint continuation.
   Numerical initialisation and checkpoint payloads are unchanged.
   See :ref:`schema_dev14_continuation_state`.

**Schema 2026.6.dev13** (development)
   Removes fresh-run ``qn_surfs`` and ``dqndt_surf`` inputs. Older seven-zero
   placeholders are removed with a migration message; other supplied values
   require an explicit choice of cold start or checkpoint continuation.
   Numerical initialisation and all requested output times are unchanged.
   See :ref:`schema_dev13_radiation_memory`.

**Schema 2026.6.dev12** (development)
   Corrects runoff routing when an old YAML supplies an unused zero soil
   destination for paving or buildings. The same input can now produce a
   different runoff total. See :ref:`schema_dev12_water_routing` for an
   example, the migration command and guidance on reproducing earlier runs.

**Schema 2026.6.dev11** (development)
   Requires ``soil_depth``, ``soil_store_capacity`` and
   ``saturated_hydraulic_conductivity`` on every active (``sfr > 0``) non-water
   surface (``paved``, ``bldgs``, ``evetr``, ``dectr``, ``grass`` and ``bsoil``)
   in configurations loaded from YAML or a dict (#2077, #2001, #2002). Omitting
   any of them used to reach the water-balance kernel as ``0.0`` via the Rust
   bridge. The ``(2026.6.dev10 -> 2026.6.dev11)`` handler refuses to substitute
   ``0.0`` when ``soil_depth`` is missing or null on an active surface with
   positive ``soil_store_capacity`` (reporting each affected site and surface
   so the user can supply ``soil_depth``), preserves supplied values and
   inactive/``water`` surfaces unchanged, and writes ``0.0`` explicitly for
   other missing or null active soil parameters while preserving references.
   See :ref:`schema_dev11_soil_parameters`.

**Schema 2026.6.dev10** (development)
   The model uses an explicit surface storage capacity (``store_cap``) even when
   it differs from the maximum (``store_max``). An omitted capacity still takes
   its value from the maximum. See :ref:`schema_dev10_storage_capacity`.

**Schema 2026.6.dev9** (development)
   Observed soil water (#1422): the source selector is now
   ``model.physics.soil_moisture`` (``modelled`` or ``observed``).
   Observations describe a whole-store liquid-water layer using
   ``soil_observation.layer_depth`` and ``layer_top`` in metres; optional
   dry ``bulk_density`` uses kg per cubic metre. Sensor ``smcap`` is
   retired. Each contributing non-water surface requires
   ``soil_field_capacity`` in volumetric units; the implied wilting point
   must be non-negative.

   Modelled configurations upgrade unattended. Active legacy observation
   methods require confirmed layer bounds and a completed forcing-conversion
   manifest from the coordinated converter (``suews convert`` with
   ``--forcing``; see :ref:`schema_cli`); a configuration-only upgrade
   refuses to write output. The keyword-only ``migration_context`` argument
   to the Python migration APIs carries this evidence; it is not a runtime
   YAML field. See :ref:`schema_dev9_soil_migration`.

**Schema 2026.6.dev8** (development)
   ``initial_states.snowalb`` rejects null. Earlier
   ``suews validate --science-fixes apply`` runs wrote ``snowalb: null`` for a
   site whose run starts in summer or in the tropics, and the null reached the
   model as 0. The ``(2026.6.dev7 -> 2026.6.dev8)`` handler drops a null
   ``snowalb``, so an upgraded configuration takes the documented default
   (0.5); a value you gave is kept. Null vegetation ``sdd_id`` and water
   ``flowchange`` receive their former effective 0.0 explicitly. See
   :ref:`schema_dev8_snowalb_null` for compatibility and output changes.

**Schema 2026.6.dev7** (development)
   Requires ``anthropogenic_emissions.co2.emission_co2_point_source`` in a
   configuration loaded from YAML whose ``model.physics.emissions`` is a
   biogenic CO2 method (``11``-``16``, ``21``-``26``, ``31``-``36`` or
   ``41``-``46``), the methods whose CO2 flux includes the point source.
   Give ``0`` for a site without one. A missing value used to reach the model
   as 0; the ``(2026.6.dev6 -> 2026.6.dev7)`` handler writes that ``0.0``
   explicitly wherever the point source is absent or null, so an upgraded
   configuration runs unchanged. See :ref:`schema_dev7_co2_point_source`.

**Schema 2026.6.dev6** (development)
   Adds ``model.control.output.include_provisional`` (default ``false``).
   Output groups that the output contract marks provisional (``BEERS``,
   ``EHC``, ``NHood``, ``SPARTACUS`` and ``STEBBS``) are saved to TXT or
   streamed output only when it is ``true``, and saving them emits a warning.
   Non-streaming Parquet output continues to save every available group.
   A configuration that lists one of these groups without the switch still
   loads, with a warning, but attempting TXT or streamed export stops with
   an error. The ``(2026.6.dev5 -> 2026.6.dev6)``
   handler preserves configuration content and updates the schema marker; it
   does not turn the switch on. See :ref:`schema_dev6_provisional_output`.

**Schema 2026.6.dev5** (development)
   Renames the ``model.physics.kdown_split_method`` text selector to
   ``perez``. The ``(2026.6.dev4 -> 2026.6.dev5)`` migration replaces the
   retired selector in bare and ``value``-wrapped forms, preserving reference
   metadata. Numeric option ``3``, its default selection and its calculation
   are unchanged. Earlier supported schemas also include this rename when
   upgraded to the current schema. The opt-in ``reindl`` selector (option
   ``4``) adds no required inputs. See :ref:`schema_dev5_shortwave_migration`.

**Schema 2026.6.dev4** (development)
   Development schema adding six optional inputs under
   ``sites[*].properties.stebbs``: ``internal_shading``,
   ``reduction_factor_shading``, ``temperature_threshold_shading``,
   ``radiation_threshold_shading``, ``destination_waste_heat`` and
   ``fraction_convective_heating``. Their defaults disable shading, retain
   space-heating waste heat indoors and deliver all useful heating to indoor
   air. The ``(2026.6.dev3 -> 2026.6.dev4)`` handler preserves configuration
   content and updates the schema marker; explicit settings are retained.

**Schema 2026.6.dev3** (development)
   Development schema completing the naming-convention sweep for
   ``sites[*].properties.anthropogenic_emissions.co2``. Fourteen fused or
   unit-bearing keys are replaced with quantity-first or category-prefixed
   names. The ``(2026.6.dev2 -> 2026.6.dev3)`` handler renames every key and
   preserves its value; direct loading also accepts the legacy spellings with
   a deprecation warning. Legacy ``df_state`` columns remain unchanged.

**Schema 2026.6.dev2** (development)
   Development schema adding ``storage_heat=dyohm_building``
   (``StorageHeatMethod=8``). This option uses DyOHM to determine the
   building storage heat flux only; other land-cover surfaces continue to
   use ordinary OHM, and DyOHM surface temperatures are not fed back into
   the radiation calculation. Existing ``2026.6.dev1`` YAMLs remain valid
   because the selector is opt-in; the
   ``(2026.6.dev1 -> 2026.6.dev2)`` handler is a no-op content migration
   that updates the schema marker.

**Schema 2026.6.dev1** (development)
   Development schema for the SPARTACUS direct/diffuse benchmark work.
   It adds ``model.physics.kdown_split_method`` for selecting forcing,
   constant-fraction, or Perez-based direct/diffuse shortwave
   partitioning, with the constant value supplied as
   ``model.physics.kdown_split_method.constant.sw_dn_direct_frac``;
   forest-column SPARTACUS stream and vegetation-region controls; and
   ``vertical_layers.veg_ext`` as an optional vegetation extinction
   override. Existing ``2026.5`` YAMLs remain valid because the new
   inputs are default-backed and legacy
   ``sites[*].properties.spartacus.sw_dn_direct_frac`` input is migrated
   into the model-owned fraction; the
   ``(2026.5 -> 2026.6.dev1)`` handler is a no-op content migration
   that updates the schema marker.

**Schema 2026.5** (released with 2026.6.5)
   The single released schema collapsing the ``2026.5.dev1`` ..
   ``2026.5.dev14`` development cycle. A single
   ``(2026.4 -> 2026.5)`` handler in
   ``src/supy/util/converter/yaml_upgrade.py::_HANDLERS`` applies the
   union of every dev-cycle delta, logging each rename and drop. The
   union of breaking changes against ``2026.4`` is:

   - **Fused field names to snake_case** (#1256, Category 1): for
     example ``netradiationmethod`` -> ``net_radiation_method``,
     ``soildepth`` -> ``soil_depth``, ``baset`` ->
     ``base_temperature``, ``crwmax`` ->
     ``water_holding_capacity_max``, and 55 more across
     ``ModelPhysics``, ``SurfaceProperties``, ``LAIParams``,
     ``VegetatedSurfaceProperties``, ``EvetrProperties``,
     ``DectrProperties`` and ``SnowParams``.
   - **ModelPhysics selector renames** (#1321): the ``_method`` /
     ``_model`` suffixes are dropped and domain abbreviations expanded,
     giving ``net_radiation``, ``storage_heat``, ``emissions``,
     ``stability``, ``water_use``, ``roughness_sublayer``,
     ``frontal_area_index`` and ``surface_conductance``.
   - **STEBBS YAML fully snake_case** (#1334, #1337, #1327): the
     PascalCase exception is retired (124 renames across
     ``building_archetype``, ``stebbs`` and ``snow``), and the
     hot-water subsystem is unified under ``hot_water_*`` (the opaque
     ``dhw_*`` prefix is dropped).
   - **Naming-convention reorder** (#1392, #1394, #1452): field names
     are reordered quantity-first
     (``wall_external_thickness`` -> ``thickness_wall_outer``), the
     ``archetype_*`` namespace prefix is applied to whole-archetype
     fields, and ``building_type`` is dropped.
   - **``model.control`` restructure** (#1372, #1420):
     ``forcing_file`` -> ``forcing.file`` and ``output_file`` ->
     ``output`` (inner ``path`` -> ``dir``; the legacy string form is
     removed). Per-land-cover ``lai_<surface>`` / ``wuh_<surface>``
     forcing columns are now accepted.
   - **STEBBS physics nested** (#1456): the flat ``model.physics``
     STEBBS switches fold under ``model.physics.stebbs``
     (``stebbs.enabled`` + ``stebbs.parameters``; ``capacitance``,
     ``setpoint``, ``same_albedo_*`` and ``same_emissivity_*`` move at
     their leaf names).
   - **``frontal_area_index`` selector** (#1495): reduced to
     ``observed`` / ``modelled``; the ``provided``, ``use_provided``
     and ``simple_scheme`` aliases are retired.

   Legacy YAMLs loaded through the Pydantic backward-compat shims with a
   ``DeprecationWarning`` until 2026.6.dev25, when the shims moved to the
   converter (see ``2026.6.dev25`` above); bridge DataFrame / Fortran
   column names are unchanged, so there is no model-output change
   versus ``2026.4`` (shipped with 2026.4.3).

**Schema 2026.4** (shipped with 2026.4.3)
   Renamed ``DeepSoilTemperature`` to ``AnnualMeanAirTemperature``
   (#1240); removed ``MinimumVolumeOfDHWinUse`` and
   ``MaximumVolumeOfDHWinUse`` (#1242); split STEBBS
   ``HeatingSetpointTemperature`` and ``CoolingSetpointTemperature``
   into scalar + ``*Profile`` siblings gated on
   ``model.physics.setpointmethod`` (#1261); added daylight-control
   and lighting/metabolism fields.

**Schema 2026.1** (shipped with 2026.1.28)
   STEBBS clean-up (#879): ``Wallx1``/``Roofx1`` replaced with
   ``WallOuterCapFrac``/``RoofOuterCapFrac``;
   ``IndoorAirStartTemperature``/``OutdoorAirStartTemperature`` renamed
   to ``InitialIndoorTemperature``/``InitialOutdoorTemperature``;
   ``DHWVesselEmissivity`` and runtime-state view-factor fields
   dropped. STEBBS hourly profiles added for setpoints, appliance,
   occupants and hot water (#1038). ``DeepSoilTemperature`` and DHW
   volume bounds still present.

**Schema 2025.11** (shipped with 2025.11.20)
   The 2025.10 shape with 26 fields added and none removed. 2025.11.20
   also split ``RoughnessMethod`` into ``HeatRoughnessMethod`` and
   ``MomentumRoughnessMethod``, narrowed the ``Wall*`` construction
   properties (listed under 2025.10 below) from walls and roof to walls
   only and added a ``Roof*`` field for each, tightened some bounds
   (for example ``popdensnighttime`` must be non-negative from
   2025.11.20, where 2025.10.15 set no lower bound) and changed some
   defaults, so a 2025.10 file can hold values 2025.11 refuses. No
   field moved or was removed, so every 2025.11 migration route also
   serves 2025.10; the 2025.10 routes copy ``Wallx1`` to both wall and
   roof (``Roofx1`` -> ``RoofOuterCapFrac``, gh#2742) to preserve the
   shared heat-capacity weighting, while the remaining 2025.10 ``Wall*``
   construction properties carry to the walls only and the two initial
   surface temperatures are dropped as runtime state on the way to 2026.1.
   The label was renamed from ``2025.12`` (gh#2825) so that every formal
   release carries an unshared ``YYYY.M`` lineage label and ``2025.12``
   remains solely the historical ambiguous file label written by 2026.1.28
   and 2026.4.3.

**Schema 2025.10** (shipped with 2025.10.15)
   Initial formal YAML schema. Pre-#879 STEBBS layout, in which the
   ``Wall*`` construction properties and initial surface temperatures
   each describe walls and roof together and there are no ``Roof*`` fields: ``WallThickness``,
   ``WallEffectiveConductivity``, ``WallDensity``, ``WallCp``,
   ``Wallx1``, ``WallExternalEmissivity``, ``WallInternalEmissivity``,
   ``WallTransmissivity``, ``WallAbsorbtivity``, ``WallReflectivity``,
   ``WallInternalConvectionCoefficient``,
   ``WallExternalConvectionCoefficient``,
   ``WallIndoorSurfaceTemperature`` and
   ``WallOutdoorSurfaceTemperature`` (2025.11 narrowed them to walls
   and added the ``Roof*`` fields). Also ``DHWVesselEmissivity``,
   standalone appliance/occupant fields, explicit initial-state and
   runtime-state slots. The label was added retrospectively (gh#2733)
   so that each label names one shape. 2025.10.15 and 2025.11.20 both
   carried ``CURRENT_SCHEMA_VERSION`` ``0.1``, and 2026.1.28 and 2026.4.3
   both carried ``2025.12``, so neither ``0.1`` nor ``2025.12`` in a file
   names one release on its own.

For developer-side guidance on when a bump is required and which docs
must move with it, see :doc:`schema-developer`; the full contributor rule
is ``.claude/rules/python/schema-versioning.md`` in the repository.

Versioning Best Practices
-------------------------

1. **Pin** ``schema_version`` in shared configurations so the target
   shape is explicit.
2. **Upgrade via ``suews schema migrate``** rather than hand-editing;
   the tool preserves user-supplied values through rename chains and
   logs dropped fields so you can recover intent.
3. **Re-validate after migration**: ``suews validate
   new_config.yml`` catches any downstream field that tightened at the
   same time.
4. **Quote the SUEWS release** when sharing a config -- the release
   tag anchors the schema label through the model-version registry even
   if the reader has not internalised the CalVer policy.

FAQ
---

**Q: Do I need to add ``schema_version`` to my configs?**
   Strict loading assumes the current schema when the label is absent.
   The converter and migrator infer the source instead. See
   :ref:`configuration source resolution <configuration_source_resolution>`.

**Q: How often do schema versions change?**
   A released schema label changes at most once per SUEWS release; a
   release that changes nothing structural would keep its
   predecessor's label. So far every release since 2025.10.15 has its
   own label. Between releases
   the ``.devN`` label moves with every structural change.

**Q: What if I pin a schema that this SUEWS does not know about?**
   Loading refuses unknown labels. Check which release wrote the
   configuration and follow :ref:`configuration source resolution <configuration_source_resolution>`.
   For a file from a newer release, use a version that supports it.

**Q: Is this the same as the SUEWS model version?**
   No. The schema version tracks the YAML shape. The model version
   tracks the SUEWS code. One schema typically spans several model
   releases.
