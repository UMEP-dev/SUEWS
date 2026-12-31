:doc-source: hand-written

.. _transition_guide:

Transitioning to YAML-based Configuration
=========================================

As of 2025, SUEWS has adopted a new YAML-based format for input files to enhance readability, maintainability, and user experience. To help users migrate their existing table-based input files to this new format, a transition tool is provided.

Forcing files and saved output have their own upgrade notes in :ref:`units_migration_guide`.

This guide explains how to use the ``suews convert`` command (formerly ``suews-convert``, which still works as a deprecated alias) to automate the conversion process.

``suews convert`` produces a YAML file in the current schema (coordinated soil-moisture conversion also writes a forcing file and a manifest; see :ref:`units_migration_observed_soil`). When the input is a legacy table set, the process involves two main steps:

1.  **Table Version Update (if needed)**: If you are using input files from an older version of SUEWS, the tool first converts them to the latest available table-based format.
2.  **Conversion to YAML**: The tool then reads the complete set of (updated) table-based inputs and converts them into a single, comprehensive YAML file.

The same command also accepts a df_state snapshot (``*.csv``, ``*.pkl`` or ``*.pickle``) or an older YAML configuration (``*.yml``/``*.yaml``) and upgrades it to the current schema. Table-to-table conversion between legacy releases is not available from the command line; use :func:`supy.util.converter.convert_table` from Python (see :ref:`api_converter`).

Prerequisites
-------------

Ensure that ``supy`` is installed in your Python environment (see :ref:`installation`). The transition tool is part of the ``supy`` package.

.. _input_converter:

Using the Transition Tool (``suews convert``)
---------------------------------------------

The ``suews convert`` command is installed with the ``supy`` package and can be run directly from the command line.

.. code-block:: bash

   suews convert [OPTIONS]

Command-Line Options
~~~~~~~~~~~~~~~~~~~~

Required arguments:

*   ``-i, --input FILE``: The input file. For a legacy table set this is the ``RunControl.nml`` file itself (not its directory). The converter reads the ``FileInputPath`` parameter from it to locate the actual table files (e.g., if ``FileInputPath="./Input/"``, it looks for tables in the ``Input/`` directory next to ``RunControl.nml``). A ``*.csv``, ``*.pkl`` or ``*.pickle`` df_state snapshot or a ``*.yml``/``*.yaml`` configuration is also accepted.
*   ``-o, --output FILE``: Path for the output YAML file.

Optional arguments:

*   ``-f, --from VERSION``: The version of your source input (e.g., ``2020a``, ``2024a`` for tables; a SuPy release tag or schema version for YAML). If not specified, the tool will auto-detect the version. An unsupported table release is rejected with the list of supported ones.
*   ``-d, --debug-dir PATH``: Directory to save intermediate table-conversion files for debugging (legacy table inputs only).
*   ``--no-profile-validation``: Disable automatic profile validation and creation of missing profiles (legacy table inputs only).
*   ``--format text|json``: Report format; ``json`` emits the standard SUEWS JSON envelope on stdout.
*   ``--forcing`` and its companion options: convert an older YAML that uses observed soil moisture together with its legacy forcing file (see :ref:`units_migration_observed_soil`).

The generated option reference is in :ref:`api_command_line`; ``suews convert --help`` prints the same list.

Examples
--------

Example 1: Auto-detect and Convert to Latest YAML
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The simplest way to convert your files to YAML format - let the tool detect the version automatically:

.. code-block:: bash

   suews convert \
       -i /path/to/suews_run_london/RunControl.nml \
       -o /path/to/new_config/config.yml

The tool will:

1. Read the given ``RunControl.nml``
2. Auto-detect the version of your input files
3. Find table files using the path specified in ``FileInputPath`` (e.g., ``./Input/``)
4. Convert them to the latest YAML format
5. Create ``config.yml`` in the specified output location

Example 2: Converting to YAML with an Explicit Source Version
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

If you know your source version and want to explicitly specify it:

.. code-block:: bash

   suews convert \
       -f 2024a \
       -i /path/to/old_runs/london_2024a/RunControl.nml \
       -o /path/to/yaml_configs/london.yml

Note: The converter reads ``FileInputPath`` from ``RunControl.nml`` to locate the table files.

Example 3: Converting Older Tables to YAML
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

If you have input files from an older SUEWS version (e.g., ``2019b``), you can convert them directly to YAML:

.. code-block:: bash

   suews convert \
       -f 2019b \
       -i /path/to/archive/2019_runs/site_v2019b/RunControl.nml \
       -o /path/to/updated_configs/site_2019.yml

The tool will:

1. Read the given ``RunControl.nml``
2. Find table files (typically in ``Input/`` subdirectory as specified by ``FileInputPath``)
3. Update the tables from ``2019b`` through intermediate versions
4. Convert to YAML format

Example 4: Table-to-Table Conversion (Python only)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Converting between legacy table versions without creating YAML is not a command-line feature. Use :func:`~supy.util.converter.convert_table` from Python instead, passing run directories rather than the ``Input/`` tables folder itself:

.. code-block:: python

   from supy.util.converter import convert_table

   convert_table(
       fromDir="/path/to/suews_run_v2020a",
       toDir="/path/to/suews_run_v2024a",
       fromVer="2020a",
       toVer="2024a",
   )

``fromDir`` is the run directory containing ``RunControl.nml``; the source tables are read from the folder its ``FileInputPath`` points to. ``toDir`` receives the converted ``RunControl.nml`` at its root, with the converted tables and namelists in its ``FileInputPath`` folder; a relative ``FileOutputPath`` inside ``toDir`` is created as an empty folder. Forcing files are not copied, so copy them across yourself. A ``FileInputPath`` that is absolute or resolves outside ``toDir`` is rewritten to a folder inside ``toDir`` so the source tables are not overwritten (see `Path Resolution and File Location`_). See :ref:`api_converter` for the full signature.

Example 5: Debugging Conversion Issues
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

If you encounter issues during conversion, use the debug directory option to inspect intermediate files:

.. code-block:: bash

   suews convert \
       -f 2016a \
       -i /path/to/legacy_runs/2016a_site/RunControl.nml \
       -o /path/to/yaml_output/site_config.yml \
       -d /tmp/suews_debug

This saves all intermediate conversion steps in the debug directory (``/tmp/suews_debug``), allowing you to identify where issues occur in the conversion chain.

Example 6: Converting a ``df_state`` Snapshot or Older YAML
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``suews convert`` also upgrades a saved ``df_state`` snapshot (``.csv``, ``.pkl`` or ``.pickle``) or an older YAML file to the current schema:

.. code-block:: bash

   # df_state snapshot to YAML
   suews convert -i df_state.csv -o config.yml

   # Older YAML to the current schema (pass -f if schema_version is absent)
   suews convert -i old.yml -o new.yml
   suews convert -i old.yml -o new.yml -f 2026.1.28

Version Auto-Detection
~~~~~~~~~~~~~~~~~~~~~~

The converter can automatically detect the version of your input files by analysing:

- File naming patterns (e.g., ``SUEWS_AnthropogenicEmission.txt`` vs ``SUEWS_AnthropogenicHeat.txt``)
- Column headers in specific tables
- Parameters present in ``RunControl.nml``
- Presence of optional files like ``SUEWS_SPARTACUS.nml``

If auto-detection fails, the command stops with ``Could not detect version. Use -f to specify.``; specify the source version explicitly using the ``-f`` option.

Path Resolution and File Location
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The converter handles various directory structures by reading the ``FileInputPath`` parameter from your ``RunControl.nml`` file:

- **Configured paths**: The converter respects custom paths specified in ``RunControl.nml`` when reading source tables
- **Absolute and parent-relative paths**: Used as specified when reading source tables (e.g., ``/home/user/data/inputs/`` or ``../shared/Input/``). When :func:`~supy.util.converter.convert_table` writes converted tables to ``toDir``, any ``FileInputPath`` that is absolute or resolves outside ``toDir`` (such as a ``../`` path or an escaping symlink) is rewritten in the output ``RunControl.nml`` to a relative folder inside ``toDir`` (e.g., ``./Input/``) so source files are not overwritten. Passing a ``toDir`` (different from ``fromDir``) that resolves to the source input directory raises a ``ValueError`` before any files are written. ``FileOutputPath`` is left unchanged, and an external ``FileOutputPath`` directory is not created (only a relative ``FileOutputPath`` resolving inside ``toDir`` is created). Forcing files are not copied by ``convert_table``; ``suews convert`` still locates forcing files using the original ``RunControl.nml`` ``FileInputPath``
- **Relative paths**: Resolved relative to the directory containing ``RunControl.nml`` (e.g., ``./Input/`` becomes ``<run_dir>/Input/``) and preserved when inside ``toDir`` (unless it would overwrite the source input directory or escape ``toDir`` via a symlink)
- **Search order**: When looking for a table during version detection, the converter checks, in order:

  1. The directory containing ``RunControl.nml``
  2. The path specified in ``FileInputPath``
  3. The ``Input/`` subdirectory

This ensures compatibility with various SUEWS installation structures while respecting user configurations.

.. _migrate_bulk_wuh:

Migrating legacy bulk ``Wuh`` volumes
-------------------------------------

Bulk ``Wuh`` is now a site-mean external water-use depth in mm accumulated
over each forcing interval. This is a breaking unit change from historical
forcing files that supplied bulk ``Wuh`` as a volume in m3. Convert each old
interval value before running:

.. math::

   Wuh_{mm} = 1000 \, \frac{Wuh_{m^3}}{A_{grid,m^2}}

where :math:`A_{grid,m^2}` is the horizontal plan area of the grid cell.
This conversion preserves the grid-total water volume, but it does **not**
preserve the historical allocation between surfaces. The old runtime divided
the volume by the total irrigated area and then applied each surface's
``irrigation_fraction``. Consequently, using only the converted bulk value can
change surface stores and evaporation even though the grid-total input is the
same.

To reproduce that historical surface allocation, supply all seven
``wuh_<surface>`` columns (including explicit zeros) using

.. math::

   wuh_i = 1000 \, \frac{Wuh_{m^3}}{A_{grid,m^2}
            \sum_j (sfr_j \, IrrFrac_j)} \, IrrFrac_i

where :math:`sfr_j` and :math:`IrrFrac_j` are the historical surface fraction
and irrigation fraction for surface :math:`j`. If the denominator is zero,
the historical runtime supplied zero observed water use. Supplying every
surface column is necessary because an omitted surface otherwise falls back
to bulk ``Wuh``.

The ``wu_mm`` header remains an alias for ``Wuh``, but aliases do not perform
unit conversion. SUEWS deliberately provides no magnitude detection or
legacy-unit runtime mode, so copying historical bulk values unchanged will
give a different water input. Surface-specific ``wuh_<surface>`` columns are
also non-negative depths in mm per forcing interval and override bulk ``Wuh``
for that surface.

.. _yaml_schema_migrations:

YAML Schema Migrations
----------------------

Once your configuration is in YAML, subsequent SUEWS releases may bump
the YAML *schema* -- the structure of the file itself. Each bump is
backed by a registered migration handler, so ``suews convert`` (for
combined legacy+schema upgrades) and ``suews schema migrate`` (for
schema-only upgrades) will move old YAMLs onto the current shape
without losing data. Every drop is logged with a human-readable
reason so you can reconstruct intent if needed.

To upgrade an older YAML configuration to the current installed schema, run:

.. code-block:: bash

   suews schema migrate site.yml

Omit ``--target-version`` so the migrator targets the current installed schema
(writing ``site.migrated.yml`` beside the original without modifying it; pass
``--dry-run`` first to preview changes). Among CalVer schemas, explicit
``--target-version`` values are supported only for ``2026.4`` (from
``"2025.10"``, ``"2025.11"``, ``"2025.12"`` or ``"2026.1"``),
``2026.6.dev8`` and later (from any older schema),
and the current schema. Pinning ``--target-version`` to an older schema emits a
warning and writes a historical schema file that may fail current validation or
engine load; use it only when you deliberately need an archived schema shape.
Earlier historical labels such as ``2026.1``, ``2026.5`` and ``2026.6.dev1`` to
``2026.6.dev7`` have no migration route from older schemas, and configurations
cannot be migrated to an older schema. If you need a configuration for an older
release without a migration route, use that release's documentation and sample
configuration.

Write a schema label in quotes, as the sample configurations do
(``schema_version: "2025.10"``). YAML reads an unquoted release label such as
``2025.10``, ``2025.11``, ``2025.12`` or ``2026.1`` as a number, so ``2025.10``
loses its trailing zero and becomes ``2025.1``, which names no schema and stops
migration; recognised numeric writer labels such as ``0.1``, ``2025.12`` and
``2026.5`` can still resolve via content-based inference, but quoting avoids
float truncation and ambiguity. No SUEWS release wrote ``"2025.10"`` or
``"2025.11"`` into a file (releases 2025.10.15 and 2025.11.20 wrote ``"0.1"``
when labelled, while 2026.1.28 and 2026.4.3 wrote ``"2025.12"``), so
``"2025.10"`` and ``"2025.11"`` appear in a file only when added by hand.

The sections below summarise what users see change between schemas.
The authoritative lineage (including release-tag to schema mapping)
lives in the Version History section of
`schema versioning <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/schema/schema_versioning.rst>`_
in ``dev-ref/``.

.. _yaml_unsigned_release_configs:

Configurations Without a Schema Version (or With a Reused Label)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The sample configurations shipped with releases 2025.10.15, 2025.11.20,
2026.1.28 and 2026.4.3 have no ``schema_version`` line, and historical
releases reused labels across more than one schema shape (``"0.1"`` across
2025.10.15 and 2025.11.20; ``"2025.12"`` across 2026.1.28 and 2026.4.3;
``"2026.5"`` across 2026.6.5 and earlier development snapshots).

Converter and migration routes (``suews convert``, ``suews schema migrate``,
:func:`~supy.util.converter.yaml_upgrade.upgrade_yaml` and
``SchemaMigrator``) attempt content-based release inference whenever
``schema_version`` is omitted, ``null``, or one of those reused labels:

- If the file's structure uniquely matches a single historical release, the
  converter selects that release automatically and upgrades the file to the
  current schema (writing ``schema_version`` into the output).
- If zero releases or multiple releases match the file (including nested
  matches where an older shape is a subset of a newer one), the converter
  refuses without guessing, lists the candidate releases, and asks you to pass
  ``-f`` / ``--from <release tag>`` on the CLI (or ``from_ver`` to
  :func:`~supy.util.converter.yaml_upgrade.upgrade_yaml`, and ``from_version``
  to ``SchemaMigrator.migrate`` in Python).

To upgrade a file explicitly by naming the release that produced it (for
example, a file derived from the 2026.4.3 sample configuration):

.. code-block:: bash

   suews convert -i your_config.yml -o your_config.migrated.yml --from 2026.4.3
   suews validate --dry-run your_config.migrated.yml

The loader and validator (:meth:`~supy.data_model.core.config.SUEWSConfig.from_yaml`,
``SUEWSConfig.from_dict``, :func:`~supy.validate_config` and ``suews validate``)
follow a distinct policy so current-schema files stay strict:

- A file with no ``schema_version`` or explicit ``schema_version: null`` is
  validated strictly as the current schema rather than inferred.
- A file carrying an explicit reused label (``"0.1"``, ``"2025.12"`` or
  ``"2026.5"``, whether quoted or parsed as a YAML number) runs content-based
  inference before in-memory conversion, refusing cleanly if the label is
  ambiguous for that file's content.

``suews validate --dry-run`` checks the configuration without writing files and
does not read the forcing file; run ``suews validate your_config.migrated.yml``
once the forcing it names is in place and covers the run period.

If your file carries an unambiguous ``schema_version`` line,
``suews schema migrate`` upgrades it directly, as shown in the sections below.

.. _schema_dev40_roof_snow:

Upgrading to Schema 2026.6.dev40
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev40`` removes the five snow values of each roof layer in
``initial_states.roofs``: ``snowfrac``, ``snowpack``, ``icefrac``, ``snowwater`` and
``snowdens``. **Results do not change.** The model keeps snow for each land cover, not
for each roof layer, and SUEWS emptied these values when it loaded a file.

If you want a run to start with snow on the buildings, set ``model.physics.snow`` to
``enabled`` and give the snow in ``initial_states.bldgs``. The seven land covers keep
all five fields.

``suews schema migrate`` and ``suews convert`` drop these fields from an older file and
name each one with its place. A file that is already labelled ``2026.6.dev40`` and still
has one of them is refused with the message ``Extra inputs are not permitted``. Delete
the field that the message names, with the indented lines below it.

If you build a configuration in Python, use ``RoofInitialState`` (in
``supy.data_model.core.state``) for the entries of ``initial_states.roofs``. Before,
this was ``SurfaceInitialState``.

.. _schema_dev39_unused_values:

Upgrading to Schema 2026.6.dev39
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev39`` removes 17 more values that no calculation used, held in 11 fields.
**Results do not change**, and there is nothing to replace them with.

.. list-table::
   :header-rows: 1
   :widths: 46 54

   * - Removed field
     - Why it had no effect
   * - ``ohm_coef.summer_dry``, ``ohm_coef.summer_wet`` and ``ohm_coef.winter_dry`` of
       ``snow``
     - Snow always uses its ``winter_wet`` coefficients, which stay. The land covers
       keep all four sets.
   * - ``storage_drain_params.drain_coef_1`` and ``storage_drain_params.drain_coef_2`` of
       ``water``
     - Open water does not drain. The other land covers keep them.
   * - ``lai.gdd_full`` and ``lai.sdd_full`` of ``evetr``, ``dectr`` and ``grass``
     - Leaf growth and leaf fall follow ``gdd_base`` and ``sdd_base`` within fixed
       seasons (see :ref:`schema_dev23_lai_daily_increment`).

``suews schema migrate`` and ``suews convert`` drop these fields from an older file and
name each one with its place. A file that is already labelled ``2026.6.dev39`` and still
has one of them is refused with the message ``Extra inputs are not permitted``. Delete
the field that the message names, with the indented lines below it.

If you build a configuration in Python, use ``SnowOHMCoefficients`` (in
``supy.data_model``) for ``ohm_coef`` of ``snow``. Before, this was ``OHM_Coefficient_season_wetness``.

.. _schema_dev38_unused_values:

Upgrading to Schema 2026.6.dev38
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev38`` removes 24 fields that no calculation used. **Results do not change.**
You have nothing to replace them with; a value that you gave there never had an effect.

.. list-table::
   :header-rows: 1
   :widths: 46 54

   * - Removed field
     - Why it had no effect
   * - ``snowfrac``, ``snowpack``, ``icefrac``, ``snowwater`` and ``snowdens`` of
       ``initial_states.walls``
     - The model puts no snow on walls. The land covers keep these fields. Those of
       ``initial_states.roofs`` were removed in ``2026.6.dev40`` (see
       :ref:`schema_dev40_roof_snow`).
   * - ``ohm_threshold_wet_dry`` of ``paved``, ``bldgs`` and ``water``
     - It compares soil moisture, which chooses the storage heat coefficients only for
       vegetation and bare soil. Those four land covers keep it.
   * - ``ohm_threshold_summer_winter`` and ``ohm_threshold_wet_dry`` of ``snow``
     - Snow always uses its ``winter_wet`` coefficients.
   * - ``snowpack_limit`` of ``water``
     - Snow on water is either full cover or none. The other land covers keep it.
   * - ``storage_drain_params.drain_eq`` of ``water``
     - Open water does not drain. The other land covers keep it.
   * - ``irrigation_fraction`` of ``water``
     - Modelled irrigation gives no water to open water. The other land covers keep it.
   * - ``storage_drain_params.store_min`` of all seven land covers
     - No calculation read it. ``store_cap`` gives the capacity. For ``dectr`` the
       capacity follows the leaves, between ``capacity_min_deciduous`` and
       ``capacity_max_deciduous``.
   * - ``lai.lai_type`` of ``evetr``, ``dectr`` and ``grass``
     - It chose between two leaf area equations, and only one is left.
   * - ``diag_qs`` of ``model.control``
     - It only printed the storage heat flux to the screen.

``suews schema migrate`` and ``suews convert`` drop these fields from an older file and
name each one with its place:

.. code-block:: bash

   suews schema migrate site.yml

A file that is already labelled ``2026.6.dev38`` and still has one of them is refused
with the message ``Extra inputs are not permitted``. Delete the field that the message
names, with the indented lines below it.

If you build a configuration in Python, use ``WallInitialState`` (in
``supy.data_model.core.state``) for the entries of ``initial_states.walls`` and
``WaterStorageParams`` (in ``supy.data_model``) for the ``storage_drain_params`` of
``water``. Before, these were ``SurfaceInitialState`` and ``StorageDrainParams``.

.. _schema_dev37_site_values:

Upgrading to Schema 2026.6.dev37
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

From ``2026.6.dev37``, SUEWS no longer assumes the values that describe your
buildings, the heat of people and traffic, and the layers of buildings and trees.
Before, a file that left one out ran with a fixed number, such as a building 10 m high
or a roof 20 m thick. If a run needs a value that your file leaves out, it now stops
and ``suews validate`` names the value.

Which of the three lists below matters for you depends on the options of your run:

- ``model.physics.stebbs.enabled`` is ``true``:
  :ref:`buildings and hot water <schema_dev37_building_values>`;
- ``model.physics.emissions`` models heat or CO2:
  :ref:`heat, population and traffic <schema_dev37_heat_values>`;
- ``model.physics.net_radiation`` is ``spartacus``:
  :ref:`layers of buildings and trees <schema_dev37_layer_values>`.

With ``storage_heat`` set to ``ehc``, a run can need three more values, also where none of
the options above applies:

- ``area_footprint`` and ``area_wall_external`` of ``building_archetype``, where
  ``ehc`` takes the walls and the roof from ``building_archetype.envelope`` and
  SPARTACUS is off;
- ``qf0_beu`` of ``anthropogenic_emissions.heat``, with ``observed`` heat.

The migration does not fill in a value that is missing. ``suews schema migrate`` then
names it and writes no file, as described
:ref:`for the land cover values <schema_dev35_land_cover_values>`. Expect this for a
file with STEBBS on from release 2026.4.3 or earlier: some of these values, such as
``area_internal_mass``, did not exist then. Add such a value under the name that the
message gives, and name the release of your file with ``--from``, because its version can
no longer be recognised from its fields:

.. code-block:: bash

   suews schema migrate site.yml --from 2026.4.3

The sample configuration gives all of these values and shows where each one goes. They
describe the sample site, and the numbers that earlier versions assumed describe no
real one, so take the values of your own site. To see the numbers that schema dev36
used for buildings, hot water and layers, for example to explain older results, run the
command below and look for ``default`` in the file it writes:

.. code-block:: bash

   suews schema export --version 2026.6.dev36 -o old-schema.json

The function ``supy.util.get_spinup_state`` runs each surface at full cover in turn.
With SPARTACUS it needs the layer values for buildings and for trees at every site.

.. _schema_dev37_building_values:

**Buildings and hot water**

Most field names join the property and the part, such as ``thickness_roof``,
``density_wall_outer`` or ``emissivity_window_external``. ``capacitance`` is an option in
``model.physics.stebbs``; everything else named here belongs to the site.

In ``building_archetype`` of the site a run with STEBBS needs:

- the building: ``occupants``, ``archetype_height``, ``area_footprint``,
  ``area_wall_external`` and ``ratio_window_to_wall``;
- the internal mass: ``area_internal_mass``, ``ratio_internal_mass_volume``,
  ``density_internal_mass`` and ``specific_heat_capacity_internal_mass``;
- ``thickness``, ``conductivity``, ``density`` and ``specific_heat_capacity`` of
  ``roof`` and ``ground_floor``; of ``window`` where ``ratio_window_to_wall`` is above
  0; and of ``roof_outer`` and ``wall_outer`` where ``capacitance`` is
  ``parameterise``;
- the same four of ``wall``. If the walls are all window, ``wall`` needs no
  conductivity, and the other three only where ``capacitance`` is
  ``parameterise``;
- ``emissivity`` and ``absorptivity`` of the external side of the roof, and of the walls
  unless they are all window;
- ``emissivity``, ``absorptivity`` and ``transmissivity`` of the external side of the
  windows, where ``ratio_window_to_wall`` is above 0;
- ``max_power_heating_system_air``, ``max_power_heating_system_water`` and
  ``volume_hot_water_tank``;
- ``setpoint_temperature_heating_air`` and ``setpoint_temperature_cooling_air``, each
  only where that system has power and the setpoint does not come from a profile.

In ``stebbs`` of the site it needs:

- ``thermal_conductivity_ground``, ``rate_ventilation``, ``power_density_lighting`` and
  ``max_power_cooling_system_air``;
- the efficiency of each system that has power;
- the hot water values: ``setpoint_temperature_heating_water``,
  ``rate_flow_hot_water``, ``volume_hot_water``, ``surface_area_hot_water``,
  ``surface_area_hot_water_tank``, and the thickness, conductivity, density, specific
  heat capacity and emissivity of the walls of the tank and the vessel;
- ``reduction_factor_shading`` where ``internal_shading`` is 1 or 2, and
  ``temperature_threshold_shading`` and ``radiation_threshold_shading`` where it is 2.

.. _schema_dev37_heat_values:

**Heat, population and traffic**

Before, a value left out was 1 on working days and 0 on days off, 10 people per
hectare at night, or a flat profile over the day.

Which values a run needs depends on the options in ``model.physics.emissions``; below,
``co2.anthropogenic`` and ``co2.biogenic`` mean options there. The values themselves
belong in ``anthropogenic_emissions`` of the site. In its ``heat`` block:

- ``baset_heating``: with every method that models heat (all except ``observed`` and
  ``stebbs``);
- ``baset_cooling``: with ``J11`` and ``L11_UPDATED``;
- ``qf_a``, ``qf_b`` and ``qf_c``: with ``J11``;
- ``ah_min`` and ``ah_slope_heating``: with ``L11`` and ``L11_UPDATED``;
- ``ah_slope_cooling``: with ``L11_UPDATED``;
- ``ahprof_24hr``: with every method that models heat, except where
  ``co2.anthropogenic`` is ``detailed`` and no ``co2.biogenic`` method is chosen;
- ``popdensdaytime`` and ``popdensnighttime``: with ``J11``, and where the heat of
  people is used (see below);
- ``popprof_24hr`` and ``qf0_beu``: where the heat of people is used. ``qf0_beu`` is
  also needed with ``observed`` heat if ``storage_heat`` is ``ehc``.

In its ``co2`` block:

- ``traffic_rate`` and ``profile_traffic_24hr``: where ``co2.anthropogenic`` is
  ``detailed``;
- ``emission_factor_co2_vehicle``: where a ``co2.biogenic`` method is chosen;
- ``profile_human_activity_24hr``: where the heat of people is used.

The heat of people is used where ``co2.anthropogenic`` is ``detailed``, where a
``co2.biogenic`` method is chosen, and with any modelled heat if ``storage_heat`` is
``ehc``.

With ``observed`` or ``stebbs`` heat a run does not need the two base temperatures, and
with ``L11`` or ``L11_UPDATED`` alone it does not need the population values. You can
leave them out or set them to ``null``, which earlier versions refused.

.. _schema_dev37_layer_values:

**Layers of buildings and trees**

Before, a file that left the layers out ran with three layers of 10 m, with buildings on
40, 30 and 20 % of the area and no trees. Each roof and wall had an albedo of 0.1 and an
emissivity of 0.95.

In ``vertical_layers`` a run with SPARTACUS needs:

- ``height`` and ``building_frac``, at every site;
- ``building_scale``, ``roofs`` and ``walls``, with ``alb`` and ``emis`` of each roof
  and wall, at a site with buildings;
- ``veg_frac`` and ``veg_scale``, at a site with evergreen or deciduous trees.

At a site without buildings, ``roofs`` and ``walls`` are still needed if
``storage_heat`` is ``ehc``, but without ``alb`` and ``emis``.

In ``spartacus`` it needs:

- ``veg_contact_fraction_const``, at a site with both trees and buildings;
- ``veg_fsd_const``, at a site with trees, where ``n_vegetation_region_urban`` (with
  buildings) or ``n_vegetation_region_forest`` (without) is ``2``.

The options ``same_albedo_roof``, ``same_albedo_wall``, ``same_emissivity_roof`` and
``same_emissivity_wall`` of STEBBS need the ``roofs`` or ``walls`` that they compare,
also without SPARTACUS.

A run with ``ehc`` but without SPARTACUS does not need ``height`` and
``building_frac``, because no result depends on them there.

:ref:`layer_conventions` explains the layers.

.. _schema_dev36_vegetation_values:

Upgrading to Schema 2026.6.dev36
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

From ``2026.6.dev36``, SUEWS no longer assumes the following values of the plants
at a site. A run needs them for each of ``evetr``, ``dectr`` and ``grass`` that has
an area. If your file leaves one out, the run stops and ``suews validate`` names it.
A plant surface with ``sfr`` 0 can leave them all out.

- ``alb_min`` and ``alb_max``. Earlier versions used 0.2 and 0.3.
- ``max_conductance``. Earlier versions used 0.5 mm |s^-1|.
- ``lai.lai_min``. Earlier versions used 0.1 |m^2| |m^-2|.
- ``lai.gdd_base`` and ``lai.sdd_base``, only where
  ``model.physics.leaf_area_index`` is ``modelled``. Earlier versions used 0, which
  means no threshold.
- For ``dectr`` only: ``porosity_min_deciduous`` and ``porosity_max_deciduous``.
  Earlier versions used 0.2 and 0.6.
- For ``dectr`` only: ``capacity_min_deciduous`` and ``capacity_max_deciduous``.
  Earlier versions used 10 mm and 100 mm.

Files from release 2026.4.3 or earlier call some of these values
``maxconductance``, ``laimin``, ``pormin_dec``, ``pormax_dec``, ``capmin_dec`` and
``capmax_dec``.

The migration does not fill in a value that is missing. ``suews schema migrate``
then names it and writes no file, as described
:ref:`for the land cover values <schema_dev35_land_cover_values>`. The one exception
is a file older than ``2026.6.dev23``. It could not state ``gdd_base`` and
``sdd_base``, so the migration writes 0 for both where ``leaf_area_index`` is
``modelled``. See the :ref:`section on dev23 <schema_dev23_lai_daily_increment>` for
choosing better values.

To keep the values that earlier versions assumed, write them in your file, for
example under ``land_cover.dectr``:

.. code-block:: yaml

   alb_min: {value: 0.2}
   alb_max: {value: 0.3}
   max_conductance: {value: 0.5}
   porosity_min_deciduous: {value: 0.2}
   porosity_max_deciduous: {value: 0.6}
   capacity_min_deciduous: {value: 10.0}
   capacity_max_deciduous: {value: 100.0}
   lai:
     lai_min: {value: 0.1}
     gdd_base: {value: 0.0}
     sdd_base: {value: 0.0}

These numbers describe no particular site. ``max_conductance`` in particular is far
below the values of the packaged sample, which are 7.4 to 33.1 mm |s^-1|. An initial
albedo ``alb_id`` in your file must lie between ``alb_min`` and ``alb_max``.

The function ``supy.util.get_spinup_state`` runs each of the seven surfaces at full
cover in turn. It needs these values for all three plant surfaces, also for one that
has no area at your site. Only the two porosity limits can be left out there, because
the function sets its own.

.. _schema_dev35_land_cover_values:

Upgrading to Schema 2026.6.dev35
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

From ``2026.6.dev35``, SUEWS no longer assumes the following values of a land
cover. If a run needs one and your file leaves it out, the run stops and
``suews validate`` names it.

- ``sfr`` of all seven surfaces, in every run. Write 0 for a surface that your
  site does not have. Earlier versions used 1/7.
- ``emis`` of a surface with an area, unless net radiation is ``observed`` and
  snow is off. Earlier versions used 0.95.
- ``alb`` of ``paved``, ``bldgs``, ``bsoil`` and ``water``, where the surface has
  an area. Earlier versions used 0.1.
- ``state_limit`` of ``water`` (``statelimit`` in files from release 2026.4.3 or
  earlier), where there is open water. Earlier versions used 10 mm.

At a site with buildings, ``bldgs`` and ``paved`` need ``emis`` and ``alb`` even if
the ``sfr`` of ``paved`` is 0 or net radiation is ``observed``. In this version BEERS
runs at every such site, and it takes the ground between the buildings as paved.

This change does not affect a file that already gives these values, but the changes
in the sections below may. The seven ``sfr`` must sum to 1 (see
:ref:`schema_dev21_land_cover_sum_and_dst`).

The migration does not fill in a value that is missing. ``suews schema migrate``
then names it and writes no file. Add each value it names to your file, chosen for
your own site and under the name that your file uses for it, and run the command
again until it writes the migrated file:

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml

To keep the values that earlier versions assumed, write them in your file (1/7 as
0.142857), for example under ``land_cover.paved``:

.. code-block:: yaml

   emis: {value: 0.95}
   alb: {value: 0.1}

.. _schema_dev34_building_water:

Upgrading to Schema 2026.6.dev34
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

From ``2026.6.dev34``, a roof or wall in ``vertical_layers`` that leaves out
``state_limit`` or ``wet_threshold`` uses the value given for
``land_cover.bldgs``. Earlier versions used 10 mm and 0.5 mm, whatever the
building said. This matters only for runs with EHC storage heat, SPARTACUS
radiation and snow off, where SUEWS keeps the water of a building on its roofs
and walls. Other runs are not affected by the changes in this section.

The same release also changes how these roofs and walls lose water, so results of
such runs change even if you write every old value. To repeat an earlier run
exactly, use the earlier SUEWS version. What is different:

- A roof or wall drains at the rate set by
  ``land_cover.bldgs.storage_drain_params``. The water first fills the soil store
  of that roof or wall, if it has one, and the rest runs off. Earlier versions
  removed a fixed share of its water in every time step, so building evaporation
  grew with the length of the step.
- Water running off a roof leaves the building and no longer wets the walls. The
  walls now receive no water at all and only lose what they start with.
- ``state_limit`` of a roof or wall no longer affects the results.
  ``wet_threshold`` works as before.

With the values of the current sample, these changes lower the evaporation from
buildings over the year by 19 % at a 5-minute step and by 80 % at a one-hour step.

Check that ``land_cover.bldgs.storage_drain_params`` gives ``drain_eq`` as 1, 2 or
3, with ``drain_coef_1`` and ``drain_coef_2``; the sample uses 3, 10 and 3. If
``drain_eq`` is left out or has any other number, the roofs do not drain and
evaporation becomes far too high. ``suews validate`` warns about it.

The migration changes the version label and none of these values, so check your
file:

- **Values left out on roofs or walls**: the building values now apply there. Of
  the two, only ``wet_threshold`` affects the results. To keep its earlier value,
  write it wherever a roof or wall leaves it out:

  .. code-block:: yaml

     wet_threshold: {value: 0.5}

  ``suews validate`` may then warn that a building value is not used, as below;
  if you want the earlier value, you can ignore that.

- **Every roof and wall has its own values**: SUEWS keeps them. ``suews validate``
  warns if a value under ``land_cover.bldgs`` differs from the area-weighted mean
  of the roofs and walls, because the fluxes do not use it. Delete the values from
  the roofs and walls to use the building value, or change the building value to
  the mean. For ``state_limit`` this makes no difference to the results.
- **The file was made from an earlier sample configuration**: its roofs and
  walls carry placeholders without a source, 5 mm for ``state_limit`` and for
  ``wet_threshold`` and 120 mm for ``soil_store_capacity``. SUEWS keeps them
  until you change them. For ordinary roofs and walls we advise doing so:
  delete the first two, and set ``soil_store_capacity`` and the
  ``soilstore`` of each roof and wall under ``initial_states`` to 0, as the
  sample now does. Make both changes together: over the year of the sample at a
  5-minute step, deleting only the first two raises total evaporation by about
  7 %, while both changes lower it by about 3 %, compared with the unchanged file
  in this version. Keep a soil store where a roof does hold water, such as a green
  roof.

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml

In Python, set the values on a roof or wall directly, for example
``roof.wet_threshold = 2.0``. ``roof.wet_threshold.value = 2.0`` works only where
the file gives the value in the form ``wet_threshold: {value: 5.0}``.

.. _schema_dev33_named_options:

Upgrading to Schema 2026.6.dev33
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev33`` stops reading numeric codes for the options under
``model.physics``, including those in its ``stebbs`` block. Give each option by
name:

.. code-block:: yaml

   model:
     physics:
       net_radiation: {narp: {ldown: air}}
       emissions: {heat: J11}
       storage_heat: {ohm: {include_qf: false}}
       stability: CN98

The methods behind the names are unchanged, so an upgraded file gives the same
results. The :ref:`physics options <physics_option_forms>` with settings of
their own are described below; the :ref:`YAML configuration reference
<yaml_config_reference>` describes the others. For most options, the message
for a wrong name lists the valid ones.

- **Files with an older** ``schema_version``: codes in them are converted in
  memory on loading. To save the names in the file, migrate it. Any ``ref``
  beside a code is kept:

  .. code-block:: bash

     suews schema migrate site.yml
     suews validate --dry-run site.migrated.yml

- **Files that already have the installed schema version**: a code is refused,
  both bare (``stability: 3``) and as ``stability: {value: 3}``. The message
  on loading lists every code that has a name, with the name to write instead.
  The same two commands rewrite all of them at once. ``suews schema migrate``
  writes a copy of such a file only if there is something to rewrite, such as a
  code or a day of year given as ``86.0``; otherwise validate the original.
- **Files with no** ``schema_version``: codes are refused as well. Name the
  release or schema that wrote the file with ``--from`` (see
  :ref:`yaml_unsigned_release_configs`):

  .. code-block:: bash

     suews convert -i site.yml -o site.migrated.yml --from 2026.6.dev32

- **Codes without a method**: ``stability`` codes ``0`` and ``1`` and
  ``roughness_length_momentum`` code ``5`` were reserved and never had a method
  behind them. The upgrade stops on them without writing a file and lists the
  names to choose from. It stops in the same way on ``storage_heat`` code ``4``
  (ESTM), which is not available: choose ``ehc`` or ``dyohm``.
- **Python**: ``SUEWSConfig.from_dict`` and ``SUEWSSimulation.update_config``
  refuse codes in the same way. ``SUEWSConfig.to_yaml`` writes names.

``evapmethod`` is not one of these options and keeps its numbers.

.. _schema_dev32_site_air_temperatures:

Upgrading to Schema 2026.6.dev32
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``temperature_air_annual_mean`` and ``temperature_air_month_mean_diffmax``
describe the outdoor climate of the site, so they move from
``sites[*].properties.stebbs`` to ``sites[*].properties``. Their names, values
and units are unchanged. ``temperature_air_indoor_initial`` stays under
``properties.stebbs``.

- **Migration**: ``suews schema migrate`` moves both fields together with any
  ``ref``. If a file gives a field in both places with different values, the
  migration stops; remove the value you do not want and run it again. A file
  without ``schema_version`` is treated the same way once its source release or
  schema is inferred or named with ``--from``. A file that already says
  ``2026.6.dev32`` or later is expected to have the fields in their new place,
  so move them yourself there, and in an unlabelled file that is otherwise
  current.
- **Smaller configurations**: DyOHM, and EHC with explicit coupling, no longer
  need a ``properties.stebbs`` block when STEBBS is off.

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml

.. _schema_dev31_roughness_sublayer:

Upgrading to Schema 2026.6.dev31
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Under ``model.physics.roughness_sublayer``, the Harman and Finnigan method is
now named ``HF08``. The old names ``rst`` and ``t19`` selected the same method.
If your file declares ``2026.6.dev30`` or an earlier schema, keep its original
label and run

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml

The migration writes ``HF08`` in ``site.migrated.yml``, preserving any
``ref`` alongside ``value``. If your file already declares ``2026.6.dev31`` or
has no schema label, replace either old name with ``HF08`` before loading it.

.. _schema_dev30_anohm_retired:

Upgrading to Schema 2026.6.dev30
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev30`` retires the storage-heat method AnOHM. Results for every other
storage-heat method are unchanged.

- **Choose another method first**: a configuration that sets
  ``model.physics.storage_heat`` to ``anohm`` or ``s17``, or to the code ``3``
  that older files use for it, is refused, and
  ``suews schema migrate`` and ``suews convert`` do not write an upgraded file
  for it, because the replacement is a modelling choice. In your original file,
  select ``ohm``, ``ehc`` or ``dyohm``; see :ref:`layer_conventions`
  for the material inputs that EHC and DyOHM need. OHM also needs
  ``ohm_inc_qf`` (``ohmincqf`` in older files). Set it to ``exclude``, unless
  your OHM coefficients were fitted to |Qstar| plus |QF|.
- **Removed parameters**: the land-cover fields ``ch_anohm``, ``rho_cp_anohm``
  and ``k_anohm``, which only AnOHM read, are gone. Both commands drop them from
  every land cover and log each removal.

Then migrate and validate the file. If it has no ``schema_version``, name the
release that wrote it with ``--from`` (see :ref:`yaml_unsigned_release_configs`):

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml

Checkpoints saved before this change cannot be continued; see
:ref:`suews_checkpoint`.

.. _schema_dev29_site_values:

Upgrading to Schema 2026.6.dev29
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev29`` no longer fills in a value for a site property that the file
leaves out. Earlier versions used a value for central London without saying so.
Under ``sites[*].properties``, give:

- **Always**: ``lat``, ``lng``, ``alt``, ``timezone``, ``surfacearea`` and
  ``z``.
- ``z0m_in`` and ``zdm_in``: when ``roughness_length_momentum`` is ``fixed`` or
  ``roughness_sublayer`` is anything other than ``HF08``.
- ``pipecapacity``: when the site has any surface other than water.
- ``runofftowater``: when the site has both water and other surfaces.

Loading, ``suews schema migrate`` and ``suews convert`` all stop on a file that
leaves out a value it needs, with a message such as ``Required field 'alt' is
missing``, and no upgraded file is written. Add the values for your site to the
original file and run the command again:

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml

To repeat an earlier run that relied on the old values, give them explicitly:
``lat`` 51.5, ``lng`` -0.13, ``alt`` 40 m, ``timezone`` 0, ``surfacearea``
10000 |m^2|, ``z`` 10 m, ``z0m_in`` 1 m, ``zdm_in`` 5 m, ``pipecapacity`` 100
and ``runofftowater`` 0. Some sites cannot use a ``z`` of 10 m: ``suews validate``
and ``suews run`` refuse it, for example, where the mean building height is 10 m
or more, or where ``zdm_in`` is close to 10 m or above. Give the real height of
the forcing data there; the results then differ from the earlier run.

.. _schema_dev28_stebbs_parameters_retired:

Upgrading to Schema 2026.6.dev28
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev28`` retires ``model.physics.stebbs.parameters`` (and its public
alias ``model.physics.stebbs.parameter_source``). The STEBBS kernel executes
YAML building parameters identically regardless of whether that switch was
written as ``default`` or ``provided``, so the setting had no physical effect.

- **Automatic migration**: ``suews schema migrate site.yml`` drops
  ``model.physics.stebbs.parameters`` or ``model.physics.stebbs.parameter_source``
  automatically and logs the removal. Files labelled with an older schema
  convert in memory on load, while files with no label or the current label
  reject both retired keys.
- **Legacy table conversion**: legacy Fortran table inputs with
  ``stebbsmethod = 1`` or ``2`` both convert to
  ``model.physics.stebbs.enabled: true`` (and export ``1`` when enabled).
- **Active STEBBS validation**: all STEBBS validation checks now run whenever
  ``model.physics.stebbs.enabled`` is ``true``. Because STEBBS is currently a
  development-mode feature, validate STEBBS-enabled configurations with
  ``suews validate --mode dev`` (or ``validate_config(..., mode="dev")`` in
  Python); default ``public`` mode rejects ``stebbs.enabled: true`` as a
  restricted feature. Under ``--mode dev``, physically inconsistent inputs
  remain blocking ``ERROR`` findings, whereas finite numeric scheduled heating
  setpoints :math:`\ge 30\,^\circ\mathrm{C}` and cooling setpoints
  :math:`\le 15\,^\circ\mathrm{C}` emit ``WARNING`` findings without blocking
  the ``config_runnable`` verdict.

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev27_stebbs_same_switches:

Upgrading to Schema 2026.6.dev27
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev27`` deprecates the four optional, nullable STEBBS optical-uniformity
switches under ``model.physics.stebbs``: ``same_albedo_wall``,
``same_albedo_roof``, ``same_emissivity_wall`` and ``same_emissivity_roof``.
They are scheduled for removal via ``yaml_upgrade`` at the next formal release.

- Omitting these keys or setting them to ``null`` or ``disabled``
  (``false``) is accepted without a deprecation ``FutureWarning``.
- Setting any of them explicitly to ``enabled`` (``true``) emits a
  ``FutureWarning`` and retains the existing vertical-layer optical-consistency
  check until removal.
- The ``2026.6.dev26`` -> ``2026.6.dev27`` step itself preserves all fields
  unchanged; running ``suews schema migrate site.yml`` without
  ``--target-version`` walks through ``2026.6.dev27`` and continues to the
  current installed schema (applying any later schema steps such as
  ``2026.6.dev28``). Any replacement automatic optical-consistency check
  belongs in the validator rather than under ``model.physics.stebbs``.

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev26_narp_trans_site:

Upgrading to Schema 2026.6.dev26
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev26`` removes the site property ``narp_trans_site``. SUEWS never
used it: the model only read it in two NARP longwave options (cloud fraction
estimated from incoming shortwave radiation) that no ``net_radiation`` setting
selects. Removing it changes no model output.

``suews schema migrate`` drops ``sites[*].properties.narp_trans_site`` and logs
each removal; nothing else needs to change:

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev25_strict_loader:

Upgrading to Schema 2026.6.dev25
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev25`` makes the loader read only the current schema:

- **Unknown keys refused everywhere**: every block of the configuration,
  including ``ref`` blocks, ``waterdist`` and the hourly and ten-minute
  profiles, now refuses a key it does not declare instead of ignoring it.
- **Older spellings refused**: ``SUEWSConfig.from_yaml`` and
  ``SUEWSConfig.from_dict`` no longer rename older field names or move
  older shapes (for example ``netradiationmethod``, flat STEBBS switches,
  ``model.control.forcing_file``, ``model.control.output_file``). The
  refusal names the key and its path.
- **Labelled older files still load**: a file whose ``schema_version`` is
  older than the installed schema is converted in memory with the
  converter's steps when it is loaded, and a one-line notice suggests
  ``suews convert`` to save the converted file.
- **Unlabelled files are read as current**: a file without
  ``schema_version`` that uses older names is refused; convert it once
  with the release that wrote it, as in
  :ref:`yaml_unsigned_release_configs`.
- **Unreadable labels refused**: a ``schema_version`` that no release used,
  or one newer than the installed SUEWS, is refused rather than guessed at.
- **Direct fraction written once**:
  ``sites[*].properties.spartacus.sw_dn_direct_frac`` is no longer accepted;
  give the direct shortwave fraction once, as
  ``model.physics.kdown_split_method.constant.sw_dn_direct_frac``. Earlier
  releases replaced the site value with the ``model.physics`` one whenever
  ``model.physics`` had a value, so converting an older file removes the site
  copy (moving it to ``model.physics.sw_dn_direct_frac`` first if
  ``model.physics`` had none) and the run uses the same value as before.

A file labelled ``2026.6.dev24`` that still used older spellings the dev24
loader accepted (for example ``netradiationmethod``) is converted on load as
above. To save it with the current names and label:

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev24_day_night_profile_scale:

Upgrading to Schema 2026.6.dev24
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev24`` aligns the population (``anthropogenic_emissions.heat.popprof_24hr``)
and human-activity (``anthropogenic_emissions.co2.profile_human_activity_24hr``)
24-hour profiles with the kernel's fixed ``[1.0, 2.0]`` night-to-day transition
scale (``1.0`` = night, ``2.0`` = day, values in between = transition; read raw
without normalisation):

- **Strict bounds**: both the Pydantic data model and the native
  Rust bridge now reject finite values below ``1.0`` or above ``2.0`` in
  ``popprof_24hr`` and ``profile_human_activity_24hr`` (values below ``1.0``
  previously produced negative daytime weights ``(x - 1)`` and could drive
  metabolic fluxes negative).
- **Updated default when omitted**: omitting either profile defaults to
  uniform ``1.0`` (night level) rather than the generic ``1/24`` hourly
  default. This held until ``2026.6.dev37``, which has
  :ref:`no default <schema_dev37_heat_values>` for them.
- **Shipped configurations updated**: the shipped sample and benchmark
  configurations replace the off-scale London QF profile (legacy ``661``/``662``)
  with the canonical ``[1.0, 2.0]`` legacy population (``801``/``802``) and UK
  human-activity (``55663``/``55664``) profiles.

``suews schema migrate`` leaves valid ``[1.0, 2.0]`` profiles untouched,
upgrades legacy uniform ``1/24`` defaults to uniform ``1.0``, replaces the
known shipped ``661``/``662`` profiles with ``801``/``802`` and
``55663``/``55664`` with explicit log notices, and raises ``YamlUpgradeError``
for custom out-of-range profiles so they can be rescaled explicitly:

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev23_lai_daily_increment:

Upgrading to Schema 2026.6.dev23
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev23`` updates modelled leaf area index (LAI) phenology to use daily
growing/senescence degree-day increments within fixed growth and senescence
seasons (reset before accumulation on DOY 15 and DOY 196 in the northern
hemisphere, swapped in the southern hemisphere), gating leaf-out and leaf-off
onset on ``gdd_base`` and ``sdd_base``:

- **Retune** ``lai_power`` **and onset thresholds**: coefficients calibrated for
  the legacy cumulative GDD/SDD formulation (for example
  ``growth_gdd: 0.001``) will under-drive seasonal canopy growth under the
  daily-increment equations. Set ``gdd_base`` (positive, K d), ``sdd_base``
  (negative, K d), ``base_temperature``, ``base_temperature_senescence``, and
  ``lai_power`` for the daily-increment formulation (the shipped sample uses
  ``base_temperature: 6.5``, ``base_temperature_senescence: 22.0``,
  ``gdd_base: 120.0``, ``sdd_base: -240.0``, and
  ``lai_power: (-0.02, 0.04, -1.0, 0.02)`` while keeping per-surface
  ``lai_min`` / ``lai_max`` envelopes).
- **Review the initial** ``sdd_id``: legacy configurations starting on 1 January
  with ``sdd_id: -450.0`` begin below ``sdd_base`` and will trigger immediate
  early-January senescence before the DOY 15 winter reset unless reset to
  ``0.0`` (matching the updated sample configuration).
- **Fields without effect**: ``gdd_full``, ``sdd_full`` and ``lai_type`` are ignored by
  the model kernel. ``lai_type`` was removed in ``2026.6.dev38`` (see
  :ref:`schema_dev38_unused_values`), ``gdd_full`` and ``sdd_full`` in
  ``2026.6.dev39`` (see :ref:`schema_dev39_unused_values`).

``suews schema migrate`` keeps the values in your file. For sites using modelled LAI,
it writes 0 (no threshold) for a ``gdd_base`` or ``sdd_base`` that is missing, and
logs an advisory:

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev22_building_layer_split:

Upgrading to Schema 2026.6.dev22
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev22`` removes the two facet-specific SPARTACUS optical properties
from the shared ``BuildingLayer`` schema so each lives only on its owning
facet model, and aligns their Pydantic defaults with the Rust bridge, sample
configuration, and legacy tables:

- ``roof_albedo_dir_mult_fact`` is declared exclusively on ``RoofLayer``
  (``sites[*].properties.vertical_layers.roofs[*]``, default ``1.0``).
- ``wall_specular_frac`` is declared exclusively on ``WallLayer``
  (``sites[*].properties.vertical_layers.walls[*]``, default ``0.0``).

Both owning fields take a number. An explicit ``null`` or ``{value: null}``
stops migration to ``2026.6.dev22`` or later with a ``YamlUpgradeError``, and
loading a file labelled with an older schema stops in the same way. In a file
with no label or the current label, it is an error only when ``net_radiation``
selects SPARTACUS, the one scheme that reads these fields. Legacy YAML files
carrying the ignored cross-facet keys (``roofs[*].wall_specular_frac`` or
``walls[*].roof_albedo_dir_mult_fact``) still load without them: a file
labelled with an older schema logs each removal, and a file with no label or
the current label gives a ``DeprecationWarning``. ``suews schema migrate``
drops them with an explicit log entry:

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev21_land_cover_sum_and_dst:

Upgrading to Schema 2026.6.dev21
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev21`` unifies three validation contracts across the configuration
pipeline and runtime engine handoff:

- **Land-cover surface fraction sum policy**: the unified validator (including
  ``suews validate --dry-run``), ``SUEWSConfig.validate_for_engine()``,
  and ``SUEWSSimulation.run()`` apply one limit to the sum of the seven ``sfr``
  values of each site. A sum within ``1e-6`` of ``1.0`` passes; any other sum
  is an error, as are fractions that are all zero, not finite or outside 0 to 1.
  When the sum is off by no more than ``1e-4``, the message normally gives the
  corrected value of one surface. Write that value in your file. Or run
  ``suews validate config.yml``, find the name after ``Accept as:`` in
  ``report_config.txt``, and run
  ``suews validate --accept "NAME" config.yml``, which writes a corrected copy,
  ``updated_config.yml``. ``--science-fixes apply`` makes this correction
  together with every other suggested change. Until 29 December 2026 SUEWS only
  warned about a difference between ``1e-6`` and ``1e-4``, whatever the schema
  of the file; a file that ran with that warning must be corrected before it
  runs again. Raw
  ``SUEWSConfig`` loading continues to accept off-sum configurations so callers
  can inspect or repair them before engine handoff.
- **Blocking half-specified daylight saving**: setting only one of
  ``anthropogenic_emissions.startdls`` or ``enddls`` is now a blocking Phase B
  error under ``--science-fixes suggest`` and ``--science-fixes off``. Under
  ``--science-fixes apply``, SUEWS fills only the missing bound when daylight
  saving applies to the site coordinates while preserving the supplied bound;
  sites without daylight saving remain a blocking error until the lone bound
  is removed.
- **Centralised required physics list**: all validation phases derive the
  required top-level and STEBBS physics switches from a single definition in
  ``supy.data_model.core.model``.

Upgrading through ``2026.6.dev21`` preserves surface fractions and
daylight-saving values unchanged and logs an advisory for any site with
off-sum land-cover fractions. A half-specified daylight-saving window stops
the upgrade to the installed schema, and no file is written: supply the missing
bound, or remove the lone one, and then migrate:

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev20_ten_minute_profile_keys:

Upgrading to Schema 2026.6.dev20
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev20`` aligns Python ``TenMinuteProfile`` (including
``HeatingSetpointProfile`` and ``CoolingSetpointProfile``) and Rust
``apply_day_profile_overrides`` step-key validation across the five 10-minute
STEBBS profiles (``building_archetype.profile_metabolism``,
``building_archetype.profile_setpoint_temperature_heating_air``,
``building_archetype.profile_setpoint_temperature_cooling_air``,
``stebbs.profile_flow_hot_water``, and ``stebbs.profile_appliance``).
Previously, Python coerced arbitrary keys via ``str(k)`` (accepting malformed
keys such as ``"+1"``, ``"0"``, ``"145"``, ``True``, or ``1.0`` and silently
overwriting canonical collisions such as ``"1"`` and ``"01"``), whereas Rust
rejected YAML integer keys ``1..144`` while also accepting ``"+1"`` and
silently overwriting duplicate slots.

Both layers now accept canonical strings ``"1"``..``"144"``, zero-padded
ASCII-digit strings (such as ``"01"`` or ``"0144"``), and plain integers
``1``..``144``, normalising them to canonical ``"1"``..``"144"`` strings while
strictly rejecting malformed keys and canonical collisions. Upgrading through
``2026.6.dev20`` rewrites valid non-canonical 10-minute profile keys to
canonical strings and reports any malformed or colliding keys explicitly:

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev19_irrigation_weekdays:

Upgrading to Schema 2026.6.dev19
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``2026.6.dev19`` aligns ``WeeklyProfile`` irrigation fields
(``sites[].properties.irrigation.daywat`` and ``daywatper``) with the
Sunday-first calendar convention used by legacy ``SUEWS_Irrigation.txt``
tables, ``df_state`` arrays (``0=sunday`` .. ``6=saturday``), and the Fortran
kernel. Earlier versions mapped ``monday`` to slot ``0`` and ``sunday``
to slot ``6``, shifting asymmetric weekday irrigation schedules by one day on
``df_state`` round-trips and legacy table conversions.

Existing YAML files remain structurally valid. Upgrading through
``2026.6.dev19`` does not rotate or alter weekday keys automatically, because a
YAML edited by hand may already carry the intended weekday names. Instead,
migration logs an advisory whenever a site defines an asymmetric ``daywat`` or
``daywatper`` schedule so users who converted from legacy
``SUEWS_Irrigation.txt`` tables under an earlier schema can verify that each
weekday holds the intended value:

.. code-block:: bash

   suews schema migrate site.yml

.. _schema_dev18_ehc_implicit:

Upgrading to Schema 2026.6.dev18
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

When ``model.physics.storage_heat`` selects EHC (``ehc``), ``2026.6.dev18``
defaults ``model.physics.ehc_surface_coupling`` to ``implicit`` rather than
``explicit``, solving each facet's linearised surface energy balance together
with backward Euler conduction. Four companion optional controls are added under
``model.physics``: ``control_ehc_stability`` (default ``off``),
``control_ehc_initial_profile`` (default ``true``),
``resistance_ehc_indoor_roof`` (default ``0.10`` m2 K W-1), and
``resistance_ehc_indoor_wall`` (default ``0.13`` m2 K W-1).

Existing EHC configurations that omit ``ehc_surface_coupling`` remain valid
and now run with implicit coupling. To retain the legacy explicit coupling and
boundary treatment, set ``model.physics.ehc_surface_coupling: explicit`` (other
storage heat methods ignore these fields). To migrate an older configuration to
the current installed schema:

.. code-block:: bash

   suews schema migrate site.yml

See :ref:`EHC coupling and heat diagnostics <outputs_ehc>` for boundary conditions, envelope initialisation, and
the seven diagnostics appended in output contract ``2.1.0``.

.. _schema_dev17_integer_doy:

Upgrading to Schema 2026.6.dev17
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Day-of-year windows for irrigation
(``sites[].properties.irrigation.ie_start``, ``ie_end``) and daylight saving
time (``sites[].properties.anthropogenic_emissions.startdls``, ``enddls``) now
require whole integers between ``1`` and ``366``, or ``null`` / omission when
disabled. Migration checks both windows, and so does loading a file labelled
with an older schema. Loading a file with no label or the current label always
checks the daylight-saving days, but checks the irrigation days only when
modelled irrigation is active (``water_use`` is ``modelled`` and at least one
``daywat`` flag is ``1``). Earlier versions declared float fields and could
silently truncate fractional values or turn invalid native inputs into zero.

Migrating through ``2026.6.dev17`` normalises exact whole-number floats such as
``86.0`` to ``86`` (preserving reference metadata) and leaves ``null``, empty
mappings (``{}``), and reference-only mappings (``{ref: ...}``) as disabled
windows. Fractional values (such as ``20.5``), explicit ``0``, booleans,
non-finite numbers, and integers outside ``1..366`` stop migration with the
affected site and field path so you can choose the intended calendar day
explicitly:

.. code-block:: console

   suews schema migrate site.yml --dry-run
   suews schema migrate site.yml

.. _schema_dev16_vegetation_senescence:

Upgrading to Schema 2026.6.dev16
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check the initial senescence degree days (``sdd_id``, in K d) under
``sites[].initial_states.evetr``, ``dectr`` and ``grass``. Earlier SuPy
versions could accept ``.nan``, ``.inf`` or ``-.inf`` and run with an
initial zero. Migration now identifies the site and vegetation type for
each invalid field. Recover the signed value for that site, vegetation
type and start date from its initial-condition or restart record. If the
intended initial value is zero, either supply ``0`` or omit that field.
When the initial value is unknown, obtain it before migrating the file.

For example, ``sites[0] (gridiv=27).initial_states.dectr.sdd_id`` identifies
the deciduous trees on grid 27. A finite scalar or a mapping such as
``{value: -450, ref: {desc: "archived start state"}}`` retains its value and
reference. This example describes a particular initial condition. Choose
the value for your own start date and vegetation. Water has no ``sdd_id``.

Keep a copy of the old input and check the migration before saving it:

.. code-block:: console

   suews schema migrate site.yml --dry-run
   suews schema migrate site.yml

The second command writes ``site.migrated.yml`` beside the original. An
invalid value stops both commands. Correct the named field in a working
copy and repeat the check. A successful migration preserves omission,
explicit zero and signed finite values. To reproduce an earlier run that
used a non-finite input, retain its original software version and input
alongside any corrected run.

.. _schema_dev15_drainage_coefficients:

Upgrading to Schema 2026.6.dev15
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev12`` covers water routing, schema ``2026.6.dev13``
removes fresh-run radiation memory (see :ref:`schema_dev13_radiation_memory`),
and schema ``2026.6.dev14`` removes the remaining continuation-only initial
states (see :ref:`schema_dev14_continuation_state`).
Upgrading a dev11, dev12, dev13 or dev14 file to dev15 applies those earlier
migrations before the drainage coefficient check. For a non-water land surface
with ``sfr > 0`` and ``drain_eq`` equal to 1, 2 or 3, both
``storage_drain_params.drain_coef_1`` and ``storage_drain_params.drain_coef_2``
must be supplied as finite numbers.
Previously an omitted coefficient silently reached the model as zero and could
change runoff and evaporation. A coefficient explicitly set to zero remains
valid; its meaning depends on the selected equation.

Loading a configuration and running after an in-memory mutation both check this
requirement. Python reports a missing coefficient on the first site's paved
surface as ``sites[0].properties.land_cover.paved.storage_drain_params.drain_coef_1``.
The standalone engine identifies the same surface by grid ID, for example
``sites[gridiv=1].properties.land_cover.paved.storage_drain_params.drain_coef_1``.
Water and zero-area surfaces can retain an omitted coefficient.

Before execution, every active non-water surface must also provide its
``storage_drain_params`` block. Sparse construction, loading, updates, annotation
and DataFrame round-trips may retain an omitted block, including when the area
is explicitly positive. They do not establish that the configuration can run.
An empty mapping or a block containing only reference metadata or nulls also
retains that incomplete status. Saving and reloading YAML preserves the
reference attached to a null value. Engine YAML/JSON export and execution
reject the unresolved block. DataFrame round-trips retain it as missing
values. Neither conversion invents zero coefficients.

Declared equations 1--3 with missing coefficients still fail configuration
validation. Their errors join the existing diagnostic report so unrelated input
defects remain visible and requested annotated YAML is still produced.
Native resolved YAML must give ``sfr`` for each configured land surface;
omission is not evidence of zero area.

``drain_eq`` is an integer field. Whole-number floats such as ``3.0`` remain
accepted; active-surface native input and mutable handoff now reject fractions,
including near-integers. Previously native input could pass ``3.5`` through to
Fortran, which truncates it with ``INT`` and executes equation 3. This could
bypass an exact-selector coefficient check. The loader now reports the selector
path before the kernel is called, without rounding or choosing an equation.

This change does not assign scientific meaning to integer selectors outside
1, 2 and 3, or turn ``0`` into a supported no-drainage option. Their existing
transport is retained; a wet run with such a selector is not established as
valid. Explicit zero coefficients retain their existing acceptance: for example,
a zero exponent in equation 3 gives a constant rate before the existing water
availability cap. No new default or sign restriction is introduced. The storage
capacity fallback from ``store_max`` when ``store_cap`` is omitted is unchanged.

With schema dev15 or later installed, upgrade an older versioned file (dev11,
dev12, dev13 or dev14, or dev15 on a newer installation) to the installed
schema beside its original. For a file named ``site.yml``, confirm that the
first command wrote ``site.migrated.yml``, then check the saved configuration:

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml --format json

On a dev15 installation, a file already at ``2026.6.dev15`` needs no
migration, and ``suews schema migrate`` writes no copy; validate ``site.yml``
directly. The validation command checks current water-routing,
radiation-memory, continuation-state and drainage requirements (along with
any later-schema checks on newer installations). It always checks against the
installed schema: a file labelled with an older version is converted in memory
first, and then gets the same checks. If it cannot be converted, the report says
why. A missing active runoff fraction, for example, is reported for the older
file as it is for a current one; ``suews schema migrate`` stops at the same fault
and writes no copy.

Migration preserves supplied coefficients, including legacy ``storedrainprm``
input and reference metadata. For a declared equation 1, 2 or 3, a missing or
null required coefficient stops migration with its path: supply the input and
retry. When the entire block is absent, migration preserves that omission, and
the ``suews validate --dry-run`` command above reports the missing block. Before
running that site, supply ``storage_drain_params`` on each active non-water
surface. Supplied malformed values remain subject to load-time validation.

.. _schema_dev12_water_routing:

Runoff from paved and building surfaces in schema 2026.6.dev12
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Check the ``waterdist`` blocks under ``sites[*].properties.land_cover.paved``
and ``sites[*].properties.land_cover.bldgs`` if you use runoff from earlier
simulations. Some YAML files retain a zero in the unused ``to_soilstore``
column from a legacy routing table. Older versions read this zero in place
of ``to_runoff``. A simulation could finish successfully while sending too
little water to runoff. Schema ``2026.6.dev12`` uses the runoff fraction you
supplied.

For example, these are three entries from a paved-surface routing block.
The other five applicable destinations each receive zero in this example.

.. code-block:: yaml

   to_runoff: 0.98
   to_grass: 0.02
   to_soilstore: {value: 0.0}  # unused on paved surfaces

The intended split is 98% to runoff and 2% to grass. On a sample day with
11.2 mm of rain, the older reader produced 3.589 mm of grid runoff with
all three lines present. Removing only the unused last line gave 8.416 mm.
The missing 4.827 mm also appeared as a deficit in the grid water balance.
With the corrected reader, both files give 8.416 mm and the balance closes.
The size of the difference at another site depends on its surface fractions,
drainage and weather.

When you migrate from dev11 to dev12, check the following changes in each
non-water surface's ``waterdist`` block. Migration removes an explicit numeric
zero from a surface's route to itself (for example, ``grass.to_grass``), from
``to_soilstore`` on ``paved`` and ``bldgs``, and from ``to_runoff`` on
``evetr``, ``dectr``, ``grass`` and ``bsoil``. These rules also apply to
wrapped zeros such as ``{value: 0.0}``. A non-zero fraction in any of these
destinations causes migration to report the site, surface and field to correct.

Migration keeps all fractions for applicable destinations, including zero.
In the paved example above, the migrated file keeps ``to_runoff: 0.98``
and ``to_grass: 0.02``. A paved surface with a genuine zero runoff fraction
also keeps that zero. See :ref:`waterdist_yaml_rules` for the applicable
destinations and the rules for zero-area surfaces.

The following commands apply to an installation using schema dev12 or later;
each migration brings the file up to the installed schema before validation.
Choose the command from the version recorded at the top of your YAML file.
Keep the converted copy beside the original so relative forcing paths still
point to the same files. Use a fresh output filename when you repeat a
conversion, so a file left by an earlier run cannot be mistaken for its result.

**The file says** ``schema_version: 2026.6.dev11``. The first command
upgrades ``site.yml`` to the installed schema (including the dev12
water-routing step) and writes ``site.migrated.yml``. Confirm that this new
file exists. The migration summary can say ``Needs review`` even after
writing it. Read the diagnostics and run the second command to check the
saved configuration:

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml --format json

**The file has no schema version.** When the version cannot be inferred,
``suews schema migrate`` exits with an error, creates no copy and asks for the
source version. Loading or validating the original directly reads it as the
current schema, so it is refused if it still has a field under an older name or
in an older place, for example
:ref:`the site air temperatures (dev32) <schema_dev32_site_air_temperatures>`.
If it does load, SUEWS uses the supplied runoff fraction. Inspect paved
and building ``waterdist`` blocks for the unused ``to_soilstore`` zero.
To create a versioned copy, check the release or schema
that produced the file in your run records. For example, if it was written
with ``2026.6.dev11``, use the explicit source version below. The converter
writes the current schema of the installed software. Substitute the actual
source version if it differs from this example.

.. code-block:: bash

   suews convert -i site.yml -o site.migrated.yml --from 2026.6.dev11
   suews validate --dry-run site.migrated.yml --format json

**The file already says** ``schema_version: 2026.6.dev12``. On a dev12
installation, the file is already at the installed schema and
``suews schema migrate`` writes no copy; validate the original directly:

.. code-block:: bash

   suews validate --dry-run site.yml --format json

On a newer installation, validating the original directly converts it in
memory and adds a warning that its schema is older. To save a copy in the
installed schema, migrate ``site.yml``, confirm that ``site.migrated.yml`` was
written, and validate the migrated copy:

.. code-block:: bash

   suews schema migrate site.yml
   suews validate --dry-run site.migrated.yml --format json

On installations newer than dev12, migration to the installed schema can
also stop on later-schema checks for
:ref:`radiation memory (dev13) <schema_dev13_radiation_memory>`,
:ref:`continuation state (dev14) <schema_dev14_continuation_state>`,
:ref:`drainage coefficients (dev15) <schema_dev15_drainage_coefficients>`,
:ref:`vegetation senescence (dev16) <schema_dev16_vegetation_senescence>`,
:ref:`integer day-of-year windows (dev17) <schema_dev17_integer_doy>`,
:ref:`ten-minute profile keys (dev20) <schema_dev20_ten_minute_profile_keys>`,
:ref:`half-specified daylight saving (dev21) <schema_dev21_land_cover_sum_and_dst>`,
:ref:`null roof and wall fields (dev22) <schema_dev22_building_layer_split>`,
:ref:`24-hour profiles (dev24) <schema_dev24_day_night_profile_scale>`,
:ref:`unknown keys and direct fractions that differ between sites (dev25) <schema_dev25_strict_loader>`,
:ref:`site properties left out (dev29) <schema_dev29_site_values>`,
:ref:`the retired AnOHM method (dev30) <schema_dev30_anohm_retired>`,
:ref:`two different values of a site air temperature (dev32) <schema_dev32_site_air_temperatures>`,
:ref:`option codes without a method (dev33) <schema_dev33_named_options>`,
:ref:`land cover values left out (dev35) <schema_dev35_land_cover_values>`,
:ref:`vegetation values left out (dev36) <schema_dev36_vegetation_values>`
and :ref:`values of buildings, heat, traffic and layers left out (dev37) <schema_dev37_site_values>`.

Check each site and surface named in a validation error. An inapplicable
non-zero fraction needs a decision about where that water should go. Within
a supplied routing block, all seven applicable fractions must be present
and sum to one on a surface with positive area. A surface with zero area can
leave destinations unspecified until it becomes active. See the
:ref:`complete routing example and list of destinations <waterdist_yaml_rules>`.

To reproduce an archived calculation, keep the original YAML, forcing and
software version together. Changing the schema label alone cannot restore
the old reader. To assess the effect on a study, run the migrated copy with
the same forcing and dates and compare daily sums of runoff (``RO``, mm)
for each grid, alongside the water balance.

.. _schema_dev11_soil_parameters:

Upgrading to Schema 2026.6.dev11
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev11`` requires ``soil_depth``, ``soil_store_capacity`` and
``saturated_hydraulic_conductivity`` on every active (``sfr > 0``) non-water
surface (``paved``, ``bldgs``, ``evetr``, ``dectr``, ``grass`` and ``bsoil``)
in configurations loaded from YAML or a dict. Leaving any of them out or
setting it to ``null`` now stops loading with an error naming the site,
surface and field, and supplying ``soil_depth`` as ``0`` on an active
non-water surface with positive ``soil_store_capacity`` is also refused. The
Rust bridge enforces the same requirements on resolved engine YAML. Inactive
surfaces (``sfr == 0``) and ``water`` are exempt, and ``soil_depth`` of ``0``
remains permitted when ``soil_store_capacity`` is ``0``.

Previously, an omitted or null soil parameter reached the water-balance kernel
as ``0.0`` via the Rust bridge. Run the converter to upgrade an older YAML:

.. code-block:: bash

   suews convert -i old.yml -o new.yml --from 2026.6.dev10

The migration from ``2026.6.dev10`` preserves valid supplied soil parameters
and reference metadata and leaves inactive (``sfr == 0``) and ``water``
surfaces untouched. When ``soil_depth`` is missing, ``null``, or explicitly
supplied as ``0`` on an active non-water surface with positive
``soil_store_capacity``, migration stops without writing an output file and
reports each affected site and surface: using ``0.0`` for ``soil_depth``
under positive soil capacity breaks wet-day soil water balance. Supply a
positive ``soil_depth`` (in mm) for each reported surface and re-run the
converter. Other missing or ``null`` soil parameters on active non-water
surfaces (including ``soil_depth`` when ``soil_store_capacity`` is ``0`` or
omitted) are written explicitly as ``0.0`` while preserving reference
metadata.

.. _schema_dev10_storage_capacity:

Upgrading to Schema 2026.6.dev10
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

In a surface's ``storage_drain_params``, the model now reads the current water
storage capacity from ``store_cap``. Earlier versions read ``store_max`` even
when a different capacity was supplied. For example, with ``store_max`` of
0.48 mm and ``store_cap`` of 2.0 mm, threshold drainage (``drain_eq`` 1) now
uses 2.0 mm. This change can also affect evaporation method 1 and the building
surface under EHC with facets.

Run the converter to update the version recorded in the file:

.. code-block:: bash

   suews convert -i old.yml -o new.yml --from 2026.6.dev9

The upgrade retains both explicit values, including zero, and their references.
If the capacity was omitted, it stays omitted and follows the current maximum.
To reproduce an earlier run that used unequal values, start from the configuration
with ``store_cap`` set to the former ``store_max`` value.

.. _schema_dev9_soil_migration:

Upgrading to Schema 2026.6.dev9
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``soil_moisture_deficit`` becomes ``soil_moisture`` with the options
``modelled`` and ``observed``. Gravimetric observations, method 2 in older
files, are no longer an option.
For modelled configurations, run:

.. code-block:: bash

   suews convert -i old.yml -o new.yml --from 2026.6.dev8

Alternatively run ``suews schema migrate old.yml`` to upgrade through
``2026.6.dev9`` to the current installed schema. Inactive legacy observation
blocks are removed with a logged reason. Current observation blocks are
preserved. A second upgrade is a no-op.

Active legacy observations (method 1 or 2 in the older file) are converted
together with their ``xsmd`` forcing, by the same command with ``--forcing``:

.. code-block:: bash

   suews convert -i old.yml -o new/config.yml \
       --forcing old_forcing.txt --forcing-output new/forcing.txt \
       --manifest new/conversion.json --layer-top 0 --layer-depth <metres> --dry-run

The YAML must first carry ``soil_field_capacity`` on every contributing
surface (see below), and the observed series must be gap-free; the steps are in
:ref:`units_migration_observed_soil`. Without ``--forcing`` the upgrade fails
before writing an output configuration and prints this command. Historical
``depth`` is not assumed to be a layer thickness: it is replaced by
``--layer-depth`` (recorded in the manifest) unless
``--legacy-depth-is-thickness`` confirms it, in which case its millimetres
convert to metres. Density converts from grams to kilograms per corresponding
cubic unit (factor 1000). References are retained. The Python API is
``supy.util.converter.yaml_upgrade.upgrade_soil_observation``.

``smcap`` is retired because deficits use the configured model soil store.
``soil_store_capacity`` is available water capacity, while the new per-surface
``soil_field_capacity`` specifies volumetric water content at field capacity.
For each positive-area non-water surface, require
:math:`1000\,\theta_{fc}\,d \ge C`, with depth in metres and capacity in
kilograms per square metre. Observation top must be zero and thickness must
match every contributing soil depth within an absolute tolerance of one
micrometre. Modelled runs require no observation metadata or field capacity.

.. _schema_dev8_snowalb_null:

Upgrading to Schema 2026.6.dev8
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev8`` no longer accepts a null initial snow albedo. A
configuration with

.. code-block:: yaml

   initial_states:
     snowalb:
       value: null

(or ``snowalb: null``) stops loading with an error naming the field. Leave
``snowalb`` out to use its default, 0.5.

Earlier ``suews validate --science-fixes apply`` runs wrote that null for a
site whose run starts in summer or in the tropics; validation now removes the
key instead. The migration from ``2026.6.dev7`` drops a null ``snowalb`` and
keeps any value you gave, so such a file loads again after
``suews convert``. This changes the initial albedo from the former effective
0.0 to the documented default 0.5. With no initial snowpack, the model resets
albedo to zero and the short sample output is unchanged. With non-zero initial
snowpack, albedo evolves from the new starting value: radiation and energy
fluxes can change with snow enabled. Snow-albedo output can also change with
snow disabled, because the albedo update checks snowpack rather than the snow
switch. The separate snow-off behaviour is not repaired by this migration.

The same migration replaces a null vegetation ``sdd_id`` (under
``initial_states``) or water ``flowchange`` (under
``properties.land_cover.water``) with an explicit 0.0, preserving their former
effective values.
This also repairs vegetation-free files emitted by the older table converter.
Non-null values and reference metadata are retained.

.. _schema_dev7_co2_point_source:

Upgrading to Schema 2026.6.dev7
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev7`` requires the CO2 point source whenever the emissions
method adds it to the CO2 flux, that is, whenever the ``co2`` block under
``model.physics.emissions`` names a ``biogenic`` method. Give ``0`` for a site
without a point source:

.. code-block:: yaml

   sites:
     - properties:
         anthropogenic_emissions:
           co2:
             emission_co2_point_source:
               value: 0.0

A configuration loaded from YAML that leaves it out now stops with an error
naming the site. Without a ``biogenic`` method the model discards the CO2 flux,
so the point source is not used and stays optional.

Before this schema a missing point source reached the model as 0. The
migration from ``2026.6.dev6`` writes that ``0.0`` explicitly wherever the
point source is absent or null and keeps any value you gave, so an upgraded
configuration produces the same output. Upgrade with ``suews convert``.

.. _schema_dev6_provisional_output:

Upgrading to Schema 2026.6.dev6
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev6`` adds ``include_provisional`` under
``model.control.output``. Output groups whose variables may still change
between releases (``BEERS``, ``EHC``, ``NHood``, ``SPARTACUS`` and
``STEBBS``) are now written to text or streamed output only when it is
``true``:

.. code-block:: yaml

   model:
     control:
       output:
         groups: [SUEWS, DailyState, BEERS]
         include_provisional: true

Saving such a group emits a warning. A configuration that lists one of these
groups without the switch still loads, with a warning, but saving that group
stops with an error. For an in-memory run, pass ``include_provisional=True``
to :meth:`~supy.SUEWSOutput.save` or :meth:`~supy.SUEWSSimulation.save` instead.
For streamed output, set the configuration switch before calling
:meth:`~supy.SUEWSSimulation.run`, because that call writes the files.

The ``2026.6.dev5`` -> ``2026.6.dev6`` step leaves content unchanged and
does not turn the switch on; add it yourself if you rely on one of these
groups. ``suews convert`` applies the registered content migrations through
to the current schema and stamps the output with that version.
Default output groups and non-streaming Parquet output are unchanged.

.. _schema_dev5_shortwave_migration:

Upgrading to Schema 2026.6.dev5
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev5`` renames the shortwave splitting selector to ``perez``.
The previous text selector is no longer accepted when loading a configuration.
Use the schema converter to update an older YAML before loading it:

.. code-block:: bash

   suews convert -i old.yml -o current.yml

The ``2026.6.dev4`` -> ``2026.6.dev5`` migration step rewrites the retired
text selector in both bare and ``value``-wrapped forms under
``model.physics.kdown_split_method``. It preserves reference metadata and
all other settings. The method and its calculations are unchanged, and a file
that selects another method or leaves the option out needs no change in this
step. ``suews convert`` then continues through the migration
chain and stamps the output with the current schema version. Merely changing
the version stamp does not rename the old selector.

The new ``reindl`` option is opt-in and needs no additional
inputs. See :ref:`shortwave_partition` for both splitting methods.

Upgrading to Schema 2026.6.dev4
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev4`` adds optional shading and space-heating controls under
``sites[*].properties.stebbs``:

- ``internal_shading`` defaults to ``0`` (off); ``1`` enables constant shading
  and ``2`` enables shading when both temperature and radiation thresholds
  are met.
- ``reduction_factor_shading`` is the retained fraction of transmitted solar
  gain. It must be supplied explicitly for modes ``1`` and ``2``.
- ``temperature_threshold_shading`` (degrees Celsius) and
  ``radiation_threshold_shading`` (W |m^-2|) must both be supplied explicitly for
  mode ``2``.
- ``destination_waste_heat`` defaults to ``0`` (indoor air); ``1`` directs
  space-heating system losses outdoors.
- ``fraction_convective_heating`` defaults to ``1.0`` (all useful heating to
  indoor air). The remainder is split equally between indoor mass and the
  internal wall; with no opaque wall, indoor mass receives the remainder.

Internal shading is represented using a simplified effective solar-heat-gain
multiplier, rather than an explicit thermal and optical model of a blind.
When shading is active, the window-transmitted solar gain is multiplied by
``reduction_factor_shading``. The retained gain is applied to the indoor
thermal mass and subsequently exchanged with the indoor air and other
surfaces through the existing heat-transfer processes.

A value of ``1`` leaves the gain unchanged, while ``0`` removes this
contribution entirely. The excluded fraction is not separately represented
as blind absorption, reflection or heat release into the room. The
multiplier should therefore represent the effective reduction in net indoor
solar heat gain, rather than the blind's optical transmittance alone.

Shading does not currently modify the daylight factor used by the
electric-lighting control.

Existing YAMLs require no new values. The migration preserves their content
and any explicitly supplied controls, updating only the schema marker.
These defaults preserve the previous control settings; they do not undo
physics corrections in the model code.

Upgrade a ``2026.6.dev3`` YAML with:

.. code-block:: bash

   suews schema migrate your_config.yml

Upgrading to Schema 2026.6.dev3
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev3`` completes the naming-convention sweep for the
``sites[*].properties.anthropogenic_emissions.co2`` section. The migration
renames fourteen YAML keys while preserving their values:

.. list-table:: CO2 parameter renames
   :header-rows: 1

   * - Previous key
     - Current key
   * - ``co2pointsource``
     - ``emission_co2_point_source``
   * - ``ef_umolco2perj``
     - ``emission_factor_co2_fuel``
   * - ``enef_v_jkm``
     - ``emission_factor_energy_vehicle``
   * - ``fcef_v_kgkm``
     - ``emission_factor_co2_vehicle``
   * - ``frfossilfuel_heat``
     - ``fraction_fossil_fuel_heating``
   * - ``frfossilfuel_nonheat``
     - ``fraction_fossil_fuel_non_heating``
   * - ``maxfcmetab`` / ``minfcmetab``
     - ``emission_co2_metabolism_max`` / ``emission_co2_metabolism_min``
   * - ``maxqfmetab`` / ``minqfmetab``
     - ``emission_heat_metabolism_max`` / ``emission_heat_metabolism_min``
   * - ``trafficrate``
     - ``traffic_rate``
   * - ``trafficunits``
     - ``type_traffic_rate``
   * - ``traffprof_24hr``
     - ``profile_traffic_24hr``
   * - ``humactivity_24hr``
     - ``profile_human_activity_24hr``

``type_traffic_rate`` keeps the existing numeric values: ``1`` selects a
per-area traffic rate and ``2`` selects a per-capita rate. The point-source
input is a whole-grid CO2 emission expressed as kg C |day^-1|; the
metabolic inputs are per capita. Legacy ``df_state`` column names do not
change.

Upgrade a ``2026.6.dev2`` YAML with:

.. code-block:: bash

   suews schema migrate your_config.yml

Upgrading to Schema 2026.6.dev2
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev2`` adds the opt-in
``model.physics.storage_heat: dyohm_building`` selector. This method uses
DyOHM to determine the building storage heat flux only. Other land-cover
surfaces continue to use ordinary OHM, and DyOHM surface temperatures are not
passed back to the radiation calculation.

Existing ``2026.6.dev1`` YAMLs do not need content edits for this step
because the new selector is optional. The following command migrates to
the current schema and stamps ``schema_version`` with that version:

.. code-block:: bash

   suews schema migrate your_config.yml

Upgrading to Schema 2026.6.dev1
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.6.dev1`` is a development schema for the
SPARTACUS direct/diffuse benchmark work. It extends the ``2026.5``
surface with default-backed controls:

- ``model.physics.kdown_split_method`` selects forcing-provided,
  constant-fraction, or Perez-based direct/diffuse shortwave
  partitioning. The constant split value is nested with the constant
  selector, for example:

  .. code-block:: yaml

     model:
       physics:
         kdown_split_method:
           constant:
             sw_dn_direct_frac: 0.45

  This value moved from the per-site
  ``sites[*].properties.spartacus.sw_dn_direct_frac`` location to the
  model-global ``model.physics`` selector. Converting a file labelled with
  an older schema (``suews convert``, or loading it, which converts in
  memory) copies matching per-site values into the model-owned value when
  the new field is absent, while distinct per-site values raise a
  ``multiple distinct values`` error and must be reconciled to one shared
  value before upgrading. From ``2026.6.dev25`` a per-site value in a
  current or unlabelled file is refused; give it under ``model.physics``.
- ``sites[*].properties.spartacus`` gains forest-column stream and
  vegetation-region settings:
  ``n_stream_lw_forest``, ``n_stream_sw_forest`` and
  ``n_vegetation_region_forest``.
- ``sites[*].properties.vertical_layers.veg_ext`` optionally overrides
  the vegetation extinction coefficient per vertical layer; ``-999``
  keeps the LAI-derived behaviour.

Existing ``2026.5`` YAMLs do not need content edits for this step because
all new fields have defaults. The following command migrates to the
current schema and stamps ``schema_version`` with that version:

.. code-block:: bash

   suews schema migrate your_config.yml

Upgrading to Schema 2026.5
~~~~~~~~~~~~~~~~~~~~~~~~~~

Schema ``2026.5`` is the YAML schema shipped with release ``2026.6.5``.
It collapsed the ``2026.5.dev1`` .. ``2026.5.dev14`` development cycle
into a single released label: in release ``2026.6.5``, one
``(2026.4 -> 2026.5)`` handler applied the union of every dev-cycle
delta in order, and current migrations from ``2026.4`` apply that union
on the way to later schemas. Upgrading from ``2026.4`` (shipped with
2026.4.3) brings the following user-visible changes:

- **Fused field names to snake_case**: for example
  ``netradiationmethod`` -> ``net_radiation_method``, ``soildepth`` ->
  ``soil_depth``, ``baset`` -> ``base_temperature``, ``crwmax`` ->
  ``water_holding_capacity_max``, and 55 more across the model-physics,
  surface, LAI, vegetation and snow blocks.
- **ModelPhysics selector renames**: the ``_method`` /
  ``_model`` suffixes are dropped and domain abbreviations expanded,
  giving ``net_radiation``, ``storage_heat``, ``emissions``,
  ``stability``, ``water_use``, ``roughness_sublayer``,
  ``frontal_area_index`` and ``surface_conductance``.
- **STEBBS YAML fully snake_case**: the
  PascalCase exception is retired (124 renames across
  ``building_archetype``, ``stebbs`` and ``snow``), and the hot-water
  subsystem is unified under ``hot_water_*`` (the opaque ``dhw_*``
  prefix is dropped). For example ``WallThickness`` ->
  ``wall_thickness``, ``DHWWaterVolume`` -> ``hot_water_volume``.
- **Naming-convention reorder**: field names are
  reordered quantity-first
  (``wall_external_thickness`` -> ``thickness_wall_outer``), the
  ``archetype_*`` namespace prefix is applied to whole-archetype fields
  (``building_name`` -> ``archetype_name``), and ``building_type`` is
  dropped.
- **Control block restructure** (``model.control``):
  ``model.control.forcing_file`` -> ``model.control.forcing.file`` and
  ``model.control.output_file`` -> ``model.control.output`` (inner
  ``path`` -> ``dir``; the legacy ``output_file: "name.txt"`` string
  form is removed). Per-land-cover ``lai_<surface>`` /
  ``wuh_<surface>`` forcing columns are now accepted.
- **STEBBS physics nested**: the flat ``model.physics`` STEBBS
  switches fold under ``model.physics.stebbs`` (``stebbs.enabled`` +
  ``stebbs.parameters``; ``capacitance``, ``setpoint``,
  ``same_albedo_*`` and ``same_emissivity_*`` move at their leaf
  names).
- **Frontal area index selector** (``frontal_area_index``): reduced to ``observed``
  / ``modelled``; the ``provided``, ``use_provided`` and
  ``simple_scheme`` aliases are retired.

For a file that carries ``schema_version: 2026.4``, run the migrator
without ``--target-version`` to apply these changes and continue through to
the current schema (see :ref:`yaml_schema_migrations` for supported
explicit targets):

.. code-block:: bash

   suews schema migrate your_config.yml

The 2026.4.3 sample configuration, and files derived from it, carry no
``schema_version``; content-based inference can detect unambiguous files, or
you can name the release explicitly (see :ref:`yaml_unsigned_release_configs`):

.. code-block:: bash

   suews convert -i your_config.yml -o your_config.migrated.yml --from 2026.4.3

For a combined legacy-table-plus-schema upgrade, use ``suews convert``,
which runs the table conversion first and then walks the schema chain
to the current schema and stamps the output with that version.

The handler logs every field rename and drop via
``[yaml-upgrade]   renamed 'old' -> 'new'`` (and a human-readable
reason on each drop), so you can audit and reconstruct intent. A file
labelled with an older schema loads by being converted in memory with a
notice; from schema ``2026.6.dev25`` the loader itself no longer accepts
the legacy spellings (see :ref:`schema_dev25_strict_loader`), so YAMLs that
round-trip through the migrator come out in the new spellings. Bridge
DataFrame / Fortran column names are unchanged, so there is **no
model-output change** versus ``2026.4.3``.

Upgrading to Schema 2026.4 (SUEWS 2026.4.3)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Upgrading from ``2026.1`` (shipped with 2026.1.28) or earlier applies
the following deltas:

- ``DeepSoilTemperature`` -> ``AnnualMeanAirTemperature``
  (rename; user-supplied value preserved).
- ``MinimumVolumeOfDHWinUse`` and ``MaximumVolumeOfDHWinUse`` dropped;
  DHW volume is no longer bounded in the config. Any values
  present in your YAML are discarded with a logged reason.
- STEBBS setpoint fields split: the scalar
  ``HeatingSetpointTemperature`` and ``CoolingSetpointTemperature``
  continue to work, but are now gated on
  ``model.physics.setpointmethod``. When the profile branch is
  selected, use the new ``HeatingSetpointTemperatureProfile`` and
  ``CoolingSetpointTemperatureProfile`` siblings.
- New daylight-control and lighting/metabolism fields are available
  as optional additions -- they default to sensible values if absent. From
  ``2026.6.dev37``, ``power_density_lighting`` has no default and is needed
  :ref:`with STEBBS on <schema_dev37_building_values>`.

For a file that carries ``schema_version: "2025.10"``, ``"2025.11"``,
``"2025.12"`` or ``"2026.1"``, apply these changes and continue through to the
current installed schema by omitting ``--target-version``:

.. code-block:: bash

   suews schema migrate your_config.yml

The sample configurations shipped with 2025.10.15, 2025.11.20 and 2026.1.28,
and files derived from them, carry no ``schema_version``; content-based
inference detects unambiguous files automatically, or you can name the release
explicitly (see :ref:`yaml_unsigned_release_configs`). The 2025.10.15 sample
also fits 2025.11.20, so it always needs ``--from 2025.10.15``. For example:

.. code-block:: bash

   suews convert -i your_config.yml -o your_config.migrated.yml --from 2026.1.28

To stop at the historical ``2026.4`` schema (for example, to target SUEWS
2026.4.3 from a file that carries ``schema_version: "2025.10"``, ``"2025.11"``,
``"2025.12"`` or ``"2026.1"``), pass ``--target-version`` explicitly. For an
unlabelled file from an earlier release, add ``--from <release tag>`` (such as
``--from 2026.1.28``) to that command so the migrator knows the source shape.
The written file says ``schema_version: '2025.12'``, the label that SUEWS
2026.4.3 used for this schema.

.. code-block:: bash

   suews schema migrate your_config.yml --target-version 2026.4

Pinning an older ``--target-version`` emits a warning and writes a historical
schema file that may fail validation or engine load on newer SUEWS
installations (see :ref:`yaml_schema_migrations` for supported explicit
targets).

Upgrading to Schema 2026.1 (SUEWS 2026.1.28)
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Landed with the STEBBS clean-up. The ``"2025.10"`` lineage label identifies the
2025.10.15 shape and ``"2025.11"`` identifies the 2025.11.20 shape; both are
distinct from the historical ambiguous ``"2025.12"`` file label written by
2026.1.28 and 2026.4.3 (and ``"0.1"`` written by 2025.10.15 and 2025.11.20). If
you are moving from the ``"2025.10"`` or ``"2025.11"`` shape (2025.10.15 or
2025.11.20):

- Building archetype wall/roof fields: ``Wallx1`` ->
  ``WallOuterCapFrac`` and ``Roofx1`` -> ``RoofOuterCapFrac``. In a
  2025.10.15 file there are no ``Roof*`` fields: ``Wallx1`` and the other
  ``Wall*`` construction properties (thickness, conductivity, density,
  heat capacity, emissivities, transmissivity, absorptivity,
  reflectivity, convection coefficients and initial surface
  temperatures) each describe walls and roof together. The ``"2025.10"``
  upgrade copies ``Wallx1`` to both ``WallOuterCapFrac`` and
  ``RoofOuterCapFrac`` (when ``Roofx1`` is absent) with an explicit
  ``[yaml-upgrade]`` log line; the remaining ``Wall*`` properties carry
  to the wall fields only, and the
  two initial surface temperatures are removed with the other
  runtime-state slots below. From ``2026.6.dev37`` the roof values have no
  default: with STEBBS on, add them to your file before you migrate it, as
  described :ref:`for schema dev37 <schema_dev37_site_values>`.
- Initial temperature fields renamed: ``IndoorAirStartTemperature`` ->
  ``InitialIndoorTemperature``; ``OutdoorAirStartTemperature`` ->
  ``InitialOutdoorTemperature``.
- ``DHWVesselEmissivity`` removed -- the vessel emissivity is now
  derived internally rather than carried in the config.
- Runtime-state view-factor and temperature slots removed from user
  YAML (they were never user-tunable).
- STEBBS hourly profiles added for setpoints, appliance, occupants and
  hot water. Existing configs that omit them continue to
  work; the profiles default to previous scalar behaviour.

For a file that carries ``schema_version: "2025.10"`` or ``"2025.11"`` (or a
file labelled ``"0.1"`` or ``"2025.12"`` whose content uniquely identifies its
source release), apply these changes together with the later schema updates in
one pass by running the migrator without ``--target-version``:

.. code-block:: bash

   suews schema migrate your_config.yml

The sample configurations shipped with 2025.10.15 and 2025.11.20, and files
derived from them, carry no ``schema_version``; content-based inference detects
unambiguous files automatically, or you can name the release explicitly (see
:ref:`yaml_unsigned_release_configs`). The 2025.10.15 sample also fits
2025.11.20, so it always needs ``--from 2025.10.15``. For example:

.. code-block:: bash

   suews convert -i your_config.yml -o your_config.migrated.yml --from 2025.11.20

If you need a configuration for SUEWS 2026.1.28, use that release's
documentation and sample configuration; ``suews schema migrate`` has no
route to ``2026.1`` and cannot migrate configurations to an older schema
(see :ref:`yaml_schema_migrations` for supported explicit targets).

Preserving Your Values Through Renames
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The rename handlers preserve the user's value. When both the old and
the new name of a renamed key are present in the same block (for example after
a partial hand edit), loading and migration stop with an error that names both
keys. Remove the old one and run the command again. A setting that moved to
another block can instead be accepted in both places, and some old copies are
then dropped in favour of the new one; the migration log names each of them.

For a dry-run that shows every rename and drop without writing the
upgraded file, pass ``--dry-run``:

.. code-block:: bash

   suews schema migrate your_config.yml --dry-run

Troubleshooting
~~~~~~~~~~~~~~~

**Common Issues and Solutions:**

1. **Could not detect version. Use -f to specify.**

   - Ensure you pass the ``RunControl.nml`` file with ``-i`` and that the tables it points to exist
   - Check that your SUEWS table files are present
   - Specify the source version explicitly with ``-f``

2. **Table files are not found**

   - Verify that all required SUEWS table files are present
   - Check the ``FileInputPath`` setting in ``RunControl.nml``
   - Ensure files are in the expected directory structure

3. **Profile errors**

   - The converter automatically creates missing profiles
   - Use ``--no-profile-validation`` to skip this step if needed
   - Check that profile IDs in tables match those in ``SUEWS_Profiles.txt``

4. **A step in the conversion chain fails**

   - Use ``-d debug_dir`` to save intermediate files
   - Check the debug directory to identify which conversion step failed
   - Report issues with the specific version transition that failed

.. _physics_option_forms:

Physics options with settings of their own
------------------------------------------

Most options under ``model.physics`` take one name, for example
``stability: CN98``. Names are matched without regard to case; keys such as
``narp`` and ``ldown`` are lower case. Four options can also carry settings of
their own. A combination that does not exist is refused, with a message that
names the option. To keep a source beside a name, write
``stability: {value: CN98, ref: {desc: from the site report}}``.

``net_radiation`` is ``observed``, to read net all-wave radiation from the
forcing file, or names a radiation scheme and its source of incoming longwave
radiation:

.. code-block:: yaml

   model:
     physics:
       net_radiation:
         narp:
           ldown: air

- The scheme is ``narp`` or ``spartacus``.
- ``ldown`` is ``observed`` (read from the forcing file), ``cloud`` (modelled
  with the observed cloud fraction ``fcld``) or ``air`` (modelled from air
  temperature and relative humidity alone).
- ``narp`` also takes an optional ``variant``, ``surface`` or ``zenith``.
  Neither is recommended.

``kdown_split_method`` is ``perez`` (the default), ``reindl``, ``forcing``
(measured ``kdir`` and ``kdiff``) or ``constant``; see
:ref:`shortwave_partition`. ``constant`` takes the direct fraction of the
incoming shortwave radiation:

.. code-block:: yaml

   model:
     physics:
       kdown_split_method:
         constant:
           sw_dn_direct_frac: 0.45

``storage_heat`` takes the name of a method. For OHM, the choice to leave out
the anthropogenic heat flux |QF| can be written in the same place:

.. code-block:: yaml

   model:
     physics:
       storage_heat:
         ohm:
           include_qf: false

With ``include_qf: true``, OHM is driven by |Qstar| plus |QF|. Use it only if
your OHM coefficients were fitted to that sum. Those in common use were mostly
fitted to |Qstar| alone, and with them the storage heat flux is too high where
|QF| is large. The report of ``suews validate`` warns about this; ``suews run``
gives no warning.

``dyohm_building`` takes the same choice as a separate option,
``ohm_inc_qf: exclude`` or ``include``. There, ``include`` applies to every
surface except buildings. If ``suews validate`` asks for ``ohm_inc_qf`` with
another method, give ``exclude``.

``emissions`` is ``observed``, to read the anthropogenic heat flux from the
forcing file, or names the method for the heat flux and, if wanted, those for the
CO2 flux:

.. code-block:: yaml

   model:
     physics:
       emissions:
         heat: J11
         co2:
           anthropogenic: detailed
           biogenic: conductance

- ``heat`` is ``L11``, ``J11`` or ``L11_UPDATED``. The experimental ``stebbs`` is
  described below.
- ``co2.anthropogenic`` is ``qf_linked`` or ``detailed``, and ``co2.biogenic``
  is ``rectangular``, ``bellucco_local``, ``bellucco_general`` or
  ``conductance``. SUEWS calculates the two together, so a ``biogenic`` method
  needs an ``anthropogenic`` one, and ``qf_linked`` needs a ``biogenic`` one.
  Both also take ``none``, which is the same as leaving them out.
- ``anthropogenic: detailed`` also changes the anthropogenic heat flux, because
  SUEWS then calculates the heat from traffic, metabolism and buildings
  separately. Without ``biogenic`` it is accepted and still changes the heat
  flux, but SUEWS discards the CO2 flux it computes.
- Without ``co2``, SUEWS calculates no CO2 flux.

.. _stebbs_anthropogenic_heat:

``emissions: stebbs`` selects anthropogenic heat flux calculated by the building
energy model STEBBS. SUEWS multiplies this flux by the building
surface fraction to supply |QF| per unit grid area. It requires
``storage_heat: stebbs``, an enabled STEBBS model, and ``spartacus`` net
radiation. This experimental option supplies building
heat only, including the sensible metabolism represented in STEBBS; no
separate SUEWS traffic or metabolic heat is added. ``emissions: observed`` remains
available for prescribed |QF| from meteorological forcing. Neither ``observed``
nor ``stebbs`` can be combined with a CO2 method.

.. _waterdist_yaml_rules:

Within-grid water distribution (``waterdist``)
----------------------------------------------

In legacy tabular input (``SUEWS_WithinGridWaterDist.txt``), each surface row
carried all nine destination columns, placing explicit zeros on the self-routing
diagonal and in the unused terminal column (``ToSoilStore`` on impervious
surfaces; ``ToRunoff`` on pervious surfaces).

In YAML configurations, each non-water surface under
``sites[*].properties.land_cover.<surface>.waterdist`` specifies only its seven
applicable destinations: the other six surfaces plus ``to_runoff`` for
impervious surfaces (``paved``, ``bldgs``) or ``to_soilstore`` for pervious
surfaces (``evetr``, ``dectr``, ``grass``, ``bsoil``). The ``water`` surface
does not take a ``waterdist`` block.

Worked example for an active ``paved`` surface routing 98% of drainage to
surface runoff and 2% to grass:

.. code-block:: yaml

   sites:
     - name: "ExampleSite"
       properties:
         land_cover:
           paved:
             sfr:
               value: 0.43
             waterdist:
               to_bldgs:
                 value: 0.0
               to_dectr:
                 value: 0.0
               to_evetr:
                 value: 0.0
               to_grass:
                 value: 0.02
               to_bsoil:
                 value: 0.0
               to_water:
                 value: 0.0
               to_runoff:
                 value: 0.98

YAML validation enforces three rules:

1. **Active vs. inactive surfaces** (``sfr > 0`` vs. ``sfr == 0``): All seven
   applicable destinations (finite fractions in ``[0, 1]`` summing to ``1.0``)
   are required only when the surface is active (``sfr > 0``) and a
   ``waterdist`` block is supplied. Omitting the entire ``waterdist`` block
   applies surface-specific defaults. Inactive surfaces (``sfr == 0``) may omit
   applicable destinations (or supply an empty ``waterdist`` block).
2. **Inapplicable destinations at YAML or model load:** Self-routing
   (``to_<self>``), ``to_soilstore`` on impervious surfaces, and ``to_runoff``
   on pervious surfaces should be omitted or set to ``null``. For compatibility
   with files migrated from legacy nine-column tables, an explicit numeric zero
   (``0``, ``0.0``, ``-0.0``, or ``{value: 0.0}``) in an inapplicable slot is
   normalised to absent (``None``) when loading through
   ``SUEWSConfig.from_yaml``, ``SUEWSConfig.from_dict``, or ``SUEWSConfig(...)``
   while leaving the applicable routed fractions untouched. For example, adding
   ``to_soilstore: {value: 0.0}`` alongside ``to_runoff: 0.98`` and
   ``to_grass: 0.02`` above clears ``to_soilstore`` to ``None`` on load and
   preserves the exact ``0.98`` runoff fraction. Any non-zero, boolean, or
   non-finite value in an inapplicable slot raises :class:`ValueError`.
3. **Post-load live mutations:** After loading, editing a live configuration in
   place to introduce any inapplicable destination (including
   ``paved.waterdist.to_soilstore = RefValue(value=0.0)`` or
   ``paved.waterdist.to_paved = RefValue(value=0.0)``) or raising ``sfr`` from
   ``0`` to ``> 0`` on a surface whose applicable destinations are missing
   raises :class:`ValueError` before engine execution. These invariants are
   re-checked at :meth:`~supy.SUEWSSimulation.update_config`,
   :meth:`~supy.SUEWSSimulation.run`, ``SUEWSConfig.to_df_state``, and engine
   serialisation via ``SUEWSConfig.validate_for_engine``. Valid multi-step
   in-place edits (for example, shifting ``0.02`` from ``to_runoff`` to
   ``to_grass`` across two assignments so the final sum is ``1.0``) remain
   supported.

How pervious drainage is routed
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

On a pervious surface (``evetr``, ``dectr``, ``grass``, ``bsoil``), drainage
from the surface store first infiltrates into that surface's soil store, up to
the room left in the store (``soil_store_capacity`` minus the current soil
store) at the start of the timestep. The ``waterdist`` fractions then route
only the drainage that did not infiltrate: the lateral shares
(``to_paved`` ... ``to_water``) send it to the other surfaces, and the
``to_soilstore`` share enters the existing soil-storage and overflow
calculation. Because soil-supported evaporation in the same timestep can free
room in the store before its capacity is enforced, that share is not
necessarily all lost as runoff; whatever still exceeds the capacity leaves as
runoff.

So ``to_soilstore`` on a pervious surface no longer gates infiltration. A
surface with ``to_soilstore: 0`` still recharges its soil store, and lateral
routing from a pervious surface happens only once its soil store is full.
When the soil-store deficit at the start of the timestep accommodates all of
the drainage, the routing fractions of a pervious surface do not change the
result. Impervious surfaces (``paved``, ``bldgs``) are
unchanged: their drainage is routed by ``to_runoff`` and the lateral shares as
before.

.. _units_migration_guide:

Forcing and output units migration
----------------------------------

Forcing contract ``2.0.0`` and later, and output contract ``2.0.0`` and later,
enforce "plain numbers inside, units at the edges" using CF (UDUNITS-2) strings
from ``supy.units``. Forcing files that omit ``units=`` load unchanged unless
they carry observed soil moisture.

The three breaking changes to units and forcing to check when upgrading
existing scripts are listed first; output columns that were later renamed,
removed or replaced are in the version progression below them.

- **Saved water fluxes are interval-mean rates in ``kg m-2 s-1``** rather than
  mm per output interval (71 variables across ``SUEWS``, ``snow`` and
  ``debug``). Update downstream readers (multiply hourly rates by 3600 for mm)
  or pass ``units={"Rain": "mm h-1"}`` on save; see
  :ref:`output_water_flux_units` for in-memory behaviour, ``DailyState``
  totals, calendar resampling and ``.units.json`` / Parquet metadata.
- **Declared rain and water-use forcing units require a time unit**
  (``kg m-2 s-1``, ``mm h-1`` or ``mm d-1``); passing a bare amount such as
  ``units={"rain": "mm"}`` raises ``ValueError``. Leave ``rain`` undeclared to
  read per-interval mm amounts as before; see :ref:`met_forcing`.
- **Observed soil moisture uses ``sm`` in ``kg m-2`` instead of ``xsmd``**
  (forcing contract ``2.0.0``). Upgrade YAML and forcing together with
  ``suews convert --forcing ...``; see :ref:`units_migration_observed_soil`
  and :ref:`schema_dev9_soil_migration`. An entirely missing ``xsmd`` column
  still loads with a ``FutureWarning`` for modelled runs until forcing
  contract ``3.0.0``.

Contract version progression:

- **Forcing**: ``2.0.0`` replaces observed ``xsmd`` with ``sm``; ``2.1.0``
  records the rate unit for declared rain and water-use columns.
- **Output**: ``1.1.9`` adopts CF unit strings and adds ``cell_methods`` /
  ``units_metadata`` without changing values; ``2.0.0`` switches saved water
  fluxes to interval-mean rates; ``2.1.0`` appends seven EHC diagnostics;
  ``3.0.0`` deprecates ``Tsurf`` in favour of ``Ts`` and moves ``Tsurf`` to
  the extended output level; ``3.1.0`` adds the named ``DailyState`` water-use
  columns such as ``WU_EveTr_total``; ``4.0.0`` removes ``Tsurf`` from the ``SUEWS``
  output group (breaking change; use ``Ts``); ``5.0.0`` renames four
  ``DailyState`` columns (breaking change): ``HDD3_Tmean`` to ``Tmean``,
  ``HDD4_T5d`` to ``Tmean_5d``, ``P_day`` to ``Rain_daily`` and ``DaysSR`` to
  ``DaysSinceRain``; ``6.0.0`` removes the numbered ``DailyState`` water-use
  columns such as ``WU_EveTr1`` (breaking change; use ``WU_EveTr_total``,
  ``WU_EveTr_auto`` and ``WU_EveTr_manual``, and the same for ``DecTr`` and
  ``Grass``); ``7.0.0`` removes ``QHinit`` from the ``SUEWS`` output group
  (breaking change; use ``QH``); ``8.0.0``, still in development, replaces the
  ``DailyState`` columns ``HDD1_h`` and ``HDD2_c`` with ``HDD_daily`` and
  ``CDD_daily``, which hold daily amounts in ``K d``. See
  `data interface versioning <https://github.com/UMEP-dev/SUEWS/blob/master/dev-ref/schema/data_interface_versioning.rst>`_
  for the full contract history.


.. _schema_dev13_radiation_memory:

Radiation memory in the 2026.6.dev13 development schema
-------------------------------------------------------

``initial_states.qn_surfs`` and ``initial_states.dqndt_surf`` are no longer
fresh-run inputs, including when their values are zero. Radiation memory is
formed internally using the existing numerical initialisation and recurrence.
No preceding meteorological data are required, and all requested output
intervals are retained. Early results may depend on cold-start initialisation;
there is no fixed time at which the model declares them fully warmed.

Older signed configurations containing seven numeric zeros in either array
are accepted with an explicit removal message. Other values, including nulls
and malformed arrays, are rejected rather than silently discarded. Remove
these fields if a cold start is intended; use a complete checkpoint if
continuation is intended. A configuration or a legacy DFState alone cannot
restore the complete state and elapsed clock. Zero DFState placeholders remain
supported for legacy fresh-run adapters; nonzero memory entries are rejected.

To write an upgraded configuration to the current installed schema:

.. code-block:: bash

   suews schema migrate site.yml

Unsigned YAML is treated as current input by the Python loader. For an older
unsigned file, use ``suews convert --from <known-source-version> -i old.yml
-o new.yml`` to migrate it; do not merely relabel its schema version.
The native engine expects resolved current input and rejects either field
regardless of a version label, so migrate legacy YAML through Python or the
CLI before passing it directly to the native engine.

The checkpoint representation is unchanged. Its seven-surface order remains
paved, bldg, evetr, dectr, grass, bsoil, water; mean radiation memory uses
:math:`\mathrm{W\,m^{-2}}` and its rate uses
:math:`\mathrm{W\,m^{-2}\,h^{-1}}`.

.. _schema_dev14_continuation_state:

Continuation-only initial state in the 2026.6.dev14 development schema
----------------------------------------------------------------------

The remaining 17 continuation-only ``initial_states`` inputs are no longer
fresh-run inputs, including when set to zero or legacy default placeholders:

- vegetation daily irrigation memories: ``initial_states.evetr.wu``,
  ``initial_states.dectr.wu`` and ``initial_states.grass.wu``
  (``wu_total``, ``wu_auto``, ``wu_manual``);
- timer and atmospheric running diagnostics: ``dt_since_start``, ``tair_av``,
  ``tstep_prev``, ``l_mod``, ``ustar``, ``ra_h``, ``rb`` and ``rs``.

Older signed configurations containing legacy cold-start placeholders (numeric
zeros for all fields, ``tair_av: 273.15``, or ``tstep_prev`` matching
``model.control.tstep``) are migrated with an explicit removal message. The
timer and atmospheric fields must hold plain numbers; there, ``{value: 0.0}`` is
not read as a placeholder. Other supplied values, including nulls and malformed
mappings, are rejected rather than silently discarded. Remove these fields if a
cold start is intended; use a complete checkpoint if continuation is intended.
Legacy ``DFState`` adapters retain zero/cold-start placeholders and reject
non-placeholder continuation values.

To write an upgraded configuration to the current installed schema:

.. code-block:: bash

   suews schema migrate site.yml

Unsigned YAML is treated as current input by the Python loader. For an older
unsigned file, run ``suews convert --from <known-source-version> -i old.yml
-o new.yml`` rather than relabelling ``schema_version``. The native engine
expects resolved current input and rejects these fields regardless of any
version label.

Numerical initialisation and the checkpoint payload format are unchanged.


.. _validator_optional_null_omission:

Omitted Optional Fields in Validator-Updated YAML
-------------------------------------------------

When ``suews validate`` writes an updated YAML configuration (such as ``updated_<name>.yml`` or ``updatedA_<name>.yml``), omitted optional parameters are now left omitted instead of being padded with speculative ``null`` placeholders. Omitted optional parameters continue to be listed in the validation report under ``REVIEW ADVISED``, and missing critical ``model.physics`` selectors still receive explicit ``{value: null}`` placeholders so required fixes remain visible in the updated file. Existing configurations that already carry explicit ``null`` values keep them unchanged, and downstream tools or scripts that previously expected validator output to insert ``null`` keys for every unused optional field should rely on the validation report or schema defaults instead.
