:doc-source: hand-written

.. _yaml_input:

YAML Configuration Format
=========================

SUEWS uses YAML configuration files to define all model parameters in a single, human-readable format. This guide shows you how to create and validate your configuration.

Quick Start
-----------

**1. Start with the sample configuration:**

.. code-block:: bash

   # Copy the packaged sample configuration and its forcing file into my_site/
   suews init my_site

   # Edit for your site
   nano my_site/sample_config.yml

**2. Validate your configuration:**

.. code-block:: bash

   # Check the configuration and apply mechanical updates such as renames
   suews validate my_site/sample_config.yml

   # Creates: my_site/updated_sample_config.yml and
   # my_site/report_sample_config.txt (plus a .json sidecar)

**3. Run your simulation:**

.. code-block:: python

   import supy as sp

   # Load your validated configuration
   sim = sp.SUEWSSimulation('my_site/updated_sample_config.yml')

   # Run simulation
   output = sim.run()

See :ref:`EHC coupling and heat diagnostics <outputs_ehc>` for the defaults of ``storage_heat: ehc``, initial temperatures and explicit compatibility settings.

Configuration Structure
-----------------------

A SUEWS YAML file has two main sections:

.. code-block:: yaml

   name: "My Simulation"
   description: "Urban climate simulation for my city"

   model:              # Global simulation settings
     control:          # Time step, run period, forcing and output
       output:         # Output control
     physics:          # Physics options

   sites:              # List of sites to simulate
     - name: "Site1"
       gridiv: 1       # Grid identifier
       properties:     # Site characteristics
         land_cover:   # Per-surface fractions (sfr) and parameters
       initial_states: # Initial conditions

Essential Parameters
--------------------

Minimum Configuration Structure
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A valid SUEWS configuration requires many parameters beyond this minimal example. Omitted parameters that have a default take it when the configuration loads, while mandatory active-surface routing fields inside a supplied ``waterdist`` block and physics-required parameters must still be provided explicitly:

.. code-block:: yaml

   model:
     control:
       tstep: 3600                    # Time step [s]
       forcing:
         file: "forcing.txt"          # Meteorological data
       start_time: "2020-01-01"       # Start date
       end_time: "2020-12-31"         # End date

   sites:
     - name: "MySite"
       properties:
         lat: 51.5                    # Latitude
         lng: -0.1                    # Longitude
         alt: 10.0                    # Altitude [m]
         timezone: 0                  # UTC offset
         surfacearea: 1000000.0       # Area [m^2]
         land_cover:
           paved:
             sfr: 0.4                 # Surface fractions must sum to 1.0
           bldgs:
             sfr: 0.3
           grass:
             sfr: 0.2
           dectr:
             sfr: 0.1
           evetr:
             sfr: 0.0                 # Give all seven; 0 for a surface you do not have
           bsoil:
             sfr: 0.0
           water:
             sfr: 0.0

.. note::

   ``start_time`` and ``end_time`` are dates or timestamps, and a run from
   ``2020-01-01`` to ``2020-12-31`` includes both days in full. How the bounds
   map onto forcing rows, and what the forcing must cover, is set out in
   :ref:`timestamp_convention`. Leave both fields unset to run over the whole
   forcing file.

.. important::

   This is a **minimal example** showing the basic structure. A complete configuration requires many additional parameters for:

   - Physics options and methods
   - Initial conditions
   - Surface properties (albedo, emissivity, roughness)
   - Vegetation parameters (LAI, conductance)
   - Soil properties
   - Anthropogenic heat flux
   - Water use and irrigation
   - Building morphology

   **To explore all parameters:**

   1. Start from the sample written by ``suews init``, which sets the full parameter set
   2. Run ``suews validate`` and read the report for missing parameters.
      In ``updated_*.yml``, omitted optional parameters stay absent, but a
      missing required physics choice can appear as a ``null`` placeholder.
   3. Consult the :doc:`config-reference/index` for comprehensive parameter documentation

Parameter Documentation
-----------------------

Vegetation initial senescence degree days,
``sites[].initial_states.{evetr,dectr,grass}.sdd_id``, must be finite numbers
in K d; negative, zero and positive values are accepted, and NaN, either
infinity and null are rejected. The field is documented in the
:doc:`config-reference/index`; for the migration procedure, see
:ref:`schema_dev16_vegetation_senescence`.

Before configuring height-dependent roof and wall properties, read
:ref:`layer_conventions`. It defines the SPARTACUS vertical-layer geometry and,
separately, the input structure for five material layers. It also identifies
which storage-heat and radiation methods use each property.

For profile keys, day selection, normalisation and defaults, read
:doc:`temporal-profiles`.

If an older YAML contains ``to_soilstore: 0`` for paving or buildings, see
:ref:`schema_dev12_water_routing` before comparing runoff with previous runs.
For per-surface within-grid water routing (``waterdist``), including which
destinations an active surface must supply and how inapplicable slots are
handled, read :ref:`waterdist_yaml_rules` and
:doc:`config-reference/waterdistribution`.

**Complete Parameter Reference:**

The full documentation for all YAML parameters is available in the :doc:`config-reference/index`. This reference includes:

- Detailed descriptions for every parameter
- Units and valid ranges
- Default values
- Cross-references between related parameters

Internal-only parameters
------------------------

Some parameters exist in the YAML schema but are marked **internal-only** in
the data model (for example ``diagnose``, ``dqndt``, ``dqnsdt``,
``lenday_id``, ``qn_av``, ``qn_s_av``, ``tmax_id``, ``tmin_id`` and
``snowfallcum``). SuPy manages them, they are left out of the generated
:doc:`config-reference/index`, and you do not need to set them.

The continuation-only running diagnostics ``dt_since_start``, ``tair_av`` and
``tstep_prev`` are different: they are no longer accepted as fresh-run inputs
and are restored only from a complete checkpoint (see
:ref:`schema_dev14_continuation_state`).


Forcing Data
------------

Meteorological forcing data drives the SUEWS simulation. You specify the forcing file(s) in your configuration:

.. code-block:: yaml

   model:
     control:
       forcing:
         file: "forcing/met_data_2020.txt"

Or supply a list of files under the same key:

.. code-block:: yaml

   model:
     control:
       forcing:
         file:
           - "forcing/met_data_2020_Q1.txt"
           - "forcing/met_data_2020_Q2.txt"
           - "forcing/met_data_2020_Q3.txt"
           - "forcing/met_data_2020_Q4.txt"

**Forcing File Format**

The forcing file format (columns, units, the ``-999`` missing-value marker,
continuity and the timestamp convention, which defaults to local standard
time) is specified in :doc:`/inputs/forcing-data`; every column is listed in
the generated :ref:`df_forcing_var`.

.. _yaml_file_validation:

Validation
----------

Always validate a YAML configuration before running a simulation:

.. code-block:: bash

   # Validate and write updated_sample_config.yml plus report files
   suews validate my_site/sample_config.yml

   # Check in memory without writing files
   suews validate --dry-run my_site/sample_config.yml

Write the required physics choices in the YAML even when SuPy supplies
defaults at load time. In the **Fields of model.physics** section of
:doc:`rulebook/field-coverage`,
look for :ref:`validation-rule-physics-params` under **Judged alone** and
check **Read when** for conditions. The only exception is
``stebbs.enabled``, which you can omit to leave STEBBS off. If you enable
STEBBS, specify ``stebbs.capacitance`` and ``stebbs.setpoint``, and validate
with ``--mode dev``, because STEBBS is experimental.

Mandatory active-surface routing fields inside a supplied ``waterdist``
block and physics-required site parameters are not silently filled and
must be supplied explicitly (see :ref:`waterdist_yaml_rules`).
For full CLI options, readiness verdicts, ``--science-fixes`` policy, report
sections, and exit codes, see :doc:`validation` and the generated
:ref:`validation_rulebook`.

Examples
--------

Urban Site Configuration
~~~~~~~~~~~~~~~~~~~~~~~~

This example shows the structure of a file. It leaves out many values that a run
needs, such as the coefficients of the ``J11`` heat method, so SUEWS refuses it as it
stands. To make a file that runs, start from the sample configuration.

.. code-block:: yaml

   name: "London Urban"
   description: "Central London urban climate"

   model:
     control:
       tstep: 3600
       forcing:
         file: "london_met_2020.txt"
       start_time: "2020-01-01"
       end_time: "2020-12-31"
     physics:
       net_radiation:
         narp:
           ldown: air                   # NARP with L-down from air temperature and humidity
       emissions:
         heat: J11                      # Jarvi et al. (2011) anthropogenic heat
       storage_heat:
         ohm:
           include_qf: false            # OHM without anthropogenic heat

   sites:
     - name: "CentralLondon"
       properties:
         lat: 51.5074
         lng: -0.1278
         alt: 10.0
         timezone: 0
         surfacearea: 1000000.0
         anthropogenic_emissions:
           heat:
             popdensnighttime: 5500.0   # Night-time population density [ha^-1]
         land_cover:
           paved:
             sfr: 0.35
           bldgs:
             sfr: 0.40
             bldgh: 20.0                # Mean building height [m]
             faibldg: 3.5               # Frontal area index of buildings
           grass:
             sfr: 0.15
           dectr:
             sfr: 0.10
           evetr:
             sfr: 0.0                 # Give all seven; 0 for a surface you do not have
           bsoil:
             sfr: 0.0
           water:
             sfr: 0.0
       initial_states:
         dectr:
           lai_id: 4.5                  # Initial LAI (an initial state, not a parameter)

Tips for Success
----------------

1. **Start with the sample**: Always begin with the ``sample_config.yml`` written by ``suews init`` and modify it. With the physics options of the sample, loading a file raises a :class:`ValueError` if it leaves out, among others, one of these for a surface with an area (``sfr > 0``): ``conductance`` where there are trees or grass, ``lai`` for each of those surfaces, ``fai_*`` and ``height_*`` for trees, ``bldgh`` and ``faibldg`` for buildings, or an applicable destination in a ``waterdist`` block that you supply (see :ref:`waterdist_yaml_rules`). Run validation to see every value that is missing.
2. **Validate early**: Run validation before long simulations
3. **Check the report**: Understand what the validator changed
4. **Use meaningful names**: Help yourself remember what each simulation is for
5. **Keep originals**: The validator creates new files, preserving your originals

Getting Help
------------

- **Validation issues**: Check the report file (``report_*.txt``)
- **Parameter documentation**: See the error messages from validation
- **Examples**: Run ``suews init <directory>`` to get the packaged sample configuration and forcing file
- **Community support**: `SUEWS Community <https://community.suews.io>`_
