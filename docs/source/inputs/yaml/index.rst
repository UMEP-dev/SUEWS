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

See :ref:`EHC coupling and heat diagnostics <outputs_ehc>` for method-5 defaults, initial temperatures and explicit compatibility settings.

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
   2. Run ``suews validate`` and read the report: it lists missing parameters, while omitted parameters with a default are not written into ``updated_*.yml``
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

.. toctree::
   :hidden:

   temporal-profiles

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

Validation and Troubleshooting
------------------------------

Using the Validation Tool
~~~~~~~~~~~~~~~~~~~~~~~~~

The ``suews validate`` command checks your configuration and reports what to change:

.. code-block:: bash

   # Validate and write the updated YAML and the report
   suews validate my_site/sample_config.yml

   # Check without writing any files
   suews validate --dry-run my_site/sample_config.yml

   # Get JSON output for scripts
   suews validate --dry-run --format json my_site/sample_config.yml

What Gets Fixed Automatically
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The validator handles these issues:

- **Missing parameters** - Omitted parameters with a default take it at load and are not written into the updated YAML; mandatory active-surface routing fields inside an explicit ``waterdist`` block (``sfr > 0``) and physics-required site parameters are reported as blocking errors rather than autofilled
- **Surface fractions** - Normalises small floating-point drift (within ``1e-4``, above ``1e-6``) on the largest surface fraction when ``--science-fixes apply`` is enabled
- **Initial temperatures** - Suggests values based on location and season from climatology; written to the YAML only with ``--science-fixes apply``
- **Physics options** - Checks that interdependent physics options are compatible and reports conflicts
- **Parameter names** - Renames outdated parameter names to their current names

For complete validation documentation, see :doc:`validation`.

Common Issues and Solutions
~~~~~~~~~~~~~~~~~~~~~~~~~~~

**"Missing required parameter"**
   Omitted parameters that have a default take it when the configuration loads; the validator does not report them or write them into the updated YAML. Mandatory active-surface routing fields inside a supplied ``waterdist`` block (``sfr > 0``) and physics-required site parameters are not silently filled and must be supplied explicitly.

**"Disallowed water distribution field"**
   A surface's ``waterdist`` block received a non-zero inapplicable destination (self-routing ``to_<self>``, ``to_soilstore`` on impervious ``paved``/``bldgs``, or ``to_runoff`` on pervious surfaces), or an inapplicable field (including ``0.0``) was introduced by live mutation after load. Omit inapplicable destinations or set them to ``null`` (see :ref:`waterdist_yaml_rules`).

**"Surface fractions don't sum to 1.0"**
   Automatically normalised on the largest surface fraction only when the sum deviates by more than ``1e-6`` and at most ``1e-4``, and only when ``--science-fixes apply`` is enabled (reported as a non-blocking notice otherwise). Deviations larger than ``1e-4`` are blocking errors and must be corrected before running a simulation.

**"Invalid physics option combination"**
   The report names the conflicting options; choose a compatible combination (see :ref:`option_dependencies <validation-rule-option-dependencies>` in the rulebook).

**"Unknown parameter name"**
   Check for typos. A key the schema does not know is reported as a parameter not in the standard schema; outdated names are renamed automatically.

Examples
--------

Urban Site Configuration
~~~~~~~~~~~~~~~~~~~~~~~~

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
       initial_states:
         dectr:
           lai_id: 4.5                  # Initial LAI (an initial state, not a parameter)

Tips for Success
----------------

1. **Start with the sample**: Always begin with the ``sample_config.yml`` written by ``suews init`` and modify it; configs that omit physics-required blocks (``conductance``, per-surface ``lai``, tree ``fai_*``/``height_*``, ``bldgs.bldgh``/``faibldg``) or omit applicable destinations inside a supplied active-surface (``sfr > 0``) ``waterdist`` block raise a :class:`ValueError` at load time.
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
