:doc-source: hand-written

.. _faq:

Troubleshooting
===============


General
-------

How to report an issue with this manual?
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. only:: html

   Please click the link in the top banner of each page to report page-specific issues.

.. only:: latex

   Please submit your issue via `our GitHub page <https://github.com/UMEP-dev/SUEWS/issues>`_.

How to join the community?
~~~~~~~~~~~~~~~~~~~~~~~~~~

Please join our community `here <https://community.suews.io>`_.

How to create a directory?
~~~~~~~~~~~~~~~~~~~~~~~~~~

Please search the web using this phrase if you do not know how to create a folder or directory.

How to unzip a file?
~~~~~~~~~~~~~~~~~~~~

Please search the web using this phrase if you do not know how to unzip a file.

.. _A_text_editor:

A text editor
~~~~~~~~~~~~~

A program to edit plain text files, such as YAML configuration and forcing files.
If you search on the web using the phrase 'text editor' you will find numerous programs,
for example Notepad, TextEdit or Visual Studio Code.

Command prompt
~~~~~~~~~~~~~~

The ``suews`` commands run in a terminal: Command Prompt or PowerShell on
Windows, Terminal on macOS, or a shell on Linux. Change directory to the
location where you stored your files before running a command.

Day of year [DOY]
~~~~~~~~~~~~~~~~~

January 1st is day 1, February 1st is day 32. If you search on the web using the phrase 'day of year calendar' you will find tables that allow rapid conversions. Remember that after February 28th DOY will be different between leap years and non-leap years.

SUEWS related
-------------

First things to check if the program seems to have problems
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

-  Check the Python runtime logs (SuPy logger output). Legacy ``problems.txt``/``warnings.txt`` files are no longer written. SuPy logs to the console by default; to capture the output in a file, call :func:`supy.enable_file_logging` or set the ``SUPY_LOGFILE`` / ``SUPY_LOG_DIR`` environment variable (see :ref:`api_core_functions`).
-  Validate the configuration with ``suews validate config.yml`` and address the **ACTION NEEDED** section of the report (see :doc:`/inputs/yaml/validation`). From Python, :meth:`~supy.SUEWSSimulation.check_readiness` reports whether a loaded simulation can run.
-  Check the ``provenance.json`` file that :meth:`~supy.SUEWSSimulation.save` and ``suews run`` write beside the output files. It records the configuration, forcing files and run settings that produced the results.
-  Note there can not be missing time steps in the forcing data. If you need help with this you may want to check out `UMEP <https://umep-docs.readthedocs.io/>`__.

"File not found" errors
~~~~~~~~~~~~~~~~~~~~~~~

The forcing file named in ``model.control.forcing.file`` or the configuration
file itself cannot be found. Possible solutions:

-  Check the path you passed to ``suews run`` or :class:`~supy.SUEWSSimulation`.
-  A relative forcing path is read relative to the directory of the YAML
   configuration file, not the directory you run the command from.
-  ``suews validate config.yml`` reports a missing forcing file in its
   **ACTION NEEDED** section.

``T changed to fit limits``
~~~~~~~~~~~~~~~~~~~~~~~~~~~

[TL =0.1]/ [TL =39.9] You may want to change the coefficients for surface resistance.
If you have data from these temperatures, we would happily determine them.

Iteration loop stopped for too stable conditions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

[zL]/[USTAR] This warning indicates that the atmospheric stability gets above 2.
In these conditions `MO theory <http://glossary.ametsoc.org/wiki/Monin-obukhov_similarity_theory>`__ is not necessarily valid.
The iteration loop to calculate the `Obukhov length <http://glossary.ametsoc.org/wiki/Obukhov_length>`__ and `friction velocity <http://glossary.ametsoc.org/wiki/Friction_velocity>`__ is stopped so that stability does not get too high values.
This is something you do not need to worry about, as it does not mean wrong input data.

Parameters missing from the configuration
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

See the error messages and warnings emitted to the console / Python logger,
and the YAML validation section below.

SuPy related
------------

I cannot install SuPy following the docs, what is wrong there?
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Please check if your environment meets the following requirements:

1. Operating system (OS):

   1. is it 64 bit? only 64 bit systems are supported.

   2. is your OS up to date? only recent desktop systems are supported.
      Wheels are published for Windows, macOS and Linux; if SuPy cannot run
      on your specific system, please report it to us.

   You can get the OS information with the following code:

   .. code-block:: python

        import platform
        print(platform.platform())

2. Python interpreter:

   1. is your Python interpreter 64 bit?

      Check running mode with the following code:

      .. code-block:: python

          import struct
          print(struct.calcsize('P') * 8)

   2. is your Python version 3.12 or later?

      Check version info with the following code:

      .. code-block:: python

          import sys
          print(sys.version)

See :doc:`/installation` for the supported installation routes. If your environment doesn't meet the requirement by SuPy, please use a proper environment; otherwise, `please report your issue <https://github.com/UMEP-dev/SUEWS/issues/new/choose>`_.



How do I know which version of SuPy I am using?
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Use the following code:

.. code-block:: python

    import supy
    supy.show_version()



A ``kernel may have died`` exception happened, where did I go wrong?
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The issue is highly likely due to invalid input to SuPy and SUEWS kernel.
We are trying to avoid such exceptions,
but unfortunately they might happen in some edge cases.

Please `report such issues to us`__ with your input files for debugging.
Thanks!

__ GitHub Issues_


How can I upgrade SuPy to an up-to-date version?
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Run the following code in your terminal:

.. code-block:: bash

    python3 -m pip install supy --upgrade


How to deal with ``KeyError`` when trying to load initial model states or running SuPy (e.g. ``KeyError: 'sfr_surf'``)?
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

This is usually due to the incompatibility between the input files and the model version.

Check that your YAML configuration follows the current schema and compare it
with the configuration returned by
``SUEWSSimulation.from_sample_data().config``. A configuration written for an
older release can be upgraded with ``suews schema migrate`` or ``suews convert``
(see :doc:`/inputs/transition_guide`). For continuation runs, use a
:class:`~supy.SUEWSCheckpoint` created by the previous output rather than a
manually edited state DataFrame.


Wind speed seems incorrect when using EPW data
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

**Symptom**: Wind-related outputs (turbulent fluxes, roughness parameters, u*) appear unrealistic when using EPW weather files.

**Likely cause**: Mismatch between EPW wind speed measurement height (10 m) and configured forcing height (``z``).

EPW files contain wind speed measured at 10 m above ground level. If your site configuration uses a different forcing height (e.g., ``z: 50``), SUEWS will incorrectly assume the EPW wind data originated from 50 m, leading to erroneous friction velocity and flux calculations.

**Solution**: Ensure your site configuration sets ``z: 10`` when using EPW data:

.. code-block:: yaml

   sites:
     - name: "MySite"
       properties:
         z: 10.0  # Match EPW standard wind measurement height

Alternatively, use the ``target_height`` parameter in :func:`~supy.util.read_epw` to extrapolate wind speed to your desired forcing height:

.. code-block:: python

   import supy as sp
   from pathlib import Path

   # Extrapolate EPW wind speed from 10 m to 50 m
   df_epw = sp.util.read_epw(
       Path("weather.epw"),
       target_height=50.0,
       z0m=0.5  # roughness length for urban areas
   )

See :ref:`met_forcing` for detailed guidance on EPW data usage.


YAML Configuration Validation Errors
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

When your YAML configuration has missing or invalid parameters, SUEWS
displays error messages in the log indicating which parameters are missing.
``suews validate config.yml`` writes a full report (see
:doc:`/inputs/yaml/validation`), and on request SuPy can also write an
annotated copy of the YAML file with guidance next to each problem.

The annotated YAML file features:

- File location: ``<config>_annotated.yml`` beside the configuration (for example ``config_annotated.yml``)
- Missing parameters are marked with ``[ERROR] MISSING:``
- Helpful tips are marked with ``[TIP] ADD HERE:``
- Each error includes the expected type and description

Example of annotated output::

    sites:
      - name: "London_KCL"
        properties:
          lat: {value: 51.5115}
          lng: {value: -0.1160}
          # [ERROR] MISSING: alt (Site altitude above sea level [m])
          # [TIP] ADD HERE:
          alt: {value: 10.0}  # Example: 10.0 meters above sea level
          
          land_cover:
            bldgs:
              sfr: {value: 0.45}
              # [ERROR] MISSING: bldgh (Mean building height [m])
              # [TIP] ADD HERE:
              bldgh: {value: 20.0}  # Example: 20.0 meters

To fix validation errors:

1. Generate an annotated YAML file using ``SUEWSConfig`` (imported from ``supy.data_model``, not top-level ``supy``):

   - **Manual**: Call ``config.generate_annotated_yaml('config.yml')`` on a loaded ``SUEWSConfig``
   - **Automatic**: Load with ``from supy.data_model import SUEWSConfig; SUEWSConfig.from_yaml('config.yml', auto_generate_annotated=True)``

2. Look for the annotated YAML file (``<config>_annotated.yml``) in the same directory
3. Search for ``[ERROR]`` markers to find missing parameters
4. Add the missing parameters with appropriate values
5. Re-run your simulation with the corrected configuration

Common validation errors:

- Missing building height (``bldgh``) when buildings are present
- Missing thermal properties when using advanced storage heat methods
- Missing surface fractions that don't sum to 1.0
- Missing vegetation parameters when vegetation surfaces are present


FcPhoto (Photosynthesis Flux) Near Zero in Summer
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

**Problem**: FcPhoto values become close to 0 during the growing season (summer months) when they should be at their highest.

**Cause**: This typically occurs with modelled soil moisture (``model.physics.soil_moisture: modelled``, the default) and improper soil moisture initialisation or parameters, leading to severe water stress that shuts down photosynthesis.

**Background**: The photosynthesis flux (FcPhoto) is regulated internally by several Fortran environmental stress factors (internal diagnostic terms not exposed as columns in ``OUTPUT_REGISTRY``):

- **g_dq**: Vapour pressure deficit stress
- **g_ta**: Temperature stress
- **g_smd**: Soil moisture stress
- **g_kdown**: Light stress

These are combined into a total stress factor: ``gfunc = g_dq * g_ta * g_smd * g_kdown``

With modelled soil moisture, the soil water balance is calculated internally. If the soil moisture becomes too low, ``g_smd`` approaches 0, causing ``FcPhoto`` to approach 0.

**Solutions**:

1. **Switch to observed soil moisture** (recommended if you have soil moisture observations):

   In your YAML configuration::

       model:
         physics:
           soil_moisture: observed  # or {value: 1}; the default is modelled / {value: 0}

   This requires the observed liquid-water content in the ``sm`` column of
   your forcing file (see :doc:`/data-structures/df_forcing`) and the
   observation metadata in ``sites[i].properties.soil_observation``.

2. **If using modelled soil moisture**, check and adjust (all paths below are under ``sites[i]``, with one entry per surface type: ``paved``, ``bldgs``, ``evetr``, ``dectr``, ``grass``, ``bsoil``, ``water``):

   a. **Initial soil moisture states** - ensure reasonable starting values::

       sites:
       - initial_states:
           bldgs:
             soilstore: {value: 50.0}  # mm, not too low
           paved:
             soilstore: {value: 50.0}
           evetr:
             soilstore: {value: 100.0}
           # ... similar for dectr, grass, bsoil

   b. **Soil capacity parameters** - verify they match your site::

       sites:
       - properties:
           land_cover:
             bldgs:
               soil_store_capacity: {value: 150.0}  # mm
             paved:
               soil_store_capacity: {value: 150.0}
             # ... similar for other surfaces

   c. **Soil moisture stress parameters** (surface conductance)::

       sites:
       - properties:
           conductance:
             s1: {value: 5.56}  # Wilting point threshold (mm)
             s2: {value: 100.0}  # Capacity threshold (mm)
             g_sm: {value: 3.5}  # Soil moisture sensitivity

   d. **Check irrigation (external water use)** if appropriate for your site. ``model.physics.water_use`` selects how water use is obtained, not whether irrigation is on: ``0``/``modelled`` calculates it from the irrigation parameters under ``sites[i].properties.irrigation``, while ``1``/``observed`` reads it from the ``wuh`` column of the forcing file::

       model:
         physics:
           water_use: modelled  # or {value: 0}; use observed / {value: 1} for forcing wuh
       sites:
       - properties:
           irrigation:
             ie_start: {value: 90}  # first day of year with irrigation
             ie_end: {value: 270}  # last day of year with irrigation
             # ... other irrigation parameters

**Diagnostic Steps**:

1. Check the daily state output for soil moisture values
2. Plot SMD alongside precipitation and FcPhoto
3. Look for correlation between rain events and FcPhoto spikes
4. Verify that LAI values are reasonable for the vegetation present

**Example**: If FcPhoto only appears briefly after rain events, this confirms severe water stress is limiting photosynthesis between precipitation.

**Prevention**: When setting up a new simulation:

- Use realistic initial soil moisture (not 0 or very low values)
- Consider seasonal variation in soil parameters
- If modelling urban areas, account for irrigation
- Validate soil parameters against local measurements if available
