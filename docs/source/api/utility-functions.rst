:doc-source: hand-written

.. _api_utility_functions:

Utility Functions
=================

.. currentmodule:: supy.util

SuPy provides a comprehensive set of utility functions for data processing, analysis, and visualisation.

ERA-5 Data Processing
---------------------

Functions for downloading and processing ERA-5 reanalysis data:

.. autosummary::
    :toctree: _autosummary

    gen_forcing_era5

Meteorological Data
-------------------

Functions for working with EPW weather files and meteorological data:

.. autosummary::
    :toctree: _autosummary

    gen_epw
    read_epw
    fill_gap_all

Energy Balance Analysis
-----------------------

Functions for analysing the Objective Hysteresis Model (OHM):

.. autosummary::
    :toctree: _autosummary

    derive_ohm_coef
    sim_ohm

Surface Conductance
-------------------

Functions for calculating and calibrating surface conductance:

.. autosummary::
    :toctree: _autosummary

    cal_gs_suews
    cal_gs_obs
    calib_g

Plotting and Visualisation
---------------------------

Functions for visualising SUEWS results:

.. autosummary::
    :toctree: _autosummary

    plot_comp
    plot_day_clm
    plot_rsl

Roughness Calculations
----------------------

Functions for calculating roughness parameters:

.. autosummary::
    :toctree: _autosummary

    cal_z0zd
    cal_neutral

Attribution Analysis
--------------------

Functions for decomposing near-surface variable changes into physically
attributable components using Shapley value analysis :cite:`S53,O72`.
See :doc:`/auto_examples/tutorial_07_attribution` for a worked example.

.. autosummary::
    :toctree: _autosummary

    attribute
    diagnose
    attribute_t2
    attribute_q2
    attribute_u10
    diagnose_t2
    diagnose_q2
    diagnose_u10
    AttributionResult

.. _api_core_functions:

Runtime, Validation, and Logging
--------------------------------

.. currentmodule:: supy

Top-level helpers for inspecting the installed SuPy version, validating YAML
configurations in memory, and controlling file logging. For the retired
procedural simulation functions (``run_supy``, ``init_supy``, etc.), see
:ref:`procedural_api_migration`.

.. autosummary::
    :toctree: _autosummary

    show_version
    validate_config
    ValidationEngine
    ValidationReport
    enable_file_logging
    disable_file_logging

By default SuPy logs only to the console; no ``SuPy.log`` file is created.
Call :func:`enable_file_logging` to also write a log file (lazily created on
the first message) and :func:`disable_file_logging` to stop writing to it:

.. code-block:: python

    import supy

    supy.enable_file_logging()                  # writes SuPy.log in the current directory
    supy.enable_file_logging("~/logs/run.log")  # explicit file (~ is expanded)
    supy.show_version()                         # emits a log record and creates the file lazily
    supy.disable_file_logging()

To enable file logging without changing code, set ``SUPY_LOGFILE`` (explicit
file path, takes precedence) or ``SUPY_LOG_DIR`` (directory containing
``SuPy.log``) before importing ``supy``:

.. code-block:: bash

    export SUPY_LOGFILE=~/logs/run.log
    export SUPY_LOG_DIR=~/logs

.. _api_converter:

Configuration Converter
-----------------------

.. currentmodule:: supy.util.converter

Python helpers for converting legacy table-based SUEWS inputs to YAML and
migrating between table versions. For CLI usage, see :ref:`input_converter`.

.. autofunction:: convert_to_yaml

.. autofunction:: convert_table

.. autofunction:: detect_input_type

.. autofunction:: detect_table_version

Example conversion from legacy ``RunControl.nml`` to YAML:

.. code-block:: python

    from supy.util.converter import convert_to_yaml

    convert_to_yaml(
        input_file="path/to/RunControl.nml",
        output_file="config.yml",
    )

