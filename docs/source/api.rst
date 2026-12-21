:doc-source: hand-written

.. _api_reference:

Python API Reference
====================

The Python interface provides the complete API for SUEWS with functionality for urban climate modelling, data analysis, configuration utilities, and integration with the scientific Python ecosystem.

.. toctree::
   :maxdepth: 2
   :hidden:

   api/simulation
   api/utility-functions
   api/command-line
   api/io-data-structures
   api/units

**Object-Oriented Interface**
    The :class:`~supy.SUEWSSimulation` class provides the primary interface for running simulations (including the migration table for retired procedural functions). See :doc:`api/simulation`.

**Utility Functions**
    Data processing, analysis, visualisation, configuration validation, logging controls, and legacy format conversion functions. See :doc:`api/utility-functions`.

**Command-Line Tools**
    CLI tools for running simulations, validating configurations, and converting legacy inputs. See :doc:`api/command-line`.

**Data Structures**
    DataFrame structures and typed checkpoints (``SUEWSCheckpoint``) for model inputs, outputs, and continuation runs. See :doc:`api/io-data-structures`.

**Units and unit syntax**
    Strict CF / UDUNITS-2 ASCII unit vocabulary, parser rules, boundary-conversion summary, and the ``supy.units`` Python API. See :doc:`api/units`.
