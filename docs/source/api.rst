:doc-source: hand-written

.. _api_reference:

Python API Reference
=====================

The Python interface provides the complete API for SUEWS with comprehensive functionality for urban climate modelling, data analysis, and integration with the scientific Python ecosystem.

.. toctree::
   :maxdepth: 2
   :hidden:

   api/simulation
   api/core-functions
   api/utility-functions
   api/command-line
   api/knowledge-pack
   api/python-cli-equivalents
   api/io-data-structures
   api/converter

**Object-Oriented Interface**
    The :class:`~supy.SUEWSSimulation` class provides a modern interface for running simulations. See :doc:`api/simulation`.

**Core Functions**
    Migration reference for the retired procedural interface. See :doc:`api/core-functions`.

**Utility Functions**
    Data processing, analysis, and visualisation functions. See :doc:`api/utility-functions`.

**Command-Line Tools**
    CLI tools for running simulations and converting configurations. See :doc:`api/command-line`.

**Knowledge Pack**
    Git-bound source evidence for local agents. See :doc:`api/knowledge-pack`.

**Python API for CLI Users**
    Python equivalents for the ``validate``, ``convert``, ``run`` and ``schema`` command-line operations. See :doc:`api/python-cli-equivalents`.

**Data Structures**
    DataFrame structures for model inputs and outputs. See :doc:`api/io-data-structures`.

**Configuration Converter**
    Python functions for converting between SUEWS formats and versions. See :doc:`api/converter`.
