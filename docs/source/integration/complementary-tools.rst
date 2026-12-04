:doc-source: hand-written

.. _complementary_tools:

Complementary Interfaces and Tools
===================================

SUEWS integrates with urban climate modelling tools and platforms that provide complementary functionality to the core Python interface.

.. note::

   **SuPy** is the primary modern interface for SUEWS and is documented throughout this manual. The tools below provide additional capabilities for specific workflows and use cases.

Graphical Interfaces
--------------------

**UMEP (Urban Multi-scale Environmental Predictor)**

`UMEP <https://umep-docs.readthedocs.io/>`_ provides a QGIS-based graphical interface to SUEWS alongside pre-processing and spatial analysis plugins:

- **Spatial preparation**: derives land-cover fractions, morphometric parameters, and meteorological inputs from GIS layers inside QGIS
- **GUI execution**: runs SUEWS through the QGIS Processing toolbox and visualises gridded outputs
- **Option coverage**: UMEP tracks SUEWS releases on its own cadence; newer YAML-only physics options and features are configured directly via SuPy and ``suews`` CLI

For installation instructions and QGIS tutorials, see the `UMEP documentation <https://umep-docs.readthedocs.io/>`_.
