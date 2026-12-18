:doc-source: hand-written

.. _integration_index:

Integration and Complementary Tools
===================================

SUEWS can be coupled with external models through the Python interface or driven alongside complementary GIS and atmospheric modelling tools.

.. _model_coupling:

Model Coupling via Python
-------------------------

SUEWS couples with external models through SuPy's :class:`~supy.SUEWSSimulation` interface. Forcing assembled or modified in Python is passed in with :meth:`~supy.SUEWSSimulation.update_forcing`, the run is executed with :meth:`~supy.SUEWSSimulation.run`, and the outputs are returned as a ``SUEWSOutput`` object that an external model can read. For exchange during a simulation, advance period by period: each run's typed checkpoint (``SUEWSOutput.checkpoint``) seeds the next run through :meth:`~supy.SUEWSSimulation.from_checkpoint`, with forcing for the next period updated in between. Underneath, SuPy runs the SUEWS kernel through its compiled Rust bridge, which processes a block of forcing timesteps per call; the bridge is internal to SuPy and is not a documented coupling interface.

Key coupling patterns:

- **Period-by-period coupling**: exchange meteorological forcing and surface fluxes between consecutive runs chained through typed checkpoints (see :doc:`/auto_examples/tutorial_06_external_coupling`).
- **External model integration**: exchange fluxes or emissions with building energy models, traffic emission inventories, or atmospheric models.
- **Custom forcing**: inject external or scenario-modified meteorological datasets directly into SUEWS simulations.

.. _wrf_suews_integration:

WRF-SUEWS Coupling
------------------

The `WRF-SUEWS project <https://github.com/Urban-Meteorology-Reading/WRF-SUEWS>`_ adds SUEWS as a land surface model option (``sf_surface_physics = 9``) in its modified version of the Weather Research and Forecasting (WRF) model. WRF supplies meteorological forcing to SUEWS. SUEWS returns surface fluxes to WRF, allowing the land surface and atmosphere to interact.

.. warning::

   **Legacy coupling.** The published coupling uses WRF v4.0 and SUEWS v2018c. It predates the current SuPy and YAML workflow. Use the model versions and input formats specified for the coupled system.

For the UK evaluation, see `Sun et al. (2024) <https://gmd.copernicus.org/articles/17/91/2024/>`_, the `archived source code <https://doi.org/10.5281/zenodo.8137708>`_ and the `evaluation inputs <https://doi.org/10.5281/zenodo.7957903>`_. The `paper release <https://github.com/Urban-Meteorology-Reading/WRF-SUEWS/tree/paper-WRF4.0-SUEWS2018c>`_ records the WRF and SUEWS submodule revisions. If you use the source archive, obtain those revisions separately to populate the empty ``WRF/`` and ``SUEWS/`` directories.

For compilation and run instructions, see the `coupled model guide <https://github.com/Urban-Meteorology-Reading/WRF-SUEWS/blob/master/README.md>`_ and the `WRF User Guide <https://www2.mmm.ucar.edu/wrf/users/>`_.

.. _complementary_tools:

Complementary Interfaces
------------------------

.. note::

   **SuPy** is the primary modern interface for SUEWS and is documented throughout this manual. The tools below provide complementary GIS pre-processing and graphical workflows.

**UMEP (Urban Multi-scale Environmental Predictor)**

`UMEP <https://umep-docs.readthedocs.io/>`_ provides a QGIS-based graphical interface to SUEWS alongside spatial pre-processing and analysis plugins:

- **Spatial preparation**: derives land-cover fractions, morphometric parameters, and meteorological inputs from GIS layers inside QGIS.
- **GUI execution**: runs SUEWS through the QGIS Processing toolbox and visualises gridded outputs.
- **Option coverage**: UMEP tracks SUEWS releases on its own cadence; newer YAML-only physics options and features are configured directly via SuPy and the ``suews`` CLI.

For installation instructions and QGIS tutorials, see the `UMEP documentation <https://umep-docs.readthedocs.io/>`_.
