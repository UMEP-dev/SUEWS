:doc-source: hand-written

.. _model_coupling:

Model Coupling and External Interaction
========================================

SUEWS can be coupled with external models through SuPy's :class:`~supy.SUEWSSimulation` interface. Forcing assembled or modified in Python is passed in with :meth:`~supy.SUEWSSimulation.update_forcing`, the run is executed with :meth:`~supy.SUEWSSimulation.run`, and the outputs are returned as a :class:`~supy.SUEWSOutput` object that an external model can read. For exchange during a simulation, the run can be advanced period by period: each run's typed checkpoint (:attr:`SUEWSOutput.checkpoint <supy.SUEWSOutput.checkpoint>`) seeds the next one through :meth:`~supy.SUEWSSimulation.from_checkpoint`, with forcing for the next period updated in between. Underneath, SuPy runs the SUEWS kernel through its compiled Rust bridge, which processes a block of forcing timesteps per call; the bridge is internal to SuPy and is not a documented coupling interface.

**Key Integration Capabilities:**

- **Period-by-period coupling**: Exchange forcing data and model outputs between consecutive runs chained through typed checkpoints
- **External model integration**: Couple with building energy models, traffic emissions, atmospheric models
- **Custom forcing**: Inject external data sources into SUEWS simulations

Coupling Examples
-----------------

- Simple coupling via Python interface: :doc:`/auto_examples/tutorial_06_external_coupling`

.. toctree::
  :maxdepth: 1

  Coupling with WRF <wrf-suews>

Additional Integration Examples
-------------------------------

Beyond the documented coupling examples above, SUEWS supports integration with:

- **Building Energy Models**: Exchange building heat fluxes with detailed energy simulation tools
- **Traffic Emission Models**: Couple dynamic traffic emissions with urban energy balance
- **Climate Scenario Analysis**: Integrate climate model outputs as SUEWS forcing data