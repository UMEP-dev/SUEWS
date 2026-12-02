:doc-source: hand-written

.. _benchmark_report:

Benchmark Report
================

Since :ref:`v2018a <new_2018a>`, SUEWS is benchmarked against observations for assessment of model performance.
A site based benchmark report generation system is introduced in :ref:`v2018c <new_2018c>` to produce detailed reports for testing sites; the number of sites is expanding and more cases will be added as they are benchmarked.


The current benchmark is a multi-release regression check. For each benchmarked site, the meteorological forcing, observations and evaluation period are held fixed across releases. Each release runs with a configuration valid in its own schema and with its own recorded software environment, so a difference between releases reflects the release as run, not necessarily the model physics alone. Each release is scored by the mean absolute error (MAE) and mean bias error (MBE) of the modelled energy-balance fluxes (:math:`K_{\uparrow}`, :math:`L_{\uparrow}`, |Qstar|, :math:`Q_H` and :math:`Q_E`) and of the near-surface air temperature, interpolated from the roughness-sublayer (RSL) profile to the tower measurement heights. Re-running a release reproduces a byte-identical statistics fingerprint, and each release is compared with the previous one to flag regressions.

Each site report includes the following parts:

1. **Error across releases**: the full-period MAE of each energy-balance flux for every benchmarked release, side by side, so that a regression shows up as a change along a row.

2. **Release-pair comparison**: any two releases can be compared metric by metric; a change in mean absolute error is highlighted as an improvement or an increase only when it exceeds a fixed display threshold. This display threshold is separate from the tolerances used by the regression check itself.

3. **Single-release detail**: for a chosen release, the energy-balance MAE and MBE for the full period, the MAE broken down by season, and the RSL air-temperature MAE and MBE at each tower height.

How model results move across releases, and how that drift is tabulated, is described in :ref:`benchmark_drift`.

The latest benchmark reports are available at `the SUEWS benchmark site <https://suews.io/benchmark/>`_.