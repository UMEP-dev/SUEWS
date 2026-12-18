:doc-source: hand-written

Snowpack and snowmelt
=====================

Snowmelt
--------

The snowmelt model is described in :cite:t:`J14`.
Changes since v2016a:
1) previously all surface states could freeze in 1-h time step, now the freezing surface state is
calculated similarly as melt water and can freeze within the snow pack.
2) Snowmelt-related coefficients have also slightly changed (see the generated :doc:`snow parameters reference </inputs/yaml/config-reference/snowparams>`).
