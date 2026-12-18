:doc-source: hand-written

Anthropogenic heat and carbon emissions
=======================================

Anthropogenic heat flux, :math:`Q_F`
------------------------------------


#. Two simple anthropogenic heat flux sub-models exist within SUEWS, selected with ``model.physics.emissions`` (see the generated :ref:`emissions <emissions>` reference):

   -  :cite:t:`J11` approach, based on heating and cooling degree days and population density (allows distinction between weekdays and weekends).
   -  :cite:t:`L11` approach, based on a linear piece-wise relation with air temperature.

#. Pre-calculated values can be supplied with the meteorological forcing data, either derived from knowledge of the study site, or obtained from other models, for example:

   -  **LUCY** :cite:`A11,L13`. A new version has been now included in UMEP. To distinguish it is referred to as `LQF`_
   -  **GreaterQF** :cite:`I11`. A new version has been now included in UMEP. To distinguish it is referred to as `GQF`_

#. |EXP| Anthropogenic heat flux calculated by the building energy model
   STEBBS can supply |QF| directly to the grid energy balance with emissions
   method ``7``. See :ref:`STEBBS anthropogenic heat <stebbs_anthropogenic_heat>`
   for building-fraction scaling, required physics options and source accounting.

.. _LQF: https://umep-docs.readthedocs.io/en/latest/OtherManuals/LQF_Manual.html
.. _GQF: https://umep-docs.readthedocs.io/en/latest/OtherManuals/GQF_Manual.html
