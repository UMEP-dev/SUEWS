:doc-source: hand-written

Mean radiant temperature (BEERS)
================================

.. _beers_scheme:

BEERS (Building Envelope Energy Radiation Scheme)
-------------------------------------------------

**BEERS** is a one-dimensional port of the radiation scheme of SOLWEIG :cite:`F08`.
It estimates the shortwave and longwave radiation reaching a standing person from six directions (from above, from below and from the four cardinal directions) and the resulting mean radiant temperature (Tmrt).
SOLWEIG works on high-resolution digital surface models of buildings and vegetation.
BEERS has no such input: it represents each grid cell by an idealised street canyon derived from the bulk morphology of the cell, so its results describe a generic point in that canyon rather than a particular location.

.. warning::

   BEERS does not represent tree shading.
   Trees cast no shade on the point, the ground or the walls, and the vegetation terms of the radiation calculation are switched off (see **Vegetation** below), so BEERS Tmrt does not respond to tree shade.
   For tree-shading studies, or for Tmrt at specific locations, use SOLWEIG in UMEP with a vegetation canopy digital surface model :cite:`FG11`.

**When it runs:** BEERS has no on/off option.
The driver calls it at every timestep, after the surface energy balance has been solved, for every grid cell with a non-zero building fraction.
For a cell without buildings BEERS is not calculated, and its outputs should not be used.
The rest of SUEWS does not use its results, with one exception: when STEBBS is enabled with a net radiation option other than SPARTACUS-Surface, STEBBS takes its roof and wall irradiances from the BEERS fluxes of the previous timestep.

**Canyon geometry:** The canyon height-to-width ratio is :math:`H/W = 2\lambda_F/(1-\lambda_P)`, which assumes square buildings.
Here :math:`\lambda_P` is the building fraction relative to the building and paved fractions together, and :math:`\lambda_F` is the frontal area index from the roughness calculation.
The sky-view factors of the ground and of the roofs follow from :math:`H/W` through empirical relations fitted to New York City building data.
The sunlit fractions of the ground and of the walls are those of an infinitely long canyon, averaged over eight canyon orientations.
Roofs are treated as fully sunlit during the day.

**Vegetation:** The vegetation sky-view factors are fixed at 1, which stands for no vegetation, so the vegetation terms inherited from SOLWEIG have no effect.
Trees enter BEERS only through the geometry: where trees are present, :math:`\lambda_F` includes their frontal area, which raises :math:`H/W` as if the trees were building walls.

**Radiation and surface temperatures:** Global shortwave radiation is split into direct and diffuse components with the correlation of :cite:t:`R90`.
Downward longwave radiation combines the incoming longwave radiation from SUEWS, weighted by the roof sky-view factor, with emission and reflection from the surrounding walls.
Ground and wall surface temperatures are not obtained from an energy balance.
Their excess over air temperature follows an empirical diurnal cycle taken from SOLWEIG, scaled by the clearness of the sky and set to zero at night.

**Output:** The ``BEERS`` output group (:ref:`beers_output`) holds the solar position, the global, direct and diffuse irradiance, the shortwave and longwave fluxes from the six directions, Tmrt, the clearness index and clear-sky quantities, the sky-view factors, the sunlit fractions and the temperatures used in the calculation.
The output contract classifies this group as provisional, so saving it needs ``include_provisional: true`` in the output block (see :ref:`output-groups`).
Several variables hold something other than their names, or their descriptions in the output variable reference, suggest:

- ``SH_Ground`` and ``SH_Walls`` are sunlit fractions, not shadow fractions as their names suggest, and both are 0 at night. ``SH_Ground`` runs from 0 to 1 (fully sunlit). ``SH_Walls`` is averaged over the two facing walls of the canyon, one of which is always in shade, so it never exceeds 0.5.
- ``DirectRad`` is the direct-beam irradiance on a surface normal to the sun, not on the horizontal, so it can exceed ``GlobalRad`` when the sun is low; ``DiffuseRad`` is the diffuse irradiance on a horizontal surface, and ``DiffuseRad`` + ``DirectRad`` times the sine of the solar altitude equals ``GlobalRad``. Output written before this was corrected has the two columns swapped.
- ``Tg`` and ``Tw`` are the excesses of ground and wall surface temperature over air temperature, not absolute surface temperatures.
- ``SVF_BdVeg`` equals ``SVF_Ground``, because the vegetation sky-view factor is fixed at 1.
- ``Ta`` is the forcing air temperature.
- ``Kdown2d`` and ``Ldown2d`` are computed with the roof sky-view factor, and the direct beam in ``Kdown2d`` is never shaded because the roof is treated as fully sunlit.

**Development status:** The source code marks the canyon-shading and surface-temperature routines as translations still to be checked, and the constant roof sunlit fraction as a placeholder for a dependence on building morphology and sun position.
