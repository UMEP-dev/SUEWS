:doc-source: hand-written

Roughness-sublayer and near-surface profiles
============================================

.. _rsl_mod:

Wind, Temperature and Humidity Profiles in the Roughness Sublayer
-----------------------------------------------------------------
A diagnostic RSL scheme for calculating the wind, temperature and humidity profiles in the roughness sublayer is implemented in 2020a following :cite:t:`HF07, HF08` and :cite:t:`T19`.
A recent application of this RSL scheme can be found in :cite:t:`T21`.

The diagnostic profiles are output at 30 levels between the surface and the forcing height.
Where the levels sit depends on the scheme selected by :ref:`roughness_sublayer <roughness_sublayer>`:

- With HF08, levels 1 to 19 lie within the canopy, level 20 at its top and the other 10 above it, whatever the mean height of roughness elements (buildings and trees, weighted by their plan area with trees counted by their non-porous fraction).
  The levels are placed on an effective canopy height :math:`z_H = \max(\text{mean height}, 2\ \text{m})`, so over a canopy lower than 2 m they do not follow the actual height.
  Because level 20 sits at :math:`z_H`, HF08 requires a finite forcing height strictly above :math:`z_H` (and therefore strictly above 2 m even over lower canopies) and above :math:`z_d`; configurations that do not meet this raise a fatal error.
  Level 1 is at 1% of :math:`z_H`, capped just below 2 m, levels 1 to 9 lie in the lower third of the canopy, level 10 is at :math:`z_H/2`, and levels 11 to 20 close in on the canopy top.
  Levels 21 to 30 run from just above :math:`z_H` to the forcing height and are also concentrated towards the canopy top.
- With MOST, the 30 levels are spaced logarithmically from just above :math:`z_d + z_0` (and at least 0.1 m) to the forcing height, where :math:`z_d` is the zero-plane displacement height and :math:`z_0` the roughness length for momentum.
  Where 2 m and 10 m fall within that range, the nearest levels are moved to exactly those heights.

With ``roughness_sublayer`` set to ``variable`` (the default), HF08 is used when the plan area index of buildings and trees, with trees counted by their non-porous fraction, is between 0.1 and 0.68 and :math:`z_H` exceeds 2 m; otherwise MOST is used.
The frontal area index does not enter this choice.
The ``flag_RSL`` column of the RSL output group records the outcome at each timestep: 1 when HF08 was used and 0 when MOST was used.
It is averaged when output is resampled, so a resampled value gives the fraction of timesteps that used HF08.


.. note::

   All the diagnostic profiles (wind speed, temperature and humidity) are calculated
   from the forcing data down into the canopy.
   Therefore it is assumed that the forcing temperature and humidity
   are above the blending height :math:`z_R = z_H + 1.5\,(D_x - L_x)`, where
   :math:`D_x` is the mean spacing of buildings and :math:`L_x` their mean plan
   dimension; the RSL correction to the profiles vanishes above :math:`z_R`.



Common near-surface diagnostics:

   -  T2: air temperature
   -  Q2: air specific humidity
   -  RH2: air relative humidity
   -  U10: wind speed

are calculated by the :ref:`RSL scheme <rsl_mod>` by interpolating the profiles to their reference heights, which differ between the two schemes.

.. _rsl_diag_heights:

.. important::

   **Reference heights of the near-surface diagnostics.**
   With HF08, T2, Q2 and RH2 are taken at 2 m and U10 at 10 m above ground.
   With MOST, they are taken at 2 m and 10 m above :math:`z_d + z_0`, the level at which the MOST wind profile falls to zero, that is at :math:`2 + z_d + z_0` and :math:`10 + z_d + z_0` above ground.
   Where :math:`z_d + z_0` is small the two sets of reference heights nearly coincide, but over a tall, dense canopy the MOST values sit well above ground: where :math:`z_d + z_0 = 16` m, for example, MOST reports T2, Q2 and RH2 at 18 m and U10 at 26 m above ground.
   Where such a height lies above the forcing height, the value at the forcing height is reported instead.
   The two schemes therefore report quantities at different heights under the same names.
   Bear this in mind when comparing runs with different ``roughness_sublayer`` settings, or grid cells for which ``variable`` selected different schemes.
   The :math:`z_d` and :math:`z_0` used at each timestep are reported as ``zd_RSL`` and ``z0_RSL`` in the RSL output group.
