:doc-source: hand-written

Storage heat flux
=================

Storage heat flux, :math:`\Delta Q_S`
-------------------------------------

#. Several sub-models are available to estimate the storage heat flux, selected with ``model.physics.storage_heat`` (see the generated :ref:`storage_heat <storage_heat>` reference):

   -  **OHM** (Objective Hysteresis Model) :cite:`G91,GO99,GO02`. Storage heat flux is calculated using empirically-fitted relations with net all-wave radiation and the rate of change in net all-wave radiation.
   -  **AnOHM** (Analytical Objective Hysteresis Model) :cite:`S17`. OHM approach using analytically-derived coefficients. |NotRecmd|
   -  **ESTM** (Element Surface Temperature Method) :cite:`O05`. Heat transfer through urban facets (roof, wall, road, interior) is calculated from surface temperature measurements and knowledge of material properties. **Not available in this version:** the YAML interface carries no surface-temperature input for it, so selecting ``storage_heat: estm`` (method 4) is rejected at validation; use EHC or DyOHM.
   -  **EHC** (Explicit Heat Conduction; ``storage_heat: ehc``, method 5). With SPARTACUS-Surface radiation (``net_radiation`` set to ``ldown_ss_observed``, ``ldown_ss_cloud`` or ``ldown_ss_air``, methods 1001--1003), calculates storage heat flux through roof, wall, and solid non-building land-cover facets using all five material layers and their ``dz``, ``k``, and ``rho_cp`` values; EHC resolves every configured roof and wall vertical layer, the ``land_cover.bldgs`` thermal arrays are not used, and water keeps its own thermal layers with Crank--Nicolson conduction. With any other ``net_radiation`` (for example NARP), EHC instead lumps all land covers with a positive fraction and valid thermal layers, buildings and water included, into one plan-area slab weighted by surface fraction using each land cover's ``thermal_layers``; roof and wall layers are not used. See :ref:`EHC coupling and heat diagnostics <outputs_ehc>` for the surface coupling options and the EHC heat diagnostics.
   -  **DyOHM** (Dynamic Objective Hysteresis Model) :cite:`L26`. Calculates OHM coefficients dynamically from meteorological conditions and the outermost material layer. ``storage_heat: dyohm`` (method 6) applies DyOHM to all SUEWS land-cover surfaces: buildings use material layer 0 of ``land_cover.bldgs``, and each non-building land cover uses its own material layer 0. ``storage_heat: stebbs`` (method 7) uses STEBBS storage heat and temperatures for buildings, does not use ``land_cover.bldgs`` material layers, and applies DyOHM to non-building surfaces. ``storage_heat: dyohm_building`` (method 8) uses material layer 0 of ``land_cover.bldgs`` for building DyOHM and ordinary OHM for non-building surfaces. Roof and wall material properties are not used by DyOHM. At a cold start DyOHM has no daily means yet, so every surface it covers uses the ordinary OHM coefficients (``ohm_coef``, blended across the summer/winter and wet/dry transitions as in :ref:`ohm_smooth_transitions`) until the running means of wind speed and net all-wave radiation cover a full day. The first dynamic coefficients are computed at the first midnight at or after that point: the next midnight for a run that starts at midnight, the second for a run that starts part-way through a day. Where the run has no air temperature from an earlier midnight, as in a run that starts at midnight, that first update takes the day-to-day change in midnight air temperature as zero. All three DyOHM methods therefore read the same land-cover OHM inputs as ordinary OHM (``storage_heat: ohm``): validation rejects a configuration that leaves out any land cover's ``ohm_coef``, and an omitted ``ohm_threshold_summer_winter`` or ``ohm_threshold_wet_dry`` takes its default. The exception is ``land_cover.bldgs`` under ``storage_heat: stebbs``, where STEBBS supplies the building storage heat throughout and these inputs are not read.

      Where DyOHM is active, the daily update of ``a3`` runs at the first timestep of each calendar day (midnight on a midnight-aligned grid) using the change in air temperature between successive daily updates, with each update reading the diagnostic temperatures from the preceding timestep. Buildings (under ``storage_heat: dyohm`` and ``storage_heat: dyohm_building``) use the air temperature at profile level 10 (``T_half_bldg_C``): with HF08, this sits at half the effective canopy height (:math:`z_H/2`); with MOST, it is an intermediate level of the MOST profile above :math:`z_d + z_0`. Non-building surfaces (under ``storage_heat: dyohm`` and ``storage_heat: stebbs``) use the near-surface air temperature ``T2``. With HF08 active, ``T2`` is diagnosed at 2 m above ground; with MOST, ``T2`` is diagnosed at 2 m above :math:`z_d + z_0`, subject to the forcing-height limit. With ``roughness_sublayer: variable`` (the default), HF08 is selected only when :math:`0.1 < \text{PAI} < 0.68` and :math:`z_H > 2\ \text{m}`; otherwise MOST is used, so the MOST reference height applies to ``T2``. Over tall urban canopies, ``T2`` under MOST can therefore lie well above 2 m above ground and even above half the building height. For DyOHM this is acceptable as a first-order approximation, because a persistent temperature offset between the two reference heights largely cancels when taking the day-to-day temperature difference; however, changes in nocturnal stability and vertical temperature gradients from one night to the next can introduce uncertainty into the temperature difference used to update ``a3``. See :ref:`reference heights of the near-surface diagnostics <rsl_diag_heights>` and :ref:`the roughness-sublayer profile section <rsl_mod>` for the reference-height definitions and scheme-selection criteria.

   The vertical-layer and material-layer indices are independent. See :ref:`layer_conventions` for their orientation, the input structure for five material layers, and a method-by-property decision table.

#. Alternatively, 'observed' storage heat flux can be supplied with the meteorological forcing data.

.. _ohm_smooth_transitions:

OHM Smooth Coefficient Transitions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

For each surface, OHM :cite:`G91` uses four coefficient sets (summer-wet ``SW``,
summer-dry ``SD``, winter-wet ``WW``, and winter-dry ``WD``), each carrying
``a1``, ``a2``, and ``a3``. Rather than switching abruptly at thresholds, SUEWS
computes a summer weight ``w_s`` and a wet weight ``w_w`` and blends the four
sets continuously:

.. math::

   c = w_s w_w c_{SW} + w_s (1 - w_w) c_{SD}
       + (1 - w_s) w_w c_{WW} + (1 - w_s)(1 - w_w) c_{WD}

where ``c`` represents ``a1``, ``a2``, or ``a3``. The weights are clamped to
the interval from 0 to 1, so the configured coefficient sets are recovered
exactly outside the narrow transition zones.

- **Summer/winter transition:** ``w_s`` uses the 5-day running mean air
  temperature. The configured summer/winter threshold (``ohm_thresh_sw`` /
  legacy ``OHMThresh_SW``) is the centre of a 0.5 degC-wide transition: full
  winter weight at and below ``threshold - 0.25 degC``, full summer weight at
  and above ``threshold + 0.25 degC``.
- **Surface-wetness transition:** the calculated surface water store gives zero
  wet weight at 0 mm, increases linearly between 0 and 0.1 mm, and gives full
  wet weight at and above 0.1 mm for all non-snow surfaces (the only wet/dry
  route for paved and building surfaces, which have no soil store).
- **Soil-moisture transition:** for evergreen trees, deciduous trees, grass,
  and bare soil with positive soil-store capacity, the soil-moisture ratio also
  contributes a wet weight centred on the wet/dry threshold (``ohm_thresh_wd``
  / legacy ``OHMThresh_WD``) over a 0.04-wide transition (full dry weight at
  and below ``threshold - 0.02``, full wet weight at and above
  ``threshold + 0.02``).
- **Combined wetness:** SUEWS uses the larger of the surface-wetness and
  soil-moisture wet weights, so a wet surface retains wet coefficients even
  when the underlying soil is dry.
- **Snow exception:** snow storage heat uses the winter-wet coefficient set
  directly without blending.

.. figure:: /assets/img/ohm_coefficient_transitions.png
   :alt: OHM coefficient transitions: previous abrupt switch compared with the clamped linear blend

   Blending of the OHM coefficient sets. Panels (a) to (c) show the summer
   weight ``w_s`` and wet weight ``w_w`` as functions of 5-day mean air
   temperature, surface water store, and soil-moisture ratio. The configured
   thresholds sit at the centres of the shaded transition zones, and clamping
   recovers the unblended coefficients outside them. Panel (d) shows ``a1`` on
   a dry surface varying continuously across the seasonal threshold. Generated
   by ``docs/plot_ohm_transitions.py``.

.. _outputs_ehc:

EHC coupling and heat diagnostics
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

SUEWS uses implicit surface coupling by default when ``model.physics.storage_heat`` selects EHC (``ehc``, method 5).
Surface temperatures and material-layer temperatures are solved together with backward Euler time stepping, except for water on the SPARTACUS facet route, which retains Crank--Nicolson conduction and a relaxed surface-temperature update.
Other storage heat methods ignore the EHC coupling selectors.

To retain the legacy explicit EHC coupling and boundary treatment, set ``model.physics.ehc_surface_coupling: explicit``.
Four additional optional ``model.physics`` fields apply only to implicit EHC (defaults in brackets; see :ref:`schema_dev18_ehc_implicit` and the generated :ref:`ModelPhysics reference <modelphysics>`):

- ``control_ehc_stability`` (``off``): retains the ordinary stability iteration; ``relax`` and ``secant`` opt into late-pass acceleration followed by an undamped verification pass.
- ``control_ehc_initial_profile`` (``true``): prepares fresh roof/wall profiles in thermal-resistance coordinates, replacing configured roof/wall ``initial_states`` temperatures (set ``false`` to keep configured temperatures; :meth:`~supy.SUEWSSimulation.from_state` preserves supplied layer temperatures).
- ``resistance_ehc_indoor_roof`` (``0.10`` |m^2| K |W^-1|) and ``resistance_ehc_indoor_wall`` (``0.13`` |m^2| K |W^-1|): indoor surface resistances including radiative and convective exchange; ``0`` recovers the bare indoor boundary.

Deep-soil temperatures follow the annual thermal wave from ``properties.stebbs.temperature_air_annual_mean`` and ``properties.stebbs.temperature_air_month_mean_diffmax`` (defaulting to 10 degrees C and 10 K when omitted), and the indoor boundary uses STEBBS indoor temperature or ``properties.stebbs.temperature_air_indoor_initial`` (20 degrees C when zero), even when STEBBS is disabled.

Output contract 2.1.0 appends seven plan-area heat diagnostics to the provisional ``EHC`` output group (see :doc:`/outputs/variables/ehc`; save with ``groups: [SUEWS, EHC]`` and ``include_provisional: true``): ``dUdt_EHC``, ``QBot_EHC``, ``QIndoor_EHC``, ``QF_Bldg``, ``QF_Air``, ``T_Indoor_EHC``, and ``T_Deep_EHC``.
``QBot_EHC`` is positive towards deep soil or indoors, ``QIndoor_EHC`` is heat conducted from indoors into the building envelope or shared-slab building branch, and ``QF_Air`` is ``QF - QIndoor_EHC`` (so :math:`Q^* + Q_F = Q_H + Q_E + Q_S` stays closed; ``QF_Air`` can be negative when ``QIndoor_EHC > QF``).
