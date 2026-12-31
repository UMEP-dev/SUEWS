:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-rulebook-field-coverage:

Checks by configuration field
=============================

Every setting of a configuration file (857 fields), with the
limits it declares, when the model may read it, and the rules that judge it.
Use it to see which checks a setting has, which settings have none, and
where two rules judge the same one.

- **Type and limits**: the limits written on the field itself. Where none
  is given, a rule may still refuse a value. *Internal* marks a field the
  model keeps for itself, which a configuration does not normally set.
  *Worked out* marks a field whose value can come from elsewhere: the
  table below says how.
- **Read when**: the options and site data under which the model may read
  the field. *Own* stands for the surface the field belongs to.
- **Judged alone**: rules whose finding rests on the field's own value,
  or on whether it is given at all.
- **Judged with others**: rules that compare the field with other fields
  or other sites.
- ``<surface>`` stands for the seven land covers, ``<weekday>`` for the
  seven days, and ``{a,b}`` for each name listed.

Rules that only use a field, such as a switch that decides whether the rule
applies, are not listed against it. A rule that judges a whole block is
named above the table of that block, not against each field in it.

These rules judge no single field: :ref:`Simulation engine available <validation-rule-backend-readiness>`, :ref:`Unused STEBBS and CO2 inputs <validation-rule-disabled-scheme-nullification>`, :ref:`Field types and value limits <validation-rule-pydantic-model>`, :ref:`External heat capacity fix <validation-rule-rcmethod-capacity-fix>`, :ref:`Configuration completeness <validation-rule-schema-completeness>`, :ref:`Clear unused setpoint inputs <validation-rule-setpoint-cleanup>`.
Of these, :ref:`Configuration completeness <validation-rule-schema-completeness>`, :ref:`Field types and value limits <validation-rule-pydantic-model>` cover every
field: whether it is known, given where it must be, and of the right type.

Fields whose value can be worked out
------------------------------------

SUEWS can find the value of these 34 fields itself: from other
fields, from the forcing data, or from what it falls back on when a run
starts or its output is saved. The table says when it does so. A field that
is not in this table may still have an ordinary default, which the
:doc:`YAML Configuration Reference <../config-reference/index>` gives.

.. list-table:: Fields whose value can be worked out
   :header-rows: 1
   :widths: 40 60
   :class: rulebook-table

   * - Field
     - How it is worked out
   * - ``schema_version``
     - From the current schema version when omitted.
   * - ``sites[*].initial_states.grass.alb_id``
     - From initial LAI (``lai_id``), LAI limits (``lai_min``, ``lai_max``), and surface albedo limits (``alb_min``, ``alb_max``) when omitted (decreasing with LAI from ``alb_max`` to ``alb_min``).
   * - ``sites[*].initial_states.{evetr,dectr}.alb_id``
     - From initial LAI (``lai_id``), LAI limits (``lai_min``, ``lai_max``), and surface albedo limits (``alb_min``, ``alb_max``) when omitted (increasing with LAI from ``alb_min`` to ``alb_max``).
   * - ``sites[*].properties.vertical_layers.veg_ext``
     - From the leaf area index of the trees during the run, in each layer given as ``-999``. A site that leaves the list out gets ``-999`` in every layer.
   * - ``sites[*].properties.vertical_layers.{walls,roofs}[*].state_limit``
     - With EHC storage heat, SPARTACUS radiation and snow off, a roof or wall layer without a value takes the building value, and the building takes the area-weighted mean of its layers.
   * - ``sites[*].properties.vertical_layers.{walls,roofs}[*].wet_threshold``
     - With EHC storage heat, SPARTACUS radiation and snow off, a roof or wall layer without a value takes the building value, and the building takes the area-weighted mean of its layers.
   * - ``sites[*].properties.vertical_layers.{walls,roofs}[*].thermal_layers.dz``
     - With EHC storage heat and SPARTACUS radiation, the five thermal layers of every roof and wall come from the building envelope where it gives their construction.
   * - ``sites[*].properties.vertical_layers.{walls,roofs}[*].thermal_layers.k``
     - With EHC storage heat and SPARTACUS radiation, the five thermal layers of every roof and wall come from the building envelope where it gives their construction.
   * - ``sites[*].properties.vertical_layers.{walls,roofs}[*].thermal_layers.rho_cp``
     - With EHC storage heat and SPARTACUS radiation, the five thermal layers of every roof and wall come from the building envelope where it gives their construction.
   * - ``sites[*].properties.land_cover.<surface>.storage_drain_params.store_cap``
     - From ``store_max`` when omitted.
   * - ``sites[*].properties.land_cover.bldgs.state_limit``
     - With EHC storage heat, SPARTACUS radiation and snow off, a roof or wall layer without a value takes the building value, and the building takes the area-weighted mean of its layers.
   * - ``sites[*].properties.land_cover.bldgs.wet_threshold``
     - With EHC storage heat, SPARTACUS radiation and snow off, a roof or wall layer without a value takes the building value, and the building takes the area-weighted mean of its layers.
   * - ``sites[*].properties.land_cover.bldgs.thermal_layers.dz``
     - With EHC storage heat and no SPARTACUS radiation, the thermal layers of the buildings come from the building envelope where it gives the construction of both the wall and the roof.
   * - ``sites[*].properties.land_cover.bldgs.thermal_layers.k``
     - With EHC storage heat and no SPARTACUS radiation, the thermal layers of the buildings come from the building envelope where it gives the construction of both the wall and the roof.
   * - ``sites[*].properties.land_cover.bldgs.thermal_layers.rho_cp``
     - With EHC storage heat and no SPARTACUS radiation, the thermal layers of the buildings come from the building envelope where it gives the construction of both the wall and the roof.
   * - ``sites[*].properties.stebbs.temperature_air_indoor_initial``
     - From a fixed 20 degC in the implicit EHC scheme when the value is ``0`` (the default), unless STEBBS gives the indoor temperature.
   * - ``model.control.start_time``
     - From the first row of the forcing data when omitted.
   * - ``model.control.end_time``
     - From the last row of the forcing data when omitted.
   * - ``model.control.output.freq``
     - From the hourly interval (``3600`` s) when omitted; output resampled to a fixed frequency is by default saved at its held interval, whatever this field says.
   * - ``model.control.output.groups``
     - From the list ``['SUEWS', 'DailyState']`` when omitted, for text output and streamed Parquet output; Parquet saved after an unstreamed run holds every group.
   * - ``model.control.output.dir``
     - From the current working directory when omitted.
   * - ``model.control.output.timestamp_reference``
     - From ``model.control.forcing.timestamp_reference`` when left at ``follow`` (the default).

The table is not a list of everything the model computes. Under some options
it uses a value of its own in place of one the file gives, such as the
roughness length, or the initial roof and wall temperatures with the
implicit EHC scheme. Corrections that ``suews validate`` proposes are
described with the rule that proposes them.

Fields with neither a limit nor a rule
--------------------------------------

The model may read these 31 fields, and no limit or rule of
their own applies: only their type is checked and, for some, that the
number is finite.

.. list-table:: Fields a configuration sets with neither a limit nor a rule
   :header-rows: 1
   :widths: 40 14 26 20
   :class: rulebook-table

   * - Field
     - Type
     - Read when
     - Rules on the block that holds it
   * - ``sites[*].initial_states.{evetr,dectr,grass}.gdd_id``
     - number
     - always
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`
   * - ``sites[*].initial_states.{evetr,dectr,grass}.sdd_id``
     - number
     - always
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`

Another 4 hold free text, which has no range to check: ``name``, ``description``, ``sites[*].name``, ``model.control.output.dir``.

Another 21 are kept by the model for itself: ``sites[*].initial_states.dqndt``, ``sites[*].initial_states.dqnsdt``, ``sites[*].initial_states.lenday_id``, ``sites[*].initial_states.qn_av``, ``sites[*].initial_states.qn_s_av``, ``sites[*].initial_states.tmax_id``, ``sites[*].initial_states.tmin_id``, ``sites[*].initial_states.snowfallcum``, ``sites[*].initial_states.hdd_id.hdd_accum``, ``sites[*].initial_states.hdd_id.cdd_accum``, ``sites[*].initial_states.hdd_id.temp_accum``, ``sites[*].initial_states.hdd_id.temp_5day_accum``, ``sites[*].initial_states.hdd_id.precip_accum``, ``sites[*].initial_states.hdd_id.days_since_rain_accum``, ``sites[*].initial_states.hdd_id.hdd_daily``, ``sites[*].initial_states.hdd_id.cdd_daily``, ``sites[*].initial_states.hdd_id.temp_daily_mean``, ``sites[*].initial_states.hdd_id.temp_5day_mean``, ``sites[*].initial_states.hdd_id.precip_daily_total``, ``sites[*].initial_states.hdd_id.days_since_rain``, ``model.control.diagnose``.

Top-level fields
----------------

.. list-table:: Top-level fields (4 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``name``
     - text
     - always
     - -
     - -
   * - ``schema_version``
     - text (worked out)
     - always
     - :ref:`Unsupported schema version <validation-rule-schema-version>`
     - -
   * - ``description``
     - text
     - always
     - -
     - -
   * - ``strict_initial_state_bounds``
     - true or false: ``true`` or ``false``
     - always
     - -
     - -

Fields of ``sites[*]``
----------------------

.. list-table:: Fields of sites[*] (2 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``name``
     - text
     - always
     - -
     - -
   * - ``gridiv``
     - whole number
     - always
     - -
     - :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`, :ref:`Unique site identifiers <validation-rule-site-gridiv-unique>`

Fields of ``sites[*].initial_states``
-------------------------------------

Rules on the block itself: :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`.

Rules on ``bldgs``: :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`.

Rules on ``bsoil``: :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`.

Rules on ``dectr``: :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`.

Rules on ``evetr``: :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`.

Rules on ``grass``: :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`.

Rules on ``paved``: :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`.

Rules on ``roofs``: :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`.

Rules on ``walls``: :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`.

Rules on ``water``: :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`.

.. list-table:: Fields of sites[*].initial_states (115 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``snowalb``
     - number: ``>= 0`` and ``<= 1``
     - snow_use is enabled
     - :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`
     - :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`
   * - ``dqndt``
     - number (internal)
     - always
     - -
     - -
   * - ``dqnsdt``
     - number (internal)
     - always
     - -
     - -
   * - ``lenday_id``
     - whole number (internal)
     - always
     - -
     - -
   * - ``qn_av``
     - number (internal)
     - always
     - -
     - -
   * - ``qn_s_av``
     - number (internal)
     - always
     - -
     - -
   * - ``tmax_id``
     - number (internal)
     - always
     - -
     - -
   * - ``tmin_id``
     - number (internal)
     - always
     - -
     - -
   * - ``snowfallcum``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.hdd_accum``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.cdd_accum``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.temp_accum``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.temp_5day_accum``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.precip_accum``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.days_since_rain_accum``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.hdd_daily``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.cdd_daily``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.temp_daily_mean``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.temp_5day_mean``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.precip_daily_total``
     - number (internal)
     - always
     - -
     - -
   * - ``hdd_id.days_since_rain``
     - number (internal)
     - always
     - -
     - -
   * - ``{walls,roofs}[*].state``
     - number: ``>= 0``
     - net_radiation is spartacus, and storage_heat is ehc
     - -
     - -
   * - ``{walls,roofs}[*].soilstore``
     - number: ``>= 0``
     - net_radiation is spartacus, and storage_heat is ehc
     - -
     - -
   * - ``{walls,roofs}[*].temperature``
     - list (number)
     - net_radiation is spartacus, and storage_heat is ehc
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``{walls,roofs}[*].tsfc``
     - number
     - net_radiation is spartacus
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``{walls,roofs}[*].tin``
     - number
     - ehc_surface_coupling is explicit, and net_radiation is spartacus, and storage_heat is ehc
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``<surface>.state``
     - number: ``>= 0``
     - always
     - -
     - -
   * - ``water.soilstore``
     - number: ``>= 0``
     - always
     - -
     - -
   * - ``<surface>.temperature``
     - list (number)
     - storage_heat is ehc
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``<surface>.tsfc``
     - number
     - always
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``{paved,evetr,dectr,grass,bsoil,water}.tin``
     - number
     - ehc_surface_coupling is explicit, and storage_heat is ehc
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``<surface>.snowfrac``
     - number: ``>= 0`` and ``<= 1``
     - snow_use is enabled
     - :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`
     - -
   * - ``<surface>.snowpack``
     - number: ``>= 0``
     - snow_use is enabled
     - :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`
     - -
   * - ``<surface>.icefrac``
     - number: ``>= 0`` and ``<= 1``
     - snow_use is enabled
     - :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`
     - -
   * - ``<surface>.snowwater``
     - number: ``>= 0``
     - snow_use is enabled
     - :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`
     - -
   * - ``<surface>.snowdens``
     - number: ``>= 0``
     - snow_use is enabled
     - :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`
     - -
   * - ``{paved,bldgs,evetr,dectr,grass,bsoil}.soilstore``
     - number: ``>= 0``
     - always
     - :ref:`Soil water and vegetation in a saved state <validation-rule-saved-state-values>`, :ref:`Initial soil water store <validation-rule-soilstore-initialisation>`
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Initial soil water store <validation-rule-soilstore-initialisation>`
   * - ``{evetr,dectr,grass}.alb_id``
     - number: ``>= 0`` and ``<= 1`` (worked out)
     - always
     - :ref:`Soil water and vegetation in a saved state <validation-rule-saved-state-values>`, :ref:`Initial vegetation albedo set <validation-rule-veg-albedo>`
     - :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`
   * - ``{evetr,grass}.lai_id``
     - number: ``>= 0`` and ``<= 20``
     - always
     - :ref:`Soil water and vegetation in a saved state <validation-rule-saved-state-values>`
     - :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`, :ref:`Smallest leaf area with a negative exponent <validation-rule-vegetation-lai-min-positive>`
   * - ``{evetr,dectr,grass}.gdd_id``
     - number
     - always
     - -
     - -
   * - ``{evetr,dectr,grass}.sdd_id``
     - number
     - always
     - -
     - -
   * - ``dectr.lai_id``
     - number: ``>= 0`` and ``<= 20``
     - always
     - :ref:`Soil water and vegetation in a saved state <validation-rule-saved-state-values>`
     - :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`, :ref:`Smallest leaf area with a negative exponent <validation-rule-vegetation-lai-min-positive>`
   * - ``dectr.porosity_id``
     - number: ``>= 0`` and ``<= 1``
     - always
     - :ref:`Soil water and vegetation in a saved state <validation-rule-saved-state-values>`
     - :ref:`Canopy for the forced RSL profile <validation-rule-forced-rsl-canopy>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`
   * - ``dectr.decidcap_id``
     - number: ``>= 0``
     - always
     - -
     - -
   * - ``bldgs.tin``
     - number
     - ehc_surface_coupling is explicit, and net_radiation is not spartacus, and storage_heat is ehc
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`

Fields of ``sites[*].properties``
---------------------------------

Rules on the block itself: :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`, :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`.

.. list-table:: Fields of sites[*].properties (15 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``lat``
     - number: ``>= -90`` and ``<= 90``
     - always
     - :ref:`Site location <validation-rule-geographic>`, :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`
     - :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Site time zone from location <validation-rule-dls-timezone-fix>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`, :ref:`Irrigation season window <validation-rule-irrigation>`, :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`
   * - ``lng``
     - number: ``>= -180`` and ``<= 180``
     - always
     - :ref:`Site location <validation-rule-geographic>`, :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`
     - :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Site time zone from location <validation-rule-dls-timezone-fix>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``alt``
     - number: ``>= 0``
     - always
     - :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`
     - -
   * - ``timezone``
     - option or number
     - always
     - :ref:`Site location <validation-rule-geographic>`, :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`
     - :ref:`Site time zone from location <validation-rule-dls-timezone-fix>`, :ref:`Output time zone and daylight saving <validation-rule-output-daylight-timezone>`
   * - ``surfacearea``
     - number: ``>= 1``
     - always
     - :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`
     - :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Building and tree morphology <validation-rule-morphology>`
   * - ``z``
     - number: ``> 0``
     - always
     - :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`
     - :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Forcing height above roughness <validation-rule-forcing-height-above-roughness>`
   * - ``z0m_in``
     - number: ``>= 1e-06``
     - roughness_length_momentum is fixed; or roughness_sublayer is not HF08
     - :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - :ref:`Forcing height above roughness <validation-rule-forcing-height-above-roughness>`, :ref:`Roughness length below displacement height <validation-rule-roughness-length-order>`
   * - ``zdm_in``
     - number: ``> 0``
     - roughness_length_momentum is fixed; or roughness_sublayer is not HF08
     - :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - :ref:`Forcing height above roughness <validation-rule-forcing-height-above-roughness>`, :ref:`Roughness length below displacement height <validation-rule-roughness-length-order>`
   * - ``pipecapacity``
     - number: ``> 0``
     - any of land_cover.paved.sfr, land_cover.bldgs.sfr, land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr, land_cover.bsoil.sfr > 0
     - :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - -
   * - ``runofftowater``
     - number: ``>= 0`` and ``<= 1``
     - land_cover.water.sfr > 1.0000000116860974e-07, and any of land_cover.paved.sfr, land_cover.bldgs.sfr, land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr, land_cover.bsoil.sfr > 0
     - :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - -
   * - ``n_buildings``
     - whole number
     - roughness_sublayer is HF08; or roughness_sublayer is variable, and land_cover.bldgs.sfr < 0.6800000071525574, and land_cover.bldgs.sfr + land_cover.evetr.sfr + land_cover.dectr.sfr > 0.10000000149011612
     - :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - :ref:`Building and tree morphology <validation-rule-morphology>`
   * - ``h_std``
     - number
     - roughness_sublayer is HF08; or roughness_sublayer is variable, and land_cover.bldgs.sfr < 0.6800000071525574, and land_cover.bldgs.sfr + land_cover.evetr.sfr + land_cover.dectr.sfr > 0.10000000149011612
     - :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - -
   * - ``temperature_air_annual_mean``
     - number
     - stebbs.enabled is true; or storage_heat is not ohm or dyohm_building
     - :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``temperature_air_month_mean_diffmax``
     - number: ``> 0``
     - stebbs.enabled is true; or ehc_surface_coupling is implicit, and storage_heat is ehc
     - :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``lambda_c``
     - number: ``>= 0``
     - storage_heat is dyohm or dyohm_building
     - :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`Usable scheme site values <validation-rule-site-scheme-scalars-present>`
     - -

Fields of ``sites[*].properties.vertical_layers``
-------------------------------------------------

Rules on the block itself: :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`.

Rules on ``roofs``: :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`.

Rules on ``{roofs,walls}[*].thermal_layers``: :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`.

Rules on ``walls``: :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`.

.. list-table:: Fields of sites[*].properties.vertical_layers (26 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``nlayer``
     - whole number: ``>= 1`` and ``<= 15``
     - storage_heat is ehc; or net_radiation is spartacus
     - :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Building envelope layers <validation-rule-building-envelope-layers>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``ndepth``
     - whole number: ``>= 5`` and ``<= 5`` (internal)
     - storage_heat is ehc; or net_radiation is spartacus
     - :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - -
   * - ``height``
     - list (number)
     - storage_heat is ehc; or net_radiation is spartacus
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``veg_frac``
     - list (number)
     - net_radiation is spartacus
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``veg_scale``
     - list (number)
     - net_radiation is spartacus
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``veg_ext``
     - list (number) (worked out)
     - net_radiation is spartacus
     - :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``building_frac``
     - list (number)
     - storage_heat is ehc; or net_radiation is spartacus
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``building_scale``
     - list (number)
     - storage_heat is ehc; or net_radiation is spartacus
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
   * - ``walls[*].alb``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is spartacus
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`
   * - ``{walls,roofs}[*].emis``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is spartacus
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`
   * - ``{walls,roofs}[*].state_limit``
     - number (worked out)
     - net_radiation is spartacus
     - :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Building and layer water values agree <validation-rule-building-facet-water-agree>`
   * - ``{walls,roofs}[*].soil_store_capacity``
     - number
     - net_radiation is spartacus
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``{walls,roofs}[*].wet_threshold``
     - number (worked out)
     - net_radiation is spartacus
     - :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Building and layer water values agree <validation-rule-building-facet-water-agree>`
   * - ``walls[*].wall_specular_frac``
     - number
     - net_radiation is spartacus
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - -
   * - ``{walls,roofs}[*].thermal_layers.dz``
     - list (number) (worked out)
     - net_radiation is spartacus, and storage_heat is ehc
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``{walls,roofs}[*].thermal_layers.k``
     - list (number) (worked out)
     - net_radiation is spartacus, and storage_heat is ehc
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``{walls,roofs}[*].thermal_layers.rho_cp``
     - list (number) (worked out)
     - net_radiation is spartacus, and storage_heat is ehc
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``roofs[*].alb``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is spartacus
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`
   * - ``roofs[*].roof_albedo_dir_mult_fact``
     - number: ``>= 0``
     - net_radiation is spartacus
     - :ref:`Vertical layer dimensions <validation-rule-vertical-layer-dimensions>`
     - :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`

Fields of ``sites[*].properties.land_cover``
--------------------------------------------

Rules on the block itself: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`.

Rules on ``<surface>.ohm_coef``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`.

Rules on ``<surface>.ohm_coef.summer_dry``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`.

Rules on ``<surface>.ohm_coef.summer_wet``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`.

Rules on ``<surface>.ohm_coef.winter_dry``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`.

Rules on ``<surface>.ohm_coef.winter_wet``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`.

Rules on ``{paved,bldgs,evetr,dectr,grass,bsoil}.storage_drain_params``: :ref:`Drainage settings present <validation-rule-drainage-blocks-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`.

Rules on ``<surface>.thermal_layers``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`.

Rules on ``{evetr,dectr,grass}.lai``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`.

Rules on ``{evetr,dectr,grass}.lai.lai_power``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`.

Rules on ``water.storage_drain_params``: :ref:`Land cover fractions and parameters <validation-rule-land-cover>`.

Rules on ``water.waterdist``: :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`.

.. list-table:: Fields of sites[*].properties.land_cover (370 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``water.sfr``
     - number: ``>= 0`` and ``<= 1``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fraction rounding fix <validation-rule-land-cover-fraction-fix>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`
   * - ``{evetr,dectr,grass,bsoil,water}.emis``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is not observed; or snow_use is enabled
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``{paved,evetr,dectr,grass,bsoil,water}.ohm_threshold_summer_winter``
     - number
     - storage_heat is not observed or ehc
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``water.soil_depth``
     - number
     - never
     - -
     - -
   * - ``water.soil_field_capacity``
     - number: ``> 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.soil_store_capacity``
     - number
     - never
     - -
     - -
   * - ``water.state_limit``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``water.wet_threshold``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``water.saturated_hydraulic_conductivity``
     - number
     - never
     - -
     - -
   * - ``<surface>.soil_density``
     - number
     - never
     - -
     - -
   * - ``{paved,bldgs,bsoil,water}.alb``
     - number: ``>= 0`` and ``<= 1``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`
   * - ``water.flowchange``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{paved,evetr,dectr,grass,bsoil,water}.thermal_layers.dz``
     - list (number)
     - storage_heat is ehc, dyohm or stebbs
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - -
   * - ``{paved,evetr,dectr,grass,bsoil,water}.thermal_layers.k``
     - list (number)
     - storage_heat is not dyohm_building
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - -
   * - ``{paved,evetr,dectr,grass,bsoil,water}.thermal_layers.rho_cp``
     - list (number)
     - storage_heat is not dyohm_building
     - :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - -
   * - ``<surface>.storage_drain_params.store_max``
     - number: ``>= 0``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``<surface>.storage_drain_params.store_cap``
     - number: ``>= 0`` (worked out)
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Water storage capacity <validation-rule-storage-capacity-present>`
     - -
   * - ``water.waterdist.to_paved``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.waterdist.to_bldgs``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.waterdist.to_dectr``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.waterdist.to_evetr``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.waterdist.to_grass``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.waterdist.to_bsoil``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.waterdist.to_water``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.waterdist.to_runoff``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``water.waterdist.to_soilstore``
     - number: ``>= 0`` and ``<= 1``
     - never
     - -
     - -
   * - ``{paved,evetr,dectr,grass,bsoil,water}.ohm_coef.{winter_wet,winter_dry,summer_wet,summer_dry}.{a1,a2,a3}``
     - number
     - storage_heat is not observed or ehc
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`
     - -
   * - ``{paved,grass,bsoil}.sfr``
     - number: ``>= 0`` and ``<= 1``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fraction rounding fix <validation-rule-land-cover-fraction-fix>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
   * - ``{paved,evetr,dectr,grass,bsoil}.soil_depth``
     - number
     - own sfr > 0, and (snow_use is disabled; or soil_moisture is observed)
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Non-zero soil depth <validation-rule-soil-depth-capacity>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Non-zero soil depth <validation-rule-soil-depth-capacity>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
   * - ``{paved,bldgs,evetr,dectr,grass,bsoil}.soil_field_capacity``
     - number: ``> 0`` and ``<= 1``
     - soil_moisture is observed, and own sfr > 0
     - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
     - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
   * - ``{paved,evetr,dectr,grass,bsoil}.soil_store_capacity``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Non-zero soil depth <validation-rule-soil-depth-capacity>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`, :ref:`Initial soil water store <validation-rule-soilstore-initialisation>`
   * - ``{paved,evetr,dectr,grass,bsoil}.state_limit``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{paved,evetr,dectr,grass,bsoil}.wet_threshold``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``{paved,evetr,dectr,grass,bsoil}.saturated_hydraulic_conductivity``
     - number
     - snow_use is disabled, and own sfr > 0
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``{evetr,dectr,grass,bsoil}.ohm_threshold_wet_dry``
     - number
     - storage_heat is not observed or ehc, and own soil_store_capacity > 0
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{paved,bldgs,evetr,dectr,grass,bsoil}.snowpack_limit``
     - number
     - snow_use is enabled, and own sfr > 0
     - :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`
     - -
   * - ``{paved,bldgs,bsoil}.irrigation_fraction``
     - number
     - never
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{paved,bldgs,evetr,dectr,grass,bsoil}.storage_drain_params.drain_eq``
     - whole number
     - always
     - :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`, :ref:`Drainage equation <validation-rule-drainage-equation>`
     - -
   * - ``{paved,bldgs,evetr,dectr,grass,bsoil}.storage_drain_params.drain_coef_1``
     - number
     - always
     - :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``{paved,bldgs,evetr,dectr,grass,bsoil}.storage_drain_params.drain_coef_2``
     - number
     - always
     - :ref:`Drainage coefficients <validation-rule-drainage-coefficients>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``{bldgs,evetr,dectr,grass,bsoil}.waterdist.to_paved``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{paved,evetr,dectr,grass,bsoil}.waterdist.to_bldgs``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{paved,bldgs,evetr,grass,bsoil}.waterdist.to_dectr``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{paved,bldgs,dectr,grass,bsoil}.waterdist.to_evetr``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{paved,bldgs,evetr,dectr,bsoil}.waterdist.to_grass``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``bsoil.waterdist.to_bsoil``
     - number: ``>= 0`` and ``<= 1``
     - never
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{paved,bldgs,evetr,dectr,grass,bsoil}.waterdist.to_water``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{evetr,dectr,grass,bsoil}.waterdist.to_runoff``
     - number: ``>= 0`` and ``<= 1``
     - never
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{evetr,dectr,grass,bsoil}.waterdist.to_soilstore``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{evetr,dectr,grass}.irrigation_fraction``
     - number
     - water_use is modelled, and own sfr > 0
     - :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{evetr,dectr,grass}.alb_min``
     - number: ``>= 0`` and ``<= 1``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`
     - :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`
   * - ``{evetr,dectr,grass}.alb_max``
     - number: ``>= 0`` and ``<= 1``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`
     - :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`, :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`
   * - ``{evetr,dectr,grass}.beta_bio_co2``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and own sfr > 0
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``grass.beta_enh_bioco2``
     - number
     - emissions.co2.biogenic is bellucco_general, and land_cover.dectr.sfr is 0, and land_cover.evetr.sfr is 0, and land_cover.evetr.sfr + land_cover.dectr.sfr + own sfr > 0, and own sfr > 0
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{evetr,dectr,grass}.alpha_bio_co2``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local or bellucco_general, and own sfr > 0
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``grass.alpha_enh_bioco2``
     - number
     - emissions.co2.biogenic is bellucco_general, and land_cover.dectr.sfr is 0, and land_cover.evetr.sfr is 0, and land_cover.evetr.sfr + land_cover.dectr.sfr + own sfr > 0, and own sfr > 0
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``grass.resp_a``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and land_cover.evetr.sfr + land_cover.dectr.sfr + own sfr > 0.009999999776482582, and own sfr > 0.004999999888241291
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``grass.resp_b``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and land_cover.evetr.sfr + land_cover.dectr.sfr + own sfr > 0.009999999776482582, and own sfr > 0.004999999888241291
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{evetr,dectr,grass}.theta_bio_co2``
     - number
     - emissions.co2.biogenic is bellucco_local or bellucco_general, and own sfr > 0
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``{evetr,dectr,grass}.max_conductance``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``grass.min_res_bioco2``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and land_cover.evetr.sfr + land_cover.dectr.sfr + own sfr > 0.009999999776482582, and own sfr > 0.004999999888241291
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{evetr,dectr,grass}.ie_a``
     - number
     - water_use is modelled, and any of irrigation.daywat.monday, irrigation.daywat.tuesday, irrigation.daywat.wednesday, irrigation.daywat.thursday, irrigation.daywat.friday, irrigation.daywat.saturday, irrigation.daywat.sunday is 1
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{evetr,dectr,grass}.ie_m``
     - number
     - water_use is modelled, and any of irrigation.daywat.monday, irrigation.daywat.tuesday, irrigation.daywat.wednesday, irrigation.daywat.thursday, irrigation.daywat.friday, irrigation.daywat.saturday, irrigation.daywat.sunday is 1
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{evetr,dectr,grass}.lai.base_temperature``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``{evetr,dectr,grass}.lai.base_temperature_senescence``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``{evetr,grass}.lai.lai_min``
     - number: ``>= 0`` and ``<= 20``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Consistent LAI parameters <validation-rule-land-cover-parameters-present>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`, :ref:`Smallest leaf area with a negative exponent <validation-rule-vegetation-lai-min-positive>`
   * - ``{evetr,grass}.lai.lai_max``
     - number: ``>= 0`` and ``<= 20``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`, :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`
     - :ref:`Consistent LAI parameters <validation-rule-land-cover-parameters-present>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`
   * - ``{evetr,dectr,grass}.lai.gdd_base``
     - number: ``>= 0``
     - laimethod is modelled
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``{evetr,dectr,grass}.lai.sdd_base``
     - number: ``<= 0``
     - laimethod is modelled
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``{evetr,dectr,grass}.lai.lai_power.growth_lai``
     - number: ``>= -10`` and ``<= 10``
     - always
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - :ref:`Smallest leaf area with a negative exponent <validation-rule-vegetation-lai-min-positive>`
   * - ``{evetr,dectr,grass}.lai.lai_power.growth_gdd``
     - number: ``>= -10`` and ``<= 10``
     - always
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``{evetr,dectr,grass}.lai.lai_power.senescence_lai``
     - number: ``>= -10`` and ``<= 10``
     - always
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - :ref:`Smallest leaf area with a negative exponent <validation-rule-vegetation-lai-min-positive>`
   * - ``{evetr,dectr,grass}.lai.lai_power.senescence_sdd``
     - number: ``>= -10`` and ``<= 10``
     - always
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``grass.waterdist.to_grass``
     - number: ``>= 0`` and ``<= 1``
     - never
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{paved,bldgs,evetr,dectr,grass}.waterdist.to_bsoil``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{evetr,dectr}.sfr``
     - number: ``>= 0`` and ``<= 1``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Canopy for the forced RSL profile <validation-rule-forced-rsl-canopy>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fraction rounding fix <validation-rule-land-cover-fraction-fix>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Tree frontal area for the MacDonald method <validation-rule-macdonald-tree-frontal-area>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
   * - ``dectr.beta_enh_bioco2``
     - number
     - emissions.co2.biogenic is bellucco_general, and own sfr > 0, and land_cover.evetr.sfr is 0, and land_cover.evetr.sfr + own sfr + land_cover.grass.sfr > 0
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``dectr.alpha_enh_bioco2``
     - number
     - emissions.co2.biogenic is bellucco_general, and own sfr > 0, and land_cover.evetr.sfr is 0, and land_cover.evetr.sfr + own sfr + land_cover.grass.sfr > 0
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``dectr.resp_a``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and own sfr > 0.004999999888241291, and land_cover.evetr.sfr + own sfr + land_cover.grass.sfr > 0.009999999776482582
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``dectr.resp_b``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and own sfr > 0.004999999888241291, and land_cover.evetr.sfr + own sfr + land_cover.grass.sfr > 0.009999999776482582
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``dectr.min_res_bioco2``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and own sfr > 0.004999999888241291, and land_cover.evetr.sfr + own sfr + land_cover.grass.sfr > 0.009999999776482582
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``dectr.fai_deciduous_tree``
     - number: ``>= 0`` and ``<= 10``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Tree frontal area for the MacDonald method <validation-rule-macdonald-tree-frontal-area>`
   * - ``dectr.height_deciduous_tree``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`
   * - ``dectr.porosity_min_deciduous``
     - number: ``>= 0.1`` and ``<= 0.9``
     - always
     - :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`
   * - ``dectr.porosity_max_deciduous``
     - number: ``>= 0.1`` and ``<= 0.9``
     - always
     - :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Deciduous tree porosity limits <validation-rule-deciduous-porosity-range>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`
   * - ``dectr.capacity_max_deciduous``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``dectr.capacity_min_deciduous``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``dectr.lai.lai_min``
     - number: ``>= 0`` and ``<= 20``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Consistent LAI parameters <validation-rule-land-cover-parameters-present>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`, :ref:`Smallest leaf area with a negative exponent <validation-rule-vegetation-lai-min-positive>`
   * - ``dectr.lai.lai_max``
     - number: ``>= 0`` and ``<= 20``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`, :ref:`Positive maximum LAI <validation-rule-vegetation-lai-max-positive>`
     - :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Consistent LAI parameters <validation-rule-land-cover-parameters-present>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`, :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`
   * - ``dectr.waterdist.to_dectr``
     - number: ``>= 0`` and ``<= 1``
     - never
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``evetr.beta_enh_bioco2``
     - number
     - emissions.co2.biogenic is bellucco_general, and own sfr + land_cover.dectr.sfr + land_cover.grass.sfr > 0
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``evetr.alpha_enh_bioco2``
     - number
     - emissions.co2.biogenic is bellucco_general, and own sfr + land_cover.dectr.sfr + land_cover.grass.sfr > 0
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``evetr.resp_a``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and own sfr > 0.004999999888241291, and own sfr + land_cover.dectr.sfr + land_cover.grass.sfr > 0.009999999776482582
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``evetr.resp_b``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and own sfr > 0.004999999888241291, and own sfr + land_cover.dectr.sfr + land_cover.grass.sfr > 0.009999999776482582
     - :ref:`Biogenic CO2 inputs <validation-rule-biogenic-co2-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``evetr.min_res_bioco2``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance, and own sfr > 0.004999999888241291, and own sfr + land_cover.dectr.sfr + land_cover.grass.sfr > 0.009999999776482582
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``evetr.fai_evergreen_tree``
     - number: ``>= 0`` and ``<= 10``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Tree frontal area for the MacDonald method <validation-rule-macdonald-tree-frontal-area>`
   * - ``evetr.height_evergreen_tree``
     - number
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`
   * - ``evetr.waterdist.to_evetr``
     - number: ``>= 0`` and ``<= 1``
     - never
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``bldgs.sfr``
     - number: ``>= 0`` and ``<= 1``
     - always
     - :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Canopy for the forced RSL profile <validation-rule-forced-rsl-canopy>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Heat roughness option without buildings <validation-rule-heat-roughness-without-buildings>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Surface fraction rounding fix <validation-rule-land-cover-fraction-fix>`, :ref:`Surface fractions sum to one <validation-rule-land-cover-sum-kernel>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
   * - ``bldgs.emis``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is not observed; or snow_use is enabled; or own sfr > 0
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``bldgs.ohm_threshold_summer_winter``
     - number
     - storage_heat is not observed, ehc or stebbs
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - -
   * - ``bldgs.soil_depth``
     - number
     - own sfr > 0, and (snow_use is disabled, and storage_heat is not ehc; or net_radiation is not spartacus, and snow_use is disabled; or soil_moisture is observed)
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Non-zero soil depth <validation-rule-soil-depth-capacity>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Non-zero soil depth <validation-rule-soil-depth-capacity>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
   * - ``bldgs.soil_store_capacity``
     - number
     - storage_heat is not ehc; or net_radiation is not spartacus; or snow_use is enabled; or soil_moisture is observed
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Non-zero soil depth <validation-rule-soil-depth-capacity>`, :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`, :ref:`Initial soil water store <validation-rule-soilstore-initialisation>`
   * - ``bldgs.state_limit``
     - number (worked out)
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`
     - :ref:`Building and layer water values agree <validation-rule-building-facet-water-agree>`
   * - ``bldgs.wet_threshold``
     - number (worked out)
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - :ref:`Building and layer water values agree <validation-rule-building-facet-water-agree>`
   * - ``bldgs.saturated_hydraulic_conductivity``
     - number
     - snow_use is disabled, and own sfr > 0, and (storage_heat is not ehc; or net_radiation is not spartacus)
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``bldgs.faibldg``
     - number: ``>= 0`` and ``<= 10``
     - always
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Building frontal area for RSL <validation-rule-rsl-building-frontal-area>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Building and tree morphology <validation-rule-morphology>`
   * - ``bldgs.bldgh``
     - number: ``>= 0`` and ``<= 1000``
     - always
     - :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`, :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`, :ref:`Building and tree morphology <validation-rule-morphology>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`
   * - ``bldgs.thermal_layers.dz``
     - list (number) (worked out)
     - storage_heat is not observed, ohm or stebbs
     - :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`
   * - ``bldgs.thermal_layers.k``
     - list (number) (worked out)
     - storage_heat is not stebbs
     - :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`
   * - ``bldgs.thermal_layers.rho_cp``
     - list (number) (worked out)
     - storage_heat is not stebbs
     - :ref:`DyOHM building inputs <validation-rule-dyohm-storage-inputs>`, :ref:`EHC facet and layer inputs <validation-rule-ehc-facet-inputs-present>`, :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Positive thermal layer values <validation-rule-thermal-layers-positive>`
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`
   * - ``bldgs.waterdist.to_bldgs``
     - number: ``>= 0`` and ``<= 1``
     - never
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{paved,bldgs}.waterdist.to_runoff``
     - number: ``>= 0`` and ``<= 1``
     - own sfr > 0
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``{paved,bldgs}.waterdist.to_soilstore``
     - number: ``>= 0`` and ``<= 1``
     - never
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
   * - ``bldgs.ohm_coef.{winter_wet,winter_dry,summer_wet,summer_dry}.{a1,a2,a3}``
     - number
     - storage_heat is not observed, ehc or stebbs
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`OHM coefficients <validation-rule-ohm-coefficients-present>`
     - -
   * - ``paved.emis``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is not observed; or snow_use is enabled; or land_cover.bldgs.sfr > 0
     - :ref:`Land cover fractions and parameters <validation-rule-land-cover>`, :ref:`Area, radiation, soil, height and leaf area inputs <validation-rule-surface-inputs-present>`
     - -
   * - ``paved.waterdist.to_paved``
     - number: ``>= 0`` and ``<= 1``
     - never
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`
     - :ref:`Water routing between surfaces <validation-rule-water-distribution-routing>`

Fields of ``sites[*].properties.soil_observation``
--------------------------------------------------

Rules on the block itself: :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`.

.. list-table:: Fields of sites[*].properties.soil_observation (4 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``layer_depth``
     - number: ``> 0``
     - soil_moisture is observed
     - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
     - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
   * - ``layer_top``
     - number: ``>= 0``
     - soil_moisture is observed
     - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
     - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
   * - ``bulk_density``
     - number: ``> 0``
     - soil_moisture is observed
     - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
     - -
   * - ``soil_not_rocks``
     - number: ``> 0`` and ``<= 1``
     - soil_moisture is observed
     - :ref:`Observed soil moisture coverage <validation-rule-soil-observation-consistency>`
     - -

Fields of ``sites[*].properties.snow``
--------------------------------------

Rules on the block itself: :ref:`Snow settings present <validation-rule-snow-block-present>`.

Rules on ``snow_profile_24hr``: :ref:`Snow settings present <validation-rule-snow-block-present>`.

.. list-table:: Fields of sites[*].properties.snow (21 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``water_holding_capacity_max``
     - number
     - snow_use is enabled
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
   * - ``water_holding_capacity_min``
     - number
     - snow_use is enabled
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
   * - ``narp_emissivity_snow``
     - number: ``>= 0`` and ``<= 1``
     - snow_use is enabled
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``temperature_rain_snow_threshold``
     - number
     - snow_use is enabled
     - :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`
     - -
   * - ``precipitation_threshold_albedo_reset``
     - number: ``>= 0``
     - snow_use is enabled
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``snow_albedo_max``
     - number
     - snow_use is enabled
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
   * - ``snow_albedo_min``
     - number
     - snow_use is enabled
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
   * - ``snow_density_min``
     - number
     - snow_use is enabled
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`
     - -
   * - ``snow_density_max``
     - number
     - snow_use is enabled
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`
     - -
   * - ``snow_depth_limit_building``
     - number
     - snow_use is enabled
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``snow_depth_limit_paved``
     - number
     - snow_use is enabled
     - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``tau_cold_snow``
     - number
     - snow_use is enabled
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``tau_melting_snow``
     - number
     - snow_use is enabled
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``tau_refreezing_snow``
     - number
     - snow_use is enabled
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``temperature_melt_factor``
     - number
     - snow_use is enabled
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``radiation_melt_factor``
     - number
     - snow_use is enabled
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - -
   * - ``ohm_coef.winter_wet.{a1,a2,a3}``
     - number
     - snow_use is enabled
     - :ref:`Snow model inputs <validation-rule-snow-engine-inputs-present>`
     - -
   * - ``snow_profile_24hr.{working_day,holiday}``
     - one entry per time of day (number)
     - snow_use is enabled, and any of land_cover.paved.sfr, land_cover.bldgs.sfr, land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr, land_cover.bsoil.sfr > 0
     - :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`
     - -

Fields of ``sites[*].properties.anthropogenic_emissions``
---------------------------------------------------------

Rules on the block itself: :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`.

Rules on ``co2``: :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`.

Rules on ``co2.emission_factor_co2_vehicle``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``co2.profile_human_activity_24hr``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`.

Rules on ``co2.profile_traffic_24hr``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`.

Rules on ``co2.traffic_rate``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.ah_min``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.ah_slope_cooling``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.ah_slope_heating``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.ahprof_24hr``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`.

Rules on ``heat.baset_cooling``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.baset_heating``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.popdensdaytime``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.popprof_24hr``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`.

Rules on ``heat.qf0_beu``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.qf_a``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.qf_b``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

Rules on ``heat.qf_c``: :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`.

.. list-table:: Fields of sites[*].properties.anthropogenic_emissions (45 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``startdls``
     - whole number: ``>= 1`` and ``<= 366``
     - always
     - :ref:`Site location <validation-rule-geographic>`
     - :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Site time zone from location <validation-rule-dls-timezone-fix>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Output time zone and daylight saving <validation-rule-output-daylight-timezone>`
   * - ``enddls``
     - whole number: ``>= 1`` and ``<= 366``
     - always
     - :ref:`Site location <validation-rule-geographic>`
     - :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Site time zone from location <validation-rule-dls-timezone-fix>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Output time zone and daylight saving <validation-rule-output-daylight-timezone>`
   * - ``co2.emission_co2_point_source``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance
     - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`
     - -
   * - ``co2.emission_factor_co2_fuel``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance
     - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``co2.emission_factor_energy_vehicle``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance; or emissions.co2.anthropogenic is detailed
     - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``co2.fraction_fossil_fuel_heating``
     - number: ``>= 0`` and ``<= 1``
     - emissions is not observed or stebbs
     - :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`
     - -
   * - ``co2.fraction_fossil_fuel_non_heating``
     - number: ``>= 0`` and ``<= 1``
     - emissions is not observed or stebbs
     - :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`
     - -
   * - ``co2.emission_co2_metabolism_max``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance
     - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``co2.emission_heat_metabolism_max``
     - number
     - emissions.co2.anthropogenic is detailed or qf_linked; or emissions is not observed or stebbs, and storage_heat is ehc
     - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`
     - -
   * - ``co2.emission_co2_metabolism_min``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance
     - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``co2.emission_heat_metabolism_min``
     - number
     - emissions.co2.anthropogenic is detailed or qf_linked; or emissions is not observed or stebbs, and storage_heat is ehc
     - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`
     - -
   * - ``co2.type_traffic_rate``
     - number
     - emissions.co2.anthropogenic is detailed
     - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>`, :ref:`Traffic rate basis <validation-rule-traffic-rate-basis>`
     - -
   * - ``co2.profile_human_activity_24hr.{working_day,holiday}``
     - one entry per time of day (number): each ``>= 1`` and ``<= 2``
     - emissions.co2.anthropogenic is detailed or qf_linked; or emissions is not observed or stebbs, and storage_heat is ehc
     - :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`
     - -
   * - ``co2.profile_traffic_24hr.{working_day,holiday}``
     - one entry per time of day (number)
     - emissions.co2.anthropogenic is detailed
     - :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`
     - -
   * - ``co2.traffic_rate.{working_day,holiday}``
     - number
     - emissions.co2.anthropogenic is detailed
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``co2.emission_factor_co2_vehicle.{working_day,holiday}``
     - number
     - emissions.co2.biogenic is rectangular, bellucco_local, bellucco_general or conductance
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``heat.popdensnighttime``
     - number: ``>= 0``
     - emissions is not observed or stebbs
     - :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`
     - -
   * - ``heat.popprof_24hr.{working_day,holiday}``
     - one entry per time of day (number): each ``>= 1`` and ``<= 2``
     - emissions is not observed or stebbs
     - :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`
     - -
   * - ``heat.popdensdaytime.{working_day,holiday}``
     - number
     - emissions is not observed, {heat: L11}, {heat: L11_UPDATED} or stebbs; or emissions is not observed or stebbs, and storage_heat is ehc
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``heat.ahprof_24hr.{working_day,holiday}``
     - one entry per time of day (number)
     - emissions is not observed or stebbs
     - :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`, :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``heat.ah_slope_heating.{working_day,holiday}``
     - number
     - emissions.heat is L11 or L11_UPDATED
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`
     - -
   * - ``heat.ah_slope_cooling.{working_day,holiday}``
     - number
     - emissions.heat is L11_UPDATED
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`
     - -
   * - ``heat.ah_min.{working_day,holiday}``
     - number
     - emissions.heat is L11 or L11_UPDATED
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``heat.baset_heating.{working_day,holiday}``
     - number
     - emissions is not observed or stebbs
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`
     - -
   * - ``heat.baset_cooling.{working_day,holiday}``
     - number
     - emissions.heat is J11 or L11_UPDATED
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`
     - -
   * - ``heat.{qf_c,qf_b}.{working_day,holiday}``
     - number
     - emissions.heat is J11
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`
     - -
   * - ``heat.qf_a.{working_day,holiday}``
     - number
     - emissions.heat is J11
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``heat.qf0_beu.{working_day,holiday}``
     - number
     - emissions.co2.anthropogenic is detailed or qf_linked; or emissions is not stebbs, and storage_heat is ehc
     - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`
     - -

Fields of ``sites[*].properties.irrigation``
--------------------------------------------

Rules on the block itself: :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`.

Rules on ``wuprofa_24hr``: :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`.

Rules on ``wuprofm_24hr``: :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`.

.. list-table:: Fields of sites[*].properties.irrigation (23 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``h_maintain``
     - number
     - water_use is modelled, and any of irrigation.daywat.monday, irrigation.daywat.tuesday, irrigation.daywat.wednesday, irrigation.daywat.thursday, irrigation.daywat.friday, irrigation.daywat.saturday, irrigation.daywat.sunday is 1
     - :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`
     - -
   * - ``faut``
     - number: ``>= 0`` and ``<= 1``
     - water_use is modelled, and any of irrigation.daywat.monday, irrigation.daywat.tuesday, irrigation.daywat.wednesday, irrigation.daywat.thursday, irrigation.daywat.friday, irrigation.daywat.saturday, irrigation.daywat.sunday is 1
     - :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`
     - -
   * - ``ie_start``
     - whole number: ``>= 1`` and ``<= 366``
     - water_use is modelled, and any of irrigation.daywat.monday, irrigation.daywat.tuesday, irrigation.daywat.wednesday, irrigation.daywat.thursday, irrigation.daywat.friday, irrigation.daywat.saturday, irrigation.daywat.sunday is 1
     - :ref:`Irrigation season window <validation-rule-irrigation>`
     - :ref:`Irrigation season window <validation-rule-irrigation>`
   * - ``ie_end``
     - whole number: ``>= 1`` and ``<= 366``
     - water_use is modelled, and any of irrigation.daywat.monday, irrigation.daywat.tuesday, irrigation.daywat.wednesday, irrigation.daywat.thursday, irrigation.daywat.friday, irrigation.daywat.saturday, irrigation.daywat.sunday is 1
     - :ref:`Irrigation season window <validation-rule-irrigation>`
     - :ref:`Irrigation season window <validation-rule-irrigation>`
   * - ``internalwateruse_h``
     - number
     - water_use is observed; or water_use is modelled, and irrigation.daywat.monday is 1; or water_use is modelled, and irrigation.daywat.tuesday is 1; or water_use is modelled, and irrigation.daywat.wednesday is 1; or water_use is modelled, and irrigation.daywat.thursday is 1; or water_use is modelled, and irrigation.daywat.friday is 1; or water_use is modelled, and irrigation.daywat.saturday is 1; or water_use is modelled, and irrigation.daywat.sunday is 1
     - :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``{wuprofm_24hr,wuprofa_24hr}.{working_day,holiday}``
     - one entry per time of day (number)
     - water_use is modelled, and any of irrigation.daywat.monday, irrigation.daywat.tuesday, irrigation.daywat.wednesday, irrigation.daywat.thursday, irrigation.daywat.friday, irrigation.daywat.saturday, irrigation.daywat.sunday is 1
     - :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`
     - -
   * - ``daywat.<weekday>``
     - number
     - always
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Water use weekdays <validation-rule-irrigation-weekday-flags>`
     - -
   * - ``daywatper.monday``
     - number
     - water_use is modelled, and irrigation.daywat.monday is 1
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``daywatper.tuesday``
     - number
     - water_use is modelled, and irrigation.daywat.tuesday is 1
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``daywatper.wednesday``
     - number
     - water_use is modelled, and irrigation.daywat.wednesday is 1
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``daywatper.thursday``
     - number
     - water_use is modelled, and irrigation.daywat.thursday is 1
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``daywatper.friday``
     - number
     - water_use is modelled, and irrigation.daywat.friday is 1
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``daywatper.saturday``
     - number
     - water_use is modelled, and irrigation.daywat.saturday is 1
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``daywatper.sunday``
     - number
     - water_use is modelled, and irrigation.daywat.sunday is 1
     - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -

Fields of ``sites[*].properties.conductance``
---------------------------------------------

Rules on the block itself: :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`.

.. list-table:: Fields of sites[*].properties.conductance (11 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``g_max``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``g_k``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``g_q_base``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``g_q_shape``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``g_t``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`
     - -
   * - ``g_sm``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``kmax``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`, :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - -
   * - ``s1``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`
     - -
   * - ``s2``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`
     - -
   * - ``tl``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`
     - -
   * - ``th``
     - number
     - any of land_cover.evetr.sfr, land_cover.dectr.sfr, land_cover.grass.sfr > 0
     - :ref:`Surface conductance parameters <validation-rule-conductance-parameters-present>`
     - -

Fields of ``sites[*].properties.building_archetype``
----------------------------------------------------

Rules on the block itself: :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`.

Rules on ``envelope``: :ref:`Building envelope not used by the run <validation-rule-building-envelope-unused>`.

Rules on ``profile_metabolism``: :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`.

Rules on ``profile_setpoint_temperature_cooling_air``: :ref:`Heating and cooling setpoints <validation-rule-setpoint>`.

Rules on ``profile_setpoint_temperature_heating_air``: :ref:`Heating and cooling setpoints <validation-rule-setpoint>`.

.. list-table:: Fields of sites[*].properties.building_archetype (102 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``archetype_name``
     - text
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``archetype_building_count``
     - whole number
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``occupants``
     - whole number: ``>= 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Occupancy and metabolism <validation-rule-occupants-metabolism>`
   * - ``archetype_height``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building and tree heights agree <validation-rule-building-tree-heights-agree>`, :ref:`Forcing measurement height <validation-rule-forcing-height>`, :ref:`SPARTACUS geometry <validation-rule-spartacus-geometry>`
   * - ``area_footprint``
     - number: ``> 0``
     - stebbs.enabled is true; or net_radiation is not spartacus, and storage_heat is ehc
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`
   * - ``area_wall_external``
     - number: ``> 0``
     - stebbs.enabled is true; or net_radiation is not spartacus, and storage_heat is ehc
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`
   * - ``ratio_internal_mass_volume``
     - number: ``> 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``area_internal_mass``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``ratio_window_to_wall``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Unused window or external-wall inputs <validation-rule-wwr-wall-window-cleanup>`
   * - ``thickness_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``conductivity_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``density_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``specific_heat_capacity_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``thickness_wall_outer``
     - number: ``> 0``
     - stebbs.capacitance is parameterise, and stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - -
   * - ``conductivity_wall_outer``
     - number: ``> 0``
     - stebbs.capacitance is parameterise, and stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - -
   * - ``density_wall_outer``
     - number: ``> 0``
     - stebbs.capacitance is parameterise, and stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - -
   * - ``specific_heat_capacity_wall_outer``
     - number: ``> 0``
     - stebbs.capacitance is parameterise, and stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - -
   * - ``fraction_heat_capacity_wall_external``
     - number: ``> 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`
     - -
   * - ``emissivity_wall_external``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`
   * - ``emissivity_wall_internal``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``transmissivity_wall_external``
     - number: ``>= 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`
   * - ``absorptivity_wall_external``
     - number: ``> 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`
   * - ``reflectivity_wall_external``
     - number: ``>= 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`
   * - ``thickness_roof``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``conductivity_roof``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``density_roof``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``specific_heat_capacity_roof``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``thickness_roof_outer``
     - number: ``> 0``
     - stebbs.capacitance is parameterise, and stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - -
   * - ``conductivity_roof_outer``
     - number: ``> 0``
     - stebbs.capacitance is parameterise, and stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - -
   * - ``density_roof_outer``
     - number: ``> 0``
     - stebbs.capacitance is parameterise, and stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - -
   * - ``specific_heat_capacity_roof_outer``
     - number: ``> 0``
     - stebbs.capacitance is parameterise, and stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`, :ref:`Heat capacity outside the insulation <validation-rule-stebbs-outer-capacity-share>`
     - -
   * - ``fraction_heat_capacity_roof_external``
     - number: ``> 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Material inputs for heat capacity <validation-rule-rcmethod>`
     - -
   * - ``emissivity_roof_external``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`
   * - ``emissivity_roof_internal``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``transmissivity_roof_external``
     - number: ``>= 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`
   * - ``absorptivity_roof_external``
     - number: ``> 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`
   * - ``reflectivity_roof_external``
     - number: ``>= 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Building radiation properties <validation-rule-archetype-properties>`, :ref:`Uniform wall and roof layers <validation-rule-same-surface-property-uniform>`
   * - ``thickness_ground_floor``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``conductivity_ground_floor``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``density_ground_floor``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``specific_heat_capacity_ground_floor``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``thickness_window``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``conductivity_window``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``density_window``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``specific_heat_capacity_window``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``emissivity_window_external``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``emissivity_window_internal``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``transmissivity_window_external``
     - number: ``>= 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``absorptivity_window_external``
     - number: ``> 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``reflectivity_window_external``
     - number: ``>= 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``density_internal_mass``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``specific_heat_capacity_internal_mass``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``emissivity_internal_mass``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``max_power_heating_system_air``
     - number: ``>= 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``volume_hot_water_tank``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``max_power_heating_system_water``
     - number: ``>= 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``setpoint_temperature_heating_air``
     - number: ``< 30``
     - stebbs.enabled is true
     - :ref:`Heating and cooling setpoints <validation-rule-setpoint>`
     - -
   * - ``setpoint_temperature_cooling_air``
     - number: ``> 15``
     - stebbs.enabled is true
     - :ref:`Heating and cooling setpoints <validation-rule-setpoint>`
     - -
   * - ``hhs0``
     - number: ``>= 0`` (internal)
     - stebbs.enabled is true
     - -
     - -
   * - ``age_0_4``
     - number: ``>= 0`` and ``<= 1`` (internal)
     - stebbs.enabled is true
     - -
     - -
   * - ``age_5_11``
     - number: ``>= 0`` and ``<= 1`` (internal)
     - stebbs.enabled is true
     - -
     - -
   * - ``age_12_18``
     - number: ``>= 0`` and ``<= 1`` (internal)
     - stebbs.enabled is true
     - -
     - -
   * - ``age_19_64``
     - number: ``>= 0`` and ``<= 1`` (internal)
     - stebbs.enabled is true
     - -
     - -
   * - ``age_65plus``
     - number: ``>= 0`` and ``<= 1`` (internal)
     - stebbs.enabled is true
     - -
     - -
   * - ``envelope.{roof_by_height,wall_by_height}[*][*].density``
     - number: ``> 0``
     - net_radiation is spartacus, and storage_heat is ehc
     - -
     - :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``envelope.{roof_by_height,wall_by_height}[*][*].specific_heat_capacity``
     - number: ``> 0``
     - net_radiation is spartacus, and storage_heat is ehc
     - -
     - :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``envelope.{roof_by_height,wall_by_height}[*][*].thickness``
     - number: ``> 0``
     - net_radiation is spartacus, and storage_heat is ehc
     - -
     - :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``envelope.{roof_by_height,wall_by_height}[*][*].conductivity``
     - number: ``> 0``
     - net_radiation is spartacus, and storage_heat is ehc
     - -
     - :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``envelope.{roof_by_height,wall_by_height}[*][*].insulation``
     - true or false: ``true`` or ``false``
     - never
     - -
     - :ref:`Building envelope layers <validation-rule-building-envelope-layers>`
   * - ``envelope.internal_mass.density``
     - number: ``> 0``
     - never
     - -
     - -
   * - ``envelope.internal_mass.specific_heat_capacity``
     - number: ``> 0``
     - never
     - -
     - -
   * - ``envelope.{ground_floor,window}[*].density``
     - number: ``> 0``
     - never
     - -
     - -
   * - ``envelope.{ground_floor,window}[*].specific_heat_capacity``
     - number: ``> 0``
     - never
     - -
     - -
   * - ``envelope.{ground_floor,window}[*].thickness``
     - number: ``> 0``
     - never
     - -
     - -
   * - ``envelope.{ground_floor,window}[*].conductivity``
     - number: ``> 0``
     - never
     - -
     - -
   * - ``envelope.{ground_floor,window,roof,wall}[*].insulation``
     - true or false: ``true`` or ``false``
     - never
     - -
     - :ref:`Building envelope layers <validation-rule-building-envelope-layers>`
   * - ``envelope.{roof,wall}[*].density``
     - number: ``> 0``
     - storage_heat is ehc
     - -
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`, :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``envelope.{roof,wall}[*].specific_heat_capacity``
     - number: ``> 0``
     - storage_heat is ehc
     - -
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`, :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``envelope.{roof,wall}[*].thickness``
     - number: ``> 0``
     - storage_heat is ehc
     - -
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`, :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``envelope.{roof,wall}[*].conductivity``
     - number: ``> 0``
     - storage_heat is ehc
     - -
     - :ref:`Building slab from the envelope <validation-rule-envelope-building-slab>`, :ref:`Roof and wall layers agree with the envelope <validation-rule-envelope-facet-layers-agree>`
   * - ``profile_metabolism.{working_day,holiday}``
     - one entry per time of day (number)
     - stebbs.enabled is true
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Ten-minute profile time keys <validation-rule-ten-minute-profile-keys>`
     - :ref:`Occupancy and metabolism <validation-rule-occupants-metabolism>`
   * - ``{profile_setpoint_temperature_cooling_air,profile_setpoint_temperature_heating_air}.{working_day,holiday}``
     - one entry per time of day (number)
     - stebbs.enabled is true
     - :ref:`Heating and cooling setpoints <validation-rule-setpoint>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Ten-minute profile time keys <validation-rule-ten-minute-profile-keys>`
     - -

Fields of ``sites[*].properties.stebbs``
----------------------------------------

Rules on the block itself: :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`.

Rules on ``profile_appliance``: :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`.

Rules on ``profile_flow_hot_water``: :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`.

.. list-table:: Fields of sites[*].properties.stebbs (54 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``convection_coefficient_wall_internal``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_roof_internal``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_internal_mass``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_ground_floor_internal``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_window_internal``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_wall_external``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_roof_external``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_window_external``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``depth_ground``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``thermal_conductivity_ground``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``threshold_metabolism``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``ratio_latent_sensible``
     - number: ``>= 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``daylight_control``
     - whole number
     - stebbs.enabled is true
     - :ref:`Daylight control settings <validation-rule-daylight-control>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``internal_shading``
     - option: one of ``0``, ``1``, ``2``
     - stebbs.enabled is true
     - :ref:`Internal window shading <validation-rule-internal-shading>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``reduction_factor_shading``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true, and stebbs.internal_shading is 1 or 2
     - :ref:`Internal window shading <validation-rule-internal-shading>`
     - -
   * - ``temperature_threshold_shading``
     - number: ``> -273.15``
     - stebbs.enabled is true, and stebbs.internal_shading is 2
     - :ref:`Internal window shading <validation-rule-internal-shading>`
     - -
   * - ``radiation_threshold_shading``
     - number: ``>= 0``
     - stebbs.enabled is true, and stebbs.internal_shading is 2
     - :ref:`Internal window shading <validation-rule-internal-shading>`
     - -
   * - ``threshold_lighting_illuminance``
     - number: ``>= 0``
     - stebbs.enabled is true
     - :ref:`Daylight control settings <validation-rule-daylight-control>`
     - -
   * - ``efficiency_heating_system_air``
     - number: ``> 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``destination_waste_heat``
     - option: one of ``0``, ``1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``fraction_convective_heating``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``max_power_cooling_system_air``
     - number: ``>= 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``efficiency_cooling_system_air``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``rate_ventilation``
     - number: ``>= 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``temperature_air_outdoor_initial``
     - number
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``temperature_air_indoor_initial``
     - number (worked out)
     - stebbs.enabled is true; or ehc_surface_coupling is implicit, and storage_heat is ehc
     - :ref:`STEBBS blocks present <validation-rule-stebbs-blocks-present>`, :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`
   * - ``thickness_hot_water_tank_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``temperature_mains_water``
     - number
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``surface_area_hot_water_tank``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``setpoint_temperature_heating_water``
     - number: ``< 100``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``emissivity_hot_water_tank_wall``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``thickness_hot_water_vessel_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``volume_hot_water``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``surface_area_hot_water``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``rate_flow_hot_water``
     - number: ``>= 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``specific_heat_capacity_hot_water``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``specific_heat_capacity_hot_water_tank_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``specific_heat_capacity_hot_water_vessel_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``density_hot_water``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``density_hot_water_tank_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``density_hot_water_vessel_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``conductivity_hot_water_tank_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_hot_water_tank_wall_internal``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_hot_water_tank_wall_external``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``conductivity_hot_water_vessel_wall``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_hot_water_tank_vessel_internal``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``convection_coefficient_hot_water_tank_vessel_external``
     - number: ``> 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``emissivity_hot_water_vessel_wall``
     - number: ``>= 0`` and ``<= 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``efficiency_heating_system_water``
     - number: ``> 0`` and ``< 1``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``power_density_lighting``
     - number: ``>= 0``
     - stebbs.enabled is true
     - :ref:`Required STEBBS inputs <validation-rule-stebbs-required-parameters>`
     - -
   * - ``profile_appliance.{working_day,holiday}``
     - one entry per time of day (number)
     - stebbs.enabled is true
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Ten-minute profile time keys <validation-rule-ten-minute-profile-keys>`
     - -
   * - ``profile_flow_hot_water.{working_day,holiday}``
     - one entry per time of day (number)
     - stebbs.enabled is true
     - :ref:`Hot water flow profile <validation-rule-stebbs-props>`, :ref:`Complete ten-minute profiles <validation-rule-stebbs-ten-minute-profiles-complete>`, :ref:`Ten-minute profile time keys <validation-rule-ten-minute-profile-keys>`
     - -

Fields of ``sites[*].properties.spartacus``
-------------------------------------------

Rules on the block itself: :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`.

.. list-table:: Fields of sites[*].properties.spartacus (16 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``air_ext_lw``
     - number
     - net_radiation is spartacus
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``air_ext_sw``
     - number
     - net_radiation is spartacus
     - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``air_ssa_lw``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``air_ssa_sw``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``ground_albedo_dir_mult_fact``
     - number: ``>= 0``
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - :ref:`Direct-beam albedo multipliers <validation-rule-spartacus-direct-albedo>`
   * - ``n_stream_lw_urban``
     - whole number
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``n_stream_sw_urban``
     - whole number
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``n_stream_lw_forest``
     - whole number
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``n_stream_sw_forest``
     - whole number
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``n_vegetation_region_urban``
     - whole number
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``n_vegetation_region_forest``
     - whole number
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``use_sw_direct_albedo``
     - number
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``veg_contact_fraction_const``
     - number
     - net_radiation is spartacus, and land_cover.bldgs.sfr > 0, and land_cover.evetr.sfr + land_cover.dectr.sfr > 0
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``veg_fsd_const``
     - number
     - net_radiation is spartacus, and land_cover.evetr.sfr + land_cover.dectr.sfr > 0, and (land_cover.bldgs.sfr > 0, and spartacus.n_vegetation_region_urban > 1; or land_cover.bldgs.sfr is 0, and spartacus.n_vegetation_region_forest > 1)
     - :ref:`Inputs of roofs, walls and vertical layers <validation-rule-layer-inputs-present>`, :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``veg_ssa_lw``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -
   * - ``veg_ssa_sw``
     - number: ``>= 0`` and ``<= 1``
     - net_radiation is spartacus
     - :ref:`SPARTACUS inputs <validation-rule-spartacus-inputs-present>`
     - -

Fields of ``sites[*].properties.lumps``
---------------------------------------

Rules on the block itself: :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`.

.. list-table:: Fields of sites[*].properties.lumps (4 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``raincover``
     - number: ``>= 0`` and ``<= 1``
     - always
     - -
     - -
   * - ``rainmaxres``
     - number: ``>= 0`` and ``<= 20``
     - always
     - -
     - -
   * - ``drainrt``
     - number: ``>= 0`` and ``<= 1``
     - always
     - -
     - -
   * - ``veg_type``
     - whole number: ``>= 1`` and ``<= 2``
     - always
     - -
     - -

Fields of ``model.physics``
---------------------------

Rules on the block itself: :ref:`Required physics options <validation-rule-physics-params>`.

In ``sample_config.yml``, look under ``model.physics``. The dots below
show nested YAML mappings. Give each setting in only one place,
even if the values agree.

- For ``laimethod``, edit ``leaf_area_index: modelled``.
- For ``snow_use``, edit ``snow: disabled``.
- For ``ohm_inc_qf``, edit ``storage_heat.ohm.include_qf: false``.
- For ``sw_dn_direct_frac`` (marked *internal* in the table), edit
  ``kdown_split_method.constant.sw_dn_direct_frac: 0.45``.

With ``storage_heat: dyohm_building``, set ``ohm_inc_qf`` directly under
``model.physics``. It applies to the non-building surfaces.

.. list-table:: Fields of model.physics (30 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``net_radiation``
     - option: one of 13 options
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Compatible physics options <validation-rule-option-dependencies>`
   * - ``kdown_split_method``
     - option: one of ``forcing``, ``constant``, ``perez``, ``reindl``
     - always
     - -
     - -
   * - ``sw_dn_direct_frac``
     - number: ``>= 0`` and ``<= 1`` (internal)
     - always
     - -
     - -
   * - ``emissions``
     - option: one of 32 options
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Compatible physics options <validation-rule-option-dependencies>`
   * - ``storage_heat``
     - option: one of ``observed``, ``ohm``, ``ehc``, ``dyohm``, ``stebbs``, ``dyohm_building``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Compatible physics options <validation-rule-option-dependencies>`
   * - ``ohm_inc_qf``
     - option: one of ``exclude``, ``include``
     - storage_heat is ohm or dyohm_building
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`, :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`
     - :ref:`Compatible physics options <validation-rule-option-dependencies>`
   * - ``ehc_surface_coupling``
     - option: one of ``explicit``, ``implicit``
     - storage_heat is ehc
     - :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`
     - -
   * - ``control_ehc_stability``
     - option: one of ``off``, ``relax``, ``secant``
     - ehc_surface_coupling is implicit, and storage_heat is ehc
     - :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`
     - -
   * - ``control_ehc_initial_profile``
     - true or false: ``true`` or ``false``
     - ehc_surface_coupling is implicit, and storage_heat is ehc
     - :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`
     - -
   * - ``resistance_ehc_indoor_roof``
     - number: ``>= 0``
     - ehc_surface_coupling is implicit, and storage_heat is ehc
     - :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`
     - -
   * - ``resistance_ehc_indoor_wall``
     - number: ``>= 0``
     - ehc_surface_coupling is implicit, and storage_heat is ehc
     - :ref:`Physics scheme fields set <validation-rule-physics-scheme-fields-present>`
     - -
   * - ``roughness_length_momentum``
     - option: one of ``fixed``, ``variable``, ``macdonald``, ``lambdap_dependent``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Roughness length of the MacDonald method <validation-rule-macdonald-roughness-length>`
   * - ``roughness_length_heat``
     - option: one of ``B82``, ``K09``, ``VG00``, ``K07``, ``adaptive``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Heat roughness option without buildings <validation-rule-heat-roughness-without-buildings>`
   * - ``stability``
     - option: one of ``hoegstrom``, ``CN98``, ``BH71``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Compatible physics options <validation-rule-option-dependencies>`
   * - ``soil_moisture``
     - option: one of ``modelled``, ``observed``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - -
   * - ``water_use``
     - option: one of ``modelled``, ``observed``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - -
   * - ``laimethod``
     - option: one of ``observed``, ``modelled``
     - always
     - -
     - -
   * - ``evapmethod``
     - whole number: ``>= 1`` and ``<= 2`` (internal)
     - always
     - -
     - -
   * - ``roughness_sublayer``
     - option: one of ``most``, ``HF08``, ``variable``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Canopy for the forced RSL profile <validation-rule-forced-rsl-canopy>`, :ref:`Compatible physics options <validation-rule-option-dependencies>`
   * - ``frontal_area_index``
     - option: one of ``observed``, ``modelled``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - -
   * - ``roughness_sublayer_level``
     - option: one of ``none``, ``basic``, ``detailed``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - -
   * - ``surface_conductance``
     - option: one of ``J11``, ``W16``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - -
   * - ``snow_use``
     - option: one of ``disabled``, ``enabled``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Experimental schemes in use <validation-rule-experimental-features>`, :ref:`Required physics options <validation-rule-physics-params>`
     - -
   * - ``stebbs.enabled``
     - true or false: ``true`` or ``false``
     - always
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Experimental schemes in use <validation-rule-experimental-features>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Compatible physics options <validation-rule-option-dependencies>`
   * - ``stebbs.capacitance``
     - option: one of ``default``, ``provided``, ``parameterise``
     - stebbs.enabled is true
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - :ref:`Compatible physics options <validation-rule-option-dependencies>`
   * - ``stebbs.setpoint``
     - option: one of ``constant``, ``dependent``, ``scheduled``
     - stebbs.enabled is true
     - :ref:`Physics options not left empty <validation-rule-critical-physics-nulls>`, :ref:`Required physics options <validation-rule-physics-params>`
     - -
   * - ``stebbs.same_albedo_wall``
     - option: one of ``disabled``, ``enabled``
     - never
     - :ref:`Facet albedos not checked <validation-rule-same-albedo>`
     - :ref:`Unused window or external-wall inputs <validation-rule-wwr-wall-window-cleanup>`
   * - ``stebbs.same_albedo_roof``
     - option: one of ``disabled``, ``enabled``
     - never
     - :ref:`Facet albedos not checked <validation-rule-same-albedo>`
     - -
   * - ``stebbs.same_emissivity_wall``
     - option: one of ``disabled``, ``enabled``
     - never
     - :ref:`Facet emissivities not checked <validation-rule-same-emissivity>`
     - :ref:`Unused window or external-wall inputs <validation-rule-wwr-wall-window-cleanup>`
   * - ``stebbs.same_emissivity_roof``
     - option: one of ``disabled``, ``enabled``
     - never
     - :ref:`Facet emissivities not checked <validation-rule-same-emissivity>`
     - -

Fields of ``model.control``
---------------------------

.. list-table:: Fields of model.control (15 fields)
   :header-rows: 1
   :widths: 24 16 22 19 19
   :class: rulebook-table

   * - Field
     - Type and limits
     - Read when
     - Judged alone
     - Judged with others
   * - ``tstep``
     - whole number: ``> 0``
     - always
     - -
     - :ref:`Forcing files readable and valid <validation-rule-forcing-data>`, :ref:`Output frequency and timestep <validation-rule-output-frequency-timestep>`, :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`, :ref:`Forcing covers the run period <validation-rule-run-period>`
   * - ``kdownzen``
     - whole number (internal)
     - never
     - -
     - -
   * - ``diagnose``
     - whole number (internal)
     - always
     - -
     - -
   * - ``flag_test``
     - whole number: ``>= 0`` and ``<= 1`` (internal)
     - always
     - -
     - -
   * - ``start_time``
     - text (worked out)
     - always
     - :ref:`Invalid start or end time <validation-rule-simulation-bounds>`
     - :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`, :ref:`Forcing files readable and valid <validation-rule-forcing-data>`, :ref:`Site location <validation-rule-geographic>`, :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>`, :ref:`Irrigation season window <validation-rule-irrigation>`, :ref:`Forcing covers the run period <validation-rule-run-period>`, :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>`
   * - ``end_time``
     - text (worked out)
     - always
     - :ref:`Invalid start or end time <validation-rule-simulation-bounds>`
     - :ref:`Forcing files readable and valid <validation-rule-forcing-data>`, :ref:`Forcing covers the run period <validation-rule-run-period>`
   * - ``output.format``
     - option: one of ``txt``, ``parquet``
     - always
     - -
     - -
   * - ``output.freq``
     - whole number (worked out)
     - always
     - -
     - :ref:`Output frequency and timestep <validation-rule-output-frequency-timestep>`, :ref:`Output interval and clocks <validation-rule-output-stream-chunk>`, :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`
   * - ``output.groups``
     - list (text) (worked out)
     - always
     - -
     - :ref:`Provisional output groups <validation-rule-output-provisional-groups>`, :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`
   * - ``output.include_provisional``
     - true or false: ``true`` or ``false``
     - always
     - -
     - :ref:`Provisional output groups <validation-rule-output-provisional-groups>`, :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`
   * - ``output.dir``
     - text (worked out)
     - always
     - -
     - -
   * - ``output.timestamp_reference``
     - option: one of ``follow``, ``utc``, ``local_standard_time``, ``daylight`` (worked out)
     - always
     - -
     - :ref:`Output time zone and daylight saving <validation-rule-output-daylight-timezone>`, :ref:`Output interval and clocks <validation-rule-output-stream-chunk>`, :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`
   * - ``output.stream_chunk``
     - whole number
     - always
     - -
     - :ref:`Output interval and clocks <validation-rule-output-stream-chunk>`, :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`
   * - ``forcing.file``
     - text or list (text)
     - always
     - :ref:`Forcing files readable and valid <validation-rule-forcing-data>`, :ref:`Observed longwave radiation forcing <validation-rule-net-radiation-observed-ldown-sample-forcing>`
     - :ref:`Forcing files readable and valid <validation-rule-forcing-data>`, :ref:`Forcing covers the run period <validation-rule-run-period>`
   * - ``forcing.timestamp_reference``
     - option: one of ``local_standard_time``, ``utc``
     - always
     - -
     - :ref:`Output interval and clocks <validation-rule-output-stream-chunk>`, :ref:`Restart and streaming output settings <validation-rule-restart-readiness>`
