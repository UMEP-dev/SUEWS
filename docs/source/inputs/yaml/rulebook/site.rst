:doc-source: generated
:doc-generator: docs/generate_rulebook_rst.py

.. _validation-rulebook-site:

Site checks
===========

Scheduled checks for each site entry. Unless stated otherwise, all paths on this page live under ``sites[*]``.

``properties``
--------------

.. list-table:: properties (13 rules)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it checks
     - Level
   * - :ref:`Anthropogenic emission inputs <validation-rule-anthropogenic-emission-inputs-present>`
     - Check population, fossil fuel fractions and emissions profile finiteness.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Forcing height above computed roughness <validation-rule-forcing-height-above-computed-roughness>`
     - Keep ``z`` above the computed displacement height by more than the roughness length.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Forcing height above roughness <validation-rule-forcing-height-above-roughness>`
     - Keep ``z`` above ``zdm_in`` by more than the roughness length ``z0m_in``.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Forcing measurement height <validation-rule-forcing-height>`
     - Validate the forcing height against building and effective RSL canopy height.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Heat, population and traffic inputs <validation-rule-anthropogenic-heat-inputs-present>`
     - Require the heat, population and traffic values that the emissions option reads.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Metabolism, vehicle and CO2 values <validation-rule-co2-parameters-present>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - Require the heat and CO2 parameters that the emissions option reads.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Roughness length below displacement height <validation-rule-roughness-length-order>`
     - Refuse a roughness length ``z0m_in`` not below the displacement ``zdm_in``.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Site fields needed by schemes <validation-rule-site-required-scheme-fields>`
     - Refuse site fields and blocks that are null where the model needs them.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Site location <validation-rule-geographic>`
     - Validate site coordinates and related location parameters.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Snow parameter limits <validation-rule-snow-parameter-order>`
     - Check that the snow parameters are finite, in range and in order.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Traffic rate basis <validation-rule-traffic-rate-basis>`
     - Require a traffic-rate basis of 1 (per area) or 2 (per capita).
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Daylight saving dates <validation-rule-dls-schedule-mismatch>`
     - Note when configured DST days differ from the site's computed schedule.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Site time zone from location <validation-rule-dls-timezone-fix>` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`
     - From the site's ``lat`` and ``lng`` and the model year, computes the UTC offset and daylight-saving schedule.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-anthropogenic-emission-inputs-present:

Anthropogenic emission inputs
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``anthropogenic_emission_inputs_present``

Check population, fossil fuel fractions and emissions profile finiteness.

A missing value is left to ``anthropogenic_heat_inputs_present`` and
``co2_parameters_present``, except that the ``co2`` block may not be null.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>` (11 settings)

.. _validation-rule-forcing-height-above-computed-roughness:

Forcing height above computed roughness
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``forcing_height_above_computed_roughness``

*Applies when:* roughness_length_momentum is variable, macdonald or lambdap_dependent.

Keep ``z`` above the computed displacement height by more than the roughness length.

The model computes the two heights from the land cover, the heights and
frontal areas of buildings and trees, and the porosity of the trees. The
porosity of deciduous trees changes with their leaves, so ``z`` must be high
enough for every porosity they can reach during a run, whatever the season
of the run. Other porosities than the initial one count only where the
porosity can change, that is, where ``lai_max`` is greater than ``lai_min``.

- The margin is the kernel's: ``z`` minus the displacement height must
  exceed the roughness length times ``exp(0.001)``.
- A missing, null or non-numeric input is left to its own checks.
- Where ``lai_max`` is not greater than ``lai_min``, the run still keeps the
  initial porosity within its two limits, so an initial porosity outside
  them is judged both as given and as kept.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`forcing.height_below_canopy`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.frontal_area_index <modelphysics.frontal_area_index>`, :input:option:`model.physics.roughness_length_momentum <modelphysics.roughness_length_momentum>`, :input:option:`sites[*].initial_states.dectr.porosity_id <initialstatedectr.porosity_id>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (17 settings), :input:option:`sites[*].properties.surfacearea <siteproperties.surfacearea>`, :input:option:`sites[*].properties.z <siteproperties.z>`

.. _validation-rule-forcing-height-above-roughness:

Forcing height above roughness
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``forcing_height_above_roughness``

*Applies when:* roughness_length_momentum is fixed.

Keep ``z`` above ``zdm_in`` by more than the roughness length ``z0m_in``.

- The margin is the kernel's: ``z - zdm_in`` must exceed ``z0m_in`` times
  ``exp(0.001)``.
- Roughness methods that compute the two heights have a check of their
  own, ``forcing_height_above_computed_roughness``.
- A missing, null or non-numeric ``z``, ``zdm_in`` or ``z0m_in`` is left to
  its own checks.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.wrong_order`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.roughness_length_momentum <modelphysics.roughness_length_momentum>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.z <siteproperties.z>`, :input:option:`sites[*].properties.z0m_in <siteproperties.z0m_in>`, :input:option:`sites[*].properties.zdm_in <siteproperties.zdm_in>`

.. _validation-rule-forcing-height:

Forcing measurement height
~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``forcing_height``

*Applies when:* sites with buildings (bldgs.sfr > 0) or with the RSL branch active.

Validate the forcing height against building and effective RSL canopy height.

For each site with buildings, the forcing height ``z`` must be a finite
number strictly above the mean building height ``bldgh`` (``z <= 0`` or
``z <= bldgh`` is an error). When the roughness sublayer (RSL) branch is
active (``roughness_sublayer`` is ``HF08``, or ``variable`` selects it), ``z`` must
also strictly exceed the porosity-weighted effective canopy height
``zH_RSL`` combining buildings and trees (matching kernel error 119).
The canopy height changes with the leaves of deciduous trees, so it is the
highest over the porosity they can reach during a run, whatever the season
of the run. Other porosities than the initial one count only where the
porosity can change, that is, where ``lai_max`` is greater than ``lai_min``.
Recommended bounds lie between a lower and an upper multiple of ``bldgh``:
the lower multiple is 2 when the building fraction ``sfr`` is below 0.35
and 1.5 otherwise, and the upper multiple is 5. Values above the canopy
floor but outside this envelope, as well as the same bounds applied to the
maximum building height (the largest of ``bldgh``, the STEBBS
``archetype_height`` and the SPARTACUS top-layer height, where those
schemes are active), give warnings.

- Sites without buildings (``bldgs.sfr <= 0``) get no building-height
  checks, because there is no building height to scale ``z`` against.
  When the RSL branch is active they must still satisfy ``z > zH_RSL``;
  under forced RSL (``roughness_sublayer: HF08``) ``zH_RSL`` is at least
  2 m even with no buildings or trees.
- Sites with no ``z`` are skipped; a missing ``bldgh`` or building
  ``sfr`` is reported as a warning.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`forcing.height_below_canopy`, :term:`forcing.height_unchecked`, :term:`forcing.height_unusual`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.roughness_sublayer <modelphysics.roughness_sublayer>`, :input:option:`sites[*].properties.z <siteproperties.z>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (10 settings), :input:option:`sites[*].initial_states.dectr.porosity_id <initialstatedectr.porosity_id>`, :input:option:`sites[*].properties.building_archetype.archetype_height <archetypeproperties.archetype_height>`, :input:option:`sites[*].properties.vertical_layers.height <verticallayers.height>`

.. _validation-rule-anthropogenic-heat-inputs-present:

Heat, population and traffic inputs
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``anthropogenic_heat_inputs_present``

*Applies when:* emissions models heat, or is observed with storage_heat ehc.

Require the heat, population and traffic values that the emissions option reads.

None has a default: two sites with the same options differ in them. Those
given by day need both ``working_day`` and ``holiday``, and those given by
the hour need their profile.

Every option that models heat needs ``baset_heating``. ``heat: J11`` also
needs ``qf_a``, ``qf_b``, ``qf_c``, ``baset_cooling`` and the population
densities; ``heat: L11`` needs ``ah_min`` and ``ah_slope_heating``; and
``heat: L11_UPDATED`` needs these two, ``ah_slope_cooling`` and
``baset_cooling``. ``ahprof_24hr`` is needed unless traffic and buildings are
modelled in detail without CO2.

The options that model CO2 or work in detail, and storage heat ``ehc``, use
the heat of people and split the heat. They need the population densities,
``popprof_24hr``, ``profile_human_activity_24hr`` and ``qf0_beu``, of which
``ehc`` needs ``qf0_beu`` with observed heat too. ``traffic_rate`` and
``profile_traffic_24hr`` are needed in detail, and
``emission_factor_co2_vehicle`` with CO2. If a site has none of the needed
values of ``heat``, the block is reported once.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>` (29 settings)

.. _validation-rule-co2-parameters-present:

Metabolism, vehicle and CO2 values
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``co2_parameters_present``

*Applies when:* Anthropogenic emissions are active.

Require the heat and CO2 parameters that the emissions option reads.

The two bounds of metabolic heat are needed with the detailed options, with
the options that model CO2, and with storage heat ``ehc``, whose output
shows the heat of buildings. The detailed options also read the vehicle
energy factor and the basis of the traffic rate. The options that model CO2
read the fuel and vehicle factors, the fossil fuel fractions and the bounds
of metabolic CO2, and those among them that model the biogenic flux also the
CO2 point source. None has a default.
A file that leaves them out can be loaded, but not run, except that the
point source must be given on loading too.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>` (10 settings)

.. _validation-rule-roughness-length-order:

Roughness length below displacement height
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``roughness_length_order``

*Applies when:* z0m_in and zdm_in are read (fixed momentum roughness or RSL other than HF08).

Refuse a roughness length ``z0m_in`` not below the displacement ``zdm_in``.

Missing or null ``z0m_in`` / ``zdm_in`` values are reported by
``site_required_scheme_fields``; values that are not finite numbers are
left to their fields.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.wrong_order`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`model.physics.roughness_length_momentum <modelphysics.roughness_length_momentum>`, :input:option:`model.physics.roughness_sublayer <modelphysics.roughness_sublayer>`, :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.z0m_in <siteproperties.z0m_in>`, :input:option:`sites[*].properties.zdm_in <siteproperties.zdm_in>`

.. _validation-rule-site-required-scheme-fields:

Site fields needed by schemes
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``site_required_scheme_fields``

*Applies when:* always; scheme blocks only where their scheme reads them.

Refuse site fields and blocks that are null where the model needs them.

Every site needs ``alt``, ``surfacearea``, ``z``, ``lumps``,
``conductance``, ``irrigation``, ``anthropogenic_emissions`` and
``land_cover``. ``z0m_in`` and ``zdm_in`` are needed where they are read
(fixed momentum roughness, or a roughness sublayer method other than HF08),
``pipecapacity`` when a non-water surface
is present and ``runofftowater`` when such surfaces drain to open water.

- Omitted site blocks (``lumps``, ``conductance``, ``irrigation``,
  ``anthropogenic_emissions``, ``land_cover``) are not reported here, nor is
  ``{}``. The rules for the values of a block name those that the run needs.
- Site scalars without defaults (``alt``, ``surfacearea``, ``z``, and
  when active ``z0m_in``, ``zdm_in``, ``pipecapacity``, ``runofftowater``)
  are reported when omitted or null.
- ``lat``, ``lng`` and ``timezone`` are reported by ``geographic``.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.roughness_length_momentum <modelphysics.roughness_length_momentum>`, :input:option:`model.physics.roughness_sublayer <modelphysics.roughness_sublayer>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (7 settings), :input:option:`sites[*].properties.alt <siteproperties.alt>`, :input:option:`sites[*].properties.surfacearea <siteproperties.surfacearea>`, :input:option:`sites[*].properties.z <siteproperties.z>`, :input:option:`sites[*].properties.lumps <siteproperties.lumps>`, :input:option:`sites[*].properties.conductance <siteproperties.conductance>`, :input:option:`sites[*].properties.irrigation <siteproperties.irrigation>`, :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>`, :input:option:`sites[*].properties.z0m_in <siteproperties.z0m_in>`, :input:option:`sites[*].properties.zdm_in <siteproperties.zdm_in>`, :input:option:`sites[*].properties.pipecapacity <siteproperties.pipecapacity>`, :input:option:`sites[*].properties.runofftowater <siteproperties.runofftowater>`

.. _validation-rule-geographic:

Site location
~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``geographic``

Validate site coordinates and related location parameters.

For each site, latitude ``lat``, longitude ``lng`` and fixed UTC offset
``timezone`` must be present, numeric and within range; missing or null
``timezone`` is a blocking error, while ``dls_timezone_fix`` proposes the
coordinate-derived UTC offset when an explicit ``timezone`` differs from
the site's location. The daylight-saving days
``startdls`` and ``enddls`` under ``anthropogenic_emissions`` are
checked as a pair when given; a half-specified pair, or a location
whose daylight-saving schedule has more than one period in the year,
is reported.

- ``lat`` must lie between -90 and 90 degrees.
- ``lng`` must lie between -180 and 180 degrees.
- A pass result is added for a site with no geographic errors.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`geography.dls_incomplete`, :term:`geography.dls_lookup_unavailable`, :term:`geography.dls_unsupported_schedule`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.lat <siteproperties.lat>`, :input:option:`sites[*].properties.lng <siteproperties.lng>`, :input:option:`sites[*].properties.timezone <siteproperties.timezone>`, :input:option:`sites[*].properties.anthropogenic_emissions.enddls <anthropogenicemissions.enddls>`, :input:option:`sites[*].properties.anthropogenic_emissions.startdls <anthropogenicemissions.startdls>`, :input:option:`model.control.start_time <modelcontrol.start_time>`

.. _validation-rule-snow-parameter-order:

Snow parameter limits
~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``snow_parameter_order``

*Applies when:* snow_use is enabled.

Check that the snow parameters are finite, in range and in order.

Every numeric snow parameter with a default holds a finite number, the
minimum water holding capacity and albedo are below their maxima, these four
values and the snow emissivity are in [0, 1], and the precipitation that
resets the albedo is not negative.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_order`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`sites[*].properties.snow <siteproperties.snow>` (13 settings)

.. _validation-rule-traffic-rate-basis:

Traffic rate basis
~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``traffic_rate_basis``

*Applies when:* emissions has co2.anthropogenic set to detailed.

Require a traffic-rate basis of 1 (per area) or 2 (per capita).

The detailed emissions methods read
``anthropogenic_emissions.co2.type_traffic_rate`` and stop the run for any
other number, infinity and NaN included, quoted or not. A missing or null
value is left to ``co2_parameters_present``, and other text to its field check.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.not_allowed`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`sites[*].properties.anthropogenic_emissions.co2.type_traffic_rate <co2params.type_traffic_rate>`

.. _validation-rule-dls-schedule-mismatch:

Daylight saving dates
~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``dls_schedule_mismatch``

*Applies when:* start date set and a site gives both startdls and enddls.

Note when configured DST days differ from the site's computed schedule.

The schedule is computed from the site coordinates for the year of
``model.control.start_time``. Sites whose pair is invalid or half set, or
whose schedule has several periods or a shift other than one hour, are
reported by ``geographic`` and not compared here.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`geography.dls_schedule_mismatch`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.control.start_time <modelcontrol.start_time>`, :input:option:`sites[*].properties.lat <siteproperties.lat>`, :input:option:`sites[*].properties.lng <siteproperties.lng>`, :input:option:`sites[*].properties.anthropogenic_emissions.startdls <anthropogenicemissions.startdls>`, :input:option:`sites[*].properties.anthropogenic_emissions.enddls <anthropogenicemissions.enddls>`

.. _validation-rule-dls-timezone-fix:

Site time zone from location
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`  Rule ID: ``dls_timezone_fix``

*Applies when:* start date set; timezone differs from the computed offset or DST pair half-specified (never overwrites a full DST pair).

From the site's ``lat`` and ``lng`` and the model year, computes the UTC offset
and daylight-saving schedule. Proposes setting ``timezone`` when it differs
from the computed offset. When exactly one of ``startdls`` and ``enddls`` is
set under ``anthropogenic_emissions``, proposes the missing day; a complete
pair is never overwritten. Needs a start date.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.omitted`, :term:`geography.timezone_mismatch`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].properties.anthropogenic_emissions.enddls <anthropogenicemissions.enddls>`, :input:option:`sites[*].properties.anthropogenic_emissions.startdls <anthropogenicemissions.startdls>`, :input:option:`sites[*].properties.lat <siteproperties.lat>`, :input:option:`sites[*].properties.lng <siteproperties.lng>`, :input:option:`sites[*].properties.timezone <siteproperties.timezone>`

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].properties.timezone <siteproperties.timezone>`, :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>`

``properties.irrigation``
-------------------------

All rules in this section are :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`.

.. list-table:: properties.irrigation (6 rules)
   :header-rows: 1
   :widths: 30 70
   :class: rulebook-table

   * - Rule
     - What it checks
   * - :ref:`Complete hourly profiles <validation-rule-hourly-profile-complete>`
     - Check hourly coverage, slot values and day/night bounds for the four owners.
   * - :ref:`Empty values read by active schemes <validation-rule-active-scheme-nulls>` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`
     - Check for explicit nulls that an active scheme reads.
   * - :ref:`Irrigation season window <validation-rule-irrigation>`
     - Validate the irrigation window for sites with modelled irrigation.
   * - :ref:`Numbers that cannot be negative <validation-rule-numbers-not-negative>`
     - Refuse a negative number where only zero and above has a meaning.
   * - :ref:`Usable irrigation inputs <validation-rule-irrigation-engine-inputs-present>`
     - Refuse irrigation inputs the engine reads that are null or unusable.
   * - :ref:`Water use weekdays <validation-rule-irrigation-weekday-flags>`
     - Check every supplied weekday flag when water use is modelled.

.. _validation-rule-hourly-profile-complete:

Complete hourly profiles
~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``hourly_profile_complete``

Check hourly coverage, slot values and day/night bounds for the four owners.

A snow or irrigation profile that is left out or empty (``{}``) defaults to a
complete one. An irrigation profile set to null while modelled irrigation
reads it reports ``field.needed_by_scheme`` rather than
``profile.incomplete``. A profile of the anthropogenic emissions has no
default: ``anthropogenic_heat_inputs_present`` names one that is missing. A
non-mapping profile value, missing day mapping, or incomplete or malformed
profile stays ``profile.incomplete`` (or ``profile.bad_keys``). For
``snow.snow_profile_24hr``, ``snow_block_present`` owns absent or
non-mapping profile diagnostics and this rule validates only supplied
mapping profiles.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.needed_by_scheme`, :term:`profile.bad_keys`, :term:`profile.incomplete`, :term:`value.not_finite`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`model.physics.water_use <modelphysics.water_use>`, :input:option:`sites[*].properties.irrigation <siteproperties.irrigation>` (11 settings), :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (6 settings), :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>` (8 settings), :input:option:`sites[*].properties.snow.snow_profile_24hr.working_day <hourlyprofile.working_day>`, :input:option:`sites[*].properties.snow.snow_profile_24hr.holiday <hourlyprofile.holiday>`

.. _validation-rule-active-scheme-nulls:

Empty values read by active schemes
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.` :bdg-secondary-line:`run-ready; Also checks forcing data, run period, or backend availability.`  Rule ID: ``active_scheme_nulls``

Check for explicit nulls that an active scheme reads.

A null on a defaulted land-cover parameter, or on a day of an irrigation
profile, is dropped from the engine
input instead of keeping the default, so the run is refused (gh#2087,
gh#2309).

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.emissions <modelphysics.emissions>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`model.physics.water_use <modelphysics.water_use>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (40 settings), :input:option:`sites[*].properties.irrigation <siteproperties.irrigation>` (14 settings)

.. _validation-rule-irrigation:

Irrigation season window
~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``irrigation``

*Applies when:* active modelled irrigation (water_use: modelled and any daywat == 1).

Validate the irrigation window for sites with modelled irrigation.

Applies only where irrigation is modelled (``water_use: modelled`` and
irrigation is enabled on at least one day of the week through
``daywat``). The start and end days of the irrigation season,
``ie_start`` and ``ie_end``, are either both null (no irrigation
window) or both integer days of the year: 1 to 365 in a non-leap
model year, otherwise 1 to 366. Setting only one of them is an error.
Outside the tropics, an advisory is added when a window falls outside
the local warm season.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`irrigation.season_unusual`, :term:`irrigation.window_incomplete`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.water_use <modelphysics.water_use>`, :input:option:`sites[*].properties.irrigation <siteproperties.irrigation>` (9 settings), :input:option:`model.control.start_time <modelcontrol.start_time>`, :input:option:`sites[*].properties.lat <siteproperties.lat>`

.. _validation-rule-numbers-not-negative:

Numbers that cannot be negative
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``numbers_not_negative``

*Applies when:* always; each number only where the run uses it.

Refuse a negative number where only zero and above has a meaning.

These are conductances, depths, storage capacities, drainage and respiration
coefficients, population densities, emission factors, profile values and
fractions. The model does not stop at a negative one: it calculates on and
gives a wrong result.

- A number that the run does not use is not judged, such as a plant value on a
  site without that plant, or a snow value without the snow scheme.
- A profile is judged value by value, and named once.
- ``-999`` counts as any other negative number.
- A missing or null value, or one that is no finite number, is left to other
  checks.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (53 settings), :input:option:`sites[*].properties.conductance <siteproperties.conductance>` (6 settings), :input:option:`sites[*].properties.vertical_layers.roofs.*.soil_store_capacity <rooflayer.soil_store_capacity>`, :input:option:`sites[*].properties.vertical_layers.walls.*.soil_store_capacity <walllayer.soil_store_capacity>`, :input:option:`sites[*].properties.vertical_layers.walls.*.wall_specular_frac <walllayer.wall_specular_frac>`, :input:option:`sites[*].properties.spartacus.air_ext_lw <spartacusparams.air_ext_lw>`, :input:option:`sites[*].properties.spartacus.air_ext_sw <spartacusparams.air_ext_sw>`, :input:option:`sites[*].properties.snow <siteproperties.snow>` (7 settings), :input:option:`sites[*].properties.irrigation <siteproperties.irrigation>` (8 settings), :input:option:`sites[*].properties.anthropogenic_emissions <siteproperties.anthropogenic_emissions>` (16 settings), :input:option:`sites[*].properties.stebbs.profile_appliance.working_day <tenminuteprofile.working_day>`, :input:option:`sites[*].properties.stebbs.profile_appliance.holiday <tenminuteprofile.holiday>`, :input:option:`sites[*].properties.building_archetype.profile_metabolism.working_day <tenminuteprofile.working_day>`, :input:option:`sites[*].properties.building_archetype.profile_metabolism.holiday <tenminuteprofile.holiday>`

.. _validation-rule-irrigation-engine-inputs-present:

Usable irrigation inputs
~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``irrigation_engine_inputs_present``

*Applies when:* always; each input only where water use reads it.

Refuse irrigation inputs the engine reads that are null or unusable.

Under modelled irrigation (``water_use`` modelled and a ``daywat`` flag
of 1) ``h_maintain`` is needed and ``faut`` must be a finite number in
[0, 1]; under modelled irrigation or observed water use
``internalwateruse_h`` is needed; whenever water use is modelled the
``irrigation_fraction`` of vegetation that has an area must not be null (no
other surface is irrigated). Wherever it is not read, ``faut`` must still
not be NaN or infinite.

An omitted field takes its model default (``h_maintain`` and
``internalwateruse_h`` have none); an inactive placeholder such as
``"TBD"`` is not reported.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.water_use <modelphysics.water_use>`, :input:option:`sites[*].properties.irrigation <siteproperties.irrigation>` (10 settings), :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (6 settings)

.. _validation-rule-irrigation-weekday-flags:

Water use weekdays
~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``irrigation_weekday_flags``

*Applies when:* modelled water use (water_use: modelled).

Check every supplied weekday flag when water use is modelled.

The engine reads each flag as an on/off switch. Each must be 0 or 1,
even when no other weekday enables irrigation.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`value.not_allowed`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.water_use <modelphysics.water_use>`, :input:option:`sites[*].properties.irrigation <siteproperties.irrigation>` (7 settings)

``properties.vertical_layers``
------------------------------

.. _validation-rule-vertical-layer-dimensions:

Vertical layer dimensions
~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``vertical_layer_dimensions``

*Applies when:* vertical_layers active (EHC or SPARTACUS).

Applies when vertical layers are in use (EHC storage heat or SPARTACUS
radiation). Each site's ``vertical_layers.nlayer`` must be an integer from 1 to
15; ``building_frac`` and ``building_scale`` must have ``nlayer`` entries and
``height`` ``nlayer`` + 1. With SPARTACUS, ``veg_frac``, ``veg_scale``,
``veg_ext``, ``roofs``, ``walls`` and the initial-state ``roofs`` and ``walls``
are checked too. Every length mismatch is a blocking error; arrays that are too
short are padded with nulls for the user to fill in.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_allowed`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_order`, :term:`value.wrong_type`, :term:`vertical_layers.dimension_mismatch`, :term:`vertical_layers.too_many`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.net_radiation <modelphysics.net_radiation>`, :input:option:`model.physics.storage_heat <modelphysics.storage_heat>`, :input:option:`sites[*].properties.vertical_layers <siteproperties.vertical_layers>` (18 settings), :input:option:`sites[*].initial_states.roofs <initialstates.roofs>`, :input:option:`sites[*].initial_states.walls <initialstates.walls>`

``initial_states``
------------------

.. list-table:: initial_states (6 rules)
   :header-rows: 1
   :widths: 28 58 14
   :class: rulebook-table

   * - Rule
     - What it checks
     - Level
   * - :ref:`Initial snow state limits <validation-rule-snow-initial-states-range>`
     - Check the initial snow albedo and the snow state of every surface.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Vegetation albedo limits <validation-rule-vegetation-albedo-range>`
     - Check the albedo range of evergreen trees, deciduous trees and grass.
     - :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`
   * - :ref:`Initial soil water store <validation-rule-soilstore-initialisation>` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`
     - For each active non-water surface with a soil-store capacity of at least 10 mm, inspects the initial ``soilstore``.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Initial temperatures from climate <validation-rule-initial-state-temperatures>` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`
     - Using the CRU monthly mean air temperature for the site's ``lat`` and ``lng`` in the month of the start date, proposes initial surface ``temperature`` (all layers), ``tsfc`` and ``tin``, including those of the initial-state ``roofs`` and ``walls``.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Initial vegetation albedo set <validation-rule-veg-albedo>`
     - Report vegetated surfaces whose initial albedo is unset.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`
   * - :ref:`Seasonal initial LAI and albedo <validation-rule-seasonal-lai-albedo>` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`
     - Works out the season at the start date from the site latitude.
     - :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`

.. _validation-rule-snow-initial-states-range:

Initial snow state limits
~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``snow_initial_states_range``

*Applies when:* snow_use is enabled.

Check the initial snow albedo and the snow state of every surface.

The snow albedo, snow fractions and ice fractions are in [0, 1]; snowpack,
snow water and snow density are not negative; no surface state is missing.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.snow_use <modelphysics.snow_use>`, :input:option:`sites[*].initial_states <site.initial_states>` (36 settings)

.. _validation-rule-vegetation-albedo-range:

Vegetation albedo limits
~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-danger:`Required; Errors from this rule block both public and dev modes. Warnings do not.`  Rule ID: ``vegetation_albedo_range``

Check the albedo range of evergreen trees, deciduous trees and grass.

``alb_min`` and ``alb_max`` must lie in [0, 1] with ``alb_min <=
alb_max``, and a supplied initial albedo ``alb_id`` must lie between
them. With ``strict_initial_state_bounds: false`` (legacy table sets),
an ``alb_id`` outside the range is a warning instead of an error. For a
surface without area (``sfr: 0``) each value need only lie in [0, 1].

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.missing`, :term:`field.needed_by_scheme`, :term:`initial_state.albedo_relaxed_bound`, :term:`value.not_finite`, :term:`value.out_of_range`, :term:`value.wrong_order`, :term:`value.wrong_type`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].name <site.name>`, :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`strict_initial_state_bounds <suewsconfig.strict_initial_state_bounds>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (9 settings), :input:option:`sites[*].initial_states.evetr.alb_id <initialstateevetr.alb_id>`, :input:option:`sites[*].initial_states.dectr.alb_id <initialstatedectr.alb_id>`, :input:option:`sites[*].initial_states.grass.alb_id <initialstategrass.alb_id>`

.. _validation-rule-soilstore-initialisation:

Initial soil water store
~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`  Rule ID: ``soilstore_initialisation``

*Applies when:* active non-water surfaces with a null or over-capacity soilstore.

For each active non-water surface with a soil-store capacity of at least 10 mm,
inspects the initial ``soilstore``. A null value gets a proposed value of half
the capacity (at least 10 mm); a value above capacity is reduced to the
capacity. An omitted value is reduced to the capacity only when the 150 mm
default would exceed it. A supplied value from zero to the capacity is kept,
including one below 10 mm, which the ``land_cover`` rule reports as a dry
start.

*Continued runs:* no starting value is set when a run
:ref:`continues from a saved state <validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`field.omitted`, :term:`validator.fix_oscillation`, :term:`value.out_of_range`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (12 settings), :input:option:`sites[*].initial_states <site.initial_states>` (6 settings)

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].initial_states <site.initial_states>`

.. _validation-rule-initial-state-temperatures:

Initial temperatures from climate
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`  Rule ID: ``initial_state_temperatures``

*Applies when:* start_date and site coordinates available.

Using the CRU monthly mean air temperature for the site's ``lat`` and ``lng``
in the month of the start date, proposes initial surface ``temperature`` (all
layers), ``tsfc`` and ``tin``, including those of the initial-state ``roofs``
and ``walls``. With STEBBS enabled, also proposes the initial indoor and
outdoor air temperatures and the monthly and annual air-temperature metrics.
Only fields that are present and differ from the target are changed.

*Continued runs:* no starting value is set when a run
:ref:`continues from a saved state <validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`initial_state.seasonal_value`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`model.physics.stebbs.enabled <stebbsphysics.enabled>`, :input:option:`model.control.start_time <modelcontrol.start_time>`, :input:option:`sites[*].initial_states <site.initial_states>` (27 settings), :input:option:`sites[*].properties.stebbs.temperature_air_indoor_initial <stebbsproperties.temperature_air_indoor_initial>`, :input:option:`sites[*].properties.stebbs.temperature_air_outdoor_initial <stebbsproperties.temperature_air_outdoor_initial>`, :input:option:`sites[*].properties.lat <siteproperties.lat>`, :input:option:`sites[*].properties.lng <siteproperties.lng>`, :input:option:`sites[*].properties.temperature_air_annual_mean <siteproperties.temperature_air_annual_mean>`, :input:option:`sites[*].properties.temperature_air_month_mean_diffmax <siteproperties.temperature_air_month_mean_diffmax>`

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].initial_states <site.initial_states>`, :input:option:`sites[*].properties.stebbs <siteproperties.stebbs>`, :input:option:`sites[*].properties.temperature_air_annual_mean <siteproperties.temperature_air_annual_mean>`, :input:option:`sites[*].properties.temperature_air_month_mean_diffmax <siteproperties.temperature_air_month_mean_diffmax>`

.. _validation-rule-veg-albedo:

Initial vegetation albedo set
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.`  Rule ID: ``veg_albedo``

*Applies when:* active vegetated surfaces (sfr > 0).

Report vegetated surfaces whose initial albedo is unset.

For each active evergreen-tree, deciduous-tree or grass surface
(``sfr > 0``) whose initial-state ``alb_id`` is null, an informational
notice states that the albedo will be derived from the leaf area index
state when the configuration is loaded.

*Continued runs:* when a run continues from a saved state, the starting
values judged are :ref:`those of the saved state
<validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`initial_state.computed_at_run`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover.evetr.sfr <evetrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.dectr.sfr <dectrproperties.sfr>`, :input:option:`sites[*].properties.land_cover.grass.sfr <grassproperties.sfr>`, :input:option:`sites[*].initial_states.evetr.alb_id <initialstateevetr.alb_id>`, :input:option:`sites[*].initial_states.dectr.alb_id <initialstatedectr.alb_id>`, :input:option:`sites[*].initial_states.grass.alb_id <initialstategrass.alb_id>`

.. _validation-rule-seasonal-lai-albedo:

Seasonal initial LAI and albedo
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. container:: rulebook-meta

   :bdg-info:`Advisory; Guidance only. Errors do not block either mode.` :bdg-primary-line:`suggest; Can propose a fix. Applied only with --accept or --science-fixes apply.`  Rule ID: ``seasonal_lai_albedo``

*Applies when:* start_date and site latitude available.

Works out the season at the start date from the site latitude. For active
deciduous trees, proposes an initial leaf area index ``lai_id`` (``lai_min`` in
winter, ``lai_max`` in summer, their mean in spring and autumn). For active
grass and tree surfaces, proposes an initial albedo ``alb_id`` from ``alb_min``
and ``alb_max``: the summer value (``alb_min`` for grass, ``alb_max`` for
trees) in summer and in the tropics, the opposite in winter, and their midpoint
in spring and autumn, where only an ``alb_id`` that is already set is changed.
In summer and in the tropics, proposes removing the initial snow albedo
``snowalb``.

*Continued runs:* no starting value is set when a run
:ref:`continues from a saved state <validation-rulebook-saved-states>`.

.. container:: rulebook-refs

   :bdg-secondary-line:`Problem codes; Codes this rule can emit in a validation report. Click a code for details.` :term:`initial_state.seasonal_value`, :term:`validator.fix_oscillation`

   :bdg-secondary-line:`YAML settings; YAML paths read by this rule. Click any path to open its reference.` :input:option:`sites[*].gridiv <site.gridiv>`, :input:option:`sites[*].properties.land_cover <siteproperties.land_cover>` (11 settings), :input:option:`model.control.start_time <modelcontrol.start_time>`, :input:option:`sites[*].initial_states <site.initial_states>` (5 settings), :input:option:`sites[*].properties.lat <siteproperties.lat>`

   :bdg-secondary-line:`May update; YAML paths this rule can change when a fix is applied.` :input:option:`sites[*].initial_states <site.initial_states>`
