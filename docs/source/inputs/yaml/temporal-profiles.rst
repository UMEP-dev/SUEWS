:doc-source: hand-written

.. _temporal_profiles:

Temporal Profiles
=================

SUEWS (Surface Urban Energy and Water Balance Scheme) uses the following
profile containers in its YAML configuration.
The container determines the keys; the consuming calculation determines
whether values are weights, physical quantities or switches.

Keys and timing
---------------

* :doc:`config-reference/dayprofile` has two scalar keys, ``working_day``
  and ``holiday``; it is not a day-of-year series.
* :doc:`config-reference/weeklyprofile` has seven scalar keys: ``monday``,
  ``tuesday``, ``wednesday``, ``thursday``, ``friday``, ``saturday``, ``sunday``.
  SuPy maps them Sunday first (``sunday`` at index 0 through ``saturday`` at
  index 6) when converting to or from the legacy ``df_state`` array and
  ``SUEWS_Irrigation.txt`` columns ``DayWat(1)``--``DayWat(7)`` /
  ``DayWatPer(1)``--``DayWatPer(7)``.
  The irrigation reader applies each named weekday on its own calendar day
  (``sunday`` on Sunday through ``saturday`` on Saturday).
* :doc:`config-reference/hourlyprofile` and
  :doc:`config-reference/daynighthourlyprofile` have ``working_day`` and
  ``holiday`` mappings, each with all 24 keys ``"1"`` through ``"24"``.
  Key ``"1"`` starts at 00:00 and key ``"24"`` at 23:00; the corresponding
  kernel indices are 0--23.
* :doc:`config-reference/tenminuteprofile`,
  :doc:`config-reference/heatingsetpointprofile` and
  :doc:`config-reference/coolingsetpointprofile` have the same two mappings,
  each with all 144 keys ``"1"`` through ``"144"``.
  Key ``"1"`` covers 00:00--00:10 and key ``"144"`` covers 23:50--24:00
  (start included, end excluded); kernel indices are 0--143.

For the two-day-type containers, ``working_day`` is selected Monday to Friday
and ``holiday`` on Saturday and Sunday.
This selection uses the weekday only, without a public-holiday calendar.

The hourly anthropogenic profiles interpolate linearly from the current
hour's value towards the next hour's value, wrapping from key ``"24"`` to
key ``"1"`` of the same day type.
``get_Prof_SpecTime_inst`` uses raw values;
``get_Prof_SpecTime_mean`` first divides by the mean of the 24 values.
Neither computes a timestep average.
The irrigation reader divides by the daily sum, interpolates in the same way,
then multiplies by the timestep in seconds divided by 3600.
A zero daily sum gives zero in the normalising readers.
Anthropogenic and irrigation lookups subtract the configured daylight-saving
offset from the hour, wrapping a negative hour to 23.
Snow uses the hour directly, without interpolation; STEBBS selects the
10-minute slot directly from the hour and minute, without interpolation or
normalisation.

Fields and value treatment
--------------------------

Paths below are relative to ``sites[].properties``.
``heat`` and ``co2`` abbreviate ``anthropogenic_emissions.heat`` and
``anthropogenic_emissions.co2``.
Defaults are the data-model values when the containing block is present and
the field is omitted, not recommended site parameters.
``1 / 0`` means ``working_day: 1.0`` and ``holiday: 0.0``;
other defaults apply to every entry in both day types, or all seven weekdays.
Former names are shown in brackets once.

.. include:: _generated/temporal_profiles_table.rst.inc

Defaults
--------

The asymmetric ``DayProfile`` default is ``working_day: 1.0`` and
``holiday: 0.0``; similarly, ``heat.popdensnighttime`` defaults to ``10.0``
people per hectare.
These are backward-compatibility placeholders rather than calibrated site
parameters: omitting an active ``AnthropogenicHeat`` field (or omitting
``working_day`` or ``holiday`` inside such a ``DayProfile``) applies those
placeholder values and emits a ``UserWarning`` when loaded via
``SUEWSConfig.from_yaml`` or ``SUEWSConfig.from_dict`` when
``model.physics.emissions`` is neither ``observed`` nor ``stebbs``.
Specify site-specific working-day, holiday, and night-time population density
values explicitly for active emissions runs.

The uniform ``HourlyProfile`` default is 1/24 in both day types.
It becomes a constant multiplier of 1 for mean-normalised profiles and equal
hourly weights for irrigation, and never enables the exactly-1 snow-clearing
switch.
``heat.popprof_24hr`` and ``co2.profile_human_activity_24hr`` override that
default to uniform ``1.0`` (night level) on their validated ``[1.0, 2.0]``
transition scale, and the shipped configurations supply canonical ``[1.0, 2.0]``
diurnal schedules (legacy ``801``/``802`` for population and ``55663``/``55664``
for human activity).
Choose values for the consuming calculation: the generic 1/144 ten-minute
default is read raw, while heating and cooling setpoint defaults are 0 and
100 degrees Celsius respectively.
