"""DailyState output variables.

These variables provide daily accumulated state information including
heating/cooling degree days, growing degree days, LAI, and other daily metrics.
"""

from .variables import (
    OutputVariable,
    AggregationMethod,
    OutputGroup,
    OutputLevel,
)


_DEGREE_DAY_TEMPERATURE = (
    "Use forcing air temperature at cold start and when the roughness sublayer "
    "is disabled. Otherwise use the preceding step's T2 (basic) or T_10 (detailed)."
)

# LAST selects the sparse daily record; it does not describe the operation
# already performed by update_DailyState_Day/update_HDD/update_WaterUse.
# Water and temperature-departure totals use SUM across days.
# Explicit CF methods below describe those kernel-produced daily statistics.
DAILYSTATE_VARIABLES = [
    # Heating/Cooling Degree Days
    OutputVariable(
        name="HDD_daily",
        units_metadata="temperature: difference",
        cell_methods="time: sum",
        unit="K d",
        description=(
            "Daily heating degree days. Sum max(heating base temperature - air "
            "temperature, 0) times the step duration in days. An inactive heating "
            "term is missing. " + _DEGREE_DAY_TEMPERATURE
        ),
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="CDD_daily",
        units_metadata="temperature: difference",
        cell_methods="time: sum",
        unit="K d",
        description=(
            "Daily cooling degree days. Sum max(air temperature - cooling base "
            "temperature, 0) times the step duration in days. An inactive cooling "
            "term is missing. " + _DEGREE_DAY_TEMPERATURE
        ),
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="Tmean",
        cell_methods="time: mean",
        unit="degC",
        description="Daily mean air temperature, averaged over the day's timesteps from the same air temperature as Tmin and Tmax: the forcing air temperature, or T2 when roughness_sublayer_level is basic, or the RSL profile temperature T_10 when it is detailed (formerly HDD3_Tmean)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="Tmean_5d",
        cell_methods="time: mean",
        unit="degC",
        description="Smoothed daily mean air temperature, updated at each daily close from Tmean: over the first four closes of a run it is the mean of the daily values so far; from the fifth close on it is 0.8 times its previous value plus 0.2 times the day's Tmean, an exponential smoothing rather than a five-day window, in which the latest five days carry about 67% of the weight in a long run (formerly HDD4_T5d)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Precipitation and days since rain
    OutputVariable(
        name="Rain_daily",
        cell_methods="time: sum",
        unit="mm",
        description="Daily total of the forcing precipitation reported as Rain in the SUEWS group (formerly P_day)",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="DaysSinceRain",
        unit="d",
        description="Number of completed days since the last day with any precipitation: at each daily close it is reset to 0 when that day's Rain_daily is above zero and otherwise increases by 1 (formerly DaysSR)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Growing Degree Days by vegetation type
    OutputVariable(
        name="GDD_EveTr",
        units_metadata="temperature: difference",
        unit="degC",
        description="Growing degree days for evergreen trees, from the mean of the daily minimum and maximum air temperature (Tmin, Tmax)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="GDD_DecTr",
        units_metadata="temperature: difference",
        unit="degC",
        description="Growing degree days for deciduous trees, from the mean of the daily minimum and maximum air temperature (Tmin, Tmax)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="GDD_Grass",
        units_metadata="temperature: difference",
        unit="degC",
        description="Growing degree days for grass, from the mean of the daily minimum and maximum air temperature (Tmin, Tmax)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Senescence Degree Days by vegetation type
    OutputVariable(
        name="SDD_EveTr",
        units_metadata="temperature: difference",
        unit="degC",
        description="Senescence degree days for evergreen trees, from the mean of the daily minimum and maximum air temperature (Tmin, Tmax)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="SDD_DecTr",
        units_metadata="temperature: difference",
        unit="degC",
        description="Senescence degree days for deciduous trees, from the mean of the daily minimum and maximum air temperature (Tmin, Tmax)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="SDD_Grass",
        units_metadata="temperature: difference",
        unit="degC",
        description="Senescence degree days for grass, from the mean of the daily minimum and maximum air temperature (Tmin, Tmax)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Temperature extremes
    OutputVariable(
        name="Tmin",
        cell_methods="time: minimum",
        unit="degC",
        description="Daily minimum air temperature: the forcing air temperature, or T2 when roughness_sublayer_level is basic, or the RSL profile temperature T_10 when it is detailed",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="Tmax",
        cell_methods="time: maximum",
        unit="degC",
        description="Daily maximum air temperature: the forcing air temperature, or T2 when roughness_sublayer_level is basic, or the RSL profile temperature T_10 when it is detailed",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Daylight hours
    OutputVariable(
        name="DLHrs",
        cell_methods="time: sum",
        unit="h",
        description="Day length: hours with incoming shortwave radiation above 10 W m-2",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # LAI by vegetation type
    OutputVariable(
        name="LAI_EveTr",
        unit="m2 m-2",
        description="Leaf area index for evergreen trees",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="LAI_DecTr",
        unit="m2 m-2",
        description="Leaf area index for deciduous trees",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="LAI_Grass",
        unit="m2 m-2",
        description="Leaf area index for grass",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Vegetation properties
    OutputVariable(
        name="DecidCap",
        unit="kg m-2",
        description=(
            "Water storage capacity of deciduous trees, varying with LAI between its "
            "minimum and maximum"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="Porosity",
        unit="1",
        description=(
            "Porosity of deciduous trees, varying inversely with LAI; used in the plan "
            "and frontal area indices"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Albedo by vegetation type
    OutputVariable(
        name="AlbEveTr",
        unit="1",
        description="Albedo for evergreen trees",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="AlbDecTr",
        unit="1",
        description="Albedo for deciduous trees",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="AlbGrass",
        unit="1",
        description="Albedo for grass",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # LUMPS LAI
    OutputVariable(
        name="LAIlumps",
        unit="1",
        description=(
            "Vegetation phenology factor for LUMPS (0 to 1): the "
            "surface-weighted leaf area index of the vegetated surfaces over their "
            "surface-weighted maximum leaf area index"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Snow albedo
    OutputVariable(
        name="AlbSnow",
        unit="1",
        description=(
            "Albedo of the snowpack, one value shared by all snow-covered "
            "surfaces: it decreases as the snow ages (linearly below 0 degC, "
            "towards the minimum snow albedo at or above 0 degC), returns to "
            "the maximum after enough fresh snowfall, and is 0 when no "
            "surface has snow"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Snow density by surface type
    OutputVariable(
        name="DensSnow_Paved",
        unit="kg m-3",
        description="Snow density for paved surface",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="DensSnow_Bldgs",
        unit="kg m-3",
        description="Snow density for building surface",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="DensSnow_EveTr",
        unit="kg m-3",
        description="Snow density for evergreen tree surface",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="DensSnow_DecTr",
        unit="kg m-3",
        description="Snow density for deciduous tree surface",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="DensSnow_Grass",
        unit="kg m-3",
        description="Snow density for grass surface",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="DensSnow_BSoil",
        unit="kg m-3",
        description="Snow density for bare soil surface",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="DensSnow_Water",
        unit="kg m-3",
        description="Snow density for water surface",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # OHM coefficients at the end of the day: QS = a1*Q* + a2*dQ*/dt + a3
    OutputVariable(
        name="a1",
        unit="1",
        description=(
            "Surface-weighted OHM coefficient a1 (multiplies net all-wave radiation)"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="a2",
        unit="h",
        description=(
            "Surface-weighted OHM coefficient a2 (multiplies the rate of change of net "
            "all-wave radiation)"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="a3",
        unit="W m-2",
        description="Surface-weighted OHM coefficient a3 (constant term)",
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="a1_bldg",
        unit="1",
        description=(
            "Dynamic OHM coefficient a1 for buildings (multiplies net all-wave "
            "radiation); zero unless dynamic OHM is used"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="a2_bldg",
        unit="h",
        description=(
            "Dynamic OHM coefficient a2 for buildings (multiplies the rate of change of"
            " net all-wave radiation); zero unless dynamic OHM is used"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="a3_bldg",
        unit="W m-2",
        description=(
            "Dynamic OHM coefficient a3 for buildings (constant term); zero unless "
            "dynamic OHM is used"
        ),
        aggregation=AggregationMethod.LAST,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    # Modelled daily irrigation water use by vegetation type (gh#2626); the
    # numbered WU_<veg>1..3 copies were removed in output contract 6.0.0
    # (gh#2818). Automatic use includes the ponding demand; zero unless water
    # use is modelled.
    OutputVariable(
        name="WU_EveTr_total",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily total irrigation water use for evergreen trees",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="WU_EveTr_auto",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily automatic irrigation water use for evergreen trees",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="WU_EveTr_manual",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily manual irrigation water use for evergreen trees",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="WU_DecTr_total",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily total irrigation water use for deciduous trees",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="WU_DecTr_auto",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily automatic irrigation water use for deciduous trees",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="WU_DecTr_manual",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily manual irrigation water use for deciduous trees",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="WU_Grass_total",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily total irrigation water use for grass",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="WU_Grass_auto",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily automatic irrigation water use for grass",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
    OutputVariable(
        name="WU_Grass_manual",
        cell_methods="time: sum",
        unit="mm",
        description="Modelled daily manual irrigation water use for grass",
        aggregation=AggregationMethod.SUM,
        group=OutputGroup.DAILYSTATE,
        level=OutputLevel.DEFAULT,
    ),
]
