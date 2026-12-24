"""Deterministic snow accumulation, melt and clearance budgets (gh#747).

These tests run the sample site with ``model.physics.snow_use`` enabled under a
synthetic, fully controlled forcing so that every phase of a snow event is
present and its expected direction is known a priori:

* day 0: cold (-5 degC), dry -- spin-up so surface temperatures sit below zero;
* day 1: cold, steady snowfall of 1 mm h-1 (24 mm in total) -- accumulation;
* day 2: cold, dry -- the pack is held (only sublimation/deposition acts);
* days 3-4: warm (+5 degC), dry -- degree-day and radiation melt;
* days 5-7: warm, dry -- snow-free control after the pack has gone.

The assertions are *internal consistency* checks: mass and energy conservation
of the model's own outputs, the documented degree-day melt law, and the
qualitative behaviour of albedo, density and fractions. They are not an
observational validation and do not change the experimental status of the snow
module. Historical snow reference outputs shipped with the legacy fixtures are
not used as truth.

Two of the tests are regressions for kernel defects found while adding this
coverage (see the linked issue): the updated snow/hydrology states were written
to local copies inside ``SUEWS_cal_snow`` and never returned to the model state,
so no snowpack could ever accumulate; and the grid aggregates ``SWE``,
``MeltWStore`` and ``SnowRemoval`` were re-zeroed for every surface, so they only
ever carried the last (water) surface.
"""

from __future__ import annotations

from collections.abc import Callable

from conftest import TIMESTEPS_PER_DAY
import numpy as np
import pandas as pd
import pytest

from supy import SUEWSSimulation
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import (
    NetRadiationMethod,
    SnowUse,
    StorageHeatMethod,
)

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-BALANCE", "C-RESPONSE")]

# Scenario definition -------------------------------------------------------

N_DAYS = 8
DAY_SPIN = 0
DAY_SNOWFALL = 1
DAY_HOLD = 2
DAYS_MELT = (3, 4)
FIRST_SNOW_FREE_DAY = 5
DAY_WARM_RAIN = 6  # used only by the ``wet_run`` scenario

T_COLD_C = -5.0
T_WARM_C = 5.0
SNOWFALL_RATE_MM_H = 1.0
SNOWFALL_TOTAL_MM = SNOWFALL_RATE_MM_H * 24.0
HEAVY_SNOWFALL_MM_H = 20.0
WET_MM = 0.4  # water on the ground in the heavy snowfall run
WARM_RAIN_MM_H = 2.0
TSTEP_H = 24.0 / TIMESTEPS_PER_DAY  # 5 min in hours

# Physical constants as used by ``suews_phys_snow.f95``
WATER_DENSITY_KG_M3 = 999.8395
# Latent heat of fusion range accepted for the melt-heat / meltwater ratio.
# The Fortran uses ``lvS_J_kg - lv_J_kg`` (sublimation minus vaporisation);
# the vaporisation term falls with air temperature (about 2.4 kJ kg-1 K-1) so
# the difference is 3.34e5 J kg-1 at 0 degC and about 3.45e5 J kg-1 at +5 degC.
LATENT_HEAT_FUSION_RANGE_J_KG = (3.30e5, 3.50e5)

SURFACES = ("Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water")
LAND_COVER_KEYS = {
    "Paved": "paved",
    "Bldgs": "bldgs",
    "EveTr": "evetr",
    "DecTr": "dectr",
    "Grass": "grass",
    "BSoil": "bsoil",
    "Water": "water",
}


class SnowRun:
    """Container for one synthetic snow-event run and its derived series."""

    def __init__(
        self,
        configure: Callable[[SUEWSConfig], None] | None = None,
        *,
        snowfall_mm_h: float = SNOWFALL_RATE_MM_H,
        snowfall_day: int = DAY_SNOWFALL,
        warm_rain_mm_h: float = 0.0,
        warm_rain_day: int = DAY_WARM_RAIN,
        warm_air_c: float = T_WARM_C,
    ) -> None:
        sim = SUEWSSimulation.from_sample_data()
        cfg = sim._config
        cfg.model.physics.snow_use = SnowUse.ENABLED
        # Per-timestep output so budgets can be checked step by step.
        cfg.model.control.output.freq = int(TSTEP_H * 3600)
        # The scenario runs for N_DAYS, not the sample config's full year. Declare
        # that period explicitly: since gh#1268 a requested period the forcing does
        # not cover is rejected rather than silently run on the overlap.
        scenario_index = sim.forcing.df.index[: TIMESTEPS_PER_DAY * N_DAYS]
        cfg.model.control.start_time = scenario_index[0].strftime("%Y-%m-%d")
        # Interval-end stamping: the final row is stamped at the midnight closing
        # the last day, so step back one timestep to name that day.
        cfg.model.control.end_time = (
            scenario_index[-1] - pd.Timedelta(hours=TSTEP_H)
        ).strftime("%Y-%m-%d")
        # Scenario variants change the sample site before its state is built.
        if configure is not None:
            configure(cfg)
        sim._df_state_init = cfg.to_df_state()

        snow_prm = cfg.sites[0].properties.snow
        self.temp_melt_factor = snow_prm.temperature_melt_factor.value
        self.snow_albedo_max = snow_prm.snow_albedo_max.value
        self.snow_albedo_min = snow_prm.snow_albedo_min.value
        self.snow_density_min = snow_prm.snow_density_min.value
        self.snow_density_max = snow_prm.snow_density_max.value
        land_cover = cfg.sites[0].properties.land_cover
        self.water_state_init = cfg.sites[0].initial_states.water.state.value
        self.water_state_limit = land_cover.water.state_limit.value
        self.sfr = {
            surf: getattr(land_cover, key).sfr.value
            for surf, key in LAND_COVER_KEYS.items()
        }

        forcing = sim.forcing.df.copy().iloc[: TIMESTEPS_PER_DAY * N_DAYS].copy()
        day = (
            ((forcing.index - forcing.index[0]).total_seconds() // 86400)
            .astype(int)
            .to_numpy()
        )
        forcing["Tair"] = np.where(day <= DAY_HOLD, T_COLD_C, warm_air_c)
        forcing["rain"] = np.where(day == snowfall_day, snowfall_mm_h * TSTEP_H, 0.0)
        # Optional liquid rain; by default once the pack has gone, falling on
        # snow-free surfaces while the snow path is still running.
        forcing.loc[day == warm_rain_day, "rain"] = warm_rain_mm_h * TSTEP_H
        forcing["RH"] = 80.0
        forcing["U"] = 3.0
        forcing["pres"] = 1013.0
        sim.update_forcing(forcing)

        # n_jobs=1: keep the scientific evidence independent of gh#1741.
        out = sim.run(n_jobs=1).df
        self.suews = out.xs("SUEWS", level="group", axis=1).xs(1, level="grid")
        self.snow = out.xs("snow", level="group", axis=1).xs(1, level="grid")
        self.debug = out.xs("debug", level="group", axis=1).xs(1, level="grid")
        self.day = pd.Series(
            ((self.suews.index - self.suews.index[0]).total_seconds() // 86400).astype(
                int
            ),
            index=self.suews.index,
        )

    # -- derived series ----------------------------------------------------

    def snow_fraction(self, surf: str) -> pd.Series:
        """Snow fraction per surface; water is all-or-nothing and not output."""
        if surf == "Water":
            return (self.snow["SWE_Water"] > 0).astype(float)
        return self.snow[f"fr_{surf}"]

    def area_weighted_pack(self, exclude_water: bool) -> pd.Series:
        """Grid snow water equivalent rebuilt from the per-surface outputs."""
        total = pd.Series(0.0, index=self.snow.index)
        for surf in SURFACES:
            if exclude_water and surf == "Water":
                continue
            total += (
                self.snow[f"SWE_{surf}"] * self.sfr[surf] * self.snow_fraction(surf)
            )
        return total

    def area_weighted(self, prefix: str, exclude_water: bool = False) -> pd.Series:
        """Area- and snow-fraction-weighted sum of a snow-group per-surface variable."""
        total = pd.Series(0.0, index=self.snow.index)
        for surf in SURFACES:
            if exclude_water and surf == "Water":
                continue
            total += (
                self.snow[f"{prefix}_{surf}"]
                * self.sfr[surf]
                * self.snow_fraction(surf)
            )
        return total

    def surface_state(self) -> pd.Series:
        """Area-weighted surface water state from the SUEWS ``St*`` columns."""
        return sum(self.suews[f"St{surf}"] * self.sfr[surf] for surf in SURFACES)

    def on_days(self, *days: int) -> pd.Series:
        return self.day.isin(days)


@pytest.fixture(scope="module")
def run() -> SnowRun:
    return SnowRun()


@pytest.fixture(scope="module")
def wet_run() -> SnowRun:
    """The same event followed by a day of warm rain on the snow-free surfaces."""
    return SnowRun(warm_rain_mm_h=WARM_RAIN_MM_H)


@pytest.fixture(scope="module")
def frozen_puddle_run() -> SnowRun:
    """The wet event, starting with water on every land surface and no water body.

    The initial water freezes in part on the first step, so packs form on part of
    each surface and snow later falls next to unfrozen water. The water body is
    left out because its evaporation is not yet taken from its depth (gh#1927).
    """
    initial_state_mm = {
        "paved": 0.4,
        "bldgs": 0.2,
        "evetr": 1.0,
        "dectr": 0.5,
        "grass": 1.5,
        "bsoil": 0.5,
    }

    def wet_surfaces(cfg: SUEWSConfig) -> None:
        land_cover = cfg.sites[0].properties.land_cover
        land_cover.bsoil.sfr.value += land_cover.water.sfr.value
        land_cover.water.sfr.value = 0.0
        for surface, state in initial_state_mm.items():
            getattr(cfg.sites[0].initial_states, surface).state.value = state

    return SnowRun(configure=wet_surfaces, warm_rain_mm_h=WARM_RAIN_MM_H)


@pytest.fixture(scope="module")
def deep_puddle_run() -> SnowRun:
    """The event starting with 1.5 mm on every land surface, enough to drain."""

    def deep_puddles(cfg: SUEWSConfig) -> None:
        for surface in LAND_COVER_KEYS.values():
            if surface != "water":
                getattr(cfg.sites[0].initial_states, surface).state.value = 1.5

    return SnowRun(configure=deep_puddles)


@pytest.fixture(scope="module")
def heavy_snowfall_run() -> SnowRun:
    """Snow on wet ground from the first step, above the 10 mm h-1 of intense rain.

    The 0.4 mm of water on the ground is more than can freeze in one step.
    """

    def wet_ground(cfg: SUEWSConfig) -> None:
        for surface in LAND_COVER_KEYS.values():
            if surface != "water":
                getattr(cfg.sites[0].initial_states, surface).state.value = WET_MM

    return SnowRun(
        configure=wet_ground, snowfall_mm_h=HEAVY_SNOWFALL_MM_H, snowfall_day=DAY_SPIN
    )


@pytest.fixture(scope="module")
def rain_on_patchy_snow_run() -> SnowRun:
    """The event with warm rain on the first melt day, while the pack retreats.

    ``snowpack_limit`` switches on the snow depletion curve, which is off in the
    sample, so the melting pack uncovers part of each surface.
    """

    def patchy_melt(cfg: SUEWSConfig) -> None:
        land_cover = cfg.sites[0].properties.land_cover
        for surface in LAND_COVER_KEYS.values():
            if surface != "water":
                getattr(land_cover, surface).snowpack_limit.value = 40.0

    return SnowRun(
        configure=patchy_melt,
        warm_rain_mm_h=WARM_RAIN_MM_H,
        warm_rain_day=DAYS_MELT[0],
    )


# Regression tests for the kernel defects ------------------------------------


@pytest.mark.core
def test_snowpack_accumulates_across_timesteps(run: SnowRun):
    """A day of snowfall at -5 degC must build a pack close to the snowfall total.

    Regression: before the snow state was written back to the model state, the
    per-surface SWE stayed pinned at one timestep of precipitation
    (1/12 mm) because every step restarted from the initial (empty) pack.
    Sublimation at -5 degC and 80 % RH is well below 1 mm day-1, so the pack
    at the end of the snowfall day must lie within 1 mm of the 24 mm fallen.
    """
    swe_paved = run.snow["SWE_Paved"][run.on_days(DAY_SNOWFALL)]

    assert swe_paved.is_monotonic_increasing
    assert SNOWFALL_TOTAL_MM - 1.0 <= swe_paved.iloc[-1] <= SNOWFALL_TOTAL_MM
    # The pack survives the cold hold day (only sublimation acts).
    swe_hold = run.snow["SWE_Paved"][run.on_days(DAY_HOLD)]
    assert swe_hold.iloc[-1] > SNOWFALL_TOTAL_MM - 2.0


@pytest.mark.core
def test_grid_swe_is_area_weighted_sum_of_surface_packs(run: SnowRun):
    """``SUEWS.SWE`` must aggregate every land-cover pack, not only the last one.

    Regression: ``swe`` was re-zeroed inside the per-surface loop of
    ``SUEWS_cal_snow`` so the grid column only ever carried the water surface.
    ``SnowCalc`` accumulates ``SWE`` over the non-water surfaces (the water
    branch keeps its own book-keeping), so the identity is checked against the
    non-water sum.
    """
    grid = run.suews["SWE"]
    rebuilt = run.area_weighted_pack(exclude_water=True)

    assert grid[run.on_days(DAY_HOLD)].max() > SNOWFALL_TOTAL_MM * 0.5
    np.testing.assert_allclose(grid, rebuilt, rtol=0, atol=1e-9)

    # The melt-water store aggregates the same way.
    store_grid = run.suews["MeltWStore"]
    store_rebuilt = run.area_weighted("MwStore", exclude_water=True)
    assert store_grid[run.on_days(*DAYS_MELT)].max() > 0.0
    np.testing.assert_allclose(store_grid, store_rebuilt, rtol=0, atol=1e-9)


# Conservation --------------------------------------------------------------


def test_energy_balance_closes_with_snow_terms(run: SnowRun):
    """QN + QF + QMRain = QH + QE + QS + QM + QMFreeze at every timestep.

    ``QH`` is the residual of this identity in the driver, so closure is a
    guard on the output wiring of the snow heat terms rather than on physics.
    """
    s = run.suews
    residual = (s["QN"] + s["QF"] + s["QMRain"]) - (
        s["QH"] + s["QE"] + s["QS"] + s["QM"] + s["QMFreeze"]
    )
    np.testing.assert_allclose(residual.to_numpy(), 0.0, rtol=0, atol=1e-8)
    # Melt heat is present only while the pack melts.
    assert s["QM"][run.on_days(*DAYS_MELT)].mean() > 0.0
    assert not s["QM"][run.on_days(DAY_SPIN, FIRST_SNOW_FREE_DAY)].any()


def test_water_budget_closes_over_the_snow_event(run: SnowRun):
    """Rain - Evap - RO = d(pack + melt-water store + surface state).

    Per timestep during accumulation and hold the budget closes to better
    than 1e-3 mm. Over the whole event (snowfall through to the last melt) the
    cumulative residual is bounded by 1 % of the snowfall: the only open term
    is evaporation drawn from the soil store, which this budget leaves out.
    """
    s = run.suews
    store = (
        run.area_weighted_pack(exclude_water=False)
        + run.area_weighted("MwStore")
        + run.surface_state()
    )
    residual = s["Rain"] - s["Evap"] - s["RO"] - store.diff()

    steady = run.on_days(DAY_SNOWFALL, DAY_HOLD)
    steady.iloc[0] = False  # the first step has no previous state
    assert residual[steady].abs().max() < 1e-3

    event = run.on_days(DAY_SNOWFALL, DAY_HOLD, *DAYS_MELT)
    assert abs(residual[event].sum()) < 0.01 * SNOWFALL_TOTAL_MM
    assert s["Rain"][event].sum() == pytest.approx(SNOWFALL_TOTAL_MM, rel=1e-9)


def test_water_budget_closes_when_surface_water_freezes(frozen_puddle_run: SnowRun):
    """No water appears or vanishes while packs form, spread and melt.

    Regression for gh#1920 and gh#3132: every call of ``SnowCalc`` reset the
    surface water of all surfaces, and a pack that formed on part of a surface
    was counted on 0.95 of it, so about 3.6 mm appeared in this event.
    Snow and meltwater are depths on the covered area, ``St*`` on the snow-free
    area.
    """
    run = frozen_puddle_run
    s = run.suews
    land = [surf for surf in SURFACES if surf != "Water"]
    store = sum(
        run.sfr[surf]
        * (
            (run.snow[f"SWE_{surf}"] + run.snow[f"MwStore_{surf}"])
            * run.snow_fraction(surf)
            + s[f"St{surf}"] * (1 - run.snow_fraction(surf))
            - s[f"SMD{surf}"]
        )
        for surf in land
    )
    residual = (s["Rain"] - s["Evap"] - s["RO"] - store.diff()).iloc[1:]
    np.testing.assert_allclose(residual, 0.0, rtol=0, atol=1e-6)

    # Partly frozen surfaces are partly covered, and the pack then fills up.
    first_day = run.on_days(DAY_SPIN)
    for surf in ("Paved", "Bldgs", "Grass"):
        fraction = run.snow_fraction(surf)
        assert 0.0 < fraction[first_day].iloc[0] < 1.0
        assert fraction[run.on_days(DAY_HOLD)].min() == pytest.approx(1.0)


def test_water_that_drains_does_not_also_freeze(deep_puddle_run: SnowRun):
    """Water leaves a surface once: by drainage or by freezing.

    Both used to take from the water at the start of the step. What was taken
    twice came back as evaporation below zero, a condensation of several
    hundred W m-2 in the first step (gh#3132). At 80 % RH and -5 degC real
    condensation stays within a few W m-2.
    """
    cold = deep_puddle_run.on_days(DAY_SPIN)
    drained = deep_puddle_run.suews["RO"][cold]
    assert drained.iloc[0] > 0.0  # the case does drain and freeze at once
    assert deep_puddle_run.suews["QE"][cold].min() > -20.0


def test_heavy_snowfall_stays_in_the_pack(heavy_snowfall_run: SnowRun):
    """Snow settles on wet ground and does not run off as intense rain does.

    Only the water that lay on the ground before can leave.
    """
    run = heavy_snowfall_run
    snowing = run.on_days(DAY_SPIN)
    for surface in run.sfr:
        if surface != "Water" and run.sfr[surface] > 0:
            assert (run.snow_fraction(surface)[snowing] == 1).all(), surface
    assert run.suews["RO"][snowing].sum() < WET_MM


def test_snow_falling_on_a_patchy_pack_does_not_remove_it():
    """The depletion curve holds for melt, not for the steps in which snow falls.

    At +1 degC snow falls on ground that is still below freezing while the pack
    already melts. It spreads the pack thinly; the curve then took that thin pack
    for one that had melted and uncovered the ground again, in every step.
    """

    def patchy_melt(cfg: SUEWSConfig) -> None:
        cfg.model.physics.net_radiation = NetRadiationMethod(13)
        cfg.model.physics.storage_heat = StorageHeatMethod.EHC
        for surface in LAND_COVER_KEYS.values():
            getattr(
                cfg.sites[0].properties.land_cover, surface
            ).snowpack_limit.value = 10.0

    run = SnowRun(
        configure=patchy_melt,
        snowfall_mm_h=0.4,
        warm_rain_mm_h=1.0,
        warm_rain_day=DAY_HOLD + 2,
        warm_air_c=1.0,
    )
    snowing = run.on_days(DAY_HOLD + 2)
    for surface in ("Paved", "Grass"):
        pack = (run.snow[f"SWE_{surface}"] * run.snow_fraction(surface))[snowing]
        assert pack.iloc[0] > 0, surface
        assert pack.diff().min() > 0, surface


def test_warm_rain_does_not_spread_a_patchy_pack(rain_on_patchy_snow_run: SnowRun):
    """Rain above freezing joins the meltwater and leaves cover and pack alone.

    Jarvi et al. (2014, p. 1694): a pack forms from solid precipitation, while
    rain stays liquid. Rain on dry ground between the snow must not cover it.
    """
    run = rain_on_patchy_snow_run
    raining = run.on_days(DAYS_MELT[0])
    for surf in ("Paved", "Bldgs", "Grass"):
        fraction = run.snow_fraction(surf)[raining]
        depth = run.snow[f"SWE_{surf}"][raining]
        assert 0.0 < fraction.iloc[-1] < 0.9
        assert fraction.diff().max() <= 0.0
        # Degree-day and radiation melt take well below 0.2 mm in 5 minutes.
        assert depth.diff().min() > -0.2


@pytest.mark.core
def test_water_body_keeps_its_depth_under_snow(run: SnowRun):
    """The water body must keep its depth on the snow path.

    Regression for gh#1906: ``SnowCalc`` capped the water-body state at the
    storage capacity of the drainage equation (``StoreDrainPrm(5)``, 0.5 mm
    in the sample) instead of its state limit (30000 mm), as the snow-free
    path does. On the first snow timestep the 20000 mm water body drained to
    0.5 mm, a ``SurfCh`` of about -2800 mm for the grid. The water body may
    only gain the snow that falls and melts on it, and lose what evaporates.
    """
    st_water = run.suews["StWater"]
    assert st_water.min() > run.water_state_init - 1.0
    assert st_water.max() < run.water_state_init + SNOWFALL_TOTAL_MM + 1.0
    assert run.suews["SurfCh"].abs().max() < 5.0


# Offsets of the water-body state limit from its initial state [mm]: one run
# starts above the limit, the other fills to it with the meltwater of the
# event, which adds about 24 mm to the water body.
NEAR_LIMIT_OFFSETS_MM = {"starts-above-limit": -10.0, "fills-to-limit": 5.0}


@pytest.fixture(scope="module", params=list(NEAR_LIMIT_OFFSETS_MM), ids=str)
def near_limit_run(request, run: SnowRun) -> SnowRun:
    """The snow scenario with the water-body state limit near its initial state."""
    limit = run.water_state_init + NEAR_LIMIT_OFFSETS_MM[request.param]

    def set_water_state_limit(cfg: SUEWSConfig) -> None:
        cfg.sites[0].properties.land_cover.water.state_limit.value = limit

    return SnowRun(configure=set_water_state_limit)


@pytest.mark.core
def test_water_body_overflow_leaves_as_runoff(run: SnowRun, near_limit_run: SnowRun):
    """Above its state limit the water body overflows into runoff.

    Regression for gh#1906, run with the state limit close to the initial
    depth so that the cap is reached. The water body must be held at its
    state limit, not at the storage capacity of the drainage equation and not
    above the limit, and the volume above the limit must leave as runoff,
    weighted by the water fraction. The run differs from the default scenario
    only in the limit, so the drop in grid storage against that run must
    reappear, at every step, as extra runoff (``RO`` and ``Evap`` are grid
    averages per step; ``StWater`` is per unit area of water).
    """
    limit = near_limit_run.water_state_limit
    sfr_water = run.sfr["Water"]
    st_water = near_limit_run.suews["StWater"]
    st_water_free = run.suews["StWater"]

    assert st_water_free.max() > limit + 1.0  # without a cap it would exceed the limit
    assert st_water.max() == pytest.approx(limit, rel=0, abs=1e-9)

    extra_runoff = (near_limit_run.suews["RO"] - run.suews["RO"]).cumsum()
    extra_evap = (near_limit_run.suews["Evap"] - run.suews["Evap"]).cumsum()
    storage_drop = (st_water_free - st_water) * sfr_water
    np.testing.assert_allclose(
        extra_runoff + extra_evap, storage_drop, rtol=0, atol=1e-6
    )
    # Everything above the limit left: at least the excess of the uncapped peak.
    assert extra_runoff.iloc[-1] >= (st_water_free.max() - limit) * sfr_water - 1e-6


@pytest.mark.core
def test_water_flow_rate_during_freezing_and_melt(run: SnowRun):
    """An imposed flow adds its timestep depth throughout the snow event."""

    def set_flow(cfg: SUEWSConfig) -> None:
        cfg.sites[0].properties.land_cover.water.flowchange.value = 1.0

    flow_run = SnowRun(configure=set_flow)
    extra_store = (flow_run.suews["StWater"] - run.suews["StWater"]) * run.sfr["Water"]
    extra_runoff = flow_run.suews["RO"] - run.suews["RO"]
    store_increment = extra_store.diff().fillna(extra_store.iloc[0])
    expected = TSTEP_H * run.sfr["Water"]

    # Grid-average millimetres per step. The paired runs cancel the common
    # fluxes; this checks the imposed input, not absolute evaporation closure
    # (which is the separate second finding in gh#1927).
    np.testing.assert_allclose(
        store_increment + extra_runoff, expected, rtol=0, atol=1e-6
    )


def test_last_snow_on_open_water_melts_into_the_water_once():
    """The meltwater of the last snow on a water body goes to the water once.

    The step in which the pack runs out adds the meltwater to the water depth, so
    it has to leave the meltwater store as well. A rest in the store counted twice,
    and reached the water again when snow or ice next formed there. The site is all
    water, so the budget of each step holds for the water alone, and the light
    snowfall leaves enough meltwater at the end to see a rest.
    """

    def only_water(cfg: SUEWSConfig) -> None:
        land_cover = cfg.sites[0].properties.land_cover
        for key in LAND_COVER_KEYS.values():
            getattr(land_cover, key).sfr.value = float(key == "water")

    run = SnowRun(only_water, snowfall_mm_h=0.2)
    pack, meltwater = run.snow["SWE_Water"], run.snow["MwStore_Water"]
    runs_out = run.on_days(*DAYS_MELT) & (pack <= 0) & (pack.shift() > 0)
    assert runs_out.any()
    assert (meltwater[runs_out] == 0).all()

    stored = run.suews["StWater"] + pack + meltwater
    supplied = run.suews["Rain"] - run.suews["Evap"] - run.suews["RO"]
    residual = (supplied - stored.diff())[runs_out]
    assert residual.abs().max() < 1e-6


@pytest.mark.core
def test_state_columns_aggregate_the_surface_states(run: SnowRun):
    """``State`` and ``NWtrState`` must be the area-weighted surface states.

    Regression for gh#1879: ``SUEWS_cal_snow`` zeroed both grid totals at the
    start of every timestep and never recomputed them, so with snow on they
    read 0 whatever water lay on the surfaces.
    """
    s = run.suews
    non_water = [surf for surf in SURFACES if surf != "Water"]
    non_water_fraction = sum(run.sfr[surf] for surf in non_water)
    nw_state = (
        sum(s[f"St{surf}"] * run.sfr[surf] for surf in non_water) / non_water_fraction
    )

    assert run.surface_state()[run.on_days(*DAYS_MELT)].max() > 0.0
    np.testing.assert_allclose(s["State"], run.surface_state(), rtol=1e-9, atol=1e-12)
    np.testing.assert_allclose(s["NWtrState"], nw_state, rtol=1e-9, atol=1e-12)


@pytest.mark.core
def test_total_change_adds_the_soil_store_change(run: SnowRun):
    """``TotCh`` = ``SurfCh`` + area-weighted change in soil water at every step.

    Regression for gh#1879: the snow path never called
    ``SUEWS_cal_SoilState``, so ``TotCh`` and the per-surface ``SMD*``
    columns kept the values of the last snow-free timestep. The soil
    store change is rebuilt from the per-surface deficits (store = capacity -
    deficit, so the change in store is minus the change in deficit). In this
    scenario the soil stores barely change, so ``TotCh`` must follow
    ``SurfCh``, which varies. The kernel's soil term reaches about 2e-7 mm
    at some steps without showing in the ``SMD*`` columns, so the identity is
    checked to 1e-6 mm; the stale ``TotCh`` missed it by up to 2800 mm.
    """
    s = run.suews
    soil_surfaces = [surf for surf in SURFACES if surf != "Water"]
    soil_change = -sum(s[f"SMD{surf}"].diff() * run.sfr[surf] for surf in soil_surfaces)

    assert s["SurfCh"].nunique() > 1
    np.testing.assert_allclose(
        s["TotCh"].iloc[1:],
        (s["SurfCh"] + soil_change).iloc[1:],
        rtol=0,
        atol=1e-6,
    )


@pytest.mark.core
def test_warm_rain_on_snow_free_surfaces_is_conserved(wet_run: SnowRun):
    """Rain on snow-free surfaces must be evaporated, run off or stored.

    Regression for gh#1905: with snow enabled, ``SnowCalc`` does no
    hydrology on a surface where ``snowCalcSwitch`` is 0 (no pack, no
    snowfall, no freezing), and no other routine handled it, so rain on a
    warm, snow-free land surface vanished: of 48 mm of rain, 41 mm left no
    trace. Such surfaces now take the snow-free evaporation and water
    balance. The budget is closed per step from the debug start- and
    end-of-step surface and soil stores and the snow stores.
    """
    s, d = wet_run.suews, wet_run.debug
    surface_change = sum(
        (d[f"st_{surf}_next"] - d[f"st_{surf}_prev"]) * wet_run.sfr[surf]
        for surf in SURFACES
    )
    soil_change = sum(
        (d[f"ss_{surf}_next"] - d[f"ss_{surf}_prev"]) * wet_run.sfr[surf]
        for surf in SURFACES
        if surf != "Water"
    )
    # the water body may still hold snow; its pack and melt water are stores too
    snow_change = (
        wet_run.area_weighted_pack(exclude_water=False)
        + wet_run.area_weighted("MwStore")
    ).diff()
    residual = (
        s["Rain"] - s["Evap"] - s["RO"] - surface_change - soil_change - snow_change
    )

    rain_day = wet_run.on_days(DAY_WARM_RAIN)
    assert int(rain_day.sum()) == TIMESTEPS_PER_DAY
    assert not wet_run.area_weighted_pack(exclude_water=True)[rain_day].any()
    assert s["Rain"][rain_day].sum() == pytest.approx(WARM_RAIN_MM_H * 24.0)
    # the land surfaces get wet and the soil takes up water
    non_water = [surf for surf in SURFACES if surf != "Water"]
    assert max(s[f"St{surf}"][rain_day].max() for surf in non_water) > 0.0
    assert soil_change[rain_day].sum() > 0.0
    # One step, where the rain starts and the water body's pack takes it up,
    # leaves about 7e-4 mm; every other step closes to below 1e-4 mm.
    assert np.isfinite(residual[rain_day].to_numpy()).all()
    assert residual[rain_day].abs().max() < 5e-3
    assert abs(residual[rain_day].sum()) < 0.01


# Melt law ------------------------------------------------------------------


def test_night_melt_follows_degree_day_law(run: SnowRun):
    """At night with a melting pack, Mw = TempMeltFact * Tair * dt.

    ``MeltHeat`` uses the hourly degree-day factor whenever the snow surface net
    radiation is negative (here: every night-time step, K_down = 0) and the pack
    exceeds one step of melt.
    """
    night = run.on_days(DAYS_MELT[0]) & (run.suews["Kdown"] <= 0.0)
    assert night.sum() > 12
    expected = run.temp_melt_factor * T_WARM_C * TSTEP_H
    np.testing.assert_allclose(run.snow["Mw_Paved"][night], expected, rtol=1e-6, atol=0)
    # No melt at all while it is cold.
    assert not run.snow["Mw_Paved"][run.on_days(DAY_SNOWFALL, DAY_HOLD)].any()


def test_melt_heat_is_latent_heat_of_fusion_times_meltwater(run: SnowRun):
    """Qm = rho_w * L_f * Mw / dt for every melting step."""
    melting = run.on_days(*DAYS_MELT) & (run.snow["Mw_Paved"] > 1e-6)
    ratio = run.snow["Qm_Paved"][melting] / run.snow["Mw_Paved"][melting]
    latent_heat = ratio * (TSTEP_H * 3600) * 1000.0 / WATER_DENSITY_KG_M3
    lo, hi = LATENT_HEAT_FUSION_RANGE_J_KG
    assert (latent_heat > lo).all() and (latent_heat < hi).all()
    assert latent_heat.std() < 1.0  # constant within a run


# Snow-free transition and state evolution ------------------------------------


def test_pack_clears_and_stays_clear(run: SnowRun):
    """Melt removes the pack; afterwards every snow output is identically zero."""
    clear = run.on_days(*range(FIRST_SNOW_FREE_DAY, N_DAYS))
    for prefix in ("SWE", "fr", "Sd", "Mw", "MwStore", "Qm"):
        for surf in SURFACES:
            col = f"{prefix}_{surf}"
            if col not in run.snow:
                continue
            if col == "MwStore_Water":
                # The water-body branch of ``SnowCalc`` does not empty its
                # melt-water store when the ice cover disappears; the small
                # constant remainder is a documented follow-up, not asserted.
                continue
            assert not run.snow[col][clear].any(), col
    for col in ("SWE", "MeltWater", "MeltWStore", "QM", "SnowCh"):
        assert not run.suews[col][clear].any(), col

    # Total meltwater balances the snowfall corrected for sublimation and
    # deposition on the pack over the event.
    event = run.on_days(DAY_SNOWFALL, DAY_HOLD, *DAYS_MELT)
    melted = run.suews["MeltWater"].sum()
    expected = SNOWFALL_TOTAL_MM - run.suews["Evap"][event].sum()
    assert melted == pytest.approx(expected, abs=0.02 * SNOWFALL_TOTAL_MM)


def test_snow_albedo_resets_on_snowfall_and_ages(run: SnowRun):
    """Fresh snow resets the albedo to its maximum; it then decays, bounded below."""
    alb = run.snow["SnowAlb"]
    assert alb[run.on_days(DAY_SNOWFALL)].max() == pytest.approx(run.snow_albedo_max)
    hold = alb[run.on_days(DAY_HOLD)]
    assert (hold.diff().dropna() <= 1e-12).all()
    with_snow = run.on_days(DAY_HOLD, *DAYS_MELT) & (run.snow["SWE_Paved"] > 0)
    assert alb[with_snow].min() >= run.snow_albedo_min


def test_snow_density_and_depth_are_consistent(run: SnowRun):
    """Fresh snow takes the minimum density, ages upward and stays bounded.

    Depth is reported as SWE * rho_water / rho_snow in metres (the unit the
    kernel produces) and is diagnosed in ``MeltHeat`` from the pack carried
    into the timestep, so it lags the reported SWE by one step; the density
    ageing within a step is below 1 %, hence the tolerance.
    """
    dens = run.snow["DensSnow_Paved"]
    swe = run.snow["SWE_Paved"]
    first_snow = swe[swe > 0].index[0]
    assert dens[first_snow] == pytest.approx(run.snow_density_min)
    hold = dens[run.on_days(DAY_HOLD)]
    assert (hold.diff().dropna() >= -1e-12).all()
    assert dens.max() <= run.snow_density_max

    swe_in = swe.shift(1)
    with_snow = (swe_in > 0) & (swe > 0)
    depth_expected = (
        swe_in[with_snow] * WATER_DENSITY_KG_M3 / (1000.0 * dens[with_snow])
    )
    np.testing.assert_allclose(
        run.snow["Sd_Paved"][with_snow], depth_expected, rtol=1e-2, atol=0
    )
