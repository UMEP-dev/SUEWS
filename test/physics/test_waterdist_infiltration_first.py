"""Infiltration before within-grid redistribution on pervious surfaces (gh#50).

Drainage from a land-pervious surface (``evetr``, ``dectr``, ``grass``,
``bsoil``) first enters that surface's soil store up to the store's deficit at
the start of the timestep; only the remainder is routed by the ``waterdist``
fractions. Before gh#50, ``to_soilstore`` gated infiltration directly, so a
configuration with ``to_soilstore = 0`` on every pervious surface never
recharged the soil and sent all pervious drainage sideways.

The bundled sample has ``evetr`` and ``bsoil`` inactive, and lateral shares to
an inactive receiver fold into the soil-store share, which would mask the
defect. These tests therefore use a vegetated variant of the sample with every
surface active.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
from pathlib import Path

from conftest import TIMESTEPS_PER_DAY, load_sample_frames
import numpy as np
import pandas as pd
import pytest
from test_option_sweep import water_balance_residual_mm
import yaml

from supy import SUEWSSimulation

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-BALANCE")]

GRID = 1
N_DAYS = 3  # 2012-01-01 to 2012-01-03: first wet days of the sample forcing
PERVIOUS = ("evetr", "dectr", "grass", "bsoil")
VEG_SFR = {
    "paved": 0.2,
    "bldgs": 0.2,
    "evetr": 0.1,
    "dectr": 0.1,
    "grass": 0.25,
    "bsoil": 0.05,
    "water": 0.1,
}
# Closure of the sample's water balance is at round-off (~1e-12 mm per step).
WATER_CLOSURE_TOLERANCE_MM = 1e-6
# Recharge on the wet window is O(10 mm); anything below this is no recharge.
MIN_RECHARGE_MM = 1.0


def _raw_sample() -> dict:
    return yaml.safe_load(
        (files("supy") / "sample_data" / "sample_config.yml").read_text(
            encoding="utf-8"
        )
    )


def _vegetated(raw: dict, to_soilstore: float, soilstore_init: float | None) -> dict:
    """Vegetated sample with each pervious surface routing ``1 - to_soilstore`` laterally."""
    site = raw["sites"][0]
    land_cover = site["properties"]["land_cover"]
    for surface, sfr in VEG_SFR.items():
        land_cover[surface]["sfr"] = {"value": sfr}
    lateral = 1.0 - to_soilstore
    routing = {
        "evetr": {"to_paved": 0.1 * lateral, "to_grass": 0.9 * lateral},
        "dectr": {"to_paved": 0.1 * lateral, "to_grass": 0.9 * lateral},
        "grass": {"to_bsoil": lateral},
        "bsoil": {"to_grass": lateral},
    }
    for surface, shares in routing.items():
        dist = land_cover[surface]["waterdist"]
        for key in list(dist):
            if key.startswith("to_") and dist[key] is not None:
                dist[key] = {"value": 0.0}
        dist.pop(f"to_{surface}", None)
        for key, value in shares.items():
            dist[key] = {"value": value}
        dist["to_soilstore"] = {"value": to_soilstore}
    if soilstore_init is not None:
        for surface in PERVIOUS:
            cap = land_cover[surface]["soil_store_capacity"]["value"]
            site["initial_states"][surface]["soilstore"] = {
                "value": min(soilstore_init, cap)
            }
    return raw


@pytest.fixture(scope="module")
def wet_forcing() -> pd.DataFrame:
    _, df_forcing = load_sample_frames()
    return df_forcing.iloc[: N_DAYS * TIMESTEPS_PER_DAY].copy()


def _run(raw: dict, df_forcing: pd.DataFrame, path_yaml: Path):
    path_yaml.write_text(yaml.safe_dump(raw), encoding="utf-8")
    sim = SUEWSSimulation()
    sim.update_config(path_yaml, auto_load_forcing=False)
    sim.update_forcing(df_forcing)
    output = sim.run(end_date=df_forcing.index[-1])
    return sim, output.df


def _soil_total(sim: SUEWSSimulation, df_output: pd.DataFrame) -> pd.Series:
    """Area-weighted soil store over all surfaces [mm]."""
    ss = df_output.loc[GRID, "debug"].filter(regex=r"^ss_.*_next$")
    return ss.dot(sim.state_init.sfr_surf.iloc[0].values)


@pytest.fixture(scope="module")
def runs(wet_forcing, tmp_path_factory) -> dict:
    """One run per case on the wet window; each returns ``(sim, df_output)``."""
    directory = tmp_path_factory.mktemp("gh50")
    cases = {
        "zero_dry": (0.0, None),
        "one_dry": (1.0, None),
        "zero_saturated": (0.0, 1.0e6),
        "one_saturated": (1.0, 1.0e6),
    }
    return {
        name: _run(
            _vegetated(deepcopy(_raw_sample()), frac, soil0),
            wet_forcing,
            directory / f"{name}.yml",
        )
        for name, (frac, soil0) in cases.items()
    }


def test_zero_to_soilstore_still_recharges_soil(runs) -> None:
    """gh#50: with ``to_soilstore = 0`` the unsaturated soil store is recharged by rain."""
    sim, df_output = runs["zero_dry"]
    rain = float(df_output.loc[GRID, ("SUEWS", "Rain")].sum())
    assert rain > 10.0, "wet window must carry substantial rain"
    increments = _soil_total(sim, df_output).diff().dropna()
    recharge = float(increments.clip(lower=0.0).sum())
    assert recharge > MIN_RECHARGE_MM, (
        f"soil store gained only {recharge:.3g} mm from {rain:.1f} mm of rain "
        "with to_soilstore = 0 on all pervious surfaces"
    )


def test_unsaturated_soil_takes_all_drainage_whatever_to_soilstore(runs) -> None:
    """While the soil has room, the routing fractions do not change the outcome."""
    _, df_zero = runs["zero_dry"]
    _, df_one = runs["one_dry"]
    for column in ("RO", "SMD", "Evap", "QE", "QH"):
        np.testing.assert_allclose(
            df_zero.loc[GRID, ("SUEWS", column)].to_numpy(),
            df_one.loc[GRID, ("SUEWS", column)].to_numpy(),
            rtol=0.0,
            atol=1e-9,
            err_msg=f"{column} depends on to_soilstore while the soil is unsaturated",
        )


def test_saturation_excess_follows_the_routing_fractions(runs) -> None:
    """With a full soil store, drainage is still routed by the waterdist fractions."""
    _, df_zero = runs["zero_saturated"]
    _, df_one = runs["one_saturated"]
    runoff_zero = float(df_zero.loc[GRID, ("SUEWS", "RO")].sum())
    runoff_one = float(df_one.loc[GRID, ("SUEWS", "RO")].sum())
    assert abs(runoff_zero - runoff_one) > 1e-3, (
        "saturated-soil drainage ignores the lateral waterdist fractions "
        f"(RO {runoff_zero:.4f} vs {runoff_one:.4f} mm)"
    )


@pytest.mark.parametrize(
    "case", ["zero_dry", "one_dry", "zero_saturated", "one_saturated"]
)
def test_water_balance_closes(runs, case) -> None:
    sim, df_output = runs[case]
    residual = water_balance_residual_mm(df_output, sim.config, grid=GRID)
    assert residual < WATER_CLOSURE_TOLERANCE_MM, (
        f"{case}: water-balance residual {residual:.3g} mm"
    )
