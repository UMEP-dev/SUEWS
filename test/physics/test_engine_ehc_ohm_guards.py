"""Native execution witnesses for scheme-gated EHC, OHM, SPARTACUS, profiles, and site scalars (#2363)."""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
from pathlib import Path

import pandas.testing as pdt
import pytest
import yaml

from supy import SUEWSSimulation
from supy.data_model import SUEWSConfig
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.physics,
    pytest.mark.cfg,
    pytest.mark.core,
    pytest.mark.contract("C-VALID", "C-EMIT", "C-RESPONSE"),
]

PROJECT_ROOT = Path(__file__).resolve().parents[2]


@pytest.fixture(scope="module")
def _short_forcing_df(sample_forcing_parsed):
    """Short 12-hour forcing DataFrame reused across native witness runs."""
    _, df_forcing = sample_forcing_parsed(144)
    return df_forcing


@pytest.fixture(scope="module")
def _base_sample_dict() -> dict:
    """Packaged sample configuration trimmed to a short 12-hour run."""
    text = (
        files("supy")
        .joinpath("sample_data", "sample_config.yml")
        .read_text(encoding="utf-8")
    )
    doc = yaml.safe_load(text)
    doc["model"]["control"]["start_time"] = "2012-01-01 00:05:00"
    doc["model"]["control"]["end_time"] = "2012-01-01 12:00:00"
    doc["model"]["control"]["output"]["freq"] = 3600
    return doc


@pytest.fixture(scope="module")
def _base_ehc_dict() -> dict:
    """SPARTACUS + EHC fixture configuration trimmed to a short 12-hour run."""
    fixture = PROJECT_ROOT / "test" / "fixtures" / "bridge" / "stebbs_resolved.yml"
    doc = yaml.safe_load(fixture.read_text(encoding="utf-8"))
    respell_options(doc)
    doc["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    doc["model"]["control"]["start_time"] = "2012-01-01 00:05:00"
    doc["model"]["control"]["end_time"] = "2012-01-01 12:00:00"
    doc["model"]["control"]["output"]["freq"] = 3600
    doc["model"]["control"]["output"]["include_provisional"] = True
    return doc


def _run_df(doc: dict, df_forcing):
    cfg = SUEWSConfig.from_dict(deepcopy(doc))
    sim = SUEWSSimulation(cfg)
    sim.update_forcing(df_forcing)
    res = sim.run()
    return res.df if hasattr(res, "df") else res


def _relax_inactive_ehc_and_vl(doc: dict) -> None:
    doc["model"]["physics"]["ehc_surface_coupling"] = None
    doc["model"]["physics"]["control_ehc_stability"] = None
    doc["model"]["physics"]["control_ehc_initial_profile"] = None
    doc["model"]["physics"]["resistance_ehc_indoor_roof"] = -1.0
    doc["model"]["physics"]["resistance_ehc_indoor_wall"] = None
    doc["sites"][0]["properties"]["spartacus"] = None
    doc["sites"][0]["properties"]["vertical_layers"] = None
    doc["sites"][0]["properties"]["lambda_c"] = None
    doc["sites"][0]["initial_states"]["paved"]["temperature"] = None
    doc["sites"][0]["initial_states"]["bldgs"]["temperature"] = [
        15.0,
        None,
        15.0,
        15.0,
        15.0,
    ]
    doc["sites"][0]["initial_states"]["roofs"][0]["temperature"] = None
    doc["sites"][0]["initial_states"]["walls"][0]["temperature"] = None


def _relax_inactive_snow_profile(doc: dict) -> None:
    doc["model"]["physics"].pop("snow", None)
    doc["model"]["physics"]["snow_use"] = "disabled"
    doc["sites"][0]["properties"]["snow"]["snow_profile_24hr"] = None


def test_native_inactive_ehc_spartacus_vl_lambda_c_snow_bit_identical(
    _base_sample_dict: dict, _short_forcing_df
) -> None:
    """Relaxing inactive EHC, SPARTACUS, vertical_layers, lambda_c, and snow profile preserves bit-identical output."""
    base_doc = deepcopy(_base_sample_dict)
    base_doc["model"]["physics"]["storage_heat"] = "ohm"
    base_doc["model"]["physics"]["net_radiation"] = {"narp": {"ldown": "air"}}
    base_doc["model"]["physics"].pop("snow", None)
    base_doc["model"]["physics"]["snow_use"] = "disabled"

    relaxed_doc = deepcopy(base_doc)
    _relax_inactive_ehc_and_vl(relaxed_doc)
    _relax_inactive_snow_profile(relaxed_doc)

    df_base = _run_df(base_doc, _short_forcing_df)
    df_relaxed = _run_df(relaxed_doc, _short_forcing_df)
    pdt.assert_frame_equal(df_relaxed, df_base, check_exact=True)


def test_native_unread_ohm_inc_qf_bit_identical(
    _base_sample_dict: dict, _base_ehc_dict: dict, _short_forcing_df
) -> None:
    """Nulling ``ohm_inc_qf`` where storage heat does not read it is bit-identical (#2363, #3054)."""
    # storage_heat = 0 (Observed) requires valid qs column in forcing
    forcing_with_qs = _short_forcing_df.copy()
    forcing_with_qs["qs"] = 10.0
    obs_base = deepcopy(_base_sample_dict)
    obs_base["model"]["physics"]["storage_heat"] = "observed"
    obs_relaxed = deepcopy(obs_base)
    obs_relaxed["model"]["physics"]["ohm_inc_qf"] = None
    pdt.assert_frame_equal(
        _run_df(obs_relaxed, forcing_with_qs),
        _run_df(obs_base, forcing_with_qs),
        check_exact=True,
    )

    # storage_heat = 5 (EHC)
    ehc_base = deepcopy(_base_ehc_dict)
    ehc_relaxed = deepcopy(ehc_base)
    ehc_relaxed["model"]["physics"]["ohm_inc_qf"] = None
    pdt.assert_frame_equal(
        _run_df(ehc_relaxed, _short_forcing_df),
        _run_df(ehc_base, _short_forcing_df),
        check_exact=True,
    )

    # storage_heat = 6 (DyOHM) and 7 (STEBBS): neither a null nor the other
    # option matters.
    dyohm_base = deepcopy(_base_sample_dict)
    dyohm_base["model"]["physics"]["storage_heat"] = "dyohm"
    stebbs_base = deepcopy(_base_sample_dict)
    stebbs_physics = stebbs_base["model"]["physics"]
    stebbs_physics["storage_heat"] = "stebbs"
    stebbs_physics["net_radiation"] = {"spartacus": {"ldown": "air"}}
    stebbs_physics["stebbs"]["enabled"] = True
    for base in (dyohm_base, stebbs_base):
        expected = _run_df(base, _short_forcing_df)
        for unread in (None, "include"):
            other = deepcopy(base)
            other["model"]["physics"]["ohm_inc_qf"] = unread
            pdt.assert_frame_equal(
                _run_df(other, _short_forcing_df), expected, check_exact=True
            )


def test_native_inactive_emissions_irrigation_roughness_bit_identical(
    _base_sample_dict: dict, _short_forcing_df
) -> None:
    """Relaxing inactive emissions, irrigation, roughness_in and RSL fields is bit-identical.

    Its NARP case went with ``narp_trans_site`` (gh#2651).
    """
    # 1. Inactive emissions == 0 (needs qf) + inactive modelled irrigation (all daywat == 0)
    forcing_em = _short_forcing_df.copy()
    forcing_em["qf"] = 10.0
    base_em = deepcopy(_base_sample_dict)
    base_em["model"]["physics"]["emissions"] = "observed"
    base_em["model"]["physics"]["water_use"] = "modelled"
    for day in (
        "monday",
        "tuesday",
        "wednesday",
        "thursday",
        "friday",
        "saturday",
        "sunday",
    ):
        base_em["sites"][0]["properties"]["irrigation"]["daywat"][day] = 0.0
    relaxed_em = deepcopy(base_em)
    anthro = relaxed_em["sites"][0]["properties"]["anthropogenic_emissions"]
    anthro["heat"]["popdensnighttime"] = None
    anthro["heat"]["ahprof_24hr"] = None
    anthro["heat"]["popprof_24hr"] = {
        "working_day": {str(h): 9.9 for h in range(1, 25)},
        "holiday": None,
    }
    anthro["co2"] = None
    irr = relaxed_em["sites"][0]["properties"]["irrigation"]
    irr["faut"] = None
    irr["wuprofa_24hr"] = None
    irr["wuprofm_24hr"] = None
    pdt.assert_frame_equal(
        _run_df(relaxed_em, forcing_em),
        _run_df(base_em, forcing_em),
        check_exact=True,
    )

    # 2. Inactive z0m_in/zdm_in (mom=2, rsl=1) under observed Q* (nrad=0, needs qn)
    forcing_qn = _short_forcing_df.copy()
    forcing_qn["qn"] = 50.0
    base_site = deepcopy(_base_sample_dict)
    base_site["model"]["physics"]["roughness_length_momentum"] = "variable"
    base_site["model"]["physics"]["roughness_sublayer"] = "HF08"
    base_site["model"]["physics"]["net_radiation"] = "observed"
    relaxed_site = deepcopy(base_site)
    props = relaxed_site["sites"][0]["properties"]
    props["z0m_in"] = None
    props["zdm_in"] = None
    pdt.assert_frame_equal(
        _run_df(relaxed_site, forcing_qn),
        _run_df(base_site, forcing_qn),
        check_exact=True,
    )

    # 3. Inactive n_buildings/h_std under MOST (rsl=0) with net_radiation=3
    base_most = deepcopy(_base_sample_dict)
    base_most["model"]["physics"]["roughness_sublayer"] = "most"
    base_most["model"]["physics"]["net_radiation"] = {"narp": {"ldown": "air"}}
    relaxed_most = deepcopy(base_most)
    relaxed_most["sites"][0]["properties"]["n_buildings"] = None
    relaxed_most["sites"][0]["properties"]["h_std"] = None
    pdt.assert_frame_equal(
        _run_df(relaxed_most, _short_forcing_df),
        _run_df(base_most, _short_forcing_df),
        check_exact=True,
    )

    # 4. Pure-water site (all non-water sfr == 0.0, water.sfr == 1.0) relaxes pipecapacity,
    # runofftowater, and (even when snow_use == 1) snow_profile_24hr.
    base_water = deepcopy(_base_sample_dict)
    base_water["model"]["physics"].pop("snow", None)
    base_water["model"]["physics"]["snow_use"] = "enabled"
    lc = base_water["sites"][0]["properties"]["land_cover"]
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
        lc[surf]["sfr"] = 0.0
    lc["water"]["sfr"] = 1.0
    relaxed_water = deepcopy(base_water)
    relaxed_water["sites"][0]["properties"]["pipecapacity"] = None
    relaxed_water["sites"][0]["properties"]["runofftowater"] = None
    relaxed_water["sites"][0]["properties"]["snow"]["snow_profile_24hr"] = None
    pdt.assert_frame_equal(
        _run_df(relaxed_water, _short_forcing_df),
        _run_df(base_water, _short_forcing_df),
        check_exact=True,
    )
