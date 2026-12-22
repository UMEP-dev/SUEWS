"""NARP runs only when its results are used (GH#2953).

``RadMethod`` sets ``use_narp`` false for observed Q* (option 0) and for
SPARTACUS (1001-1003), each without snow. ``SUEWS_cal_Qn`` then skips
``NARP``, sets the NARP-only state to sentinels and, for SPARTACUS, takes the
snow-free and snow Q* from the SPARTACUS total. With snow on, NARP still runs
for its snow partition. Without SPARTACUS, its output group stays -999 (NaN in
the Python output).

The per-surface snow radiation state (``qn_ind_snow``, ``kup_ind_snow``,
``tsurf_ind_snow``) is read from the final checkpoint through
``SnowState``. The other NARP-only state (``tsurf``, ``Tsurf_ind``,
``kclear``) has no output column and no named Python decoder, so it is not
checked here.
"""

from importlib import import_module
import json

import numpy as np
import pytest
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE"),
]

SENTINEL = -999.0
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
NARP_SNOW_STATE = ("qn_ind_snow", "kup_ind_snow", "tsurf_ind_snow")
SPARTACUS_METHODS = (1001, 1002, 1003)
NARP_SKIPPED_METHODS = (0, *SPARTACUS_METHODS)
N_STEPS = 24  # two hours of five-minute steps

# SPARTACUS needs facet-resolved storage heat for a site with buildings
STORAGE_HEAT = {0: 1, 3: 1, 1001: 5, 1002: 5, 1003: 5}


def _run_case(make_sim, net_radiation: int, snow_use: int):
    """Run a short window; return the output and the final snow state by name."""
    sim = make_sim()
    forcing = sim.forcing.df.iloc[:N_STEPS].copy()
    # The sample forcing has no observed Q*, ldown or cloud fraction; options
    # 0, 1001 and 1002 each require one of them
    forcing["qn"] = -25.0 + 0.1 * forcing["kdown"]
    forcing["ldown"] = 320.0
    forcing["fcld"] = 0.5

    sites = [site.model_dump() for site in sim.config.sites]
    if snow_use:
        # Partial snow cover, so NARP's snow and snow-free Q* differ
        for surf in SURFACES:
            frac = 0.5 if surf != "water" else 0.0
            sites[0]["initial_states"][surf].update(
                snowfrac=frac,
                snowpack=50.0 if frac else 0.0,
                snowdens=150.0 if frac else 0.0,
                snowwater=0.0,
                icefrac=0.0,
            )
        sites[0]["initial_states"]["snowalb"] = 0.8

    patch = {
        "sites": sites,
        "model": {
            "physics": {
                "net_radiation": net_radiation,
                "snow_use": snow_use,
                "storage_heat": STORAGE_HEAT[net_radiation],
            }
        },
    }
    respell_options(patch)
    sim.update_config(patch, auto_load_forcing=False)
    sim.update_forcing(forcing)
    df = sim.run(start_date=forcing.index[0], end_date=forcing.index[-1], n_jobs=1).df

    members = json.loads(next(iter(sim.checkpoint.grid_states.values())))["state"][
        "members"
    ]
    bridge = import_module("supy.suews_bridge")
    snow_state = bridge.SnowState.from_values_payload(
        members["snow_state"]["schema_version"], members["snow_state"]["values"]
    ).to_dict()
    return df.xs(1, level="grid"), snow_state


@pytest.fixture(scope="module")
def narp_cases(short_sample_sim):
    """Read-only results for each (net_radiation, snow_use) case, run once."""
    cases = [(method, 0) for method in NARP_SKIPPED_METHODS]
    cases += [(method, 1) for method in SPARTACUS_METHODS]
    cases.append((3, 0))
    return {case: _run_case(short_sample_sim, *case) for case in cases}


def _narp_snow_state(snow_state: dict) -> np.ndarray:
    """Per-surface values of the NARP-only snow fields (keyed ``<field>.<surface>``)."""
    values = [
        value
        for key, value in snow_state.items()
        if key.split(".")[0] in NARP_SNOW_STATE
    ]
    # Guards against a silent pass on an empty selection if the keys are renamed
    assert len(values) == len(NARP_SNOW_STATE) * len(SURFACES)
    return np.array(values, dtype=float)


@pytest.mark.parametrize("method", NARP_SKIPPED_METHODS)
def test_skipped_narp_takes_snow_qn_from_total_qn(narp_cases, method):
    """Without NARP's snow partition, QNSnowFr and QNSnow are QN itself."""
    df, _ = narp_cases[method, 0]
    suews = df.xs("SUEWS", level="group", axis=1)

    assert np.isfinite(suews["QN"]).all()
    assert np.isfinite(suews["QNSnowFr"]).all()
    assert np.isfinite(suews["QNSnow"]).all()
    # Exact: the kernel assigns the same value, no arithmetic in between
    np.testing.assert_array_equal(suews["QNSnowFr"], suews["QN"])
    np.testing.assert_array_equal(suews["QNSnow"], suews["QN"])


@pytest.mark.parametrize("method", NARP_SKIPPED_METHODS)
def test_skipped_narp_leaves_sentinel_snow_radiation_state(narp_cases, method):
    """NARP-only per-surface snow radiation state is -999 when NARP is skipped."""
    _, snow_state = narp_cases[method, 0]

    np.testing.assert_array_equal(_narp_snow_state(snow_state), SENTINEL)


@pytest.mark.parametrize("method", SPARTACUS_METHODS)
def test_narp_still_runs_with_snow_under_spartacus(narp_cases, method):
    """With snow on, NARP runs: its snow state is set and snow Q* is partitioned."""
    df, snow_state = narp_cases[method, 1]
    suews = df.xs("SUEWS", level="group", axis=1)
    narp_state = _narp_snow_state(snow_state)

    assert np.isfinite(narp_state).all()
    assert (narp_state != SENTINEL).all()
    assert np.isfinite(suews["QNSnow"]).all()
    assert np.isfinite(suews["QNSnowFr"]).all()
    assert (suews["QNSnow"] != suews["QNSnowFr"]).any()


def test_spartacus_output_is_sentinel_without_spartacus(narp_cases):
    """A non-SPARTACUS run leaves the whole SPARTACUS group at -999 (NaN here)."""
    no_spartacus = narp_cases[3, 0][0].xs("SPARTACUS", level="group", axis=1)
    spartacus = narp_cases[1003, 0][0].xs("SPARTACUS", level="group", axis=1)

    assert no_spartacus.isna().all().all()
    # Control: the same check would fail if SPARTACUS had run
    assert spartacus.notna().any().any()
