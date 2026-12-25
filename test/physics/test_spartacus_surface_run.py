"""Check the ground budget through the supported simulation interface."""

from conftest import load_sample_frames, run_simulation
import numpy as np
import pytest

from supy.data_model import SUEWSConfig
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-BALANCE", "C-BIND"),
]

SURFACES = ["Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water"]
GROUND = [0, 2, 3, 4, 5, 6]


def run_surface_case(direct_albedo=False, storage_heat=5, ehc_surface_coupling=None):
    """Six daytime timesteps with SPARTACUS and the selected storage scheme."""
    state, forcing = load_sample_frames()
    state = state.iloc[[0]].copy()
    state.loc[:, ("netradiationmethod", "0")] = 1003
    state.loc[:, ("storageheatmethod", "0")] = storage_heat
    if ehc_surface_coupling is not None:
        state.loc[:, ("ehc_surface_coupling", "0")] = ehc_surface_coupling
    # Since #1858 this flag reaches the kernel; the test below checks it.
    state.loc[:, ("use_sw_direct_albedo", "0")] = float(direct_albedo)
    state.loc[:, ("ground_albedo_dir_mult_fact", "0")] = 1.4 if direct_albedo else 1.0
    # Keep the canopy and land-cover ground areas identical.
    state.loc[:, ("building_frac", "(0,)")] = state[("sfr_surf", "(1,)")].iloc[0]
    first = np.flatnonzero(forcing["kdown"].to_numpy() > 100)[0]
    forcing = forcing.iloc[first : first + 6].copy()
    output, final = run_simulation(forcing, state, serial_mode=True)
    return output, state, final


@pytest.mark.parametrize("direct_albedo", [False, True])
def test_simulated_surface_ground_budget(direct_albedo):
    output, state, _ = run_surface_case(direct_albedo)
    fractions = state["sfr_surf"].iloc[0].to_numpy()
    surface_qn = output["SUEWS"][[f"QN_{surface}" for surface in SURFACES]].to_numpy()
    solver = output["SPARTACUS"]
    layers = range(1, 4)
    canopy = solver[[f"{band}VegAbs_{i}" for band in "KL" for i in layers]].sum(axis=1)
    # Facet diagnostics are per unit roof or wall area; weight them back to the grid.
    building = sum(
        solver[f"{band}Net_{facet}_{i}"] * solver[f"sfr_{facet}_{i}"]
        for band in "KL" for facet in ("Roof", "Wall") for i in layers
    )
    # The solver's longwave integration closes to a few mW m-2; the surfaces
    # share what is left, so that they sum to the grid value to round-off.
    ground_sw, ground_lw = solver["KNet_Grnd"], solver["LNet_Grnd"]
    leftover = solver["Qn"] - ground_sw - ground_lw - canopy - building
    np.testing.assert_allclose(leftover, 0.0, rtol=0, atol=0.02)
    # test_spartacus_ground_budget.py checks how open ground and trees share the
    # budgets of ground and canopy.
    for tiles, budget in (([1], building), (GROUND, ground_sw + ground_lw + canopy)):
        area = fractions[tiles].sum()
        np.testing.assert_allclose(
            surface_qn[:, tiles] @ fractions[tiles],
            budget + leftover * area,
            rtol=0,
            atol=1e-8,
            err_msg="Each group of surfaces must hold its own part of the solver budget",
        )
    np.testing.assert_allclose(
        surface_qn @ fractions, output["SUEWS", "QN"], rtol=0, atol=1e-8
    )


@pytest.mark.parametrize(
    ("ehc_surface_coupling", "ground_includes_qf"),
    [
        pytest.param(None, False, id="default_implicit"),
        pytest.param(0, True, id="explicit"),
    ],
)
def test_spartacus_ehc_surface_energy_budget(ehc_surface_coupling, ground_includes_qf):
    """SPARTACUS with buildings and supported EHC closes the per-surface energy budget."""
    output, state, _ = run_surface_case(
        storage_heat=5,
        ehc_surface_coupling=ehc_surface_coupling,
    )
    fractions = state["sfr_surf"].iloc[0].to_numpy()
    fluxes = output["SUEWS"]
    columns = [f"{flux}_{surface}" for flux in ["QN", "QS"] for surface in SURFACES]
    assert np.isfinite(fluxes[columns].to_numpy()).all()
    turbulent = output["debug"]
    assert np.isfinite(
        turbulent[[f"{flux}_{s}" for flux in ["QH", "QE"] for s in SURFACES]].to_numpy()
    ).all()
    for flux in ["QN", "QS"]:
        weighted = (
            fluxes[[f"{flux}_{surface}" for surface in SURFACES]].to_numpy() @ fractions
        )
        np.testing.assert_allclose(weighted, fluxes[flux], rtol=0, atol=1e-6)
    # Grid-scale closure holds with QF included in both implicit and explicit coupling.
    grid_residual = (
        fluxes["QN"] + fluxes["QF"] - fluxes["QS"] - fluxes["QH"] - fluxes["QE"]
    )
    np.testing.assert_allclose(grid_residual, 0, rtol=0, atol=1e-6)
    # Under default implicit EHC, QF is not distributed onto ground facets
    # (QF - QIndoor enters canyon air and grid-scale QH; suews_ctrl_driver.f95).
    # Under explicit EHC (ehc_surface_coupling=0), QF is still added per ground facet.
    # QH_Bldgs aggregates roof/wall facet balances without QF
    # (suews_ctrl_driver.f95), so the building tile is left out here.
    qf_ground = fluxes["QF"] if ground_includes_qf else 0.0
    for i in GROUND:
        if fractions[i] == 0:
            continue
        surface = SURFACES[i]
        residual = (
            fluxes[f"QN_{surface}"]
            + qf_ground
            - fluxes[f"QS_{surface}"]
            - turbulent[f"QH_{surface}"]
            - turbulent[f"QE_{surface}"]
        )
        np.testing.assert_allclose(residual, 0, rtol=0, atol=1e-6)


@pytest.mark.parametrize("storage_heat", [1, 6, 8])
def test_spartacus_with_buildings_refuses_non_facet_storage_heat(storage_heat):
    """Both from_state() and from_dict() reject non-facet storage heat with SPARTACUS+buildings (gh#1834)."""
    with pytest.raises(ValueError, match="with SPARTACUS when buildings are present"):
        run_surface_case(storage_heat=storage_heat)

    state, _ = load_sample_frames()
    cfg_dict = SUEWSConfig.from_df_state(state.iloc[[0]]).model_dump(
        exclude_none=True, mode="json"
    )
    cfg_dict["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "air"}}
    cfg_dict["model"]["physics"]["storage_heat"] = {"value": storage_heat}
    respell_options(cfg_dict)
    with pytest.raises(ValueError, match="with SPARTACUS when buildings are present"):
        SUEWSConfig.from_dict(cfg_dict)


@pytest.mark.parametrize(
    ("paved", "buildings"), [(0.6, 0.4), (0.0, 1.0)], ids=["paved", "all_buildings"]
)
def test_absent_land_cover_passes_the_daily_dyohm_update(paved, buildings):
    """A land cover that the site lacks keeps a longwave flux.

    DyOHM reads the daily mean QN of every surface at the first midnight, the
    ones that the site lacks included.
    """
    state, forcing = load_sample_frames()
    state = state.iloc[[0]].copy()
    state.loc[:, ("netradiationmethod", "0")] = 1003
    state.loc[:, ("storageheatmethod", "0")] = 7  # stebbs, with DyOHM for the other surfaces
    state.loc[:, ("stebbsmethod", "0")] = 1
    state.loc[:, ("ohmincqf", "0")] = 0
    for index, fraction in enumerate([paved, buildings, 0.0, 0.0, 0.0, 0.0, 0.0]):
        state.loc[:, ("sfr_surf", f"({index},)")] = fraction
    state.loc[:, ("building_frac", "(0,)")] = buildings
    for layer in range(3):
        state.loc[:, ("veg_frac", f"({layer},)")] = 0.0
        state.loc[:, ("veg_scale", f"({layer},)")] = 0.0
    output, _ = run_simulation(forcing.loc["2012-06-01 00:05":"2012-06-02 01:00"], state)
    fluxes = output["SUEWS"]
    assert (fluxes[["QN_EveTr", "QN_DecTr"]].abs().max() > 1.0).all()
    assert np.isfinite(fluxes[["QN", "QS", "QH", "QE"]].to_numpy()).all()


def test_dyohm_runs_on_a_site_without_buildings():
    """The daily DyOHM update accepts the zero QN of an absent building tile (GH#3257).

    SPARTACUS leaves that tile at exactly zero. The a3 of Liu et al. (2026,
    Eq. 16) is finite there, but the published form divides by the daily mean QN.
    The second midnight has a stored temperature, so a3 follows its change.
    """
    state, forcing = load_sample_frames()
    state = state.iloc[[0]].copy()
    state.loc[:, ("netradiationmethod", "0")] = 1003
    state.loc[:, ("storageheatmethod", "0")] = 6
    for index in range(7):
        state.loc[:, ("sfr_surf", f"({index},)")] = float(index == 4)  # grass only
    output, _ = run_simulation(forcing.loc["2012-04-10 00:05":"2012-04-12 01:00"], state)
    fluxes = output["SUEWS"]
    np.testing.assert_array_equal(fluxes["QN_Bldgs"], 0.0)
    assert np.isfinite(fluxes[["QN", "QS", "QH", "QE"]].to_numpy()).all()
    daily = output["DailyState"][["a1_bldg", "a3_bldg"]].dropna().droplevel(0)
    assert len(daily) == 2
    a1, a3 = daily["a1_bldg"].to_numpy(), daily["a3_bldg"].to_numpy()
    np.testing.assert_array_equal(a3[0], 0.0)
    # With zero QN only the temperature term is left. Buildings read the air
    # temperature at profile level 10, from the timestep before midnight.
    t_half = output["RSL"]["T_10"].droplevel(0)
    change = t_half["2012-04-11 23:55"] - t_half["2012-04-10 23:55"]
    lambda_c = float(state["lambda_c", "0"].iloc[0])
    assert a3[1] == pytest.approx(a1[1] * 5.2 * lambda_c * change, rel=1e-6)


def test_first_dyohm_a3_is_minus_a1_times_the_daily_mean_net_radiation():
    """The net radiation term of a3 keeps its sign and size (GH#3257).

    The first update has no stored midnight temperature, so it takes no change
    in temperature, and a3 = -a1 * (mean QN of the day).
    """
    state, forcing = load_sample_frames()
    state = state.iloc[[0]].copy()
    state.loc[:, ("storageheatmethod", "0")] = 6
    output, _ = run_simulation(forcing.loc["2012-04-10 00:05":"2012-04-11 01:00"], state)
    daily = output["DailyState"][["a1_bldg", "a3_bldg"]].dropna()
    assert len(daily) == 1
    a1, a3 = daily.iloc[0]
    qn = output["SUEWS"]["QN_Bldgs"].droplevel(0)
    mean_qn = qn.loc["2012-04-10 00:05":"2012-04-11 00:00"].mean()
    assert mean_qn > 10.0
    assert a3 == pytest.approx(-a1 * mean_qn, rel=1e-6)


@pytest.mark.parametrize("ehc_surface_coupling", [1, 0], ids=["implicit", "explicit"])
def test_little_open_ground_below_trees_converges(ehc_surface_coupling):
    """A forest site with several small ground covers runs to the end.

    Open ground holds only its own radiation. If it took that of the ground
    beneath crowns too, its net radiation could exceed the sunlight it receives
    (GH#3215). If its own emission were scaled up as well, the implicit run
    would stop with code 116.
    """
    state, forcing = load_sample_frames()
    state = state.iloc[[0]].copy()
    state.loc[:, ("netradiationmethod", "0")] = 1003
    state.loc[:, ("storageheatmethod", "0")] = 5
    state.loc[:, ("ehc_surface_coupling", "0")] = ehc_surface_coupling
    buildings, trees = 0.08, 0.85
    for index, fraction in enumerate([0.02, buildings, 0.45, 0.40, 0.03, 0.02, 0.0]):
        state.loc[:, ("sfr_surf", f"({index},)")] = fraction
    taper = buildings / state[("building_frac", "(0,)")].iloc[0]
    for layer in range(3):
        state.loc[:, ("building_frac", f"({layer},)")] *= taper
        state.loc[:, ("veg_frac", f"({layer},)")] = trees if layer == 0 else 0.0
        state.loc[:, ("veg_scale", f"({layer},)")] = 10.0 if layer == 0 else 0.0
    output, _ = run_simulation(forcing.loc["2012-07-01 00:05":"2012-07-04 00:00"], state)
    fluxes = output["SUEWS"]
    assert np.isfinite(fluxes[["QN", "QS", "QH", "QE"]].to_numpy()).all()
    open_ground = fluxes[["QN_Paved", "QN_Grass", "QN_BSoil"]].max().max()
    assert 0 < open_ground < fluxes["Kdown"].max()
    if ehc_surface_coupling == 1:
        assert output["debug"]["iter"].max() < 60


def test_direct_albedo_flag_reaches_the_kernel():
    """A direct-albedo multiplier must change the ground shortwave the run reports."""
    diffuse_only, _, _ = run_surface_case(direct_albedo=False)
    with_direct, _, _ = run_surface_case(direct_albedo=True)
    difference = (
        with_direct["SPARTACUS", "KNet_Grnd"] - diffuse_only["SPARTACUS", "KNet_Grnd"]
    ).abs()
    assert difference.max() > 1e-3, "use_sw_direct_albedo had no effect on ground shortwave"
