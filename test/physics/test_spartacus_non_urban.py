"""Regression tests for non-urban SPARTACUS paths."""

from conftest import load_sample_frames
import numpy as np
import pytest
from supy import SUEWSSimulation

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE", "C-BIND"),
]

# CODATA Stefan-Boltzmann constant [W m-2 K-4].
STEFAN_BOLTZMANN = 5.670374419e-8

# Flat grass tile: fixed optical properties and direct/diffuse split.
FLAT_ALBEDO_DIFFUSE = 0.25
FLAT_EMISSIVITY = 0.95
FLAT_FRACTION_DIRECT = 0.6


def _forest_only_direct_albedo_state(df_state_init):
    df_state = df_state_init.iloc[[0]].copy()

    for idx in range(7):
        df_state.loc[:, ("sfr_surf", f"({idx},)")] = 0.0
    df_state.loc[:, ("sfr_surf", "(2,)")] = 1.0

    for idx in range(3):
        df_state.loc[:, ("building_frac", f"({idx},)")] = 0.0
        df_state.loc[:, ("building_scale", f"({idx},)")] = 0.0
        df_state.loc[:, ("veg_frac", f"({idx},)")] = 0.0
    df_state.loc[:, ("veg_frac", "(0,)")] = 1.0
    # The top layer lies above the 13.1 m evergreen canopy.
    df_state.loc[:, ("veg_scale", "(2,)")] = 0.0

    df_state.loc[:, ("bldgh", "0")] = 0.0
    df_state.loc[:, ("faibldg", "0")] = 0.0
    df_state.loc[:, ("evetreeh", "0")] = 13.1
    df_state.loc[:, ("faievetree", "0")] = 0.3
    df_state.loc[:, ("dectreeh", "0")] = 0.0
    df_state.loc[:, ("faidectree", "0")] = 0.0

    df_state.loc[:, ("netradiationmethod", "0")] = 1001
    df_state.loc[:, ("use_sw_direct_albedo", "0")] = 1.0

    return df_state


def _make_flat_grass(df_state):
    """Replace the forest with bare grass so no canopy or facets remain."""
    df_state.loc[:, ("sfr_surf", "(2,)")] = 0.0
    df_state.loc[:, ("sfr_surf", "(4,)")] = 1.0
    df_state.loc[:, "veg_frac"] = 0.0
    df_state.loc[:, "veg_scale"] = 0.0
    df_state.loc[:, ("evetreeh", "0")] = 0.0
    df_state.loc[:, ("faievetree", "0")] = 0.0
    # Fix grass optical properties independently of seasonal phenology.
    for name in ("albmin_grass", "albmax_grass", "albgrass_id"):
        df_state.loc[:, (name, "0")] = FLAT_ALBEDO_DIFFUSE
    df_state.loc[:, ("emis", "(4,)")] = FLAT_EMISSIVITY
    df_state.loc[:, ("kdown_split_method", "0")] = 2
    df_state.loc[:, ("sw_dn_direct_frac", "0")] = FLAT_FRACTION_DIRECT


def _daytime_forcing(df_forcing):
    df_forcing_daytime = df_forcing.loc[df_forcing["kdown"] > 100].iloc[:2]
    # Method 1001 uses observed longwave; the sample has missing ldown.
    df_forcing_daytime = df_forcing_daytime.copy()
    df_forcing_daytime["ldown"] = 300.0
    return df_forcing_daytime


@pytest.mark.parametrize("air_ext_lw", [0.0, 0.01])
@pytest.mark.parametrize("with_trees", [True, False], ids=["forest", "flat"])
def test_non_urban_spartacus_direct_albedo_runs_without_urban_arrays(
    air_ext_lw, with_trees
):
    """Zero building geometry must work with and without trees (GH#1498)."""
    df_state_init, df_forcing = load_sample_frames()
    df_state = _forest_only_direct_albedo_state(df_state_init)
    df_state.loc[:, ("air_ext_lw", "0")] = air_ext_lw
    albedo_diffuse = FLAT_ALBEDO_DIFFUSE
    albedo_direct_factor = df_state[("ground_albedo_dir_mult_fact", "0")].iloc[0]
    emissivity = FLAT_EMISSIVITY
    fraction_direct = FLAT_FRACTION_DIRECT
    if not with_trees:
        _make_flat_grass(df_state)
    df_forcing_daytime = _daytime_forcing(df_forcing)

    simulation = SUEWSSimulation.from_state(df_state)
    simulation.update_forcing(df_forcing_daytime)
    output = simulation.run(n_jobs=1)
    kernel_warnings = output.kernel_warnings
    spartacus_warnings = kernel_warnings[
        kernel_warnings["location"].str.contains("SPARTACUS", case=False, na=False)
    ]
    # A pure forest has no non-tree ground, so the allocation reports that it
    # gives the understorey absorption to the trees; that is expected here.
    # Any other SPARTACUS warning, notably a NaN fallback, fails the test.
    understorey = spartacus_warnings["message"].str.contains(
        "no non-tree surface area", na=False
    )
    unexpected = spartacus_warnings[~understorey]
    assert unexpected.empty, unexpected.to_string(index=False)
    assert understorey.any() == with_trees
    df_output = output.df

    assert "SPARTACUS" in df_output.columns.get_level_values(0)

    spartacus = df_output.xs("SPARTACUS", level=0, axis=1)
    fluxes = spartacus[
        [
            "KTopDnDir",
            "KTopDnDif",
            "Kup",
            "Lup",
            "KNet_Grnd",
            "LUp_Grnd",
            "LTopDn",
            "LTopNet",
            "LNet_Grnd",
        ]
    ]

    assert len(spartacus) == len(df_forcing_daytime)
    assert (spartacus["KTopDnDir"] > 0).any()
    assert np.isfinite(fluxes.to_numpy()).all()
    assert np.isfinite(df_output["SUEWS", "QN"]).all()
    assert not np.isclose(fluxes.to_numpy(), -999.0).any()
    np.testing.assert_allclose(spartacus["LTopDn"], 300.0)
    # Absent facets contribute zero at every configured layer.
    for facet in ("Roof", "Wall"):
        for band in ("K", "L"):
            for quantity in ("In", "Net"):
                columns = [f"{band}{quantity}_{facet}_{layer}" for layer in range(1, 4)]
                np.testing.assert_allclose(spartacus[columns], 0.0, atol=1e-12)
    if not with_trees:
        # No canopy: both boundaries obey the flat-tile radiation laws.
        kdown = df_forcing_daytime["kdown"].to_numpy()
        expected_shortwave = (
            kdown * fraction_direct * (1 - albedo_diffuse * albedo_direct_factor)
            + kdown * (1 - fraction_direct) * (1 - albedo_diffuse)
        )
        # Flat-tile longwave laws: exact Kirchhoff/energy closure to round-off,
        # plus Stefan-Boltzmann emission consistent with the converged grass
        # temperature Ts_Grass (which updates by up to 0.3 * 0.05 K in the
        # post-radiation relaxation pass, up to ~0.09 W m-2).
        ldown = df_forcing_daytime["ldown"].to_numpy()
        temperature_ground = df_output["SUEWS", "Ts_Grass"].to_numpy() + 273.15
        expected_emission = emissivity * STEFAN_BOLTZMANN * temperature_ground**4
        expected_longwave_exact = emissivity * ldown - spartacus["LUp_Grnd"].to_numpy()
        expected_longwave_from_ts = emissivity * ldown - expected_emission
        # Shortwave and flat-tile longwave closure should agree to double-precision round-off.
        for column in ("KTopNet", "KNet_Grnd"):
            np.testing.assert_allclose(
                spartacus[column], expected_shortwave, rtol=0, atol=1e-10
            )
        np.testing.assert_allclose(
            spartacus["Lup"],
            (1.0 - emissivity) * ldown + spartacus["LUp_Grnd"].to_numpy(),
            rtol=0,
            atol=1e-10,
        )
        for column in ("LTopNet", "LNet_Grnd"):
            np.testing.assert_allclose(
                spartacus[column], expected_longwave_exact, rtol=0, atol=1e-10
            )
            np.testing.assert_allclose(
                spartacus[column], expected_longwave_from_ts, rtol=0, atol=0.25
            )


@pytest.mark.parametrize("use_sw_direct_albedo", [0.0, 1.0], ids=["off", "on"])
def test_flat_tile_direct_albedo_switch_reaches_spartacus(use_sw_direct_albedo):
    """The site-level direct-albedo switch must reach the kernel (GH#1858)."""
    df_state_init, df_forcing = load_sample_frames()
    df_state = _forest_only_direct_albedo_state(df_state_init)
    _make_flat_grass(df_state)
    # A factor away from 1 makes the switch visible in the ground budget.
    albedo_direct_factor = 1.6
    df_state.loc[:, ("ground_albedo_dir_mult_fact", "0")] = albedo_direct_factor
    df_state.loc[:, ("use_sw_direct_albedo", "0")] = use_sw_direct_albedo
    df_forcing_daytime = _daytime_forcing(df_forcing)

    simulation = SUEWSSimulation.from_state(df_state)
    simulation.update_forcing(df_forcing_daytime)
    spartacus = simulation.run(n_jobs=1).df.xs("SPARTACUS", level=0, axis=1)

    albedo_direct = FLAT_ALBEDO_DIFFUSE
    if use_sw_direct_albedo:
        albedo_direct *= albedo_direct_factor
    kdown = df_forcing_daytime["kdown"].to_numpy()
    expected_shortwave = kdown * FLAT_FRACTION_DIRECT * (1 - albedo_direct) + kdown * (
        1 - FLAT_FRACTION_DIRECT
    ) * (1 - FLAT_ALBEDO_DIFFUSE)
    for column in ("KTopNet", "KNet_Grnd"):
        np.testing.assert_allclose(
            spartacus[column], expected_shortwave, rtol=0, atol=1e-10
        )
