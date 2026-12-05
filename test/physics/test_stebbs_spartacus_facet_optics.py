"""STEBBS and SPARTACUS see one building envelope (gh#1101, gh#1102).

When STEBBS is the facet model (storage heat method 7), SPARTACUS takes the
roof and facade albedo and emissivity from the STEBBS archetype, and the facade
temperature it emits from is the radiative temperature of opaque wall and
windows together. At the facet STEBBS samples, the shortwave SPARTACUS removes
from the canyon must equal what STEBBS takes in, and the longwave SPARTACUS
emits must follow from the STEBBS temperatures and emissivities.

The vertical-layer albedo and emissivity are set well away from the archetype
values, and the opaque transmissivity and roof direct-beam albedo multiplier
are made active, so a run that did not take its optics from STEBBS would fail.
"""

from pathlib import Path

import numpy as np
import pytest
import yaml

import supy as sp

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-BALANCE", "C-BIND")]

STEBBS_TEST_DIR = (
    Path(__file__).parent.parent / "fixtures" / "data_test" / "stebbs_test"
)

# Hours of the fixture's first day to run: night, sunrise and the midday peak,
# enough for both the shortwave and longwave terms to cross their full range.
RUN_START = "2017-08-26 00:00"
RUN_END = "2017-08-26 15:55"

# Shortwave is compared where the facet irradiance is large enough for the
# absorbed fraction to be well defined [W m-2].
KIN_MIN = 50.0

# Absorbed shortwave fractions agree to round-off once the optics are shared.
SW_FRACTION_ATOL = 1e-3

# SPARTACUS emits from the facet temperatures STEBBS carries from the end of
# the previous timestep (on the first timestep, the configured initial outdoor
# surface temperature), so its net longwave is reproduced from those
# temperatures and the archetype emissivities to round-off [W m-2].
LW_NET_ATOL = 1e-6

C2K = 273.15  # [K]

# Vertical-layer optics deliberately unlike the archetype (0.345 to 0.655
# albedo, 0.9 emissivity), so that using them would fail every comparison.
LAYER_ALB = 0.05
LAYER_EMIS = 0.6

# STEBBS takes up no shortwave through opaque transmissivity and applies one
# absorptivity to all roof shortwave. A non-zero opaque transmissivity and an
# active, non-unit roof direct-beam albedo multiplier would each make
# SPARTACUS absorb a different fraction if it did not follow STEBBS.
OPAQUE_TRANSMISSIVITY = 0.1
ROOF_DIRECT_ALBEDO_FACTOR = 1.3

STEFAN_BOLTZMANN = 5.670374419e-8  # [W m-2 K-4]


@pytest.fixture(scope="module")
def stebbs_spartacus_run():
    """Run the STEBBS fixture configuration (SPARTACUS 1003) for part of a day."""
    config_path = STEBBS_TEST_DIR / "sample_config.yml"
    properties = yaml.safe_load(config_path.read_text(encoding="utf-8"))["sites"][0][
        "properties"
    ]
    archetype = properties["building_archetype"]
    # STEBBS starts every outdoor surface at this temperature [degC].
    t_initial = properties["stebbs"]["temperature_air_outdoor_initial"]["value"]
    simulation = sp.SUEWSSimulation(config_path)
    df_forcing = simulation.forcing.df.loc[RUN_START:RUN_END].copy()
    # The fixture forcing uses -999 as a dry-period rain sentinel.
    df_forcing["rain"] = df_forcing["rain"].clip(lower=0)
    config = simulation.config
    layers = config.sites[0].properties.vertical_layers
    for facet in [*layers.roofs, *layers.walls]:
        facet.alb.value = LAYER_ALB
        facet.emis.value = LAYER_EMIS
    for roof in layers.roofs:
        roof.roof_albedo_dir_mult_fact.value = ROOF_DIRECT_ALBEDO_FACTOR
    config.sites[0].properties.spartacus.use_sw_direct_albedo.value = 1.0
    building = config.sites[0].properties.building_archetype
    building.transmissivity_wall_external.value = OPAQUE_TRANSMISSIVITY
    building.transmissivity_roof_external.value = OPAQUE_TRANSMISSIVITY
    simulation.update_config(config, auto_load_forcing=False)
    simulation.update_forcing(df_forcing)
    output = simulation.run(
        start_date=df_forcing.index[0], end_date=df_forcing.index[-1]
    )
    df_output = output.df
    df_output = df_output.xs(df_output.index.get_level_values(0)[0], level=0)
    keys = (
        "area_footprint",
        "area_wall_external",
        "ratio_window_to_wall",
        "emissivity_wall_external",
        "emissivity_window_external",
        "emissivity_roof_external",
    )
    params = {key: archetype[key]["value"] for key in keys}
    params["t_initial"] = t_initial + C2K
    return df_output, params


def _matching_layer(df_spartacus, prefix, stebbs_input, mask):
    """SPARTACUS layer whose facet input STEBBS received (STEBBS picks one layer)."""
    for name in df_spartacus.columns:
        if name.startswith(prefix) and np.allclose(
            df_spartacus[name][mask], stebbs_input[mask]
        ):
            return name.rsplit("_", 1)[1]
    raise AssertionError(f"no SPARTACUS {prefix}* layer matches the STEBBS input")


def _spartacus_absorbed_fraction(df_spartacus, facet, stebbs_input, mask):
    """Absorbed shortwave fraction SPARTACUS assigns to the facet STEBBS uses."""
    layer = _matching_layer(df_spartacus, f"KIn_{facet}_", stebbs_input, mask)
    return (
        df_spartacus[f"KNet_{facet}_{layer}"] / df_spartacus[f"KIn_{facet}_{layer}"]
    )[mask]


def test_stebbs_and_spartacus_absorb_the_same_shortwave(stebbs_spartacus_run):
    """At the sampled facets, both schemes take up the same shortwave fraction."""
    df_output, arch = stebbs_spartacus_run
    df_spartacus, df_stebbs = df_output["SPARTACUS"], df_output["STEBBS"]

    wall_in = df_stebbs["Kwall_in"]
    sunlit_wall = wall_in > KIN_MIN
    stebbs_wall = (
        (
            df_stebbs["Qsw_abs_wall_FA"]
            + df_stebbs["Qsw_abs_win_FA"]
            + df_stebbs["Qsw_trans_win_FA"]
        )
        * arch["area_footprint"]
        / (wall_in * arch["area_wall_external"])
    )[sunlit_wall]

    roof_in = df_stebbs["Kroof_in"]
    sunlit_roof = roof_in > KIN_MIN
    stebbs_roof = (df_stebbs["Qsw_abs_roof_FA"] / roof_in)[sunlit_roof]

    assert sunlit_wall.sum() > 0 and sunlit_roof.sum() > 0
    np.testing.assert_allclose(
        _spartacus_absorbed_fraction(df_spartacus, "Wall", wall_in, sunlit_wall),
        stebbs_wall,
        atol=SW_FRACTION_ATOL,
    )
    np.testing.assert_allclose(
        _spartacus_absorbed_fraction(df_spartacus, "Roof", roof_in, sunlit_roof),
        stebbs_roof,
        atol=SW_FRACTION_ATOL,
    )


def test_spartacus_emits_from_stebbs_facade(stebbs_spartacus_run):
    """Facade net longwave follows from STEBBS wall and window temperatures."""
    df_output, arch = stebbs_spartacus_run
    df_spartacus, df_stebbs = df_output["SPARTACUS"], df_output["STEBBS"]

    every_step = df_stebbs["Lwall_in"] == df_stebbs["Lwall_in"]
    layer = _matching_layer(
        df_spartacus, "LIn_Wall_", df_stebbs["Lwall_in"], every_step
    )
    frac_window = arch["ratio_window_to_wall"]
    emis_wall = arch["emissivity_wall_external"]
    emis_window = arch["emissivity_window_external"]
    emis_facade = (1 - frac_window) * emis_wall + frac_window * emis_window
    # STEBBS facet temperatures [K] at the end of the previous timestep.
    t_wall = df_stebbs["Textwall"].shift(fill_value=arch["t_initial"])
    t_window = df_stebbs["Textwindow"].shift(fill_value=arch["t_initial"])
    expected = emis_facade * df_spartacus[f"LIn_Wall_{layer}"] - STEFAN_BOLTZMANN * (
        (1 - frac_window) * emis_wall * t_wall**4
        + frac_window * emis_window * t_window**4
    )

    assert np.isfinite(expected).all()
    np.testing.assert_allclose(
        df_spartacus[f"LNet_Wall_{layer}"], expected, rtol=0, atol=LW_NET_ATOL
    )


def test_spartacus_emits_from_stebbs_roof(stebbs_spartacus_run):
    """Roof net longwave follows from the STEBBS roof temperature."""
    df_output, arch = stebbs_spartacus_run
    df_spartacus, df_stebbs = df_output["SPARTACUS"], df_output["STEBBS"]

    every_step = df_stebbs["Lroof_in"] == df_stebbs["Lroof_in"]
    layer = _matching_layer(
        df_spartacus, "LIn_Roof_", df_stebbs["Lroof_in"], every_step
    )
    emis_roof = arch["emissivity_roof_external"]
    t_roof = df_stebbs["Textroof"].shift(fill_value=arch["t_initial"])
    expected = emis_roof * (
        df_spartacus[f"LIn_Roof_{layer}"] - STEFAN_BOLTZMANN * t_roof**4
    )

    assert np.isfinite(expected).all()
    np.testing.assert_allclose(
        df_spartacus[f"LNet_Roof_{layer}"], expected, rtol=0, atol=LW_NET_ATOL
    )


def _run_with_window(absorptivity, transmissivity, ratio_window_to_wall):
    """Run one hour of the fixture with the given window optics."""
    simulation = sp.SUEWSSimulation(STEBBS_TEST_DIR / "sample_config.yml")
    df_forcing = simulation.forcing.df.loc[RUN_START:"2017-08-26 00:55"].copy()
    df_forcing["rain"] = df_forcing["rain"].clip(lower=0)
    config = simulation.config
    building = config.sites[0].properties.building_archetype
    building.absorptivity_window_external.value = absorptivity
    building.transmissivity_window_external.value = transmissivity
    building.ratio_window_to_wall.value = ratio_window_to_wall
    simulation.update_config(config, auto_load_forcing=False)
    simulation.update_forcing(df_forcing)
    return simulation.run(start_date=df_forcing.index[0], end_date=df_forcing.index[-1])


# Window absorptivity + transmissivity = 1.3 in both tests below.


def test_unphysical_window_is_rejected_when_facade_hides_it():
    """At a window-to-wall ratio of 0.25 the facade albedo is still 0.18."""
    with pytest.raises(sp.SUEWSKernelError, match="window absorptivity"):
        _run_with_window(0.5, 0.8, 0.25)


def test_unphysical_window_is_rejected_when_facade_albedo_is_negative():
    """At a window-to-wall ratio of 0.9 the facade albedo itself is negative."""
    with pytest.raises(sp.SUEWSKernelError, match="window absorptivity"):
        _run_with_window(0.5, 0.8, 0.9)


def test_non_reflecting_window_is_accepted():
    """A window that takes up all its shortwave (0.8 + 0.2) is valid at any ratio."""
    output = _run_with_window(0.8, 0.2, 1.0)
    assert np.isfinite(output.df["SUEWS"]["QN"]).all()
