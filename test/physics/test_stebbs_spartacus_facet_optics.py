"""STEBBS and SPARTACUS see one building envelope (gh#1101, gh#1102).

When STEBBS is the facet model (storage heat method 7), SPARTACUS takes the
roof and facade albedo and emissivity from the STEBBS archetype, and the facade
temperature it emits from is the radiative temperature of opaque wall and
windows together. The shortwave and longwave that SPARTACUS removes from the
canyon on a facet must then equal what STEBBS takes into that facet.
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

# SPARTACUS emits from the facet temperatures STEBBS wrote at the end of the
# previous timestep, while STEBBS uses its current temperatures, so the net
# longwave of the two schemes differs by that one-step lag. On walls the lag
# is below 1 W m-2 on this fixture; 3 W m-2 leaves room for the lag while
# still failing on an emissivity mismatch (0.05 in emissivity moves the
# wall net longwave by about 6 W m-2 here).
LW_NET_ATOL = 3.0


@pytest.fixture(scope="module")
def stebbs_spartacus_run():
    """Run the STEBBS fixture configuration (SPARTACUS 1003) for part of a day."""
    config_path = STEBBS_TEST_DIR / "sample_config.yml"
    archetype = yaml.safe_load(config_path.read_text(encoding="utf-8"))["sites"][0][
        "properties"
    ]["building_archetype"]
    simulation = sp.SUEWSSimulation(config_path)
    df_forcing = simulation.forcing.df.loc[RUN_START:RUN_END].copy()
    # The fixture forcing uses -999 as a dry-period rain sentinel.
    df_forcing["rain"] = df_forcing["rain"].clip(lower=0)
    simulation.update_forcing(df_forcing)
    output = simulation.run(
        start_date=df_forcing.index[0], end_date=df_forcing.index[-1]
    )
    df_output = output.df
    df_output = df_output.xs(df_output.index.get_level_values(0)[0], level=0)
    areas = {
        key: archetype[key]["value"] for key in ("area_footprint", "area_wall_external")
    }
    return df_output, areas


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
    """Absorbed shortwave fractions of roof and facade agree between the schemes."""
    df_output, areas = stebbs_spartacus_run
    df_spartacus, df_stebbs = df_output["SPARTACUS"], df_output["STEBBS"]

    wall_in = df_stebbs["Kwall_in"]
    sunlit_wall = wall_in > KIN_MIN
    stebbs_wall = (
        (
            df_stebbs["Qsw_abs_wall_FA"]
            + df_stebbs["Qsw_abs_win_FA"]
            + df_stebbs["Qsw_trans_win_FA"]
        )
        * areas["area_footprint"]
        / (wall_in * areas["area_wall_external"])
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


def test_stebbs_and_spartacus_agree_on_facade_longwave(stebbs_spartacus_run):
    """Net facade longwave agrees between the schemes up to the one-step lag."""
    df_output, areas = stebbs_spartacus_run
    df_spartacus, df_stebbs = df_output["SPARTACUS"], df_output["STEBBS"]

    # STEBBS reports longwave loss as positive per footprint area.
    stebbs_net = (
        -(df_stebbs["Qlw_net_wall_FA"] + df_stebbs["Qlw_net_window_FA"])
        * areas["area_footprint"]
        / areas["area_wall_external"]
    )
    every_step = df_stebbs["Lwall_in"] == df_stebbs["Lwall_in"]
    layer = _matching_layer(
        df_spartacus, "LIn_Wall_", df_stebbs["Lwall_in"], every_step
    )

    # The first timestep has no STEBBS temperature from a previous step.
    np.testing.assert_allclose(
        df_spartacus[f"LNet_Wall_{layer}"].iloc[1:],
        stebbs_net.iloc[1:],
        atol=LW_NET_ATOL,
    )
