"""Heights of ``roughness_length_momentum: lambdap_dependent`` (gh#3065, gh#3077).

The option follows the curve sketched in Fig. 1a of Grimmond and Oke (1999,
https://doi.org/10.1175/1520-0450(1999)038<1262:APOUAD>2.0.CO;2), which starts
at (0, 0) and ends at (1, 1). The earlier fit was below zero for a plan area
index under about 0.011, and the run stopped with code 14. The model also
multiplied both ratios by the plan area index once more (gh#3077).
"""

from conftest import load_sample_frames, run_simulation
import numpy as np
import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model import SUEWSConfig
from supy.data_model.core.type import POROSITY_EVETR
from supy.data_model.validation.rules.site_kernels import computed_roughness_heights

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-RESPONSE")]

# Plan area index and zd/zH read from the centre line of Fig. 1a, traced on the
# 300 dpi image of the printed page. Its two ends are printed at (0, 0) and
# (1, 1); the trace itself starts at 0.037.
FIGURE_POINTS = (
    (0.0, 0.0),
    (0.05, 0.035),
    (0.08, 0.064),
    (0.12, 0.165),
    (0.15, 0.300),
    (0.2, 0.503),
    (0.25, 0.608),
    (0.3, 0.675),
    (0.4, 0.749),
    (0.5, 0.810),
    (0.6, 0.862),
    (0.7, 0.903),
    (0.8, 0.938),
    (0.9, 0.968),
    (1.0, 1.0),
)
# The same for z0/zH, the additional roughness of the elements. The line ends at
# 0.75.
ROUGHNESS_POINTS = (
    (0.0, 0.0),
    (0.05, 0.016),
    (0.1, 0.032),
    (0.15, 0.056),
    (0.2, 0.086),
    (0.25, 0.112),
    (0.3, 0.128),
    (0.4, 0.122),
    (0.5, 0.081),
    (0.6, 0.044),
    (0.7, 0.021),
    (0.74, 0.018),
)
# Largest distance of each fit from the traced line.
FIGURE_TOLERANCE = 0.015
ROUGHNESS_TOLERANCE = 0.005
Z0M_GRASS = 0.02
BUILDING_HEIGHT = 22.0
EVERGREEN_HEIGHT = 13.0
DECIDUOUS_HEIGHT = 8.0
DECIDUOUS_POROSITY = 0.5
N_STEPS = 12


def _run(fractions: dict[str, float], path):
    """Run a site with the given land cover, and return its output."""
    src = trv_supy_module / "sample_data" / "sample_config.yml"
    raw = yaml.safe_load(src.read_text(encoding="utf-8"))
    raw["model"]["physics"]["roughness_length_momentum"] = "lambdap_dependent"
    land_cover = raw["sites"][0]["properties"]["land_cover"]
    for name, surface in land_cover.items():
        if name != "ref":
            surface["sfr"]["value"] = fractions.get(name, 0.0)
    land_cover["bldgs"]["bldgh"]["value"] = BUILDING_HEIGHT
    land_cover["evetr"]["height_evergreen_tree"]["value"] = EVERGREEN_HEIGHT
    land_cover["dectr"]["height_deciduous_tree"]["value"] = DECIDUOUS_HEIGHT
    initial = raw["sites"][0]["initial_states"]["dectr"]
    initial["porosity_id"]["value"] = DECIDUOUS_POROSITY
    path.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")
    df_state = SUEWSConfig.from_yaml(str(path)).to_df_state()
    _, df_forcing = load_sample_frames()
    df_output, _ = run_simulation(df_forcing.iloc[:N_STEPS], df_state)
    return df_output.loc[:, "SUEWS"]


def _checked_heights(fractions: dict[str, float]) -> tuple[float, float]:
    """Return the two heights that the configuration check computes."""
    surfaces = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    elements = ("bldgs", "evetr", "dectr")
    return computed_roughness_heights(
        4,
        {name: fractions.get(name, 0.0) for name in surfaces},
        dict(zip(elements, (BUILDING_HEIGHT, EVERGREEN_HEIGHT, DECIDUOUS_HEIGHT))),
        dict.fromkeys(elements, 0.1),
        dict(zip(elements, (1.0, 1.0 - POROSITY_EVETR, 1.0 - DECIDUOUS_POROSITY))),
    )


def _built(plan_area_index: float) -> dict[str, float]:
    """Return the land cover of a site of buildings and grass."""
    return {"bldgs": plan_area_index, "grass": 1.0 - plan_area_index}


@pytest.mark.core
@pytest.mark.parametrize(
    "fractions",
    [
        *(
            pytest.param(_built(index), id=f"built-{index:g}")
            for index in (0.0001, 0.005, 0.01, 0.05, 0.2, 0.6, 1.0)
        ),
        pytest.param(
            {"bldgs": 0.2, "evetr": 0.1, "dectr": 0.3, "paved": 0.3, "water": 0.1},
            id="buildings-and-trees",
        ),
        pytest.param({"evetr": 0.3, "dectr": 0.7}, id="woodland"),
    ],
)
def test_run_and_check_share_the_curves(fractions, tmp_path):
    """The run completes, with the two heights that the check computes.

    The first three sites stopped with code 14 before gh#3065.
    """
    df_output = _run(fractions, tmp_path / "config.yml")

    assert np.isfinite(df_output["QH"].to_numpy()).all()
    zdm, z0m = _checked_heights(fractions)
    assert zdm > 0.0
    assert z0m > 0.0
    assert df_output["zdm"].to_numpy() == pytest.approx(zdm, rel=1e-6)
    assert df_output["z0m"].to_numpy() == pytest.approx(z0m, rel=1e-6)


@pytest.mark.core
def test_curves_follow_the_figure():
    """Both fits start at zero, have the shape of the figure and stay close to it."""
    index = np.linspace(0.0, 1.0, 2001)
    zdm, z0m = np.array([_checked_heights(_built(p)) for p in index]).T
    displacement = zdm / BUILDING_HEIGHT
    # The figure gives what the elements add to the roughness of the ground.
    roughness = (z0m - Z0M_GRASS * (1.0 - index)) / BUILDING_HEIGHT

    assert displacement[0] == 0.0
    assert displacement[-1] == pytest.approx(1.0, abs=2e-3)
    assert displacement.max() <= 1.0
    assert (np.diff(displacement) > 0.0).all()
    assert roughness[0] == pytest.approx(0.0, abs=1e-12)
    peak = roughness.argmax()
    assert (np.diff(roughness[: peak + 1]) > 0.0).all()
    assert (np.diff(roughness[peak:]) < 1e-12).all()
    # Beyond the end of the line the last value stays.
    assert roughness[-1] == pytest.approx(0.017, abs=1e-3)
    for curve, points, tolerance in (
        (displacement, FIGURE_POINTS, FIGURE_TOLERANCE),
        (roughness, ROUGHNESS_POINTS, ROUGHNESS_TOLERANCE),
    ):
        for plan_area_index, value in points:
            fitted = np.interp(plan_area_index, index, curve)
            assert fitted == pytest.approx(value, abs=tolerance)


@pytest.mark.core
def test_a_few_buildings_do_not_make_the_roughness_jump():
    """0.1 % buildings on grass change the roughness length by under a centimetre (gh#271)."""
    _, grass = _checked_heights(_built(0.0))
    _, nearly_grass = _checked_heights(_built(0.001))

    assert grass == pytest.approx(Z0M_GRASS)
    assert nearly_grass == pytest.approx(grass, abs=0.01)
