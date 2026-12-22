"""Displacement height of ``roughness_length_momentum: lambdap_dependent`` (gh#3065).

The option follows the curve sketched in Fig. 1a of Grimmond and Oke (1999,
https://doi.org/10.1175/1520-0450(1999)038<1262:APOUAD>2.0.CO;2), which starts
at (0, 0) and ends at (1, 1). The earlier fit was below zero for a plan area
index under about 0.011, and the run stopped with code 14.
"""

from conftest import load_sample_frames, run_simulation
import numpy as np
import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model import SUEWSConfig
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
# Largest distance of the fit from the traced line.
FIGURE_TOLERANCE = 0.015
BUILDING_HEIGHT = 22.0
N_STEPS = 12


def _run(plan_area_index: float, path):
    """Run a site of buildings and grass, and return its output."""
    src = trv_supy_module / "sample_data" / "sample_config.yml"
    raw = yaml.safe_load(src.read_text(encoding="utf-8"))
    raw["model"]["physics"]["roughness_length_momentum"] = "lambdap_dependent"
    land_cover = raw["sites"][0]["properties"]["land_cover"]
    for name, surface in land_cover.items():
        if name != "ref":
            surface["sfr"]["value"] = 0.0
    land_cover["bldgs"]["sfr"]["value"] = plan_area_index
    land_cover["grass"]["sfr"]["value"] = 1.0 - plan_area_index
    land_cover["bldgs"]["bldgh"]["value"] = BUILDING_HEIGHT
    path.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")
    df_state = SUEWSConfig.from_yaml(str(path)).to_df_state()
    _, df_forcing = load_sample_frames()
    df_output, _ = run_simulation(df_forcing.iloc[:N_STEPS], df_state)
    return df_output.loc[:, "SUEWS"]


def _checked_height(plan_area_index: float) -> float:
    """Return the displacement height that the configuration check computes."""
    trees = ("evetr", "dectr")
    zdm, _ = computed_roughness_heights(
        4,
        {
            **dict.fromkeys(("paved", "bsoil", "water", *trees), 0.0),
            "bldgs": plan_area_index,
            "grass": 1.0 - plan_area_index,
        },
        {"bldgs": BUILDING_HEIGHT, **dict.fromkeys(trees, 0.0)},
        {"bldgs": 0.1, **dict.fromkeys(trees, 0.0)},
        {"bldgs": 1.0, **dict.fromkeys(trees, 1.0)},
    )
    return zdm


@pytest.mark.core
@pytest.mark.parametrize("plan_area_index", [0.0001, 0.005, 0.01, 0.05, 0.2, 0.6])
def test_run_and_check_share_the_curve(plan_area_index, tmp_path):
    """The run completes, with the displacement height that the check computes.

    The first three sites stopped with code 14 before gh#3065.
    """
    df_output = _run(plan_area_index, tmp_path / "config.yml")

    assert np.isfinite(df_output["QH"].to_numpy()).all()
    expected = _checked_height(plan_area_index)
    assert expected > 0.0
    assert df_output["zdm"].to_numpy() == pytest.approx(expected, rel=1e-6)


@pytest.mark.core
def test_curve_follows_the_figure():
    """The fit stays close to the figure, starts at zero and never falls."""
    # SUEWS multiplies the ratio by the plan area index once more (gh#271).
    index = np.linspace(1e-6, 1.0, 2001)
    ratio = np.array([_checked_height(p) / BUILDING_HEIGHT / p for p in index])

    assert ratio[0] == pytest.approx(0.0, abs=1e-5)
    assert ratio[-1] == pytest.approx(1.0, abs=2e-3)
    assert ratio.max() <= 1.0
    assert (np.diff(ratio) > 0.0).all()
    for plan_area_index, value in FIGURE_POINTS:
        fitted = np.interp(plan_area_index, index, ratio)
        assert fitted == pytest.approx(value, abs=FIGURE_TOLERANCE)
