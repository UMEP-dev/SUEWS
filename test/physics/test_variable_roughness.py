"""Heights of the default ``roughness_length_momentum: variable`` (gh#3090).

The rule of thumb takes 0.7 and 0.1 of the mean height of buildings and trees
(Grimmond and Oke 1999,
https://doi.org/10.1175/1520-0450(1999)038<1262:APOUAD>2.0.CO;2). The model
multiplied both by the plan area index, so they were reached only at full cover.
They now apply in full from an index of 0.35, and fall in proportion to the
index below it. That value is a choice made for SUEWS: near it the displacement
height in Fig. 1a passes 0.7 and medium density begins in Table 7.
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

FULL_FROM = 0.35
Z0M_GRASS = 0.02
BUILDING_HEIGHT = 22.0
EVERGREEN_HEIGHT = 13.0
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _run(fractions: dict[str, float], path):
    """Run an hour on the given land cover with the default method."""
    src = trv_supy_module / "sample_data" / "sample_config.yml"
    raw = yaml.safe_load(src.read_text(encoding="utf-8"))
    del raw["model"]["physics"]["roughness_length_momentum"]
    land_cover = raw["sites"][0]["properties"]["land_cover"]
    for name in SURFACES:
        land_cover[name]["sfr"]["value"] = fractions.get(name, 0.0)
    land_cover["bldgs"]["bldgh"]["value"] = BUILDING_HEIGHT
    land_cover["evetr"]["height_evergreen_tree"]["value"] = EVERGREEN_HEIGHT
    path.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")
    df_state = SUEWSConfig.from_yaml(str(path)).to_df_state()
    _, df_forcing = load_sample_frames()
    df_output, _ = run_simulation(df_forcing.iloc[:12], df_state)
    return df_output.loc[:, "SUEWS"]


def _expected(fractions: dict[str, float]) -> tuple[float, float]:
    """Return the displacement height and roughness length of the rule of thumb."""
    built = fractions.get("bldgs", 0.0)
    trees = fractions.get("evetr", 0.0) * (1.0 - POROSITY_EVETR)
    index = built + trees
    mean_height = (built * BUILDING_HEIGHT + trees * EVERGREEN_HEIGHT) / index
    share = min(1.0, index / FULL_FROM)
    ground = Z0M_GRASS * fractions.get("grass", 0.0)
    return 0.7 * mean_height * share, 0.1 * mean_height * share + ground


def _checked(built: float) -> tuple[float, float]:
    """Return the heights the configuration check computes for buildings on grass."""
    elements = ("bldgs", "evetr", "dectr")
    return computed_roughness_heights(
        2,
        {**dict.fromkeys(SURFACES, 0.0), "bldgs": built, "grass": 1.0 - built},
        dict(zip(elements, (BUILDING_HEIGHT, EVERGREEN_HEIGHT, 0.0))),
        dict.fromkeys(elements, 0.1),
        dict(zip(elements, (1.0, 1.0 - POROSITY_EVETR, 1.0))),
    )


@pytest.mark.core
@pytest.mark.parametrize(
    "fractions",
    [
        *(
            pytest.param({"bldgs": built, "grass": 1.0 - built}, id=f"built-{built:g}")
            for built in (0.001, 0.1, 0.34, 0.36, 0.6, 1.0)
        ),
        pytest.param({"bldgs": 0.2, "evetr": 0.3, "grass": 0.5}, id="with-trees"),
        pytest.param({"evetr": 0.2, "grass": 0.8}, id="sparse-trees"),
    ],
)
def test_default_heights_follow_the_rule_of_thumb(fractions, tmp_path):
    """The full ratios from an index of 0.35, and a share of them below it."""
    df_output = _run(fractions, tmp_path / "config.yml")

    zdm, z0m = _expected(fractions)
    assert np.isfinite(df_output["QH"].to_numpy()).all()
    assert df_output["zdm"].to_numpy() == pytest.approx(zdm, rel=1e-6)
    assert df_output["z0m"].to_numpy() == pytest.approx(z0m, rel=1e-6)


@pytest.mark.core
def test_heights_start_at_the_ground_and_do_not_jump():
    """0.1 % more buildings never move the roughness length by 1 cm (gh#271)."""
    built = np.linspace(0.0, 1.0, 1001)
    zdm, z0m = np.array([_checked(share) for share in built]).T

    assert zdm[0] == 0.0
    assert z0m[0] == pytest.approx(Z0M_GRASS)
    assert np.abs(np.diff(z0m)).max() < 0.01
    assert np.abs(np.diff(zdm)).max() < 0.05
    dense = built >= FULL_FROM
    assert zdm[dense] == pytest.approx(0.7 * BUILDING_HEIGHT)
