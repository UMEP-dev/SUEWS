"""SPARTACUS radiation budgets of a layer that holds no clear air (#3105).

Walls exchange radiation with the open regions of their layer. Where vegetation
fills the street every wall faces vegetation, whatever the contact fraction, and
where buildings fill the layer no wall is exposed.
"""

from importlib.resources import as_file, files
from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml

from supy import SUEWSSimulation

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE", "C-BALANCE"),
]

# The native longwave integration leaves a residual of about 0.002 W m-2; walls
# that emit into an absent region leave more than 100 W m-2.
LW_BUDGET_ATOL = 0.02
SW_BUDGET_ATOL = 1e-8
LAYERS = (1, 2, 3)


def _run(
    work_dir: Path, *, buildings: float, contact: float, vegetation_regions: int = 1
) -> pd.DataFrame:
    """Run four hours of the sample site with trees on all ground between buildings."""
    with as_file(files("supy") / "sample_data") as sample_dir:
        config = yaml.safe_load(
            (sample_dir / "sample_config.yml").read_text(encoding="utf-8")
        )
        forcing = work_dir / "Kc_2012_data_60.txt"
        forcing.write_bytes((sample_dir / forcing.name).read_bytes())
    control, physics = config["model"]["control"], config["model"]["physics"]
    control["forcing"]["file"] = {"value": forcing.name}
    control["start_time"] = "2012-06-13 10:00:00"
    control["end_time"] = "2012-06-13 14:00:00"
    control["output"].update(
        groups=["SUEWS", "SPARTACUS"], include_provisional=True, freq=300
    )
    physics["net_radiation"] = {"spartacus": {"ldown": "air"}}
    physics["storage_heat"] = {"value": "ehc"}

    site = config["sites"][0]["properties"]
    trees = 1.0 - buildings
    cover = {"bldgs": buildings, "dectr": trees}
    for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
        site["land_cover"][name]["sfr"] = {"value": cover.get(name, 0.0)}
    site["vertical_layers"]["building_frac"]["value"][0] = buildings
    site["vertical_layers"]["veg_frac"]["value"][0] = trees
    site["spartacus"]["veg_contact_fraction_const"] = {"value": contact}
    site["spartacus"]["n_vegetation_region_urban"] = {"value": vegetation_regions}

    path = work_dir / "no_clear_air.yml"
    path.write_text(yaml.safe_dump(config, sort_keys=False), encoding="utf-8")
    return SUEWSSimulation(str(path)).run(n_jobs=1).df["SPARTACUS"].astype(float)


def _residual(out: pd.DataFrame, band: str) -> np.ndarray:
    """Return top net flux minus everything absorbed below it."""
    vegetation = [f"{band}VegAbs_{i}" for i in LAYERS]
    if out[vegetation].isna().all(axis=None):  # Not written for a tree-free site.
        out = out.fillna(dict.fromkeys(vegetation, 0.0))
    absorbed = out[f"{band}Net_Grnd"] + sum(
        out[f"sfr_Roof_{i}"] * out[f"{band}Net_Roof_{i}"]
        + out[f"sfr_Wall_{i}"] * out[f"{band}Net_Wall_{i}"]
        + out[f"{band}CAAbs_{i}"]
        + out[f"{band}VegAbs_{i}"]
        for i in LAYERS
    )
    return (out[f"{band}TopNet"] - absorbed).to_numpy()


def _assert_budgets_close(out: pd.DataFrame) -> None:
    np.testing.assert_allclose(_residual(out, "L"), 0.0, rtol=0, atol=LW_BUDGET_ATOL)
    np.testing.assert_allclose(_residual(out, "K"), 0.0, rtol=0, atol=SW_BUDGET_ATOL)


def test_walls_face_vegetation_when_it_fills_the_street(tmp_path):
    """Budgets close and the contact fraction has no effect without clear air."""
    # One test, not parameters: each case needs its own pair of runs.
    for regions in (1, 2):
        # ARRANGE / ACT
        default_contact = _run(
            tmp_path, buildings=0.38, contact=0.5, vegetation_regions=regions
        )
        no_contact = _run(
            tmp_path, buildings=0.38, contact=0.0, vegetation_regions=regions
        )

        # ASSERT
        _assert_budgets_close(default_contact)
        assert (default_contact["LIn_Wall_1"] > 0.0).all()
        assert (default_contact["KNet_Wall_1"] > 0.0).all()
        pd.testing.assert_frame_equal(default_contact, no_contact)


def test_buried_walls_exchange_no_radiation(tmp_path):
    """Buildings that fill a layer leave no exposed wall in it."""
    # ARRANGE / ACT
    out = _run(tmp_path, buildings=1.0, contact=0.5)

    # ASSERT
    _assert_budgets_close(out)
    np.testing.assert_array_equal(out[["LNet_Wall_1", "KNet_Wall_1"]], 0.0)
    assert (out["LNet_Wall_2"] < 0.0).all()
