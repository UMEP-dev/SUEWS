"""Regression test for the modelled tree frontal area index (gh#754, gh#192).

With `FAIMethod = 1` SUEWS derives each tree class's frontal area index from its
plan fraction, treating the crowns as porous cylinders (gh#192):

    lambda_f = 2 * h_crown / (pi * r_crown) * (1 - P) * lambda_p

with crown length h_crown = 0.65 h, crown radius r_crown = 0.25 h and the
evergreen crown porosity P = 0.32 (Lai et al., 2022). The evergreen coefficient
used to be hard-coded as 1.07, which does not follow from P = 0.32 (the same
derivation gives about 1.13), so the modelled evergreen FAI disagreed with the
porosity the same routine applies to PAI.

The site here has buildings and evergreen trees only, so the deciduous
phenology does not enter and the expected FAI can be written in closed form.
"""

from conftest import load_sample_frames, run_simulation
import numpy as np
import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model import SUEWSConfig

pytestmark = [pytest.mark.physics, pytest.mark.contract("C-RESPONSE")]

# Crown geometry from Lai et al. (2022), as derived in gh#192.
POROSITY_EVERGREEN = 0.32
CROWN_HEIGHT_RATIO = 0.65
CROWN_RADIUS_RATIO = 0.25

N_STEPS = 288  # one day at the 5-min sample resolution: FAI is constant here
EVERGREEN_FRACTION = 0.15


def _evergreen_modelled_fai_config(tmp_path):
    """Sample config with modelled FAI, evergreen trees and no deciduous trees."""
    src = trv_supy_module / "sample_data" / "sample_config.yml"
    raw = yaml.safe_load(src.read_text(encoding="utf-8"))

    raw["model"]["physics"]["frontal_area_index"] = "modelled"

    land_cover = raw["sites"][0]["properties"]["land_cover"]
    # Move the deciduous fraction into grass and take the evergreen fraction from
    # paved, keeping the fractions summing to 1.
    land_cover["grass"]["sfr"]["value"] += land_cover["dectr"]["sfr"]["value"]
    land_cover["dectr"]["sfr"]["value"] = 0.0
    land_cover["paved"]["sfr"]["value"] -= EVERGREEN_FRACTION
    land_cover["evetr"]["sfr"]["value"] += EVERGREEN_FRACTION

    path = tmp_path / "config_evergreen_fai.yml"
    path.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")
    return path, raw


@pytest.fixture(scope="module")
def evergreen_fai_run(tmp_path_factory):
    tmp_path = tmp_path_factory.mktemp("evergreen_fai")
    config_path, raw = _evergreen_modelled_fai_config(tmp_path)

    df_state = SUEWSConfig.from_yaml(str(config_path)).to_df_state()
    _, df_forcing = load_sample_frames()
    df_output, _ = run_simulation(df_forcing.iloc[:N_STEPS], df_state)

    return df_output.loc[:, "RSL"], raw


@pytest.mark.core
def test_modelled_evergreen_fai_follows_crown_porosity(evergreen_fai_run):
    """Modelled FAI must use the same evergreen porosity as PAI.

    Before gh#754 the evergreen term was 1.07 * lambda_p, about 5% below the
    value the cylindrical-crown derivation gives for P = 0.32.
    """
    df_rsl, raw = evergreen_fai_run
    site = raw["sites"][0]["properties"]
    land_cover = site["land_cover"]

    sfr_bldg = land_cover["bldgs"]["sfr"]["value"]
    sfr_evetr = land_cover["evetr"]["sfr"]["value"]
    height_building = land_cover["bldgs"]["bldgh"]["value"]
    surface_area = site["surfacearea"]["value"]

    fai_building = np.sqrt(sfr_bldg / surface_area) * height_building
    fai_coef_crown = 2 * CROWN_HEIGHT_RATIO / (np.pi * CROWN_RADIUS_RATIO)
    fai_evergreen = fai_coef_crown * (1 - POROSITY_EVERGREEN) * sfr_evetr
    plan_area_index = sfr_bldg + (1 - POROSITY_EVERGREEN) * sfr_evetr

    assert df_rsl["PAI"].to_numpy() == pytest.approx(plan_area_index, rel=1e-6)
    assert df_rsl["FAI"].to_numpy() == pytest.approx(
        fai_building + fai_evergreen, rel=1e-6
    )
