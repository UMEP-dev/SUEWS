"""Regression test for the modelled tree frontal area index (gh#754, gh#192).

With `FAIMethod = 1` SUEWS derives each tree class's frontal area index from its
plan fraction, treating the crowns as porous cylinders (gh#192):

    lambda_f = 2 * h_crown / (pi * r_crown) * (1 - P) * lambda_p

with crown length h_crown = 0.65 h, crown radius r_crown = 0.25 h and the
evergreen crown porosity P = 0.32 (Lai et al., 2022). The evergreen coefficient
used to be hard-coded as 1.07, which does not follow from P = 0.32 (the same
derivation gives about 1.13), so the modelled evergreen FAI disagreed with the
porosity the same routine applies to PAI.

The deciduous term uses the same crown geometry with the deciduous porosity
carried in the phenology state. Over a one-day run with no leaf-area change that
porosity stays at its initial value, so the expected FAI and PAI can be written
in closed form; two distinct initial porosities check that the deciduous term
follows the state rather than a fixed value.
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
DECIDUOUS_FRACTION = 0.10
# Two distinct deciduous porosities inside the [0.1, 0.9] clamp of DailyState.
DECIDUOUS_POROSITIES = (0.3, 0.7)


def _tree_modelled_fai_config(tmp_path, porosity_deciduous):
    """Sample config with modelled FAI and both tree classes present."""
    src = trv_supy_module / "sample_data" / "sample_config.yml"
    raw = yaml.safe_load(src.read_text(encoding="utf-8"))

    raw["model"]["physics"]["frontal_area_index"] = "modelled"

    site = raw["sites"][0]
    land_cover = site["properties"]["land_cover"]
    # Set the tree fractions and take the difference from paved, keeping the
    # fractions summing to 1.
    added = (EVERGREEN_FRACTION - land_cover["evetr"]["sfr"]["value"]) + (
        DECIDUOUS_FRACTION - land_cover["dectr"]["sfr"]["value"]
    )
    land_cover["paved"]["sfr"]["value"] -= added
    land_cover["evetr"]["sfr"]["value"] = EVERGREEN_FRACTION
    land_cover["dectr"]["sfr"]["value"] = DECIDUOUS_FRACTION
    site["initial_states"]["dectr"]["porosity_id"]["value"] = porosity_deciduous

    path = tmp_path / "config_tree_fai.yml"
    path.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")
    return path, raw


@pytest.fixture(scope="module", params=DECIDUOUS_POROSITIES)
def tree_fai_run(request, tmp_path_factory):
    tmp_path = tmp_path_factory.mktemp("tree_fai")
    config_path, raw = _tree_modelled_fai_config(tmp_path, request.param)

    df_state = SUEWSConfig.from_yaml(str(config_path)).to_df_state()
    _, df_forcing = load_sample_frames()
    df_output, _ = run_simulation(df_forcing.iloc[:N_STEPS], df_state)

    return df_output.loc[:, "RSL"], raw, request.param


@pytest.mark.core
def test_modelled_tree_fai_follows_crown_porosity(tree_fai_run):
    """Modelled FAI must use the same crown porosities as PAI.

    Before gh#754 the evergreen term was 1.07 * lambda_p, about 5% below the
    value the cylindrical-crown derivation gives for P = 0.32, and the
    deciduous coefficient was rounded to 1.66.
    """
    df_rsl, raw, porosity_deciduous = tree_fai_run
    site = raw["sites"][0]["properties"]
    land_cover = site["land_cover"]

    sfr_bldg = land_cover["bldgs"]["sfr"]["value"]
    sfr_evetr = land_cover["evetr"]["sfr"]["value"]
    sfr_dectr = land_cover["dectr"]["sfr"]["value"]
    height_building = land_cover["bldgs"]["bldgh"]["value"]
    surface_area = site["surfacearea"]["value"]

    fai_building = np.sqrt(sfr_bldg / surface_area) * height_building
    fai_coef_crown = 2 * CROWN_HEIGHT_RATIO / (np.pi * CROWN_RADIUS_RATIO)
    fai_evergreen = fai_coef_crown * (1 - POROSITY_EVERGREEN) * sfr_evetr
    fai_deciduous = fai_coef_crown * (1 - porosity_deciduous) * sfr_dectr
    plan_area_index = (
        sfr_bldg
        + (1 - POROSITY_EVERGREEN) * sfr_evetr
        + (1 - porosity_deciduous) * sfr_dectr
    )

    assert df_rsl["PAI"].to_numpy() == pytest.approx(plan_area_index, rel=1e-6)
    assert df_rsl["FAI"].to_numpy() == pytest.approx(
        fai_building + fai_evergreen + fai_deciduous, rel=1e-6
    )
