"""Soil, leaf area, drainage, albedo and porosity: one judge everywhere.

The report, the loader and the engine handoff ask the same catalogue rules, so
each value below is refused by all three, with the words and place of the rule.
"""

from itertools import combinations, product
import logging

from edited_sample import sample_with
import pytest
import yaml

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.type import RefValue
from supy.data_model.validation.rules.land_cover_kernels import (
    initial_vegetation_albedo,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

COVER = "sites[0].properties.land_cover"
STATES = "sites[0].initial_states"

# path, value, rule, and a part of its message
REFUSED = {
    "no soil depth": (
        f"{COVER}.grass.soil_depth",
        0.0,
        "soil_depth_capacity",
        "properties.land_cover.grass.soil_depth",
    ),
    "a drainage coefficient that is no number": (
        f"{COVER}.paved.storage_drain_params.drain_coef_1",
        None,
        "drainage_coefficients",
        "drain_coef_1",
    ),
    "an albedo above its range": (
        f"{STATES}.grass.alb_id",
        0.9,
        "vegetation_albedo_range",
        "alb_id",
    ),
    "porosity limits in the wrong order": (
        f"{COVER}.dectr.porosity_max_deciduous",
        0.1,
        "deciduous_porosity_range",
        "pormin_dec",
    ),
}


@pytest.mark.parametrize("name", REFUSED)
def test_report_loader_and_handoff_refuse_with_the_words_of_one_rule(name):
    path, value, rule, words = REFUSED[name]
    errors = validate_config(sample_with({path: value}), mode="dev").errors
    assert [error.rule_id for error in errors] == [rule]
    assert words in errors[0].message

    with pytest.raises(ValueError) as refused:
        SUEWSConfig.from_dict(sample_with({path: value}))
    assert errors[0].message in str(refused.value)

    config = SUEWSConfig.from_dict(sample_with({}))
    config.validate_for_engine()
    *way, field = path.replace("sites[0].", "").split(".")
    owner = config.sites[0]
    for step in way:
        owner = getattr(owner, step)
    vars(owner)[field] = value
    with pytest.raises(ValueError) as refused:
        config.validate_for_engine()
    assert errors[0].message in str(refused.value)


def test_the_values_of_all_surfaces_and_rules_are_named_in_one_attempt():
    edits = {path: value for path, value, *_ in REFUSED.values()}
    with pytest.raises(ValueError) as refused:
        SUEWSConfig.from_dict(sample_with(edits))
    for _, _, _, words in REFUSED.values():
        assert words in str(refused.value)


def test_a_drainage_block_may_be_filled_in_after_loading():
    config = SUEWSConfig.from_dict(
        sample_with({f"{COVER}.paved.storage_drain_params": ...})
    )
    config.validate_for_engine(require_drainage=False)
    with pytest.raises(ValueError, match=r"paved.*storage_drain_params"):
        config.validate_for_engine()


def test_a_text_set_in_python_is_no_soil_depth():
    config = SUEWSConfig.from_dict(sample_with({}))
    vars(config.sites[0].properties.land_cover.grass)["soil_depth"] = RefValue("x")
    with pytest.raises(ValueError, match=r"grass\.soil_depth must be a number"):
        config.validate_for_engine()


def test_a_computed_albedo_never_leaves_its_range():
    """1.0 - (1.0 - 0.46) is a little below 0.46, so grass with these limits did not load."""
    limits = combinations([value / 100 for value in range(101)], 2)
    for (low, high), lai, name in product(limits, (0.0, 5.0), ("evetr", "grass")):
        albedo = initial_vegetation_albedo(
            surface=name, lai_id=lai, lai_min=0, lai_max=5, alb_min=low, alb_max=high
        )
        assert low <= albedo <= high


@pytest.mark.parametrize("name", ["evetr", "dectr", "grass"])
def test_no_albedo_is_derived_from_a_leaf_area_that_is_no_number(name):
    """The limits of ``lai_id`` refuse it first (#3342)."""
    edits = {f"{STATES}.{name}.alb_id": ..., f"{STATES}.{name}.lai_id": float("nan")}
    with pytest.raises(ValueError, match=rf"{name}\.lai_id[^$]*got nan"):
        SUEWSConfig.from_dict(sample_with(edits))


def test_an_albedo_that_may_leave_its_range_is_kept_and_logged(caplog):
    edits = {f"{STATES}.grass.alb_id": 0.9, "strict_initial_state_bounds": False}
    with caplog.at_level(logging.WARNING, logger="SuPy"):
        config = SUEWSConfig.from_dict(sample_with(edits))
    assert getattr(config.sites[0].initial_states.grass.alb_id, "value", 0.9) == 0.9
    assert caplog.text.count("alb_id (0.9) must be in range") == 1


def test_the_handoff_names_a_soil_depth_once():
    """The rules on observed soil moisture look at the soil depth as well."""
    config = SUEWSConfig.from_dict(sample_with({}))
    del vars(config.sites[0].properties.land_cover.grass)["soil_depth"]
    with pytest.raises(ValueError) as refused:
        config.validate_for_engine()
    assert str(refused.value).count("grass.soil_depth was removed") == 1


def test_the_annotated_file_shows_leaf_area_limits_in_the_wrong_order(tmp_path):
    lai = f"{COVER}.grass.lai"
    edits = {f"{lai}.lai_min": 7.0, f"{lai}.base_temperature": 900.0}
    source = tmp_path / "site.yml"
    source.write_text(yaml.safe_dump(sample_with(edits)), encoding="utf-8")
    config = SUEWSConfig.from_yaml(str(source))
    text = open(config.generate_annotated_yaml(str(source)), encoding="utf-8").read()
    assert "grass: lai_min (7.0) must be <= lai_max" in text
    assert "grass: base_temperature (900.0) must be <= gddfull" in text
