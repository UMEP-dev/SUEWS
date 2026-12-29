"""Rules of the catalogue whose answer comes from the dependency graph.

``test_validator_rule_limits.py`` holds the numbers that each of them allows, and
``test_expectations.py`` how the graph judges a relation. Here: what becomes of
that as a finding of the rule, in a report, on loading and on a loaded model.
"""

from edited_sample import sample_with
import numpy as np
import pytest

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.expectations import only_check
from supy.data_model.validation.read_conditions import compile_activation_graph

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties."
COVER = SITE + "land_cover."
MINIMUM = COVER + "dectr.porosity_min_deciduous"
MAXIMUM = COVER + "dectr.porosity_max_deciduous"
NO_TREES = {COVER + "dectr.sfr": 0.0, COVER + "paved.sfr": 0.45}
FIXED = {"model.physics.roughness_length_momentum": "fixed"}
SNOW = {"model.physics.snow": "enabled"}
RULES = (
    "roughness_length_order",
    "vegetation_lai_max_positive",
    "deciduous_porosity_range",
    "snow_parameter_order",
)


def _errors(edits):
    report = validate_config(sample_with(edits), mode="dev", forcing="off")
    return [(e.rule_id, e.code, e.yaml_path) for e in report.errors]


@pytest.mark.parametrize("rule", RULES)
def test_the_graph_of_one_rule_holds_its_relations_and_what_can_refuse_them(rule):
    whole, part = compile_activation_graph().expectations, only_check(rule).expectations
    own = {a for a, node in whole.items() if node.declared.check == rule}
    assert own
    assert own <= set(part)
    assert all(whole[address] is node for address, node in part.items())
    assert len(part) < len(whole)


@pytest.mark.parametrize(
    ("edits", "expected"),
    [
        (
            {**FIXED, SITE + "z0m_in": 9.0, SITE + "zdm_in": 8.0},
            [("roughness_length_order", "value.wrong_order", SITE + "z0m_in")],
        ),
        (
            {COVER + "grass.lai.lai_max": 0.0},
            [
                (
                    "vegetation_lai_max_positive",
                    "value.out_of_range",
                    COVER + "grass.lai.lai_max",
                )
            ],
        ),
        (
            {MINIMUM: 0.7, MAXIMUM: 0.6},
            [("deciduous_porosity_range", "value.wrong_order", MINIMUM)],
        ),
        ({**NO_TREES, MINIMUM: 0.7, MAXIMUM: 0.6}, []),
        (
            {**SNOW, SITE + "snow.snow_albedo_min": 0.9},
            [
                (
                    "snow_parameter_order",
                    "value.wrong_order",
                    SITE + "snow.snow_albedo_min",
                )
            ],
        ),
        # One fault, one finding: not from the check of the field as well.
        (
            {**SNOW, SITE + "snow.snow_albedo_min": float("nan")},
            [
                (
                    "snow_parameter_order",
                    "value.not_finite",
                    SITE + "snow.snow_albedo_min",
                )
            ],
        ),
        ({SITE + "snow.snow_albedo_min": 0.9}, []),
    ],
)
def test_a_report_names_the_field_once(edits, expected):
    assert _errors(edits) == expected


def test_a_finding_says_what_to_do():
    edits = {COVER + "grass.lai.lai_max": 0.0}
    (error,) = validate_config(sample_with(edits), mode="dev", forcing="off").errors
    # Loading shows the message alone, so that this one gives the advice too.
    assert error.message == (
        "KCL: grass.lai.lai_max (0.0) must be greater than 0; supply a positive "
        "lai_max within its range (in m2 m-2), or set grass.sfr to 0 if this "
        "vegetation type is absent"
    )
    assert error.suggested_value.startswith("Supply a positive lai_max")


@pytest.mark.parametrize(
    ("path", "value", "code", "words"),
    [
        # A file may hold a number in quotes; it is judged as that number.
        ("snow.narp_emissivity_snow", "1.5", "value.out_of_range", "(1.5) must be in"),
        ("snow.tau_cold_snow", "x", "value.wrong_type", "must be a number, got 'x'"),
        ("snow.tau_cold_snow", [1], "value.wrong_type", "must be a number, got a list"),
        ("snow.tau_cold_snow", None, "field.needed_by_scheme", "omit the field to"),
        (
            "snow.narp_emissivity_snow",
            {"value": 0.9, "unit": "1"},
            "value.wrong_type",
            "must be a number, or a block of 'value' and 'ref' alone",
        ),
    ],
)
def test_a_wrong_value_in_a_file_is_named_for_what_it_is(path, value, code, words):
    edits = {**SNOW, SITE + path: value}
    error = validate_config(sample_with(edits), mode="dev", forcing="off").errors[0]
    assert (error.rule_id, error.code) == ("snow_parameter_order", code)
    assert words in error.message


@pytest.mark.parametrize("path", [COVER + "grass.lai.lai_max", MINIMUM])
def test_a_unit_beside_a_number_is_reported_at_the_unit(path):
    edits = {path: {"value": 0.5, "unit": "1"}}
    assert _errors(edits) == [("pydantic_model", "field.unknown", f"{path}.unit")]


@pytest.mark.parametrize("block", ["properties", "properties.snow", None])
def test_what_is_no_block_is_left_to_the_checks_of_blocks(block):
    path = f"sites[0].{block}" if block else "sites[0]"
    report = validate_config(sample_with({**SNOW, path: 5}), mode="dev", forcing="off")
    assert report.errors
    assert not {e.rule_id for e in report.errors} & set(RULES)
    assert "validator fault" not in str([e.message for e in report.errors])


def test_a_site_that_is_no_block_does_not_hide_the_others():
    data = sample_with({MINIMUM: 0.7, MAXIMUM: 0.6})
    data["sites"].append(5)
    errors = validate_config(data, mode="dev", forcing="off").errors
    assert MINIMUM in {e.yaml_path for e in errors}


@pytest.mark.parametrize(
    ("path", "edits"),
    [
        (SITE + "z0m_in", FIXED),
        (COVER + "dectr.lai.lai_max", {}),
        (MINIMUM, {}),
        (SITE + "snow.snow_albedo_min", SNOW),
    ],
)
def test_a_field_removed_from_a_loaded_model_is_said_to_be_gone(path, edits):
    config = _edited(path, None, edits)
    *way, field = path.removeprefix("sites[0].").split(".")
    owner = config.sites[0]
    for step in way:
        owner = getattr(owner, step)
    del vars(owner)[field]
    with pytest.raises(ValueError) as refused:
        config.validate_for_engine()
    assert "validator fault" not in str(refused.value)
    assert field in str(refused.value)


def _edited(path, value, edits=None):
    config = SUEWSConfig.from_dict(sample_with(edits or {}))
    *way, field = path.removeprefix("sites[0].").split(".")
    owner = config.sites[0]
    for step in way:
        owner = getattr(owner, step)
    vars(owner)[field] = value
    return config


@pytest.mark.parametrize(
    ("path", "value", "edits", "words"),
    [
        (SITE + "z0m_in", 99.0, FIXED, "z0m_in (99.0) must be less than zdm_in"),
        (SITE + "zdm_in", "0.01", FIXED, "zdm_in ('0.01') must be a finite"),
        (COVER + "dectr.lai.lai_max", 0.0, {}, "dectr.lai.lai_max (0.0) must be"),
        (COVER + "dectr.lai.lai_max", "5", {}, "dectr.lai.lai_max must be a number"),
        (MINIMUM, 0.95, {}, "(0.95) must be in range [0.1, 0.9]"),
        (MINIMUM, np.float64(0.9), {}, "(0.9) must be less than dectr.porosity_max"),
        (SITE + "snow.snow_albedo_min", 1.5, SNOW, "(1.5) must be in range [0, 1]"),
        (SITE + "snow.snow_albedo_min", "0.3", SNOW, "must be a number, got '0.3'"),
        (SITE + "snow.tau_cold_snow", None, SNOW, "snow.tau_cold_snow needs a number"),
    ],
)
def test_a_value_set_on_a_loaded_model_is_refused_once(path, value, edits, words):
    config = _edited(path, value, edits)
    with pytest.raises(ValueError) as refused:
        config.validate_for_engine()
    assert str(refused.value).count(words) == 1


def test_a_finding_belongs_to_its_site():
    data = sample_with({MINIMUM: 0.7, MAXIMUM: 0.6})
    data["sites"].insert(0, {**sample_with({})["sites"][0], "gridiv": 7, "name": "A"})
    context = validate_config(data, mode="dev", forcing="off")
    (error,) = context.errors
    assert error.yaml_path == MINIMUM.replace("[0]", "[1]")


def test_the_rules_keep_their_place_in_the_catalogue():
    assert set(RULES) <= set(RulesRegistry.rules)
