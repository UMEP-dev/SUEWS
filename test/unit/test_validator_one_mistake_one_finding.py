"""One wrong value in a configuration is one finding (gh#3378).

Pydantic lists an error for every form that a field accepts, and a rule may refuse the
same value as the model check. The user made one mistake, so the report holds one error,
which speaks of the form that the user wrote.
"""

from __future__ import annotations

from edited_sample import sample_with
import pytest
import yaml

from supy.data_model import SUEWSConfig
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

PHYSICS = "model.physics"
SITE = "sites[0].properties"
GRASS = f"{SITE}.land_cover.grass"
HEIGHT = f"{SITE}.land_cover.bldgs.bldgh"


@pytest.mark.parametrize(
    ("path", "value", "code"),
    [
        # Each form of the field complained.
        pytest.param(HEIGHT, "x", "value.wrong_type", id="text for a number"),
        pytest.param("model.control.forcing.file", 5, "value.wrong_type", id="file"),
        pytest.param(f"{GRASS}.emis", {"ref": {"desc": "x"}}, "field.needed_by_scheme", id="only a ref"),
        # A rule and the model check refused the same value under two codes.
        pytest.param(f"{GRASS}.lai.lai_max", -1, "value.out_of_range", id="leaf area"),
        pytest.param(
            f"{SITE}.anthropogenic_emissions.startdls", "86.0", "value.wrong_type", id="day"
        ),
        pytest.param(f"{SITE}.lat", "x", "value.wrong_type", id="latitude"),
        pytest.param(f"{SITE}.land_cover.water.thermal_layers", 5, "value.wrong_type", id="layers"),
        pytest.param(
            f"{PHYSICS}.net_radiation",
            {"narp": {"ldown": "maybe"}},
            "scheme.unknown_name",
            id="option of a scheme",
        ),
        # Another check could not read the value and drew a wrong conclusion.
        pytest.param(f"{PHYSICS}.stability", None, "field.missing", id="no stability"),
        pytest.param(f"{PHYSICS}.stebbs", 3, "value.wrong_type", id="block"),
    ],
)
def test_one_wrong_value_is_one_error(path, value, code):
    report = validate_config(sample_with({path: value}), forcing="off")
    assert [(issue.yaml_path, issue.code) for issue in report.errors] == [(path, code)]


def test_a_misspelt_value_is_named_once():
    (issue,) = validate_config(sample_with({HEIGHT: {"valu": 3}}), forcing="off").errors
    assert (issue.yaml_path, issue.code) == (f"{HEIGHT}.valu", "field.unknown")
    assert "did you mean 'value'?" in issue.message


def test_an_empty_value_with_a_wrong_reference_is_two_mistakes():
    path = f"{SITE}.timezone"
    changes = {path: {"value": None, "ref": 5}}
    report = validate_config(sample_with(changes), forcing="off")
    assert [(issue.yaml_path, issue.code) for issue in report.errors] == [
        (path, "field.missing"),
        (f"{path}.ref", "value.wrong_type"),
    ]


def test_a_list_for_an_option_is_told_to_be_a_name():
    changes = {f"{PHYSICS}.stability": [1]}
    (issue,) = validate_config(sample_with(changes), forcing="off").errors
    assert "needs the name of an option, got [1]" in issue.message


def test_a_time_zone_with_a_wrong_reference_is_not_called_missing():
    path = f"{SITE}.timezone"
    report = validate_config(sample_with({path: {"value": 0, "ref": 5}}), forcing="off")
    assert [issue.yaml_path for issue in report.errors] == [f"{path}.ref"]
    assert "missing" not in report.errors[0].message


def test_a_wrong_number_in_a_wrapper_is_named_once():
    path = f"{SITE}.land_cover.bldgs.faibldg"
    report = validate_config(sample_with({path: {"value": "x"}}), forcing="off")
    assert [issue.yaml_path for issue in report.errors] == [path]


@pytest.mark.parametrize(
    ("value", "form"), [("x", "float"), ({"value": "x"}, "RefValue[float].value")]
)
def test_the_loader_names_the_form_that_was_written(value, form, tmp_path):
    source = tmp_path / "config.yml"
    source.write_text(yaml.safe_dump(sample_with({HEIGHT: value})), encoding="utf-8")
    with pytest.raises(ValueError, match="1 validation error for SUEWSConfig") as refusal:
        SUEWSConfig.from_yaml(source)
    text = str(refusal.value)
    assert text.count("Input should be") == 1
    assert f"bldgh.{form}\n" in text


def test_two_wrong_values_stay_two_errors():
    other = f"{GRASS}.alb"
    report = validate_config(sample_with({HEIGHT: "x", other: "y"}), forcing="off")
    assert {issue.yaml_path for issue in report.errors} == {HEIGHT, other}


@pytest.mark.parametrize(
    ("name", "value", "path", "code"),
    [
        ("ohm", {"include_qf": "maybe"}, ".ohm.include_qf", "scheme.unknown_name"),
        ("ohm", {"include_qf": None}, ".ohm.include_qf", "field.needed_by_scheme"),
        ("ohm", {"include": True}, "", "scheme.unknown_name"),
        ("estm", None, "", "field.needed_by_scheme"),
    ],
)
def test_a_wrong_scheme_block_is_named_where_it_is_wrong(name, value, path, code):
    """No warning calls the name of a scheme unknown beside the error (gh#3379)."""
    storage = f"{PHYSICS}.storage_heat"
    known = {issue.yaml_path for issue in validate_config(sample_with({}), forcing="off").issues}
    edits = {storage: {name: value}}
    report = validate_config(sample_with(edits), forcing="off")
    assert [(issue.yaml_path, issue.code) for issue in report.errors] == [(storage + path, code)]
    assert {issue.yaml_path for issue in report.issues} - known <= {storage + path}


def test_a_missing_option_is_named_as_the_file_writes_it():
    report = validate_config(sample_with({f"{PHYSICS}.snow": ...}), forcing="off")
    assert [issue.message.split(" is ")[0] for issue in report.errors] == [
        "Physics parameter 'snow'"
    ]


def test_a_site_written_as_a_list_is_called_a_list():
    report = validate_config(sample_with({"sites": [[]]}), forcing="off")
    assert [issue.message for issue in report.errors] == ["sites[0] must be a mapping, got list."]


def test_a_key_beside_a_scheme_block_is_told_where_to_go():
    value = {"ohm": {"include_qf": True}, "foo": 2}
    report = validate_config(sample_with({f"{PHYSICS}.storage_heat": value}), forcing="off")
    assert any("Move the family tag to the top level" in i.message for i in report.errors)
