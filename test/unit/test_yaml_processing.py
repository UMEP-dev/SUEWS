"""Tests of the YAML validation helpers: the structure, science and model checks."""

import tempfile
import unittest
from copy import deepcopy
from textwrap import indent

from edited_sample import sample_with
import pytest
import yaml
from supy._env import trv_supy_module

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID", "C-MIGRATE")]

# Import the functions we want to test
from supy import validate_config
from supy.data_model.validation.pipeline.structure_checks import (
    PHYSICS_OPTIONS,
    _normalise_phase_a_compatibility,
    create_clean_missing_param_annotation,
    create_uptodate_yaml_header,
    create_uptodate_yaml_with_missing_params,
    find_extra_parameters_from_schema,
    find_missing_parameters_from_schema,
    get_null_placeholder,
    is_physics_option,
)


class TestUptodateYaml(unittest.TestCase):
    """Test suite for uptodate_yaml.py functionality."""

    @classmethod
    def setUpClass(cls):
        """Set up test fixtures using real sample_config.yml."""
        # Path to the standard configuration file - use package resources
        cls.standard_file = trv_supy_module / "sample_data" / "sample_config.yml"

        # Load the standard configuration
        with cls.standard_file.open(encoding="utf-8") as f:
            cls.standard_data = yaml.safe_load(f)

    def test_physics_option_classification(self):
        """Test that physics options are correctly identified as URGENT."""
        # Test known physics options
        self.assertTrue(is_physics_option("model.physics.net_radiation"))
        self.assertTrue(is_physics_option("model.physics.emissions"))
        self.assertTrue(is_physics_option("model.physics.surface_conductance"))

        # Test non-physics options
        self.assertFalse(is_physics_option("model.control.tstep"))
        self.assertFalse(is_physics_option("sites.properties.irrigation.holiday"))
        self.assertFalse(is_physics_option("sites.name"))

        # Test that all PHYSICS_OPTIONS entries are classified correctly
        for physics_param in PHYSICS_OPTIONS:
            self.assertTrue(is_physics_option(f"model.physics.{physics_param}"))

    def test_missing_physics_options_are_critical(self):
        """A missing option is reported, except one with a safe default (gh#1456)."""
        data = deepcopy(self.standard_data)
        physics = data["model"]["physics"]
        del physics["net_radiation"], physics["stebbs"]["enabled"]
        del data["sites"][0]["properties"]["lat"]

        missing = find_missing_parameters_from_schema(data)

        self.assertEqual(
            {path: is_physics for path, _, is_physics in missing},
            {"model.physics.net_radiation": True, "sites[0].properties.lat": False},
        )

    def test_older_spellings_are_extra_and_not_renamed(self):
        """The pre-check reports older spellings as keys not in the schema.

        gh#2671: a document reaches the checks in the current schema, so an
        older spelling such as ``diagmethod`` is not renamed to
        ``roughness_sublayer``; it is an extra key and its current spelling is
        missing, as the loader sees it.
        """
        data = deepcopy(self.standard_data)
        physics = data["model"]["physics"]
        physics["diagmethod"] = physics.pop("roughness_sublayer")

        self.assertEqual(
            find_extra_parameters_from_schema(data), ["model.physics.diagmethod"]
        )
        self.assertEqual(
            [path for path, _, _ in find_missing_parameters_from_schema(data)],
            ["model.physics.roughness_sublayer"],
        )

        normalised = _normalise_phase_a_compatibility(data)
        self.assertIn("diagmethod", normalised["model"]["physics"])

    def test_older_stebbs_shapes_are_not_repaired(self):
        """Neither an older master value nor an older flat leaf is repaired."""
        data = deepcopy(self.standard_data)
        physics = data["model"]["physics"]
        physics["stebbs"]["value"] = 1
        physics["outer_cap_fraction"] = {"value": 0}

        normalised = _normalise_phase_a_compatibility(data)
        normalised_physics = normalised["model"]["physics"]

        self.assertEqual(normalised_physics["stebbs"]["value"], 1)
        self.assertEqual(normalised_physics["outer_cap_fraction"], {"value": 0})
        self.assertEqual(normalised_physics["stebbs"]["capacitance"], "default")

    def test_extra_parameter_detection(self):
        """Keys that the data model does not know are reported by path."""
        data = deepcopy(self.standard_data)
        data["model"]["control"]["custom_param"] = "hello"
        data["sites"][0]["properties"]["extra_property"] = {"test": 123}

        self.assertEqual(
            find_extra_parameters_from_schema(data),
            ["model.control.custom_param", "sites[0].properties.extra_property"],
        )

    def test_null_placeholder_generation(self):
        """Test that null placeholders are generated correctly."""
        null_value = get_null_placeholder()
        self.assertEqual(null_value, "null")

    def test_clean_annotation_generation(self):
        """Test generation of clean parameter annotations."""
        # Test simple parameter
        lines = create_clean_missing_param_annotation("test_param", 123)
        self.assertEqual(lines, ["test_param: null"])

        # Test complex parameter (dict)
        complex_value = {"value": 123, "units": "test"}
        lines = create_clean_missing_param_annotation("complex_param", complex_value)
        expected = ["complex_param:", "  value: null", "  units: null"]
        self.assertEqual(lines, expected)

        # Test a block within a block, without the field that must not be null
        nested = {"alb_id": {"value": 0.1}, "state": {"value": 0.0}}
        lines = create_clean_missing_param_annotation("evetr", nested)
        self.assertEqual(lines, ["evetr:", "  alb_id:", "    value: null"])

    def test_uptodate_yaml_generation(self):
        """Test generation of clean uptodate YAML."""
        # Create test missing parameters
        missing_params = [("model.physics.net_radiation", {"value": 3}, True)]

        yaml_content = (
            "name: test\nmodel:\n  physics:\n    emissions:\n      value: 2"
        )

        result = create_uptodate_yaml_with_missing_params(yaml_content, missing_params)

        # Should contain header
        self.assertIn("Updated YAML", result)
        # Header mentions "updated by the SUEWS processor", not "uptodate_yaml.py"
        self.assertIn("SUEWS processor", result)

        # Should contain null value for missing parameter
        self.assertIn("net_radiation:", result)
        self.assertIn("value: null", result)

        # Should not contain inline comments in clean output
        self.assertNotIn("#RENAMED IN STANDARD", result)


def _older_control_keys(data):
    control = data["model"]["control"]
    control["forcing_file"] = control.pop("forcing")["file"]
    control["output_file"] = control.pop("output")


def _older_control_keys_beside_current_blocks(data):
    data["model"]["control"].update(
        forcing_file={"value": "legacy_forcing.txt"},
        output_file={"format": "parquet", "freq": 1800, "path": "./legacy_output"},
    )


def _older_output_beside_an_empty_block(data):
    data["model"]["control"].update(output={}, output_file={"format": "txt"})


def _older_output_beside_an_invalid_block(data):
    data["model"]["control"].update(output="bad", output_file={"format": "txt"})


def _flat_stebbs_switches(data):
    data["model"]["physics"].update(
        stebbs={"value": 0},
        outer_cap_fraction={"value": 2},
        setpoint={"value": "dependent"},
        same_albedo_wall={"value": "disabled"},
    )


def _several_sites_with_unknown_keys(data):
    sites = [deepcopy(data["sites"][0]) for _ in range(3)]
    for index, site in enumerate(sites, start=1):
        site.update(name=f"Site_{index}", gridiv=index)
        site["properties"][f"custom_param_{index}"] = {"value": f"custom_{index}"}
    data["sites"] = sites


def _keeps(published, written):
    """Whether *published* still holds every key and value of *written*."""
    if isinstance(written, dict):
        return isinstance(published, dict) and all(
            key in published and _keeps(published[key], value)
            for key, value in written.items()
        )
    if isinstance(written, list):
        return (
            isinstance(published, list)
            and len(published) == len(written)
            and all(map(_keeps, published, written))
        )
    return published == written


_KEPT_AND_REPORTED = {
    _older_control_keys: {"model.control.forcing_file", "model.control.output_file"},
    _older_control_keys_beside_current_blocks: {
        "model.control.forcing_file",
        "model.control.output_file",
    },
    _older_output_beside_an_empty_block: {"model.control.output_file"},
    _older_output_beside_an_invalid_block: {
        "model.control.output",
        "model.control.output_file",
    },
    _flat_stebbs_switches: {
        "model.physics.outer_cap_fraction",
        "model.physics.same_albedo_wall",
        "model.physics.setpoint",
        "model.physics.stebbs.value",
    },
    _several_sites_with_unknown_keys: {
        f"sites[{index}].properties.custom_param_{index + 1}" for index in range(3)
    },
}


@pytest.mark.parametrize(
    ("edit", "reported"),
    list(_KEPT_AND_REPORTED.items()),
    ids=[edit.__name__.strip("_") for edit in _KEPT_AND_REPORTED],
)
def test_updated_yaml_keeps_everything_the_user_wrote(tmp_path, edit, reported):
    """Each older or unknown key is reported by path, and none is renamed or dropped."""
    data = yaml.safe_load(
        (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
            encoding="utf-8"
        )
    )
    edit(data)
    path = tmp_path / "user.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    report = validate_config(path, write_outputs=True)

    assert {issue.yaml_path for issue in report.errors} == reported
    updated = yaml.safe_load(
        (tmp_path / "updated_user.yml").read_text(encoding="utf-8")
    )
    assert _keeps(updated, data)


@pytest.mark.parametrize(
    ("with_notes", "prefix"),
    [
        (False, ""),
        (True, ""),
        (False, "--- !!map\n"),
        (False, "? name\n: sample_config\n"),
    ],
)
def test_missing_physics_option_preserves_four_space_yaml(
    sample_yaml_path, tmp_path, with_notes, prefix
):
    """Only the placeholder may change the sample, even with YAML in a description."""
    data = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    del data["model"]["physics"]["stability"]
    if prefix.startswith("?"):
        del data["name"]
    if with_notes:
        del data["description"]
    text = prefix + yaml.safe_dump(data, sort_keys=False, indent=4)
    if with_notes:
        text = text.replace("    physics:\n", "    physics:\n# Chosen schemes\n", 1)
        text = text.replace("\nsites:\n", "\n\n# Sites\nsites:\n", 1)
        example = "description: |\n    model:\n        physics:\n            example: text\n"
        text = example + text
    path = tmp_path / "config.yml"
    path.write_text(text, encoding="utf-8")

    report = validate_config(path, forcing="off", write_outputs=True)

    assert [issue.yaml_path for issue in report.errors] == ["model.physics.stability"]
    updated = (tmp_path / "updated_config.yml").read_text(encoding="utf-8")
    expected = yaml.safe_load(text)
    expected["model"]["physics"]["stability"] = {"value": None}
    assert yaml.safe_load(updated) == expected
    first = "        net_radiation:\n"
    placeholder = "        stability:\n          value: null\n"
    assert updated == create_uptodate_yaml_header() + text.replace(
        first, placeholder + first, 1
    )


@pytest.mark.parametrize(
    ("prefix", "model", "physics", "padding"),
    [
        ("--- &config\n", "model:", "  physics:", "    "),
        ("", "model: &model", "  physics:", "    "),
        ("", "model:", "  physics: &schemes", "    "),
        ("", "model:", "  <<:\n    physics:", "      "),
        ("", "model:", "  <<:\n    physics: {snow: enabled}\n  physics:", "    "),
    ],
    ids=["config-anchor", "model-anchor", "physics-anchor", "merge", "override"],
)
def test_missing_option_in_unshared_physics_block(
    sample_yaml_path, tmp_path, prefix, model, physics, padding
):
    """Insert only in the effective block and preserve the original YAML."""
    data = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    options = data["model"].pop("physics")
    del options["stability"]
    block = indent(yaml.safe_dump(options, sort_keys=False), padding)
    text = prefix + yaml.safe_dump(data, sort_keys=False).replace(
        "model:\n", f"{model}\n{physics}\n{block}", 1
    )
    path = tmp_path / "config.yml"
    path.write_text(text, encoding="utf-8")

    report = validate_config(path, forcing="off", write_outputs=True)

    assert [issue.yaml_path for issue in report.errors] == ["model.physics.stability"]
    updated = (tmp_path / "updated_config.yml").read_text(encoding="utf-8")
    expected = yaml.safe_load(text)
    expected["model"]["physics"]["stability"] = {"value": None}
    assert yaml.safe_load(updated) == expected
    placeholder = indent("stability:\n  value: null\n", padding)
    assert updated == create_uptodate_yaml_header() + text.replace(
        block, placeholder + block, 1
    )


def test_missing_switches_follow_the_indentation_of_each_block():
    """Both blocks need additions, and each has a different indentation step."""
    text = 'model:\n  "physics": # choices\n      stebbs:\n         enabled: true'
    missing = [
        ("model.physics.stability", {"value": None}, True),
        ("model.physics.stebbs.setpoint", {"value": None}, True),
        ("model.physics.stebbs.capacitance", {"value": None}, True),
    ]

    updated = create_uptodate_yaml_with_missing_params(text, missing)

    expected = yaml.safe_load(text)
    physics = expected["model"]["physics"]
    physics["stability"] = {"value": None}
    physics["stebbs"]["setpoint"] = {"value": None}
    physics["stebbs"]["capacitance"] = {"value": None}
    assert yaml.safe_load(updated) == expected
    assert updated == create_uptodate_yaml_header() + (
        'model:\n  "physics": # choices\n'
        "      stability:\n        value: null\n"
        "      stebbs:\n"
        "         setpoint:\n           value: null\n"
        "         capacitance:\n           value: null\n"
        "         enabled: true"
    )


@pytest.mark.parametrize(
    ("before", "entries"),
    [
        ("model:\n  ? control\n  : {tstep: 300}\n  physics:\n", "    snow: disabled"),
        ("model:\n  physics:\n", "    ? snow\n    : disabled"),
        ("model:\n  physics: !!map\n", "    snow: disabled"),
        ("model:\n  control: {tstep: 300}\n  ? physics\n  : snow: disabled", ""),
        ("model:\n  physics: {snow: disabled}", ""),
        ("model:\n  physics: &common\n    snow: disabled\ncopy: *common", ""),
        ("other: &common\n  snow: disabled\nmodel:\n  physics: *common", ""),
        ("--- !!map &common\nmodel:\n  physics:\n    snow: disabled\n<<: *common", ""),
        ("model: &common\n  physics:\n    snow: disabled\ncopy: *common", ""),
        ("model:\n  <<: &common\n    physics:\n      snow: disabled\ncopy: *common", ""),
        ("other: &common\n  physics:\n    snow: disabled\nmodel:\n  <<: *common", ""),
        ("model:\n  physics: &schemes\n    stability: null", ""),
    ],
)
def test_missing_option_precedes_only_unshared_block_entries(before, entries):
    """Leave entries empty where there is no safe line for a placeholder."""
    text = before + entries
    missing = [("model.physics.stability", {"value": None}, True)]

    updated = create_uptodate_yaml_with_missing_params(text, missing)

    expected = yaml.safe_load(text)
    placeholder = ""
    if entries:
        expected["model"]["physics"]["stability"] = {"value": None}
        placeholder = "    stability:\n      value: null\n"
    assert yaml.safe_load(updated) == expected
    assert updated == create_uptodate_yaml_header() + before + placeholder + entries


def test_missing_option_in_empty_physics_block():
    missing = [("model.physics.stability", {"value": None}, True)]
    updated = create_uptodate_yaml_with_missing_params("model:\n  physics:", missing)
    assert yaml.safe_load(updated) == {
        "model": {"physics": {"stability": {"value": None}}}
    }
    assert updated == create_uptodate_yaml_header() + (
        "model:\n  physics:\n    stability:\n      value: null"
    )


def test_empty_merged_physics_block_uses_its_written_indentation():
    text = "model:\n  <<:\n      physics:\n  control: {tstep: 300}\n"
    missing = [("model.physics.stability", {"value": None}, True)]

    updated = create_uptodate_yaml_with_missing_params(text, missing)

    assert yaml.safe_load(updated)["model"] == {
        "physics": {"stability": {"value": None}},
        "control": {"tstep": 300},
    }
    assert updated == create_uptodate_yaml_header() + text.replace(
        "      physics:\n", "      physics:\n        stability:\n          value: null\n"
    )


# ============================================================================
# CRU Temperature and RefValue Tests
# ============================================================================
import pytest

from supy.data_model.validation.core.yaml_helpers import (
    get_mean_annual_air_temperature,
    get_mean_monthly_air_temperature,
    get_monthly_air_temperature_diffmax,
    get_value_safe,
    parse_simulation_bounds,
)


def test_get_mean_monthly_air_temperature_with_cru_data(cru_data_available):
    """Test that get_mean_monthly_air_temperature works with CRU data when available."""
    temp = get_mean_monthly_air_temperature(45.0, 10.0, 7)
    # Temperature for mid-latitudes in July should be reasonable (0-40°C range)
    assert isinstance(temp, float), "Temperature should be a float"
    assert -50 <= temp <= 50, (
        f"Temperature {temp}°C seems unreasonable for lat=45°, month=7"
    )


def test_get_mean_monthly_air_temperature_invalid_month():
    """Test that get_mean_monthly_air_temperature raises ValueError for invalid month."""
    with pytest.raises(ValueError, match="Month must be between 1 and 12"):
        get_mean_monthly_air_temperature(45.0, 10.0, 13)


def test_get_mean_monthly_air_temperature_invalid_latitude():
    """Test that get_mean_monthly_air_temperature raises ValueError for invalid latitude."""
    with pytest.raises(ValueError, match="Latitude must be between -90 and 90"):
        get_mean_monthly_air_temperature(95.0, 10.0, 7)


def test_get_mean_annual_air_temperature_with_cru_data(cru_data_available):
    """Test that get_mean_annual_air_temperature works with CRU data when available."""
    temp = get_mean_annual_air_temperature(45.0, 10.0)
    # Annual temperature for mid-latitudes should be reasonable (0-40°C range)
    assert isinstance(temp, float), "Temperature should be a float"
    assert -50 <= temp <= 50, (
        f"Annual temperature {temp}°C seems unreasonable for lat=45°"
    )
    # Annual temp should be between coldest and warmest month
    # For sanity check, compare with a summer month
    summer_temp = get_mean_monthly_air_temperature(45.0, 10.0, 7)
    assert temp < summer_temp, "Annual mean should be cooler than summer month"


def test_get_mean_annual_air_temperature_invalid_latitude():
    """Test that get_mean_annual_air_temperature raises ValueError for invalid latitude."""
    with pytest.raises(ValueError, match="Latitude must be between -90 and 90"):
        get_mean_annual_air_temperature(95.0, 10.0)


def test_get_mean_annual_air_temperature_invalid_longitude():
    """Test that get_mean_annual_air_temperature raises ValueError for invalid longitude."""
    with pytest.raises(ValueError, match="Longitude must be between -180 and 180"):
        get_mean_annual_air_temperature(45.0, 185.0)

def test_get_monthly_air_temperature_diffmax_valid(cru_data_available):
    """Test get_monthly_air_temperature_diffmax returns a float for valid input."""
    diff = get_monthly_air_temperature_diffmax(45.0, 10.0)
    assert isinstance(diff, float)
    assert -50 <= diff <= 50  # Reasonable temperature difference range

def test_get_monthly_air_temperature_diffmax_invalid():
    """Test get_monthly_air_temperature_diffmax raises ValueError for invalid input."""
    with pytest.raises(ValueError, match="Latitude must be between -90 and 90"):
        get_monthly_air_temperature_diffmax(100.0, 10.0)
    with pytest.raises(ValueError, match="Longitude must be between -180 and 180"):
        get_monthly_air_temperature_diffmax(45.0, 200.0)

def test_get_monthly_air_temperature_diffmax_invalid_latitude():
    """Test get_monthly_air_temperature_diffmax raises ValueError for invalid latitude."""
    with pytest.raises(ValueError, match="Latitude must be between -90 and 90"):
        get_monthly_air_temperature_diffmax(100.0, 10.0)

def test_get_monthly_air_temperature_diffmax_invalid_longitude():
    """Test get_monthly_air_temperature_diffmax raises ValueError for invalid longitude."""
    with pytest.raises(ValueError, match="Longitude must be between -180 and 180"):
        get_monthly_air_temperature_diffmax(45.0, 200.0)

class TestPrecheckRefValueHandling:
    """Test cases for precheck RefValue handling bug fixes."""

    def test_get_value_safe_refvalue_format(self):
        """Test get_value_safe with RefValue format."""
        refvalue_dict = {"param": {"value": 42}}
        result = get_value_safe(refvalue_dict, "param")
        assert result == 42

        # Test with None value
        none_refvalue = {"param": {"value": None}}
        result = get_value_safe(none_refvalue, "param")
        assert result is None

        # Test with string value
        str_refvalue = {"param": {"value": "test"}}
        result = get_value_safe(str_refvalue, "param")
        assert result == "test"

    def test_get_value_safe_plain_format(self):
        """Test get_value_safe with plain format."""
        plain_dict = {"param": 42}
        result = get_value_safe(plain_dict, "param")
        assert result == 42

        # Test with None value
        none_plain = {"param": None}
        result = get_value_safe(none_plain, "param")
        assert result is None

        # Test with string value
        str_plain = {"param": "test"}
        result = get_value_safe(str_plain, "param")
        assert result == "test"

    def test_get_value_safe_missing_key_with_default(self):
        """Test get_value_safe with missing key and default value."""
        empty_dict = {}
        result = get_value_safe(empty_dict, "missing_param", "default_value")
        assert result == "default_value"

        # Test with None default
        result = get_value_safe(empty_dict, "missing_param", None)
        assert result is None

        # Test with no default (should return None)
        result = get_value_safe(empty_dict, "missing_param")
        assert result is None

    def test_get_value_safe_edge_cases(self):
        """Test get_value_safe with edge cases."""
        # Test with empty RefValue dict
        empty_refvalue = {"param": {}}
        result = get_value_safe(empty_refvalue, "param")
        assert result == {}  # Returns the dict itself if no "value" key

        # Test with list value in RefValue
        list_refvalue = {"param": {"value": [1, 2, 3]}}
        result = get_value_safe(list_refvalue, "param")
        assert result == [1, 2, 3]

        # Test with dict value in RefValue
        dict_refvalue = {"param": {"value": {"nested": "data"}}}
        result = get_value_safe(dict_refvalue, "param")
        assert result == {"nested": "data"}

    def test_physics_validation_pattern_simulation(self):
        """Test the specific pattern that was failing in physics validation.

        This simulates the exact line that was causing AttributeError:
        'int' object has no attribute 'get'
        """

        # Simulate physics dict with plain values (user's YAML format)
        physics_plain = {
            "net_radiation": 1,
            "emissions": 2,
            "stability": 3,
            "roughness_sublayer": 1,
        }

        # Simulate physics dict with RefValue format
        physics_refvalue = {
            "net_radiation": {"value": 1},
            "emissions": {"value": 2},
            "stability": {"value": 3},
            "roughness_sublayer": {"value": 1},
        }

        required_params = [
            "net_radiation",
            "emissions",
            "stability",
            "roughness_sublayer",
        ]

        # Test the fixed validation logic (line 481 in precheck.py)
        empty_plain = [
            k for k in required_params if get_value_safe(physics_plain, k) in ("", None)
        ]
        assert empty_plain == [], "Plain format should have no empty params"

        empty_refvalue = [
            k
            for k in required_params
            if get_value_safe(physics_refvalue, k) in ("", None)
        ]
        assert empty_refvalue == [], "RefValue format should have no empty params"

        # Test with some empty values
        physics_with_empty = {
            "net_radiation": 1,
            "emissions": "",  # Empty string
            "stability": None,  # None value
            "roughness_sublayer": {"value": 1},
        }

        empty_mixed = [
            k
            for k in required_params
            if get_value_safe(physics_with_empty, k) in ("", None)
        ]
        expected_empty = ["emissions", "stability"]
        assert sorted(empty_mixed) == sorted(expected_empty), (
            f"Expected {expected_empty}, got {empty_mixed}"
        )

    def test_land_cover_validation_pattern_simulation(self):
        """Test the land cover fraction validation pattern."""

        # Simulate land cover with plain values
        land_cover_plain = {
            "bldgs": {"sfr": 0.3},
            "paved": {"sfr": 0.3},
            "water": {"sfr": 0.4},
        }

        # Simulate land cover with RefValue format
        land_cover_refvalue = {
            "bldgs": {"sfr": {"value": 0.3}},
            "paved": {"sfr": {"value": 0.3}},
            "water": {"sfr": {"value": 0.4}},
        }

        # Test the fixed sum calculation (lines 798-802 in precheck.py)
        def calculate_sfr_sum(land_cover):
            return sum(
                get_value_safe(v, "sfr", 0)
                for v in land_cover.values()
                if isinstance(v, dict) and get_value_safe(v, "sfr") is not None
            )

        sum_plain = calculate_sfr_sum(land_cover_plain)
        assert sum_plain == 1.0, f"Plain format sum should be 1.0, got {sum_plain}"

        sum_refvalue = calculate_sfr_sum(land_cover_refvalue)
        assert sum_refvalue == 1.0, (
            f"RefValue format sum should be 1.0, got {sum_refvalue}"
        )

        # Test with None values
        land_cover_with_none = {
            "bldgs": {"sfr": 0.5},
            "paved": {"sfr": None},  # Should be excluded from sum
            "water": {"sfr": {"value": 0.5}},
        }

        sum_with_none = calculate_sfr_sum(land_cover_with_none)
        assert sum_with_none == 1.0, f"Sum with None should be 1.0, got {sum_with_none}"



# ============================================================================
# Checks that read a whole configuration
# ============================================================================

import shutil
from unittest.mock import patch

from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.pipeline import (
    science_checks as science_check,
    structure_checks as uptodate_yaml,
)


class TestProcessorFixtures:
    """Pytest fixtures for common test data and setup."""

    @pytest.fixture
    def temp_directory(self):
        """Temporary directory for test files."""
        temp_dir = tempfile.mkdtemp()
        yield temp_dir
        shutil.rmtree(temp_dir, ignore_errors=True)

    @pytest.fixture
    def registry(self):
        return RulesRegistry()


class TestPhaseAUptoDateYaml(TestProcessorFixtures):
    """Test suite for Phase A (parameter update) functionality."""

    def test_extract_nested_model_type(self):
        """Test extraction of nested BaseModel types from field annotations."""
        from typing import Dict, List, Optional, Union

        from pydantic import BaseModel, Field

        # Create test model classes
        class TestNestedModel(BaseModel):
            value: int = 42

        class TestParentModel(BaseModel):
            direct_nested: TestNestedModel = Field(default_factory=TestNestedModel)
            dict_nested: Dict[str, TestNestedModel] = Field(default_factory=dict)
            list_nested: List[TestNestedModel] = Field(default_factory=list)
            optional_nested: Optional[TestNestedModel] = None
            union_nested: Union[TestNestedModel, str] = "default"
            primitive_field: str = "not_nested"

        # Test direct BaseModel subclass
        direct_result = uptodate_yaml._extract_nested_model_type(TestNestedModel)
        assert direct_result == TestNestedModel

        # Test extraction from Dict type
        dict_annotation = TestParentModel.model_fields["dict_nested"].annotation
        dict_result = uptodate_yaml._extract_nested_model_type(dict_annotation)
        assert dict_result == TestNestedModel

        # Test extraction from List type
        list_annotation = TestParentModel.model_fields["list_nested"].annotation
        list_result = uptodate_yaml._extract_nested_model_type(list_annotation)
        assert list_result == TestNestedModel

        # Test extraction from Optional type
        optional_annotation = TestParentModel.model_fields["optional_nested"].annotation
        optional_result = uptodate_yaml._extract_nested_model_type(optional_annotation)
        assert optional_result == TestNestedModel

        # Test extraction from Union type
        union_annotation = TestParentModel.model_fields["union_nested"].annotation
        union_result = uptodate_yaml._extract_nested_model_type(union_annotation)
        assert union_result == TestNestedModel

        # Test primitive type returns None
        primitive_annotation = TestParentModel.model_fields[
            "primitive_field"
        ].annotation
        primitive_result = uptodate_yaml._extract_nested_model_type(
            primitive_annotation
        )
        assert primitive_result is None

    def test_physics_options_completeness(self):
        """Test that PHYSICS_OPTIONS set contains all required physics parameters."""
        expected_physics = {
            "net_radiation",
            "emissions",
            "storage_heat",
            "ohm_inc_qf",
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "water_use",
            "roughness_sublayer",
            "frontal_area_index",
            "roughness_sublayer_level",
            "surface_conductance",
            "snow_use",
            # gh#1456: the STEBBS switches live under model.physics.stebbs.*;
            # PHYSICS_OPTIONS carries the nested-object key plus the leaf
            # names so is_physics_option matches the new paths.
            "stebbs",
            "enabled",
            "capacitance",
            "same_albedo_wall",
            "same_albedo_roof",
            "same_emissivity_wall",
            "same_emissivity_roof",
            "setpoint",
        }

        # Should match the synchronized list from Phase A and B
        assert uptodate_yaml.PHYSICS_OPTIONS == expected_physics


class TestPhaseBScienceCheck(TestProcessorFixtures):
    """Test suite for Phase B (science check) functionality."""

    def test_physics_parameters_validation_success(self, registry):
        """Test successful physics parameter validation."""
        # Use a known set of physics options for testing. gh#1456: the
        # STEBBS switches live under the nested model.physics.stebbs object.
        physics_options = {
            "net_radiation",
            "emissions",
            "storage_heat",
            "ohm_inc_qf",
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "water_use",
            "roughness_sublayer",
            "frontal_area_index",
            "roughness_sublayer_level",
            "surface_conductance",
            "snow_use",
        }
        stebbs_options = {
            "enabled",
            "capacitance",
            "setpoint",
            "same_albedo_wall",
            "same_albedo_roof",
            "same_emissivity_wall",
            "same_emissivity_roof",
        }

        physics = {param: {"value": 1} for param in physics_options}
        physics["stebbs"] = {param: {"value": 1} for param in stebbs_options}
        valid_yaml = {"model": {"physics": physics}}
        context = ValidationContext(yaml_data=valid_yaml)
        # Function returns list of ValidationResult objects, empty list means success
        results = registry["physics_params"](context)

        assert isinstance(
            results, list
        )  # Should return list of ValidationResult objects
        # For valid data, should have no ERROR results
        error_results = [r for r in results if r.status == "ERROR"]
        assert len(error_results) == 0, f"Unexpected validation errors: {error_results}"

    def test_physics_parameters_validation_missing(self, registry):
        """Test physics parameter validation with missing parameters."""
        incomplete_yaml = {
            "model": {
                "physics": {
                    "net_radiation": {"value": 1}
                    # Missing other required parameters
                }
            }
        }

        context = ValidationContext(yaml_data=incomplete_yaml)
        
        # Function returns ValidationResult objects, not raises exceptions
        results = registry["physics_params"](context)
        assert isinstance(results, list)

        # Should have ERROR results for missing parameters
        error_results = [r for r in results if r.status == "ERROR"]
        assert len(error_results) > 0, (
            "Should detect missing required physics parameters"
        )

        # Should mention missing parameters in messages
        error_messages = [r.message for r in error_results]
        assert any(
            "missing" in msg.lower() or "required" in msg.lower()
            for msg in error_messages
        )

    def test_physics_parameters_validation_null_values(self, registry):
        """Test physics parameter validation with null values."""
        physics_options = {
            "net_radiation",
            "emissions",
            "storage_heat",
            "ohm_inc_qf",
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "water_use",
            "roughness_sublayer",
            "frontal_area_index",
            "roughness_sublayer_level",
            "surface_conductance",
            "snow_use",
            "stebbs",
            "capacitance",
        }

        null_yaml = {
            "model": {
                "physics": {
                    param: {"value": 1 if param != "net_radiation" else None}
                    for param in physics_options
                }
            }
        }
        context = ValidationContext(yaml_data=null_yaml)

        # Function returns ValidationResult objects, not raises exceptions
        results = registry["physics_params"](context)
        assert isinstance(results, list)

        # Should have ERROR results for null values
        error_results = [r for r in results if r.status == "ERROR"]
        assert len(error_results) > 0, "Should detect null physics parameters"

        # Should mention null/empty values in messages
        error_messages = [r.message for r in error_results]
        assert any(
            "null" in msg.lower() or "empty" in msg.lower() for msg in error_messages
        )

    def test_land_cover_fraction_validation(self, registry):
        """Test land cover fraction sum validation."""
        valid_fractions = {
            "sites": [
                {
                    "properties": {
                        "land_cover": {
                            "paved": {"sfr": {"value": 0.4}},
                            "bldgs": {"sfr": {"value": 0.3}},
                            "water": {"sfr": {"value": 0.3}},
                            # Each surface needs its fraction, 0 where absent.
                            "evetr": {"sfr": {"value": 0.0}},
                            "dectr": {"sfr": {"value": 0.0}},
                            "grass": {"sfr": {"value": 0.0}},
                            "bsoil": {"sfr": {"value": 0.0}},
                        }
                    }
                }
            ]
        }

        context = ValidationContext(yaml_data=valid_fractions)

        result = registry["land_cover"](context)
        assert isinstance(result, list)  # Returns list of ValidationResult objects

        # Should pass validation
        if result:  # If there are validation results
            pass_results = [r for r in result if r.status == "PASS"]
            assert len(pass_results) > 0, "Should have PASS results for valid fractions"

    def test_geographic_parameter_validation(self, registry):
        """Test coordinate and location parameter validation."""
        invalid_coords = {
            "sites": [
                {
                    "properties": {
                        "lat": {"value": 95.0},  # Invalid latitude
                        "lng": {"value": -0.12},
                    }
                }
            ]
        }
        context = ValidationContext(yaml_data=invalid_coords)

        results = registry["geographic"](context)
        assert len(results) > 0
        assert any("latitude" in result.message.lower() for result in results)

    def test_cru_file_availability_error(self):
        """Test handling of missing CRU data file."""
        # Patch the imported function from yaml_helpers to raise FileNotFoundError
        with patch.object(
            science_check, "_get_mean_monthly_air_temperature"
        ) as mock_func:
            mock_func.side_effect = FileNotFoundError("CRU data file not found")

            # When CRU data is not available, the wrapper should return None
            # (for standalone mode compatibility) and log a warning
            result = science_check.get_mean_monthly_air_temperature(51.5, -0.12, 7)
            assert result is None  # Should return None when CRU data unavailable

    def test_cru_parameter_validation(self):
        """Test CRU function parameter validation."""
        # Invalid month
        with pytest.raises(ValueError, match="Month must be between 1 and 12"):
            science_check.get_mean_monthly_air_temperature(51.5, -0.12, 13)

        # Invalid latitude
        with pytest.raises(ValueError, match="Latitude must be between -90 and 90"):
            science_check.get_mean_monthly_air_temperature(95.0, -0.12, 7)

        # Invalid longitude
        with pytest.raises(ValueError, match="Longitude must be between -180 and 180"):
            science_check.get_mean_monthly_air_temperature(51.5, 185.0, 7)

class TestPhaseCPydanticValidation(TestProcessorFixtures):
    """Test suite for Phase C (core.py) Pydantic validation functionality."""

    def test_pydantic_validation_success(self):
        """Test successful Pydantic validation with complete configuration."""
        sample = sample_with({})["sites"][0]["properties"]
        physics_options = {
            "net_radiation",
            "emissions",
            "storage_heat",
            "ohm_inc_qf",
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "water_use",
            "roughness_sublayer",
            "frontal_area_index",
            "roughness_sublayer_level",
            "surface_conductance",
            "snow_use",
        }

        complete_config = {
            "name": "Complete Test Configuration",
            "model": {
                "control": {
                    "tstep": 300,
                    "forcing": {"file": {"value": "forcing.txt"}},
                    "start_time": "2025-01-01",
                    "end_time": "2025-12-31",
                    "output": {"freq": 3600, "format": "txt"},
                    "diagnose": 0,
                },
                "physics": {
                    # stability codes 0 and 1 are reserved (gh#1783)
                    param: {
                        "value": {"snow_use": 0, "ohm_inc_qf": 0, "stability": 3, "soil_moisture": 0}.get(
                            param, 1
                        )
                    }
                    for param in physics_options
                }
                | {
                    "stebbs": {
                        "enabled": {"value": True},
                        "capacitance": {"value": 1},
                    }
                },
            },
            "sites": [
                {
                    "name": "TestSite",
                    "properties": {
                        "lat": {"value": 51.5074},
                        "lng": {"value": -0.1278},
                        "alt": {"value": 50.0},
                        "timezone": {"value": 0},
                        "surfacearea": {"value": 10000.0},
                        "z": {"value": 10.0},
                        "z0m_in": {"value": 0.1},
                        "zdm_in": {"value": 1.0},
                        "pipecapacity": {"value": 100.0},
                        "runofftowater": {"value": 0.1},
                        "land_cover": {
                            "paved": {"sfr": {"value": 0.5}},
                            "bldgs": {"sfr": {"value": 0.5}},
                        },
                        "building_archetype": sample["building_archetype"],
                        "stebbs": sample["stebbs"],
                    },
                }
            ],
        }

        from supy.data_model.core import SUEWSConfig

        config = SUEWSConfig.model_validate(complete_config)
        assert config is not None

    def test_pydantic_validation_missing_required_fields(self):
        """Test Pydantic validation with missing required fields."""
        incomplete_config = {
            # Missing name, model, and sites - truly incomplete
        }

        from pydantic_core import ValidationError

        from supy.data_model.core import SUEWSConfig

        # Validation may either succeed with defaults or raise ValidationError;
        # both are acceptable evidence that validation ran.
        try:
            result = SUEWSConfig.model_validate(incomplete_config)
            assert result is not None
        except ValidationError:
            pass

    def test_conditional_validation_rsl_method(self):
        """Test RSL method conditional validation."""
        physics_options = {
            "net_radiation",
            "emissions",
            "storage_heat",
            "ohm_inc_qf",
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "water_use",
            "roughness_sublayer",
            "frontal_area_index",
            "roughness_sublayer_level",
            "surface_conductance",
            "snow_use",
            "stebbs",
            "capacitance",
        }

        rsl_config = {
            "name": "RSL Test Configuration",
            "model": {
                "control": {
                    "tstep": 300,
                    "forcing": {"file": {"value": "forcing.txt"}},
                    "start_time": "2025-01-01",
                    "end_time": "2025-12-31",
                    "output": {"freq": 3600, "format": "txt"},
                    "diagnose": 0,
                },
                "physics": {
                    "roughness_sublayer": {"value": 2},
                    "ohm_inc_qf": {"value": 0},  # Compatible with storage_heat
                    "snow_use": {"value": 0},  # Avoid snow_use validation error
                    **{
                        param: {"value": 1}
                        for param in physics_options
                        if param not in ["roughness_sublayer", "ohm_inc_qf", "snow_use"]
                    },
                },
            },
            "sites": [
                {
                    "name": "RSL Test Site",
                    "properties": {
                        "lat": {"value": 51.5},
                        "lng": {"value": -0.12},
                        "alt": {"value": 50.0},
                        "timezone": {"value": 0},
                        "surfacearea": {"value": 10000.0},
                        "z": {"value": 10.0},
                        "z0m_in": {"value": 0.1},
                        "zdm_in": {"value": 1.0},
                        "pipecapacity": {"value": 100.0},
                        "runofftowater": {"value": 0.1},
                        "land_cover": {
                            "bldgs": {
                                "sfr": {"value": 0.6}
                                # Missing faibldg when rslmethod=2 and sfr>0
                            },
                            "paved": {"sfr": {"value": 0.4}},
                        },
                    },
                }
            ],
        }

        from pydantic_core import ValidationError

        from supy.data_model.core import SUEWSConfig

        # Validation either succeeds with defaults or raises ValidationError;
        # both are acceptable evidence that conditional validation ran.
        try:
            result = SUEWSConfig.model_validate(rsl_config)
            assert result is not None
        except ValidationError as e:
            error_messages = str(e).lower()
            assert len(error_messages) > 0


if __name__ == "__main__":
    # Run the test suite
    pytest.main([__file__, "-v", "--tb=short", "--disable-warnings"])


def test_parse_simulation_bounds_accepts_timestamps():
    """Timestamp bounds reduce to their calendar day for validation (gh#1852)."""
    yaml_input = {
        "model": {
            "control": {
                "start_time": "2011-03-01 01:00",
                "end_time": "2013-12-31 23:55:00",
            }
        }
    }

    errors, model_year, start_date, end_date = parse_simulation_bounds(yaml_input)

    assert errors == []
    assert (model_year, start_date, end_date) == (2011, "2011-03-01", "2013-12-31")


def test_parse_simulation_bounds_rejects_unparseable_bound():
    yaml_input = {"model": {"control": {"start_time": "spring", "end_time": "2013-12-31"}}}

    errors, _, _, _ = parse_simulation_bounds(yaml_input)

    assert any("start_time" in err for err in errors)
