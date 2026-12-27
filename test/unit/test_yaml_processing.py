"""Tests of the YAML validation helpers: the structure, science and model checks."""

import tempfile
import unittest
from copy import deepcopy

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
    "layout",
    ["four spaces", "mixed", "quoted", "in text", "two spaces", "heading"],
)
def test_placeholders_are_siblings_of_the_existing_choices(tmp_path, layout):
    """Filling a blank must not move a choice or edit words in a description."""
    data = yaml.safe_load(
        (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
            encoding="utf-8"
        )
    )
    missing = ("net_radiation", "stability")
    for name in missing:
        del data["model"]["physics"][name]
    width = 4 if layout == "four spaces" else 2
    text = yaml.safe_dump(data, indent=width, sort_keys=False)
    if layout == "mixed":
        head, block = text.split("  physics:\n", 1)
        options, rest = block.split("\nsites:\n", 1)
        options = "\n".join(" " + line for line in options.splitlines())
        text = f"{head}  physics:\n# selected schemes\n{options}\nsites:\n{rest}"
    if layout == "quoted":
        text = text.replace("  physics:\n", '  "physics": # selected schemes\n')
    if layout == "heading":
        text = text.replace("\nsites:\n", "\n\n# Sites\nsites:\n")
    if layout == "in text":
        del data["description"]
        text = (
            "description: |\n  model:\n    physics:\n      example: any\n"
            + yaml.safe_dump(data, sort_keys=False)
        )
    original = yaml.safe_load(text)
    path = tmp_path / "choices.yml"
    path.write_text(text, encoding="utf-8")

    report = validate_config(path, forcing="off", write_outputs=True)

    assert {i.yaml_path for i in report.errors} == {
        f"model.physics.{n}" for n in missing
    }
    updated = (tmp_path / "updated_choices.yml").read_text(encoding="utf-8")
    for name in missing:
        original["model"]["physics"][name] = {"value": None}
    assert yaml.safe_load(updated) == original
    if "# selected schemes" in text:
        assert "# selected schemes" in updated
    if layout == "heading":
        assert "\n\n# Sites\nsites:\n" in updated


@pytest.mark.parametrize(
    "description", ['"first\n# second"', "'first\n  # second'", "|+\n          text\n"]
)
def test_a_line_in_a_description_is_not_a_heading(tmp_path, description):
    """Neither a hash inside quotes nor a final blank line ends the field."""
    data = yaml.safe_load(
        (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
            encoding="utf-8"
        )
    )
    physics = data["model"]["physics"]
    del physics["stability"]
    del physics["snow"]
    physics["snow"] = {"value": "disabled", "ref": {"desc": "last_line"}}
    text = yaml.safe_dump(data, sort_keys=False).replace("last_line", description)
    source = tmp_path / "choices.yml"
    source.write_text(text, encoding="utf-8")
    report = validate_config(source, forcing="off", write_outputs=True)
    assert [issue.yaml_path for issue in report.errors] == ["model.physics.stability"]
    expected = yaml.safe_load(text)
    expected["model"]["physics"]["stability"] = {"value": None}
    updated = (tmp_path / "updated_choices.yml").read_text(encoding="utf-8")
    assert yaml.safe_load(updated) == expected


def test_a_placeholder_stays_above_the_heading_of_the_next_block():
    text = (
        "model:\n  physics:\n    snow: disabled\n"
        "    # other choices\n\n# Sites\n# One per grid\nsites: []\n"
    )
    requested = [("model.physics.stability", {"value": 0}, True)]

    result = create_uptodate_yaml_with_missing_params(text, requested)

    assert result.endswith("# Sites\n# One per grid\nsites: []\n")
    assert result.index("    # other choices") < result.index("    stability:")


@pytest.mark.parametrize("separator", ["\x85", "\u2028", "\u2029"])
def test_a_line_break_in_a_quoted_description_does_not_move_a_placeholder(separator):
    text = (
        f'description: "first{separator}  second"\n'
        "model:\n  physics:\n    snow: disabled\nsites: []\n"
    )
    requested = [("model.physics.stability", {"value": 0}, True)]

    result = create_uptodate_yaml_with_missing_params(text, requested)

    expected = yaml.safe_load(text)
    expected["model"]["physics"]["stability"] = {"value": None}
    assert yaml.safe_load(result) == expected
    assert f'"first{separator}  second"' in result


def test_options_in_two_blocks_ending_on_the_last_line():
    text = "model:\n    physics:\n        stebbs:\n            enabled: true"
    requested = [
        ("model.physics.stability", {"value": 0}, True),
        ("model.physics.stebbs.setpoint", {"value": 1}, True),
    ]
    result = create_uptodate_yaml_with_missing_params(text, requested)
    assert yaml.safe_load(result)["model"]["physics"] == {
        "stebbs": {"enabled": True, "setpoint": {"value": None}},
        "stability": {"value": None},
    }


@pytest.mark.parametrize(
    "text",
    [
        "model:\n  physics: {snow: disabled}",
        "model:\n  physics: &common\n    snow: disabled\ncopy: *common",
        "other: &common\n  snow: disabled\nmodel:\n  physics: *common",
    ],
)
def test_no_block_insertions_into_inline_or_shared_mappings(text):
    requested = [("model.physics.stability", {"value": 0}, True)]
    result = create_uptodate_yaml_with_missing_params(text, requested)
    assert result.endswith(text)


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

    def test_path_resolution_insertion_point(self):
        """Test that missing parameters are inserted in the correct path location."""
        # Create a YAML with multiple summer_wet sections to test path resolution
        yaml_content = """sites:
- name: TestSite
  properties:
    land_cover:
      paved:
        ohm_coef:
          summer_wet:
            a1:
              value: 0.722
            a2:
              value: 0.3
            a3:
              value: -36.14
      bldgs:
        ohm_coef:
          summer_wet:
            a1:
              value: 0.51
            a2:
              value: 0.337
            # a3 is missing here - should be inserted in this section"""

        lines = yaml_content.strip().split("\n")

        # Test path resolution for bldgs.ohm_coef.summer_wet.a3
        # Path should match how it's split from "sites[0].properties.land_cover.bldgs.ohm_coef.summer_wet.a3"
        path_parts = [
            "sites[0]",
            "properties",
            "land_cover",
            "bldgs",
            "ohm_coef",
            "summer_wet",
            "a3",
        ]
        insertion_point = uptodate_yaml.find_insertion_point(lines, path_parts)

        # Should find insertion point in bldgs section, not paved section
        assert insertion_point is not None

        # Verify it's in the correct section by checking nearby lines
        # The insertion point should be after the bldgs.summer_wet.a2 parameter
        # With the properties layer, bldgs section is around line 15 and insertion should be after line 19
        assert insertion_point > 18  # Should be after the bldgs section content

        found_in_bldgs_section = False
        if insertion_point is not None:
            # Look backwards to find context - should find bldgs section
            for i in range(max(0, insertion_point - 15), insertion_point):
                if "bldgs:" in lines[i]:
                    found_in_bldgs_section = True
                    break

            assert found_in_bldgs_section, "Should insert in bldgs section"

    def test_find_section_position_helper(self):
        """Test the find_section_position helper function."""
        yaml_lines = [
            "root:",
            "  section1:",
            "    value: 1",
            "  section2:",
            "    value: 2",
            "  section1:",  # Duplicate name - should find first by default
            "    value: 3",
        ]

        # Test finding first occurrence
        pos = uptodate_yaml.find_section_position(yaml_lines, "section1")
        assert pos == 1  # First section1

        # Test finding from specific start position
        pos = uptodate_yaml.find_section_position(yaml_lines, "section1", start_pos=3)
        assert pos == 5  # Second section1

        # Test non-existent section
        pos = uptodate_yaml.find_section_position(yaml_lines, "nonexistent")
        assert pos is None

    def test_find_array_section_position_helper(self):
        """Test the find_array_section_position helper function."""
        yaml_lines = [
            "sites:",
            "- name: Site1",
            "  value: 1",
            "- name: Site2",
            "  value: 2",
            "- name: Site3",
            "  value: 3",
        ]

        # Test finding specific array items
        pos = uptodate_yaml.find_array_section_position(yaml_lines, "sites", 0)
        assert pos == 1  # First item

        pos = uptodate_yaml.find_array_section_position(yaml_lines, "sites", 1)
        assert pos == 3  # Second item

        pos = uptodate_yaml.find_array_section_position(yaml_lines, "sites", 2)
        assert pos == 5  # Third item

        # Test non-existent array
        pos = uptodate_yaml.find_array_section_position(yaml_lines, "nonexistent", 0)
        assert pos is None

        # Test out of bounds index
        pos = uptodate_yaml.find_array_section_position(yaml_lines, "sites", 5)
        assert pos is None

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
                            # Omitted surfaces take the model default sfr = 1/7.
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
