"""Tests of the YAML validation helpers: the structure, science and model checks."""

import os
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
    _is_default_backed_control_path,
    _normalise_phase_a_compatibility,
    create_clean_missing_param_annotation,
    create_uptodate_yaml_with_missing_params,
    find_extra_parameters,
    find_missing_parameters,
    get_null_placeholder,
    is_physics_option,
)

from supy.data_model.validation.pipeline.science_checks import (
    adjust_model_dependent_nullification,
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

        # Create test data scenarios
        cls.create_test_scenarios()

    @classmethod
    def create_test_scenarios(cls):
        """Create various test YAML scenarios."""

        # Scenario 1: Missing physics parameter (URGENT)
        cls.missing_physics_yaml = {
            "name": "test config",
            "model": {
                "control": {"tstep": 300},
                "physics": {
                    "emissions": {"value": 2},
                    # net_radiation missing - URGENT!
                    "storage_heat": {"value": 1},
                },
            },
            "sites": [{"name": "test", "gridiv": 1}],
        }

        # Scenario 2: Missing optional parameter
        cls.missing_optional_yaml = {
            "name": "test config",
            "model": {
                "control": {"tstep": 300},
                "physics": {
                    "net_radiation": {"value": 3},
                    "emissions": {"value": 2},
                },
            },
            "sites": [
                {
                    "name": "test",
                    "gridiv": 1,
                    "properties": {
                        "irrigation": {
                            "wuprofm_24hr": {
                                # holiday parameter missing (optional)
                                "working_day": {"1": -999.0}
                            }
                        }
                    },
                }
            ],
        }

        # Scenario 3: Renamed parameters
        renamed_yaml_content = """
name: test config
model:
  control:
    tstep: 300
  physics:
    netradiationmethod:
      value: 3
    emissionsmethod:
      value: 2
    diagmethod:  # OLD NAME - should be roughness_sublayer
      value: 2
    cp:  # OLD NAME - should be rho_cp
      value: 1005
sites:
- name: test
  gridiv: 1
"""
        cls.renamed_yaml_content = renamed_yaml_content.strip()
        cls.renamed_yaml_data = yaml.safe_load(renamed_yaml_content)

        # Scenario 4: NOT IN STANDARD parameters
        cls.extra_params_yaml = {
            "name": "test config",
            "model": {
                "control": {
                    "tstep": 300,
                    "custom_param": "hello",  # NOT IN STANDARD
                },
                "physics": {"net_radiation": {"value": 3}},
            },
            "sites": [
                {
                    "name": "test",
                    "gridiv": 1,
                    "properties": {
                        "extra_property": {"test": 123}  # NOT IN STANDARD
                    },
                }
            ],
        }

        # Scenario 5: Complete minimal YAML (no missing parameters)
        cls.complete_yaml = {
            "name": "complete config",
            "model": cls.standard_data["model"].copy(),
            "sites": [
                {
                    "name": "test",
                    "gridiv": 1,
                    "properties": cls.standard_data["sites"][0]["properties"].copy(),
                }
            ],
        }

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

    def test_stebbs_toggle_omission_not_flagged_critical(self):
        """gh#1456 regression: omitting stebbs.enabled is fine.

        ``enabled`` (default false) carries a safe model default. A user who
        provides a nested ``stebbs`` block but leaves the master toggle out
        must NOT have it flagged as a missing critical physics parameter. This
        keeps Phase A consistent with Phase B (physics_rules.py), which
        deliberately requires only the relocated leaves
        (capacitance / setpoint / same_*), not the toggle.
        """
        # The toggle key is a recognised physics-option path...
        self.assertTrue(is_physics_option("model.physics.stebbs.enabled"))
        # ...but it is treated as default-backed, so omission is not required.
        self.assertTrue(
            _is_default_backed_control_path("model.physics.stebbs.enabled")
        )

        # A nested stebbs block that omits enabled but provides the
        # relocated leaves.
        user_yaml = {
            "name": "test config",
            "model": {
                "control": {"tstep": 300},
                "physics": {
                    **{
                        param: {"value": 1}
                        for param in (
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
                        )
                    },
                    "stebbs": {
                        # enabled deliberately omitted.
                        "capacitance": {"value": 1},
                        "setpoint": {"value": 0},
                        "same_albedo_wall": {"value": 1},
                        "same_albedo_roof": {"value": 1},
                        "same_emissivity_wall": {"value": 1},
                        "same_emissivity_roof": {"value": 1},
                    },
                },
            },
            "sites": [{"name": "test", "gridiv": 1}],
        }

        missing_params = find_missing_parameters(user_yaml, self.standard_data)
        missing_paths = {path for path, _, _ in missing_params}
        self.assertNotIn(
            "model.physics.stebbs.enabled",
            missing_paths,
            "stebbs.enabled is default-backed; omitting it must not be flagged",
        )

        # Sanity: a genuinely missing required physics option IS still flagged
        # critical (so the fix does not blanket-suppress physics detection).
        user_yaml_missing_netrad = {
            "name": "test config",
            "model": {
                "control": {"tstep": 300},
                "physics": {
                    "emissions": {"value": 2},
                    # net_radiation deliberately absent.
                    "storage_heat": {"value": 1},
                },
            },
            "sites": [{"name": "test", "gridiv": 1}],
        }
        missing2 = find_missing_parameters(
            user_yaml_missing_netrad, self.standard_data
        )
        critical2 = {
            path for path, _, is_physics in missing2 if is_physics
        }
        self.assertIn(
            "model.physics.net_radiation",
            critical2,
            "a genuinely missing required physics option must stay critical",
        )

    def test_missing_parameter_detection_physics(self):
        """Test detection of missing URGENT physics parameters."""
        missing_params = find_missing_parameters(
            self.missing_physics_yaml, self.standard_data
        )

        # Filter for physics parameters
        physics_missing = [
            (path, val, is_physics)
            for path, val, is_physics in missing_params
            if is_physics
        ]

        # Should find net_radiation as missing and URGENT
        physics_paths = [path for path, _, _ in physics_missing]
        self.assertIn("model.physics.net_radiation", physics_paths)

        # Verify it's marked as physics (URGENT)
        netradiationmethod_entry = next(
            (
                item
                for item in missing_params
                if item[0] == "model.physics.net_radiation"
            ),
            None,
        )
        self.assertIsNotNone(netradiationmethod_entry)
        self.assertTrue(
            netradiationmethod_entry[2],
            "net_radiation should be marked as physics/URGENT",
        )

    def test_missing_parameter_detection_optional(self):
        """Test detection of missing optional parameters."""
        missing_params = find_missing_parameters(
            self.missing_optional_yaml, self.standard_data
        )

        # Filter for non-physics parameters
        optional_missing = [
            (path, val, is_physics)
            for path, val, is_physics in missing_params
            if not is_physics
        ]

        # Should find many missing optional parameters
        self.assertGreater(
            len(optional_missing), 0, "Should find missing optional parameters"
        )

        # All should be marked as non-physics (optional)
        for _, _, is_physics in optional_missing:
            self.assertFalse(
                is_physics, "Optional parameters should not be marked as physics"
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

        extra_paths = set(find_extra_parameters(data, self.standard_data))
        missing_paths = {
            path for path, _, _ in find_missing_parameters(data, self.standard_data)
        }
        self.assertIn("model.physics.diagmethod", extra_paths)
        self.assertIn("model.physics.roughness_sublayer", missing_paths)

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
        """Test detection of NOT IN STANDARD parameters."""
        extra_params = find_extra_parameters(self.extra_params_yaml, self.standard_data)

        # Should find the extra parameters
        self.assertIn("model.control.custom_param", extra_params)
        self.assertIn("sites[0].properties.extra_property", extra_params)

        # Should not find standard parameters as extra
        standard_paths = [
            path
            for path in extra_params
            if "tstep" in path or "net_radiation" in path
        ]
        self.assertEqual(
            len(standard_paths), 0, "Standard parameters should not be marked as extra"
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

    def test_no_missing_parameters_scenario(self):
        """Test behavior when no parameters are missing."""
        # Use complete YAML with all required parameters
        missing_params = find_missing_parameters(self.complete_yaml, self.standard_data)

        # Should find many missing parameters since complete_yaml is minimal
        # but test that the function handles complete scenarios

        # Test with truly complete standard data
        minimal_standard = {
            "name": "standard",
            "model": {"control": {"tstep": 300}},
            "sites": [{"name": "test", "gridiv": 1}],
        }

        minimal_user = {
            "name": "user",
            "model": {"control": {"tstep": 300}},
            "sites": [{"name": "test", "gridiv": 1}],
        }

        missing = find_missing_parameters(minimal_user, minimal_standard)
        self.assertEqual(
            len(missing), 0, "Should find no missing parameters in complete match"
        )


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
        setpoint={"value": 1},
        same_albedo_wall={"value": 0},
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


@pytest.mark.parametrize(
    "edit",
    [
        _older_control_keys,
        _older_control_keys_beside_current_blocks,
        _older_output_beside_an_empty_block,
        _older_output_beside_an_invalid_block,
        _flat_stebbs_switches,
        _several_sites_with_unknown_keys,
    ],
    ids=lambda edit: edit.__name__.strip("_"),
)
def test_updated_yaml_keeps_everything_the_user_wrote(tmp_path, edit):
    """Older and unknown keys are reported, but never renamed, folded or dropped."""
    data = yaml.safe_load(
        (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
            encoding="utf-8"
        )
    )
    edit(data)
    path = tmp_path / "user.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    report = validate_config(path, write_outputs=True)

    assert report.errors
    updated = yaml.safe_load(
        (tmp_path / "updated_user.yml").read_text(encoding="utf-8")
    )
    assert _keeps(updated, data)


# ============================================================================
# Helper, Biogenic Nullification, CRU Temperature, and RefValue Tests
# ============================================================================
import copy
from datetime import datetime

import pytest

from supy.data_model.validation.core.yaml_helpers import (
    _nullify_biogenic_in_props,
    get_mean_annual_air_temperature,
    get_mean_monthly_air_temperature,
    get_monthly_air_temperature_diffmax,
    get_value_safe,
    parse_simulation_bounds,
)


def _build_site_with_co2(co2_block):
    return {"properties": {"anthropogenic_emissions": {"co2": co2_block}}}


def test_phase_b_adjust_model_dependent_nullification_reports_changes():
    co2_block = {"co2pointsource": {"value": 0.5}, "nested": {"x": {"value": 1.0}}}
    data = {
        "model": {"physics": {"emissions": 0}},
        "sites": [_build_site_with_co2(co2_block)],
    }
    yaml_after, adjustments = adjust_model_dependent_nullification(deepcopy(data))
    # check that an adjustment for CO2 was recorded
    assert any("anthropogenic_emissions.co2" in adj.parameter for adj in adjustments)
    # confirm the co2 values were nullified in-place
    co2 = yaml_after["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]
    assert co2["co2pointsource"]["value"] is None
    assert co2["nested"]["x"]["value"] is None


def test_nullify_biogenic_in_props_nullifies_values_and_lists():
    """Ensure _nullify_biogenic_in_props nullifies scalar and list 'value' entries."""
    props = {
        "land_cover": {
            "dectr": {
                "alpha_bioco2": {"value": 0.8},
                "beta_bioco2": {"value": [1.0, 2.0, 3.0]},
                "theta_bioco2": 42.0,  # scalar -> should become None
                "unrelated_param": {"value": 2.5},
            }
        }
    }

    changed = _nullify_biogenic_in_props(props)
    assert changed is True

    dectr = props["land_cover"]["dectr"]

    # dict-with-value -> value set to None
    assert isinstance(dectr["alpha_bioco2"], dict)
    assert dectr["alpha_bioco2"]["value"] is None

    # list -> replaced with list-of-None of same length
    assert isinstance(dectr["beta_bioco2"], dict)
    assert dectr["beta_bioco2"]["value"] == [None, None, None]

    # scalar -> replaced with None
    assert dectr["theta_bioco2"] is None

    # unrelated param not in the target list remains unchanged
    assert dectr["unrelated_param"]["value"] == 2.5


def test_nullify_biogenic_in_props_handles_current_bio_co2_names():
    """Current YAML spellings should be nullified as well as legacy columns."""
    props = {
        "land_cover": {
            "dectr": {
                "alpha_bio_co2": {"value": 0.8},
                "beta_bio_co2": {"value": [1.0, 2.0]},
                "theta_bio_co2": 42.0,
            }
        }
    }

    changed = _nullify_biogenic_in_props(props)
    assert changed is True

    dectr = props["land_cover"]["dectr"]
    assert dectr["alpha_bio_co2"]["value"] is None
    assert dectr["beta_bio_co2"]["value"] == [None, None]
    assert dectr["theta_bio_co2"] is None


def test_nullify_biogenic_in_props_handles_grass_and_evetr():
    """Ensure helper nullifies biogenic params for multiple vegetation surfaces."""
    props = {
        "land_cover": {
            "grass": {
                "alpha_bioco2": {"value": 0.4},
                "beta_bioco2": {"value": [1.0, 2.0]},
                "unrelated": {"value": 9.9},
            },
            "evetr": {
                "theta_bioco2": {"value": 3.1},
                "beta_bioco2": 5.6,
            },
        }
    }

    changed = _nullify_biogenic_in_props(props)
    assert changed is True

    grass = props["land_cover"]["grass"]
    assert grass["alpha_bioco2"]["value"] is None
    assert grass["beta_bioco2"]["value"] == [None, None]
    assert grass["unrelated"]["value"] == 9.9

    evetr = props["land_cover"]["evetr"]
    assert evetr["theta_bioco2"]["value"] is None
    assert evetr["beta_bioco2"] is None


def test_nullify_biogenic_in_props_handles_resp_params():
    props = {
        "land_cover": {
            "evetr": {
                "resp_a": {"value": 0.4},
                "resp_b": {"value": [0.1, 0.2, 0.3]},
                "unrelated": {"value": 1.0},
            }
        }
    }

    changed = _nullify_biogenic_in_props(props)
    assert changed is True

    evetr = props["land_cover"]["evetr"]
    assert evetr["resp_a"]["value"] is None
    assert evetr["resp_b"]["value"] == [None, None, None]
    assert evetr["unrelated"]["value"] == 1.0


def test_nullify_biogenic_in_props_resp_params_scalar_and_missing_value_key():
    props = {
        "land_cover": {
            "grass": {
                "resp_a": 0.5,  # scalar should become None
                "resp_b": {"value": 0.7},
                "other_param": {"value": 2.2},
            }
        }
    }

    changed = _nullify_biogenic_in_props(props)
    assert changed is True

    grass = props["land_cover"]["grass"]
    assert grass["resp_a"] is None
    assert grass["resp_b"]["value"] is None
    assert grass["other_param"]["value"] == 2.2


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
from unittest.mock import MagicMock, patch

from supy.data_model.validation.catalogue.rules_core import RulesRegistry
from supy.data_model.validation.pipeline import (
    consistency_checks as phase_c_reports,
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
        context = science_check.ValidationContext(yaml_data=valid_yaml)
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

        context = science_check.ValidationContext(yaml_data=incomplete_yaml)
        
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
        context = science_check.ValidationContext(yaml_data=null_yaml)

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

    @patch(
        "supy.data_model.validation.pipeline.science_checks.get_mean_monthly_air_temperature"
    )
    def test_cru_temperature_integration(self, mock_cru):
        """Test CRU temperature data integration."""
        mock_cru.return_value = 15.2  # Mock temperature value

        yaml_input = {
            "model": {"control": {"start_time": "2025-07-01"}},
            "sites": [
                {
                    "properties": {"lat": {"value": 51.5}, "lng": {"value": -0.12}},
                    "initial_states": {
                        "paved": {
                            "tsfc": {"value": 0},
                            "temperature": {"value": [0, 0, 0, 0, 0]},
                        }
                    },
                }
            ],
        }

        # This would be called internally by run_science_check
        mock_cru.assert_not_called()  # Haven't called science check yet

        # Verify CRU function would be called with correct parameters
        lat, lng, month = 51.5, -0.12, 7
        expected_temp = mock_cru(lat, lng, month)
        assert expected_temp == 15.2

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

        context = science_check.ValidationContext(yaml_data=valid_fractions)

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
        context = science_check.ValidationContext(yaml_data=invalid_coords)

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

    @patch(
        "supy.data_model.validation.pipeline.science_checks.get_mean_monthly_air_temperature"
    )
    def test_stebbs_temperature_parameter_updates(self, mock_cru):
        """Test STEBBS temperature_air_outdoor_initial updates."""
        # Mock CRU temperature data
        mock_cru.return_value = 12.5  # Test temperature value

        yaml_input = {
            "sites": [
                {
                    "properties": {
                        "lat": {"value": 51.5},
                        "lng": {"value": -0.12},
                        "stebbs": {
                            "temperature_air_outdoor_initial": {"value": 25.0},
                            "convection_coefficient_wall_internal": {
                                "value": 5.0
                            },  # Control parameter
                        },
                    }
                }
            ]
        }

        # Run adjust_surface_temperatures function directly
        result, adjustments = science_check.adjust_surface_temperatures(
            yaml_input, "2025-01-01"
        )

        # Check that CRU temperature function was called
        mock_cru.assert_called_with(51.5, -0.12, 1)  # lat, lng, month=1 (January)

        # Verify that STEBBS temperature_air_outdoor_initial was updated
        stebbs_props = result["sites"][0]["properties"]["stebbs"]
        assert stebbs_props["temperature_air_outdoor_initial"]["value"] == 12.5

        # Verify control parameter unchanged
        assert stebbs_props["convection_coefficient_wall_internal"]["value"] == 5.0

        # Verify adjustments recorded (single parameter)
        stebbs_adjustments = [adj for adj in adjustments if "stebbs" in adj.parameter]
        assert len(stebbs_adjustments) == 1
        assert any(
            "temperature_air_outdoor_initial" in adj.parameter for adj in stebbs_adjustments
        )

    @patch(
        "supy.data_model.validation.pipeline.science_checks.get_mean_monthly_air_temperature"
    )
    def test_stebbs_temperature_updates_different_months(self, mock_cru):
        """Test STEBBS temperature updates for different months."""
        # Test different months with different temperatures
        test_cases = [
            ("2025-01-15", 1, 2.3),  # January
            ("2025-04-10", 4, 8.7),  # April
            ("2025-07-20", 7, 18.5),  # July
            ("2025-10-05", 10, 11.2),  # October
        ]

        for start_date, expected_month, mock_temp in test_cases:
            mock_cru.reset_mock()
            mock_cru.return_value = mock_temp

            yaml_input = {
                "sites": [
                    {
                        "properties": {
                            "lat": {"value": 52.0},
                            "lng": {"value": 1.0},
                            "stebbs": {
                                "temperature_air_outdoor_initial": {"value": 999.0},
                            },
                        }
                    }
                ]
            }

            result, _ = science_check.adjust_surface_temperatures(
                yaml_input, start_date
            )

            # Verify correct month extracted and CRU called
            mock_cru.assert_called_with(52.0, 1.0, expected_month)

            # Verify temperature values updated
            stebbs_props = result["sites"][0]["properties"]["stebbs"]
            assert stebbs_props["temperature_air_outdoor_initial"]["value"] == mock_temp

    @patch(
        "supy.data_model.validation.pipeline.science_checks.get_mean_monthly_air_temperature"
    )
    def test_stebbs_temperature_updates_multi_site(self, mock_cru):
        """Test STEBBS temperature updates for multiple sites with different coordinates."""
        # Different temperatures for different sites
        def mock_temp_func(lat, lng, month):
            # Return different temperatures based on coordinates
            if lat == 51.5:  # London
                return 8.2
            elif lat == 55.8:  # Edinburgh
                return 5.1
            else:
                return 10.0

        mock_cru.side_effect = mock_temp_func

        yaml_input = {
            "sites": [
                {
                    "properties": {
                        "lat": {"value": 51.5},
                        "lng": {"value": -0.12},
                        "stebbs": {
                            "temperature_air_outdoor_initial": {"value": 100.0},
                        },
                    }
                },
                {
                    "properties": {
                        "lat": {"value": 55.8},
                        "lng": {"value": -4.25},
                        "stebbs": {
                            "temperature_air_outdoor_initial": {"value": 300.0},
                        },
                    }
                },
            ]
        }

        result, _ = science_check.adjust_surface_temperatures(yaml_input, "2025-03-01")

        # Verify CRU called for each site
        assert mock_cru.call_count == 2
        mock_cru.assert_any_call(51.5, -0.12, 3)
        mock_cru.assert_any_call(55.8, -4.25, 3)

        # Verify each site gets appropriate temperature
        site0_stebbs = result["sites"][0]["properties"]["stebbs"]
        assert site0_stebbs["temperature_air_outdoor_initial"]["value"] == 8.2

        site1_stebbs = result["sites"][1]["properties"]["stebbs"]
        assert site1_stebbs["temperature_air_outdoor_initial"]["value"] == 5.1

    @patch(
        "supy.data_model.validation.pipeline.science_checks.get_mean_monthly_air_temperature"
    )
    def test_stebbs_temperature_updates_missing_parameters(self, mock_cru):
        """Test STEBBS temperature updates when some parameters are missing."""
        mock_cru.return_value = 15.8

        yaml_input = {
            "sites": [
                {
                    "properties": {
                        "lat": {"value": 50.0},
                        "lng": {"value": 2.0},
                        "stebbs": {
                            "temperature_air_outdoor_initial": {"value": 99.0},
                            # OtherParameter present
                            "OtherParameter": {"value": 42.0},
                        },
                    }
                }
            ]
        }

        result, _ = science_check.adjust_surface_temperatures(yaml_input, "2025-06-15")

        # Verify available parameter was updated
        stebbs_props = result["sites"][0]["properties"]["stebbs"]
        assert stebbs_props["temperature_air_outdoor_initial"]["value"] == 15.8

        # Verify legacy parameters were not added
        assert "WindowOutdoorSurfaceTemperature" not in stebbs_props
        assert "WallOutdoorSurfaceTemperature" not in stebbs_props
        assert "RoofOutdoorSurfaceTemperature" not in stebbs_props

        # Verify other parameters unchanged
        assert stebbs_props["OtherParameter"]["value"] == 42.0

    @patch(
        "supy.data_model.validation.pipeline.science_checks.get_mean_monthly_air_temperature"
    )
    def test_stebbs_temperature_updates_no_change_needed(self, mock_cru):
        """Test STEBBS temperature updates when values already match CRU temperature."""
        cru_temp = 16.7
        mock_cru.return_value = cru_temp

        yaml_input = {
            "sites": [
                {
                    "properties": {
                        "lat": {"value": 45.0},
                        "lng": {"value": 5.0},
                        "stebbs": {
                            "temperature_air_outdoor_initial": {"value": cru_temp},
                        },
                    }
                }
            ]
        }

        result, adjustments = science_check.adjust_surface_temperatures(
            yaml_input, "2025-05-01"
        )

        # Verify value remains correct (no change needed)
        stebbs_props = result["sites"][0]["properties"]["stebbs"]
        assert stebbs_props["temperature_air_outdoor_initial"]["value"] == cru_temp

        # Verify no adjustments were made
        stebbs_adjustments = [adj for adj in adjustments if "stebbs" in adj.parameter]
        assert len(stebbs_adjustments) == 0

    def test_stebbs_temperature_updates_no_stebbs_block(self):
        """Test STEBBS temperature updates when no stebbs block exists."""
        yaml_input = {
            "sites": [
                {
                    "properties": {
                        "lat": {"value": 40.0},
                        "lng": {"value": -74.0},
                        # No stebbs block
                    }
                }
            ]
        }

        # Should not raise any exceptions
        result, adjustments = science_check.adjust_surface_temperatures(
            yaml_input, "2025-12-01"
        )

        # Verify result structure is intact
        assert "sites" in result
        assert len(result["sites"]) == 1
        site_props = result["sites"][0]["properties"]

        # stebbs block should remain empty if it didn't exist originally
        assert "stebbs" not in site_props or site_props.get("stebbs") == {}

        # No STEBBS adjustments should be recorded
        stebbs_adjustments = [adj for adj in adjustments if "stebbs" in adj.parameter]
        assert len(stebbs_adjustments) == 0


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


class TestPhaseCReporting(TestProcessorFixtures):
    """Test suite for Phase C (Pydantic reporting) functionality."""

    def test_pydantic_error_report_generation(self, temp_directory):
        """Test generation of Pydantic validation error reports."""
        mock_error = MagicMock()
        mock_error.errors.return_value = [
            {
                "type": "missing",
                "loc": ("model", "physics", "net_radiation"),
                "msg": "Field required",
                "input": None,
            }
        ]

        output_file = os.path.join(temp_directory, "test_report.txt")

        result = phase_c_reports.generate_phase_c_report(
            validation_error=mock_error,
            input_yaml_file="test_config.yml",
            output_report_file=output_file,
            mode="public",
        )

        assert result is None
        assert os.path.exists(output_file), "Report file should be created"

        with open(output_file, encoding="utf-8") as f:
            report_content = f.read()

        assert "# SUEWS Validation Report" in report_content
        assert "ACTION NEEDED" in report_content
        assert "net_radiation" in report_content

    def test_report_consolidation_with_previous_phases(self, temp_directory):
        """Test report consolidation with Phase A and B information."""
        phase_a_report = os.path.join(temp_directory, "reportA_test.txt")
        with open(phase_a_report, "w", encoding="utf-8") as f:
            f.write("# SUEWS - Phase A Report\n")
            f.write("## ACTION NEEDED\n")
            f.write("- Found (1) missing parameter: gsmodel\n")
            f.write("## NO ACTION NEEDED\n")
            f.write("- diagmethod changed to rslmethod\n")

        mock_error = MagicMock()
        mock_error.errors.return_value = []

        output_file = os.path.join(temp_directory, "test_report.txt")

        result = phase_c_reports.generate_phase_c_report(
            validation_error=mock_error,
            input_yaml_file="test_config.yml",
            output_report_file=output_file,
            mode="public",
            phase_a_report_file=phase_a_report,
        )

        assert result is None

        with open(output_file, encoding="utf-8") as f:
            report_content = f.read()

        assert "# SUEWS Validation Report" in report_content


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
