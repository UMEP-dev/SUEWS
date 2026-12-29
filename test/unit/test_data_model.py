"""
Consolidated tests for SUEWS data model core functionality.

This file combines:
- Core SUEWSConfig tests from test_data_model.py
- RefValue functionality from test_flexible_refvalue_*.py and test_refvalue_list_iteration.py
- Essential type system tests
"""

# Import section will be combined from all relevant files
from importlib.resources import as_file
from pathlib import Path
import unittest

from conftest import load_sample_frames
import pandas as pd
import pytest

import supy as sp
from supy._env import trv_supy_module
from supy._load import trim_df_state
from supy.data_model import (
    InitialStates,
    RefValue,
    Site,
    SiteProperties,
    SUEWSConfig,
)
from supy.data_model.core.model import (
    ModelControl,
    ModelPhysics,
    SetpointMethod,
)
from supy.data_model.core.site import ArchetypeProperties

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-ROUNDTRIP", "C-VALID")]


class TestSUEWSConfig(unittest.TestCase):
    def setUp(self):
        """Set up test fixtures."""
        self.path_sample_config = self.enterContext(
            as_file(trv_supy_module / "sample_data" / "sample_config.yml")
        )
        self.config = SUEWSConfig.from_yaml(self.path_sample_config)

    @pytest.mark.cfg
    def test_config_conversion_cycle(self):
        """Test if SUEWS configuration can be correctly converted between YAML and DataFrame formats."""
        print("\n========================================")
        print("Testing YAML-DataFrame-YAML conversion cycle for SUEWS configuration...")

        # Convert to DataFrame
        df_state = self.config.to_df_state()

        # Convert back to config object
        config_reconst = SUEWSConfig.from_df_state(df_state)

        # Compare the two configs
        # We'll compare a few key attributes as a basic test
        self.assertEqual(self.config.name, config_reconst.name)
        self.assertEqual(self.config.description, config_reconst.description)
        self.assertEqual(
            self.config.model.control.tstep, config_reconst.model.control.tstep
        )
        self.assertEqual(
            self.config.model.physics.net_radiation.value,
            config_reconst.model.physics.net_radiation.value,
        )
        self.assertEqual(
            self.config.sites[0].properties.lat.value,
            config_reconst.sites[0].properties.lat.value,
        )

        # Test if DataFrame conversion preserves structure
        df_state_2 = config_reconst.to_df_state()

        pd.testing.assert_frame_equal(df_state, df_state_2, check_dtype=False)

    @pytest.mark.cfg
    def test_df_state_conversion_cycle(self):
        """Test conversion cycle starting from a DataFrame state."""
        print("\n========================================")
        print(
            "Testing DataFrame-YAML-DataFrame conversion cycle for SUEWS configuration..."
        )
        # TODO: Fix loopholes for bad sample data

        # Load initial DataFrame state
        df_state_init = load_sample_frames()[0]
        df_state_init2 = df_state_init.copy()

        # Fix sample data to pass validation
        for i in range(1, 7):
            if df_state_init2[("soilstore_surf", f"({i},)")].values[0] < 10:
                df_state_init2[("soilstore_surf", f"({i},)")] = 10

        # Create config object from DataFrame
        config_from_df = SUEWSConfig.from_df_state(df_state_init2)

        # Convert back to DataFrame
        df_state_reconst = config_from_df.to_df_state()

        # Reset ohm_coef 7th surface parameter as not used or changed
        for x in range(4):
            for y in range(3):
                df_state_reconst[("ohm_coef", f"(7, {x}, {y})")] = df_state_init[
                    ("ohm_coef", f"(7, {x}, {y})")
                ]

        df_state_reconst[("ohm_threshsw", "(7,)")] = df_state_init[
            ("ohm_threshsw", "(7,)")
        ]
        df_state_reconst[("ohm_threshwd", "(7,)")] = df_state_init[
            ("ohm_threshwd", "(7,)")
        ]

        for i in range(1, 7):
            if df_state_init[("soilstore_surf", f"({i},)")].values[0] < 10:
                df_state_reconst[("soilstore_surf", f"({i},)")] = 0

        # Compare the initial and reconstructed DataFrame states
        pd.testing.assert_frame_equal(
            df_state_init, df_state_reconst, check_dtype=False, check_like=True
        )

    _SITE_SCALARS = {
        "lat": 51.5,
        "lng": -0.1,
        "alt": 40.0,
        "timezone": 0,
        "surfacearea": 100.0,
        "z": 40.0,
        "z0m_in": 1.0,
        "zdm_in": 5.0,
        "pipecapacity": 100.0,
        "runofftowater": 0.1,
    }

    @pytest.mark.cfg
    def test_setpoint_profiles_survive_trimmed_df_state_roundtrip(self):
        """Test scheduled STEBBS setpoint fields persist through trimmed df_state roundtrip."""
        config = SUEWSConfig(
            model={"physics": {"stebbs": {"setpoint": 2}}},
            sites=[
                {
                    "properties": {
                        **self._SITE_SCALARS,
                        "building_archetype": {
                            "profile_setpoint_temperature_heating_air": {
                                "working_day": {str(i): 18.0 for i in range(1, 145)},
                                "holiday": {str(i): 17.0 for i in range(1, 145)},
                            },
                            "profile_setpoint_temperature_cooling_air": {
                                "working_day": {str(i): 26.0 for i in range(1, 145)},
                                "holiday": {str(i): 27.0 for i in range(1, 145)},
                            },
                        }
                    }
                }
            ],
        )

        df_state = config.to_df_state()
        df_state_trimmed = trim_df_state(df_state)
        config_reconst = SUEWSConfig.from_df_state(df_state_trimmed)

        self.assertEqual(config_reconst.model.physics.stebbs.setpoint.value.value, 2)
        self.assertEqual(
            config_reconst.sites[
                0
            ].properties.building_archetype.profile_setpoint_temperature_heating_air.working_day[
                "1"
            ],
            18.0,
        )
        self.assertEqual(
            config_reconst.sites[
                0
            ].properties.building_archetype.profile_setpoint_temperature_cooling_air.holiday[
                "144"
            ],
            27.0,
        )

    def test_setpoint_profile_defaults_use_off_values(self):
        config = SUEWSConfig(sites=[{"properties": dict(self._SITE_SCALARS)}])
        archetype = config.sites[0].properties.building_archetype

        self.assertEqual(
            archetype.profile_setpoint_temperature_heating_air.working_day["1"], 0.0
        )
        self.assertEqual(
            archetype.profile_setpoint_temperature_heating_air.holiday["144"], 0.0
        )
        self.assertEqual(
            archetype.profile_setpoint_temperature_cooling_air.working_day["1"], 100.0
        )
        self.assertEqual(
            archetype.profile_setpoint_temperature_cooling_air.holiday["144"], 100.0
        )

    def test_internal_mass_area_roundtrip(self):
        config = SUEWSConfig(
            sites=[
                {
                    "properties": {
                        **self._SITE_SCALARS,
                        "building_archetype": {
                            "area_internal_mass": {"value": 100.0},
                        },
                    }
                }
            ]
        )

        self.assertEqual(
            config.sites[0].properties.building_archetype.area_internal_mass.value,
            100.0,
        )

        config_reconst = SUEWSConfig.from_df_state(config.to_df_state())

        self.assertEqual(
            config_reconst.sites[
                0
            ].properties.building_archetype.area_internal_mass.value,
            100.0,
        )

    def test_model_physics_validation(self):
        """Test that SUEWSConfig allows physics combinations - validation moved to Phase B.

        Physics compatibility validation has been moved from SUEWSConfig (Phase C)
        to Phase B scientific validation. SUEWSConfig now only validates schema/types.
        """
        # These should now succeed at SUEWSConfig level - validation moved to Phase B
        config1 = SUEWSConfig(
            sites=[{"properties": dict(self._SITE_SCALARS)}],
            model={
                "physics": {
                    "storage_heat": {"value": 1},
                    "ohm_inc_qf": {
                        "value": 1
                    },  # This incompatible combination is now allowed at config level
                }
            },
        )
        self.assertIsInstance(config1, SUEWSConfig)

        config2 = SUEWSConfig(
            sites=[{"properties": dict(self._SITE_SCALARS)}],
            model={"physics": {"snow_use": {"value": 1}}},
        )
        self.assertIsInstance(config2, SUEWSConfig)

        # Note: These physics compatibility checks now happen in Phase B validation
        # See phase_b_science_check.py validate_model_option_dependencies()

    def test_site_properties(self):
        """Test site properties data model."""
        # Test latitude bounds
        with self.assertRaises(ValueError):
            properties = SiteProperties(lat=RefValue(91.0))  # Invalid latitude

        with self.assertRaises(ValueError):
            properties = SiteProperties(lat=RefValue(-91.0))  # Invalid latitude

        # Test valid latitude
        properties = SiteProperties(lat=RefValue(51.5))  # London's latitude
        self.assertEqual(properties.lat.value, 51.5)

    def test_initial_states(self):
        """Test initial states data model."""
        states = InitialStates()

        # Test snow albedo bounds
        with self.assertRaises(ValueError):
            states.snowalb = RefValue(1.5)  # Invalid albedo > 1
            InitialStates.model_validate(states.model_dump())

        with self.assertRaises(ValueError):
            states.snowalb = RefValue(-0.1)  # Invalid albedo < 0
            InitialStates.model_validate(states.model_dump())

        # Test valid snow albedo
        states.snowalb = RefValue(0.8)
        validated_states = InitialStates.model_validate(states.model_dump())
        self.assertEqual(validated_states.snowalb.value, 0.8)

    def test_multi_site_config(self):
        """Test configuration with multiple sites."""
        config = SUEWSConfig(
            name="Multi-site test",
            description="Test configuration with multiple sites",
            sites=[
                Site(gridiv=0, properties=SiteProperties(**self._SITE_SCALARS)),
                Site(gridiv=1, properties=SiteProperties(**self._SITE_SCALARS)),
                Site(gridiv=2, properties=SiteProperties(**self._SITE_SCALARS)),
            ],
        )

        # Convert to DataFrame
        df_state = config.to_df_state()

        # Check if all sites are present
        self.assertEqual(len(df_state.index), 3)
        self.assertTrue(all(idx in df_state.index for idx in [0, 1, 2]))

        # Convert back and check if sites are preserved
        config_reconst = SUEWSConfig.from_df_state(df_state)
        self.assertEqual(len(config_reconst.sites), 3)
        self.assertEqual([site.gridiv for site in config_reconst.sites], [0, 1, 2])

    def test_refvalue_comparison_with_none(self):
        """Test that comparison with None always returns True (for conditional validation)."""
        a = RefValue(None)
        b = RefValue(5.0)

        # All comparisons with None should return True
        self.assertTrue(a < b)
        self.assertTrue(b < a)
        self.assertTrue(a <= b)
        self.assertTrue(b <= a)
        self.assertTrue(a > b)
        self.assertTrue(b > a)
        self.assertTrue(a >= b)
        self.assertTrue(b >= a)


# Standalone pytest parametrized tests for RefValue
# (Cannot use @pytest.mark.parametrize inside unittest.TestCase classes)


@pytest.mark.parametrize(
    "input_value,expected_value,should_be_same_object",
    [
        (5.0, 5.0, False),  # Plain numeric -> new RefValue
        (10.0, 10.0, False),  # Another plain numeric
        (RefValue(7.0), 7.0, True),  # Existing RefValue -> same object
    ],
)
def test_refvalue_wrap(input_value, expected_value, should_be_same_object):
    """Test that wrap creates RefValue from numeric or returns existing RefValue."""
    wrapped = RefValue.wrap(input_value)
    assert isinstance(wrapped, RefValue)
    assert wrapped.value == expected_value
    if should_be_same_object:
        assert wrapped is input_value


@pytest.mark.parametrize(
    "value_a,value_b,should_equal",
    [
        (RefValue(5.0), RefValue(5.0), True),  # RefValue == RefValue (same value)
        (RefValue(5.0), RefValue(10.0), False),  # RefValue != RefValue (diff value)
        (RefValue(5.0), 5.0, True),  # RefValue == plain value
        (RefValue(5.0), 10.0, False),  # RefValue != plain value
    ],
)
def test_refvalue_equality(value_a, value_b, should_equal):
    """Test equality comparisons for RefValue."""
    if should_equal:
        assert value_a == value_b
    else:
        assert value_a != value_b


class TestLegacyDfStateStebbsDefaults(unittest.TestCase):
    """gh#1500: ``ModelPhysics.from_df_state`` must default the newer STEBBS
    method columns that legacy / pre-STEBBS DataFrames lack, rather than
    aborting with ``Missing attribute '...'``.

    The reported regression was ``setpointmethod`` (added in the 2026.1.28
    setpoint split, #1317) being treated as a required df_state column, so
    converting a legacy table set predating it failed. gh#1456 already moved
    ``setpointmethod`` / ``rcmethod`` into the defaulting STEBBS-column set;
    ``stebbsmethod`` is hardened here so a DataFrame predating STEBBS entirely
    (the premise of legacy-table conversion) reconstructs with STEBBS disabled
    instead of raising.
    """

    def setUp(self):
        path = self.enterContext(
            as_file(trv_supy_module / "sample_data" / "sample_config.yml")
        )
        self.df_physics = SUEWSConfig.from_yaml(path).model.physics.to_df_state(
            grid_id=1
        )

    def test_missing_setpointmethod_defaults_to_constant(self):
        """Dropping ``setpointmethod`` defaults the setpoint scheme rather than
        raising (the exact gh#1500 minimal repro at the ModelPhysics level)."""
        df = self.df_physics.drop(columns=[("setpointmethod", "0")])
        phys = ModelPhysics.from_df_state(df, grid_id=1)
        self.assertEqual(phys.stebbs.setpoint.value, SetpointMethod.CONSTANT)

    def test_missing_stebbsmethod_defaults_to_disabled(self):
        """A pre-STEBBS DataFrame (no ``stebbsmethod`` column) reconstructs with
        STEBBS disabled instead of aborting."""
        df = self.df_physics.drop(columns=[("stebbsmethod", "0")])
        phys = ModelPhysics.from_df_state(df, grid_id=1)
        self.assertFalse(phys.stebbs.enabled.value)
        self.assertFalse(hasattr(phys.stebbs, "parameters"))

    def test_invalid_stebbsmethod_still_rejected(self):
        """A present-but-invalid ``stebbsmethod`` value is still rejected; only
        the missing-column case defaults."""
        df = self.df_physics.copy()
        df.loc[1, ("stebbsmethod", "0")] = 3
        with self.assertRaises(ValueError):
            ModelPhysics.from_df_state(df, grid_id=1)

    def test_issue_minimal_repro_via_suews_config(self):
        """The gh#1500 symptom at config level: drop ``setpointmethod`` from a
        full df_state and round-trip through ``SUEWSConfig.from_df_state``."""
        path = self.enterContext(
            as_file(trv_supy_module / "sample_data" / "sample_config.yml")
        )
        df = SUEWSConfig.from_yaml(path).to_df_state()
        # The profile came with the method; the sample sets another than the default.
        newer = ["setpointmethod", "heatingsetpointtemperatureprofile"]
        df_legacy = df.drop(columns=newer, level=0)
        config = SUEWSConfig.from_df_state(df_legacy)
        self.assertEqual(
            config.model.physics.stebbs.setpoint.value, SetpointMethod.CONSTANT
        )
        archetype = config.sites[0].properties.building_archetype
        self.assertEqual(
            archetype.profile_setpoint_temperature_heating_air,
            ArchetypeProperties().profile_setpoint_temperature_heating_air,
        )


class TestGrididErrorTransformation(unittest.TestCase):
    """Test explicit GRIDID labels in validation error messages."""

    def setUp(self):
        """Set up test environment."""
        import shutil
        import tempfile

        self.temp_dir = tempfile.mkdtemp()
        self.addCleanup(shutil.rmtree, self.temp_dir, ignore_errors=True)

    def _create_invalid_config(self, gridid_values):
        """Create invalid config with specified GRIDID values.

        Only the first site is invalid (lat=None), others are valid.
        This ensures each GRIDID appears exactly once in error messages.
        """
        import yaml

        sites = [
            {
                "gridiv": gid,
                "properties": {
                    "lat": None if i == 0 else 51.5,
                    "lng": 0.0,
                    "alt": 40.0,
                    "timezone": 0,
                    "surfacearea": 100.0,
                    "z": 40.0,
                    "z0m_in": 1.0,
                    "zdm_in": 5.0,
                    "pipecapacity": 100.0,
                    "runofftowater": 0.1,
                },
            }
            for i, gid in enumerate(gridid_values)
        ]
        config_path = Path(self.temp_dir) / "config_test.yml"
        with open(config_path, "w", encoding="utf-8") as f:
            yaml.dump({"name": "Test Config", "sites": sites}, f)
        return config_path

    def test_gridid_collision_case(self):
        """Test collision case where GRIDID equals another site's array index.

        Tests the bug fix for string replacement collision:
        Site 0 with GRIDID=1, Site 1 with GRIDID=200.
        Old approach replaced sites.0 -> sites.1, then sites.1 -> sites.200,
        resulting in site 0's error showing as sites.200 incorrectly. The
        current output labels GRIDID explicitly so it cannot be read as an
        array index.
        """
        config_path = self._create_invalid_config([1, 200])

        with self.assertRaises(ValueError) as cm:
            SUEWSConfig.from_yaml(config_path)

        error_msg = str(cm.exception)
        # Only site 0 (GRIDID=1) has invalid data.
        self.assertIn("sites[gridiv=1]", error_msg)
        # Should NOT see sites.200 (site 1 is valid)
        self.assertNotIn("sites.200", error_msg)
        # Should NOT show an ambiguous dotted index/GRIDID location.
        self.assertNotIn("sites.1", error_msg)
        self.assertNotIn("sites.0", error_msg)

    def test_gridid_substring_collision(self):
        """Test substring collision: GRIDID=10 and GRIDID=100.

        Tests that string replacement doesn't cause substring collisions.
        With naive replacement, sites.1 might incorrectly match sites.10.
        """
        config_path = self._create_invalid_config([10, 100])

        with self.assertRaises(ValueError) as cm:
            SUEWSConfig.from_yaml(config_path)

        error_msg = str(cm.exception)
        # Only site 0 (GRIDID=10) has invalid data
        self.assertIn("sites[gridiv=10]", error_msg)
        # Should NOT see sites.100 (site 1 is valid)
        self.assertNotIn("sites.100", error_msg)
        # Should NOT show an ambiguous dotted index/GRIDID location.
        self.assertNotIn("sites.10", error_msg)
        self.assertNotIn("sites.0", error_msg)

    def test_gridid_refvalue_format(self):
        """Test GRIDID extraction from RefValue format."""
        import yaml

        sites = [{"gridiv": {"value": 777}, "properties": {"lat": None, "lng": 0.0}}]
        config_path = Path(self.temp_dir) / "config_refvalue.yml"
        with open(config_path, "w", encoding="utf-8") as f:
            yaml.dump({"name": "Test", "sites": sites}, f)

        with self.assertRaises(ValueError) as cm:
            SUEWSConfig.from_yaml(config_path)

        self.assertIn("sites[gridiv=777]", str(cm.exception))


if __name__ == "__main__":
    unittest.main()


# From test_flexible_refvalue_clean.py
# !/usr/bin/env python
"""Test FlexibleRefValue by programmatically removing 'value' keys from sample config"""

import copy

import yaml

try:
    from importlib.resources import files
except ImportError:
    # backport for python < 3.9
    from importlib_resources import files


def remove_value_keys(data):
    """
    Recursively remove 'value' keys from config data where appropriate.
    If a dict has only a 'value' key, replace the dict with the value itself.
    """
    if isinstance(data, dict):
        # Check if this dict is a simple {value: X} structure
        if len(data) == 1 and "value" in data:
            return data["value"]

        # Otherwise, process each key-value pair
        result = {}
        for key, val in data.items():
            result[key] = remove_value_keys(val)
        return result
    elif isinstance(data, list):
        return [remove_value_keys(item) for item in data]
    else:
        return data


def test_flexible_refvalue_with_cleaning():
    """Test FlexibleRefValue by cleaning the sample config"""

    print("Testing FlexibleRefValue by removing 'value' keys from sample config")
    print("=" * 70)

    # Load original sample config using proper package resource loading
    print("\n1. Loading original sample config from supy package resources...")

    # Get the supy package resource traversable
    supy_resources = files("supy")
    sample_config_resource = supy_resources / "sample_data" / "sample_config.yml"

    # Load the config data
    original_data = yaml.safe_load(sample_config_resource.read_text(encoding="utf-8"))

    # Create a cleaned version
    cleaned_data = copy.deepcopy(original_data)
    cleaned_data = remove_value_keys(cleaned_data)

    print("\n2. Examples of cleaning:")
    # Show some examples of what was cleaned
    examples = [
        (
            "model.control.tstep",
            original_data["model"]["control"]["tstep"],
            cleaned_data["model"]["control"]["tstep"],
        ),
        (
            "sites[0].properties.lat",
            original_data["sites"][0]["properties"]["lat"],
            cleaned_data["sites"][0]["properties"]["lat"],
        ),
        (
            "sites[0].properties.lumps.veg_type",
            original_data["sites"][0]["properties"]["lumps"]["veg_type"],
            cleaned_data["sites"][0]["properties"]["lumps"]["veg_type"],
        ),
    ]

    for path, orig, clean in examples:
        print(f"\n   {path}:")
        print(f"   Original: {orig}")
        print(f"   Cleaned:  {clean}")

    # Test loading both versions
    print("\n3. Testing SUEWSConfig loading:")

    print("\n   a) Loading original config with value keys...")
    try:
        config_original = SUEWSConfig(**original_data)
        print("      [OK] Original config loaded successfully")
    except Exception as e:
        print(f"      [X] Failed: {e}")
        assert False, f"Failed to load original config: {e}"

    print("\n   b) Loading cleaned config without value keys...")
    try:
        config_cleaned = SUEWSConfig(**cleaned_data)
        print("      [OK] Cleaned config loaded successfully")
    except Exception as e:
        print(f"      [X] Failed: {e}")
        assert False, f"Failed to load original config: {e}"

    # Compare key values
    print("\n4. Comparing values between original and cleaned configs:")

    test_values = [
        ("tstep", lambda c: c.model.control.tstep),
        ("forcing_file", lambda c: c.model.control.forcing_file),
        ("lat", lambda c: c.sites[0].properties.lat),
        ("emissions", lambda c: c.model.physics.emissions),
        ("veg_type", lambda c: c.sites[0].properties.lumps.veg_type),
        ("g_max", lambda c: c.sites[0].properties.conductance.g_max),
    ]

    all_match = True
    for name, getter in test_values:
        try:
            val_orig = getter(config_original)
            val_clean = getter(config_cleaned)

            # Extract values if they're RefValue objects
            if isinstance(val_orig, RefValue):
                val_orig = val_orig.value
            if isinstance(val_clean, RefValue):
                val_clean = val_clean.value

            match = val_orig == val_clean
            symbol = "[OK]" if match else "[X]"
            print(f"   {symbol} {name}: {val_orig} == {val_clean}")

            if not match:
                all_match = False
        except Exception as e:
            print(f"   [X] {name}: Error - {e}")
            all_match = False

    # Test DataFrame conversion
    print("\n5. Testing DataFrame conversion:")
    try:
        df_orig = config_original.to_df_state()
        df_clean = config_cleaned.to_df_state()

        print(f"   Original DataFrame shape: {df_orig.shape}")
        print(f"   Cleaned DataFrame shape:  {df_clean.shape}")

        if df_orig.shape == df_clean.shape:
            print("   [OK] DataFrame shapes match")
        else:
            print("   [X] DataFrame shapes differ")
            all_match = False

    except Exception as e:
        print(f"   [X] DataFrame conversion failed: {e}")
        all_match = False

    # Count how many value keys were removed
    print("\n6. Cleaning statistics:")
    value_count = count_value_keys(original_data)
    print(f"   Total 'value' keys removed: {value_count}")

    print("\n" + "=" * 70)

    assert all_match, "Some tests failed"


def count_value_keys(data, count=0):
    """Count the number of 'value' keys that would be removed"""
    if isinstance(data, dict):
        if len(data) == 1 and "value" in data:
            return count + 1
        for val in data.values():
            count = count_value_keys(val, count)
    elif isinstance(data, list):
        for item in data:
            count = count_value_keys(item, count)
    return count


# From test_flexible_refvalue_syntax.py
"""Test that tstep and diagnose fields accept both direct values and RefValue syntax."""

import tempfile


def test_tstep_direct_value():
    """Test tstep with direct integer value."""
    control = ModelControl(tstep=600)
    assert control.tstep == 600


def test_tstep_refvalue():
    """Test tstep with RefValue syntax."""
    control = ModelControl(
        tstep=RefValue(value=1800, ref={"desc": "30 minute timestep"})
    )
    # Check the value is accessible
    assert control.tstep.value == 1800
    assert control.tstep.ref.desc == "30 minute timestep"


def test_diagnose_direct_value():
    """Test diagnose with direct integer value."""
    control = ModelControl(diagnose=1)
    assert control.diagnose == 1


def test_diagnose_refvalue():
    """Test diagnose with RefValue syntax."""
    control = ModelControl(
        diagnose=RefValue(value=2, ref={"desc": "Detailed diagnostics"})
    )
    assert control.diagnose.value == 2
    assert control.diagnose.ref.desc == "Detailed diagnostics"


def test_yaml_loading_both_syntaxes():
    """Test loading YAML with both direct and RefValue syntax."""
    yaml_content = """
name: "Test Config"
sites:
  - name: "Test Site"
    gridiv: 1
    properties:
      lat: {value: 51.5}
      lng: {value: -0.1}
      alt: {value: 40.0}
      timezone: {value: 0}
      surfacearea: {value: 100.0}
      z: {value: 40.0}
      z0m_in: {value: 1.0}
      zdm_in: {value: 5.0}
      pipecapacity: {value: 100.0}
      runofftowater: {value: 0.1}
model:
  control:
    # Direct values
    tstep: 300
    diagnose: 0
"""

    with tempfile.NamedTemporaryFile(
        encoding="utf-8", mode="w", suffix=".yml", delete=False
    ) as f:
        f.write(yaml_content)
        yaml_path = Path(f.name)

    try:
        config = SUEWSConfig.from_yaml(str(yaml_path))
        assert config.model.control.tstep == 300
        assert config.model.control.diagnose == 0
    finally:
        yaml_path.unlink()


def test_yaml_loading_refvalue_syntax():
    """Test loading YAML with RefValue syntax for tstep and diagnose."""
    yaml_content = """
name: "Test Config"
sites:
  - name: "Test Site"
    gridiv: 1
    properties:
      lat: {value: 51.5}
      lng: {value: -0.1}
      alt: {value: 40.0}
      timezone: {value: 0}
      surfacearea: {value: 100.0}
      z: {value: 40.0}
      z0m_in: {value: 1.0}
      zdm_in: {value: 5.0}
      pipecapacity: {value: 100.0}
      runofftowater: {value: 0.1}
model:
  control:
    # RefValue syntax
    tstep: 
      value: 3600
      ref:
        desc: "Hourly timestep for long simulations"
    diagnose:
      value: 2
      ref:
        desc: "Full diagnostics enabled"
"""

    with tempfile.NamedTemporaryFile(
        encoding="utf-8", mode="w", suffix=".yml", delete=False
    ) as f:
        f.write(yaml_content)
        yaml_path = Path(f.name)

    try:
        config = SUEWSConfig.from_yaml(str(yaml_path))
        # Check values are accessible
        tstep = config.model.control.tstep
        assert tstep.value == 3600
        assert tstep.ref.desc == "Hourly timestep for long simulations"

        diagnose = config.model.control.diagnose
        assert diagnose.value == 2
        assert diagnose.ref.desc == "Full diagnostics enabled"
    finally:
        yaml_path.unlink()


def test_mixed_syntax_in_yaml():
    """Test YAML with mixed syntax - some fields direct, some RefValue."""
    yaml_content = """
name: "Test Config"
sites:
  - name: "Test Site"
    gridiv: 1
    properties:
      lat: {value: 51.5}  # RefValue syntax
      lng: {value: -0.1}  # RefValue syntax
      alt: {value: 40.0}
      timezone: {value: 0}
      surfacearea: {value: 100.0}
      z: {value: 40.0}
      z0m_in: {value: 1.0}
      zdm_in: {value: 5.0}
      pipecapacity: {value: 100.0}
      runofftowater: {value: 0.1}
model:
  control:
    tstep: 900          # Direct value
    diagnose:           # RefValue syntax
      value: 1
      ref:
        desc: "Basic diagnostics"
"""

    with tempfile.NamedTemporaryFile(
        encoding="utf-8", mode="w", suffix=".yml", delete=False
    ) as f:
        f.write(yaml_content)
        yaml_path = Path(f.name)

    try:
        config = SUEWSConfig.from_yaml(str(yaml_path))
        # Direct value
        assert config.model.control.tstep == 900
        # RefValue
        assert config.model.control.diagnose.value == 1
        assert config.model.control.diagnose.ref.desc == "Basic diagnostics"
    finally:
        yaml_path.unlink()


# From test_refvalue_list_iteration.py
"""Test RefValue iteration functionality and forcing_file with RefValue[List[str]]"""

from supy.suews_sim import SUEWSSimulation


class TestRefValueIteration:
    """Test the __iter__ method added to RefValue for list iteration"""

    def test_refvalue_iteration_with_list(self):
        """Test that RefValue can be iterated when containing a list"""
        test_list = ["file1.txt", "file2.txt", "file3.txt"]
        ref_value = RefValue(test_list)

        # Test iteration
        result = list(ref_value)
        assert result == test_list

        # Test that each iteration yields expected items
        for i, item in enumerate(ref_value):
            assert item == test_list[i]

    def test_refvalue_iteration_with_string(self):
        """Test that RefValue iteration works with strings (character iteration)"""
        test_string = "test"
        ref_value = RefValue(test_string)

        # Test iteration over string characters
        result = list(ref_value)
        assert result == ["t", "e", "s", "t"]

    def test_refvalue_iteration_with_non_iterable(self):
        """Test that RefValue iteration raises TypeError for non-iterable values"""
        ref_value = RefValue(42)

        with pytest.raises(TypeError):
            list(ref_value)


class TestForcingFileRefValue:
    """Test forcing_file with RefValue functionality"""

    def test_model_control_forcing_file_with_refvalue_list(self):
        """Test ModelControl accepts RefValue containing a list for forcing.file"""
        yaml_format = {"value": ["forcing_2020.txt", "forcing_2021.txt"]}
        expected_list = ["forcing_2020.txt", "forcing_2021.txt"]

        control = ModelControl(forcing={"file": yaml_format})

        # Check that the forcing_file is stored as RefValue
        assert isinstance(control.forcing_file, RefValue)
        assert control.forcing_file.value == expected_list

        # Check that we can iterate over it
        result = list(control.forcing_file)
        assert result == expected_list

    def test_model_control_forcing_file_with_refvalue_string(self):
        """Test ModelControl works with RefValue containing a single string"""
        yaml_format = {"value": "forcing.txt"}

        control = ModelControl(forcing={"file": yaml_format})

        assert isinstance(control.forcing_file, RefValue)
        assert control.forcing_file.value == "forcing.txt"


class TestSUEWSSimulationRefValue:
    """Critical tests for SUEWSSimulation with RefValue forcing_file"""

    def test_update_forcing_with_refvalue_list_critical(self):
        """CRITICAL: Test update_forcing() can load forcing data using RefValue list"""
        try:
            from importlib.resources import files
        except ImportError:
            from importlib_resources import files

        # Get sample forcing file from installed package
        supy_resources = files("supy")
        sample_forcing = supy_resources / "sample_data" / "Kc_2012_data_60.txt"
        sample_config_resource = supy_resources / "sample_data" / "sample_config.yml"

        # Load sample config
        original_data = yaml.safe_load(
            sample_config_resource.read_text(encoding="utf-8")
        )

        # Create RefValue list with the sample forcing file
        forcing_list = [str(sample_forcing)]
        ref_forcing = RefValue(forcing_list)

        # Modify config to use RefValue list
        original_data["model"]["control"]["forcing"]["file"] = {"value": forcing_list}

        # Create simulation
        config = SUEWSConfig(**original_data)
        simulation = SUEWSSimulation(config)

        # CRITICAL TEST: Call update_forcing with RefValue list
        simulation.update_forcing(ref_forcing)

        # Verify that forcing data was loaded
        assert simulation._df_forcing is not None
        assert len(simulation._df_forcing) > 0

    def test_update_forcing_with_refvalue_string_critical(self):
        """CRITICAL: Test update_forcing() can load forcing data using RefValue string"""
        try:
            from importlib.resources import files
        except ImportError:
            from importlib_resources import files

        # Get sample forcing file from installed package
        supy_resources = files("supy")
        sample_forcing = supy_resources / "sample_data" / "Kc_2012_data_60.txt"
        sample_config_resource = supy_resources / "sample_data" / "sample_config.yml"

        # Load sample config
        original_data = yaml.safe_load(
            sample_config_resource.read_text(encoding="utf-8")
        )

        # Create RefValue string with the sample forcing file
        ref_forcing = RefValue(str(sample_forcing))

        # Modify config to use RefValue string
        original_data["model"]["control"]["forcing"]["file"] = {
            "value": str(sample_forcing)
        }

        # Create simulation
        config = SUEWSConfig(**original_data)
        simulation = SUEWSSimulation(config)

        # CRITICAL TEST: Call update_forcing with RefValue string
        simulation.update_forcing(ref_forcing)

        # Verify that forcing data was loaded
        assert simulation._df_forcing is not None
        assert len(simulation._df_forcing) > 0


def test_storage_drain_wrapped_null_maps_to_nan_and_bare_none_maps_to_zero():
    """Active null drainage coefficients are rejected; missing coefficients map to NaN."""
    import copy
    from importlib.resources import files

    import numpy as np

    sample_yml = files("supy").joinpath("sample_data", "sample_config.yml")
    raw = yaml.safe_load(sample_yml.read_text(encoding="utf-8"))
    raw_wrapped = copy.deepcopy(raw)
    sd = raw_wrapped["sites"][0]["properties"]["land_cover"]["paved"][
        "storage_drain_params"
    ]
    sd["drain_coef_1"] = {"value": None}
    sd["drain_coef_2"] = None

    # Active non-water surface with drain_eq in {1, 2, 3} rejects null/None coefficients (#2145).
    with pytest.raises(ValueError, match="drain_coef_1"):
        SUEWSConfig.from_dict(raw_wrapped)
    with pytest.raises(ValueError, match="drain_coef_1"):
        SUEWSSimulation().update_config(raw_wrapped)

    # On an inactive surface (sfr == 0), both wrapped {value: null} and bare
    # None drainage coefficients map to NaN (never becoming executable 0.0).
    raw_inactive = copy.deepcopy(raw)
    lc = raw_inactive["sites"][0]["properties"]["land_cover"]
    paved_sfr = lc["paved"]["sfr"]["value"]
    lc["paved"]["sfr"] = {"value": 0.0}
    lc["bldgs"]["sfr"] = {"value": lc["bldgs"]["sfr"]["value"] + paved_sfr}
    sd_inact = lc["paved"]["storage_drain_params"]
    sd_inact["drain_coef_1"] = {"value": None}
    sd_inact["drain_coef_2"] = None

    cfg = SUEWSConfig.from_dict(raw_inactive)
    df_sd = cfg.sites[0].properties.land_cover.paved.storage_drain_params.to_df_state(
        1, 0
    )
    assert np.isnan(df_sd.loc[1, ("storedrainprm", "(2, 0)")])
    assert np.isnan(df_sd.loc[1, ("storedrainprm", "(3, 0)")])

    df_state = cfg.to_df_state()
    assert np.isnan(df_state.loc[1, ("storedrainprm", "(2, 0)")])
    assert np.isnan(df_state.loc[1, ("storedrainprm", "(3, 0)")])

    sim = SUEWSSimulation()
    sim.update_config(raw_inactive, auto_load_forcing=False)
    assert np.isnan(sim.state_init.loc[1, ("storedrainprm", "(2, 0)")])
    assert np.isnan(sim.state_init.loc[1, ("storedrainprm", "(3, 0)")])


@pytest.mark.parametrize(
    ("name", "start_values", "carried_over"),
    [
        ("dt_since_start", (0.0,), 300.0),
        ("tair_av", (0.0, 273.15), 285.0),
        ("tstep_prev", (0.0, 300.0), 600.0),
        ("l_mod", (0.0,), -120.0),
        ("ustar", (0.0,), 1.0),
        ("ra_h", (0.0,), 40.0),
        ("rb", (0.0,), 5.0),
        ("rs", (0.0,), 80.0),
    ],
)
def test_state_frame_cannot_continue_a_run(name, start_values, carried_over):
    """A state frame starts a run, so it may only hold the value a run starts from."""
    frame = InitialStates().to_df_state(1)
    frame["tstep", "0"] = 300
    for value in start_values:
        frame[name, "0"] = value
        InitialStates.from_df_state(frame, 1)
    frame[name, "0"] = carried_over
    with pytest.raises(ValueError, match=f"^{name} cannot initialise continuation"):
        InitialStates.from_df_state(frame, 1)


def test_submodel_to_df_state_and_multisite_column_contracts():
    """Submodel to_df_state preserves column multiplicity and mixed multi-site ordering."""
    import copy
    from importlib.resources import files

    import numpy as np

    sample_yml = files("supy").joinpath("sample_data", "sample_config.yml")
    raw = yaml.safe_load(sample_yml.read_text(encoding="utf-8"))
    cfg = SUEWSConfig.from_dict(raw)
    site = cfg.sites[0]

    df_roof0 = site.properties.vertical_layers.roofs[0].to_df_state(1, 0, "roof")
    assert list(df_roof0.columns).count(("gridiv", "0")) == 2
    assert df_roof0.shape == (1, 23)
    assert df_roof0.index.name == "grid"
    assert list(df_roof0.columns.names) == ["var", "ind_dim"]

    df_model = cfg.model.to_df_state(1)
    assert list(df_model.columns).count(("gridiv", "0")) == 3
    assert df_model.shape == (1, 34)
    assert df_model.index.name == "grid"
    assert list(df_model.columns.names) == ["var", "ind_dim"]

    for df_named in (
        site.properties.land_cover.paved.to_df_state(1),
        site.properties.land_cover.bldgs.to_df_state(1),
        site.properties.land_cover.water.to_df_state(1),
        site.initial_states.to_df_state(1),
        cfg.to_df_state(),
    ):
        assert df_named.index.name == "grid"
        assert list(df_named.columns.names) == ["var", "ind_dim"]

    for df_veg in (
        site.properties.land_cover.evetr.to_df_state(1),
        site.properties.land_cover.dectr.to_df_state(1),
        site.properties.land_cover.grass.to_df_state(1),
    ):
        assert df_veg.index.name is None
        assert list(df_veg.columns.names) == [None, None]

    df_lc = site.properties.land_cover.to_df_state(1)
    # 562 + gdd_base and sdd_base for each of the three vegetated surfaces,
    # less the 21 AnOHM columns (3 x 7 surfaces) retired in gh#2907.
    assert df_lc.shape == (1, 547)
    assert df_lc.index.name is None
    assert list(df_lc.columns.names) == [None, None]

    df_props = site.properties.to_df_state(1)
    # sw_dn_direct_frac is written by model.physics only (#2690), not by the site;
    # 2752 before the 21 AnOHM columns (gh#2907) and three LUMPS rain columns
    # (gh#3517) were retired.
    assert df_props.shape == (1, 2728)
    assert df_props.index.name is None
    assert list(df_props.columns.names) == [None, None]

    df_site = site.to_df_state(1)
    # gh#243: nine wuday_id placeholders became three seven-slot wu_day_*
    # arrays (2858 - 9 + 21); sw_dn_direct_frac comes from model.physics (#2690);
    # less the 21 AnOHM columns (gh#2907) and three LUMPS rain columns (gh#3517).
    assert df_site.shape == (1, 2844)
    assert df_site.index.name is None
    assert list(df_site.columns.names) == [None, None]

    # Mixed multi-site: site 1 has nlayer=3, site 2 has nlayer=2 and soil_observation=None
    raw_multi = copy.deepcopy(raw)
    site2 = copy.deepcopy(raw["sites"][0])
    site2["gridiv"] = 2
    site2["name"] = "Site2"
    site2["properties"]["soil_observation"] = None
    vl2 = site2["properties"]["vertical_layers"]
    vl2["nlayer"] = {"value": 2}
    vl2["height"] = {"value": [0.0, 10.0, 20.0]}
    for key in ("veg_frac", "veg_scale", "veg_ext", "building_frac", "building_scale"):
        val = vl2[key]
        vl2[key] = {"value": val["value"][:2]} if isinstance(val, dict) else val[:2]
    vl2["roofs"] = vl2["roofs"][:2]
    vl2["walls"] = vl2["walls"][:2]
    site2["initial_states"]["roofs"] = site2["initial_states"]["roofs"][:2]
    site2["initial_states"]["walls"] = site2["initial_states"]["walls"][:2]
    raw_multi["sites"].append(site2)

    df_multi = SUEWSConfig.from_dict(raw_multi).to_df_state()
    assert list(df_multi.index) == [1, 2]
    assert df_multi.index.name == "grid"
    assert list(df_multi.columns.names) == ["var", "ind_dim"]
    assert not df_multi.columns.duplicated().any()
    assert df_multi.loc[1, ("nlayer", "0")] == 3
    assert df_multi.loc[2, ("nlayer", "0")] == 2
    assert pd.notna(df_multi.loc[1, ("height", "(3,)")])
    assert np.isnan(df_multi.loc[2, ("height", "(3,)")])
