"""Rename registries and dual-read helpers (issues #1256, #1321, #1325).

One file for both halves of the rename surface:

* Pydantic field renames (formerly ``test_field_renames.py``):
  - New field names are accessible as Pydantic attributes.
  - Old field names still work via ``@model_validator(mode='before')``.
  - Deprecation warnings are emitted when old names are used.
  - ``to_df_state()`` emits DataFrame columns under legacy names.
  - Providing both old and new names raises ``ValueError``.
  - Category 1 intermediate spellings (Schema 2026.5 shape) still load with
    a deprecation warning via MODELPHYSICS_SUFFIX_RENAMES (#1321).

* DataFrame column renames (formerly ``test_df_column_renames.py``,
  gh#1325 Tier C): the ``ALL_DF_COLUMN_RENAMES`` registry mirroring the
  Pydantic registry, the ``read_df_column`` dual-read helper, and static
  alignment with the Rust ``FIELD_RENAMES`` table.
"""

from __future__ import annotations

import copy
from itertools import combinations
import json
from pathlib import Path
import re
import warnings

import pandas as pd
from pydantic import ValidationError
import pytest
import yaml

from supy._env import trv_supy_module
from supy.data_model.validation.core.yaml_helpers import get_value_safe
from supy.data_model.validation.rules.typed_view import PhysicsView
from supy.util.converter import yaml_upgrade

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE", "C-ROUNDTRIP")]

from supy.data_model.core.df_column_renames import (
    ALL_DF_COLUMN_RENAMES,
    ARCHETYPEPROPERTIES_DF_RENAMES,
    CO2PARAMS_DF_RENAMES,
    DECTRPROPERTIES_DF_RENAMES,
    EVETRPROPERTIES_DF_RENAMES,
    LAIPARAMS_DF_RENAMES,
    MODELPHYSICS_DF_RENAMES,
    SNOWPARAMS_DF_RENAMES,
    STEBBSPROPERTIES_DF_RENAMES,
    SURFACEPROPERTIES_DF_RENAMES,
    VEGETATEDSURFACEPROPERTIES_DF_RENAMES,
    read_df_column,
)
from supy.data_model.core.field_names import (
    BRIDGE_OWNERS,
    bridge_renames,
    folded_leaves,
    unguarded_renames,
)
from supy.data_model import SUEWSConfig
from supy.data_model.core.physics_families import (
    flatten_physics_in_config,
    read_physics_key,
)
from supy.data_model.core.model import ModelPhysics, StebbsPhysics
from supy.data_model.core.human_activity import CO2Params
from supy.data_model.core.site import (
    ArchetypeProperties,
    DectrProperties,
    EvetrProperties,
    LAIParams,
    SnowParams,
    StebbsProperties,
)
from supy.data_model.core.surface import SurfaceProperties

ALL_FIELD_RENAMES = bridge_renames(None)
RAW_YAML_FIELD_RENAMES = unguarded_renames(None)
MODELPHYSICS_RENAMES = bridge_renames("ModelPhysics", own_only=True)
SURFACEPROPERTIES_RENAMES = bridge_renames("SurfaceProperties", own_only=True)
LAIPARAMS_RENAMES = bridge_renames("LAIParams", own_only=True)
VEGETATEDSURFACEPROPERTIES_RENAMES = bridge_renames(
    "VegetatedSurfaceProperties", own_only=True
)
EVETRPROPERTIES_RENAMES = bridge_renames("EvetrProperties", own_only=True)
DECTRPROPERTIES_RENAMES = bridge_renames("DectrProperties", own_only=True)
ARCHETYPEPROPERTIES_RENAMES = bridge_renames(
    "ArchetypeProperties", own_only=True
)
STEBBSPROPERTIES_RENAMES = bridge_renames("StebbsProperties", own_only=True)
SNOWPARAMS_RENAMES = bridge_renames("SnowParams", own_only=True)
CO2PARAMS_RENAMES = bridge_renames("CO2Params", own_only=True)
# Read at the last schema that had the fields: they were retired with AnOHM
# in 2026.6.dev30 (gh#2907), so the current view no longer maps them.
SURFACEPROPERTIES_ANOHM_RENAMES = {
    old: new
    for old, new in unguarded_renames(
        "SurfaceProperties", own_only=True, version="2026.6.dev29"
    ).items()
    if old in {"chanohm", "cpanohm", "kkanohm"}
}


# ===========================================================================
# Pydantic field renames -- formerly test_field_renames.py
# ===========================================================================

# (ModelClass, rename_dict) pairs covering every class that got renames.
_RENAMED_CLASSES = [
    (ModelPhysics, MODELPHYSICS_RENAMES),
    (SurfaceProperties, SURFACEPROPERTIES_RENAMES),
    (LAIParams, LAIPARAMS_RENAMES),
    (EvetrProperties, EVETRPROPERTIES_RENAMES),
    (DectrProperties, DECTRPROPERTIES_RENAMES),
    (SnowParams, SNOWPARAMS_RENAMES),
    (CO2Params, CO2PARAMS_RENAMES),
    (ArchetypeProperties, ARCHETYPEPROPERTIES_RENAMES),
    (StebbsProperties, STEBBSPROPERTIES_RENAMES),
    # VEGETATEDSURFACEPROPERTIES_RENAMES is covered by subclasses EvetrProperties
    # and DectrProperties (both inherit from VegetatedSurfaceProperties).
]


def _unwrap(value):
    """Return underlying value regardless of RefValue wrapping."""
    return getattr(value, "value", value)


class TestRegistryIntegrity:
    def test_all_renames_combines_per_class_dicts(self):
        expected = sum(
            len(bridge_renames(owner, own_only=True)) for owner in BRIDGE_OWNERS
        )
        assert len(ALL_FIELD_RENAMES) == expected

    def test_no_duplicate_new_names(self):
        values = list(ALL_FIELD_RENAMES.values())
        assert len(set(values)) == len(values), "Duplicate new names detected"

    def test_legacy_and_new_sets_disjoint(self):
        """No string can simultaneously be a legacy key and a final name.

        The Rust bridge reverse lookup inverts ``ALL_FIELD_RENAMES`` into
        a ``{new_name: old_name}`` map and the raw-YAML preflight runs the
        forward map recursively. An identifier that plays both roles
        (e.g. ``occupants`` as both the Archetype final name and a
        STEBBS-state legacy key) causes silent value rewrites — gh#1326
        surfaced the failure mode, this test locks it down.
        """
        legacy = set(ALL_FIELD_RENAMES.keys())
        new = set(ALL_FIELD_RENAMES.values())
        overlap = sorted(legacy & new)
        assert not overlap, (
            f"Legacy and new name sets in ALL_FIELD_RENAMES overlap: {overlap}"
        )

    def test_snake_case_outputs(self):
        # gh#1334 retires the STEBBS PascalCase exception — every user-facing
        # YAML field is snake_case throughout.
        for new in ALL_FIELD_RENAMES.values():
            assert new.islower(), f"New name must be lowercase: {new!r}"
            assert "_" in new or new.isalpha(), (
                f"New name expected to be snake_case: {new!r}"
            )


class TestNewNamesAccepted:
    @pytest.mark.parametrize("model_cls, renames", _RENAMED_CLASSES)
    def test_new_names_resolve_to_attributes(self, model_cls, renames):
        stebbs_leaves = folded_leaves("ModelPhysics", "stebbs", own_only=True)
        for new_name in renames.values():
            if new_name in model_cls.model_fields:
                continue
            if (
                model_cls.__name__ == "ModelPhysics"
                and new_name in stebbs_leaves
                and stebbs_leaves[new_name] in StebbsPhysics.model_fields
            ):
                continue
            raise AssertionError(
                f"{model_cls.__name__} missing renamed field {new_name!r}"
            )


class TestCo2Metadata:
    def test_co2_metadata_matches_fortran_units(self):
        expected_units = {
            "emission_co2_point_source": "kg d-1",
            "emission_co2_metabolism_min": "umol s-1",
            "emission_co2_metabolism_max": "umol s-1",
            "emission_heat_metabolism_min": "W",
            "emission_heat_metabolism_max": "W",
            "type_traffic_rate": None,
        }

        for field_name, expected_unit in expected_units.items():
            metadata = CO2Params.model_fields[field_name].json_schema_extra
            assert metadata["unit"] == expected_unit


class TestOldNamesRefused:
    @pytest.mark.parametrize(
        "model_cls, old_name, new_name, sample_value",
        [
            # Fused -> final (Cat 1 + Cat 2+3 consolidated in MODELPHYSICS_RENAMES).
            (ModelPhysics, "netradiationmethod", "net_radiation", 3),
            (ModelPhysics, "setpointmethod", "setpoint", 2),
            # Cat 1 intermediate -> final (MODELPHYSICS_SUFFIX_RENAMES, #1321).
            (ModelPhysics, "net_radiation_method", "net_radiation", 3),
            (ModelPhysics, "rsl_method", "roughness_sublayer", 2),
            (ModelPhysics, "gs_model", "surface_conductance", 2),
            (ModelPhysics, "smd_method", "soil_moisture", 0),
            # dev12 Column D: rcmethod / rc_method / dev11 outer_cap_fraction
            # all resolve to the final `capacitance` (gh#1392 follow-up).
            (ModelPhysics, "rc_method", "capacitance", 1),
            (ModelPhysics, "rcmethod", "capacitance", 1),
            (ModelPhysics, "outer_cap_fraction", "capacitance", 1),
            # Other classes (Cat 1 only).
            (SurfaceProperties, "soildepth", "soil_depth", 150.0),
            (LAIParams, "baset", "base_temperature", 5.0),
            (SnowParams, "crwmax", "water_holding_capacity_max", 0.2),
            (EvetrProperties, "evetreeh", "height_evergreen_tree", 12.0),
            (DectrProperties, "capmax_dec", "capacity_max_deciduous", 90.0),
            # gh#1334 fused + PascalCase legacy + gh#1390 dev7 reorder ->
            # current final names.
            (ArchetypeProperties, "WallextThickness", "thickness_wall_outer", 0.25),
            (ArchetypeProperties, "RoofextDensity", "density_roof_outer", 1900.0),
            (ArchetypeProperties, "WallThickness", "thickness_wall", 0.3),
            (ArchetypeProperties, "WWR", "ratio_window_to_wall", 0.4),
            (ArchetypeProperties, "WallOuterCapFrac", "fraction_heat_capacity_wall_external", 0.6),
            (StebbsProperties, "DHWWaterVolume", "hot_water_volume", 0.25),
            (StebbsProperties, "CoolingSystemCOP", "cooling_system_cop", 3.5),
            (StebbsProperties, "MonthMeanAirTemperature_diffmax", "month_mean_air_temperature_diffmax", 14.0),
            # dev11 -> dev12 STEBBS straggler reorder (gh#1392 follow-up): the
            # dev9-era snake names are accepted and remapped quantity-first.
            (StebbsProperties, "ground_depth", "depth_ground", 3.0),
            (StebbsProperties, "ventilation_rate", "rate_ventilation", 0.5),
            (StebbsProperties, "lighting_power_density", "power_density_lighting", 2.0),
            (StebbsProperties, "month_mean_air_temperature_diffmax", "temperature_air_month_mean_diffmax", 14.0),
            # dev11 -> dev12 Column D alignment (gh#1392 follow-up): the
            # dev9-era snake names are accepted and remapped. Scalar fields
            # only here; the three profile-typed renames are covered by
            # test_column_d_profile_renames_emit_deprecation below.
            # ArchetypeProperties scalar setpoints / powers.
            (ArchetypeProperties, "power_air_heating_max", "max_power_heating_system_air", 8000.0),
            (ArchetypeProperties, "power_water_heating_max", "max_power_heating_system_water", 4000.0),
            (ArchetypeProperties, "temperature_air_heating_setpoint", "setpoint_temperature_heating_air", 19.0),
            (ArchetypeProperties, "temperature_air_cooling_setpoint", "setpoint_temperature_cooling_air", 24.0),
            # StebbsProperties scalars.
            (StebbsProperties, "power_air_cooling_max", "max_power_cooling_system_air", 6000.0),
            (StebbsProperties, "temperature_water_heating_setpoint", "setpoint_temperature_heating_water", 55.0),
            (StebbsProperties, "temperature_water_mains", "temperature_mains_water", 10.0),
            (StebbsProperties, "area_hot_water_tank_surface", "surface_area_hot_water_tank", 2.0),
            (StebbsProperties, "area_hot_water_surface", "surface_area_hot_water", 0.5),
            (StebbsProperties, "rate_hot_water_flow", "rate_flow_hot_water", 0.0),
            (StebbsProperties, "control_daylight", "daylight_control", 1),
            (
                StebbsProperties,
                "convection_coefficient_hot_water_vessel_wall_internal",
                "convection_coefficient_hot_water_tank_vessel_internal",
                7.7,
            ),
            (
                StebbsProperties,
                "convection_coefficient_hot_water_vessel_wall_external",
                "convection_coefficient_hot_water_tank_vessel_external",
                7.7,
            ),
            (SnowParams, "tau_a", "tau_cold_snow", 0.02),
            (SnowParams, "narp_emis_snow", "narp_emissivity_snow", 0.98),
            (SnowParams, "precip_limit", "temperature_rain_snow_threshold", 2.5),
        ],
    )
    def test_old_name_is_refused(
        self, model_cls, old_name, new_name, sample_value
    ):
        """The loader reads only current names: an old one is refused under its own name."""
        with pytest.raises(ValidationError, match=re.escape(old_name)):
            model_cls(**{old_name: sample_value})

    @pytest.mark.parametrize(
        "model_cls, old_name, new_name",
        [
            # dev11 -> dev12 Column D alignment, profile-typed renames. These
            # take default_factory-built profile objects, so we let the field
            # default carry through and only assert the deprecation warning.
            (
                ArchetypeProperties,
                "profile_temperature_air_heating_setpoint",
                "profile_setpoint_temperature_heating_air",
            ),
            (
                ArchetypeProperties,
                "profile_temperature_air_cooling_setpoint",
                "profile_setpoint_temperature_cooling_air",
            ),
            (
                StebbsProperties,
                "profile_hot_water_flow",
                "profile_flow_hot_water",
            ),
        ],
    )
    def test_column_d_profile_old_names_are_refused(
        self, model_cls, old_name, new_name
    ):
        """The three dev12 profile-typed renames are refused under their old names."""
        with pytest.raises(ValidationError, match=re.escape(old_name)):
            model_cls(**{old_name: None})

    def test_new_name_does_not_warn(self):
        with warnings.catch_warnings(record=True) as captured:
            warnings.simplefilter("always", DeprecationWarning)
            ModelPhysics(net_radiation=3)
        messages = [str(w.message) for w in captured if issubclass(w.category, DeprecationWarning)]
        # Allow unrelated Pydantic deprecations; assert none mention our renames.
        assert not any("netradiationmethod" in m for m in messages)
        assert not any("net_radiation_method" in m for m in messages)


class TestStebbsPhysicsFold:
    """gh#1456: the STEBBS physics switches live in the nested model.physics.stebbs block.

    The loader reads only that block: flat switches, the legacy master toggle
    and old leaf names are refused under their own names. The yaml_upgrade
    migrator still folds the flat forms (``test_migrator_folds_flat_physics``).
    """

    def test_nested_block_composes_back_to_legacy_columns(self):
        mp = ModelPhysics(
            stebbs={"enabled": True, "capacitance": {"value": 2}}
        )
        df = mp.to_df_state(grid_id=1)
        assert int(df.loc[1, ("stebbsmethod", "0")]) == 1
        assert int(df.loc[1, ("rcmethod", "0")]) == 2

    def test_disabled_master_composes_to_zero(self):
        mp = ModelPhysics(stebbs={"enabled": False})
        df = mp.to_df_state(grid_id=1)
        assert int(df.loc[1, ("stebbsmethod", "0")]) == 0
        assert _unwrap(mp.stebbs.enabled) is False

    def test_already_nested_passes_through_without_warning(self):
        with warnings.catch_warnings(record=True) as captured:
            warnings.simplefilter("always", DeprecationWarning)
            mp = ModelPhysics(
                stebbs={
                    "enabled": {"value": True},
                    "capacitance": {"value": 1},
                }
            )
        fold_msgs = [
            str(w.message)
            for w in captured
            if issubclass(w.category, DeprecationWarning) and "gh#1456" in str(w.message)
        ]
        assert fold_msgs == [], f"nested form must not warn: {fold_msgs}"
        assert _unwrap(mp.stebbs.enabled) is True
        assert int(_unwrap(mp.stebbs.capacitance)) == 1

    @pytest.mark.parametrize(
        "left,right",
        [
            ("capacitance", "outer_cap_fraction"),
            ("outer_cap_fraction", "rcmethod"),
            ("rcmethod", "rc_method"),
            ("setpoint", "setpointmethod"),
        ],
    )
    def test_duplicate_nested_stebbs_leaf_aliases_are_rejected(self, left, right):
        """An old leaf name in the nested block is refused, beside its current name or not."""
        payload = {
            "stebbs": {
                "enabled": {"value": True},
                left: {"value": 1},
                right: {"value": 2},
            }
        }

        with warnings.catch_warnings():
            warnings.simplefilter("ignore", DeprecationWarning)
            with pytest.raises(ValueError, match=re.escape(right)):
                ModelPhysics(**payload)

    @pytest.mark.parametrize(
        "flat_key",
        ["rcmethod", "capacitance", "outer_cap_fraction"],
    )
    def test_nested_and_flat_stebbs_leaves_are_rejected(self, flat_key):
        """Flat STEBBS leaves beside the nested block are refused under their own names."""
        payload = {
            "stebbs": {
                "enabled": {"value": True},
                "capacitance": {"value": 1},
            },
            flat_key: {"value": 0},
        }

        with warnings.catch_warnings():
            warnings.simplefilter("ignore", DeprecationWarning)
            with pytest.raises(ValueError, match=re.escape(flat_key)):
                ModelPhysics(**payload)

    @pytest.mark.parametrize(
        "flat_key",
        ["rcmethod", "capacitance", "outer_cap_fraction"],
    )
    def test_built_stebbs_object_and_flat_leaves_are_rejected(self, flat_key):
        """A built nested object beside flat STEBBS leaves: the flat leaves are refused."""
        stebbs = StebbsPhysics(
            enabled={"value": True},
            capacitance={"value": 1},
        )

        with warnings.catch_warnings():
            warnings.simplefilter("ignore", DeprecationWarning)
            with pytest.raises(ValueError, match=re.escape(flat_key)):
                ModelPhysics(stebbs=stebbs, **{flat_key: {"value": 0}})

    @pytest.mark.parametrize(
        "left,right",
        [
            ("outer_cap_fraction", "rcmethod"),
            ("outer_cap_fraction", "rc_method"),
            ("capacitance", "rcmethod"),
            ("setpoint", "setpointmethod"),
        ],
    )
    def test_duplicate_flat_stebbs_leaf_aliases_are_rejected(self, left, right):
        """Flat STEBBS leaves are refused under their own names."""
        payload = {
            "stebbs": {"value": 1},
            left: {"value": 1},
            right: {"value": 2},
        }

        with warnings.catch_warnings():
            warnings.simplefilter("ignore", DeprecationWarning)
            with pytest.raises(ValueError, match=re.escape(right)):
                ModelPhysics(**payload)

    def test_malformed_stebbs_mapping_is_rejected(self):
        with pytest.raises(ValueError, match="foo"):
            ModelPhysics(stebbs={"foo": 1})

    @pytest.mark.parametrize("master", [{"value": 1}, {"value": 5}, 1])
    def test_legacy_stebbs_master_toggle_is_refused(self, master):
        """The legacy scalar master toggle is not read; ``suews convert`` folds it."""
        with pytest.raises(ValueError, match="stebbs"):
            ModelPhysics(stebbs=master)

    def test_null_stebbs_master_switch_values_are_rejected(self):
        with pytest.raises(ValueError, match="enabled"):
            ModelPhysics(stebbs={"enabled": {"value": None}})
        with pytest.raises(ValueError, match="enabled"):
            ModelPhysics(stebbs={"enabled": None})

    def test_from_df_state_rejects_invalid_stebbsmethod_code(self):
        df = ModelPhysics().to_df_state(grid_id=1)
        df.loc[1, ("stebbsmethod", "0")] = 99

        with pytest.raises(ValueError, match="Invalid stebbsmethod"):
            ModelPhysics.from_df_state(df, grid_id=1)

    def test_migrator_folds_flat_physics(self):
        """The yaml_upgrade migrator folds flat physics STEBBS keys to nested."""
        from supy.util.converter.yaml_upgrade import _apply_stebbs_physics_fold

        cfg = {
            "model": {
                "physics": {
                    "stebbs": {"value": 2},
                    "outer_cap_fraction": {"value": 1},
                    "setpoint": {"value": 1},
                    "same_albedo_wall": {"value": 1},
                }
            }
        }
        _apply_stebbs_physics_fold(cfg)
        stebbs = cfg["model"]["physics"]["stebbs"]
        # Flat siblings removed from top-level physics; folded under stebbs.
        assert "outer_cap_fraction" not in cfg["model"]["physics"]
        assert "setpoint" not in cfg["model"]["physics"]
        assert stebbs["enabled"] == {"value": True}
        assert stebbs["parameters"] == {"value": 2}
        assert stebbs["capacitance"] == {"value": 1}
        assert stebbs["setpoint"] == {"value": 1}
        assert stebbs["same_albedo_wall"] == {"value": 1}

        cfg_with_ref = {"model": {"physics": {"stebbs": {"value": 1, "ref": {"desc": "toggle"}}}}}
        _apply_stebbs_physics_fold(cfg_with_ref)
        assert cfg_with_ref["model"]["physics"]["stebbs"]["enabled"] == {
            "value": True,
            "ref": {"desc": "toggle"},
        }

        cfg_nested_alias = {
            "model": {
                "physics": {
                    "stebbs": {
                        "enabled": {"value": True},
                        "outer_cap_fraction": {"value": 2},
                        "setpointmethod": {"value": 2},
                    }
                }
            }
        }
        _apply_stebbs_physics_fold(cfg_nested_alias)
        stebbs_alias = cfg_nested_alias["model"]["physics"]["stebbs"]
        assert "outer_cap_fraction" not in stebbs_alias
        assert "setpointmethod" not in stebbs_alias
        assert stebbs_alias["capacitance"] == {"value": 2}
        assert stebbs_alias["setpoint"] == {"value": 2}


class TestConflictDetection:
    def test_both_fused_and_final_raises(self):
        with pytest.raises(ValueError, match="netradiationmethod"):
            ModelPhysics(netradiationmethod=3, net_radiation=2)

    def test_both_cat1_intermediate_and_final_raises(self):
        """Schema 2026.5 spelling next to the current one: the old one is refused (#1321)."""
        with pytest.raises(ValueError, match="net_radiation_method"):
            ModelPhysics(net_radiation_method=3, net_radiation=2)


class TestRawDictCompatibility:
    def test_read_physics_key_accepts_orthogonal_legacy_name(self):
        physics = {"netradiationmethod": {"scheme": "narp", "ldown": "air"}}

        assert read_physics_key(physics, "net_radiation") == 3

    def test_read_physics_key_accepts_storage_heat_owned_qf_axis(self):
        physics = {"storage_heat": {"ohm": {"include_qf": False}}}

        assert read_physics_key(physics, "storage_heat") == 1
        assert read_physics_key(physics, "ohm_inc_qf") == 0

    @pytest.mark.parametrize("storage_key", ["storage_heat_method", "storageheatmethod"])
    def test_read_physics_key_does_not_fold_a_family_under_an_older_name(
        self, storage_key
    ):
        """An older selector spelling is not renamed to ``storage_heat`` (gh#2671).

        Its family form is not a value the fallback can read, so it counts as
        absent; the model check refuses the older spelling itself.
        """
        physics = {storage_key: {"ohm": {"include_qf": False}}}

        assert read_physics_key(physics, "storage_heat") is None
        assert read_physics_key(physics, "ohm_inc_qf") is None

    def test_read_physics_key_rejects_storage_value_plus_nested_qf(self):
        physics = {"storage_heat": {"ohm": {"value": 1, "include_qf": False}}}

        with pytest.raises(ValueError, match="storage_heat\\.ohm.*inner keys"):
            read_physics_key(physics, "storage_heat")

    def test_raw_yaml_archetype_renames_reach_current_names(self):
        assert RAW_YAML_FIELD_RENAMES["WallextThickness"] == "thickness_wall_outer"
        assert RAW_YAML_FIELD_RENAMES["WallThickness"] == "thickness_wall"
        assert (
            RAW_YAML_FIELD_RENAMES["wall_external_emissivity"]
            == "emissivity_wall_external"
        )
        assert RAW_YAML_FIELD_RENAMES["WWR"] == "ratio_window_to_wall"

    def test_public_physics_aliases_are_scoped_to_model_physics(self):
        payload = {
            "model": {"physics": {"leaf_area_index": "modelled", "snow": "disabled"}},
            "sites": [{"properties": {"snow": {"initially": {"value": 0}}}}],
        }

        # The current readable aliases are folded as the loader folds them.
        normalised = flatten_physics_in_config(copy.deepcopy(payload))

        physics = normalised["model"]["physics"]
        assert physics["laimethod"]["value"] == 1
        assert physics["snow_use"]["value"] == 0
        properties = normalised["sites"][0]["properties"]
        assert "snow" in properties
        assert "snow_use" not in properties

    def test_raw_yaml_stebbs_straggler_renames_reach_current_names(self):
        """dev11 -> dev12 STEBBS straggler reorder resolves directly in the ledger."""
        expected = {
            "ground_depth": "depth_ground",
            "ventilation_rate": "rate_ventilation",
            "lighting_power_density": "power_density_lighting",
            "month_mean_air_temperature_diffmax": "temperature_air_month_mean_diffmax",
        }
        for old, new in expected.items():
            assert RAW_YAML_FIELD_RENAMES[old] == new

    def test_raw_yaml_column_d_renames_reach_current_names(self):
        """dev11 -> dev12 Column D alignment resolves in the ledger for STEBBS & Archetype."""
        expected = {
            # Stebbs (10)
            "power_air_cooling_max": "max_power_cooling_system_air",
            "temperature_water_heating_setpoint": "setpoint_temperature_heating_water",
            "temperature_water_mains": "temperature_mains_water",
            "area_hot_water_tank_surface": "surface_area_hot_water_tank",
            "area_hot_water_surface": "surface_area_hot_water",
            "rate_hot_water_flow": "rate_flow_hot_water",
            "profile_hot_water_flow": "profile_flow_hot_water",
            "control_daylight": "daylight_control",
            "convection_coefficient_hot_water_vessel_wall_internal": (
                "convection_coefficient_hot_water_tank_vessel_internal"
            ),
            "convection_coefficient_hot_water_vessel_wall_external": (
                "convection_coefficient_hot_water_tank_vessel_external"
            ),
            # Archetype (6)
            "power_air_heating_max": "max_power_heating_system_air",
            "power_water_heating_max": "max_power_heating_system_water",
            "temperature_air_heating_setpoint": "setpoint_temperature_heating_air",
            "temperature_air_cooling_setpoint": "setpoint_temperature_cooling_air",
            "profile_temperature_air_heating_setpoint": (
                "profile_setpoint_temperature_heating_air"
            ),
            "profile_temperature_air_cooling_setpoint": (
                "profile_setpoint_temperature_cooling_air"
            ),
        }
        for old, new in expected.items():
            assert RAW_YAML_FIELD_RENAMES[old] == new

    def test_raw_yaml_modelphysics_capacitance_rename_reaches_current_name(self):
        """dev12 model.physics rename (outer_cap_fraction -> capacitance) and
        its legacy ancestry (rcmethod / rc_method) resolve in the ledger (gh#1392 Column D).
        """
        for old_key in ("outer_cap_fraction", "rcmethod", "rc_method"):
            assert RAW_YAML_FIELD_RENAMES[old_key] == "capacitance"

    def test_raw_value_reader_accepts_archetype_pre_current_names(self):
        archetype = {
            "WallThickness": {"value": 0.3},
            "wall_external_thickness": {"value": 0.25},
            "wall_reflectivity": {"value": 0.2},
            "WWR": {"value": 0.4},
        }

        assert get_value_safe(archetype, "thickness_wall") == 0.3
        assert get_value_safe(archetype, "thickness_wall_outer") == 0.25
        assert get_value_safe(archetype, "reflectivity_wall_external") == 0.2
        assert get_value_safe(archetype, "ratio_window_to_wall") == 0.4


_SAMPLE_CONFIG = trv_supy_module / "sample_data" / "sample_config.yml"
_ANOHM_FIELDS = ("ch_anohm", "rho_cp_anohm", "k_anohm")
_SURFACE_KEYS = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _sample_config_with_legacy_anohm():
    """Return the sample config as a dict with the fused AnOHM spellings."""
    config = yaml.safe_load(_SAMPLE_CONFIG.read_text(encoding="utf-8"))
    legacy_by_new = {new: old for old, new in SURFACEPROPERTIES_ANOHM_RENAMES.items()}
    for site in config["sites"]:
        land_cover = site["properties"]["land_cover"]
        for surface in _SURFACE_KEYS:
            props = land_cover[surface]
            for old_name in legacy_by_new.values():
                props[old_name] = {"value": 1.0}
    return config


class TestLegacyAnohmNames:
    """Fused AnOHM spellings (gh#1723).

    The loader reads only current names, so ``chanohm`` / ``cpanohm`` /
    ``kkanohm`` are refused under their own names. The fields they renamed to
    were retired with AnOHM in schema 2026.6.dev30 (gh#2907), so the data
    model no longer declares either spelling; the converter drops both when it
    upgrades an older file (``test_anohm_retirement.py``).
    """

    def test_registry_maps_to_retired_fields(self):
        assert set(SURFACEPROPERTIES_ANOHM_RENAMES.values()) == set(_ANOHM_FIELDS)
        assert not set(SURFACEPROPERTIES_ANOHM_RENAMES.values()) & set(
            SurfaceProperties.model_fields
        )
        for old in SURFACEPROPERTIES_ANOHM_RENAMES:
            # Retired with their target: the current loader no longer renames them.
            assert old not in RAW_YAML_FIELD_RENAMES
            # Kept out of the bridge-facing one-to-one registry on purpose.
            assert old not in ALL_FIELD_RENAMES

    def test_yaml_path_refuses_legacy_names(self, tmp_path):
        path_legacy = tmp_path / "legacy_anohm.yml"
        path_legacy.write_text(
            yaml.safe_dump(_sample_config_with_legacy_anohm(), sort_keys=False),
            encoding="utf-8",
        )

        with pytest.raises(ValueError, match="chanohm"):
            SUEWSConfig.from_yaml(path_legacy)

    def test_dict_path_refuses_legacy_names(self):
        with pytest.raises(ValueError, match="kkanohm"):
            SUEWSConfig(**_sample_config_with_legacy_anohm())

    def test_both_spellings_conflict(self):
        with pytest.raises(ValueError, match="chanohm"):
            SurfaceProperties(chanohm=1.0, ch_anohm=2.0)


class TestDataFrameColumnsPreserveLegacyNames:
    """DataFrame column names must stay as the old (fused) names so the Rust /
    Fortran bridge keeps working. Only the Python attribute names change.
    """

    def test_model_physics_columns(self):
        df = ModelPhysics().to_df_state(grid_id=1)
        flat_cols = {col[0] for col in df.columns}
        for old_name in MODELPHYSICS_RENAMES:
            assert old_name in flat_cols, f"Missing legacy column {old_name!r}"

    def test_co2_params_columns(self):
        df = CO2Params().to_df_state(grid_id=1)
        flat_cols = {col[0] for col in df.columns}
        for old_name, new_name in CO2PARAMS_RENAMES.items():
            assert old_name in flat_cols, f"Missing legacy column {old_name!r}"
            assert new_name not in flat_cols, (
                f"Unexpected new-name column {new_name!r} in bridge output"
            )

    def test_lai_params_columns(self):
        df = LAIParams(base_temperature=5.0).to_df_state(grid_id=1, surf_idx=2)
        flat_cols = {col[0] for col in df.columns}
        # LAIPowerCoefficients column is separate; only top-level LAI scalars here.
        for old_name in ("baset", "gddfull", "basete", "sddfull", "laimin", "laimax", "laitype"):
            assert old_name in flat_cols, f"Missing legacy column {old_name!r}"

    def test_snow_params_columns(self):
        df = SnowParams().to_df_state(grid_id=1)
        flat_cols = {col[0] for col in df.columns}
        scalar_old_names = {
            old for old in SNOWPARAMS_RENAMES if old not in {"snowprof_24hr"}
        }
        for old_name in scalar_old_names:
            assert old_name in flat_cols, f"Missing legacy column {old_name!r}"

    def test_archetype_ext_columns(self):
        # The Fortran bridge (src/suews_bridge/src/building_archetype_prm.rs)
        # reads these columns by their pre-gh#1334 spellings; the
        # to_df_state path must preserve them even though the Python
        # attributes are now snake_case (wall_external_thickness etc.).
        df = ArchetypeProperties().to_df_state(grid_id=1)
        flat_cols = {col[0] for col in df.columns}
        for old_name in ARCHETYPEPROPERTIES_RENAMES:
            assert old_name.lower() in flat_cols, (
                f"Missing legacy column {old_name.lower()!r}"
            )
        for old_name, new_name in ARCHETYPEPROPERTIES_RENAMES.items():
            # When lower(old) happens to equal new (e.g. `Occupants` ->
            # `occupants`), the legacy column and the snake_case attribute
            # share a name and there is nothing to check — the legacy
            # assertion above already covered it.
            if old_name.lower() == new_name:
                continue
            assert new_name not in flat_cols, (
                f"Unexpected new-name column {new_name!r} in bridge output"
            )

# ===========================================================================
# DataFrame column renames (gh#1325 Tier C) -- formerly
# test_df_column_renames.py
# ===========================================================================

_SNAKE_CASE_RE = re.compile(r"^[a-z][a-z0-9_]*$")
_RUST_FIELD_RENAMES_PATH = (
    Path(__file__).resolve().parents[2]
    / "src"
    / "suews_bridge"
    / "src"
    / "field_renames.rs"
)


def _rust_field_renames_text() -> str:
    """Return the full text of ``field_renames.rs`` for static alignment checks."""
    return _RUST_FIELD_RENAMES_PATH.read_text(encoding="utf-8")


class TestDfRegistryIntegrity:
    def test_all_renames_combines_per_class_dicts(self):
        expected = (
            len(MODELPHYSICS_DF_RENAMES)
            + len(SURFACEPROPERTIES_DF_RENAMES)
            + len(LAIPARAMS_DF_RENAMES)
            + len(VEGETATEDSURFACEPROPERTIES_DF_RENAMES)
            + len(EVETRPROPERTIES_DF_RENAMES)
            + len(DECTRPROPERTIES_DF_RENAMES)
            + len(ARCHETYPEPROPERTIES_DF_RENAMES)
            + len(STEBBSPROPERTIES_DF_RENAMES)
            + len(SNOWPARAMS_DF_RENAMES)
            + len(CO2PARAMS_DF_RENAMES)
        )
        assert len(ALL_DF_COLUMN_RENAMES) == expected

    def test_no_duplicate_new_names(self):
        values = list(ALL_DF_COLUMN_RENAMES.values())
        assert len(set(values)) == len(values), "Duplicate new DataFrame column names"

    def test_no_duplicate_legacy_names(self):
        keys = list(ALL_DF_COLUMN_RENAMES.keys())
        assert len(set(keys)) == len(keys), "Duplicate legacy DataFrame column names"

    def test_legacy_and_new_sets_disjoint(self):
        """No column can simultaneously be a legacy and a new name."""
        legacy = set(ALL_DF_COLUMN_RENAMES.keys())
        new = set(ALL_DF_COLUMN_RENAMES.values())
        assert legacy.isdisjoint(new), (
            f"Legacy and new DataFrame column name sets overlap: "
            f"{sorted(legacy & new)}"
        )

    def test_snake_case_targets(self):
        """All new DataFrame column names are lowercase snake_case.

        STEBBS ``ArchetypeProperties`` columns are lowercased during
        ``to_df_state`` emission, so the DF registry stores them in
        lowercase -- they satisfy snake_case checks even though the
        Pydantic attribute is PascalCase.
        """
        for legacy, new in ALL_DF_COLUMN_RENAMES.items():
            assert _SNAKE_CASE_RE.match(new), (
                f"New DataFrame column name must be lowercase snake_case: "
                f"{legacy!r} -> {new!r}"
            )


class TestArchetypePropertiesLowercasing:
    """STEBBS DF columns are lowercased during emission; the registry
    mirrors that casing so the helper works against real DataFrames."""

    def test_wall_external_thickness_lowercased(self):
        # gh#1334 -> gh#1390 target is the dev7 reorder
        # (thickness_wall_outer); lowercasing the Pydantic attribute
        # preserves the underscores.
        assert ARCHETYPEPROPERTIES_DF_RENAMES["wallextthickness"] == (
            "thickness_wall_outer"
        )

    def test_all_keys_and_values_lowercase(self):
        for legacy, new in ARCHETYPEPROPERTIES_DF_RENAMES.items():
            assert legacy == legacy.lower()
            assert new == new.lower()


class TestHelperNewName:
    def test_new_name_single_index_returns_series_silently(self):
        df = pd.DataFrame({"net_radiation": [3]})
        with warnings.catch_warnings():
            warnings.simplefilter("error", DeprecationWarning)
            series = read_df_column(df, "net_radiation")
        assert list(series) == [3]

    def test_new_name_multiindex_returns_sub_df_silently(self):
        df = pd.DataFrame({("net_radiation", "0"): [3]})
        df.columns = pd.MultiIndex.from_tuples(df.columns)
        with warnings.catch_warnings():
            warnings.simplefilter("error", DeprecationWarning)
            sub = read_df_column(df, "net_radiation")
        assert sub.iloc[0, 0] == 3


class TestHelperLegacyFallback:
    def test_legacy_name_emits_deprecation_warning(self):
        df = pd.DataFrame({("netradiationmethod", "0"): [3]})
        df.columns = pd.MultiIndex.from_tuples(df.columns)
        with warnings.catch_warnings(record=True) as captured:
            warnings.simplefilter("always", DeprecationWarning)
            sub = read_df_column(df, "net_radiation")
        messages = [
            str(w.message)
            for w in captured
            if issubclass(w.category, DeprecationWarning)
        ]
        assert any(
            "netradiationmethod" in m and "net_radiation" in m for m in messages
        ), f"Expected deprecation warning, got: {messages}"
        assert sub.iloc[0, 0] == 3

    def test_single_index_legacy_fallback(self):
        df = pd.DataFrame({"soildepth": [0.2]})
        with warnings.catch_warnings(record=True) as captured:
            warnings.simplefilter("always", DeprecationWarning)
            series = read_df_column(df, "soil_depth")
        messages = [
            str(w.message)
            for w in captured
            if issubclass(w.category, DeprecationWarning)
        ]
        assert any("soildepth" in m and "soil_depth" in m for m in messages)
        assert list(series) == [0.2]


class TestHelperMissing:
    def test_missing_with_default_returns_default(self):
        df = pd.DataFrame({"unrelated": [1]})
        with warnings.catch_warnings():
            warnings.simplefilter("error", DeprecationWarning)
            result = read_df_column(df, "net_radiation", default=-999)
        assert result == -999

    def test_missing_without_default_raises(self):
        df = pd.DataFrame({"unrelated": [1]})
        with pytest.raises(KeyError, match="net_radiation"):
            read_df_column(df, "net_radiation")


class TestRustBridgeAlignment:
    """Every legacy DataFrame column must appear in the Rust
    ``FIELD_RENAMES`` table so the two name registries stay aligned.

    STEBBS is excluded from the lowercase comparison because the Rust
    table stores the PascalCase Pydantic spelling (``WallextThickness``)
    while the DataFrame registry stores the lowercased DF-column form
    (``wallextthickness``).
    """

    def test_every_non_stebbs_legacy_column_listed_in_rust(self):
        rust_text = _rust_field_renames_text()
        # Both ArchetypeProperties and StebbsProperties DF columns use the
        # lowercased-PascalCase pattern; the Rust table keeps the
        # PascalCase Pydantic spelling, so both are covered by the
        # STEBBS-specific check below.
        stebbs_legacy = set(ARCHETYPEPROPERTIES_DF_RENAMES.keys()) | set(
            STEBBSPROPERTIES_DF_RENAMES.keys()
        )
        missing = []
        for legacy in ALL_DF_COLUMN_RENAMES.keys():
            if legacy in stebbs_legacy:
                continue
            # Rust FIELD_RENAMES entries are `(new_name, legacy_name)`; look
            # for the legacy name surrounded by quotes so substring collisions
            # (e.g. `baset` inside `basete`) don't give a false positive.
            if f'"{legacy}"' not in rust_text:
                missing.append(legacy)
        assert not missing, (
            f"Legacy DataFrame columns absent from Rust field_renames.rs: "
            f"{missing}"
        )

    def test_stebbs_legacy_columns_present_as_pascal_case_in_rust(self):
        rust_text = _rust_field_renames_text()
        missing = []
        for legacy_lower in ARCHETYPEPROPERTIES_DF_RENAMES.keys():
            pascal_match = next(
                (
                    old
                    for old in ARCHETYPEPROPERTIES_RENAMES
                    if old.lower() == legacy_lower
                ),
                None,
            )
            assert pascal_match is not None, (
                f"STEBBS legacy column {legacy_lower!r} has no PascalCase "
                f"source in ARCHETYPEPROPERTIES_RENAMES"
            )
            if f'"{pascal_match}"' not in rust_text:
                missing.append(pascal_match)
        assert not missing, (
            f"STEBBS legacy columns absent from Rust field_renames.rs: "
            f"{missing}"
        )


class TestDev12FinalsResolveToLegacyColumns:
    """The STEBBS / Archetype DF rename maps must key the CURRENT dev12
    final field name to the legacy fused column, not the dev7/dev8
    intermediate. Regression for the Codex P2 gap where the maps were
    derived from the BASE *_RENAMES dicts (PascalCase -> dev7/dev8 snake),
    so ``read_df_column`` could not fall back from a current name to its
    legacy column (gh#1392 Column D).
    """

    def test_archetype_dev12_name_resolves_to_legacy_column(self):
        # max_power_heating_system_air (dev12) <- maxheatingpower (legacy col)
        df = pd.DataFrame({("maxheatingpower", "0"): [8000.0]})
        df.columns = pd.MultiIndex.from_tuples(df.columns)
        with warnings.catch_warnings(record=True) as captured:
            warnings.simplefilter("always", DeprecationWarning)
            sub = read_df_column(df, "max_power_heating_system_air")
        messages = [
            str(w.message)
            for w in captured
            if issubclass(w.category, DeprecationWarning)
        ]
        assert any(
            "maxheatingpower" in m and "max_power_heating_system_air" in m
            for m in messages
        ), f"Expected deprecation warning, got: {messages}"
        assert sub.iloc[0, 0] == 8000.0
        # Registry mapping is the direct assertion of the resolution.
        assert ARCHETYPEPROPERTIES_DF_RENAMES["maxheatingpower"] == (
            "max_power_heating_system_air"
        )

    def test_stebbs_dev12_name_resolves_to_legacy_column(self):
        # max_power_cooling_system_air (dev12) <- maxcoolingpower (legacy col)
        df = pd.DataFrame({("maxcoolingpower", "0"): [6000.0]})
        df.columns = pd.MultiIndex.from_tuples(df.columns)
        with warnings.catch_warnings(record=True) as captured:
            warnings.simplefilter("always", DeprecationWarning)
            sub = read_df_column(df, "max_power_cooling_system_air")
        messages = [
            str(w.message)
            for w in captured
            if issubclass(w.category, DeprecationWarning)
        ]
        assert any(
            "maxcoolingpower" in m and "max_power_cooling_system_air" in m
            for m in messages
        ), f"Expected deprecation warning, got: {messages}"
        assert sub.iloc[0, 0] == 6000.0
        assert STEBBSPROPERTIES_DF_RENAMES["maxcoolingpower"] == (
            "max_power_cooling_system_air"
        )


class TestPydanticRegistryMirror:
    """The DF column rename registry is sourced from the Pydantic
    ``ALL_FIELD_RENAMES`` registry (plus STEBBS lowercasing). If Tier A
    adds a new Pydantic rename that should also rename the DataFrame
    column, this test forces an explicit decision rather than silent drift.
    """

    def test_non_stebbs_df_renames_match_field_renames(self):
        stebbs_legacy = set(ARCHETYPEPROPERTIES_RENAMES.keys()) | set(
            STEBBSPROPERTIES_RENAMES.keys()
        )
        for legacy, new in ALL_FIELD_RENAMES.items():
            if legacy in stebbs_legacy:
                continue
            assert ALL_DF_COLUMN_RENAMES.get(legacy) == new, (
                f"Pydantic rename {legacy!r} -> {new!r} missing or divergent "
                f"in ALL_DF_COLUMN_RENAMES"
            )


# Extracted from origin/master's RAW_YAML_FIELD_RENAMES before retirement;
# independent of the ledger implementation under test. Each list preserves
# insertion order (last alias preferred, then the remaining aliases in order).
_RAW_READER_ALIAS_GROUPS = json.loads(
    (Path(__file__).parents[1] / "fixtures/field_names/raw_reader_alias_order.json")
    .read_text(encoding="utf-8")
)


@pytest.mark.parametrize("canonical,aliases", _RAW_READER_ALIAS_GROUPS.items())
@pytest.mark.parametrize("reverse_input", [False, True])
def test_r2_generic_reader_competing_aliases(canonical, aliases, reverse_input):
    """Freeze every competing pair in the pre-retirement raw reader mapping."""
    priority = [aliases[-1], *aliases[:-1]]
    for first, second in combinations(priority, 2):
        entries = [(first, 17), (second, 29)]
        if reverse_input:
            entries.reverse()
        assert get_value_safe(dict(entries), canonical) == 17, (canonical, first, second)
        assert get_value_safe({canonical: 31, **dict(entries)}, canonical) == 31


@pytest.mark.parametrize("reverse_input", [False, True])
def test_r2_radiation_fallback_prefers_bridge(monkeypatch, reverse_input):
    def unreadable(*args):
        raise ValueError("Exercise the raw fallback")

    monkeypatch.setattr(PhysicsView, "read", unreadable)
    entries = [("netradiationmethod", 1001), ("net_radiation_method", 3)]
    if reverse_input:
        entries.reverse()
    assert PhysicsView(dict(entries)).is_spartacus_enabled


@pytest.mark.parametrize("reverse_input", [False, True])
def test_r2_ehc_migration_prefers_bridge(monkeypatch, reverse_input):
    messages = []
    monkeypatch.setattr(yaml_upgrade, "_log", messages.append)
    entries = [("storageheatmethod", 5), ("storage_heat_method", 1)]
    if reverse_input:
        entries.reverse()
    yaml_upgrade._migrate_2026_6_dev17_to_2026_6_dev18(
        {"model": {"physics": dict(entries)}}
    )
    assert len(messages) == 1
    assert "implicit coupling" in messages[0]
