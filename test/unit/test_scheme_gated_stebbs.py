"""Scheme-gated validation tests for STEBBS and building archetype (#2363, #2348).

Enforces the standing validation principle: STEBBS subordinate physics switches,
``StebbsProperties``, and ``ArchetypeProperties`` constraints are not enforced
while STEBBS is inactive (``stebbs.enabled == False`` / ``stebbsmethod == 0``),
while remaining strictly validated when STEBBS is active (``stebbsmethod != 0``),
on standalone model construction, and after live post-construction activation.
"""

from __future__ import annotations

import copy
from importlib.resources import files
from pathlib import Path
import warnings

import pandas as pd
from pydantic import ValidationError
import pytest
import yaml

from supy import SUEWSSimulation
from supy._run_rust import config_to_engine_yaml
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.model import (
    DEPRECATED_STEBBS_SWITCHES,
    REQUIRED_STEBBS_SWITCHES,
    ModelPhysics,
    RCMethod,
    SameAlbedoWall,
    SetpointMethod,
    StebbsPhysics,
)
from supy.data_model.core.site import ArchetypeProperties, StebbsProperties
from supy.data_model.core.type import RefValue

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.core,
    pytest.mark.contract("C-VALID", "C-EMIT", "C-ROUNDTRIP"),
]

PROJECT_ROOT = Path(__file__).resolve().parents[2]


@pytest.fixture(scope="module")
def sample_dict() -> dict:
    """Load packaged sample configuration (``stebbs.enabled: false``)."""
    text = (
        files("supy")
        .joinpath("sample_data", "sample_config.yml")
        .read_text(encoding="utf-8")
    )
    return yaml.safe_load(text)


def _assert_clean_json_dump(cfg: SUEWSConfig) -> dict:
    """Dump *cfg* in JSON mode and verify no Pydantic serialisation warnings occur."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        dumped = cfg.model_dump(exclude_none=True, mode="json")
    ser_warnings = [
        w for w in caught if "PydanticSerializationUnexpectedValue" in str(w.message)
    ]
    assert not ser_warnings, f"Unexpected serialisation warnings: {ser_warnings}"
    return dumped


def _enable_stebbs(data: dict, *, parameters: int = 1) -> None:
    """Enable STEBBS cleanly on *data* with default or provided parameters."""
    physics = data["model"]["physics"]
    physics.pop("stebbsmethod", None)
    physics.pop("stebbs_method", None)
    physics["stebbs"] = {
        "enabled": True,
        "parameters": parameters,
        "capacitance": 0,
        "setpoint": 0,
        "same_albedo_wall": 0,
        "same_albedo_roof": 0,
        "same_emissivity_wall": 0,
        "same_emissivity_roof": 0,
    }


def _disable_stebbs(data: dict) -> None:
    physics = data["model"]["physics"]
    physics.pop("stebbsmethod", None)
    physics.pop("stebbs_method", None)
    physics["stebbs"] = {
        "enabled": False,
        "parameters": 1,
        "capacitance": 0,
        "setpoint": 0,
        "same_albedo_wall": 0,
        "same_albedo_roof": 0,
        "same_emissivity_wall": 0,
        "same_emissivity_roof": 0,
    }


# =============================================================================
# 1. Inactive STEBBS subordinate physics switches
# =============================================================================


ALL_STEBBS_SWITCHES = REQUIRED_STEBBS_SWITCHES + DEPRECATED_STEBBS_SWITCHES


_RELAXED_SWITCH_VALUES = (
    None,
    {"value": None},
    "TBD",
    {"value": "TBD"},
    "",
    -999,
    {"value": 99},
)
# The ids pytest gave each value under the former stacked parametrisation, so
# the per-switch cases keep their recorded node ids ("<value>-<switch>").
_RELAXED_VALUE_IDS = (
    "None",
    "relaxed_value1",
    "TBD",
    "relaxed_value3",
    "",
    "-999",
    "relaxed_value6",
)
# Each case runs the loader, engine export and both round trips (about 2 CPU
# seconds). Relaxing every switch at once with each value covers every
# (switch, value) pair in seven cases; one case per switch with only that
# switch relaxed (values rotating) keeps each switch's lone relaxation next to
# valid siblings: 13 cases instead of the 42 of the full product. The test
# after it checks each switch's lone null forms by YAML round trip alone.
_STEBBS_RELAX_CASES = [
    pytest.param(tuple(ALL_STEBBS_SWITCHES), value, id=f"all-{value_id}")
    for value, value_id in zip(
        _RELAXED_SWITCH_VALUES,
        ("null", "wrapped-null", "tbd", "wrapped-tbd", "empty", "neg999", "wrapped-99"),
        strict=True,
    )
] + [
    pytest.param(
        (switch_name,),
        _RELAXED_SWITCH_VALUES[i % len(_RELAXED_SWITCH_VALUES)],
        id=f"{_RELAXED_VALUE_IDS[i % len(_RELAXED_VALUE_IDS)]}-{switch_name}",
    )
    for i, switch_name in enumerate(ALL_STEBBS_SWITCHES)
]


def test_stebbs_relax_cases_cover_every_switch_value_pair_and_lone_switch():
    """The 13 cases still relax every switch with every value, and each switch alone once."""
    pairs = set()
    lone = set()
    for case in _STEBBS_RELAX_CASES:
        switch_names, value = case.values
        value_index = _RELAXED_SWITCH_VALUES.index(value)
        pairs.update((name, value_index) for name in switch_names)
        if len(switch_names) == 1:
            lone.add(switch_names[0])
    assert pairs == {
        (name, i)
        for name in ALL_STEBBS_SWITCHES
        for i in range(len(_RELAXED_SWITCH_VALUES))
    }
    assert lone == set(ALL_STEBBS_SWITCHES)
    assert len(_STEBBS_RELAX_CASES) == len(_RELAXED_SWITCH_VALUES) + len(
        ALL_STEBBS_SWITCHES
    )


@pytest.mark.parametrize("switch_names,relaxed_value", _STEBBS_RELAX_CASES)
def test_inactive_stebbs_relaxes_subordinate_switches(
    sample_dict: dict,
    tmp_path: Path,
    switch_names: tuple[str, ...],
    relaxed_value: object,
) -> None:
    """When ``stebbs.enabled`` is False, subordinate switches accept null/placeholder/relaxed values."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    for switch_name in switch_names:
        data["model"]["physics"]["stebbs"][switch_name] = copy.deepcopy(relaxed_value)

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    _assert_clean_json_dump(cfg)
    yaml_text = config_to_engine_yaml(cfg, for_file_output=False)
    assert isinstance(yaml_text, str) and yaml_text

    # YAML round-trip preserves explicit nulls and placeholders without error.
    out_yaml = tmp_path / "stebbs.yml"
    cfg.to_yaml(str(out_yaml))
    reloaded = SUEWSConfig.from_yaml(str(out_yaml))
    reloaded.validate_for_engine()
    for switch_name in switch_names:
        if relaxed_value is None:
            assert getattr(reloaded.model.physics.stebbs, switch_name) is None
        elif isinstance(relaxed_value, dict) and relaxed_value.get("value") is None:
            raw_val = getattr(reloaded.model.physics.stebbs, switch_name)
            assert isinstance(raw_val, RefValue) and raw_val.value is None

    # DataFrame state round-trip succeeds cleanly.
    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    rebuilt.validate_for_engine()
    assert [s.gridiv for s in rebuilt.sites] == [s.gridiv for s in cfg.sites]


@pytest.mark.parametrize("null_form", ["null", "wrapped-null"])
@pytest.mark.parametrize("switch_name", ALL_STEBBS_SWITCHES)
def test_inactive_stebbs_null_switch_survives_yaml_round_trip_alone(
    sample_dict: dict, tmp_path: Path, switch_name: str, null_form: str
) -> None:
    """One null switch among valid siblings comes back null at its own key only.

    The grouped cases above relax every switch together, so a YAML writer that
    restored a null under the wrong switch name would still read back null at
    both keys; here each switch is the only null one, for both null forms.
    """
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"][switch_name] = (
        None if null_form == "null" else {"value": None}
    )
    out_yaml = tmp_path / "stebbs.yml"
    SUEWSConfig.from_dict(data).to_yaml(str(out_yaml))
    stebbs = SUEWSConfig.from_yaml(str(out_yaml)).model.physics.stebbs
    for name in ALL_STEBBS_SWITCHES:
        raw_val = getattr(stebbs, name)
        value = raw_val.value if isinstance(raw_val, RefValue) else raw_val
        if name == switch_name:
            assert value is None, name
            assert isinstance(raw_val, RefValue) == (null_form == "wrapped-null"), name
        else:
            assert value is not None, name


def test_inactive_stebbs_resolves_valid_readable_names_and_skips_same_surface_checks(
    sample_dict: dict,
) -> None:
    """Inactive STEBBS keeps valid readable switch names resolved and skips same_albedo/emissivity checks."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["stebbs"] = {
        "enabled": False,
        "capacitance": "parameterise",
        "setpoint": {"value": "scheduled"},
        "same_albedo_wall": "enabled",
        "same_albedo_roof": 1,
        "same_emissivity_wall": "enabled",
        "same_emissivity_roof": 1,
    }
    # Deliberately introduce mismatched wall/roof albedo & emissivity across layers
    # and against building_archetype -- must NOT fail while STEBBS is disabled.
    vl = data["sites"][0]["properties"]["vertical_layers"]
    vl["walls"][0]["alb"] = {"value": 0.1}
    vl["walls"][1]["alb"] = {"value": 0.9}
    vl["walls"][0]["emis"] = {"value": 0.7}
    vl["walls"][1]["emis"] = {"value": 0.95}
    vl["roofs"][0]["alb"] = {"value": 0.2}
    vl["roofs"][1]["alb"] = {"value": 0.8}
    vl["roofs"][0]["emis"] = {"value": 0.6}
    vl["roofs"][1]["emis"] = {"value": 0.99}

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    stebbs_phys = cfg.model.physics.stebbs
    assert stebbs_phys.capacitance.value == RCMethod.PARAMETERISE
    assert stebbs_phys.setpoint.value == SetpointMethod.SCHEDULED
    assert stebbs_phys.same_albedo_wall.value == SameAlbedoWall.ENABLED


@pytest.mark.parametrize(
    "physics_patch,old_key",
    [
        (
            {"stebbsmethod": 0, "rcmethod": "TBD", "setpointmethod": None},
            "stebbsmethod",
        ),
        (
            {"stebbs": "none", "rcmethod": {"value": "TBD"}, "same_albedo_wall": 1},
            "rcmethod",
        ),
        ({"stebbs": {"value": 0}, "outer_cap_fraction": -999}, "outer_cap_fraction"),
    ],
)
def test_legacy_flat_stebbs_forms_refused(
    sample_dict: dict, physics_patch: dict, old_key: str
) -> None:
    """The loader reads only the nested ``stebbs`` block; flat STEBBS switches are refused."""
    data = copy.deepcopy(sample_dict)
    physics = data["model"]["physics"]
    physics.pop("stebbs", None)
    physics.update(physics_patch)

    with pytest.raises(ValueError, match=old_key):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(
    "physics_patch",
    [
        {"stebbs": {"capacitance": "TBD", "setpoint": None}},
    ],
)
def test_inactive_stebbs_legacy_and_omitted_enabled_forms(
    sample_dict: dict, physics_patch: dict
) -> None:
    """An omitted ``stebbs.enabled`` relaxes subordinate switches."""
    data = copy.deepcopy(sample_dict)
    physics = data["model"]["physics"]
    physics.pop("stebbs", None)
    physics.update(physics_patch)
    # Also mismatch wall albedo so same_albedo_wall=1 proves same-surface is gated.
    data["sites"][0]["properties"]["vertical_layers"]["walls"][0]["alb"] = {
        "value": 0.1
    }
    data["sites"][0]["properties"]["vertical_layers"]["walls"][1]["alb"] = {
        "value": 0.8
    }

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    _assert_clean_json_dump(cfg)
    assert cfg.model.physics.stebbs.enabled == False  # noqa: E712


# =============================================================================
# 2. Inactive STEBBS properties & building_archetype
# =============================================================================


@pytest.mark.parametrize(
    ("mutator", "description"),
    [
        (
            lambda d: d["sites"][0]["properties"].__setitem__("stebbs", None),
            "null properties.stebbs block",
        ),
        (
            lambda d: d["sites"][0]["properties"].pop("stebbs", None),
            "omitted properties.stebbs block",
        ),
        (
            lambda d: d["sites"][0]["properties"].__setitem__(
                "building_archetype", None
            ),
            "null properties.building_archetype block",
        ),
        (
            lambda d: d["sites"][0]["properties"].pop("building_archetype", None),
            "omitted properties.building_archetype block",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].update(
                convection_coefficient_wall_internal=-999.0,
                depth_ground=0.0,
                efficiency_heating_system_air=1.5,
                fraction_convective_heating=-0.2,
                setpoint_temperature_heating_water=150.0,
                internal_shading=3,
                destination_waste_heat=-1,
                volume_hot_water={"value": "TBD"},
                temperature_air_annual_mean="TBD",
                profile_appliance=None,
                profile_flow_hot_water={"value": None},
            ),
            "relaxed/null/placeholder StebbsProperties fields",
        ),
        (
            lambda d: (
                d["sites"][0]["properties"]["stebbs"].__setitem__(
                    "internal_shading", {"value": 1}
                ),
                d["sites"][0]["properties"]["stebbs"].pop(
                    "reduction_factor_shading", None
                ),
            ),
            "internal_shading=1 without reduction_factor_shading when STEBBS off",
        ),
        (
            lambda d: (
                d["sites"][0]["properties"]["stebbs"].__setitem__(
                    "internal_shading", {"value": 2}
                ),
                d["sites"][0]["properties"]["stebbs"].pop(
                    "temperature_threshold_shading", None
                ),
                d["sites"][0]["properties"]["stebbs"].pop(
                    "radiation_threshold_shading", None
                ),
            ),
            "internal_shading=2 without thresholds when STEBBS off",
        ),
        (
            lambda d: d["sites"][0]["properties"]["building_archetype"].update(
                archetype_height=-10.0,
                thickness_wall=0.0,
                ratio_window_to_wall=1.8,
                occupants=-5,
                setpoint_temperature_heating_air=45.0,
                setpoint_temperature_cooling_air=5.0,
                area_footprint={"value": "TBD"},
                hhs0={"value": None},
                age_0_4=-0.5,
                age_65plus={"value": "TBD"},
                profile_metabolism=None,
                profile_setpoint_temperature_heating_air={"value": None},
            ),
            "relaxed/null/placeholder ArchetypeProperties fields",
        ),
        (
            # The loader reads only current names, so the renamed field is
            # given under its current name (formerly ``DHWWaterVolume``).
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "volume_hot_water", -999.0
            ),
            "renamed StebbsProperties field with sentinel",
        ),
    ],
)
def test_inactive_stebbs_relaxes_properties_and_archetype(
    sample_dict: dict, tmp_path: Path, mutator, description: str
) -> None:
    """When STEBBS is inactive, relaxed/null/placeholder STEBBS and archetype blocks load and export."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    mutator(data)

    with warnings.catch_warnings():
        warnings.simplefilter("ignore", DeprecationWarning)
        cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    _assert_clean_json_dump(cfg)
    yaml_text = config_to_engine_yaml(cfg, for_file_output=False)
    assert isinstance(yaml_text, str) and yaml_text, description

    # YAML round-trip
    out_yaml = tmp_path / "inactive_stebbs.yml"
    cfg.to_yaml(str(out_yaml))
    reloaded = SUEWSConfig.from_yaml(str(out_yaml))
    reloaded.validate_for_engine()

    # df_state round-trip
    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    rebuilt.validate_for_engine()
    assert [s.gridiv for s in rebuilt.sites] == [s.gridiv for s in cfg.sites], (
        description
    )


def test_inactive_stebbs_preserves_explicit_null_blocks_across_yaml_roundtrip(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Explicit ``properties.stebbs: null`` and ``building_archetype: null`` survive ``to_yaml``."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"]["stebbs"] = None
    data["sites"][0]["properties"]["building_archetype"] = None

    cfg = SUEWSConfig.from_dict(data)
    assert cfg.sites[0].properties.stebbs is None
    assert cfg.sites[0].properties.building_archetype is None

    out_yaml = tmp_path / "null_blocks.yml"
    cfg.to_yaml(str(out_yaml))
    reloaded = SUEWSConfig.from_yaml(str(out_yaml))
    assert reloaded.sites[0].properties.stebbs is None
    assert reloaded.sites[0].properties.building_archetype is None


# =============================================================================
# 3. Structural / non-finite / master-switch invariants stay strictly enforced
# =============================================================================


@pytest.mark.parametrize(
    ("mutator", "pattern"),
    [
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__("enabled", None),
            r"enabled",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__(
                "enabled", {"value": None}
            ),
            r"enabled",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__("parameters", None),
            r"parameters",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__(
                "capacitance", float("nan")
            ),
            r"capacitance",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__(
                "setpoint", {"value": float("inf")}
            ),
            r"setpoint",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__(
                "capacitance", [1, 2]
            ),
            r"capacitance",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "depth_ground", float("nan")
            ),
            r"depth_ground",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "fraction_convective_heating", {"value": float("inf")}
            ),
            r"fraction_convective_heating",
        ),
        (
            lambda d: d["sites"][0]["properties"]["building_archetype"].__setitem__(
                "thickness_wall", {"value": float("nan")}
            ),
            r"thickness_wall",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "deep_soil_temperature", {"value": 99.0}
            ),
            r"deep_soil_temperature is not an input",
        ),
    ],
)
def test_inactive_stebbs_still_rejects_master_nulls_nonfinite_and_structural_errors(
    sample_dict: dict, mutator, pattern: str
) -> None:
    """Master-switch nulls, NaN/Inf, container shapes, and deep_soil_temperature mismatches always fail."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    mutator(data)

    with pytest.raises(ValueError, match=pattern):
        SUEWSConfig.from_dict(data)


# =============================================================================
# 4. Active STEBBS (stebbsmethod 1 and 2) remains strictly validated
# =============================================================================


@pytest.mark.parametrize("parameters", [1, 2])
@pytest.mark.parametrize(
    ("mutator", "pattern"),
    [
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__("capacitance", None),
            r"capacitance",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__(
                "capacitance", {"value": None}
            ),
            r"capacitance",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__("capacitance", "TBD"),
            r"capacitance",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__("setpoint", -999),
            r"setpoint",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__(
                "same_albedo_wall", "TBD"
            ),
            r"same_albedo_wall",
        ),
        (
            lambda d: d["sites"][0]["properties"].__setitem__("stebbs", None),
            r"stebbs",
        ),
        (
            lambda d: d["sites"][0]["properties"].__setitem__(
                "building_archetype", None
            ),
            r"building_archetype|archetype_name",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "depth_ground", -1.0
            ),
            r"depth_ground",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "depth_ground", "TBD"
            ),
            r"depth_ground",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "internal_shading", 3
            ),
            r"internal_shading",
        ),
        (
            lambda d: (
                d["sites"][0]["properties"]["stebbs"].__setitem__(
                    "internal_shading", 1
                ),
                d["sites"][0]["properties"]["stebbs"].pop(
                    "reduction_factor_shading", None
                ),
            ),
            r"reduction_factor_shading",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "destination_waste_heat", 2
            ),
            r"destination_waste_heat",
        ),
        (
            lambda d: d["sites"][0]["properties"]["building_archetype"].__setitem__(
                "thickness_wall", -0.5
            ),
            r"thickness_wall",
        ),
        (
            lambda d: d["sites"][0]["properties"]["building_archetype"].__setitem__(
                "ratio_window_to_wall", 1.5
            ),
            r"ratio_window_to_wall",
        ),
        (
            lambda d: d["sites"][0]["properties"]["building_archetype"].__setitem__(
                "hhs0", {"value": None}
            ),
            r"hhs0",
        ),
    ],
)
def test_active_stebbs_enforces_strict_validation(
    sample_dict: dict, parameters: int, mutator, pattern: str
) -> None:
    """When STEBBS is active (parameters=1 or 2), all switch/property/archetype rules remain strict."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    mutator(data)

    with pytest.raises(ValueError, match=pattern):
        SUEWSConfig.from_dict(data)


def test_active_stebbs_same_albedo_and_emissivity_checks_remain_strict(
    sample_dict: dict,
) -> None:
    """When STEBBS is active, ``same_albedo_*`` / ``same_emissivity_*`` mismatches are rejected."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=1)
    data["model"]["physics"]["stebbs"]["same_albedo_wall"] = 1
    data["sites"][0]["properties"]["vertical_layers"]["walls"][0]["alb"] = {
        "value": 0.1
    }
    data["sites"][0]["properties"]["vertical_layers"]["walls"][1]["alb"] = {
        "value": 0.8
    }

    with pytest.raises(ValueError, match="all walls albedo values must be identical"):
        SUEWSConfig.from_dict(data)


# =============================================================================
# 5. Standalone construction & explicit StebbsPhysics(enabled=False)
# =============================================================================


def test_standalone_models_remain_strict() -> None:
    """Standalone construction without inactive STEBBS context stays strictly validated."""
    with pytest.raises(ValidationError):
        StebbsPhysics(capacitance="TBD")
    with pytest.raises(ValidationError):
        StebbsPhysics(enabled=True, capacitance="TBD")
    with pytest.raises(ValidationError):
        StebbsProperties(depth_ground=-1.0)
    with pytest.raises(ValidationError):
        StebbsProperties(internal_shading=1)
    with pytest.raises(ValidationError):
        ArchetypeProperties(thickness_wall=-1.0)
    with pytest.raises(ValidationError):
        ArchetypeProperties(hhs0={"value": None})

    # Explicit enabled=False on StebbsPhysics / ModelPhysics relaxes subordinate switches.
    sp_off = StebbsPhysics(enabled=False, capacitance="TBD", setpoint=None)
    assert sp_off.enabled is False
    assert sp_off.capacitance == "TBD"
    assert sp_off.setpoint is None

    mp_off = ModelPhysics(stebbs={"enabled": False, "capacitance": "TBD"})
    assert mp_off.stebbs.capacitance == "TBD"


# =============================================================================
# 6. Live post-construction transitions, RefValue guards, and deep-copy isolation
# =============================================================================


@pytest.mark.parametrize("parameters", [1, 2])
@pytest.mark.parametrize(
    ("setup_inactive", "pattern"),
    [
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__("capacitance", "TBD"),
            r"capacitance",
        ),
        (
            lambda d: d["model"]["physics"]["stebbs"].__setitem__(
                "setpoint", {"value": None}
            ),
            r"setpoint",
        ),
        (
            lambda d: d["sites"][0]["properties"].__setitem__("stebbs", None),
            r"stebbs",
        ),
        (
            lambda d: d["sites"][0]["properties"].__setitem__(
                "building_archetype", None
            ),
            r"building_archetype|archetype_name",
        ),
        (
            lambda d: d["sites"][0]["properties"]["stebbs"].__setitem__(
                "depth_ground", -5.0
            ),
            r"depth_ground",
        ),
        (
            lambda d: (
                d["sites"][0]["properties"]["stebbs"].__setitem__(
                    "internal_shading", 1
                ),
                d["sites"][0]["properties"]["stebbs"].pop(
                    "reduction_factor_shading", None
                ),
            ),
            r"reduction_factor_shading",
        ),
        (
            lambda d: d["sites"][0]["properties"]["building_archetype"].__setitem__(
                "thickness_wall", -2.0
            ),
            r"thickness_wall",
        ),
        (
            lambda d: d["sites"][0]["properties"]["building_archetype"].__setitem__(
                "hhs0", {"value": None}
            ),
            r"hhs0",
        ),
    ],
)
def test_live_inactive_to_active_transition_rejects_relaxed_values(
    sample_dict: dict, parameters: int, setup_inactive, pattern: str
) -> None:
    """Flipping ``stebbs.enabled`` False -> True blocks engine handoff on previously relaxed values."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"]["parameters"] = parameters
    setup_inactive(data)

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()

    # Activate STEBBS in-place and verify validate_for_engine / to_df_state / engine YAML reject.
    cfg.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match=pattern):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match=pattern):
        cfg.to_df_state()
    with pytest.raises(ValueError, match=pattern):
        config_to_engine_yaml(cfg, for_file_output=False)


def test_live_refvalue_guard_and_deepcopy_isolation(sample_dict: dict) -> None:
    """Live ``RefValue.value = None`` respects parent ``stebbs.enabled`` and isolates deep copies."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"]["capacitance"] = {"value": 0}
    data["sites"][0]["properties"]["building_archetype"]["hhs0"] = {"value": 0.0}

    cfg = SUEWSConfig.from_dict(data)
    cloned = copy.deepcopy(cfg)

    # While inactive on original, in-place RefValue.value = None succeeds.
    cfg.model.physics.stebbs.capacitance.value = None
    cfg.sites[0].properties.building_archetype.hhs0.value = None
    cfg.validate_for_engine()

    # Activating STEBBS on the deep copy does NOT affect the original, and blocks null on the copy.
    cloned.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="capacitance"):
        cloned.model.physics.stebbs.capacitance.value = None
    with pytest.raises(ValueError, match="hhs0"):
        cloned.sites[0].properties.building_archetype.hhs0.value = None

    # Original remains inactive and valid.
    cfg.validate_for_engine()

    # Reset relaxed capacitance/hhs0, then replace site.properties.stebbs via dict
    # to confirm dict assignment inherits parent STEBBS state and fails on activation.
    cfg.model.physics.stebbs.capacitance = 0
    cfg.sites[0].properties.building_archetype.hhs0 = 0.0
    cfg.sites[0].properties.stebbs = {"depth_ground": -5.0}
    assert cfg.sites[0].properties.stebbs.depth_ground == -5.0
    cfg.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="depth_ground"):
        cfg.validate_for_engine()


def test_inactive_numeric_strings_preserve_numeric_values_before_and_after_activation(
    sample_dict: dict,
) -> None:
    """Quoted numeric strings remain numeric when inactive and in engine YAML after activation."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"]["stebbs"]["temperature_air_annual_mean"] = "12.5"
    data["sites"][0]["properties"]["stebbs"]["depth_ground"] = "4.5"
    data["sites"][0]["properties"]["stebbs"]["internal_shading"] = "1"

    cfg = SUEWSConfig.from_dict(data)
    stebbs = cfg.sites[0].properties.stebbs
    assert stebbs.temperature_air_annual_mean == 12.5
    assert isinstance(stebbs.temperature_air_annual_mean, float)
    assert stebbs.deep_soil_temperature == 12.5
    assert stebbs.depth_ground == 4.5
    assert isinstance(stebbs.depth_ground, float)
    assert stebbs.internal_shading == 1
    assert isinstance(stebbs.internal_shading, int)

    engine_yaml_inactive = yaml.safe_load(
        config_to_engine_yaml(cfg, for_file_output=False)
    )
    assert (
        engine_yaml_inactive["sites"][0]["properties"]["stebbs"][
            "temperature_air_annual_mean"
        ]
        == 12.5
    )

    # Even if a numeric string is bypassed onto an inactive RefValue before live activation,
    # active revalidation syncs the coerced numeric value back onto the live config and YAML.
    object.__setattr__(stebbs, "depth_ground", RefValue(value="4.5"))
    stebbs.model_fields_set.add("depth_ground")
    cfg.model.physics.stebbs.enabled = True
    cfg.validate_for_engine()
    assert stebbs.depth_ground.value == 4.5
    assert isinstance(stebbs.depth_ground.value, float)
    engine_yaml_active = yaml.safe_load(
        config_to_engine_yaml(cfg, for_file_output=False)
    )
    emitted_depth = engine_yaml_active["sites"][0]["properties"]["stebbs"][
        "depth_ground"
    ]
    emitted_val = (
        emitted_depth["value"] if isinstance(emitted_depth, dict) else emitted_depth
    )
    assert emitted_val == 4.5
    assert isinstance(emitted_val, float)


@pytest.mark.parametrize("parameters", [1, 2])
@pytest.mark.parametrize(
    ("section", "field_name"),
    [
        ("stebbs", "depth_ground"),
        ("stebbs", "convection_coefficient_roof_internal"),
        ("stebbs", "convection_coefficient_roof_external"),
        ("building_archetype", "thickness_roof"),
    ],
)
def test_active_stebbs_rejects_consumed_nulls_for_both_parameter_sources(
    sample_dict: dict, parameters: int, section: str, field_name: str
) -> None:
    """Consumed STEBBS/roof null parameters are rejected for both parameters=1 and 2."""
    # Direct active construction
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    data["sites"][0]["properties"][section][field_name] = None
    with pytest.raises((ValidationError, ValueError), match=field_name):
        SUEWSConfig.from_dict(data)

    # Inactive load -> live False -> True activation
    inactive = copy.deepcopy(sample_dict)
    _disable_stebbs(inactive)
    inactive["model"]["physics"]["stebbs"]["parameters"] = parameters
    inactive["sites"][0]["properties"][section][field_name] = None
    cfg = SUEWSConfig.from_dict(inactive)
    cfg.validate_for_engine()
    cfg.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match=field_name):
        cfg.validate_for_engine()


def test_active_stebbs_capacitance_dependent_nulls_rejected(sample_dict: dict) -> None:
    """Active capacitance=1/2 rejects null roof-fraction / outer-layer parameters."""
    data_rc1 = copy.deepcopy(sample_dict)
    _enable_stebbs(data_rc1, parameters=1)
    data_rc1["model"]["physics"]["stebbs"]["capacitance"] = 1
    data_rc1["sites"][0]["properties"]["building_archetype"][
        "fraction_heat_capacity_roof_external"
    ] = None
    with pytest.raises(
        (ValidationError, ValueError), match="fraction_heat_capacity_roof_external"
    ):
        SUEWSConfig.from_dict(data_rc1)

    data_rc2 = copy.deepcopy(sample_dict)
    _enable_stebbs(data_rc2, parameters=2)
    data_rc2["model"]["physics"]["stebbs"]["capacitance"] = 2
    data_rc2["sites"][0]["properties"]["building_archetype"]["thickness_roof_outer"] = (
        None
    )
    with pytest.raises((ValidationError, ValueError), match="thickness_roof_outer"):
        SUEWSConfig.from_dict(data_rc2)


@pytest.mark.parametrize(
    ("section", "profile_field"),
    [
        ("stebbs", "profile_flow_hot_water"),
        ("building_archetype", "profile_metabolism"),
    ],
)
def test_inactive_ten_minute_profile_slot_placeholders_roundtrip_and_reject_on_activation(
    sample_dict: dict, tmp_path: Path, section: str, profile_field: str
) -> None:
    """Inactive 10-minute profiles accept placeholder slot strings, keep key checks, and fail on activation."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    profile = {
        "working_day": {str(i): (0.0 if i != 1 else "TBD") for i in range(1, 145)},
        "holiday": {str(i): (0.0 if i != 2 else "0.25") for i in range(1, 145)},
    }
    data["sites"][0]["properties"][section][profile_field] = profile

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    prof_obj = getattr(cfg.sites[0].properties, section)
    stored_prof = getattr(prof_obj, profile_field)
    assert stored_prof.working_day["1"] == "TBD"
    assert stored_prof.holiday["2"] == 0.25

    yaml_path = tmp_path / f"inactive_{profile_field}.yml"
    cfg.to_yaml(yaml_path)
    reloaded = SUEWSConfig.from_yaml(yaml_path)
    reloaded_prof = getattr(
        getattr(reloaded.sites[0].properties, section), profile_field
    )
    assert reloaded_prof.working_day["1"] == "TBD"
    assert reloaded_prof.holiday["2"] == 0.25

    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    rebuilt_prof = getattr(getattr(rebuilt.sites[0].properties, section), profile_field)
    assert rebuilt_prof.working_day["1"] == "TBD"

    # Flipping enabled -> True rejects the placeholder slot inside the 10-minute profile.
    cfg.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match=profile_field):
        cfg.validate_for_engine()

    # Non-finite values and invalid keys inside inactive profiles remain rejected.
    bad_nan = copy.deepcopy(data)
    bad_nan["sites"][0]["properties"][section][profile_field]["working_day"]["1"] = (
        "nan"
    )
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(bad_nan)

    bad_key = copy.deepcopy(data)
    bad_key["sites"][0]["properties"][section][profile_field]["working_day"]["145"] = (
        "TBD"
    )
    with pytest.raises(
        (ValidationError, ValueError), match="Invalid 10-minute profile"
    ):
        SUEWSConfig.from_dict(bad_key)


def test_standalone_stebbs_physics_refvalue_guard_tracks_enabled_mutations() -> None:
    """Standalone StebbsPhysics updates subordinate RefValue guards on enabled toggles."""
    phys = StebbsPhysics(enabled=False, capacitance={"value": 0})
    phys.enabled = True
    with pytest.raises(ValueError, match="capacitance"):
        phys.capacitance.value = None

    phys.enabled = False
    phys.capacitance.value = None
    assert phys.capacitance.value is None


def test_to_yaml_preserves_ref_metadata_on_inactive_null_refvalues(
    sample_dict: dict, tmp_path: Path
) -> None:
    """YAML null restoration preserves RefValue ``ref`` metadata across switches, stebbs, and archetype."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"]["capacitance"] = {
        "value": None,
        "ref": {"desc": "switch estimate"},
    }
    data["sites"][0]["properties"]["stebbs"]["volume_hot_water"] = {
        "value": None,
        "ref": {"desc": "site estimate"},
    }
    data["sites"][0]["properties"]["building_archetype"]["hhs0"] = {
        "value": None,
        "ref": {"desc": "archetype estimate"},
    }

    cfg = SUEWSConfig.from_dict(data)
    yaml_path = tmp_path / "null_ref_metadata.yml"
    cfg.to_yaml(yaml_path)
    dumped = yaml.safe_load(yaml_path.read_text(encoding="utf-8"))
    assert dumped["model"]["physics"]["stebbs"]["capacitance"] == {
        "value": None,
        "ref": {"desc": "switch estimate"},
    }
    assert dumped["sites"][0]["properties"]["stebbs"]["volume_hot_water"] == {
        "value": None,
        "ref": {"desc": "site estimate"},
    }
    assert dumped["sites"][0]["properties"]["building_archetype"]["hhs0"] == {
        "value": None,
        "ref": {"desc": "archetype estimate"},
    }

    reloaded = SUEWSConfig.from_yaml(yaml_path)
    assert reloaded.model.physics.stebbs.capacitance.value is None
    assert reloaded.model.physics.stebbs.capacitance.ref.desc == "switch estimate"
    assert reloaded.sites[0].properties.stebbs.volume_hot_water.value is None
    assert (
        reloaded.sites[0].properties.stebbs.volume_hot_water.ref.desc == "site estimate"
    )
    assert reloaded.sites[0].properties.building_archetype.hhs0.value is None
    assert (
        reloaded.sites[0].properties.building_archetype.hhs0.ref.desc
        == "archetype estimate"
    )


@pytest.mark.parametrize(
    "field_name",
    [
        "temperature_air_annual_mean",
        "temperature_air_month_mean_diffmax",
        "temperature_air_indoor_initial",
    ],
)
@pytest.mark.parametrize("bad_value", ["TBD", None])
def test_ehc_implicit_and_dyohm_protect_shared_stebbs_temperatures_when_stebbs_off(
    sample_dict: dict, field_name: str, bad_value
) -> None:
    """EHC implicit (5, coupling=1) and DyOHM (6) keep shared STEBBS temperatures strict."""
    # EHC implicit consumes all three boundary temperatures even with STEBBS off.
    data_ehc = copy.deepcopy(sample_dict)
    _disable_stebbs(data_ehc)
    data_ehc["model"]["physics"]["storage_heat"] = 5
    data_ehc["model"]["physics"]["ehc_surface_coupling"] = 1
    data_ehc["sites"][0]["properties"]["stebbs"][field_name] = bad_value
    with pytest.raises((ValidationError, ValueError), match=field_name):
        SUEWSConfig.from_dict(data_ehc)

    # Pure-STEBBS fields (depth_ground, building_archetype) remain relaxed under EHC implicit.
    data_ehc_pure = copy.deepcopy(sample_dict)
    _disable_stebbs(data_ehc_pure)
    data_ehc_pure["model"]["physics"]["storage_heat"] = 5
    data_ehc_pure["model"]["physics"]["ehc_surface_coupling"] = 1
    data_ehc_pure["sites"][0]["properties"]["stebbs"]["depth_ground"] = "TBD"
    data_ehc_pure["sites"][0]["properties"]["building_archetype"] = None
    cfg_ehc_pure = SUEWSConfig.from_dict(data_ehc_pure)
    assert cfg_ehc_pure.sites[0].properties.stebbs.depth_ground == "TBD"
    assert cfg_ehc_pure.sites[0].properties.building_archetype is None

    # EHC explicit (coupling=0) relaxes all three temperatures when STEBBS is off.
    data_ehc_exp = copy.deepcopy(sample_dict)
    _disable_stebbs(data_ehc_exp)
    data_ehc_exp["model"]["physics"]["storage_heat"] = 5
    data_ehc_exp["model"]["physics"]["ehc_surface_coupling"] = 0
    data_ehc_exp["sites"][0]["properties"]["stebbs"][field_name] = bad_value
    cfg_exp = SUEWSConfig.from_dict(data_ehc_exp)
    assert getattr(cfg_exp.sites[0].properties.stebbs, field_name) == bad_value

    # DyOHM (6) consumes temperature_air_annual_mean even with STEBBS off.
    if field_name == "temperature_air_annual_mean":
        data_dyohm = copy.deepcopy(sample_dict)
        _disable_stebbs(data_dyohm)
        data_dyohm["model"]["physics"]["storage_heat"] = 6
        data_dyohm["sites"][0]["properties"]["stebbs"][field_name] = bad_value
        with pytest.raises((ValidationError, ValueError), match=field_name):
            SUEWSConfig.from_dict(data_dyohm)


def test_live_master_switch_assignments_normalised_and_validated(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Live assignments to ``stebbs.enabled`` and ``stebbs.parameters`` validate consistently."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"]["capacitance"] = "TBD"

    cfg = SUEWSConfig.from_dict(data)
    cfg.model.physics.stebbs.enabled = "false"
    assert cfg.model.physics.stebbs.enabled is False
    df_state = cfg.to_df_state()
    assert int(df_state.loc[1, ("stebbsmethod", "0")]) == 0

    with pytest.raises((ValidationError, ValueError)):
        cfg.model.physics.stebbs.parameters = 99
    with pytest.raises((ValidationError, ValueError)):
        cfg.model.physics.stebbs.enabled = "bogus"

    # Even if bypassed with object.__setattr__, engine/YAML/DataFrame export rejects parameters=99.
    object.__setattr__(cfg.model.physics.stebbs, "parameters", 99)
    with pytest.raises(ValueError, match="stebbs"):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match="stebbs"):
        cfg.to_yaml(tmp_path / "bad_master.yml")
    with pytest.raises(ValueError, match="STEBBS"):
        cfg.to_df_state()


@pytest.mark.parametrize("parameters", [1, 2])
@pytest.mark.parametrize(
    ("section", "profile_field"),
    [
        ("stebbs", "profile_flow_hot_water"),
        ("building_archetype", "profile_metabolism"),
    ],
)
@pytest.mark.parametrize("bad_slot", [None, float("nan"), float("inf")])
def test_active_stebbs_rejects_null_and_non_finite_ten_minute_profile_slots(
    sample_dict: dict, parameters: int, section: str, profile_field: str, bad_slot
) -> None:
    """Active STEBBS rejects null and non-finite 10-minute profile slots for parameters=1 and 2."""
    profile = {
        "working_day": {str(i): (0.0 if i != 1 else bad_slot) for i in range(1, 145)},
        "holiday": {str(i): 0.0 for i in range(1, 145)},
    }
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    data["sites"][0]["properties"][section][profile_field] = copy.deepcopy(profile)
    with pytest.raises((ValidationError, ValueError), match=profile_field):
        SUEWSConfig.from_dict(data)

    if bad_slot is None:
        # Inactive load -> live activation must also reject null profile slots.
        inactive = copy.deepcopy(sample_dict)
        _disable_stebbs(inactive)
        inactive["model"]["physics"]["stebbs"]["parameters"] = parameters
        inactive["sites"][0]["properties"][section][profile_field] = copy.deepcopy(
            profile
        )
        cfg = SUEWSConfig.from_dict(inactive)
        cfg.validate_for_engine()
        cfg.model.physics.stebbs.enabled = True
        with pytest.raises(ValueError, match=profile_field):
            cfg.validate_for_engine()


def test_inactive_multi_site_null_ten_minute_profile_slots_roundtrip_df_state(
    sample_dict: dict,
) -> None:
    """Multi-site df_state round-trip preserves inactive None profile slots despite pandas NaN."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    site1 = copy.deepcopy(data["sites"][0])
    site2 = copy.deepcopy(data["sites"][0])
    site1["name"] = "Site1"
    site1["gridiv"] = 1
    site2["name"] = "Site2"
    site2["gridiv"] = 2
    site1["properties"]["stebbs"]["profile_flow_hot_water"] = {
        "working_day": {str(i): (None if i == 1 else 0.0) for i in range(1, 145)},
        "holiday": {str(i): 0.0 for i in range(1, 145)},
    }
    site2["properties"]["stebbs"]["profile_flow_hot_water"] = {
        "working_day": {str(i): 0.0 for i in range(1, 145)},
        "holiday": {str(i): 0.0 for i in range(1, 145)},
    }
    data["sites"] = [site1, site2]

    cfg = SUEWSConfig.from_dict(data)
    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    assert (
        rebuilt.sites[0].properties.stebbs.profile_flow_hot_water.working_day["1"]
        is None
    )
    assert (
        rebuilt.sites[1].properties.stebbs.profile_flow_hot_water.working_day["1"]
        == 0.0
    )


def test_to_yaml_rejects_relaxed_values_after_live_stebbs_activation(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Activating STEBBS in-place prevents ``to_yaml()`` from exporting relaxed/null values."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"]["capacitance"] = None

    cfg = SUEWSConfig.from_dict(data)
    cfg.to_yaml(tmp_path / "inactive_ok.yml")

    cfg.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="capacitance"):
        cfg.to_yaml(tmp_path / "active_bad.yml")


def test_standalone_stebbs_physics_guard_tracks_wrapped_enabled_value_mutations() -> (
    None
):
    """Standalone StebbsPhysics guards follow in-place ``enabled.value`` mutations."""
    phys = StebbsPhysics(enabled={"value": False}, capacitance={"value": 0})
    phys.enabled.value = True
    with pytest.raises(ValueError, match="capacitance"):
        phys.capacitance.value = None

    phys.enabled.value = False
    phys.capacitance.value = None
    assert phys.capacitance.value is None


def test_inactive_stebbs_reference_rejects_extra_keys(sample_dict: dict) -> None:
    """Inactive RefValue metadata still enforces ``extra='forbid'`` under ``from_dict``."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"]["stebbs"]["depth_ground"] = {
        "value": "TBD",
        "ref": {"typo": 123},
    }
    with pytest.raises((ValidationError, ValueError), match="typo"):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize("parameters", [1, 2])
def test_active_capacitance_2_requires_wall_outer_even_when_wwr_is_one(
    sample_dict: dict, parameters: int
) -> None:
    """``capacitance=2`` rejects null wall-outer params even when ``ratio_window_to_wall == 1.0``."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    data["model"]["physics"]["stebbs"]["capacitance"] = 2
    data["sites"][0]["properties"]["building_archetype"]["ratio_window_to_wall"] = 1.0
    data["sites"][0]["properties"]["building_archetype"]["thickness_wall_outer"] = None
    with pytest.raises((ValidationError, ValueError), match="thickness_wall_outer"):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(
    ("section", "profile_field"),
    [
        ("stebbs", "profile_flow_hot_water"),
        ("building_archetype", "profile_metabolism"),
    ],
)
def test_inactive_null_profile_survives_df_state_roundtrip_and_rejects_on_activation(
    sample_dict: dict, section: str, profile_field: str
) -> None:
    """Whole-profile null (or wrapped null) stays None through df_state and fails on activation."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"][section][profile_field] = {"value": None}

    cfg = SUEWSConfig.from_dict(data)
    assert getattr(getattr(cfg.sites[0].properties, section), profile_field) is None

    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    assert getattr(getattr(rebuilt.sites[0].properties, section), profile_field) is None

    rebuilt.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match=profile_field):
        rebuilt.validate_for_engine()


def test_boolean_explicit_ehc_coupling_consistent_across_constructors(
    sample_dict: dict,
) -> None:
    """``ehc_surface_coupling=False`` is classified as explicit (0) by both ``SUEWSConfig`` and ``from_dict``."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["storage_heat"] = 5
    data["model"]["physics"]["ehc_surface_coupling"] = False
    data["sites"][0]["properties"]["stebbs"]["temperature_air_indoor_initial"] = "TBD"

    cfg_direct = SUEWSConfig(**copy.deepcopy(data))
    cfg_from_dict = SUEWSConfig.from_dict(copy.deepcopy(data))
    assert cfg_direct.sites[0].properties.stebbs.temperature_air_indoor_initial == "TBD"
    assert (
        cfg_from_dict.sites[0].properties.stebbs.temperature_air_indoor_initial == "TBD"
    )


def test_wrapped_master_switches_retain_non_null_guards_after_config_load(
    sample_dict: dict,
) -> None:
    """Wrapped ``stebbs.enabled`` and ``stebbs.parameters`` reject ``.value = None`` immediately."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"]["enabled"] = {"value": False}
    data["model"]["physics"]["stebbs"]["parameters"] = {"value": 1}

    cfg = SUEWSConfig.from_dict(data)
    with pytest.raises(ValueError, match="enabled"):
        cfg.model.physics.stebbs.enabled.value = None
    with pytest.raises(ValueError, match="parameters"):
        cfg.model.physics.stebbs.parameters.value = None


def test_standalone_stebbs_physics_deepcopy_preserves_live_guard_owner() -> None:
    """Deep-copied standalone ``StebbsPhysics`` keeps subordinate guards bound to the copy."""
    phys = StebbsPhysics(enabled={"value": False}, capacitance={"value": 0})
    cloned = copy.deepcopy(phys)

    cloned.enabled.value = True
    with pytest.raises(ValueError, match="capacitance"):
        cloned.capacitance.value = None

    # Original remains unaffected and disabled.
    phys.capacitance.value = None
    assert phys.capacitance.value is None


def test_live_ehc_implicit_activation_enforces_shared_temperature_bounds(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Switching ``storage_heat`` 1 -> 5 (implicit EHC) revalidates ``gt=0`` on diffmax."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["storage_heat"] = 1
    data["sites"][0]["properties"]["stebbs"][
        "temperature_air_month_mean_diffmax"
    ] = -999.0

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()

    cfg.model.physics.storage_heat = 5
    cfg.model.physics.ehc_surface_coupling = 1
    with pytest.raises(ValueError, match="temperature_air_month_mean_diffmax"):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match="temperature_air_month_mean_diffmax"):
        config_to_engine_yaml(cfg, for_file_output=False)
    with pytest.raises(ValueError, match="temperature_air_month_mean_diffmax"):
        cfg.to_yaml(tmp_path / "bad_ehc_diffmax.yml")


def test_dyohm_building_method_8_allows_inactive_null_stebbs_and_annual_mean(
    sample_dict: dict,
) -> None:
    """Method 8 (``dyohm_building``) does not consume ``deep_soil_temperature``."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["storage_heat"] = 8
    data["sites"][0]["properties"]["stebbs"]["temperature_air_annual_mean"] = None
    cfg = SUEWSConfig.from_dict(data)
    assert cfg.sites[0].properties.stebbs.temperature_air_annual_mean is None
    cfg.validate_for_engine()

    data_null_block = copy.deepcopy(sample_dict)
    _disable_stebbs(data_null_block)
    data_null_block["model"]["physics"]["storage_heat"] = 8
    data_null_block["sites"][0]["properties"]["stebbs"] = None
    cfg_null = SUEWSConfig.from_dict(data_null_block)
    assert cfg_null.sites[0].properties.stebbs is None
    cfg_null.validate_for_engine()


@pytest.mark.parametrize(
    ("section", "profile_field", "bad_ref"),
    [
        ("stebbs", "profile_appliance", {"unexpected": 1}),
        ("stebbs", "profile_flow_hot_water", 123),
        ("building_archetype", "profile_metabolism", {"unexpected": 1}),
        ("building_archetype", "profile_metabolism", 123),
    ],
)
def test_inactive_wrapped_null_profile_validates_reference_strictly(
    sample_dict: dict, section: str, profile_field: str, bad_ref
) -> None:
    """Wrapped-null inactive profiles still validate ``ref`` metadata with ``extra='forbid'``."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"][section][profile_field] = {
        "value": None,
        "ref": bad_ref,
    }
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(
    ("section", "profile_field"),
    [
        ("stebbs", "profile_appliance"),
        ("building_archetype", "profile_metabolism"),
    ],
)
def test_sparse_inactive_ten_minute_profile_preserves_placeholders_across_df_state(
    sample_dict: dict, section: str, profile_field: str
) -> None:
    """Sparse inactive 10-minute profiles preserve placeholders through df_state and fail on activation."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"][section][profile_field] = {
        "working_day": {"1": "TBD"},
        "holiday": {"1": 0.0},
    }

    cfg = SUEWSConfig.from_dict(data)
    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    rebuilt_prof = getattr(getattr(rebuilt.sites[0].properties, section), profile_field)
    assert rebuilt_prof.working_day == {"1": "TBD"}
    assert rebuilt_prof.holiday == {"1": 0.0}

    rebuilt.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match=profile_field):
        rebuilt.validate_for_engine()


def test_inactive_null_day_ten_minute_profile_roundtrips_df_state_and_yaml(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Inactive 10-minute profiles with ``working_day=None`` round-trip via df_state and YAML."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"]["stebbs"]["profile_appliance"] = {
        "working_day": None,
        "holiday": {"1": "TBD"},
    }

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()

    df_state = cfg.to_df_state()
    rebuilt_df = SUEWSConfig.from_df_state(df_state)
    prof_df = rebuilt_df.sites[0].properties.stebbs.profile_appliance
    assert prof_df.working_day is None
    assert prof_df.holiday == {"1": "TBD"}

    yaml_path = tmp_path / "null_day_profile.yml"
    cfg.to_yaml(yaml_path)
    rebuilt_yaml = SUEWSConfig.from_yaml(yaml_path)
    prof_yaml = rebuilt_yaml.sites[0].properties.stebbs.profile_appliance
    assert prof_yaml.working_day is None
    assert prof_yaml.holiday == {"1": "TBD"}

    rebuilt_yaml.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="profile_appliance"):
        rebuilt_yaml.validate_for_engine()


@pytest.mark.parametrize(
    ("storage_heat", "ehc_coupling"),
    [(5, 1), (6, 1)],
)
def test_live_numeric_string_mutation_coerced_on_ehc_and_dyohm_activation(
    sample_dict: dict, tmp_path: Path, storage_heat: int, ehc_coupling: int
) -> None:
    """Mutating wrapped ``temperature_air_annual_mean.value = '12.5'`` coerces on EHC/DyOHM activation."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["storage_heat"] = 1
    data["sites"][0]["properties"]["stebbs"]["temperature_air_annual_mean"] = {
        "value": "TBD"
    }

    cfg = SUEWSConfig.from_dict(data)
    cfg.sites[0].properties.stebbs.temperature_air_annual_mean.value = "12.5"
    cfg.model.physics.storage_heat = storage_heat
    cfg.model.physics.ehc_surface_coupling = ehc_coupling

    cfg.validate_for_engine()
    assert cfg.sites[0].properties.stebbs.temperature_air_annual_mean.value == 12.5
    assert isinstance(
        cfg.sites[0].properties.stebbs.temperature_air_annual_mean.value, float
    )
    engine_doc = yaml.safe_load(config_to_engine_yaml(cfg, for_file_output=False))
    emitted = engine_doc["sites"][0]["properties"]["stebbs"][
        "temperature_air_annual_mean"
    ]
    emitted_val = emitted["value"] if isinstance(emitted, dict) else emitted
    assert emitted_val == 12.5
    assert isinstance(emitted_val, float)
    cfg.to_yaml(tmp_path / f"ehc_dyohm_sh{storage_heat}.yml")


def test_inactive_null_and_empty_day_profile_does_not_fabricate_defaults_on_df_state(
    sample_dict: dict,
) -> None:
    """``{'working_day': None, 'holiday': {}}`` stays unusable across df_state and fails on activation."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"]["stebbs"]["profile_appliance"] = {
        "working_day": None,
        "holiday": {},
    }

    cfg = SUEWSConfig.from_dict(data)
    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    assert rebuilt.sites[0].properties.stebbs.profile_appliance is None

    rebuilt.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="profile_appliance"):
        rebuilt.validate_for_engine()


def test_live_wwr_numeric_string_normalised_before_conditional_window_checks(
    sample_dict: dict,
) -> None:
    """Mutating ``ratio_window_to_wall.value = '0'`` before activation excludes window params cleanly."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"]["building_archetype"]["ratio_window_to_wall"] = {
        "value": "TBD"
    }
    data["sites"][0]["properties"]["building_archetype"]["thickness_window"] = None

    cfg = SUEWSConfig.from_dict(data)
    cfg.sites[0].properties.building_archetype.ratio_window_to_wall.value = "0"
    cfg.model.physics.stebbs.enabled = True

    cfg.validate_for_engine()
    assert cfg.sites[0].properties.building_archetype.ratio_window_to_wall.value == 0.0
    config_to_engine_yaml(cfg, for_file_output=False)


def test_live_non_finite_string_mutations_rejected_when_stebbs_inactive(
    sample_dict: dict, tmp_path: Path
) -> None:
    """In-place ``'nan'``/``'inf'`` string mutations on inactive profiles or RefValues fail export."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"]["stebbs"]["depth_ground"] = {"value": "TBD"}

    cfg = SUEWSConfig.from_dict(data)
    cfg.sites[0].properties.stebbs.profile_appliance.working_day["1"] = "nan"
    with pytest.raises(ValueError, match="finite"):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match="finite"):
        config_to_engine_yaml(cfg, for_file_output=False)
    with pytest.raises(ValueError, match="finite"):
        cfg.to_yaml(tmp_path / "bad_nan_profile.yml")

    cfg.sites[0].properties.stebbs.profile_appliance.working_day["1"] = 0.0
    cfg.sites[0].properties.stebbs.depth_ground.value = "inf"
    with pytest.raises(ValueError, match="finite"):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match="finite"):
        cfg.to_yaml(tmp_path / "bad_inf_scalar.yml")


@pytest.mark.parametrize("parameters", [1, 2])
def test_active_constant_setpoint_with_null_setpoint_profiles_roundtrips_df_state(
    sample_dict: dict, parameters: int
) -> None:
    """Active STEBBS with ``setpoint=0`` and null setpoint profiles round-trips cleanly via df_state."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    data["model"]["physics"]["stebbs"]["setpoint"] = 0
    data["sites"][0]["properties"]["building_archetype"][
        "profile_setpoint_temperature_heating_air"
    ] = None
    data["sites"][0]["properties"]["building_archetype"][
        "profile_setpoint_temperature_cooling_air"
    ] = None

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    assert (
        rebuilt.sites[
            0
        ].properties.building_archetype.profile_setpoint_temperature_heating_air
        is None
    )
    assert (
        rebuilt.sites[
            0
        ].properties.building_archetype.profile_setpoint_temperature_cooling_air
        is None
    )
    rebuilt.validate_for_engine()


@pytest.mark.parametrize("parameters", [1, 2])
def test_active_stebbs_requires_complete_144_slot_ten_minute_profiles(
    sample_dict: dict, parameters: int
) -> None:
    """Active STEBBS rejects incomplete 10-minute profiles on load, live activation, and df_state."""
    sparse_profile = {"working_day": {"1": 0.0}, "holiday": {"1": 0.0}}

    # Direct active construction
    active_data = copy.deepcopy(sample_dict)
    _enable_stebbs(active_data, parameters=parameters)
    active_data["sites"][0]["properties"]["stebbs"]["profile_flow_hot_water"] = (
        copy.deepcopy(sparse_profile)
    )
    with pytest.raises((ValidationError, ValueError), match="profile_flow_hot_water"):
        SUEWSConfig.from_dict(active_data)

    # Inactive load -> live activation
    inactive_data = copy.deepcopy(sample_dict)
    _disable_stebbs(inactive_data)
    inactive_data["model"]["physics"]["stebbs"]["parameters"] = parameters
    inactive_data["sites"][0]["properties"]["stebbs"]["profile_flow_hot_water"] = (
        copy.deepcopy(sparse_profile)
    )
    cfg = SUEWSConfig.from_dict(inactive_data)
    df_state = cfg.to_df_state()
    df_state.loc[1, ("stebbsmethod", "0")] = parameters
    rebuilt = SUEWSConfig.from_df_state(df_state)
    assert rebuilt.sites[0].properties.stebbs.profile_flow_hot_water.working_day == {
        "1": 0.0
    }
    with pytest.raises(ValueError, match="profile_flow_hot_water"):
        rebuilt.validate_for_engine()

    cfg.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="profile_flow_hot_water"):
        cfg.validate_for_engine()


@pytest.mark.parametrize("parameters", [1, 2])
@pytest.mark.parametrize(
    ("col_name", "expected_field"),
    [
        ("grounddepth", "depth_ground"),
        ("wallthickness", "thickness_wall"),
    ],
)
def test_active_df_state_explicit_nan_not_replaced_with_default(
    sample_dict: dict, parameters: int, col_name: str, expected_field: str
) -> None:
    """Active ``from_df_state()`` keeps explicit NaN cells as None so engine validation rejects them."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    cfg = SUEWSConfig.from_dict(data)
    df_state = cfg.to_df_state()
    df_state.loc[1, (col_name, "0")] = float("nan")

    rebuilt = SUEWSConfig.from_df_state(df_state)
    with pytest.raises(ValueError, match=expected_field):
        rebuilt.validate_for_engine()


@pytest.mark.parametrize("parameters", [1, 2])
def test_df_state_activation_rejects_non_integer_subordinate_and_master_switches(
    sample_dict: dict, parameters: int
) -> None:
    """``from_df_state()`` rejects fractional floats instead of silently truncating via ``int()``."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"]["capacitance"] = 1.5

    cfg = SUEWSConfig.from_dict(data)
    df_state = cfg.to_df_state()
    assert df_state.loc[1, ("rcmethod", "0")] == 1.5

    # Activating STEBBS in df_state with fractional rcmethod=1.5 must raise, not truncate to 1.
    df_active = df_state.copy()
    df_active.loc[1, ("stebbsmethod", "0")] = parameters
    with pytest.raises(ValueError, match="capacitance"):
        SUEWSConfig.from_df_state(df_active)

    # Fractional stebbsmethod=0.5 must raise, not silently truncate to 0 (disabled).
    df_bad_master = df_state.copy()
    df_bad_master[("stebbsmethod", "0")] = df_bad_master[("stebbsmethod", "0")].astype(
        float
    )
    df_bad_master.loc[1, ("stebbsmethod", "0")] = 0.5
    with pytest.raises(ValueError, match="stebbsmethod"):
        SUEWSConfig.from_df_state(df_bad_master)


@pytest.mark.parametrize(
    "bad_cap", [1.5, {"value": 1.5}, 99, "TBD", None, {"value": None}]
)
def test_standalone_model_physics_to_df_state_rejects_invalid_active_subordinate_switches(
    bad_cap,
) -> None:
    """Standalone ``ModelPhysics.to_df_state()`` validates active switches instead of truncating."""
    physics = ModelPhysics(
        stebbs={"enabled": False, "parameters": 2, "capacitance": bad_cap}
    )
    physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="capacitance"):
        physics.to_df_state(1)


@pytest.mark.parametrize("parameters", [1, 2])
@pytest.mark.parametrize("setpoint_mode", [0, 1])
def test_active_non_scheduled_setpoint_allows_nullified_setpoint_profile_slots(
    sample_dict: dict, tmp_path: Path, parameters: int, setpoint_mode: int
) -> None:
    """Active STEBBS with ``setpoint`` 0/1 accepts Phase-B-nullified setpoint profile slots but rejects NaN/Inf."""
    null_day = {str(i): None for i in range(1, 145)}
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    data["model"]["physics"]["stebbs"]["setpoint"] = setpoint_mode
    arch = data["sites"][0]["properties"]["building_archetype"]
    arch["profile_setpoint_temperature_heating_air"] = {
        "working_day": copy.deepcopy(null_day),
        "holiday": copy.deepcopy(null_day),
    }
    arch["profile_setpoint_temperature_cooling_air"] = {
        "working_day": copy.deepcopy(null_day),
        "holiday": copy.deepcopy(null_day),
    }

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    exported = tmp_path / f"stebbs_setpoint_{setpoint_mode}_p{parameters}.yml"
    cfg.to_yaml(exported)
    reloaded = SUEWSConfig.from_yaml(str(exported))
    assert (
        reloaded.sites[
            0
        ].properties.building_archetype.profile_setpoint_temperature_heating_air.working_day[
            "1"
        ]
        is None
    )

    df_state = reloaded.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    assert (
        rebuilt.sites[
            0
        ].properties.building_archetype.profile_setpoint_temperature_heating_air
        is None
    )
    rebuilt.validate_for_engine()

    # Still reject non-finite values on inactive setpoint profile slots.
    reloaded.sites[
        0
    ].properties.building_archetype.profile_setpoint_temperature_heating_air.working_day[
        "1"
    ] = float("nan")
    with pytest.raises(ValueError, match="finite"):
        reloaded.validate_for_engine()
    reloaded.sites[
        0
    ].properties.building_archetype.profile_setpoint_temperature_heating_air.working_day[
        "1"
    ] = None

    # Switching live to scheduled setpoints (setpoint=2) must immediately reject null slots.
    reloaded.model.physics.stebbs.setpoint = SetpointMethod.SCHEDULED
    with pytest.raises(ValueError, match="profile_setpoint_temperature_heating_air"):
        reloaded.validate_for_engine()
    with pytest.raises(ValueError, match="profile_setpoint_temperature_heating_air"):
        reloaded.to_yaml(tmp_path / "should_fail_scheduled.yml")


@pytest.mark.parametrize("parameters", [1, 2])
@pytest.mark.parametrize(
    "profile_field",
    [
        "profile_setpoint_temperature_heating_air",
        "profile_setpoint_temperature_cooling_air",
    ],
)
def test_active_scheduled_setpoint_rejects_null_and_incomplete_setpoint_profiles(
    sample_dict: dict, parameters: int, profile_field: str
) -> None:
    """Active STEBBS with ``setpoint=2`` (scheduled) requires complete finite 144-slot setpoint profiles."""
    # Null slot rejected
    data_null = copy.deepcopy(sample_dict)
    _enable_stebbs(data_null, parameters=parameters)
    data_null["model"]["physics"]["stebbs"]["setpoint"] = 2
    data_null["sites"][0]["properties"]["building_archetype"][profile_field][
        "working_day"
    ]["1"] = None
    with pytest.raises((ValidationError, ValueError), match=profile_field):
        SUEWSConfig.from_dict(data_null)

    # Incomplete (< 144 slots) rejected
    data_sparse = copy.deepcopy(sample_dict)
    _enable_stebbs(data_sparse, parameters=parameters)
    data_sparse["model"]["physics"]["stebbs"]["setpoint"] = 2
    data_sparse["sites"][0]["properties"]["building_archetype"][profile_field][
        "holiday"
    ].pop("144")
    with pytest.raises((ValidationError, ValueError), match=profile_field):
        SUEWSConfig.from_dict(data_sparse)


@pytest.mark.parametrize("parameters", [1, 2])
def test_active_constant_setpoint_explicit_null_profiles_survive_yaml_roundtrip(
    sample_dict: dict, tmp_path: Path, parameters: int
) -> None:
    """Explicit ``None`` setpoint profiles stay ``None`` across ``to_yaml()`` and reject live ``setpoint=2``."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    data["model"]["physics"]["stebbs"]["setpoint"] = 0
    arch = data["sites"][0]["properties"]["building_archetype"]
    arch["profile_setpoint_temperature_heating_air"] = None
    arch["profile_setpoint_temperature_cooling_air"] = None

    cfg = SUEWSConfig.from_dict(data)
    exported = tmp_path / f"active_const_null_setpoint_p{parameters}.yml"
    cfg.to_yaml(exported)
    reloaded = SUEWSConfig.from_yaml(str(exported))
    reloaded_arch = reloaded.sites[0].properties.building_archetype
    assert reloaded_arch.profile_setpoint_temperature_heating_air is None
    assert reloaded_arch.profile_setpoint_temperature_cooling_air is None

    reloaded.model.physics.stebbs.setpoint = SetpointMethod.SCHEDULED
    with pytest.raises(ValueError, match="profile_setpoint_temperature_heating_air"):
        reloaded.validate_for_engine()
    with pytest.raises(ValueError, match="profile_setpoint_temperature_heating_air"):
        reloaded.to_yaml(tmp_path / "should_fail_scheduled_null.yml")


def test_inactive_live_validation_rejects_overflow_strings_and_booleans(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Live disabled-STEBBS mutations reject overflowing strings and booleans just like the loader."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"]["stebbs"]["depth_ground"] = {"value": "TBD"}

    cfg = SUEWSConfig.from_dict(data)
    cfg.sites[0].properties.stebbs.depth_ground.value = "1e999"
    with pytest.raises(ValueError, match="depth_ground"):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match="depth_ground"):
        cfg.to_yaml(tmp_path / "bad_overflow_scalar.yml")

    with pytest.raises((ValidationError, ValueError)):
        cfg.sites[0].properties.stebbs.depth_ground.value = True

    cfg.sites[0].properties.stebbs.depth_ground.value = "TBD"
    cfg.sites[0].properties.stebbs.profile_appliance.working_day["1"] = True
    with pytest.raises(ValueError, match="profile_appliance"):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match="profile_appliance"):
        cfg.to_yaml(tmp_path / "bad_bool_profile.yml")

    cfg.sites[0].properties.stebbs.profile_appliance.working_day["1"] = "1e999"
    with pytest.raises(ValueError, match="profile_appliance"):
        cfg.validate_for_engine()


def test_to_yaml_enforces_same_surface_checks_after_live_stebbs_activation(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Live STEBBS activation enforces ``same_albedo_wall`` during ``to_yaml()``."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["model"]["physics"]["stebbs"]["same_albedo_wall"] = 1
    walls = data["sites"][0]["properties"]["vertical_layers"]["walls"]
    walls[0]["alb"] = {"value": 0.2}
    walls[1]["alb"] = {"value": 0.5}

    cfg = SUEWSConfig.from_dict(data)
    cfg.to_yaml(tmp_path / "inactive_same_albedo_ok.yml")

    cfg.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match="albedo"):
        cfg.to_yaml(tmp_path / "active_same_albedo_bad.yml")


@pytest.mark.parametrize(
    ("section", "profile_field"),
    [
        ("stebbs", "profile_appliance"),
        ("building_archetype", "profile_metabolism"),
    ],
)
def test_inactive_wrapped_null_profile_preserves_valid_reference(
    sample_dict: dict, tmp_path: Path, section: str, profile_field: str
) -> None:
    """Wrapped-null inactive profiles with valid ``ref`` metadata retain ``ref`` instead of dropping it."""
    data = copy.deepcopy(sample_dict)
    _disable_stebbs(data)
    data["sites"][0]["properties"][section][profile_field] = {
        "value": None,
        "ref": {"desc": "pending measurement"},
    }

    cfg = SUEWSConfig.from_dict(data)
    prof = getattr(getattr(cfg.sites[0].properties, section), profile_field)
    assert prof is not None
    assert prof.working_day is None
    assert prof.holiday is None
    assert prof.ref is not None
    assert prof.ref.desc == "pending measurement"

    exported = tmp_path / f"wrapped_null_ref_{section}_{profile_field}.yml"
    cfg.to_yaml(exported)
    reloaded = SUEWSConfig.from_yaml(str(exported))
    reloaded_prof = getattr(
        getattr(reloaded.sites[0].properties, section), profile_field
    )
    assert reloaded_prof is not None
    assert reloaded_prof.working_day is None
    assert reloaded_prof.holiday is None
    assert reloaded_prof.ref is not None
    assert reloaded_prof.ref.desc == "pending measurement"

    reloaded.model.physics.stebbs.enabled = True
    with pytest.raises(ValueError, match=profile_field):
        reloaded.validate_for_engine()


@pytest.mark.parametrize("setpoint_mode", [0, 1])
def test_active_non_scheduled_multi_site_partial_null_and_null_day_setpoint_df_state_roundtrip(
    sample_dict: dict, setpoint_mode: int
) -> None:
    """Multi-site partial-null and null-day unscheduled setpoint profiles survive ``df_state`` round-trips."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=1)
    data["model"]["physics"]["stebbs"]["setpoint"] = setpoint_mode
    site1 = copy.deepcopy(data["sites"][0])
    site2 = copy.deepcopy(data["sites"][0])
    site1["name"] = "Site1"
    site1["gridiv"] = 1
    site2["name"] = "Site2"
    site2["gridiv"] = 2

    # Site 1: partial null slot on heating + null working_day on cooling
    site1["properties"]["building_archetype"][
        "profile_setpoint_temperature_heating_air"
    ]["working_day"]["1"] = None
    site1["properties"]["building_archetype"][
        "profile_setpoint_temperature_cooling_air"
    ]["working_day"] = None
    data["sites"] = [site1, site2]

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    rebuilt.validate_for_engine()

    site1_arch = rebuilt.sites[0].properties.building_archetype
    site2_arch = rebuilt.sites[1].properties.building_archetype
    assert site1_arch.profile_setpoint_temperature_heating_air.working_day["1"] is None
    assert (
        site2_arch.profile_setpoint_temperature_heating_air.working_day["1"] is not None
    )
    assert site1_arch.profile_setpoint_temperature_cooling_air.working_day["1"] is None

    # Switching df_state to scheduled setpoints (setpoint=2) must fail validation.
    df_sched = df_state.copy()
    df_sched[("setpointmethod", "0")] = 2
    with pytest.raises((ValidationError, ValueError)):
        rebuilt_sched = SUEWSConfig.from_df_state(df_sched)
        rebuilt_sched.validate_for_engine()


@pytest.mark.parametrize("bad_bool", [True, False, {"value": True}])
def test_inactive_stebbs_rejects_boolean_scalars_and_switches_on_load_and_mutation(
    sample_dict: dict, bad_bool
) -> None:
    """Disabled STEBBS rejects boolean inputs on numeric scalars and subordinate switches."""
    for section, field in (
        ("stebbs", "depth_ground"),
        ("building_archetype", "occupants"),
    ):
        data = copy.deepcopy(sample_dict)
        _disable_stebbs(data)
        data["sites"][0]["properties"][section][field] = bad_bool
        with pytest.raises((ValidationError, ValueError), match=field):
            SUEWSConfig.from_dict(data)

    data_sw = copy.deepcopy(sample_dict)
    _disable_stebbs(data_sw)
    data_sw["model"]["physics"]["stebbs"]["capacitance"] = bad_bool
    with pytest.raises((ValidationError, ValueError), match="capacitance"):
        SUEWSConfig.from_dict(data_sw)

    # Live attribute mutation parity when STEBBS is disabled
    data_ok = copy.deepcopy(sample_dict)
    _disable_stebbs(data_ok)
    cfg = SUEWSConfig.from_dict(data_ok)
    with pytest.raises(ValueError, match="depth_ground"):
        cfg.sites[0].properties.stebbs.depth_ground = bad_bool
    with pytest.raises(ValueError, match="occupants"):
        cfg.sites[0].properties.building_archetype.occupants = bad_bool
    with pytest.raises(ValueError, match="capacitance"):
        cfg.model.physics.stebbs.capacitance = bad_bool


@pytest.mark.parametrize("parameters", [1, 2])
@pytest.mark.parametrize("null_form", [None, {"value": None}])
def test_active_stebbs_null_deprecated_same_switches_roundtrip_df_state_and_sim(
    sample_dict: dict, tmp_path: Path, parameters: int, null_form
) -> None:
    """Active STEBBS with null deprecated same_* switches exports, reloads, and initialises SUEWSSimulation."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=parameters)
    for switch_name in DEPRECATED_STEBBS_SWITCHES:
        data["model"]["physics"]["stebbs"][switch_name] = copy.deepcopy(null_form)

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()

    df_state = cfg.to_df_state()
    assert int(df_state.loc[1, ("stebbsmethod", "0")]) == parameters
    assert int(df_state.loc[1, ("rcmethod", "0")]) == int(RCMethod.DEFAULT)
    assert int(df_state.loc[1, ("setpointmethod", "0")]) == int(SetpointMethod.CONSTANT)
    for switch_name in DEPRECATED_STEBBS_SWITCHES:
        assert pd.isna(df_state.loc[1, (switch_name, "0")])

    rebuilt = SUEWSConfig.from_df_state(df_state)
    for switch_name in DEPRECATED_STEBBS_SWITCHES:
        assert getattr(rebuilt.model.physics.stebbs, switch_name) is None
    rebuilt.validate_for_engine()
    rebuilt_df = rebuilt.to_df_state()
    for switch_name in DEPRECATED_STEBBS_SWITCHES:
        assert pd.isna(rebuilt_df.loc[1, (switch_name, "0")])

    sim_from_cfg = SUEWSSimulation(cfg)
    assert sim_from_cfg._df_state_init is not None

    sim_from_dict = SUEWSSimulation()
    sim_from_dict.update_config(data, auto_load_forcing=False)
    assert sim_from_dict._df_state_init is not None

    yaml_path = tmp_path / "active_stebbs_null_same.yml"
    cfg.to_yaml(yaml_path)
    sim_from_yaml = SUEWSSimulation()
    sim_from_yaml.update_config(yaml_path, auto_load_forcing=False)
    assert sim_from_yaml._df_state_init is not None


@pytest.mark.parametrize(
    ("col_name", "expected_field"),
    [("rcmethod", "capacitance"), ("setpointmethod", "setpoint")],
)
@pytest.mark.parametrize("null_val", [None, float("nan")])
def test_active_stebbs_df_state_still_rejects_null_required_subordinate_switches(
    sample_dict: dict, col_name: str, expected_field: str, null_val
) -> None:
    """Active STEBBS from_df_state keeps strict integer checks for capacitance and setpoint."""
    data = copy.deepcopy(sample_dict)
    _enable_stebbs(data, parameters=1)
    df_state = SUEWSConfig.from_dict(data).to_df_state()
    df_state[col_name, "0"] = df_state[col_name, "0"].astype(object)
    df_state.loc[1, (col_name, "0")] = null_val

    with pytest.raises(ValueError, match=rf"stebbs\.{expected_field}"):
        ModelPhysics.from_df_state(df_state, 1)
