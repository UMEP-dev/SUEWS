#!/usr/bin/env python3
"""
Schema Publishing System for SUEWS YAML Configurations

This module provides tools to export, validate, and publish JSON Schema
representations of the SUEWS configuration structure. This enables:
- External validation tools
- IDE autocomplete and validation
- API documentation
- Schema versioning and evolution tracking
"""

from copy import deepcopy
import json
from pathlib import Path
from typing import Dict, Any, Optional
import argparse
import re
import sys
from datetime import datetime

from packaging.version import Version

from ...constants import SEC_PER_HOUR
from ..core import SUEWSConfig
from ..core._yaml_io import load_user_yaml
from ..core.hydro import DRAINAGE_COEFFICIENT_REQUIREMENT
from ..core.physics_families import (
    MODEL_PHYSICS_ENUM_FIELDS,
    PHYSICS_FAMILIES,
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PHYSICS_ENUM_FIELDS,
    STEBBS_PUBLIC_KEY_ALIASES,
)
from ..core.physics_written import boolean_states, option_text, readable_forms
from ..core.state import HDD_ID
from .version import CURRENT_SCHEMA_VERSION, SCHEMA_VERSIONS


def generate_json_schema(
    version: Optional[str] = None, include_internal: bool = False
) -> Dict[str, Any]:
    """
    Generate JSON Schema from SUEWS Pydantic models.

    Args:
        version: Schema version to generate (default: current)
        include_internal: Include internal-only fields

    Returns:
        JSON Schema dictionary
    """
    version = version or CURRENT_SCHEMA_VERSION

    # Get the Pydantic schema
    schema = SUEWSConfig.model_json_schema()

    # Add schema metadata
    schema["$schema"] = "https://json-schema.org/draft/2020-12/schema"
    schema["$id"] = (
        f"https://umep-dev.github.io/SUEWS/schema/suews-config/{version}.json"
    )

    # Add versioning information
    schema["version"] = version
    schema["title"] = f"SUEWS Configuration Schema v{version}"
    schema["description"] = (
        f"JSON Schema for SUEWS YAML configuration files. "
        f"Schema version {version}. "
        f"{SCHEMA_VERSIONS.get(version, '')}"
    )

    # Draft 2020-12 requires $comment to be a string.
    schema["$comment"] = json.dumps({
        "generator": "supy.util.schema_publisher",
        "suews_version": _get_suews_version(),
        "schema_version": version,
    })

    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev12"):
        _restore_historical_water_descriptions(schema["$defs"])

    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev13"):
        # The new input prohibitions must not be backdated onto old exports.
        schema["$defs"]["InitialStates"].pop("not", None)
        for def_name in (
            "InitialStateVeg",
            "InitialStateEvetr",
            "InitialStateDectr",
            "InitialStateGrass",
        ):
            if def_name in schema["$defs"]:
                schema["$defs"][def_name].pop("not", None)
    elif version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev14"):
        # Schema 2026.6.dev13 prohibited only radiation-memory inputs.
        schema["$defs"]["InitialStates"]["not"] = {
            "anyOf": [
                {"required": ["qn_surfs"]},
                {"required": ["dqndt_surf"]},
            ]
        }
        for def_name in (
            "InitialStateVeg",
            "InitialStateEvetr",
            "InitialStateDectr",
            "InitialStateGrass",
        ):
            if def_name in schema["$defs"]:
                schema["$defs"][def_name].pop("not", None)

    # Filter internal fields if requested
    if not include_internal:
        schema = _filter_internal_fields(schema)

    # The conditional drainage requirement was introduced in dev15.
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev15"):
        fields = schema["$defs"]["StorageDrainParams"]["properties"]
        for name in ("drain_coef_1", "drain_coef_2"):
            fields[name]["description"] = fields[name]["description"].removesuffix(
                DRAINAGE_COEFFICIENT_REQUIREMENT
            )

    # Preserve the exact field description published through dev15.
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev16"):
        for model in ("InitialStateEvetr", "InitialStateDectr", "InitialStateGrass"):
            schema["$defs"][model]["properties"]["sdd_id"]["description"] = (
                "Senescence degree days at the start of the model run"
            )

    # Preserve pre-dev17 float day-of-year schema and descriptions; emit
    # enforceable Draft 2020-12 bounds and disabled mapping forms from dev17.
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev17"):
        _restore_historical_doy_fields(schema["$defs"])
    else:
        _apply_dev17_doy_json_schema(schema["$defs"])

    # Implicit EHC controls were introduced in dev18.
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev18"):
        physics_props = schema["$defs"].get("ModelPhysics", {}).get("properties", {})
        for field_name in (
            "ehc_surface_coupling",
            "control_ehc_stability",
            "control_ehc_initial_profile",
            "resistance_ehc_indoor_roof",
            "resistance_ehc_indoor_wall",
        ):
            physics_props.pop(field_name, None)
        for def_name in (
            "EHCSurfaceCoupling",
            "EHCStabilityControl",
            "RefValue_EHCSurfaceCoupling_",
            "RefValue_EHCStabilityControl_",
        ):
            schema["$defs"].pop(def_name, None)

    # The heat, population and traffic values lost their defaults in dev37. This
    # comes before the older forms of the same fields.
    if Version(version) < Version("2026.6.dev37"):
        _restore_historical_emissions_defaults(schema["$defs"])

    # DayNightHourlyProfile [1.0, 2.0] bounds were introduced in dev24.
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev24"):
        _restore_historical_day_night_profiles(schema["$defs"])

    # SiteProperties.narp_trans_site was removed in dev26 (gh#2651).
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev26"):
        _restore_historical_narp_trans_site(schema["$defs"])

    # StebbsPhysics.same_* became optional/nullable in dev27 (gh#2695).
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev27"):
        _restore_historical_stebbs_same_switches(schema["$defs"])

    # StebbsPhysics.parameters was retired in dev28 (gh#2694).
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev28"):
        _restore_historical_stebbs_parameters(schema["$defs"])

    # SiteProperties site scalars dropped silent London defaults in dev29 (gh#2856).
    if version in SCHEMA_VERSIONS and Version(version) < Version("2026.6.dev29"):
        _restore_historical_site_scalar_defaults(schema["$defs"])

    # Physics options are written by name, not by code, from dev33 (gh#2913).
    # A collapsed label such as 2026.5.dev5 is unlisted but older all the same.
    if Version(version) >= Version("2026.6.dev33"):
        _describe_named_physics_options(schema["$defs"])

    if include_internal and Version(version) >= Version("2026.6.dev34"):
        _describe_hdd_id(schema["$defs"])

    # The values that describe a land cover lost their defaults in dev35.
    if Version(version) < Version("2026.6.dev35"):
        _restore_historical_land_cover_defaults(schema["$defs"])

    # The values that describe the vegetation lost theirs in dev36.
    if Version(version) < Version("2026.6.dev36"):
        _restore_historical_vegetation_defaults(schema["$defs"])

    # The values of buildings and of the roof, wall and vertical layers lost theirs
    # in dev37, as the heat, population and traffic values above.
    if Version(version) < Version("2026.6.dev37"):
        for model, defaults in _BUILDING_DEFAULTS_BEFORE_DEV37.items():
            _restore_defaults(schema["$defs"], model, defaults, nullable=True)
        _restore_historical_layer_defaults(schema["$defs"])

    # Add examples
    schema["examples"] = [_get_minimal_example(version)]

    return schema


def _name_options_in_text(field: str, text: str) -> str:
    """Give each option in the description of *field* its written form.

    The descriptions list the options as ``0 (OBSERVED) = ...``. An option
    without a written form, or one the model refuses, is left out.
    """
    lead, marker, options = text.partition("Options: ")
    if not marker:
        return text
    parts = re.split(r"(?:^|; )(\d+) \(\w+\) = ", options)
    named = [
        f"`{option_text(field, int(code))}` = {meaning}"
        for code, meaning in zip(parts[1::2], parts[2::2], strict=True)
        if int(code) in readable_forms(field)
    ]
    return f"{lead}{marker}{'; '.join(named)}"


def _add_selector_types(properties: dict[str, Any], form: dict[str, Any]) -> None:
    """Merge the nested method names in one written form into the schema."""
    for key, value in form.items():
        if isinstance(value, dict):
            # Keep the family guards and settings seen in other written forms.
            entry = properties.setdefault(key, {})
            entry["type"] = "object"
            _add_selector_types(entry.setdefault("properties", {}), value)
        elif isinstance(value, str):
            properties[key] = {"type": "string"}


def _describe_named_physics_options(definitions: Dict[str, Any]) -> None:
    """Describe each physics option by its written forms instead of its codes.

    The models hold an option as an integer code, so their own schema lists
    integers, which a configuration may no longer give. ``enum`` lists the
    written forms and switch states for editors to offer. Nested method names
    must be strings. The loader checks spellings, aliases and combinations.
    Numeric codes are refused whether given alone, as ``value`` or under a
    family tag. An option with a public spelling (``snow``) is described
    under both keys. Unreferenced code definitions are dropped.
    """
    replaced = set()
    for model, fields, aliases in (
        ("ModelPhysics", MODEL_PHYSICS_ENUM_FIELDS, PHYSICS_PUBLIC_KEY_ALIASES),
        ("StebbsPhysics", STEBBS_PHYSICS_ENUM_FIELDS, STEBBS_PUBLIC_KEY_ALIASES),
    ):
        properties = definitions.get(model, {}).get("properties", {})
        for field in fields:
            entry = properties.get(field)
            if entry is None:
                continue
            forms = readable_forms(field)
            states = boolean_states(field)
            for option in entry["anyOf"]:
                name = option.get("$ref", "").rpartition("/")[2]
                replaced |= {name, name.removeprefix("RefValue_").removesuffix("_")}
            # A wrapper admits the same boolean states as the bare option.
            wrapped_value: dict[str, Any] = {"not": {"type": ["number", "boolean"]}}
            if states:
                wrapped_value = {"anyOf": [wrapped_value, {"enum": list(states)}]}
            option_properties = {"value": wrapped_value}
            for family in PHYSICS_FAMILIES.get(field, ()):
                option_properties[family] = {
                    "not": {"required": ["value"]},
                    "properties": {
                        "include_qf": {
                            "not": {
                                "anyOf": [{"type": "number"}, {"enum": ["0", "1"]}]
                            }
                        }
                    },
                }
            for form in forms.values():
                if isinstance(form, dict):
                    _add_selector_types(option_properties, form)
            entry["anyOf"] = [
                {"enum": deepcopy([*forms.values(), *states])},
                {"type": "string"},
                {"type": "object", "properties": option_properties},
                *(option for option in entry["anyOf"] if option == {"type": "null"}),
            ]
            entry["description"] = _name_options_in_text(field, entry["description"])
            if entry.get("default") in forms:
                entry["default"] = deepcopy(forms[entry["default"]])
        for public, field in aliases.items():
            if field in fields and field in properties:
                properties.setdefault(public, deepcopy(properties[field]))
    kept = json.dumps({k: v for k, v in definitions.items() if k not in replaced})
    for name in replaced & definitions.keys():
        if f'"#/$defs/{name}"' not in kept:
            del definitions[name]


def _describe_hdd_id(definitions: dict[str, Any]) -> None:
    """Describe both named and positional inputs for ``initial_states.hdd_id``."""
    field = definitions["InitialStates"]["properties"]["hdd_id"]
    properties = definitions["HDD_ID"]["properties"]
    # HDD_ID reads the first twelve values in model field order and ignores the rest.
    field["anyOf"] = [
        {"$ref": field.pop("$ref")},
        {
            "type": "array",
            "minItems": HDD_ID.N_SLOTS,
            "prefixItems": [deepcopy(properties[name]) for name in HDD_ID.model_fields],
        },
    ]


def _restore_historical_narp_trans_site(definitions: Dict[str, Any]) -> None:
    """Restore ``SiteProperties.narp_trans_site`` as published before schema 2026.6.dev26.

    The field is re-inserted after ``runofftowater``, where it stood, so an
    older configuration that still carries it validates against its own
    schema version.
    """
    site_def = definitions.get("SiteProperties")
    if not isinstance(site_def, dict):
        return
    props = site_def.get("properties", {})
    if "narp_trans_site" in props or "runofftowater" not in props:
        return
    narp_field = {
        "anyOf": [{"$ref": "#/$defs/RefValue_float_"}, {"type": "number"}],
        "default": 0.2,
        "description": "Site-specific NARP transmission coefficient",
        "display_name": "Narp Trans Site",
        "title": "Narp Trans Site",
        "unit": "1",
    }
    restored: Dict[str, Any] = {}
    for name, field in props.items():
        restored[name] = field
        if name == "runofftowater":
            restored["narp_trans_site"] = narp_field
    site_def["properties"] = restored


def _restore_historical_site_scalar_defaults(definitions: Dict[str, Any]) -> None:
    """Restore pre-dev29 non-nullable ``SiteProperties`` scalar defaults (gh#2856)."""
    historical_defaults = {
        "lat": 51.5,
        "lng": -0.13,
        "alt": 40.0,
        "timezone": 0.0,
        "surfacearea": 10000.0,
        "z": 10.0,
        "z0m_in": 1.0,
        "zdm_in": 5.0,
        "pipecapacity": 100.0,
        "runofftowater": 0.0,
    }
    _restore_defaults(definitions, "SiteProperties", historical_defaults)


def _restore_historical_land_cover_defaults(definitions: Dict[str, Any]) -> None:
    """Restore the pre-dev35 defaults of the values that describe a land cover."""
    every = {"sfr": 1.0 / 7, "emis": 0.95}
    for model, own in {
        "PavedProperties": {"alb": 0.1},
        "BldgsProperties": {"alb": 0.1},
        "EvetrProperties": {},
        "DectrProperties": {},
        "GrassProperties": {},
        "BsoilProperties": {"alb": 0.1},
        "WaterProperties": {"alb": 0.1, "state_limit": 10.0},
    }.items():
        _restore_defaults(definitions, model, every | own)


def _restore_historical_vegetation_defaults(definitions: Dict[str, Any]) -> None:
    """Restore the pre-dev36 defaults of the values that describe the vegetation."""
    every = {"alb_min": 0.2, "alb_max": 0.3, "max_conductance": 0.5}
    trees = {
        "porosity_min_deciduous": 0.2,
        "porosity_max_deciduous": 0.6,
        "capacity_max_deciduous": 100.0,
        "capacity_min_deciduous": 10.0,
    }
    for model, defaults in {
        "EvetrProperties": every,
        "DectrProperties": every | trees,
        "GrassProperties": every,
        "LAIParams": {"lai_min": 0.1, "gdd_base": 0.0, "sdd_base": 0.0},
    }.items():
        _restore_defaults(definitions, model, defaults)


_BUILDING_DEFAULTS_BEFORE_DEV37 = {
    "ArchetypeProperties": {
        "occupants": 1,
        "archetype_height": 10.0,
        "area_footprint": 64.0,
        "area_wall_external": 80.0,
        "ratio_internal_mass_volume": 0.01,
        "area_internal_mass": 100,
        "ratio_window_to_wall": 0.2,
        "thickness_wall": 0.2,
        "conductivity_wall": 0.6,
        "density_wall": 1600.0,
        "specific_heat_capacity_wall": 850.0,
        "thickness_wall_outer": 20.0,
        "conductivity_wall_outer": 60.0,
        "density_wall_outer": 1600.0,
        "specific_heat_capacity_wall_outer": 850.0,
        "emissivity_wall_external": 0.9,
        "absorptivity_wall_external": 0.8,
        "thickness_roof": 20.0,
        "conductivity_roof": 60.0,
        "density_roof": 1600.0,
        "specific_heat_capacity_roof": 850.0,
        "thickness_roof_outer": 20.0,
        "conductivity_roof_outer": 60.0,
        "density_roof_outer": 1600.0,
        "specific_heat_capacity_roof_outer": 850.0,
        "emissivity_roof_external": 0.9,
        "absorptivity_roof_external": 0.8,
        "thickness_ground_floor": 0.2,
        "conductivity_ground_floor": 0.15,
        "density_ground_floor": 500.0,
        "specific_heat_capacity_ground_floor": 1500.0,
        "thickness_window": 0.015,
        "conductivity_window": 1.0,
        "density_window": 2500.0,
        "specific_heat_capacity_window": 840.0,
        "emissivity_window_external": 0.9,
        "transmissivity_window_external": 0.9,
        "absorptivity_window_external": 0.01,
        "density_internal_mass": 1000.0,
        "specific_heat_capacity_internal_mass": 1000.0,
        "max_power_heating_system_air": 0.0,
        "volume_hot_water_tank": 0.15,
        "max_power_heating_system_water": 3000.0,
        "setpoint_temperature_heating_air": 0.0,
        "setpoint_temperature_cooling_air": 26.0,
    },
    "StebbsProperties": {
        "thermal_conductivity_ground": 0.193,
        "reduction_factor_shading": 1.0,
        "temperature_threshold_shading": 0.0,
        "radiation_threshold_shading": 0.0,
        "efficiency_heating_system_air": 0.9,
        "max_power_cooling_system_air": 0.0,
        "efficiency_cooling_system_air": 3.4,
        "rate_ventilation": 0.0,
        "thickness_hot_water_tank_wall": 0.01,
        "surface_area_hot_water_tank": 2.0,
        "setpoint_temperature_heating_water": 60.0,
        "emissivity_hot_water_tank_wall": 0.0,
        "thickness_hot_water_vessel_wall": 0.005,
        "volume_hot_water": 0.05,
        "surface_area_hot_water": 0.5,
        "rate_flow_hot_water": 0.0,
        "specific_heat_capacity_hot_water_tank_wall": 500.0,
        "specific_heat_capacity_hot_water_vessel_wall": 500.0,
        "density_hot_water_tank_wall": 2500.0,
        "density_hot_water_vessel_wall": 2500.0,
        "conductivity_hot_water_tank_wall": 0.5,
        "conductivity_hot_water_vessel_wall": 0.5,
        "emissivity_hot_water_vessel_wall": 0.9,
        "efficiency_heating_system_water": 0.9,
        "power_density_lighting": 2,
    },
}


def _restore_historical_emissions_defaults(definitions: Dict[str, Any]) -> None:
    """Restore the pre-dev37 defaults of the anthropogenic heat and traffic values."""
    day = {"working_day": 1.0, "holiday": 0.0}
    _restore_defaults(definitions, "DayProfile", day, nullable=True)
    _restore_defaults(definitions, "AnthropogenicHeat", {"popdensnighttime": 10.0})
    # A block or profile was built from its own defaults, which a schema does not
    # say, and could not be null in the block of heat.
    heat = definitions.get("AnthropogenicHeat", {}).get("properties", {})
    emissions = definitions.get("AnthropogenicEmissions", {}).get("properties", {})
    fields = [
        field for name, field in heat.items() if name not in {"ref", "popdensnighttime"}
    ]
    if "heat" in emissions:
        fields.append(emissions["heat"])
    for field in fields:
        arms = [arm for arm in field.get("anyOf", ()) if arm != {"type": "null"}]
        if arms:
            field["anyOf"] = arms
        if len(arms) == 1:
            field.update(field.pop("anyOf")[0])
        field.pop("default", None)
    co2 = definitions.get("CO2Params", {}).get("properties", {})
    for name in ("profile_traffic_24hr", "profile_human_activity_24hr"):
        co2.get(name, {}).pop("default", None)


def _restore_historical_layer_defaults(definitions: Dict[str, Any]) -> None:
    """Restore the pre-dev37 defaults of roofs, walls and vertical layers."""
    for model, defaults in {
        "RoofLayer": {"alb": 0.1, "emis": 0.95},
        "WallLayer": {"alb": 0.1, "emis": 0.95},
        "SPARTACUSParams": {
            "veg_contact_fraction_const": 0.5,
            "veg_fsd_const": 0.5,
        },
        "VerticalLayers": {
            "height": [0.0, 10.0, 20.0, 30.0],
            "building_frac": [0.4, 0.3, 0.2],
            "building_scale": [10.0, 10.0, 10.0],
            "veg_frac": [0.0, 0.0, 0.0],
            "veg_scale": [1.0, 1.0, 1.0],
            "roofs": None,
            "walls": None,
        },
    }.items():
        _restore_defaults(definitions, model, defaults)
    # The three default roofs and walls were never written in the schema.
    layers = definitions.get("VerticalLayers", {}).get("properties", {})
    for name in ("roofs", "walls"):
        layers.get(name, {}).pop("default", None)


def _restore_defaults(
    definitions: Dict[str, Any],
    model: str,
    defaults: Dict[str, Any],
    *,
    nullable: bool = False,
) -> None:
    """Give the fields of *model* these *defaults* again.

    They refuse null, unless they were *nullable* then as well.
    """
    definition = definitions.get(model)
    if not isinstance(definition, dict):
        return
    props = definition.get("properties", {})
    for name, default_value in defaults.items():
        field = props.get(name)
        if not isinstance(field, dict):
            continue
        if not nullable and isinstance(field.get("anyOf"), list):
            field["anyOf"] = [
                branch for branch in field["anyOf"] if branch != {"type": "null"}
            ]
            # Bounds of a value that may be null stand with its types, one deeper.
            if len(field["anyOf"]) == 1:
                field.update(field.pop("anyOf")[0])
        field["default"] = default_value


def _restore_historical_stebbs_same_switches(definitions: Dict[str, Any]) -> None:
    """Restore non-nullable ``StebbsPhysics.same_*`` definitions before schema 2026.6.dev27."""
    from ..core.model import (  # noqa: PLC0415
        SameAlbedoRoof,
        SameAlbedoWall,
        SameEmissivityRoof,
        SameEmissivityWall,
        _enum_description,
    )

    stebbs_def = definitions.get("StebbsPhysics")
    if not isinstance(stebbs_def, dict):
        return
    props = stebbs_def.get("properties", {})
    historical = {
        "same_albedo_wall": SameAlbedoWall,
        "same_albedo_roof": SameAlbedoRoof,
        "same_emissivity_wall": SameEmissivityWall,
        "same_emissivity_roof": SameEmissivityRoof,
    }
    for name, enum_cls in historical.items():
        field = props.get(name)
        if not isinstance(field, dict):
            continue
        if isinstance(field.get("anyOf"), list):
            field["anyOf"] = [
                branch for branch in field["anyOf"] if branch != {"type": "null"}
            ]
        field["description"] = _enum_description(enum_cls)


def _restore_historical_stebbs_parameters(definitions: Dict[str, Any]) -> None:
    """Restore ``StebbsPhysics.parameters`` as published before schema 2026.6.dev28."""
    stebbs_def = definitions.get("StebbsPhysics")
    if not isinstance(stebbs_def, dict):
        return
    props = stebbs_def.get("properties", {})
    if "parameters" in props or "enabled" not in props:
        return

    definitions.setdefault(
        "StebbsParameterSource",
        {
            "description": (
                "Source of STEBBS parameters when STEBBS is enabled "
                "(``stebbs.enabled=true``).\n\n"
                "Only consulted when STEBBS is enabled; ignored otherwise. "
                "The values equal\nthe non-zero ``StebbsMethod`` codes so the "
                "composed ``stebbsmethod`` column\nis simply "
                "``int(parameters)`` whenever STEBBS is enabled.\n\n"
                "1: DEFAULT - STEBBS uses default parameters\n"
                "2: PROVIDED - STEBBS uses user-specified parameters"
            ),
            "enum": [1, 2],
            "title": "StebbsParameterSource",
            "type": "integer",
        },
    )
    definitions.setdefault(
        "RefValue_StebbsParameterSource_",
        {
            "additionalProperties": False,
            "properties": {
                "value": {"$ref": "#/$defs/StebbsParameterSource"},
                "ref": {
                    "anyOf": [
                        {"$ref": "#/$defs/Reference"},
                        {"type": "null"},
                    ],
                    "default": None,
                },
            },
            "required": ["value"],
            "title": "RefValue[StebbsParameterSource]",
            "type": "object",
        },
    )
    parameters_field = {
        "anyOf": [
            {"$ref": "#/$defs/RefValue_StebbsParameterSource_"},
            {"$ref": "#/$defs/StebbsParameterSource"},
        ],
        "default": 1,
        "description": (
            "Source of STEBBS parameters when STEBBS is enabled "
            "(``stebbs.enabled=true``). Options: 1 (DEFAULT) = STEBBS uses "
            "default parameters; 2 (PROVIDED) = STEBBS uses user-specified "
            "parameters"
        ),
        "read_when": {"kind": "never"},
        "title": "Parameters",
        "unit": None,
    }
    enabled_field = props.get("enabled")
    if isinstance(enabled_field, dict):
        enabled_field["description"] = (
            "Master on/off switch for STEBBS. When false, STEBBS calculations "
            "are disabled and `parameters` is ignored."
        )
    restored: Dict[str, Any] = {}
    for name, field in props.items():
        restored[name] = field
        if name == "enabled":
            restored["parameters"] = parameters_field
    stebbs_def["properties"] = restored


def _restore_historical_day_night_profiles(definitions: Dict[str, Any]) -> None:
    """Restore unconstrained HourlyProfile refs/descriptions published before schema 2026.6.dev24."""
    heat_props = definitions.get("AnthropogenicHeat", {}).get("properties", {})
    if "popprof_24hr" in heat_props:
        heat_props["popprof_24hr"]["$ref"] = "#/$defs/HourlyProfile"
        heat_props["popprof_24hr"]["description"] = (
            "24-hour profile of population density"
        )

    co2_props = definitions.get("CO2Params", {}).get("properties", {})
    if "profile_human_activity_24hr" in co2_props:
        co2_props["profile_human_activity_24hr"]["anyOf"] = [
            {"$ref": "#/$defs/HourlyProfile"},
            {"type": "null"},
        ]
        co2_props["profile_human_activity_24hr"]["description"] = (
            "24-hour profile of human activity"
        )

    hourly_def = definitions.get("HourlyProfile")
    if isinstance(hourly_def, dict):
        hourly_def["description"] = (
            "24-hour profile for diurnal variations.\n\n"
            "Holds two sets of 24 hourly values, one for working days\n"
            "(``working_day``) and one for holidays (``holiday``). Each set is a\n"
            'mapping keyed by the hour, ``"1"`` to ``"24"``, where ``"1"`` is the\n'
            "first hour of the day, starting at 00:00; all 24 keys must be present.\n"
            "The two sets are given together. A profile left out of the\n"
            "configuration takes a uniform 1/24 in both sets.\n\n"
            "Used by the snow, irrigation, anthropogenic-heat, population, traffic\n"
            "and human-activity profiles: ``snow_profile_24hr``, ``wuprofa_24hr``,\n"
            "``wuprofm_24hr``, ``ahprof_24hr``, ``popprof_24hr``,\n"
            "``profile_traffic_24hr`` and ``profile_human_activity_24hr``.\n"
            "The 10-minute STEBBS profiles use ``TenMinuteProfile`` and its setpoint\n"
            "subclasses instead.\n\n"
            "See :doc:`/inputs/yaml/temporal-profiles` for timing and value treatment."
        )

    definitions.pop("DayNightHourlyProfile", None)


def _apply_dev17_doy_json_schema(definitions: Dict[str, Any]) -> None:
    """Emit enforceable Draft 2020-12 bounds and disabled forms for dev17 DOY fields."""
    doy_wrapped_schema = {
        "additionalProperties": False,
        "properties": {
            "value": {
                "anyOf": [
                    {"type": "integer", "minimum": 1, "maximum": 366},
                    {"type": "null"},
                ],
                "title": "Value",
            },
            "ref": {
                "anyOf": [
                    {"$ref": "#/$defs/Reference"},
                    {"type": "null"},
                ],
                "default": None,
            },
        },
        "title": "RefValue[int]",
        "type": "object",
    }
    doy_any_of = [
        doy_wrapped_schema,
        {"type": "integer", "minimum": 1, "maximum": 366},
        {"type": "null"},
    ]
    for model_name, field_names in (
        ("AnthropogenicEmissions", ("startdls", "enddls")),
        ("IrrigationParams", ("ie_start", "ie_end")),
    ):
        props = definitions[model_name]["properties"]
        for field_name in field_names:
            props[field_name]["anyOf"] = deepcopy(doy_any_of)


def _restore_historical_doy_fields(definitions: Dict[str, Any]) -> None:
    """Preserve float day-of-year schema metadata published before schema 2026.6.dev17."""
    anthro_props = definitions["AnthropogenicEmissions"]["properties"]
    for field_name, desc in (
        ("startdls", "Start of daylight savings time in decimal day of year"),
        ("enddls", "End of daylight savings time in decimal day of year"),
    ):
        prop = anthro_props[field_name]
        prop["description"] = desc
        prop["anyOf"] = [
            {
                "anyOf": [
                    {"$ref": "#/$defs/RefValue_float_"},
                    {"type": "number"},
                ],
                "ge": 1,
                "le": 366,
            },
            {"type": "null"},
        ]

    irrig_props = definitions["IrrigationParams"]["properties"]
    for field_name, desc in (
        ("ie_start", "Day of year when irrigation starts"),
        ("ie_end", "Day of year when irrigation ends"),
    ):
        prop = irrig_props[field_name]
        prop["description"] = desc
        prop["anyOf"] = [
            {"$ref": "#/$defs/RefValue_float_"},
            {"type": "number"},
            {"type": "null"},
        ]


def _restore_historical_water_descriptions(definitions: Dict[str, Any]) -> None:
    """Preserve the water-routing metadata published before schema 2026.6.dev12."""
    surface_descriptions = {
        "BsoilProperties": "Water distribution for bare soil",
        "DectrProperties": "Water distribution for deciduous trees",
        "EvetrProperties": "Water distribution for evergreen trees",
        "GrassProperties": "Water distribution for grass",
        "PavedProperties": "Water distribution fractions for paved surfaces",
        "WaterProperties": "Water distribution parameters",
    }
    for model, description in surface_descriptions.items():
        definitions[model]["properties"]["waterdist"]["description"] = description
    # Dev11 did not specify a description for building-surface waterdist.
    definitions["BldgsProperties"]["properties"]["waterdist"].pop("description", None)

    routing = definitions["WaterDistribution"]
    routing["description"] = "Water routing between surface types."
    properties = routing["properties"]
    destinations = {
        "to_paved": "paved",
        "to_bldgs": "building",
        "to_dectr": "deciduous tree",
        "to_evetr": "evergreen tree",
        "to_grass": "grass",
        "to_bsoil": "bare soil",
        "to_water": "water",
    }
    for field, surface in destinations.items():
        properties[field]["description"] = (
            f"Fraction of water redistributed to {surface} surfaces within the grid"
        )
    properties["to_runoff"]["description"] = (
        "Fraction of water going to surface runoff (for impervious surfaces: "
        "paved and buildings)"
    )
    properties["to_soilstore"]["description"] = (
        "Fraction of water going to subsurface soil storage (for pervious "
        "surfaces: vegetation and bare soil)"
    )


def _filter_internal_fields(schema: Dict[str, Any]) -> Dict[str, Any]:
    """
    Remove internal-only fields from schema.

    Args:
        schema: JSON Schema dictionary

    Returns:
        Filtered schema
    """

    def filter_properties(properties: Dict[str, Any]) -> Dict[str, Any]:
        """Recursively filter properties."""
        filtered = {}
        for key, value in properties.items():
            # Skip if marked as internal
            if isinstance(value, dict):
                if value.get("internal_only"):
                    continue
                # Recursively filter nested properties
                if "properties" in value:
                    value = value.copy()
                    value["properties"] = filter_properties(value["properties"])
            filtered[key] = value
        return filtered

    # Filter top-level properties
    if "properties" in schema:
        schema = schema.copy()
        schema["properties"] = filter_properties(schema["properties"])

    # Filter definitions/components
    if "$defs" in schema:
        filtered_defs = {}
        for def_name, def_schema in schema["$defs"].items():
            if "properties" in def_schema:
                def_schema = def_schema.copy()
                def_schema["properties"] = filter_properties(def_schema["properties"])
            filtered_defs[def_name] = def_schema
        schema["$defs"] = filtered_defs

    return schema


def _get_suews_version() -> str:
    """Get current SUEWS version."""
    try:
        from .._version import __version__

        return __version__
    except ImportError:
        return "unknown"


def _get_minimal_example(version: str) -> Dict[str, Any]:
    """
    Get a minimal valid configuration example.

    Returns:
        Minimal configuration dictionary
    """
    properties: Dict[str, Any] = {
        "lat": 51.5,
        "lng": -0.1,
        "alt": 10.0,
        "timezone": 0,
        "surfacearea": 1000000.0,
    }
    if version not in SCHEMA_VERSIONS or Version(version) >= Version("2026.6.dev29"):
        properties.update({
            "z": 40.0,
            "z0m_in": 1.0,
            "zdm_in": 5.0,
            "pipecapacity": 100.0,
            "runofftowater": 0.1,
        })
    return {
        "name": "minimal_config",
        "schema_version": version,
        "description": "Minimal SUEWS configuration example",
        "model": {
            "control": {"tstep": SEC_PER_HOUR, "forcing": {"file": "forcing.txt"}},
            "physics": {},
        },
        "sites": [
            {
                "name": "example_site",
                "gridiv": 1,
                "properties": properties,
            }
        ],
    }


def save_schema(
    output_path: Path,
    version: Optional[str] = None,
    include_internal: bool = False,
    format: str = "json",
) -> None:
    """
    Save JSON Schema to file.

    Args:
        output_path: Path to save schema
        version: Schema version
        include_internal: Include internal fields
        format: Output format ('json' or 'yaml')
    """
    schema = generate_json_schema(version, include_internal)

    output_path.parent.mkdir(parents=True, exist_ok=True)

    if format == "yaml":
        import yaml

        with open(output_path, "w", encoding="utf-8") as f:
            yaml.dump(schema, f, default_flow_style=False, sort_keys=False)
    else:
        with open(output_path, "w", encoding="utf-8") as f:
            json.dump(schema, f, indent=2)

    print(f"Schema saved to {output_path}")


def create_schema_bundle(output_dir: Path, version: Optional[str] = None) -> None:
    """
    Create a complete schema bundle with all formats and documentation.

    Args:
        output_dir: Directory to save schema bundle
        version: Schema version
    """
    version = version or CURRENT_SCHEMA_VERSION
    output_dir = output_dir / f"v{version}"
    output_dir.mkdir(parents=True, exist_ok=True)

    # Generate main schema
    schema = generate_json_schema(version, include_internal=False)

    # Save in multiple formats
    # JSON format
    with open(output_dir / "schema.json", "w", encoding="utf-8") as f:
        json.dump(schema, f, indent=2)

    # YAML format
    import yaml

    with open(output_dir / "schema.yaml", "w", encoding="utf-8") as f:
        yaml.dump(schema, f, default_flow_style=False, sort_keys=False)

    # Minified JSON
    with open(output_dir / "schema.min.json", "w", encoding="utf-8") as f:
        json.dump(schema, f, separators=(",", ":"))

    # Internal schema (with internal fields)
    internal_schema = generate_json_schema(version, include_internal=True)
    with open(output_dir / "schema-internal.json", "w", encoding="utf-8") as f:
        json.dump(internal_schema, f, indent=2)

    # Create README
    readme_content = f"""# SUEWS Configuration Schema v{version}

This directory contains the JSON Schema for SUEWS YAML configuration files.

## Files

- `schema.json` - Main schema in JSON format
- `schema.yaml` - Schema in YAML format for readability
- `schema.min.json` - Minified schema for size-sensitive applications
- `schema-internal.json` - Complete schema including internal fields (for developers)

## Usage

### Validation with Python

```python
import json
import jsonschema
import yaml

# Load schema
with open('schema.json') as f:
    schema = json.load(f)

# Load configuration
with open('my_config.yml') as f:
    config = yaml.safe_load(f)

# Validate
jsonschema.validate(config, schema)
```

### IDE Integration

Many IDEs support JSON Schema for YAML validation:

**VS Code**: Add to your workspace settings:
```json
{{
  "yaml.schemas": {{
    "./schema.json": "*.yml"
  }}
}}
```

**IntelliJ IDEA**: Configure in Settings → Languages & Frameworks → Schemas and DTDs

## Schema Version

- Version: {version}
- Description: {SCHEMA_VERSIONS.get(version, "Current schema version")}

## Online Validation

You can validate your configuration online at:
https://www.jsonschemavalidator.net/

## Support

For issues or questions about the schema, please visit:
https://github.com/UMEP-dev/SUEWS
"""

    with open(output_dir / "README.md", "w", encoding="utf-8") as f:
        f.write(readme_content)

    print(f"Schema bundle created in {output_dir}")
    print(f"Files created:")
    for file in output_dir.glob("*"):
        print(f"  - {file.name}")


def validate_config_against_schema(
    config_path: Path, schema_path: Optional[Path] = None, version: Optional[str] = None
) -> bool:
    """
    Validate a YAML configuration against the schema.

    Args:
        config_path: Path to YAML configuration
        schema_path: Path to schema file (generates if not provided)
        version: Schema version to validate against

    Returns:
        True if valid, False otherwise
    """
    from ...util.converter.yaml_upgrade import load_yaml_bounded  # ruff: ignore[import-outside-top-level]
    import jsonschema

    # Load configuration
    with open(config_path, "r", encoding="utf-8") as f:
        config = load_user_yaml(f)

    # Load or generate schema
    if schema_path:
        with open(schema_path, "r", encoding="utf-8") as f:
            if schema_path.suffix == ".yaml":
                schema = load_yaml_bounded(f)
            else:
                schema = json.load(f)
    else:
        schema = generate_json_schema(version or config.get("schema_version"))

    # Validate
    try:
        jsonschema.validate(config, schema)
        print(
            f"[OK] Configuration is valid against schema v{version or CURRENT_SCHEMA_VERSION}"
        )
        return True
    except jsonschema.ValidationError as e:
        print(f"[ERROR] Validation error: {e.message}")
        print(f"  Path: {' -> '.join(str(p) for p in e.path)}")
        return False
    except jsonschema.SchemaError as e:
        print(f"[ERROR] Schema error: {e.message}")
        return False


def main():
    """Main entry point for schema publisher."""
    parser = argparse.ArgumentParser(
        description="SUEWS Configuration Schema Publisher",
        formatter_class=argparse.RawDescriptionHelpFormatter,
        epilog="""
Examples:
  # Generate current schema
  %(prog)s generate schema.json

  # Generate specific version
  %(prog)s generate schema.json --version 1.0

  # Create complete schema bundle
  %(prog)s bundle ./schemas/

  # Validate configuration
  %(prog)s validate my_config.yml

  # Include internal fields
  %(prog)s generate schema.json --include-internal
        """,
    )

    subparsers = parser.add_subparsers(dest="command", help="Commands")

    # Generate command
    gen_parser = subparsers.add_parser("generate", help="Generate JSON Schema")
    gen_parser.add_argument("output", type=Path, help="Output file path")
    gen_parser.add_argument("--version", help="Schema version")
    gen_parser.add_argument(
        "--include-internal", action="store_true", help="Include internal fields"
    )
    gen_parser.add_argument(
        "--format", choices=["json", "yaml"], default="json", help="Output format"
    )

    # Bundle command
    bundle_parser = subparsers.add_parser("bundle", help="Create schema bundle")
    bundle_parser.add_argument("output_dir", type=Path, help="Output directory")
    bundle_parser.add_argument("--version", help="Schema version")

    # Validate command
    val_parser = subparsers.add_parser("validate", help="Validate configuration")
    val_parser.add_argument("config", type=Path, help="Configuration file")
    val_parser.add_argument("--schema", type=Path, help="Schema file")
    val_parser.add_argument("--version", help="Schema version")

    args = parser.parse_args()

    if args.command == "generate":
        save_schema(
            args.output,
            version=args.version,
            include_internal=args.include_internal,
            format=args.format,
        )
    elif args.command == "bundle":
        create_schema_bundle(args.output_dir, version=args.version)
    elif args.command == "validate":
        success = validate_config_against_schema(
            args.config, schema_path=args.schema, version=args.version
        )
        sys.exit(0 if success else 1)
    else:
        parser.print_help()
        sys.exit(1)


if __name__ == "__main__":
    main()
