"""Guards for the conditionally-required field registry.

The registry is consumed by two unrelated places: the configuration validator,
which emits its message strings, and the documentation generator, which
describes its conditions to readers. Neither notices if the other drifts, so
the coupling is pinned here.
"""

from __future__ import annotations

import copy
from functools import lru_cache
from importlib import import_module
from importlib.resources import files
from pathlib import Path

import pytest
import yaml

from supy import SUEWSSimulation
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.human_activity import (
    AnthropogenicEmissions,
    AnthropogenicHeat,
    CO2Params,
    IrrigationParams,
)
from supy.data_model.core.hydro import StorageDrainParams, WaterDistribution
from supy.data_model.core.ohm import OHMCoefficients
from supy.data_model.core.profile import DayProfile
from supy.data_model.core.site import (
    ArchetypeProperties,
    Conductance,
    DectrProperties,
    EvetrProperties,
    GrassProperties,
    LAIParams,
    LAIPowerCoefficients,
    SiteProperties,
    SnowParams,
    SPARTACUSParams,
    StebbsProperties,
    VegetatedSurfaceProperties,
)
from supy.data_model.core.surface import (
    BldgsProperties,
    BsoilProperties,
    BuildingLayer,
    NonVegetatedSurfaceProperties,
    PavedProperties,
    RoofLayer,
    SurfaceProperties,
    ThermalLayers,
    VerticalLayers,
    WallLayer,
    WaterProperties,
)
from supy.data_model.core.type import RefValue, SurfaceType
from supy.data_model.validation.read_conditions import compile_activation_graph
from supy.data_model.validation.required_fields import (
    BIOGENIC_CO2_REQUIRED,
    BUILDING_REQUIRED,
    BUILDING_REQUIRED_PROVIDED_FAI,
    CO2_ONLY_SCALARS,
    CO2_POINT_SOURCE_REQUIRED,
    CO2_TRAFFIC_TYPE_SCALAR,
    CO2_VEHICLE_ENERGY_SCALAR,
    CONDUCTANCE_REQUIRED,
    DECIDUOUS_REQUIRED,
    DECIDUOUS_REQUIRED_PROVIDED_FAI,
    DOC_REQUIRED_WHEN,
    DRAINAGE_COEFFICIENTS_REQUIRED,
    DYOHM_BUILDING_LAYERS_REQUIRED,
    EVERGREEN_REQUIRED,
    EVERGREEN_REQUIRED_PROVIDED_FAI,
    FACET_RADIATION_REQUIRED,
    FACET_SOIL_REQUIRED,
    HEAT_METABOLISM_SCALARS,
    LAI_CALCULATED_ONLY_REQUIRED,
    LAI_POWER_REQUIRED,
    LAI_REQUIRED,
    LAYER_REQUIRED,
    OHM_COEF_TERMS,
    SNOW_ACTIVE_REQUIRED_FIELDS,
    SOIL_OBSERVED_REQUIRED,
    SOIL_REQUIRED,
    SPARTACUS_VEGETATION_REQUIRED,
    VEGETATION_REQUIRED,
    WATER_DISTRIBUTION_REQUIRED,
    required_when,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SCHEMA", "C-VALID")]

MODELS = {
    "ArchetypeProperties": ArchetypeProperties,
    "Conductance": Conductance,
    "LAIParams": LAIParams,
    "LAIPowerCoefficients": LAIPowerCoefficients,
    "SurfaceProperties": SurfaceProperties,
    "NonVegetatedSurfaceProperties": NonVegetatedSurfaceProperties,
    "VegetatedSurfaceProperties": VegetatedSurfaceProperties,
    "PavedProperties": PavedProperties,
    "BldgsProperties": BldgsProperties,
    "EvetrProperties": EvetrProperties,
    "DectrProperties": DectrProperties,
    "GrassProperties": GrassProperties,
    "BsoilProperties": BsoilProperties,
    "BuildingLayer": BuildingLayer,
    "RoofLayer": RoofLayer,
    "WallLayer": WallLayer,
    "AnthropogenicEmissions": AnthropogenicEmissions,
    "AnthropogenicHeat": AnthropogenicHeat,
    "DayProfile": DayProfile,
    "CO2Params": CO2Params,
    "OHMCoefficients": OHMCoefficients,
    "SiteProperties": SiteProperties,
    "SPARTACUSParams": SPARTACUSParams,
    "SnowParams": SnowParams,
    "StorageDrainParams": StorageDrainParams,
    "ThermalLayers": ThermalLayers,
    "VerticalLayers": VerticalLayers,
    "StebbsProperties": StebbsProperties,
    "IrrigationParams": IrrigationParams,
    "WaterDistribution": WaterDistribution,
    "WaterProperties": WaterProperties,
}

# Field lists the validators consume, keyed by the model that declares them.
# A field added to any of these must also be described in DOC_REQUIRED_WHEN.
RULE_FIELDS_BY_MODEL = {
    "SurfaceProperties": SOIL_OBSERVED_REQUIRED,
    "VegetatedSurfaceProperties": tuple(BIOGENIC_CO2_REQUIRED),
    "PavedProperties": SOIL_OBSERVED_REQUIRED,
    "BldgsProperties": ("faibldg",) + SOIL_OBSERVED_REQUIRED,
    "EvetrProperties": SOIL_OBSERVED_REQUIRED + tuple(BIOGENIC_CO2_REQUIRED),
    "DectrProperties": SOIL_OBSERVED_REQUIRED + tuple(BIOGENIC_CO2_REQUIRED),
    "GrassProperties": SOIL_OBSERVED_REQUIRED + tuple(BIOGENIC_CO2_REQUIRED),
    "BsoilProperties": SOIL_OBSERVED_REQUIRED,
    "LAIPowerCoefficients": tuple(LAI_POWER_REQUIRED),
    "OHMCoefficients": OHM_COEF_TERMS,
    "SnowParams": SNOW_ACTIVE_REQUIRED_FIELDS,
    "StorageDrainParams": DRAINAGE_COEFFICIENTS_REQUIRED,
    "IrrigationParams": ("h_maintain", "internalwateruse_h"),
    "CO2Params": (
        *CO2_ONLY_SCALARS,
        CO2_TRAFFIC_TYPE_SCALAR,
        CO2_VEHICLE_ENERGY_SCALAR,
        *HEAT_METABOLISM_SCALARS,
    ),
    "ThermalLayers": DYOHM_BUILDING_LAYERS_REQUIRED,
    **{
        name: (*FACET_RADIATION_REQUIRED, *FACET_SOIL_REQUIRED)
        for name in ("BuildingLayer", "RoofLayer", "WallLayer")
    },
    "VerticalLayers": tuple(LAYER_REQUIRED),
    "SPARTACUSParams": tuple(SPARTACUS_VEGETATION_REQUIRED),
    "StebbsProperties": (
        "reduction_factor_shading",
        "temperature_threshold_shading",
        "radiation_threshold_shading",
    ),
    "WaterDistribution": tuple(
        {field for fields in WATER_DISTRIBUTION_REQUIRED.values() for field in fields}
    ),
}

ALL_TABLES = (
    LAI_REQUIRED,
    LAI_CALCULATED_ONLY_REQUIRED,
    CONDUCTANCE_REQUIRED,
    BUILDING_REQUIRED,
    BUILDING_REQUIRED_PROVIDED_FAI,
    EVERGREEN_REQUIRED,
    EVERGREEN_REQUIRED_PROVIDED_FAI,
    DECIDUOUS_REQUIRED,
    DECIDUOUS_REQUIRED_PROVIDED_FAI,
    CO2_POINT_SOURCE_REQUIRED,
    SOIL_REQUIRED,
    FACET_SOIL_REQUIRED,
    FACET_RADIATION_REQUIRED,
    LAYER_REQUIRED,
    SPARTACUS_VEGETATION_REQUIRED,
)

EXPECTED_TABLES = {
    "VEGETATION_REQUIRED": {
        "alb_min": (
            "The lowest albedo is required for active vegetation",
            "Add the lowest albedo the surface has in a year (0 to 1)",
        ),
        "alb_max": (
            "The highest albedo is required for active vegetation",
            "Add the highest albedo the surface has in a year (0 to 1)",
        ),
        "max_conductance": (
            "The maximum surface conductance is required for active vegetation",
            "Add the maximum surface conductance in mm s-1",
        ),
    },
    "LAI_REQUIRED": {
        "lai_min": (
            "Minimum LAI is required for active vegetation",
            "Add the leaf area index of the leaf-off season",
        ),
        "lai_max": (
            "Maximum LAI is required for active vegetation",
            "Add maximum leaf area index for full leaf-on conditions",
        ),
    },
    "LAI_CALCULATED_ONLY_REQUIRED": {
        "base_temperature": (
            "Base temperature is required for active vegetation",
            "Add the base temperature for growing degree day accumulation",
        ),
        "base_temperature_senescence": (
            "Senescence base temperature is required for active vegetation",
            "Add the base temperature for senescence degree day accumulation",
        ),
        "gdd_base": (
            "The growing degree days that start leaf growth are required",
            "Add the growing degree days at which leaves start to grow (0 for no threshold)",
        ),
        "sdd_base": (
            "The senescence degree days that start leaf off are required",
            "Add the senescence degree days at which leaves start to fall "
            "(0 for no threshold, otherwise negative)",
        ),
    },
    "CONDUCTANCE_REQUIRED": {
        "g_max": (
            "Surface conductance scaling coefficient is required for active vegetation",
            "Add g_max for evapotranspiration calculations",
        ),
        "g_k": (
            "Solar radiation response parameter is required for active vegetation",
            "Add g_k for evapotranspiration calculations",
        ),
        "g_q_base": (
            "Vapour pressure deficit base parameter is required for active vegetation",
            "Add g_q_base for evapotranspiration calculations",
        ),
        "g_q_shape": (
            "Vapour pressure deficit shape parameter is required for active vegetation",
            "Add g_q_shape for evapotranspiration calculations",
        ),
        "g_t": (
            "Temperature response parameter is required for active vegetation",
            "Add g_t for evapotranspiration calculations",
        ),
        "g_sm": (
            "Soil moisture response parameter is required for active vegetation",
            "Add g_sm for evapotranspiration calculations",
        ),
        "kmax": (
            "Maximum shortwave radiation parameter is required for active vegetation",
            "Add kmax for evapotranspiration calculations",
        ),
        "s1": (
            "Lower soil moisture threshold is required for active vegetation",
            "Add s1 for evapotranspiration calculations",
        ),
        "s2": (
            "Soil moisture dependence parameter is required for active vegetation",
            "Add s2 for evapotranspiration calculations",
        ),
        "tl": (
            "Lower temperature threshold is required for active vegetation",
            "Add tl for evapotranspiration calculations",
        ),
        "th": (
            "Upper temperature threshold is required for active vegetation",
            "Add th for evapotranspiration calculations",
        ),
    },
    "BUILDING_REQUIRED": {
        "bldgh": (
            "Building height is required when buildings are active",
            "Add building height in meters",
        ),
    },
    "BUILDING_REQUIRED_PROVIDED_FAI": {
        "faibldg": (
            "Building frontal area index is required when buildings are active",
            "Add frontal area index for wind and roughness calculations",
        ),
    },
    "EVERGREEN_REQUIRED": {
        "height_evergreen_tree": (
            "Evergreen tree height is required when evergreen vegetation is active",
            "Add evergreen tree height in meters",
        ),
    },
    "EVERGREEN_REQUIRED_PROVIDED_FAI": {
        "fai_evergreen_tree": (
            "Evergreen tree frontal area index is required when evergreen vegetation is active",
            "Add evergreen tree frontal area index",
        ),
    },
    "DECIDUOUS_REQUIRED": {
        "height_deciduous_tree": (
            "Deciduous tree height is required when deciduous vegetation is active",
            "Add deciduous tree height in meters",
        ),
        "porosity_min_deciduous": (
            "The lowest porosity is required when deciduous vegetation is active",
            "Add the porosity of the trees in full leaf (0.1 to 0.9)",
        ),
        "porosity_max_deciduous": (
            "The highest porosity is required when deciduous vegetation is active",
            "Add the porosity of the trees without leaves (0.1 to 0.9)",
        ),
        "capacity_max_deciduous": (
            "The largest storage capacity is required when deciduous vegetation is active",
            "Add the water the trees hold in full leaf, in mm",
        ),
        "capacity_min_deciduous": (
            "The smallest storage capacity is required when deciduous vegetation is active",
            "Add the water the trees hold without leaves, in mm",
        ),
    },
    "DECIDUOUS_REQUIRED_PROVIDED_FAI": {
        "fai_deciduous_tree": (
            "Deciduous tree frontal area index is required when deciduous vegetation is active",
            "Add deciduous tree frontal area index",
        ),
    },
    "CO2_POINT_SOURCE_REQUIRED": {
        "emission_co2_point_source": (
            "CO2 point source is required when the emissions method uses it",
            "Add the whole-grid CO2 point source in kg C per day (0 if there is none)",
        ),
    },
    "SOIL_REQUIRED": {
        "soil_depth": (
            "Soil depth is required for active non-water surfaces",
            "Add soil depth in millimetres beneath this surface",
        ),
        "soil_store_capacity": (
            "Soil store capacity is required for active non-water surfaces",
            "Add maximum water storage capacity of the soil layer in kg m-2",
        ),
        "saturated_hydraulic_conductivity": (
            "Saturated hydraulic conductivity is required for active non-water surfaces",
            "Add saturated hydraulic conductivity of the soil layer in mm s-1",
        ),
    },
    "FACET_SOIL_REQUIRED": {
        "soil_store_capacity": (
            "Soil store capacity is required for each roof and wall layer when "
            "EHC resolves the facets",
            "Add the maximum water storage capacity of this layer in kg m-2",
        ),
    },
    "FACET_RADIATION_REQUIRED": {
        "alb": (
            "Albedo is required for each roof and wall layer of a site with buildings",
            "Add the shortwave albedo of this layer (0 to 1)",
        ),
        "emis": (
            "Emissivity is required for each roof and wall layer of a site with buildings",
            "Add the longwave emissivity of this layer (0 to 1)",
        ),
    },
    "LAYER_REQUIRED": {
        "height": (
            "Layer boundaries are required for SPARTACUS",
            "Add the heights of the layer boundaries in m, from 0 upward (nlayer + 1)",
        ),
        "building_frac": (
            "Building fractions are required for SPARTACUS",
            "Add the building plan area fraction of each layer, 0 where it has none",
        ),
        "building_scale": (
            "Building diameters are required for a site with buildings",
            "Add the building diameter in m of each layer",
        ),
        "veg_frac": (
            "Vegetation fractions are required for a site with trees",
            "Add the vegetation plan area fraction of each layer, 0 where it has none",
        ),
        "veg_scale": (
            "Vegetation scales are required for a site with trees",
            "Add the horizontal vegetation scale in m of each layer",
        ),
        "roofs": (
            "Roof properties are required for each layer",
            "Add one entry per layer to roofs, from the lowest layer upward",
        ),
        "walls": (
            "Wall properties are required for each layer",
            "Add one entry per layer to walls, from the lowest layer upward",
        ),
    },
    "SPARTACUS_VEGETATION_REQUIRED": {
        "veg_contact_fraction_const": (
            "The contact fraction is required for a site with trees and buildings",
            "Add the fraction of the vegetation edge that touches walls (0 to 1)",
        ),
        "veg_fsd_const": (
            "The variability of the vegetation is required for two vegetation regions",
            "Add the fractional standard deviation of the vegetation extinction",
        ),
    },
}


def test_documented_fields_exist_on_their_models() -> None:
    """Every documented condition names a field that really exists."""
    # ARRANGE / ACT
    missing = [
        f"{model_name}.{field}"
        for model_name, fields in DOC_REQUIRED_WHEN.items()
        for field in fields
        if field not in MODELS[model_name].model_fields
    ]

    # ASSERT
    assert not missing


def test_every_required_field_has_a_documented_condition() -> None:
    """A field the validator can demand must be explainable to the reader."""
    # ARRANGE
    documented = {field for fields in DOC_REQUIRED_WHEN.values() for field in fields}

    # ACT
    undocumented = {field for table in ALL_TABLES for field in table} - documented

    # ASSERT
    assert not undocumented


def test_every_physics_rule_field_has_a_documented_condition() -> None:
    """Fields the physics-dependent validators demand are described on their model."""
    # ARRANGE / ACT
    undocumented = [
        f"{model_name}.{field}"
        for model_name, fields in RULE_FIELDS_BY_MODEL.items()
        for field in fields
        if field not in DOC_REQUIRED_WHEN.get(model_name, {})
    ]

    # ASSERT
    assert not undocumented


@pytest.mark.parametrize(
    ("model_name", "field", "option"),
    [
        ("LAIParams", "base_temperature", "``model.physics.laimethod``"),
        ("LAIPowerCoefficients", "growth_gdd", "``model.physics.laimethod``"),
        ("VegetatedSurfaceProperties", "alpha_bio_co2", "``model.physics.emissions``"),
        ("EvetrProperties", "resp_a", "``model.physics.emissions``"),
        ("BldgsProperties", "faibldg", "``model.physics.frontal_area_index``"),
        ("BldgsProperties", "faibldg", "``model.physics.roughness_sublayer``"),
        ("ThermalLayers", "dz", "``model.physics.storage_heat``"),
        ("RoofLayer", "soil_store_capacity", "``model.physics.net_radiation``"),
        ("WallLayer", "soil_store_capacity", "``model.physics.storage_heat``"),
        ("OHMCoefficients", "a1", "``model.physics.storage_heat``"),
        ("OHMCoefficients", "a1", "``model.physics.snow_use``"),
        ("SnowParams", "snow_density_min", "``model.physics.snow_use``"),
        ("StorageDrainParams", "drain_coef_1", "``drain_eq``"),
        ("IrrigationParams", "h_maintain", "``model.physics.water_use``"),
        ("IrrigationParams", "internalwateruse_h", "``model.physics.water_use``"),
        ("StebbsProperties", "reduction_factor_shading", "``internal_shading``"),
        ("CO2Params", "emission_co2_point_source", "``model.physics.emissions``"),
        ("CO2Params", "emission_factor_co2_fuel", "``model.physics.emissions``"),
        ("CO2Params", "emission_factor_energy_vehicle", "``model.physics.emissions``"),
        ("CO2Params", "emission_heat_metabolism_max", "``model.physics.emissions``"),
        ("SurfaceProperties", "soil_field_capacity", "``model.physics.soil_moisture``"),
    ],
)
def test_physics_conditions_name_their_option(
    model_name: str, field: str, option: str
) -> None:
    """A physics-dependent condition names the option that triggers it."""
    # ARRANGE / ACT / ASSERT
    assert option in required_when(model_name, field)


def test_water_distribution_conditions_name_the_right_surfaces() -> None:
    """Each destination's condition lists the owning surfaces and validation rules."""
    # ARRANGE / ACT / ASSERT
    for surface, fields in WATER_DISTRIBUTION_REQUIRED.items():
        for field in WaterDistribution.model_fields:
            if not field.startswith("to_"):
                continue
            condition = required_when("WaterDistribution", field)
            named = f"``{surface}``" in condition
            assert named == (field in fields), (surface, field)
            assert "``sfr > 0``" in condition
            assert "``sfr == 0``" in condition
            assert "inapplicable destinations" in condition
            assert "normalised to absent" in condition
            assert "post-load mutations fail" in condition


_YAML_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


def _load_yaml(text: str):
    return yaml.load(text, Loader=_YAML_LOADER)


def _dump_yaml(payload) -> str:
    return yaml.dump(payload, Dumper=_YAML_DUMPER)


@lru_cache(maxsize=1)
def _sample_raw_template() -> dict:
    return _load_yaml(
        (files("supy") / "sample_data" / "sample_config.yml").read_text(
            encoding="utf-8"
        )
    )


def _load_sample_raw() -> dict:
    return copy.deepcopy(_sample_raw_template())


@lru_cache(maxsize=1)
def _compact_waterdist_raw_template() -> dict:
    """Engine-valid sample dict without unrelated bulky inactive profiles.

    Drops inactive STEBBS, building archetype, vertical layers, snow, and
    24-hour irrigation/CO2 profiles while preserving all land-cover, OHM,
    drainage, and water-distribution blocks so ``validate_for_engine()`` and
    YAML round-trips exercise the real schema without redundant profile I/O.
    """
    raw = copy.deepcopy(_sample_raw_template())
    props = raw["sites"][0]["properties"]
    for key in ("building_archetype", "stebbs", "vertical_layers", "snow"):
        props.pop(key, None)
    irrigation = props.get("irrigation")
    if isinstance(irrigation, dict):
        irrigation.pop("wuprofa_24hr", None)
        irrigation.pop("wuprofm_24hr", None)
    co2 = props.get("anthropogenic_emissions", {}).get("co2")
    if isinstance(co2, dict):
        co2.pop("profile_traffic_24hr", None)
        co2.pop("profile_human_activity_24hr", None)
    return raw


def _load_compact_waterdist_raw() -> dict:
    return copy.deepcopy(_compact_waterdist_raw_template())


def test_water_distribution_missing_field_rejected_by_from_yaml(
    tmp_path: Path,
) -> None:
    """Omitting a required waterdist destination fails SUEWSConfig.from_yaml()."""
    # ARRANGE
    raw = _load_sample_raw()
    del raw["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"]["to_runoff"]
    cfg_path = tmp_path / "missing_to_runoff.yml"
    cfg_path.write_text(_dump_yaml(raw), encoding="utf-8")

    # ACT / ASSERT
    with pytest.raises(ValueError, match="Missing required field to_runoff for paved"):
        SUEWSConfig.from_yaml(str(cfg_path))


def test_water_distribution_null_refvalue_rejected_by_from_yaml(
    tmp_path: Path,
) -> None:
    """Passing {value: null} on a waterdist destination fails SUEWSConfig.from_yaml()."""
    # ARRANGE
    raw = _load_sample_raw()
    raw["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"]["to_runoff"] = {
        "value": None
    }
    cfg_path = tmp_path / "null_to_runoff.yml"
    cfg_path.write_text(_dump_yaml(raw), encoding="utf-8")

    # ACT / ASSERT
    with pytest.raises(ValueError, match="Missing required field to_runoff for paved"):
        SUEWSConfig.from_yaml(str(cfg_path))


def test_water_distribution_non_unit_sum_rejected_by_from_yaml(
    tmp_path: Path,
) -> None:
    """A waterdist block whose fractions do not sum to 1.0 fails SUEWSConfig.from_yaml()."""
    # ARRANGE
    raw = _load_sample_raw()
    raw["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"]["to_runoff"] = {
        "value": 0.5
    }
    cfg_path = tmp_path / "bad_sum.yml"
    cfg_path.write_text(_dump_yaml(raw), encoding="utf-8")

    # ACT / ASSERT
    with pytest.raises(ValueError, match=r"Water distribution sum must be 1\.0"):
        SUEWSConfig.from_yaml(str(cfg_path))


@pytest.mark.parametrize(
    ("case", "payload"),
    [
        ("omitted", None),
        ("null", None),
        ("wrapped-null", {"value": None}),
    ],
)
def test_water_distribution_null_or_omitted_disallowed_terminal_accepted(
    case: str, payload: object, tmp_path: Path
) -> None:
    """Omitted, null, and wrapped-null inactive terminal aliases load and keep to_runoff."""
    # ARRANGE
    raw = _load_sample_raw()
    dist = raw["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"]
    if case != "omitted":
        dist["to_soilstore"] = payload
    if case == "wrapped-null":
        dist["to_paved"] = {"value": None}
    cfg_path = tmp_path / f"paved_soilstore_{case}.yml"
    cfg_path.write_text(_dump_yaml(raw), encoding="utf-8")

    # ACT
    cfg_yaml = SUEWSConfig.from_yaml(str(cfg_path))
    cfg_dict = SUEWSConfig.from_dict(raw)

    # ASSERT - to_df_state must preserve to_runoff=0.98 and self-slot=0.0 (no NaN)
    for cfg in (cfg_yaml, cfg_dict):
        df_state = cfg.to_df_state()
        assert df_state.loc[1, ("waterdist", "(0, 0)")] == pytest.approx(0.0)
        assert df_state.loc[1, ("waterdist", "(7, 0)")] == pytest.approx(0.98)


@pytest.mark.parametrize(
    ("case", "payload"),
    [
        ("int-zero", 0),
        ("float-zero", 0.0),
        ("neg-zero", -0.0),
        ("wrapped-int-zero", {"value": 0}),
        ("wrapped-float-zero", {"value": 0.0}),
        ("wrapped-neg-zero", {"value": -0.0}),
        ("wrapped-zero-with-ref", {"value": 0.0, "ref": {"desc": "legacy zero"}}),
    ],
)
def test_water_distribution_load_normalises_paved_zero_soilstore_to_none(
    case: str, payload: object, tmp_path: Path
) -> None:
    """Explicit numeric zero in paved.to_soilstore normalises to None on load."""
    # ARRANGE
    run_rust = import_module("supy._run_rust")
    raw = _load_compact_waterdist_raw()
    raw["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"][
        "to_soilstore"
    ] = payload
    raw["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"]["to_paved"] = (
        payload
    )
    cfg_path = tmp_path / f"paved_zero_{case}.yml"
    cfg_path.write_text(_dump_yaml(raw), encoding="utf-8")

    # ACT
    cfg_yaml = SUEWSConfig.from_yaml(str(cfg_path))
    cfg_dict = SUEWSConfig.from_dict(raw)
    cfg_init = SUEWSConfig(**raw)

    # ASSERT
    for cfg in (cfg_yaml, cfg_dict, cfg_init):
        dist = cfg.sites[0].properties.land_cover.paved.waterdist
        assert dist.to_soilstore is None
        assert dist.to_paved is None
        assert "to_soilstore" not in dist.model_fields_set
        assert "to_paved" not in dist.model_fields_set
        assert dist.to_runoff.value == pytest.approx(0.98)
        assert dist.to_grass.value == pytest.approx(0.02)
        cfg.validate_for_engine()
        df_state = cfg.to_df_state()
        assert df_state.loc[1, ("waterdist", "(0, 0)")] == pytest.approx(0.0)
        assert df_state.loc[1, ("waterdist", "(4, 0)")] == pytest.approx(0.02)
        assert df_state.loc[1, ("waterdist", "(7, 0)")] == pytest.approx(0.98)
        engine_yaml = run_rust.config_to_engine_yaml(cfg)
        engine_doc = _load_yaml(engine_yaml)
        paved_dist = engine_doc["sites"][0]["properties"]["land_cover"]["paved"][
            "waterdist"
        ]
        assert "to_soilstore" not in paved_dist
        assert "to_paved" not in paved_dist


@pytest.mark.parametrize(
    ("surface", "disallowed_field"),
    [
        ("paved", "to_soilstore"),
        ("paved", "to_paved"),
        ("bldgs", "to_soilstore"),
        ("bldgs", "to_bldgs"),
        ("dectr", "to_runoff"),
        ("dectr", "to_dectr"),
        ("evetr", "to_runoff"),
        ("evetr", "to_evetr"),
        ("grass", "to_runoff"),
        ("grass", "to_grass"),
        ("bsoil", "to_runoff"),
        ("bsoil", "to_bsoil"),
    ],
)
def test_water_distribution_load_zero_normalised_and_nonzero_rejected_all_surfaces(
    surface: str, disallowed_field: str, tmp_path: Path
) -> None:
    """All 12 inapplicable slots normalise 0.0 to None at load and reject non-zero/bool."""
    # ARRANGE / ACT / ASSERT (a): explicit zero normalises to None on all surfaces.
    raw_zero = _load_compact_waterdist_raw()
    raw_zero["sites"][0]["properties"]["land_cover"][surface]["waterdist"][
        disallowed_field
    ] = {"value": 0.0}
    cfg_zero_path = tmp_path / f"{surface}_{disallowed_field}_zero.yml"
    cfg_zero_path.write_text(_dump_yaml(raw_zero), encoding="utf-8")
    cfg_zero = SUEWSConfig.from_yaml(str(cfg_zero_path))
    dist_zero = getattr(cfg_zero.sites[0].properties.land_cover, surface).waterdist
    assert getattr(dist_zero, disallowed_field) is None
    assert disallowed_field not in dist_zero.model_fields_set
    cfg_zero.validate_for_engine()

    # ARRANGE / ACT / ASSERT (b): non-zero inapplicable value fails on load.
    raw_nonzero = _load_compact_waterdist_raw()
    raw_nonzero["sites"][0]["properties"]["land_cover"][surface]["waterdist"][
        disallowed_field
    ] = {"value": 0.5}
    cfg_nonzero_path = tmp_path / f"{surface}_{disallowed_field}_nonzero.yml"
    cfg_nonzero_path.write_text(_dump_yaml(raw_nonzero), encoding="utf-8")
    pattern = rf"Disallowed water distribution field {disallowed_field} for {surface}"
    with pytest.raises(ValueError, match=pattern):
        SUEWSConfig.from_yaml(str(cfg_nonzero_path))
    with pytest.raises(ValueError, match=pattern):
        SUEWSConfig.from_dict(raw_nonzero)
    with pytest.raises(ValueError, match=pattern):
        SUEWSConfig(**raw_nonzero)

    # ARRANGE / ACT / ASSERT (c): bool inapplicable value (even False) fails on load.
    for bool_payload in (False, {"value": False}, True, {"value": True}):
        raw_bool = _load_compact_waterdist_raw()
        raw_bool["sites"][0]["properties"]["land_cover"][surface]["waterdist"][
            disallowed_field
        ] = bool_payload
        with pytest.raises(ValueError, match=disallowed_field):
            SUEWSConfig.from_dict(raw_bool)


def test_water_distribution_direct_init_normalises_zero_and_rejects_nonzero() -> None:
    """Direct WaterDistribution(surface_type, ...) normalises 0.0 and rejects non-zero/bool."""
    # ACT / ASSERT (a): explicit zero normalises to None at construction.
    paved_zero = WaterDistribution(
        SurfaceType.PAVED, to_soilstore=0.0, to_paved=RefValue(value=-0.0)
    )
    assert paved_zero.to_soilstore is None
    assert paved_zero.to_paved is None
    paved_zero.validate_distribution(SurfaceType.PAVED)

    grass_zero = WaterDistribution(SurfaceType.GRASS, to_runoff=0)
    assert grass_zero.to_runoff is None
    grass_zero.validate_distribution(SurfaceType.GRASS)

    # ACT / ASSERT (b): non-zero and bool fail at construction.
    with pytest.raises(
        ValueError, match="Disallowed water distribution field to_soilstore for paved"
    ):
        WaterDistribution(SurfaceType.PAVED, to_soilstore=0.5)
    with pytest.raises(
        ValueError, match="Disallowed water distribution field to_paved for paved"
    ):
        WaterDistribution(SurfaceType.PAVED, to_paved=0.5)
    with pytest.raises(
        ValueError, match="Disallowed water distribution field to_runoff for grass"
    ):
        WaterDistribution(SurfaceType.GRASS, to_runoff=0.5)
    with pytest.raises(ValueError, match="to_soilstore"):
        WaterDistribution(SurfaceType.PAVED, to_soilstore=False)

    # ACT / ASSERT (c): post-construction mutation setting 0.0 fails strict validation.
    paved_zero.to_soilstore = RefValue(value=0.0)
    with pytest.raises(
        ValueError, match="Disallowed water distribution field to_soilstore for paved"
    ):
        paved_zero.validate_distribution(SurfaceType.PAVED)


def test_water_distribution_water_surface_null_allowed_non_null_rejected(
    tmp_path: Path,
) -> None:
    """water.waterdist: null loads cleanly while any mapping is rejected."""
    # ARRANGE
    raw_null = _load_sample_raw()
    raw_null["sites"][0]["properties"]["land_cover"]["water"]["waterdist"] = None
    path_null = tmp_path / "water_null.yml"
    path_null.write_text(_dump_yaml(raw_null), encoding="utf-8")

    raw_bad = _load_sample_raw()
    raw_bad["sites"][0]["properties"]["land_cover"]["water"]["waterdist"] = {
        "to_paved": {"value": 0.5}
    }
    path_bad = tmp_path / "water_bad.yml"
    path_bad.write_text(_dump_yaml(raw_bad), encoding="utf-8")

    # ACT / ASSERT
    cfg = SUEWSConfig.from_yaml(str(path_null))
    assert cfg.sites[0].properties.land_cover.water.waterdist is None
    with pytest.raises(
        ValueError, match="Water surface should not have water distribution"
    ):
        SUEWSConfig.from_yaml(str(path_bad))


@pytest.mark.parametrize(
    "bad_value", [-0.1, -999.0, float("nan"), float("inf"), 1.5]
)
def test_water_distribution_invalid_numeric_values_rejected(
    bad_value: float, tmp_path: Path
) -> None:
    """Negative, sentinel (-999), >1, inf, and NaN waterdist fractions are rejected."""
    # ARRANGE: YAML/dict construction path
    raw = _load_sample_raw()
    raw["sites"][0]["properties"]["land_cover"]["paved"]["waterdist"]["to_runoff"] = {
        "value": bad_value
    }
    cfg_path = tmp_path / "invalid_numeric.yml"
    cfg_path.write_text(_dump_yaml(raw), encoding="utf-8")

    # ACT / ASSERT: parse-time rejection names to_runoff
    with pytest.raises(ValueError, match="to_runoff"):
        SUEWSConfig.from_yaml(str(cfg_path))
    with pytest.raises(ValueError, match="to_runoff"):
        SUEWSConfig.from_dict(raw)

    # ARRANGE / ACT / ASSERT: non-vacuous direct validate_distribution & handoff
    # check after in-place mutation (bypassing Pydantic ge=0, le=1 parsing).
    cfg_live = SUEWSConfig.from_dict(_load_sample_raw())
    dist = cfg_live.sites[0].properties.land_cover.paved.waterdist
    dist.to_runoff = RefValue(value=bad_value)
    exact_pattern = (
        r"Invalid water distribution value for to_runoff on paved: "
        r"expected a finite fraction in \[0, 1\]"
    )
    with pytest.raises(ValueError, match=exact_pattern):
        dist.validate_distribution(SurfaceType.PAVED)
    with pytest.raises(ValueError, match=exact_pattern):
        cfg_live.validate_for_engine()


@pytest.mark.parametrize("bad_bool", [True, False])
def test_water_distribution_bool_value_rejected_after_mutation(bad_bool: bool) -> None:
    """Boolean values assigned to waterdist fractions are rejected explicitly."""
    # ARRANGE
    cfg = SUEWSConfig.from_dict(_load_sample_raw())
    dist = cfg.sites[0].properties.land_cover.paved.waterdist
    dist.to_runoff = RefValue(value=bad_bool)

    # ACT / ASSERT
    exact_pattern = (
        r"Invalid water distribution value for to_runoff on paved: "
        r"expected a finite fraction in \[0, 1\]"
    )
    with pytest.raises(ValueError, match=exact_pattern):
        dist.validate_distribution(SurfaceType.PAVED)
    with pytest.raises(ValueError, match=exact_pattern):
        cfg.validate_for_engine()


def _apply_mutable_waterdist_case(cfg: SUEWSConfig, case: str) -> None:
    land_cover = cfg.sites[0].properties.land_cover
    if case == "paved-to-soilstore-zero":
        land_cover.paved.waterdist.to_soilstore = RefValue(value=0.0)
    elif case == "paved-self-routing":
        land_cover.paved.waterdist.to_paved = RefValue(value=0.0)
    elif case == "grass-to-runoff-zero":
        land_cover.grass.waterdist.to_runoff = RefValue(value=0.0)
    elif case == "paved-broken-sum":
        land_cover.paved.waterdist.to_runoff = RefValue(value=0.5)
    elif case == "paved-missing-wrapped-null":
        land_cover.paved.waterdist.to_runoff = RefValue(value=None)
    elif case == "paved-missing-none":
        land_cover.paved.waterdist.to_runoff = None
    elif case == "paved-compensating-out-of-bounds":
        land_cover.paved.waterdist.to_grass = RefValue(value=-0.1)
        land_cover.paved.waterdist.to_runoff = RefValue(value=1.1)
    elif case == "paved-sentinel-minus-999":
        land_cover.paved.waterdist.to_runoff = RefValue(value=-999.0)
    elif case == "paved-nan":
        land_cover.paved.waterdist.to_runoff = RefValue(value=float("nan"))
    elif case == "paved-waterdist-none":
        land_cover.paved.waterdist = None
    elif case == "water-surface-has-waterdist":
        land_cover.water.waterdist = WaterDistribution(to_paved=0.5)
    else:
        raise AssertionError(f"Unknown case: {case}")


@pytest.mark.parametrize(
    ("case", "expected_pattern"),
    [
        (
            "paved-to-soilstore-zero",
            r"Disallowed water distribution field to_soilstore for paved",
        ),
        (
            "paved-self-routing",
            r"Disallowed water distribution field to_paved for paved",
        ),
        (
            "grass-to-runoff-zero",
            r"Disallowed water distribution field to_runoff for grass",
        ),
        ("paved-broken-sum", r"Water distribution sum must be 1\.0"),
        ("paved-missing-wrapped-null", r"Missing required field to_runoff for paved"),
        ("paved-missing-none", r"Missing required field to_runoff for paved"),
        (
            "paved-compensating-out-of-bounds",
            r"Invalid water distribution value for to_grass on paved",
        ),
        (
            "paved-sentinel-minus-999",
            r"Invalid water distribution value for to_runoff on paved",
        ),
        (
            "paved-nan",
            r"Invalid water distribution value for to_runoff on paved",
        ),
        ("paved-waterdist-none", r"Water distribution required for paved"),
        (
            "water-surface-has-waterdist",
            r"Water surface should not have water distribution",
        ),
    ],
)
def test_water_distribution_in_place_mutations_rejected_at_all_handoffs(
    case: str, expected_pattern: str
) -> None:
    """In-place waterdist mutations are caught by every public handoff path."""
    # ARRANGE
    run_rust = import_module("supy._run_rust")
    cfg = SUEWSConfig.from_dict(_load_sample_raw())
    _apply_mutable_waterdist_case(cfg, case)

    # ACT / ASSERT
    with pytest.raises(ValueError, match=expected_pattern):
        cfg.validate_water_distributions()
    with pytest.raises(ValueError, match=expected_pattern):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match=expected_pattern):
        cfg.to_df_state()
    with pytest.raises(ValueError, match=expected_pattern):
        run_rust.config_to_engine_yaml(cfg)
    with pytest.raises(ValueError, match=expected_pattern):
        run_rust._grid_config_jsons(cfg)
    sim = SUEWSSimulation()
    with pytest.raises(ValueError, match=expected_pattern):
        sim.update_config(cfg, auto_load_forcing=False)
    assert sim.config is None


def test_water_distribution_inactive_surface_omission_and_activation_handoffs() -> None:
    """Inactive (sfr == 0) surfaces may omit owning destinations until activated."""
    # ARRANGE: evetr and bsoil have sfr == 0 in sample_config.yml.
    run_rust = import_module("supy._run_rust")
    raw = _load_sample_raw()
    lc = raw["sites"][0]["properties"]["land_cover"]
    assert lc["evetr"]["sfr"]["value"] == pytest.approx(0.0)
    assert lc["bsoil"]["sfr"]["value"] == pytest.approx(0.0)
    del lc["evetr"]["waterdist"]["to_soilstore"]
    lc["bsoil"]["waterdist"] = {}

    # ACT: inactive omission loads and exports cleanly across all handoffs.
    cfg = SUEWSConfig.from_dict(raw)
    cfg.validate_for_engine()
    df_state = cfg.to_df_state()
    assert df_state.loc[1, ("waterdist", "(7, 2)")] == pytest.approx(0.0)
    assert df_state.loc[1, ("waterdist", "(7, 5)")] == pytest.approx(0.0)
    assert run_rust.config_to_engine_yaml(cfg)
    grid_ids, grid_jsons = run_rust._grid_config_jsons(cfg)
    assert grid_ids == [1]
    assert len(grid_jsons) == 1

    # Round-tripping through df_state keeps inactive surfaces valid without
    # fabricating unit-sum routing, so reactivating sfr > 0 still fails.
    cfg_from_df = SUEWSConfig.from_df_state(df_state)
    cfg_from_df.validate_for_engine()
    cfg_from_df.sites[0].properties.land_cover.bsoil.sfr = RefValue(value=0.05)
    cfg_from_df.sites[0].properties.land_cover.paved.sfr = RefValue(value=0.38)
    with pytest.raises(
        ValueError,
        match=r"Invalid surface configuration for bsoil: "
        r"Water distribution sum must be 1\.0",
    ):
        cfg_from_df.validate_for_engine()

    # Non-zero disallowed destinations remain refused on inactive (sfr == 0) surfaces,
    # while explicit zero normalises to None at load and fails if re-introduced later.
    raw_disallowed_zero = _load_sample_raw()
    raw_disallowed_zero["sites"][0]["properties"]["land_cover"]["evetr"]["waterdist"][
        "to_runoff"
    ] = {"value": 0.0}
    cfg_evetr_zero = SUEWSConfig.from_dict(raw_disallowed_zero)
    assert cfg_evetr_zero.sites[0].properties.land_cover.evetr.waterdist.to_runoff is None
    cfg_evetr_zero.sites[0].properties.land_cover.evetr.waterdist.to_runoff = RefValue(
        value=0.0
    )
    with pytest.raises(
        ValueError,
        match=r"sites\[0\] \(KCL, gridiv=1\): Invalid surface configuration for evetr: "
        r"Disallowed water distribution field to_runoff for evetr",
    ):
        cfg_evetr_zero.validate_for_engine()

    raw_disallowed = _load_sample_raw()
    raw_disallowed["sites"][0]["properties"]["land_cover"]["evetr"]["waterdist"][
        "to_runoff"
    ] = {"value": 0.5}
    with pytest.raises(
        ValueError,
        match=r"sites\[0\] \(KCL, gridiv=1\): Invalid surface configuration for evetr: "
        r"Disallowed water distribution field to_runoff for evetr",
    ):
        SUEWSConfig.from_dict(raw_disallowed)

    # Activating evetr from sfr=0 to sfr=0.05 (keeping sum(sfr)=1) fails at every handoff
    # naming sites[0], site name, gridiv, surface, and missing destination.
    cfg.sites[0].properties.land_cover.evetr.sfr = RefValue(value=0.05)
    cfg.sites[0].properties.land_cover.paved.sfr = RefValue(value=0.38)
    expected = (
        r"sites\[0\] \(KCL, gridiv=1\): Invalid surface configuration for evetr: "
        r"Missing required field to_soilstore for evetr"
    )
    with pytest.raises(ValueError, match=expected):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match=expected):
        cfg.to_df_state()
    with pytest.raises(ValueError, match=expected):
        run_rust.config_to_engine_yaml(cfg)
    with pytest.raises(ValueError, match=expected):
        run_rust._grid_config_jsons(cfg)
    sim = SUEWSSimulation()
    with pytest.raises(ValueError, match=expected):
        sim.update_config(cfg, auto_load_forcing=False)
    assert sim.config is None


def test_validate_for_engine_enforces_non_null_ref_values_and_waterdist() -> None:
    """SUEWSConfig.validate_for_engine owns both RefValue null and waterdist checks."""
    # ARRANGE: mutate min_res_bioco2.value = None under active biogenic CO2 (method 22).
    raw = _load_sample_raw()
    raw["model"]["physics"]["emissions"] = {"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_local"}}
    cfg = SUEWSConfig.from_dict(raw)
    cfg.sites[0].properties.land_cover.grass.min_res_bioco2.value = None

    # ACT / ASSERT
    with pytest.raises(ValueError, match="min_res_bioco2"):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match="min_res_bioco2"):
        cfg.to_df_state()


def test_water_distribution_valid_multi_step_mutation_passes_all_handoffs() -> None:
    """Multi-step valid edits and clearing a disallowed field pass every handoff."""
    # ARRANGE
    run_rust = import_module("supy._run_rust")
    cfg = SUEWSConfig.from_dict(_load_sample_raw())
    dist = cfg.sites[0].properties.land_cover.paved.waterdist

    # Step 1 leaves sum at 0.98 temporarily; step 2 restores sum to 1.0.
    dist.to_runoff = RefValue(value=0.96)
    dist.to_grass = RefValue(value=0.04)

    # Setting and then clearing a disallowed field back to None/wrapped-null recovers.
    dist.to_soilstore = RefValue(value=0.0)
    with pytest.raises(ValueError, match="to_soilstore"):
        cfg.validate_water_distributions()
    dist.to_soilstore = RefValue(value=None)

    # ACT
    cfg.validate_water_distributions()
    df_state = cfg.to_df_state()
    engine_yaml = run_rust.config_to_engine_yaml(cfg)
    grid_ids, grid_jsons = run_rust._grid_config_jsons(cfg)
    sim = SUEWSSimulation()
    sim.update_config(cfg, auto_load_forcing=False)

    # ASSERT
    assert df_state.loc[1, ("waterdist", "(4, 0)")] == pytest.approx(0.04)
    assert df_state.loc[1, ("waterdist", "(7, 0)")] == pytest.approx(0.96)
    assert "to_runoff" in engine_yaml
    assert grid_ids == [1]
    assert len(grid_jsons) == 1
    assert sim.config is cfg


def test_shading_conditions_follow_the_fields() -> None:
    """Documented shading modes are the ones with which the fields are needed."""
    # ARRANGE / ACT / ASSERT
    block = "sites.*.properties.stebbs"
    for field in RULE_FIELDS_BY_MODEL["StebbsProperties"]:
        modes = compile_activation_graph().choices_that_need(
            f"{block}.{field}", f"{block}.internal_shading"
        )
        assert modes
        assert required_when("StebbsProperties", field).endswith(
            "``internal_shading`` is "
            + " or ".join(f"``{mode:g}``" for mode in sorted(modes))
        )


def test_message_strings_are_frozen() -> None:
    """Pin every user-facing annotated-YAML message and fix string."""
    # ARRANGE
    actual_tables = {
        "VEGETATION_REQUIRED": VEGETATION_REQUIRED,
        "LAI_REQUIRED": LAI_REQUIRED,
        "LAI_CALCULATED_ONLY_REQUIRED": LAI_CALCULATED_ONLY_REQUIRED,
        "CONDUCTANCE_REQUIRED": CONDUCTANCE_REQUIRED,
        "BUILDING_REQUIRED": BUILDING_REQUIRED,
        "BUILDING_REQUIRED_PROVIDED_FAI": BUILDING_REQUIRED_PROVIDED_FAI,
        "EVERGREEN_REQUIRED": EVERGREEN_REQUIRED,
        "EVERGREEN_REQUIRED_PROVIDED_FAI": EVERGREEN_REQUIRED_PROVIDED_FAI,
        "DECIDUOUS_REQUIRED": DECIDUOUS_REQUIRED,
        "DECIDUOUS_REQUIRED_PROVIDED_FAI": DECIDUOUS_REQUIRED_PROVIDED_FAI,
        "CO2_POINT_SOURCE_REQUIRED": CO2_POINT_SOURCE_REQUIRED,
        "SOIL_REQUIRED": SOIL_REQUIRED,
        "FACET_SOIL_REQUIRED": FACET_SOIL_REQUIRED,
        "FACET_RADIATION_REQUIRED": FACET_RADIATION_REQUIRED,
        "LAYER_REQUIRED": LAYER_REQUIRED,
        "SPARTACUS_VEGETATION_REQUIRED": SPARTACUS_VEGETATION_REQUIRED,
    }

    # ACT / ASSERT
    assert actual_tables == EXPECTED_TABLES


def test_required_when_returns_condition_or_empty() -> None:
    """The generator lookup answers for known fields and declines otherwise."""
    # ARRANGE / ACT / ASSERT
    assert "``model.physics.laimethod`` is ``modelled``" in required_when(
        "LAIParams", "base_temperature_senescence"
    )
    assert required_when("BldgsProperties", "bldgh").startswith(
        "buildings are present"
    )
    # store_cap (derived) and store_max (unread fallback) are not in DOC_REQUIRED_WHEN;
    # type_traffic_rate is enforced under detailed emissions.
    assert not required_when("StorageDrainParams", "store_cap")
    assert not required_when("StorageDrainParams", "store_max")
    assert "``co2.anthropogenic`` set to ``detailed``" in required_when(
        "CO2Params", "type_traffic_rate"
    )
    assert not required_when("LAIParams", "not_a_field")


def _load_config(path_yaml: Path, clock: str, **dls: float) -> SUEWSConfig:
    """Load a configuration through the public YAML path."""
    config = {
        "sites": [
            {
                "properties": {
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
                    "anthropogenic_emissions": dls,
                }
            }
        ],
        "model": {
            "control": {"output": {"timestamp_reference": clock}},
            "physics": {"emissions": "observed"},
        },
    }
    path_yaml.write_text(_dump_yaml(config), encoding="utf-8")
    return SUEWSConfig.from_yaml(str(path_yaml))


@pytest.mark.parametrize(
    ("missing", "given"), [("startdls", "enddls"), ("enddls", "startdls")]
)
def test_documented_dls_condition_matches_validator(
    missing: str, given: str, tmp_path: Path
) -> None:
    """The documented DLS conditions are the ones the validator enforces."""
    # ARRANGE
    path_yaml = tmp_path / "config.yml"
    window = {"startdls": 86.0, "enddls": 303.0}
    condition = required_when("AnthropogenicEmissions", missing)

    # ACT / ASSERT - the daylight output clock needs the whole window ...
    assert "timestamp_reference: daylight" in condition
    with pytest.raises(ValueError, match="timestamp_reference='daylight' requires"):
        _load_config(path_yaml, "daylight", **{given: window[given]})
    _load_config(path_yaml, "daylight", **window)

    # ... and so does giving the other end, whatever the clock ...
    assert f"``{given}`` is given" in condition
    with pytest.raises(ValueError, match=f"Only {given} is set while {missing} is missing or null"):
        _load_config(path_yaml, "follow", **{given: window[given]})

    # ... but otherwise the window may be omitted.
    _load_config(path_yaml, "follow")
    _load_config(path_yaml, "utc")
