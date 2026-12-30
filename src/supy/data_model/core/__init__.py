"""
SUEWS Core Data Model Definitions

This module contains all core data structures, models, and types for SUEWS.
"""

# Configuration
from .config import SUEWSConfig, init_config_from_yaml

# Core models
from .site import (
    Site,
    SiteProperties,
    EvetrProperties,
    DectrProperties,
    GrassProperties,
)
from .model import Model, ModelPhysics, ModelControl
from .surface import (
    SurfaceProperties,
    PavedProperties,
    BldgsProperties,
    BsoilProperties,
    WaterProperties,
    VerticalLayers,
    ThermalLayers,
)
from .state import InitialStates

# Parameters
from .human_activity import (
    AnthropogenicEmissions,
    AnthropogenicHeat,
    CO2Params,
    IrrigationParams,
)
from .hydro import WaterDistribution, StorageDrainParams, WaterStorageParams
from .ohm import OHM_Coefficient_season_wetness, SnowOHMCoefficients
from .profile import DayProfile, WeeklyProfile, HourlyProfile

# Types
from .type import RefValue, Reference, SurfaceType
from .timezone_enum import TimezoneOffset

# Parameter provenance & resolution
from .provenance import (
    UserProvenance,
    capture_provenance_from_document,
    capture_provenance_from_model,
)
from .resolution import (
    DEFAULT_RELATION_ORDER,
    DerivedValue,
    ParameterRelation,
    RelationOutcome,
    RelationRegistry,
    ResolutionConflict,
    ResolutionContext,
    ResolutionReport,
    get_default_registry,
    resolve_config_parameters,
)

__all__ = [
    # Configuration
    "SUEWSConfig",
    "init_config_from_yaml",
    # Core models
    "Site",
    "SiteProperties",
    "Model",
    "ModelPhysics",
    "ModelControl",
    # Surface
    "SurfaceProperties",
    "PavedProperties",
    "BldgsProperties",
    "EvetrProperties",
    "DectrProperties",
    "GrassProperties",
    "BsoilProperties",
    "WaterProperties",
    "VerticalLayers",
    "ThermalLayers",
    # State
    "InitialStates",
    # Parameters
    "AnthropogenicEmissions",
    "AnthropogenicHeat",
    "CO2Params",
    "IrrigationParams",
    "WaterDistribution",
    "StorageDrainParams",
    "WaterStorageParams",
    "OHM_Coefficient_season_wetness",
    "SnowOHMCoefficients",
    # Profiles
    "DayProfile",
    "WeeklyProfile",
    "HourlyProfile",
    # Types
    "RefValue",
    "Reference",
    "SurfaceType",
    "TimezoneOffset",
    # Parameter provenance & resolution
    "DEFAULT_RELATION_ORDER",
    "DerivedValue",
    "ParameterRelation",
    "RelationOutcome",
    "RelationRegistry",
    "ResolutionConflict",
    "ResolutionContext",
    "ResolutionReport",
    "UserProvenance",
    "capture_provenance_from_document",
    "capture_provenance_from_model",
    "get_default_registry",
    "resolve_config_parameters",
]
