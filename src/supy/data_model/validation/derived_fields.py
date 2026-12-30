"""Registries of fields that need no value from the user.

Fields declared with ``default=None`` should not be documented as unchecked
no-default inputs (gh#2076) when either:

- their omitted value is resolved from other inputs at validation, run or
  save time (for example ``StorageDrainParams.store_cap`` falling back to
  ``store_max`` and vegetated ``alb_id`` computed from initial LAI and surface
  albedo limits): ``DOC_DERIVED_DEFAULT``; or
- the model never reads them when omitted (for example the unread
  ``soil_density`` and the soil store of the water surface, which the
  water-balance kernel skips): ``DOC_UNUSED_WHEN_OMITTED``.

A third registry, ``DERIVED_BY_DEFAULT``, holds the fields that do have a
default, where that default stands for a value the model finds itself.

Keeping these descriptions in registries lets the documentation generator
render accurate status lines and lets tests verify every recorded entry
against both the Pydantic models and the generated pages.
"""

from __future__ import annotations

_ALB_ID_TREE_DERIVATION = (
    "initial LAI (``lai_id``), LAI limits (``lai_min``, ``lai_max``), and "
    "surface albedo limits (``alb_min``, ``alb_max``) when omitted "
    "(increasing with LAI from ``alb_min`` to ``alb_max``)"
)
_ALB_ID_GRASS_DERIVATION = (
    "initial LAI (``lai_id``), LAI limits (``lai_min``, ``lai_max``), and "
    "surface albedo limits (``alb_min``, ``alb_max``) when omitted "
    "(decreasing with LAI from ``alb_max`` to ``alb_min``)"
)
_ALB_ID_VEG_DERIVATION = (
    "initial LAI (``lai_id``), LAI limits (``lai_min``, ``lai_max``), and "
    "surface albedo limits (``alb_min``, ``alb_max``) when omitted "
    "(trees increase with LAI from ``alb_min`` to ``alb_max``; "
    "grass decreases with LAI from ``alb_max`` to ``alb_min``)"
)

_STORE_CAP_DERIVATION = "``store_max`` when omitted"

# Map of Pydantic model class name -> {field_name: derivation phrase}.
# Each entry corresponds to a runtime resolver in ``src/supy/``
# (BaseStorageParams._current_store_cap, SUEWSConfig.set_default_vegetation_albedo,
# SUEWSConfig.validate_schema_compatibility, SUEWSSimulation.run and
# SUEWSSimulation._resolve_save_settings, SUEWSOutput.save).
DOC_DERIVED_DEFAULT: dict[str, dict[str, str]] = {
    "BaseStorageParams": {"store_cap": _STORE_CAP_DERIVATION},
    "StorageDrainParams": {"store_cap": _STORE_CAP_DERIVATION},
    "WaterStorageParams": {"store_cap": _STORE_CAP_DERIVATION},
    "InitialStateVeg": {
        "alb_id": _ALB_ID_VEG_DERIVATION,
    },
    "InitialStateEvetr": {
        "alb_id": _ALB_ID_TREE_DERIVATION,
    },
    "InitialStateDectr": {
        "alb_id": _ALB_ID_TREE_DERIVATION,
    },
    "InitialStateGrass": {
        "alb_id": _ALB_ID_GRASS_DERIVATION,
    },
    "OutputControl": {
        "freq": (
            "the hourly interval (``3600`` s) when omitted; output resampled to a "
            "fixed frequency is by default saved at its held interval, whatever this "
            "field says"
        ),
        "dir": "the current working directory when omitted",
        "groups": (
            "the list ``['SUEWS', 'DailyState']`` when omitted, for text output and "
            "streamed Parquet output; Parquet saved after an unstreamed run "
            "holds every group"
        ),
    },
    "ModelControl": {
        "start_time": "the first row of the forcing data when omitted",
        "end_time": "the last row of the forcing data when omitted",
    },
    "SUEWSConfig": {
        "schema_version": "the current schema version when omitted",
    },
}

# Fields whose declared default stands for another value, which the model puts in
# its place during the run. They are kept apart from ``DOC_DERIVED_DEFAULT``
# because they do have a default, which the reference shows. Each phrase quotes
# that default.
DERIVED_BY_DEFAULT: dict[str, dict[str, str]] = {
    "VerticalLayers": {
        "veg_ext": (
            "the leaf area index of the trees during the run, in each layer given "
            "as ``-999``. A site that leaves the list out gets ``-999`` in every layer"
        ),
    },
    "StebbsProperties": {
        "temperature_air_indoor_initial": (
            "a fixed 20 degC in the implicit EHC scheme when the value is ``0`` "
            "(the default), unless STEBBS gives the indoor temperature"
        ),
    },
    "OutputControl": {
        "timestamp_reference": (
            "``model.control.forcing.timestamp_reference`` when left at "
            "``follow`` (the default)"
        ),
    },
}

_SOIL_DENSITY_UNUSED = "not read by the model"
_WATER_SOIL_UNUSED = (
    "no effect on results for the water surface (the soil store is "
    "modelled only for non-water surfaces)"
)
_WATER_DRAINAGE_UNUSED = "not read by the model, because water does not drain"
_GROWING_SEASON_UNUSED = "not read by the model"
_STORE_MAX_UNUSED = (
    "not read by the model; used only as the value of ``store_cap`` "
    "when ``store_cap`` is omitted"
)
_REFERENCE_UNUSED = "bibliographic metadata, not read by the model"

# Map of Pydantic model class name -> {field_name: reason}. Each entry is a
# ``default=None`` field that no validator requires and that the model run
# does not read when it is omitted. The reason completes "Optional; ...".
DOC_UNUSED_WHEN_OMITTED: dict[str, dict[str, str]] = {
    "SurfaceProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "NonVegetatedSurfaceProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "VegetatedSurfaceProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "PavedProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "BldgsProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "EvetrProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "DectrProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "GrassProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "BsoilProperties": {"soil_density": _SOIL_DENSITY_UNUSED},
    "WaterProperties": {
        "soil_density": _SOIL_DENSITY_UNUSED,
        "soil_depth": _WATER_SOIL_UNUSED,
        "soil_store_capacity": _WATER_SOIL_UNUSED,
        "saturated_hydraulic_conductivity": _WATER_SOIL_UNUSED,
        "soil_field_capacity": _WATER_SOIL_UNUSED,
    },
    "LAIParams": {
        "gdd_full": _GROWING_SEASON_UNUSED,
        "sdd_full": _GROWING_SEASON_UNUSED,
    },
    "OutputControl": {
        "stream_chunk": "omit to keep the run's output in memory until it is saved",
    },
    "Reference": {
        "desc": _REFERENCE_UNUSED,
        "ID": _REFERENCE_UNUSED,
        "DOI": _REFERENCE_UNUSED,
    },
    "SoilObservationConfig": {
        "bulk_density": (
            "not read by the model run; needed only to convert gravimetric "
            "soil-moisture observations with "
            "``supy.util.soil_moisture_to_content``"
        ),
    },
    "BaseStorageParams": {"store_max": _STORE_MAX_UNUSED},
    "StorageDrainParams": {"store_max": _STORE_MAX_UNUSED},
    "WaterStorageParams": {
        "store_max": _STORE_MAX_UNUSED,
        "drain_coef_1": _WATER_DRAINAGE_UNUSED,
        "drain_coef_2": _WATER_DRAINAGE_UNUSED,
    },
}


def derived_default(model_name: str, field_name: str) -> str:
    """Return the runtime derivation phrase for *field_name* on *model_name*.

    Parameters
    ----------
    model_name : str
        Concrete Pydantic model class name.
    field_name : str
        Field name declared on (or inherited by) *model_name*.

    Returns
    -------
    str
        Derivation phrase for the configuration reference, or ``""`` when
        no runtime derivation is recorded.
    """
    return DOC_DERIVED_DEFAULT.get(model_name, {}).get(field_name, "")


def unused_when_omitted(model_name: str, field_name: str) -> str:
    """Return why *field_name* on *model_name* may be omitted unused.

    Parameters
    ----------
    model_name : str
        Concrete Pydantic model class name.
    field_name : str
        Field name declared on (or inherited by) *model_name*.

    Returns
    -------
    str
        Reason for the configuration reference, or ``""`` when the field is
        not recorded as unused when omitted.
    """
    return DOC_UNUSED_WHEN_OMITTED.get(model_name, {}).get(field_name, "")
