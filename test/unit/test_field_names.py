"""The field-name ledger and the views computed from it (#2690 PR 1).

``supy.data_model.core.field_names`` records every YAML field rename once, as
a dated event. These tests check the events against each other (the
invariants) and every rename table that readers and writers use today against
the matching view of the ledger (the equivalence).

Each difference that exists today is listed by name in
``LISTED_DIFFERENCES`` with a one-line reason and the pull request that settles
it. The equivalence test fails when a new difference appears and when a listed
one disappears, so the list cannot go stale.
"""

from itertools import pairwise
import json
from pathlib import Path

import pytest

from supy.data_model.configuration.version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
)
from supy.data_model.core import (
    field_names as fn,
    field_renames as fr,
    physics_families as pf,
)
from supy.data_model.core.site import ArchetypeProperties, StebbsProperties
from supy.data_model.validation.pipeline import phase_a
from supy.util.converter import yaml_upgrade as yu

pytestmark = [pytest.mark.unit, pytest.mark.cfg]

_MISSING = object()
_LINEAGE = tuple(SCHEMA_VERSIONS)
_PR2 = "#2690 PR 2"


def _listed(table, keys, reason, settled_by=_PR2):
    return {(table, key): (reason, settled_by) for key in keys}


_COLUMN_D_STOP = (
    "target is the name before the #1452 Column D rename, a stop inside the "
    "collapsed 2026.5 cycle; a later table finishes the hop"
)
_CYCLE_SNAKE_STOP = (
    "target is the #1334/#1337 snake_case spelling, a stop inside the "
    "collapsed 2026.5 cycle; later tables finish the hops"
)
_CAT1_STOP = (
    "target is the #1256 Category 1 spelling, the 2026.5 shape before the "
    "dev cycle was collapsed into 2026.5"
)
_MIGRATION_ONLY = (
    "pre-2026.4 spelling renamed only by the upgrade handlers; the loader and "
    "the raw-YAML readers do not accept it"
)
_PUBLIC_KEPT = "public alias, kept as written by the raw-YAML readers"
_MASTER_TOGGLE = (
    "master toggle splits by value into stebbs.enabled + stebbs.parameters "
    "(guard stebbs_master_toggle); code handles it, not this table"
)
_SOIL_FORK = (
    "targets the 2026.5 name; the 2026.6.dev9 rename stays in the guarded "
    "handler (soil_observed_contract)"
)

_ARCH_COLUMN_D_PASCAL = (
    "CoolingSetpointTemperature",
    "CoolingSetpointTemperatureProfile",
    "HeatingSetpointTemperature",
    "HeatingSetpointTemperatureProfile",
    "MaxHeatingPower",
    "MaximumHotWaterHeatingPower",
)
_ARCH_COLUMN_D_SNAKE = (
    "cooling_setpoint_temperature",
    "cooling_setpoint_temperature_profile",
    "heating_setpoint_temperature",
    "heating_setpoint_temperature_profile",
    "max_heating_power",
    "maximum_hot_water_heating_power",
)
_STEBBS_COLUMN_D_DEV8 = (
    "hot_water_flow_profile",
    "hot_water_flow_rate",
    "hot_water_heating_setpoint_temperature",
    "hot_water_surface_area",
    "hot_water_tank_surface_area",
    "hot_water_vessel_external_wall_convection_coefficient",
    "hot_water_vessel_internal_wall_convection_coefficient",
    "mains_water_temperature",
    "max_cooling_power",
)
_STEBBS_PASCAL_CYCLE_STOP = (
    "AnnualMeanAirTemperature",
    "ApplianceProfile",
    "CoolingSystemCOP",
    "DHWDensity",
    "DHWSpecificHeatCapacity",
    "DHWSurfaceArea",
    "DHWVesselDensity",
    "DHWVesselExternalWallConvectionCoefficient",
    "DHWVesselInternalWallConvectionCoefficient",
    "DHWVesselSpecificHeatCapacity",
    "DHWVesselWallConductivity",
    "DHWVesselWallEmissivity",
    "DHWVesselWallThickness",
    "DHWWaterVolume",
    "ExternalGroundConductivity",
    "FloorInternalConvectionCoefficient",
    "GroundDepth",
    "HeatingSystemEfficiency",
    "HotWaterFlowProfile",
    "HotWaterFlowRate",
    "HotWaterHeatingEfficiency",
    "HotWaterHeatingSetpointTemperature",
    "HotWaterTankExternalWallConvectionCoefficient",
    "HotWaterTankInternalWallConvectionCoefficient",
    "HotWaterTankSpecificHeatCapacity",
    "HotWaterTankWallConductivity",
    "HotWaterTankWallDensity",
    "HotWaterTankWallEmissivity",
    "InitialIndoorTemperature",
    "InitialOutdoorTemperature",
    "InternalMassConvectionCoefficient",
    "LatentSensibleRatio",
    "LightingIlluminanceThreshold",
    "LightingPowerDensity",
    "MainsWaterTemperature",
    "MaxCoolingPower",
    "MetabolismThreshold",
    "MonthMeanAirTemperature_diffmax",
    "RoofExternalConvectionCoefficient",
    "RoofInternalConvectionCoefficient",
    "VentilationRate",
    "WallExternalConvectionCoefficient",
    "WallInternalConvectionCoefficient",
    "WaterTankSurfaceArea",
    "WaterTankWallThickness",
    "WindowExternalConvectionCoefficient",
    "WindowInternalConvectionCoefficient",
)
_STEBBS_DEV3_KEYS = (
    "dhw_density",
    "dhw_specific_heat_capacity",
    "dhw_surface_area",
    "dhw_vessel_density",
    "dhw_vessel_external_wall_convection_coefficient",
    "dhw_vessel_internal_wall_convection_coefficient",
    "dhw_vessel_specific_heat_capacity",
    "dhw_vessel_wall_conductivity",
    "dhw_vessel_wall_emissivity",
    "dhw_vessel_wall_thickness",
    "dhw_water_volume",
    "water_tank_surface_area",
    "water_tank_wall_thickness",
)
_MODELPHYSICS_CAT1_KEYS = (
    "emissionsmethod",
    "faimethod",
    "gsmodel",
    "netradiationmethod",
    "rcmethod",
    "roughlenheatmethod",
    "roughlenmommethod",
    "rsllevel",
    "rslmethod",
    "smdmethod",
    "stabilitymethod",
    "stebbsmethod",
    "storageheatmethod",
    "waterusemethod",
)
_SNOW_CAT1_KEYS = (
    "preciplimit",
    "preciplimitalb",
    "radmeltfact",
    "snowlimbldg",
    "snowlimpaved",
    "tempmeltfact",
)
_ARCH_EXT_KEYS = (
    "RoofextCp",
    "RoofextDensity",
    "RoofextEffectiveConductivity",
    "RoofextThickness",
    "WallextCp",
    "WallextDensity",
    "WallextEffectiveConductivity",
    "WallextThickness",
)
_PUBLIC_ALIASES = ("leaf_area_index", "parameter_source", "snow")
_PRE_2026_4 = (
    "DeepSoilTemperature",
    "IndoorAirStartTemperature",
    "OutdoorAirStartTemperature",
    "Roofx1",
    "Wallx1",
)
_MASTER_SPELLINGS = ("stebbs", "stebbs_method", "stebbsmethod")

# (table, key) -> (reason, pull request that settles it).
LISTED_DIFFERENCES: dict[tuple[str, str], tuple[str, str]] = {
    **_listed("ARCHETYPEPROPERTIES_RENAMES", _ARCH_COLUMN_D_PASCAL, _COLUMN_D_STOP),
    **_listed("ARCHETYPEPROPERTIES_DEV7_RENAMES", _ARCH_COLUMN_D_SNAKE, _COLUMN_D_STOP),
    **_listed(
        "ARCHETYPEPROPERTIES_DEV3_RENAMES",
        ("water_tank_water_volume",),
        _CYCLE_SNAKE_STOP,
    ),
    **_listed("STEBBSPROPERTIES_RENAMES", _STEBBS_PASCAL_CYCLE_STOP, _CYCLE_SNAKE_STOP),
    **_listed("STEBBSPROPERTIES_DEV3_RENAMES", _STEBBS_DEV3_KEYS, _CYCLE_SNAKE_STOP),
    **_listed("STEBBSPROPERTIES_DEV8_RENAMES", _STEBBS_COLUMN_D_DEV8, _COLUMN_D_STOP),
    **_listed(
        "STEBBSPROPERTIES_DEV8_RENAMES",
        ("daylight_control",),
        "records the Rule 2 hop that #1452 reverses; daylight_control is current again",
    ),
    **_listed(
        "STEBBSPROPERTIES_DEV8_RENAMES_PYDANTIC",
        _STEBBS_COLUMN_D_DEV8,
        _COLUMN_D_STOP,
    ),
    **_listed("STEBBS_PHYSICS_LEAF_RENAMES", _MASTER_SPELLINGS, _MASTER_TOGGLE),
    **_listed(
        "yaml_upgrade._STEBBS_PHYSICS_LEAF_RENAMES_TO_DEV12",
        _MASTER_SPELLINGS,
        _MASTER_TOGGLE,
    ),
    **_listed("RAW_YAML_FIELD_RENAMES", _PUBLIC_ALIASES, _PUBLIC_KEPT),
    **_listed("RAW_YAML_FIELD_RENAMES", _PRE_2026_4, _MIGRATION_ONLY),
    **_listed(
        "RAW_YAML_FIELD_RENAMES",
        ("cp",),
        "only the Phase A validator accepts thermal-layer cp, at any depth; "
        "where it applies is a visible change (Ting Sun, 6 Dec 2026)",
    ),
    **_listed("phase_a.RENAMED_PARAMS", _PUBLIC_ALIASES, _PUBLIC_KEPT),
    **_listed("phase_a.RENAMED_PARAMS", _PRE_2026_4, _MIGRATION_ONLY),
    **_listed(
        "phase_a.RENAMED_PARAMS",
        ("diagmethod", "localclimatemethod"),
        "pre-2025.12 spelling with no lineage version to date it",
    ),
    **_listed(
        "ModelPhysics loader",
        ("outer_cap_fraction",),
        "the loader tables skip it; fold_stebbs_physics moves it straight to "
        "stebbs.capacitance",
    ),
    **_listed("ArchetypeProperties loader", ("Roofx1", "Wallx1"), _MIGRATION_ONLY),
    **_listed(
        "StebbsProperties loader",
        (
            "DeepSoilTemperature",
            "IndoorAirStartTemperature",
            "OutdoorAirStartTemperature",
        ),
        _MIGRATION_ONLY,
    ),
    **_listed(
        "yaml_upgrade._MODELPHYSICS_CAT1_RENAMES", _MODELPHYSICS_CAT1_KEYS, _CAT1_STOP
    ),
    **_listed("yaml_upgrade._SNOWPARAMS_CAT1_RENAMES", _SNOW_CAT1_KEYS, _CAT1_STOP),
    **_listed(
        "yaml_upgrade._ARCH_EXT_RENAMES_2026_5_TO_DEV1",
        _ARCH_EXT_KEYS,
        "target is the #1327 Category 5 spelling, a stop inside the collapsed "
        "2026.5 cycle",
    ),
    **_listed("yaml_upgrade.MODELPHYSICS_SUFFIX_RENAMES", ("smd_method",), _SOIL_FORK),
    **_listed("yaml_upgrade.ALL_FIELD_RENAMES", ("smdmethod",), _SOIL_FORK),
}


# -- Views used by the comparisons --------------------------------------------


def _bridge_inverse(owner):
    """Bridge spelling -> current flat name, for every renamed field."""
    names = set(fn.renames_for(owner).values())
    return {
        fn.bridge_name(owner, name): name
        for name in names
        if fn.bridge_name(owner, name) != name
    }


def _bridge_by_spelling(owner):
    """Every accepted spelling -> the bridge spelling of its field."""
    accepted = fn.renames_for(owner)
    spellings = set(accepted) | set(accepted.values())
    view = {}
    for spelling in spellings:
        bridge = fn.bridge_name(owner, accepted.get(spelling, spelling))
        if bridge != spelling:
            view[spelling] = bridge
    return view


def _own_view(view, owner):
    """The entries of *owner*'s view that its base classes do not already give.

    A per-class table holds only that class's own names; the loader applies
    the base classes' tables too (see the per-owner loaders below).
    """
    inherited = {}
    for base in fn._scope(owner) - {owner}:
        inherited.update(view(base))
    return {k: v for k, v in view(owner).items() if inherited.get(k, _MISSING) != v}


def _public(owner):
    """Public alias spelling -> internal name."""
    return {
        spelling: name
        for spelling, name in fn.renames_for(owner).items()
        if fn.rank(owner, spelling)[1] == fn.ROLE_PUBLIC
    }


def _step_renames(v_from, v_to, owner):
    return {
        event.old: event.new
        for event in fn.step(v_from, v_to, owner)
        if event.kind == "rename"
    }


def _newly_retired(owner, version):
    before = _LINEAGE[_LINEAGE.index(version) - 1]
    now, then = fn.retired(owner, version), fn.retired(owner, before)
    return {spelling: why for spelling, why in now.items() if spelling not in then}


def _loader(owner, tables):
    """Apply *tables* in order, as the owner's Pydantic shim does."""
    accepted = fn.renames_for(owner)
    spellings = set(accepted).union(*(set(table) for table in tables))
    composed = {}
    for spelling in spellings:
        name = spelling
        for table in tables:
            name = table.get(name, name)
        if name != spelling:
            composed[spelling] = name
    return composed, accepted


def _own_entries(fork, source):
    """The entries a yaml_upgrade fork changes relative to its source table."""
    return {key: value for key, value in fork.items() if source.get(key) != value}


def _specs():
    """Return label -> (table, view, full).

    With ``full`` the key sets are compared too; otherwise only the table's
    keys are checked (the per-owner loader comparisons cover completeness).
    """
    mp, arch, stebbs = "ModelPhysics", "ArchetypeProperties", "StebbsProperties"
    accepted = fn.renames_for
    leaf = {k: f"stebbs.{v}" for k, v in fr.STEBBS_PHYSICS_LEAF_RENAMES.items()}
    leaf_dev12 = {k: f"stebbs.{v}" for k, v in yu._STEBBS_PHYSICS_LEAF_RENAMES_TO_DEV12}
    specs = {
        # field_renames.py
        "MODELPHYSICS_RENAMES": (fr.MODELPHYSICS_RENAMES, _bridge_inverse(mp), True),
        "MODELPHYSICS_SUFFIX_RENAMES": (
            fr.MODELPHYSICS_SUFFIX_RENAMES,
            accepted(mp),
            False,
        ),
        "MODELPHYSICS_SOIL_RENAMES": (
            fr.MODELPHYSICS_SOIL_RENAMES,
            accepted(mp),
            False,
        ),
        "MODELPHYSICS_DEV12_RENAMES": (
            fr.MODELPHYSICS_DEV12_RENAMES,
            accepted(mp),
            False,
        ),
        "SURFACEPROPERTIES_RENAMES": (
            fr.SURFACEPROPERTIES_RENAMES,
            _bridge_inverse("SurfaceProperties"),
            True,
        ),
        "SURFACEPROPERTIES_ANOHM_RENAMES": (
            fr.SURFACEPROPERTIES_ANOHM_RENAMES,
            accepted("SurfaceProperties"),
            False,
        ),
        "LAIPARAMS_RENAMES": (
            fr.LAIPARAMS_RENAMES,
            _bridge_inverse("LAIParams"),
            True,
        ),
        "VEGETATEDSURFACEPROPERTIES_RENAMES": (
            fr.VEGETATEDSURFACEPROPERTIES_RENAMES,
            _own_view(_bridge_inverse, "VegetatedSurfaceProperties"),
            True,
        ),
        "EVETRPROPERTIES_RENAMES": (
            fr.EVETRPROPERTIES_RENAMES,
            _own_view(_bridge_inverse, "EvetrProperties"),
            True,
        ),
        "DECTRPROPERTIES_RENAMES": (
            fr.DECTRPROPERTIES_RENAMES,
            _own_view(_bridge_inverse, "DectrProperties"),
            True,
        ),
        "ARCHETYPEPROPERTIES_RENAMES": (
            fr.ARCHETYPEPROPERTIES_RENAMES,
            _bridge_inverse(arch),
            True,
        ),
        "ARCHETYPEPROPERTIES_PASCAL_RENAMES": (
            fr.ARCHETYPEPROPERTIES_PASCAL_RENAMES,
            accepted(arch),
            False,
        ),
        "ARCHETYPEPROPERTIES_DEV3_RENAMES": (
            fr.ARCHETYPEPROPERTIES_DEV3_RENAMES,
            accepted(arch),
            False,
        ),
        "ARCHETYPEPROPERTIES_DEV6_RENAMES": (
            fr.ARCHETYPEPROPERTIES_DEV6_RENAMES,
            accepted(arch),
            False,
        ),
        "ARCHETYPEPROPERTIES_DEV7_RENAMES": (
            fr.ARCHETYPEPROPERTIES_DEV7_RENAMES,
            accepted(arch),
            False,
        ),
        "ARCHETYPEPROPERTIES_DEV12_RENAMES": (
            fr.ARCHETYPEPROPERTIES_DEV12_RENAMES,
            accepted(arch),
            False,
        ),
        "ArchetypeProperties._ARCHETYPE_LEGACY_COL_NAMES": (
            ArchetypeProperties._ARCHETYPE_LEGACY_COL_NAMES,
            _bridge_by_spelling(arch),
            False,
        ),
        "STEBBSPROPERTIES_RENAMES": (
            fr.STEBBSPROPERTIES_RENAMES,
            _bridge_inverse(stebbs),
            True,
        ),
        "STEBBSPROPERTIES_DEV3_RENAMES": (
            fr.STEBBSPROPERTIES_DEV3_RENAMES,
            accepted(stebbs),
            False,
        ),
        "STEBBSPROPERTIES_DEV8_RENAMES": (
            fr.STEBBSPROPERTIES_DEV8_RENAMES,
            accepted(stebbs),
            False,
        ),
        "STEBBSPROPERTIES_DEV8_RENAMES_PYDANTIC": (
            fr.STEBBSPROPERTIES_DEV8_RENAMES_PYDANTIC,
            accepted(stebbs),
            False,
        ),
        "STEBBSPROPERTIES_DEV12_RENAMES": (
            fr.STEBBSPROPERTIES_DEV12_RENAMES,
            accepted(stebbs),
            False,
        ),
        "StebbsProperties._STEBBS_LEGACY_COL_NAMES": (
            StebbsProperties._STEBBS_LEGACY_COL_NAMES,
            _bridge_by_spelling(stebbs),
            False,
        ),
        "SNOWPARAMS_RENAMES": (
            fr.SNOWPARAMS_RENAMES,
            _bridge_inverse("SnowParams"),
            True,
        ),
        "SNOWPARAMS_INTERMEDIATE_RENAMES": (
            fr.SNOWPARAMS_INTERMEDIATE_RENAMES,
            accepted("SnowParams"),
            False,
        ),
        "CO2PARAMS_RENAMES": (
            fr.CO2PARAMS_RENAMES,
            _bridge_inverse("CO2Params"),
            True,
        ),
        "STEBBS_PHYSICS_LEAF_RENAMES": (leaf, fn.folds_for(mp), True),
        "RAW_YAML_FIELD_RENAMES": (fr.RAW_YAML_FIELD_RENAMES, accepted(), True),
        # physics_families.py
        "PHYSICS_PUBLIC_KEY_ALIASES": (
            pf.PHYSICS_PUBLIC_KEY_ALIASES,
            _public(mp),
            True,
        ),
        "STEBBS_PUBLIC_KEY_ALIASES": (
            pf.STEBBS_PUBLIC_KEY_ALIASES,
            _public("StebbsPhysics"),
            True,
        ),
        # Phase A validator
        "phase_a.RENAMED_PARAMS": (phase_a.RENAMED_PARAMS, accepted(), True),
        # util/converter/yaml_upgrade.py
        "yaml_upgrade.ALL_FIELD_RENAMES": (
            _own_entries(yu.ALL_FIELD_RENAMES, fr.ALL_FIELD_RENAMES),
            accepted(mp),
            False,
        ),
        "yaml_upgrade.MODELPHYSICS_SUFFIX_RENAMES": (
            yu.MODELPHYSICS_SUFFIX_RENAMES,
            accepted(mp),
            False,
        ),
        "yaml_upgrade._MODELPHYSICS_CAT1_RENAMES": (
            yu._MODELPHYSICS_CAT1_RENAMES,
            accepted(mp),
            False,
        ),
        "yaml_upgrade._SNOWPARAMS_CAT1_RENAMES": (
            yu._SNOWPARAMS_CAT1_RENAMES,
            accepted("SnowParams"),
            False,
        ),
        "yaml_upgrade._ARCH_EXT_RENAMES_2026_5_TO_DEV1": (
            dict(yu._ARCH_EXT_RENAMES_2026_5_TO_DEV1),
            accepted(arch),
            False,
        ),
        "yaml_upgrade._SNOW_RENAMES_DEV2_TO_DEV3": (
            dict(yu._SNOW_RENAMES_DEV2_TO_DEV3),
            accepted("SnowParams"),
            False,
        ),
        "yaml_upgrade._STEBBS_PHYSICS_LEAF_RENAMES_TO_DEV12": (
            leaf_dev12,
            fn.folds_for(mp),
            True,
        ),
        "yaml_upgrade._ARCH_RENAMES_2025_12_TO_2026_1": (
            dict(yu._ARCH_RENAMES_2025_12_TO_2026_1),
            _step_renames("2025.12", "2026.1", arch),
            True,
        ),
        "yaml_upgrade._STEBBS_RENAMES_2025_12_TO_2026_1": (
            dict(yu._STEBBS_RENAMES_2025_12_TO_2026_1),
            _step_renames("2025.12", "2026.1", stebbs),
            True,
        ),
        "yaml_upgrade._STEBBS_RENAMES_2026_1_TO_CURRENT": (
            dict(yu._STEBBS_RENAMES_2026_1_TO_CURRENT),
            _step_renames("2026.1", "2026.4", stebbs),
            True,
        ),
        "yaml_upgrade._STEBBS_DROPS_2025_12_TO_2026_1": (
            dict(yu._STEBBS_DROPS_2025_12_TO_2026_1),
            _newly_retired(stebbs, "2026.1"),
            True,
        ),
        "yaml_upgrade._STEBBS_DROPS_2026_1_TO_CURRENT": (
            dict(yu._STEBBS_DROPS_2026_1_TO_CURRENT),
            _newly_retired(stebbs, "2026.4"),
            True,
        ),
        "yaml_upgrade._ARCH_DROPS_2026_1_TO_CURRENT": (
            dict(yu._ARCH_DROPS_2026_1_TO_CURRENT),
            _newly_retired(arch, "2026.4"),
            True,
        ),
        "yaml_upgrade._ARCH_DROPS_TO_DEV11": (
            dict(yu._ARCH_DROPS_TO_DEV11),
            _newly_retired(arch, "2026.5"),
            True,
        ),
        "yaml_upgrade._STEBBS_DROPS_TO_DEV11": (
            dict(yu._STEBBS_DROPS_TO_DEV11),
            _newly_retired(stebbs, "2026.5"),
            True,
        ),
    }
    # The per-owner loaders: the Pydantic shims apply their tables in order.
    surface = (fr.SURFACEPROPERTIES_RENAMES, fr.SURFACEPROPERTIES_ANOHM_RENAMES)
    vegetated = (*surface, fr.VEGETATEDSURFACEPROPERTIES_RENAMES)
    loaders = {
        mp: (
            pf.PHYSICS_PUBLIC_KEY_ALIASES,
            fr.MODELPHYSICS_RENAMES,
            fr.MODELPHYSICS_SUFFIX_RENAMES,
            fr.MODELPHYSICS_SOIL_RENAMES,
        ),
        "StebbsPhysics": (pf.STEBBS_PUBLIC_KEY_ALIASES,),
        "SurfaceProperties": (
            fr.SURFACEPROPERTIES_RENAMES,
            fr.SURFACEPROPERTIES_ANOHM_RENAMES,
        ),
        "LAIParams": (fr.LAIPARAMS_RENAMES,),
        # Subclasses inherit their bases' rename validators.
        "VegetatedSurfaceProperties": (*surface, fr.VEGETATEDSURFACEPROPERTIES_RENAMES),
        "EvetrProperties": (*vegetated, fr.EVETRPROPERTIES_RENAMES),
        "DectrProperties": (*vegetated, fr.DECTRPROPERTIES_RENAMES),
        "GrassProperties": vegetated,
        "PavedProperties": surface,
        "BldgsProperties": surface,
        "BsoilProperties": surface,
        "WaterProperties": surface,
        arch: (
            fr.ARCHETYPEPROPERTIES_RENAMES,
            fr.ARCHETYPEPROPERTIES_PASCAL_RENAMES,
            fr.ARCHETYPEPROPERTIES_DEV3_RENAMES,
            fr.ARCHETYPEPROPERTIES_DEV6_RENAMES,
            fr.ARCHETYPEPROPERTIES_DEV7_RENAMES,
            fr.ARCHETYPEPROPERTIES_DEV12_RENAMES,
        ),
        stebbs: (
            fr.STEBBSPROPERTIES_RENAMES,
            fr.STEBBSPROPERTIES_DEV3_RENAMES,
            fr.STEBBSPROPERTIES_DEV8_RENAMES_PYDANTIC,
            fr.STEBBSPROPERTIES_DEV12_RENAMES,
        ),
        "SnowParams": (fr.SNOWPARAMS_RENAMES, fr.SNOWPARAMS_INTERMEDIATE_RENAMES),
        "CO2Params": (fr.CO2PARAMS_RENAMES,),
    }
    for owner, tables in loaders.items():
        composed, view = _loader(owner, tables)
        specs[f"{owner} loader"] = (composed, view, True)
    return specs


_SPECS = _specs()


def _differences(table, view, full):
    """Map each differing key to ``(table target, view target)``.

    Without ``full`` only the table's own keys are compared; the table's key
    set is then pinned separately, so a deleted entry still shows.
    """
    keys = set(table) | (set(view) if full else set())
    return {
        key: (_shown(table.get(key, _MISSING)), _shown(view.get(key, _MISSING)))
        for key in sorted(keys)
        if table.get(key, _MISSING) != view.get(key, _MISSING)
    }


def _shown(value):
    return ABSENT if value is _MISSING else value


ABSENT = "<absent>"
PINNED_PATH = Path(__file__).with_name("field_names_pinned.json")


def _pinned():
    """The current differences and partial key sets, as written to PINNED_PATH."""
    pinned = {}
    for label, (table, view, full) in sorted(_SPECS.items()):
        entry = {"differences": _differences(table, view, full)}
        if not full:
            entry["keys"] = sorted(table)
        pinned[label] = entry
    return json.loads(json.dumps(pinned))


# -- Invariants -----------------------------------------------------------------


def test_every_event_is_dated_by_a_lineage_version_in_order():
    """(i) Every ``at`` is a key of SCHEMA_VERSIONS and the list is in order."""
    positions = [
        _LINEAGE.index(event.at) for event in fn.EVENTS if event.at in _LINEAGE
    ]
    assert [e for e in fn.EVENTS if e.at not in _LINEAGE] == []
    assert positions == sorted(positions)


def test_every_retire_has_a_reason_and_every_fold_a_nested_target():
    assert [e for e in fn.EVENTS if e.kind == "retire" and not e.reason] == []
    assert [e for e in fn.EVENTS if e.kind == "fold" and "." not in e.new] == []


@pytest.mark.parametrize("owner", fn.owners())
def test_no_spelling_names_two_fields(owner):
    """(ii) Replaying an owner's events at every version finds no clash."""
    for version in _LINEAGE:
        # The replay raises LedgerError on a clash, so completing is the check.
        live = set(fn.renames_for(owner, version)) | set(fn.folds_for(owner, version))
        gone = set(fn.retired(owner, version))
        assert not live & gone, (owner, version, sorted(live & gone))
        for spelling in live:
            assert fn.name_at(owner, spelling, version) is not None


def test_owners_merge_without_a_clash():
    """(ii) Across owners, no spelling maps to two names at any version."""
    for version in _LINEAGE:
        fn.renames_for(None, version)


def test_replay_rejects_a_spelling_that_would_name_two_fields():
    events = (
        fn.Event("Demo", "2026.1", "rename", "a", "b"),
        fn.Event("Demo", "2026.4", "rename", "c", "b"),
    )
    with pytest.raises(fn.LedgerError, match="already names another field"):
        fn._replay_events(events, "Demo", "2026.4", folds=True)


def test_replay_rejects_renaming_a_spelling_that_no_longer_names_a_field():
    events = (
        fn.Event("Demo", "2026.1", "rename", "a", "b"),
        fn.Event("Demo", "2026.4", "rename", "a", "c"),
    )
    with pytest.raises(fn.LedgerError, match="no longer names a field"):
        fn._replay_events(events, "Demo", "2026.4", folds=True)


@pytest.mark.parametrize("owner", fn.owners())
def test_every_chain_terminates(owner):
    """(iii) Each view maps straight to a terminal name at every version."""
    for version in _LINEAGE:
        accepted = fn.renames_for(owner, version)
        assert set(accepted.values()).isdisjoint(accepted)
        nested = fn.folds_for(owner, version)
        assert set(nested.values()).isdisjoint(nested)


@pytest.mark.parametrize("owner", fn.owners())
def test_bridge_name_is_one_to_one(owner):
    """(iv) No two current names share a bridge spelling."""
    names = set(fn.renames_for(owner).values())
    names |= set(fn.folds_for(owner).values())
    names -= set(fn.folds_for(owner))
    bridges = [fn.bridge_name(owner, name) for name in names]
    assert len(bridges) == len(set(bridges))


# -- Equivalence with today's tables --------------------------------------------


def test_listed_differences_name_known_tables():
    assert {table for table, _ in LISTED_DIFFERENCES} <= set(_SPECS)
    assert all(settled for _, settled in LISTED_DIFFERENCES.values())


@pytest.mark.parametrize("label", sorted(_SPECS))
def test_table_matches_its_ledger_view(label):
    """Each table equals its view except for the differences listed by name.

    Fails when a new difference appears and when a listed one disappears.
    """
    table, view, full = _SPECS[label]
    listed = {key for table_name, key in LISTED_DIFFERENCES if table_name == label}
    assert set(_differences(table, view, full)) == listed


@pytest.mark.parametrize("label", sorted(_SPECS))
def test_targets_and_key_sets_are_pinned(label):
    """Each listed difference keeps both targets, and each partial table its keys.

    Changing a target on either side, or deleting an entry from a table that
    is compared on its own keys only, fails here. After an intended change,
    rewrite the file with ``python test/unit/test_field_names.py`` and review
    the diff.
    """
    expected = json.loads(PINNED_PATH.read_text(encoding="utf-8"))
    assert set(expected) == set(_SPECS)
    assert _pinned()[label] == expected[label]


def test_yaml_upgrade_soil_forks_are_the_2026_5_view():
    """The forked historical tables target the name the selector had at 2026.5."""
    at_2026_5 = fn.renames_for("ModelPhysics", "2026.5")
    assert set(yu.ALL_FIELD_RENAMES) == set(fr.ALL_FIELD_RENAMES)
    own = _own_entries(yu.ALL_FIELD_RENAMES, fr.ALL_FIELD_RENAMES)
    assert own == {"smdmethod": at_2026_5["smdmethod"]}
    assert yu.MODELPHYSICS_SUFFIX_RENAMES["smd_method"] == at_2026_5["smd_method"]
    assert "soil_moisture_deficit" not in at_2026_5
    assert "soil_moisture_deficit" not in yu.MODELPHYSICS_SUFFIX_RENAMES


# -- Named behaviours ------------------------------------------------------------


def test_soil_selector_chain():
    for spelling in ("smdmethod", "smd_method", "soil_moisture_deficit"):
        assert fn.name_at("ModelPhysics", spelling, "2026.6.dev5") == (
            "soil_moisture_deficit"
        )
        assert fn.name_at("ModelPhysics", spelling) == "soil_moisture"
    assert fn.name_at("ModelPhysics", "smdmethod", "2026.4") == "smdmethod"
    (event,) = fn.step("2026.6.dev8", "2026.6.dev9", "ModelPhysics")
    assert (event.old, event.new, event.guard) == (
        "soil_moisture_deficit",
        "soil_moisture",
        "soil_observed_contract",
    )
    assert fn.bridge_name("ModelPhysics", "soil_moisture") == "smdmethod"


def test_daylight_control_reversal_ends_at_the_later_name():
    owner = "StebbsProperties"
    accepted = fn.renames_for(owner)
    assert accepted["control_daylight"] == "daylight_control"
    assert accepted["DaylightControl"] == "daylight_control"
    assert "daylight_control" not in accepted
    assert fn.rank(owner, "daylight_control") == (fn.SHAPE_FLAT, fn.ROLE_CURRENT)
    assert fn.rank(owner, "control_daylight") == (fn.SHAPE_FLAT, fn.ROLE_LEGACY)
    assert [(e.old, e.new) for e in fn.history(owner, "control_daylight")] == [
        ("DaylightControl", "daylight_control"),
        ("daylight_control", "control_daylight"),
        ("control_daylight", "daylight_control"),
    ]
    assert fn.bridge_name(owner, "daylight_control") == "DaylightControl"


def test_rank_orders_shape_then_role():
    owner = "ModelPhysics"
    spellings = ("stebbs.capacitance", "snow", "snow_use", "snowuse", "capacitance")
    scores = {s: 10 * fn.rank(owner, s)[0] + fn.rank(owner, s)[1] for s in spellings}
    assert scores == {
        "stebbs.capacitance": 12,
        "snow": 3,
        "snow_use": 2,
        "snowuse": 1,
        "capacitance": 1,
    }
    assert fn.rank(owner, "building_type") == (fn.SHAPE_FLAT, fn.ROLE_UNKNOWN)


def test_fold_and_retire_views():
    assert fn.name_at("ModelPhysics", "rcmethod") == "stebbs.capacitance"
    assert fn.name_at("ModelPhysics", "rcmethod", "2026.4") == "rcmethod"
    assert fn.bridge_name("ModelPhysics", "stebbs.capacitance") == "rcmethod"
    assert fn.name_at("ArchetypeProperties", "BuildingType") is None
    assert fn.name_at("ArchetypeProperties", "BuildingType", "2026.4") == (
        "BuildingType"
    )


def test_step_returns_the_recorded_events_in_order():
    """``step`` builds across every interval and composes nothing.

    Composing to the final spelling turned ``BuildingType`` (renamed, then
    retired within 2026.4 -> 2026.5) into a rename with no target.
    """
    for v_from, v_to in pairwise(_LINEAGE):
        fn.step(v_from, v_to)
    whole = fn.step(_LINEAGE[0], CURRENT_SCHEMA_VERSION)
    assert whole == tuple(e for e in fn._ordered() if e.at != _LINEAGE[0])
    events = fn.step("2026.4", "2026.5", "ArchetypeProperties")
    building = [
        (e.kind, e.old, e.new)
        for e in events
        if e.old in {"BuildingType", "building_type"}
    ]
    assert building == [
        ("rename", "BuildingType", "building_type"),
        ("retire", "building_type", None),
    ]


def test_step_keeps_each_hop_of_a_chain():
    """A document holding two spellings of one field meets each hop in turn."""
    hops = [
        (e.old, e.new)
        for e in fn.step("2025.12", CURRENT_SCHEMA_VERSION, "ArchetypeProperties")
        if e.old in {"Wallx1", "WallOuterCapFrac"}
    ]
    assert hops == [
        ("Wallx1", "WallOuterCapFrac"),
        ("WallOuterCapFrac", "wall_outer_heat_capacity_fraction"),
    ]


def test_inherited_owners_accept_their_bases_names():
    """``GrassProperties`` accepts ``soildepth`` through ``SurfaceProperties``."""
    assert fn.renames_for("GrassProperties")["soildepth"] == "soil_depth"
    assert fn.renames_for("DectrProperties")["soildepth"] == "soil_depth"
    assert fn._scope("Demo") == frozenset({"Demo"})


def test_views_reject_an_unknown_version():
    with pytest.raises(fn.LedgerError, match="unknown schema version"):
        fn.renames_for("ModelPhysics", "2099.1")
    with pytest.raises(fn.LedgerError, match="does not precede"):
        fn.step(CURRENT_SCHEMA_VERSION, "2026.4")


if __name__ == "__main__":
    PINNED_PATH.write_text(
        json.dumps(_pinned(), indent=1, sort_keys=True) + "\n", encoding="utf-8"
    )
