"""The field-name ledger and the views computed from it (#2690 PR 1).

``supy.data_model.core.field_names`` records every YAML field rename once, as
a dated event. These tests check the events against each other (the
invariants), against the released sample configurations (each consecutive
pair of release fixtures must agree with the ledger's names) and against
named cases from the schema history.

The YAML converter is the first reader of the views; its contract is
checked in ``test_yaml_upgrade_ledger.py``. Readers that still keep their
own rename tables are not compared here: each is checked when it switches to
the views.
"""

import ast
from collections import Counter
import csv
import functools
import importlib
import importlib.util
from itertools import pairwise
import json
from pathlib import Path
import typing

from pydantic import BaseModel
import pytest
import yaml

from supy import schema_for
from supy.data_model.configuration.version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
)
from supy.data_model.core.config import SUEWSConfig
import supy.data_model.core.field_names as fn
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.site import ArchetypeProperties

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-MIGRATE")]

_LINEAGE = tuple(SCHEMA_VERSIONS)
_RELEASES = Path(__file__).parents[1] / "fixtures" / "release_configs"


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


# -- The ledger against the repository's history --------------------------------
#
# ``scripts/data_model/harvest_field_names.py`` reads the git history of the
# rename tables, the converter, the schema history (the data-model classes at
# each release and each schema version) and the sample configurations, and
# writes ``test/fixtures/field_names/harvest.json``. The tests below check the
# ledger against that harvest without needing git: every spelling the harvest
# found is in the ledger or excluded by name here, every ledger row is a
# proposal the script derives from the harvest or cites a harvested source,
# and the harvest still matches today's tree.

_ROOT = Path(__file__).parents[2]
_HARVEST = _ROOT / "test" / "fixtures" / "field_names" / "harvest.json"
_REGENERATE = (
    "the harvest is stale: run "
    "`python scripts/data_model/harvest_field_names.py --revision HEAD > "
    "test/fixtures/field_names/harvest.json` with full git history, then "
    "record what it proposes in src/supy/data_model/core/field_names.tsv"
)


@functools.cache
def _script():
    path = _ROOT / "scripts" / "data_model" / "harvest_field_names.py"
    spec = importlib.util.spec_from_file_location("harvest_field_names", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@functools.cache
def _harvest():
    return json.loads(_HARVEST.read_text(encoding="utf-8"))


@functools.cache
def _inventory():
    with fn.INVENTORY.open(encoding="utf-8", newline="") as handle:
        return tuple(csv.DictReader(handle, delimiter="\t", quoting=csv.QUOTE_NONE))


def _key(row):
    return (row["owner"], row["at"], row["kind"], row["old"], row["new"])


_FORTRAN_INTERNAL = "Fortran-internal TYPE member names, out of scope"
# Harvested tables that are not YAML field renames: table -> reason. A table
# is named by its module as it was called when the table existed.
_NOT_FIELD_NAMES = {
    **{
        f"field_renames:{name}": _FORTRAN_INTERNAL
        for name in (
            "ANTHRO_RENAMES",
            "ATMOSPHERE_RENAMES",
            "EHC_RENAMES",
            "HEATSTATE_RENAMES",
            "HYDROSTATE_RENAMES",
            "LANDCOVER_RENAMES",
            "PHENOLOGYSTATE_RENAMES",
            "SNOWSTATE_RENAMES",
            "STEBBSSTATE_RENAMES",
            "SURFACE_RENAMES",
            "WATERDIST_RENAMES",
        )
    },
    "field_renames:ROOF_LAYER_DEPRECATED_CROSS_FACET_KEYS": "values are messages",
    "field_renames:WALL_LAYER_DEPRECATED_CROSS_FACET_KEYS": "values are messages",
    "field_renames:_VERTICAL_LAYER_OWNING_OPTICAL_KEYS": "key -> owning block",
    "phase_a:_PUBLIC_PHYSICS_DISPLAY_NAMES": "display names of nested forms",
    "phase_a:validate_nlayer_dimensions.nlayer_arrays": "array -> dimension field",
    "phase_a:validate_nlayer_dimensions.nested_nlayer_arrays": "array -> block",
    "structure_checks:_PUBLIC_PHYSICS_DISPLAY_NAMES": "display names of nested forms",
    "structure_checks:validate_nlayer_dimensions.nlayer_arrays": "array -> dimension field",
    "structure_checks:validate_nlayer_dimensions.nested_nlayer_arrays": "array -> block",
    "phase_a_parameter_update:create_analysis_report.phase_titles": "report titles",
    "uptodate_yaml:create_analysis_report.phase_titles": "report titles",
    "physics_families:_PHYSICS_NAME_SPECS": "accepted values, not field names",
    "yaml_upgrade:_FAI_ALIAS_CANONICAL": "accepted values, not field names",
    "yaml_upgrade:_soil_method.raw": "accepted values, not field names",
    "yaml_upgrade:_HANDLERS": "schema version -> handler",
    "yaml_upgrade:_PACKAGE_TO_SCHEMA": "release tag -> schema version",
    "yaml_upgrade:_PACKAGE_TO_SCHEMA_FALLBACK": "release tag -> schema version",
    "yaml_upgrade:_LABEL_0_1_RELEASES": "release tag -> schema version",
    "yaml_upgrade:__all__": "exported names",
}
# Only the first element of these harvested pairs is a field name.
_KEYS_ONLY = {
    "yaml_upgrade:_ARCH_DROPS_2026_1_TO_CURRENT",
    "yaml_upgrade:_ARCH_DROPS_TO_DEV11",
    "yaml_upgrade:_STEBBS_DROPS_2025_12_TO_2026_1",
    "yaml_upgrade:_STEBBS_DROPS_2026_1_TO_CURRENT",
    "yaml_upgrade:_STEBBS_DROPS_TO_DEV11",
}
# Spellings found that are not YAML field names: spelling -> reason.
_NOT_YAML_SPELLINGS = {
    **dict.fromkeys(
        ("_auto_generate_annotated", "_yaml_path"),
        "loader bookkeeping key the converter strips, not a field",
    ),
    **dict.fromkeys(
        ("sdd_id", "snowalb"),
        "the converter drops an invalid value; the field keeps its name",
    ),
    **dict.fromkeys(
        ("narp", "ohm"),
        "nested physics-family value form (net_radiation.narp, storage_heat.ohm)",
    ),
}
# Proposals the inventory records differently, each settled from its source:
# (owner, at, kind, old, new) -> how it was settled.
_TWO_HOPS = (
    "SCHEMA_VERSIONS declares 2026.5.dev3 (#1337) with an intermediate "
    "spelling, so the inventory records two hops"
)
_CONTROL = "#1372 moves the key as code; recorded as the move, not a drop"
_REPLACED = {
    **{
        (owner, "2026.5", "rename", old, new): _TWO_HOPS
        for owner, old, new in (
            ("ArchetypeProperties", "WaterTankWaterVolume", "hot_water_tank_volume"),
            ("StebbsProperties", "DHWDensity", "hot_water_density"),
            (
                "StebbsProperties",
                "DHWSpecificHeatCapacity",
                "hot_water_specific_heat_capacity",
            ),
            ("StebbsProperties", "DHWSurfaceArea", "hot_water_surface_area"),
            ("StebbsProperties", "DHWVesselDensity", "hot_water_vessel_density"),
            (
                "StebbsProperties",
                "DHWVesselExternalWallConvectionCoefficient",
                "hot_water_vessel_external_wall_convection_coefficient",
            ),
            (
                "StebbsProperties",
                "DHWVesselInternalWallConvectionCoefficient",
                "hot_water_vessel_internal_wall_convection_coefficient",
            ),
            (
                "StebbsProperties",
                "DHWVesselSpecificHeatCapacity",
                "hot_water_vessel_specific_heat_capacity",
            ),
            (
                "StebbsProperties",
                "DHWVesselWallConductivity",
                "hot_water_vessel_wall_conductivity",
            ),
            (
                "StebbsProperties",
                "DHWVesselWallEmissivity",
                "hot_water_vessel_wall_emissivity",
            ),
            (
                "StebbsProperties",
                "DHWVesselWallThickness",
                "hot_water_vessel_wall_thickness",
            ),
            ("StebbsProperties", "DHWWaterVolume", "hot_water_volume"),
            ("StebbsProperties", "WaterTankSurfaceArea", "hot_water_tank_surface_area"),
            (
                "StebbsProperties",
                "WaterTankWallThickness",
                "hot_water_tank_wall_thickness",
            ),
        )
    },
    ("ModelControl", "2026.5", "retire", "forcing_file", ""): _CONTROL,
    ("ForcingControl", "2026.5", "add", "", "file"): _CONTROL,
    ("ModelControl", "2026.5", "retire", "output_file", ""): _CONTROL,
    ("ModelControl", "2026.5", "add", "", "output"): _CONTROL,
    ("OutputControl", "2026.5", "retire", "path", ""): _CONTROL,
    ("OutputControl", "2026.5", "add", "", "dir"): _CONTROL,
    ("StebbsPhysics", "2026.5", "add", "", "enabled"): (
        "the tri-state stebbs switch folds into stebbs.enabled (yaml_upgrade.fold_stebbs_physics)"
    ),
    ("SoilObservationConfig", "2026.6.dev9", "retire", "depth", ""): (
        "#1422: the guarded handler moves depth to layer_depth (mm to m)"
    ),
    ("SoilObservationConfig", "2026.6.dev9", "add", "", "layer_depth"): (
        "#1422: the guarded handler moves depth to layer_depth (mm to m)"
    ),
    **{
        (owner, at, "add", "", name): (
            f"{owner} takes over part of {former}, and the field keeps its name"
        )
        for owner, at, former, names in (
            (
                "WallInitialState",
                "2026.6.dev38",
                "SurfaceInitialState",
                ("ref", "soilstore", "state", "temperature", "tin", "tsfc"),
            ),
            (
                "WaterStorageParams",
                "2026.6.dev38",
                "StorageDrainParams",
                ("drain_coef_1", "drain_coef_2", "ref", "store_cap", "store_max"),
            ),
            (
                "SnowOHMCoefficients",
                "2026.6.dev39",
                "OHM_Coefficient_season_wetness",
                ("ref", "winter_wet"),
            ),
        )
        for name in names
    },
}


def _known_spellings():
    known = set()
    for event in fn.EVENTS:
        known.update(x for x in (event.old, event.new) if x)
        if event.new:
            known.update(event.new.split("."))
    return known


def _found_spellings():
    """Every spelling the harvest found, with the place it was found."""
    harvest = _harvest()
    found = {}
    for table, old, new, *_ in harvest["table_pairs"]:
        if table in _NOT_FIELD_NAMES:
            continue
        found.setdefault(old, f"table {table}")
        if table not in _KEYS_ONLY:
            found.setdefault(new, f"table {table}")
    for key, *_ in harvest["code_moves"]:
        found.setdefault(key, "converter code")
    for _, label, _, cls, name, *_ in harvest["schema_changes"]:
        found.setdefault(name, f"schema {label} {cls}")
    for _, label, _, path in harvest["sample_changes"]:
        found.setdefault(
            path.rsplit(".", 1)[-1].removesuffix("[]"), f"sample {label} {path}"
        )
    return found


def test_every_spelling_the_harvest_found_is_recorded_or_excluded():
    """Coverage over the whole history, by spelling.

    A spelling present at the first point of the schema history needs no
    event (that release is its origin); any other spelling must occur in an
    event, as a whole name or a part of a dotted path, or be named above.

    "Found" is what the harvest records. Its sample changes keep a key only
    where the key's parent exists on both sides of the change
    (``harvest_field_names._outermost``), so a key that appeared and left
    with its whole block in the shipped sample is not counted here; such a
    key is checked only if a table, a converter move or a model class names
    it.
    """
    harvest = _harvest()
    assert set(_NOT_FIELD_NAMES) | _KEYS_ONLY <= {
        row[0] for row in harvest["table_pairs"]
    }
    origins = {name for names in harvest["first_fields"].values() for name in names}
    known = _known_spellings()
    found = _found_spellings()
    missing = {
        spelling: where
        for spelling, where in found.items()
        if spelling not in known | origins and spelling not in _NOT_YAML_SPELLINGS
    }
    assert missing == {}
    assert set(_NOT_YAML_SPELLINGS) <= set(found)


def test_the_sample_harvest_sees_a_key_change_directly_in_a_list_item():
    """A key of a list item has the item as its parent, which exists where the list does.

    ``sites[].gridiv`` appearing is recorded like ``sites[].properties.lng``;
    a key that arrives with its whole block (``stebbs.x``) is still left out.
    """
    script = _script()
    texts = {
        "before": "sites:\n  - name: a\n    properties: {lat: 1}\n",
        "after": (
            "sites:\n  - name: a\n    gridiv: 1\n"
            "    properties: {lat: 1, lng: 2, stebbs: {x: 1}}\n"
        ),
    }
    points = [("p1", "p1", "before"), ("p2", "p2", "after")]

    rows = script._changes(
        points,
        lambda sha: {(path,) for path in script._sample_paths(texts[sha])},
        script._outermost,
    )

    assert rows == [
        ["p2", "p2", "new", "sites[].gridiv"],
        ["p2", "p2", "new", "sites[].properties.lng"],
        ["p2", "p2", "new", "sites[].properties.stebbs"],
    ]


# A model class that applies a rename table written for another class, and
# so reads entries whose targets it never had: (owner, table) -> reason.
_BORROWED_TABLES = {
    ("BuildingLayer", "SURFACEPROPERTIES_RENAMES"): (
        "roof and wall layers reuse the surface table; only entries whose "
        "target is a layer field are layer spellings (reader scope, #2690 PR 2)"
    ),
}


# The rename tables the loader applies (model validators calling
# ``apply_field_renames``): table -> model classes that apply it. The coverage
# test below checks that the ledger records every spelling they give each
# class, so a reader moved from these tables onto the ledger loses nothing.
LOADER_TABLES_BEFORE_THE_LEDGER = {
    "ARCHETYPEPROPERTIES_DEV12_RENAMES": {"ArchetypeProperties"},
    "ARCHETYPEPROPERTIES_DEV3_RENAMES": {"ArchetypeProperties"},
    "ARCHETYPEPROPERTIES_DEV6_RENAMES": {"ArchetypeProperties"},
    "ARCHETYPEPROPERTIES_DEV7_RENAMES": {"ArchetypeProperties"},
    "ARCHETYPEPROPERTIES_PASCAL_RENAMES": {"ArchetypeProperties"},
    "ARCHETYPEPROPERTIES_RENAMES": {"ArchetypeProperties"},
    "CO2PARAMS_RENAMES": {"CO2Params"},
    "DECTRPROPERTIES_RENAMES": {"DectrProperties"},
    "EVETRPROPERTIES_RENAMES": {"EvetrProperties"},
    "LAIPARAMS_RENAMES": {"LAIParams"},
    "MODELPHYSICS_RENAMES": {"ModelPhysics"},
    "MODELPHYSICS_SOIL_RENAMES": {"ModelPhysics"},
    "MODELPHYSICS_SUFFIX_RENAMES": {"ModelPhysics"},
    "SNOWPARAMS_INTERMEDIATE_RENAMES": {"SnowParams"},
    "SNOWPARAMS_RENAMES": {"SnowParams"},
    "STEBBSPROPERTIES_DEV12_RENAMES": {"StebbsProperties"},
    "STEBBSPROPERTIES_DEV3_RENAMES": {"StebbsProperties"},
    "STEBBSPROPERTIES_DEV8_RENAMES": {"StebbsProperties"},
    "STEBBSPROPERTIES_RENAMES": {"StebbsProperties"},
    "SURFACEPROPERTIES_ANOHM_RENAMES": {"SurfaceProperties"},
    "SURFACEPROPERTIES_RENAMES": {"BuildingLayer", "SurfaceProperties"},
    "VEGETATEDSURFACEPROPERTIES_RENAMES": {"VegetatedSurfaceProperties"},
}


def _class_applied_tables():
    """Map each historical rename table a model class read to its pairs and owners.

    Reads the retired ``field_renames:*`` tables from the committed harvest so
    this coverage check keeps verifying every historical table pair after
    ``field_renames.py`` is removed (#2690).
    """
    harvest = _harvest()
    table_pairs: dict[str, set[tuple[str, str]]] = {}
    for table, old, new, *_ in harvest["table_pairs"]:
        if not table.startswith("field_renames:"):
            continue
        name = table.removeprefix("field_renames:")
        table_pairs.setdefault(name, set()).add((old, new))
    applied = {
        table: set(owners) for table, owners in LOADER_TABLES_BEFORE_THE_LEDGER.items()
    }
    return table_pairs, applied


def test_every_table_a_class_applies_is_recorded_for_that_class():
    """Coverage by owner, where the source names the owner.

    For each table a model class applied in its own body, every entry whose
    target the class (or a class it inherits from) has held at some point of
    the history must name a spelling the ledger records for that class.
    """
    harvest = _harvest()
    held = {}
    for _at, _label, _change, cls, name, *_ in harvest["schema_changes"]:
        held.setdefault(cls, set()).add(name)
    for fields in (harvest["first_fields"], harvest["last_fields"]):
        for cls, names in fields.items():
            held.setdefault(cls, set()).update(names)
    recorded = {}
    for event in fn.EVENTS:
        for spelling in (event.old, event.new):
            if spelling:
                recorded.setdefault(event.owner, set()).add(spelling.split(".")[0])
    table_pairs, applied = _class_applied_tables()
    assert {table for _, table in _BORROWED_TABLES} <= set(applied)
    missing = []
    for table, owners in sorted(applied.items()):
        if f"field_renames:{table}" in _NOT_FIELD_NAMES:
            continue
        assert table in table_pairs, f"missing harvested pairs for {table}"
        for owner in sorted(owners):
            scope = fn._scope(owner)
            had = set().union(*(held.get(cls, set()) for cls in scope))
            known = set().union(*(recorded.get(cls, set()) for cls in scope))
            for old, new in sorted(table_pairs[table]):
                if old in known or old in _NOT_YAML_SPELLINGS:
                    continue
                if (owner, table) in _BORROWED_TABLES and new not in had:
                    continue
                missing.append((table, owner, old, new))
    assert missing == []


def _code_move_names(source: str, old: str, new: str, owner: str) -> bool:
    """Check a cited move, including converters whose names now come from the ledger.

    Control moves are exercised with a distinct payload and the recorded target
    path: the old key must disappear and the exact payload must reach that path.
    Other guarded handlers retain their literal source witness. This avoids
    requiring duplicated literals in a consumer of the ledger it is checking.
    """
    module, function = source.removeprefix("code move: ").split()[0].split(".", 1)
    if owner in {"ModelControl", "OutputControl"}:
        converter = importlib.import_module(f"supy.util.converter.{module}")
        marker = {"ledger_probe": 1729}
        node = {old: marker}
        if owner == "OutputControl":
            node = {fn.bridge_columns("ModelControl")["output"]: node}
        cfg = {"model": {"control": node}}
        getattr(converter, function)(cfg)
        node = cfg["model"]["control"]
        if owner == "OutputControl":
            node = node["output"]
        if old in node:
            return False
        for part in new.split("."):
            if not isinstance(node, dict) or part not in node:
                return False
            node = node[part]
        return node == marker
    wanted = {f'"{old}"', f'"{new.rsplit(".", 1)[-1]}"'}
    for path in _ROOT.glob(f"src/supy/**/{module}.py"):
        text = path.read_text(encoding="utf-8")
        for node in ast.walk(ast.parse(text)):
            if isinstance(node, ast.FunctionDef) and node.name == function:
                body = ast.get_source_segment(text, node) or ""
                return all(quoted in body for quoted in wanted)
    return False


def _declared_at_dev3(harvest: dict, owner: str, old: str, new: str) -> bool:
    """Whether the ``2026.5.dev3`` declaration supports *owner*'s rename *old* -> *new*.

    *new* must be a key of *owner*'s ``_DEV3_`` table (the declared
    spelling), and another rename table of *owner* must take *old* to the
    spelling that table gives *new*, so the owner, both spellings and their
    pairing all come from harvested tables.
    """
    prefix = f"field_renames:{owner.upper()}_"
    pairs = [
        (table, old_name, new_name)
        for table, old_name, new_name, *_ in harvest["table_pairs"]
        if table.startswith(prefix)
    ]
    later = {
        old_name: new_name for table, old_name, new_name in pairs if "_DEV3_" in table
    }
    return new in later and any(
        "_DEV3_" not in table and (old_name, new_name) == (old, later[new])
        for table, old_name, new_name in pairs
    )


def _left_out_by_a_split(harvest: dict, row: dict) -> bool:
    """Return whether a class made from an older one left *row*'s field out.

    The source names the older class, which had the field at the point before
    the new class arrived; the new class never had it.
    """
    former = row["source"].removeprefix("class split: ")
    labels = [label for label, _, _ in harvest["points"]]
    at_of = {label: at for label, at, _ in harvest["points"]}
    classes_at = functools.partial(_script().classes_at, harvest)
    arrived = next(
        (i for i, x in enumerate(labels) if row["owner"] in classes_at(x)), 0
    )
    if not arrived or at_of[labels[arrived]] != row["at"]:
        return False
    fields = set(harvest["first_fields"].get(former, ()))
    for _, label, change, cls, name, *_ in harvest["schema_changes"]:
        if cls == former and labels.index(label) < arrived:
            (fields.add if change == "new" else fields.discard)(name)
    return (
        row["kind"] == "retire"
        and row["old"] in fields
        and row["old"] not in harvest["last_fields"][row["owner"]]
    )


def test_a_dev3_row_must_pair_its_own_old_and_new_spellings():
    """The declared spelling alone does not support a row: the pairing must hold.

    ``dhw_vessel_density`` is a declared ``2026.5.dev3`` spelling, but it
    continues ``DHWVesselDensity``, not ``DHWDensity``; and ``dhw_density``
    is declared for ``StebbsProperties``, not ``ArchetypeProperties``.
    """
    harvest = _harvest()

    assert _declared_at_dev3(harvest, "StebbsProperties", "DHWDensity", "dhw_density")
    assert not _declared_at_dev3(
        harvest, "StebbsProperties", "DHWDensity", "dhw_vessel_density"
    )
    assert not _declared_at_dev3(
        harvest, "ArchetypeProperties", "DHWDensity", "dhw_density"
    )


def test_the_inventory_is_the_harvest_proposal_with_named_settlements():
    """Every row comes from the harvest, or from a source the harvest holds.

    Rows citing ``schema <point>`` are exactly what the script proposes for
    that point, apart from the proposals named in ``_REPLACED``; every other
    row cites a harvested table pair, a function that moves the key as code
    (:func:`_code_move_names`), a class split that left the field out
    (:func:`_left_out_by_a_split`), or the ``2026.5.dev3`` declaration with its
    owner and both spellings paired through harvested tables
    (:func:`_declared_at_dev3`).
    """
    harvest = _harvest()
    proposals = _script().propose(harvest)
    proposed = Counter(
        (*_key(row), row["point"]) for row in proposals if _key(row) not in _REPLACED
    )
    from_schema = Counter(
        (*_key(row), row["source"].removeprefix("schema "))
        for row in _inventory()
        if row["source"].startswith("schema ")
    )
    assert set(_REPLACED) <= {_key(row) for row in proposals}
    assert from_schema == proposed
    rows = _inventory()
    pairs = {
        (table, old, new, sha) for table, old, new, sha, *_ in harvest["table_pairs"]
    }
    unsupported = []
    for row in rows:
        source = row["source"]
        if source.startswith("schema "):
            continue
        if source.startswith("table "):
            table, sha = source.split()[1:3]
            ok = (table, row["old"], row["new"], sha) in pairs
        elif source.startswith("code move: "):
            ok = _code_move_names(source, row["old"], row["new"], row["owner"])
        elif source == "reader core.type.resolve_roughness_mom_code 82e6b4b145":
            # The raw reader introduced in #2449 accepted these two spellings;
            # neither was a schema field or a converter/bridge alias.
            ok = _key(row) in {
                ("ModelPhysics", "2026.6.dev24", "reader", old, "roughness_length_momentum")
                for old in ("roughlen_mom_method", "roughness_length_mom")
            }
        elif source.startswith('SCHEMA_VERSIONS["2026.5.dev3"]'):
            ok = _declared_at_dev3(harvest, row["owner"], row["old"], row["new"])
        elif source.startswith("class split: "):
            ok = _left_out_by_a_split(harvest, row)
        else:
            ok = False
        if not ok:
            unsupported.append(_key(row))
    assert unsupported == []


def test_the_harvest_matches_todays_tree():
    """The committed harvest still describes the working tree."""
    script = _script()
    harvest = _harvest()
    tables = set()
    for module in script.TABLE_MODULES:
        module_path = _ROOT / module
        if not module_path.is_file():
            continue
        source = module_path.read_text(encoding="utf-8")
        tables |= script.table_pairs(source, Path(module).stem)
    at_head = {tuple(row[:3]) for row in harvest["table_pairs"] if row[-1]}
    assert tables == at_head, _REGENERATE
    moves = set()
    for module in script.CODE_MOVES:
        moves |= script.code_moves((_ROOT / module).read_text(encoding="utf-8"))
    assert moves == {row[0] for row in harvest["code_moves"] if row[-1]}, _REGENERATE
    sources = {
        str(path): path.read_text(encoding="utf-8")
        for path in sorted((_ROOT / script.MODEL_DIR).glob("*.py"))
    }
    fields = {
        cls: sorted(names) for cls, (names, *_) in script.model_fields(sources).items()
    }
    assert fields == harvest["last_fields"], _REGENERATE
    assert harvest["points"][-1][1] == CURRENT_SCHEMA_VERSION, _REGENERATE


def test_every_field_has_an_origin_in_the_schema_history():
    """Each field of today's schema exists at the first point or is created by an event.

    A field whose class arrived later counts from its class's first point.
    """
    harvest = _harvest()
    first = harvest["first_fields"]
    models = _models_by_name()
    created = {}
    for event in fn.EVENTS:
        if event.kind == "retire":
            continue
        target = event.new.split(".")
        created.setdefault(event.owner, set()).add(target[0])
        if len(target) > 1:  # a fold: the leaf is created in the class that holds it
            holder = models.get(event.owner)
            for part in target[:-1]:
                holder = None if holder is None else _model_of(holder, part)
            assert holder is not None, (event.owner, event.new)
            created.setdefault(holder.__name__, set()).add(target[-1])
    orphans = []
    for cls, names in harvest["last_fields"].items():
        if cls not in first:
            continue  # the class arrived later; it is its fields' origin
        scope = fn._scope(cls)
        for name in names:
            if name in first[cls]:
                continue
            if any(name in created.get(owner, ()) for owner in scope):
                continue
            orphans.append((cls, name))
    assert orphans == []


# -- Released sample configurations ------------------------------------------

# Keys that leave a node of one release fixture while new keys appear in the
# same node of the next, and that the ledger does not record by design.
# (schema version of the newer fixture, node path) -> (keys, reason)
_NOT_RECORDED = {
    ("2026.5", ".model.physics"): (
        {"ohmincqf"},
        "the sample switched to the nested physics-family form "
        "storage_heat.ohm.include_qf, a value form outside the ledger",
    ),
}


_ABSENT = object()


def _models_by_name():
    """Every data-model class reachable from ``SUEWSConfig``, by class name."""
    found, pending = {}, [SUEWSConfig]
    while pending:
        cls = pending.pop()
        if cls.__name__ in found:
            continue
        found[cls.__name__] = cls
        for field in cls.model_fields.values():
            annotations = [field.annotation]
            while annotations:
                annotation = annotations.pop()
                if isinstance(annotation, type) and issubclass(annotation, BaseModel):
                    pending.append(annotation)
                annotations.extend(typing.get_args(annotation))
    return found


def _model_of(cls, name):
    """The data-model class of field *name* of *cls*, through containers."""
    field = cls.model_fields.get(name)
    pending = [] if field is None else [field.annotation]
    while pending:
        annotation = pending.pop()
        if isinstance(annotation, type) and issubclass(annotation, BaseModel):
            return annotation
        pending.extend(typing.get_args(annotation))
    return None


def _fold_outcome(new, key, target):
    """``matched`` if the dotted *target* leaf is in *new* and the flat *key*
    is not (unless *key* is the block itself, as ``stebbs`` -> ``stebbs.enabled``),
    ``gone`` if neither the leaf, its block nor *key* is, else ``contradiction``
    (an old flat key surviving beside its leaf included)."""
    node = new
    for part in target.split("."):
        node = node.get(part, _ABSENT) if isinstance(node, dict) else _ABSENT
    if node is not _ABSENT and (key not in new or key == target.split(".")[0]):
        return "matched"
    if target.split(".")[0] in new or key in new:
        return "contradiction"
    return "gone"


def _kept_and_stale(owner, new, name, target, version):
    """Split the spellings of *target* in *new* into kept and stale ones.

    A spelling is kept when it is the current name or a public alias; any
    other spelling of the same field that survives is stale, whether or not
    a kept spelling sits beside it.
    """
    spellings = [k for k in new if name(k) == target]
    kept = [
        k
        for k in spellings
        if k == target or fn.rank(owner, k, version)[1] == fn.ROLE_PUBLIC
    ]
    return kept, [k for k in spellings if k not in kept]


def _compare(cls, old, new, version, path, found):
    """Walk two fixtures side by side and record where they contradict the ledger.

    ``found`` collects contradictions (a renamed or retired spelling kept in
    the newer fixture) and unmatched nodes (keys gone while new keys appear,
    the signature of a rename the ledger lacks).
    """
    if isinstance(old, list) and isinstance(new, list):
        for index, (a, b) in enumerate(zip(old, new)):
            _compare(cls, a, b, version, f"{path}[{index}]", found)
        return
    if cls is None or not (isinstance(old, dict) and isinstance(new, dict)):
        return
    if cls.__name__.startswith("RefValue"):
        return
    owner = cls.__name__

    def name(spelling):
        return fn.name_at(owner, spelling, version)

    gone, matched = set(), set()
    for key, value in old.items():
        target = name(key)
        if target is None:
            if key in new:
                found["contradictions"].append((path, owner, key, "retired"))
            continue
        if "." in target:
            outcome = _fold_outcome(new, key, target)
            if outcome == "matched":
                matched.add(target.split(".")[0])
            elif outcome == "gone":
                gone.add(key)
            else:
                found["contradictions"].append((path, owner, key, target))
            continue
        kept, stale = _kept_and_stale(owner, new, name, target, version)
        if stale:
            matched.update((*kept, *stale))
            found["contradictions"].append((path, owner, key, target))
        elif kept:
            matched.add(kept[0])
            _compare(
                _model_of(cls, fn.name_at(owner, key)),
                value,
                new[kept[0]],
                version,
                f"{path}.{target}",
                found,
            )
        else:
            gone.add(key)
    if gone and set(new) - matched:
        found["unmatched"][version, path] = gone


def _release_pairs():
    tags = sorted(
        (path.stem for path in _RELEASES.glob("*.yml")),
        key=lambda tag: tuple(int(part) for part in tag.split(".")),
    )
    return [(a, b) for a, b in pairwise(tags) if schema_for(a) != schema_for(b)]


def test_release_pairs_cover_the_released_schemas():
    released = {schema_for(b) for _, b in _release_pairs()}
    assert released == {"2025.11", "2026.1", "2026.4", "2026.5"}


@pytest.mark.parametrize(("older", "newer"), _release_pairs())
def test_release_fixtures_follow_the_ledger(older, newer):
    """Each released sample, read through the ledger, names what the next one has.

    A spelling the ledger renames or retires must not survive into the next
    release's sample, and a node must not lose keys while gaining others
    unless the ledger explains the pair or ``_NOT_RECORDED`` names it.
    """
    version = schema_for(newer)
    docs = [
        yaml.safe_load((_RELEASES / f"{tag}.yml").read_text(encoding="utf-8"))
        for tag in (older, newer)
    ]
    found = {"contradictions": [], "unmatched": {}}
    _compare(SUEWSConfig, docs[0], docs[1], version, "", found)
    assert found["contradictions"] == []
    expected = {
        key: keys for key, (keys, _) in _NOT_RECORDED.items() if key[0] == version
    }
    assert found["unmatched"] == expected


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


def test_daylight_control_reversal_ends_at_the_later_name():
    owner = "StebbsProperties"
    accepted = fn.renames_for(owner)
    assert accepted["control_daylight"] == "daylight_control"
    assert accepted["DaylightControl"] == "daylight_control"
    assert "daylight_control" not in accepted
    assert fn.rank(owner, "daylight_control") == (fn.SHAPE_FLAT, fn.ROLE_CURRENT)
    assert fn.rank(owner, "control_daylight") == (fn.SHAPE_FLAT, fn.ROLE_LEGACY)
    assert [(e.old, e.new) for e in fn.history(owner, "control_daylight")] == [
        (None, "DaylightControl"),
        ("DaylightControl", "daylight_control"),
        ("daylight_control", "control_daylight"),
        ("control_daylight", "daylight_control"),
    ]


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
        for e in fn.step("2025.11", CURRENT_SCHEMA_VERSION, "ArchetypeProperties")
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


def test_the_dev4_controls_are_added_and_accept_their_bridge_spelling():
    """The dev4 STEBBS controls arrive in snake_case; PascalCase is only accepted.

    #1830 (6aae28c5c) declared the fields in snake_case and let the loader take
    their PascalCase bridge column names. No earlier version knows either
    spelling; the PascalCase ranks as legacy, and an upgrade past dev4 writes
    it in snake_case.
    """
    snake = {
        "InternalShading": "internal_shading",
        "ReductionFactorShading": "reduction_factor_shading",
        "TemperatureThresholdShading": "temperature_threshold_shading",
        "RadiationThresholdShading": "radiation_threshold_shading",
        "DestinationWasteHeat": "destination_waste_heat",
        "FractionConvectiveHeating": "fraction_convective_heating",
    }
    owner = "StebbsProperties"
    kinds = {
        (e.kind, e.old, e.new) for e in fn.step("2026.6.dev3", "2026.6.dev4", owner)
    }
    assert kinds == {
        *(("add", None, name) for name in snake.values()),
        *(("accept", pascal, name) for pascal, name in snake.items()),
    }
    loader = fn.old_spellings(owner)
    assert {pascal: loader.get(pascal) for pascal in snake} == snake
    for pascal, name in snake.items():
        assert fn.rank(owner, pascal, "2026.6.dev3")[1] == fn.ROLE_UNKNOWN
        assert fn.rank(owner, name, "2026.6.dev3")[1] == fn.ROLE_UNKNOWN
        assert fn.rank(owner, pascal, "2026.6.dev4")[1] == fn.ROLE_LEGACY
        assert fn.rank(owner, name)[1] == fn.ROLE_CURRENT
        assert fn.history(owner, pascal)[0].kind == "add"


def test_an_add_must_introduce_a_new_flat_spelling():
    with pytest.raises(fn.LedgerError, match="no old name"):
        fn.Event("Demo", "2026.1", "add", "a", "b")
    with pytest.raises(fn.LedgerError, match="no old name"):
        fn.Event("Demo", "2026.1", "add", None, "x.y")
    events = (
        fn.Event("Demo", "2026.1", "rename", "a", "b"),
        fn.Event("Demo", "2026.4", "add", None, "a"),
    )
    with pytest.raises(fn.LedgerError, match="already names a field"):
        fn._replay_events(events, "Demo", "2026.4", folds=True)


def test_views_reject_an_unknown_version():
    with pytest.raises(fn.LedgerError, match="unknown schema version"):
        fn.renames_for("ModelPhysics", "2099.1")
    with pytest.raises(fn.LedgerError, match="does not precede"):
        fn.step(CURRENT_SCHEMA_VERSION, "2026.4")


def test_every_field_has_an_explicit_origin():
    """Before a field's first change only its origin spelling names it.

    ``Wallx1`` is the archetype's name until 2026.1 renames it; the later
    spellings do not exist yet. ``laimethod`` does not exist before 2026.5
    adds it (the 2026.4.3 release has no such field) together with its public
    alias ``leaf_area_index``.
    """
    arch = "ArchetypeProperties"
    later = ("WallOuterCapFrac", "wall_outer_heat_capacity_fraction")
    assert fn.rank(arch, "Wallx1", "2025.11") == (fn.SHAPE_FLAT, fn.ROLE_CURRENT)
    assert [fn.rank(arch, s, "2025.11")[1] for s in later] == [fn.ROLE_UNKNOWN] * 2
    assert fn.rank(arch, "Wallx1", "2026.1") == (fn.SHAPE_FLAT, fn.ROLE_LEGACY)
    assert fn.rank(arch, "WallOuterCapFrac", "2026.1")[1] == fn.ROLE_CURRENT
    assert fn.rank("SurfaceProperties", "soildepth", "2026.4")[1] == fn.ROLE_CURRENT
    mp = "ModelPhysics"
    assert fn.rank(mp, "laimethod", "2026.4")[1] == fn.ROLE_UNKNOWN
    assert fn.rank(mp, "laimethod", "2026.5")[1] == fn.ROLE_CURRENT
    assert fn.rank(mp, "leaf_area_index", "2026.4")[1] == fn.ROLE_UNKNOWN
    assert fn.rank(mp, "leaf_area_index", "2026.5")[1] == fn.ROLE_PUBLIC
    assert fn.rank(mp, "internal_shading", "2026.6.dev3")[1] == fn.ROLE_UNKNOWN
    assert fn.rank(arch, "no_such_field", "2025.11")[1] == fn.ROLE_UNKNOWN


def test_fixture_walk_rejects_a_kept_spelling_and_a_missing_fold_leaf():
    """The release walk is itself checked on two contradictions it must see."""
    found = {"contradictions": [], "unmatched": {}}
    _compare(ArchetypeProperties, {"Wallx1": 1}, {"Wallx1": 1}, "2026.1", "", found)
    _compare(
        ModelPhysics,
        {"rcmethod": 1},
        {"stebbs": {"enabled": True}},
        "2026.5",
        "",
        found,
    )
    _compare(
        ArchetypeProperties,
        {"Wallx1": 1},
        {"Wallx1": 1, "WallOuterCapFrac": 2},
        "2026.1",
        "",
        found,
    )
    _compare(
        ModelPhysics,
        {"rcmethod": 1},
        {"rcmethod": 1, "stebbs": {"capacitance": 1}},
        "2026.5",
        "",
        found,
    )
    assert [c[2] for c in found["contradictions"]] == [
        "Wallx1",
        "rcmethod",
        "Wallx1",
        "rcmethod",
    ]


def test_fixture_walk_accepts_a_switch_folded_into_its_own_block():
    """``stebbs: 1`` becoming ``stebbs: {enabled: ...}`` is the fold, not a leftover."""
    found = {"contradictions": [], "unmatched": {}}
    _compare(
        ModelPhysics,
        {"stebbs": 1},
        {"stebbs": {"enabled": True}},
        "2026.5",
        "",
        found,
    )
    assert found == {"contradictions": [], "unmatched": {}}


def test_continuation_and_cross_facet_retirements_are_dated():
    """The retirements of #2003 and #2085, with owner, version and guard."""
    recorded = {
        (e.owner, e.at, e.old, e.guard)
        for e in fn.EVENTS
        if e.kind == "retire" and e.ref in {"#2003", "#2085"}
    }
    dev14 = ("dt_since_start", "tair_av", "tstep_prev", "l_mod", "ustar", "ra_h")
    assert recorded == {
        ("InitialStates", "2026.6.dev13", "qn_surfs", "radiation_memory_placeholder"),
        ("InitialStates", "2026.6.dev13", "dqndt_surf", "radiation_memory_placeholder"),
        *(
            ("InitialStates", "2026.6.dev14", name, "continuation_placeholder")
            for name in (*dev14, "rb", "rs")
        ),
        ("InitialStateVeg", "2026.6.dev14", "wu", "continuation_placeholder"),
        ("RoofLayer", "2026.6.dev22", "wall_specular_frac", None),
        ("WallLayer", "2026.6.dev22", "roof_albedo_dir_mult_fact", None),
    }
    for veg in ("InitialStateEvetr", "InitialStateDectr", "InitialStateGrass"):
        assert fn.name_at(veg, "wu", "2026.6.dev13") == "wu"
        assert fn.name_at(veg, "wu", "2026.6.dev14") is None


def test_building_layers_carry_the_surface_renames():
    """Roofs and walls renamed their copies of three surface fields at 2026.5."""
    for owner in ("RoofLayer", "WallLayer"):
        assert fn.name_at(owner, "wetthresh", "2026.4") == "wetthresh"
        assert fn.name_at(owner, "wetthresh", "2026.5") == "wet_threshold"


# -- One spelling per field ---------------------------------------------------


def test_spellings_by_age_follow_the_last_time_a_spelling_was_left():
    """A round trip leaves the name it returned to as the newest spelling."""
    aged = fn.spellings_by_age(
        "StebbsProperties", ("DaylightControl", "control_daylight", "daylight_control")
    )
    assert [(s.spelling, s.role) for s in aged] == [
        ("daylight_control", "newer"),
        ("control_daylight", "old"),
        ("DaylightControl", "old"),
    ]


def test_an_accepted_spelling_is_described_as_accepted():
    """A bridge spelling the loader took is never reported as a replaced name."""
    aged = fn.spellings_by_age(
        "StebbsProperties", ("DestinationWasteHeat", "destination_waste_heat")
    )
    assert [(s.spelling, s.role, s.changed_at) for s in aged] == [
        ("destination_waste_heat", "newer", None),
        ("DestinationWasteHeat", "accepted", "2026.6.dev4"),
    ]
    message = str(
        fn.SpellingClashError(
            "stebbs", (fn.SpellingClash("StebbsProperties", "x", aged),)
        )
    )
    assert "accepted at schema 2026.6.dev4 but never the field's name" in message
    assert "replaced" not in message


def _site_node(container: str, node: dict) -> dict:
    return {"sites": [{"properties": {container: node}}]}


def test_a_clash_is_found_across_more_than_one_rename():
    """Identity covers the whole field, not one rename's two ends."""
    node = {"DeepSoilTemperature": 1, "temperature_air_annual_mean": 2}
    [clash] = fn.find_spelling_clashes(_site_node("stebbs", node))
    assert [s.spelling for s in clash.spellings] == [
        "temperature_air_annual_mean",
        "DeepSoilTemperature",
    ]


def test_find_spelling_clashes_ignores_key_order_and_ranks_live_spellings():
    """A public alias outranks the current name; key order never decides."""
    for physics in (
        {"snow_use": 1, "snow": 2, "snowuse": 3},
        {"snowuse": 3, "snow": 2, "snow_use": 1},
    ):
        [clash] = fn.find_spelling_clashes({"model": {"physics": physics}})
        assert clash.location == "model.physics"
        assert clash.field == "snow_use"
        assert [(s.spelling, s.role, s.changed_at) for s in clash.spellings] == [
            ("snow", "public", None),
            ("snow_use", "current", None),
            ("snowuse", "old", "2026.5"),
        ]
    assert fn.find_spelling_clashes({"model": {"physics": {"snow": 1}}}) == ()


def test_spellings_the_ledger_cannot_rank_keep_neither():
    """Equal preference proposes no spelling to keep, whatever the key order."""
    aged = fn.spellings_by_age("StebbsProperties", ["zz", "aa"])
    assert [(s.spelling, s.role) for s in aged] == [("aa", "old"), ("zz", "old")]
    error = fn.SpellingClashError(
        "x", (fn.SpellingClash("StebbsProperties", "f", aged),)
    )
    assert "(keep only one of them)" in str(error)


def test_a_field_written_three_ways_is_one_clash():
    """A field written three ways gives one clash with one newer spelling."""
    node = {
        "WaterTankWaterVolume": 1,
        "water_tank_water_volume": 2,
        "hot_water_tank_volume": 3,
        "unrelated": 4,
    }
    [clash] = fn.find_spelling_clashes(_site_node("building_archetype", node))
    assert [(s.spelling, s.role) for s in clash.spellings] == [
        ("hot_water_tank_volume", "newer"),
        ("water_tank_water_volume", "old"),
        ("WaterTankWaterVolume", "old"),
    ]


def test_every_shipped_release_is_a_harvested_point():
    """Each release with a fixture is read at its own tag, not at a nearby commit.

    2026.6.5 was cut from a release branch, so master's last commit under its
    collapsed label is not the release; the harvest reads the tag itself. The
    commit recorded for each release is checked against the tag's commit,
    pinned below.
    """
    releases = {
        path.stem for path in (_ROOT / "test/fixtures/release_configs").glob("*.yml")
    }
    points = {label: commit for label, _, commit in _harvest()["points"]}
    assert releases <= set(points)
    assert {release: points[release] for release in releases} == _RELEASE_TAG_COMMITS


# The commit each release tag points at (`git rev-parse --short=9 TAG^{commit}`),
# pinned so that the check needs no tags in the checkout.
_RELEASE_TAG_COMMITS = {
    "2025.10.15": "ea7c5d531",
    "2025.11.20": "c4f28cb0a",
    "2026.1.28": "dea6041c8",
    "2026.4.3": "7af268799",
    "2026.6.5": "4549d784f",
}


@pytest.mark.parametrize("spelling", ["roughlen_mom_method", "roughness_length_mom"])
def test_reader_only_spellings_do_not_change_schema_or_bridge_views(spelling):
    assert spelling in fn.known_spellings("ModelPhysics", "roughness_length_momentum")
    assert spelling not in fn.known_spellings(
        "ModelPhysics", "roughness_length_momentum", version="2026.6.dev23"
    )
    assert spelling not in fn.renames_for("ModelPhysics")
    assert spelling not in fn.unguarded_renames("ModelPhysics")
    assert spelling not in fn.bridge_renames("ModelPhysics")
    assert all(event.kind != "reader" for event in fn.step("2026.6.dev23", "2026.6.dev24"))
