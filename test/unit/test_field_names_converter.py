"""Tests that the converter reads field renames and retired drops from the ledger (gh#2690)."""

from __future__ import annotations

import ast
from copy import deepcopy
import json
from pathlib import Path

import pytest
import yaml

from supy.data_model.configuration import CURRENT_SCHEMA_VERSION
from supy.data_model.configuration.migration import SchemaMigrator, migrate_config_file
from supy.data_model.core import field_names as fn
from supy.data_model.core.config import SUEWSConfig
from supy.util.converter import yaml_upgrade as yu
from supy.util.converter.yaml_upgrade import (
    YamlSpellingClashError,
    YamlUpgradeError,
    migrate_document,
    upgrade_soil_observation,
    upgrade_yaml,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.core,
    pytest.mark.cfg,
    pytest.mark.contract("C-MIGRATE"),
]

_REPO_ROOT = Path(__file__).resolve().parents[2]
_SRC_SUPY = _REPO_ROOT / "src" / "supy"
_RELEASE_CONFIGS = _REPO_ROOT / "test" / "fixtures" / "release_configs"


# -- AST guards --------------------------------------------------------------


def test_yaml_upgrade_imports_no_rename_tables_from_field_renames():
    """``yaml_upgrade.py`` must not import any rename table from ``field_renames.py``."""
    path = _SRC_SUPY / "util" / "converter" / "yaml_upgrade.py"
    tree = ast.parse(path.read_text(encoding="utf-8"))
    imported: list[str] = []
    for node in ast.walk(tree):
        if isinstance(node, ast.ImportFrom) and (node.module or "").endswith(
            "field_renames"
        ):
            for alias in node.names:
                if "RENAME" in alias.name or alias.name == "rename_keys_recursive":
                    imported.append(alias.name)
    assert imported == []


def test_only_resolved_document_runs_converter_handler_chains():
    """No code outside ``_migrate_resolved_document`` (and internal wrappers) runs handler chains.

    Allowed callers inside ``yaml_upgrade.py``:
    - ``_migrate_resolved_document`` (route selection after source resolution);
    - ``_run_migration`` (execution of the resolved handler chain);
    - ``_with_*`` handler composers wrapping ``_HANDLERS`` entries;
    - ``_resolve_handler_chain`` and ``apply_migration_handler`` definitions.
    """
    forbidden_calls = {"_resolve_handler_chain", "apply_migration_handler"}
    violations: list[str] = []

    for py_file in sorted(_SRC_SUPY.rglob("*.py")):
        rel = py_file.relative_to(_SRC_SUPY).as_posix()
        tree = ast.parse(py_file.read_text(encoding="utf-8"))

        class _Visitor(ast.NodeVisitor):
            def __init__(self, rel_path: str) -> None:
                self.rel_path = rel_path
                self.stack: list[str] = []

            def visit_FunctionDef(self, node: ast.FunctionDef) -> None:
                self.stack.append(node.name)
                self.generic_visit(node)
                self.stack.pop()

            def visit_Call(self, node: ast.Call) -> None:
                name = None
                if isinstance(node.func, ast.Name):
                    name = node.func.id
                elif isinstance(node.func, ast.Attribute):
                    name = node.func.attr
                if name in forbidden_calls:
                    enclosing = ".".join(self.stack) or "<module>"
                    allowed = self.rel_path == "util/converter/yaml_upgrade.py" and (
                        self.stack
                        and (
                            (name == "_resolve_handler_chain" and self.stack[0] == "_migrate_resolved_document")
                            or (name == "apply_migration_handler" and self.stack[0] == "_run_migration")
                            or self.stack[0].startswith("_with_")
                        )
                    )
                    if not allowed:
                        violations.append(
                            f"{self.rel_path}:{node.lineno} in {enclosing} calls {name}"
                        )
                self.generic_visit(node)

        _Visitor(rel).visit(tree)

    assert violations == []


# -- Ledger views and safe mutators ------------------------------------------


def test_pre_root_table_renames_are_dated_at_lineage_root():
    """The six pre-YAML renames are dated at ``2025.10`` so 2025.10 -> 2025.11 skips them."""
    pre_root = {
        ("SurfaceProperties", "chanohm"),
        ("SurfaceProperties", "cpanohm"),
        ("SurfaceProperties", "kkanohm"),
        ("ThermalLayers", "cp"),
        ("ModelPhysics", "diagmethod"),
        ("ModelPhysics", "localclimatemethod"),
    }
    found = {(e.owner, e.old): e.at for e in fn.EVENTS if (e.owner, e.old) in pre_root}
    assert found == dict.fromkeys(pre_root, "2025.10")
    assert fn.renames_between("SurfaceProperties", "2025.10", "2025.11") == ()
    assert fn.renames_between("ModelPhysics", "2025.10", "2025.11") == ()


def test_rename_key_preserves_order_and_refuses_clash():
    node = {"a": 1, "snowuse": 0, "b": 2}
    assert fn.rename_key(node, "ModelPhysics", "snowuse", "snow_use", "model.physics")
    assert list(node) == ["a", "snow_use", "b"]
    assert node["snow_use"] == 0

    clashing = {"snowuse": 0, "snow_use": 1}
    with pytest.raises(fn.SpellingClashError):
        fn.rename_key(clashing, "ModelPhysics", "snowuse", "snow_use", "model.physics")
    assert clashing == {"snowuse": 0, "snow_use": 1}


def test_rename_key_handles_stebbs_block_and_flat_alias_clash():
    """Flat ``stebbs_method`` beside a ``stebbs`` block is left for the fold,
    unless another flat alias also clashes with it (PR #2702 R3 major 2)."""
    with_block = {"stebbs_method": 1, "stebbs": {"enabled": False}}
    assert (
        fn.rename_key(
            with_block, "ModelPhysics", "stebbs_method", "stebbs", "model.physics"
        )
        is False
    )
    assert with_block == {"stebbs_method": 1, "stebbs": {"enabled": False}}

    with_two_flat = {
        "stebbs_method": 1,
        "stebbsmethod": 2,
        "stebbs": {"enabled": False},
    }
    with pytest.raises(fn.SpellingClashError):
        fn.rename_key(
            with_two_flat, "ModelPhysics", "stebbs_method", "stebbs", "model.physics"
        )
    assert with_two_flat == {
        "stebbs_method": 1,
        "stebbsmethod": 2,
        "stebbs": {"enabled": False},
    }

    with_scalar_wrapper = {"stebbs_method": 1, "stebbs": {"value": 2}}
    with pytest.raises(fn.SpellingClashError):
        fn.rename_key(
            with_scalar_wrapper,
            "ModelPhysics",
            "stebbs_method",
            "stebbs",
            "model.physics",
        )


def test_drop_key_removes_field_and_refuses_clash():
    node = {"BuildingType": "Residential", "other": 1}
    assert fn.drop_key(
        node, "ArchetypeProperties", "BuildingType", "building_archetype"
    )
    assert node == {"other": 1}

    clashing = {"BuildingType": "Residential", "building_type": "Office"}
    with pytest.raises(fn.SpellingClashError):
        fn.drop_key(
            clashing, "ArchetypeProperties", "BuildingType", "building_archetype"
        )
    assert clashing == {"BuildingType": "Residential", "building_type": "Office"}


def test_stebbs_block_holding_only_parameters_upgrades_cleanly():
    """A ``stebbs`` block holding only ``parameters`` is a nested block, not a switch."""
    cfg = {
        "schema_version": "2026.5",
        "model": {"physics": {"stebbs": {"parameters": {"value": 2}}}},
        "sites": [],
    }
    # This synthetic fragment does not fit a released writer shape.
    with pytest.raises(YamlUpgradeError, match="no release fits"):
        migrate_document(cfg, "2026.5", "2026.6.dev27")
    to_dev27 = migrate_document(deepcopy(cfg), "2026.6.5", "2026.6.dev27")
    assert to_dev27["model"]["physics"]["stebbs"] == {"parameters": {"value": 2}}
    migrated = migrate_document(cfg, "2026.6.5", CURRENT_SCHEMA_VERSION)
    assert migrated["model"]["physics"]["stebbs"] == {}


def test_migrate_document_rejects_cyclic_python_containers():
    """Direct Python-dict callers get the same recursion guard as YAML text callers."""
    cyclic: dict = {"schema_version": CURRENT_SCHEMA_VERSION, "sites": []}
    cyclic["sites"].append(cyclic)
    with pytest.raises(YamlUpgradeError, match="recursive alias"):
        migrate_document(cyclic, CURRENT_SCHEMA_VERSION, CURRENT_SCHEMA_VERSION)


# -- 2026.6.dev24 loader table parity ----------------------------------------


def _historical_loader_tables():
    """Reconstruct retired tables independently from the recorded harvest."""
    harvest_path = _REPO_ROOT / "test" / "fixtures" / "field_names" / "harvest.json"
    harvest = json.loads(harvest_path.read_text(encoding="utf-8"))
    version_rank = {ver: idx for idx, (ver, *_rest) in enumerate(harvest["points"])}

    by_table: dict[str, dict[str, str]] = {}
    best_rank: dict[tuple[str, str], int] = {}
    dropped_by_domain: dict[str, set[str]] = {
        "ArchetypeProperties": set(),
        "StebbsProperties": set(),
    }
    for table, old, new, _commit, ver, _in_head in harvest["table_pairs"]:
        if table == "yaml_upgrade:_ARCH_DROPS_TO_DEV11":
            dropped_by_domain["ArchetypeProperties"].add(old)
        elif table == "yaml_upgrade:_STEBBS_DROPS_TO_DEV11":
            dropped_by_domain["StebbsProperties"].add(old)
        elif table.startswith("field_renames:"):
            table_name = table.removeprefix("field_renames:")
            rank = version_rank.get(ver, -1)
            if rank >= best_rank.get((table_name, old), -2):
                best_rank[table_name, old] = rank
                by_table.setdefault(table_name, {})[old] = new

    # Historical STEBBSPROPERTIES_DEV8_RENAMES_PYDANTIC pruned the 2-cycle
    # against STEBBSPROPERTIES_DEV12_RENAMES (daylight_control <-> control_daylight).
    dev12 = by_table["STEBBSPROPERTIES_DEV12_RENAMES"]
    by_table["STEBBSPROPERTIES_DEV8_RENAMES_PYDANTIC"] = {
        old: new
        for old, new in by_table["STEBBSPROPERTIES_DEV8_RENAMES"].items()
        if dev12.get(new) != old
    }

    return by_table, dropped_by_domain


def test_loader_rename_tables_match_dev24_field_renames_pair_for_pair():
    """Compare every loader table with independently reconstructed historical pairs."""
    by_table, dropped_by_domain = _historical_loader_tables()
    expected_sources = {
        "ModelPhysics": (
            "MODELPHYSICS_RENAMES",
            "MODELPHYSICS_SUFFIX_RENAMES",
            "MODELPHYSICS_SOIL_RENAMES",
        ),
        "LAIParams": ("LAIPARAMS_RENAMES",),
        "SurfaceProperties": (
            "SURFACEPROPERTIES_RENAMES",
            "SURFACEPROPERTIES_ANOHM_RENAMES",
        ),
        "VegetatedSurfaceProperties": ("VEGETATEDSURFACEPROPERTIES_RENAMES",),
        "EvetrProperties": ("EVETRPROPERTIES_RENAMES",),
        "DectrProperties": ("DECTRPROPERTIES_RENAMES",),
        "SnowParams": ("SNOWPARAMS_RENAMES", "SNOWPARAMS_INTERMEDIATE_RENAMES"),
        "ArchetypeProperties": (
            "ARCHETYPEPROPERTIES_RENAMES",
            "ARCHETYPEPROPERTIES_PASCAL_RENAMES",
            "ARCHETYPEPROPERTIES_DEV3_RENAMES",
            "ARCHETYPEPROPERTIES_DEV6_RENAMES",
            "ARCHETYPEPROPERTIES_DEV7_RENAMES",
            "ARCHETYPEPROPERTIES_DEV12_RENAMES",
        ),
        "StebbsProperties": (
            "STEBBSPROPERTIES_RENAMES",
            "STEBBSPROPERTIES_DEV3_RENAMES",
            "STEBBSPROPERTIES_DEV8_RENAMES_PYDANTIC",
            "STEBBSPROPERTIES_DEV12_RENAMES",
        ),
        "CO2Params": ("CO2PARAMS_RENAMES",),
    }
    models = fn._model_classes()
    actual_tables = yu._loader_rename_tables()

    for cls_name in expected_sources:
        cls = models[cls_name]
        merged: dict[str, str] = {}
        for base in reversed(cls.__mro__):
            for table_name in expected_sources.get(base.__name__, ()):
                assert table_name in by_table, f"missing {table_name} in harvest"
                merged.update(by_table[table_name])
        for dropped in dropped_by_domain.get(cls_name, ()):
            merged.pop(dropped, None)

        expected_resolved: dict[str, str] = {}
        for key in merged:
            cur = key
            seen: set[str] = set()
            while cur in merged and cur not in seen:
                seen.add(cur)
                cur = merged[cur]
            if cur != key:
                expected_resolved[key] = cur
        # A field retired since (AnOHM's three, gh#2907) takes its old
        # spellings with it: the loader no longer renames them to anything.
        # The air temperatures moved to another block after that (#2932), so
        # their old spellings are still renamed before the move.
        retired_now = fn.retired(cls_name, "2026.6.dev31")
        expected_resolved = {
            old: new for old, new in expected_resolved.items() if new not in retired_now
        }

        actual_merged: dict[str, str] = {}
        for base in reversed(cls.__mro__):
            for t in actual_tables.get(base.__name__, ()):
                actual_merged.update(t)
        assert actual_merged == expected_resolved, cls_name

    # BuildingLayer keeps only its three real renamed fields, not borrowed surface fields.
    assert actual_tables["BuildingLayer"] == (
        {
            "soilstorecap": "soil_store_capacity",
            "statelimit": "state_limit",
            "wetthresh": "wet_threshold",
        },
    )


# -- Route checks across every converter entry point -------------------------


def test_schema_migrator_refuses_clash_at_same_and_older_versions(tmp_path):
    """``SchemaMigrator.migrate`` and ``migrate_config_file`` refuse spelling clashes."""
    clashing_current = {
        "schema_version": CURRENT_SCHEMA_VERSION,
        "model": {"physics": {"snow": 0, "snow_use": 1}},
        "sites": [],
    }
    with pytest.raises(YamlSpellingClashError):
        SchemaMigrator().migrate(
            clashing_current,
            from_version=CURRENT_SCHEMA_VERSION,
            to_version=CURRENT_SCHEMA_VERSION,
        )

    clashing_older = {
        "schema_version": "2026.5",
        "model": {"physics": {"snowuse": 0, "snow_use": 1}},
        "sites": [],
    }
    in_path = tmp_path / "in.yml"
    out_path = tmp_path / "out.yml"
    in_path.write_text(yaml.safe_dump(clashing_older), encoding="utf-8")
    with pytest.raises(YamlSpellingClashError):
        migrate_config_file(str(in_path), str(out_path))
    assert not out_path.exists()


def test_python_dict_repeated_scalar_container_and_cycle_rejected_before_copy():
    """Shared scalar-heavy containers and cycles fail fast in ``migrate_document``
    and ``SchemaMigrator.migrate`` based on total expanded entries."""
    # Only 1,000 repeated container references, but 2,000,000 repeated entries
    # (> _ALIAS_EXPANSION_LIMIT = 1,000,000).
    shared_scalars = [0] * 2_000
    bomb = {
        "schema_version": CURRENT_SCHEMA_VERSION,
        "sites": [shared_scalars] * 1_000,
    }
    with pytest.raises(YamlUpgradeError, match="repeated entries"):
        migrate_document(
            bomb,
            from_schema=CURRENT_SCHEMA_VERSION,
            to_schema=CURRENT_SCHEMA_VERSION,
        )
    with pytest.raises(YamlUpgradeError, match="repeated entries"):
        SchemaMigrator().migrate(
            bomb,
            from_version=CURRENT_SCHEMA_VERSION,
            to_version=CURRENT_SCHEMA_VERSION,
        )

    cyclic: dict = {"schema_version": CURRENT_SCHEMA_VERSION}
    cyclic["self"] = cyclic
    with pytest.raises(YamlUpgradeError, match="recursive alias"):
        migrate_document(
            cyclic,
            from_schema=CURRENT_SCHEMA_VERSION,
            to_schema=CURRENT_SCHEMA_VERSION,
        )
    with pytest.raises(YamlUpgradeError, match="recursive alias"):
        SchemaMigrator().migrate(
            cyclic,
            from_version=CURRENT_SCHEMA_VERSION,
            to_version=CURRENT_SCHEMA_VERSION,
        )

    # Small shared block is detached without mutating caller input.
    shared_physics = {"snowuse": 0}
    small = {
        "schema_version": "2026.5",
        "model": {"physics": shared_physics},
        "extra": [shared_physics, shared_physics],
        "sites": [],
    }
    with pytest.raises(YamlUpgradeError, match="no release fits"):
        migrate_document(small, "2026.5")
    migrated = migrate_document(
        small,
        from_schema="2026.6.5",
        to_schema=CURRENT_SCHEMA_VERSION,
    )
    assert shared_physics == {"snowuse": 0}
    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION
    assert migrated["extra"][0] is not migrated["extra"][1]


def test_migrate_document_stamps_target_schema_version_for_direct_callers():
    """Direct callers of ``migrate_document`` receive target-schema content
    stamped with ``to_schema`` so subsequent loading sees the migrated version."""
    src_cfg = yaml.safe_load(
        (_RELEASE_CONFIGS / "2026.4.3.yml").read_text(encoding="utf-8")
    )
    assert src_cfg.get("schema_version") != CURRENT_SCHEMA_VERSION

    migrated = migrate_document(
        src_cfg,
        from_schema="2026.4",
        to_schema=CURRENT_SCHEMA_VERSION,
    )
    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION
    assert SchemaMigrator().auto_detect_version(migrated) == CURRENT_SCHEMA_VERSION
    assert yu.to_current_schema(migrated).source_label is None
    loaded = SUEWSConfig.model_validate(migrated)
    assert loaded.schema_version == CURRENT_SCHEMA_VERSION
    # Original caller dict is untouched.
    assert src_cfg.get("schema_version") != CURRENT_SCHEMA_VERSION


def test_soil_forcing_route_refuses_unguarded_clash_and_guarded_conflict(tmp_path):
    """``upgrade_soil_observation`` checks spelling clashes via ``migrate_document``
    and retains its guarded soil-selector conflict check."""
    forcing_path = tmp_path / "forcing.txt"
    forcing_path.write_text(
        "iy id it imin qn qh qe qs qf U RH Tair pres rain kdown snow ldown fcld Wuh xsmd lai kdiff kdir wdir\n"
        "2012 1 0 0 -999 -999 -999 -999 -999 2.0 70.0 10.0 101.0 0.0 0.0 0.0 300.0 -999 0.0 0.2 -999 -999 -999 -999\n",
        encoding="utf-8",
    )
    out_yaml = tmp_path / "out.yml"
    out_forcing = tmp_path / "out_forcing.txt"
    manifest = tmp_path / "manifest.json"

    # 1. Unguarded spelling clash (`snowuse` beside `snow_use`) refused before writes.
    clash_yaml = tmp_path / "clash.yml"
    clash_yaml.write_text(
        yaml.safe_dump({
            "schema_version": "2026.5",
            "model": {"physics": {"snowuse": 0, "snow_use": 1}},
            "sites": [],
        }),
        encoding="utf-8",
    )
    with pytest.raises(YamlSpellingClashError):
        upgrade_soil_observation(
            clash_yaml, forcing_path, out_yaml, out_forcing, manifest
        )
    assert not out_yaml.exists()

    dry = upgrade_soil_observation(
        clash_yaml, forcing_path, out_yaml, out_forcing, manifest, dry_run=True
    )
    assert not dry["completed"]
    assert any("snow_use" in err and "snowuse" in err for err in dry["errors"])
    assert not out_yaml.exists()

    # 2. Guarded soil selector conflict (`soil_moisture` beside `soil_moisture_deficit`)
    # still refused by soil_forcing.py with SOIL_CONTRACT_CONFLICT.
    conflict_yaml = tmp_path / "conflict.yml"
    conflict_yaml.write_text(
        yaml.safe_dump({
            "schema_version": "2026.5",
            "model": {"physics": {"soil_moisture": 0, "soil_moisture_deficit": 0}},
            "sites": [],
        }),
        encoding="utf-8",
    )
    with pytest.raises(YamlUpgradeError, match="legacy and canonical"):
        upgrade_soil_observation(
            conflict_yaml, forcing_path, out_yaml, out_forcing, manifest
        )
    assert not out_yaml.exists()


@pytest.mark.parametrize(
    "release_tag",
    ["2025.10.15", "2025.11.20", "2026.1.28", "2026.4.3", "2026.6.5"],
)
def test_release_sample_upgrades_and_validates_strictly(tmp_path, release_tag):
    """Every shipped release sample upgrades through the ledger and validates strictly."""
    src = _RELEASE_CONFIGS / f"{release_tag}.yml"
    dst = tmp_path / f"{release_tag}.upgraded.yml"
    upgrade_yaml(src, dst, from_ver=release_tag)
    upgraded = yaml.safe_load(dst.read_text(encoding="utf-8"))
    assert upgraded["schema_version"] == CURRENT_SCHEMA_VERSION
    loaded = SUEWSConfig.model_validate(upgraded)
    assert loaded.schema_version == CURRENT_SCHEMA_VERSION
