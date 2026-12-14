"""Guard tests for the single field-name ledger (#2690).

Verifies the ledger consumers and validation entry contract of #2690:

1. No old-to-new field-name mapping literal exists outside ``field_names.tsv`` /
   ``field_names.py``, and ``field_renames.py`` is gone and unimported.
2. Every consumer view derived from the ledger matches the ledger.
3. Validation and loader routes scan written clashes exactly once.
"""

from __future__ import annotations

import ast
import builtins
from collections import Counter
from collections.abc import Generator
from contextlib import contextmanager
from copy import deepcopy
from dataclasses import replace
from functools import cache
from importlib.resources import files
import importlib.util
import io
from itertools import combinations
import json
from pathlib import Path
import re
import sys
from types import MappingProxyType

from click.testing import CliRunner
import pandas as pd
import pytest
import yaml

from supy.cmd.validate_config import cli as validate_cli, validate_single_file
from supy.data_model.configuration import (
    CURRENT_SCHEMA_VERSION,
    update_yaml_schema_version,
    validate_config_against_schema,
)
from supy.data_model.configuration.migration import SchemaMigrator
from supy.data_model.core import (
    config as cfg_mod,
    field_names as fn,
    physics_families as pf,
    profile as prof_mod,
    site as site_mod,
)
import supy.data_model.core.df_column_renames as df_renames
from supy.data_model.core.type import resolve_rsl_code
import supy.data_model.doc_utils as docs_mod
from supy.data_model.validation import engine, readiness, validate_config
from supy.data_model.validation.core.yaml_helpers import get_value_safe
from supy.data_model.validation.pipeline import (
    orchestrator,
    structure_checks,
    style_ledger,
)
from supy.data_model.validation.pipeline.document import ConfigDocument
from supy.data_model.validation.rules.readonly_model import freeze_model
from supy.data_model.validation.rules.typed_view import PhysicsView
from supy.suews_checkpoint import CURRENT_CHECKPOINT_SCHEMA_VERSION, SUEWSCheckpoint
from supy.util.converter import yaml_upgrade as yu
from supy.util.converter.soil_forcing import convert_soil_observation_files

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-MIGRATE", "C-VALID"),
]

_REPO_ROOT = Path(__file__).resolve().parents[2]
_SRC_SUPY = _REPO_ROOT / "src" / "supy"
_DOCS_DIR = _REPO_ROOT / "docs"
_MCP_SRC = _REPO_ROOT / "mcp" / "src"


# ---------------------------------------------------------------------------
# Guard 1: No old-to-new field-name mapping outside the ledger
# ---------------------------------------------------------------------------


def _ledger_rename_pairs() -> set[tuple[str, str]]:
    """Return every (old, new) and (new, old) pair recorded in ``field_names.tsv``."""
    pairs: set[tuple[str, str]] = set()
    for event in fn.EVENTS:
        if event.kind not in {"rename", "alias", "accept", "reader", "fold"}:
            continue
        if not event.old or not event.new or event.old == event.new:
            continue
        pairs.add((event.old, event.new))
        pairs.add((event.new, event.old))
        if "." in event.new:
            container = event.new.split(".", 1)[0]
            if event.kind == "fold" and container != event.old:
                pairs.update(((event.old, container), (container, event.old)))
            leaf = event.new.rsplit(".", 1)[-1]
            if leaf != event.old:
                pairs.add((event.old, leaf))
                pairs.add((leaf, event.old))
    for owner in fn.owners():
        for old, new in fn.renames_for(owner).items():
            pairs.add((old, new))
            pairs.add((new, old))
        for old, new in fn.folds_for(owner).items():
            pairs.add((old, new))
            pairs.add((new, old))
            leaf = new.rsplit(".", 1)[-1]
            if leaf != old:
                pairs.add((old, leaf))
                pairs.add((leaf, old))
    return pairs


def _str_literal(node: ast.AST | None) -> str | None:
    if isinstance(node, ast.Constant) and isinstance(node.value, str):
        return node.value
    return None


def _ledger_query_literal_ids(tree: ast.AST) -> set[int]:
    """Exclude ledger query arguments from copied-literal mapping candidates."""
    query_literals = {
        id(sub)
        for call in ast.walk(tree)
        if isinstance(call, ast.Call)
        and (
            (isinstance(call.func, ast.Name) and call.func.id == "bridge_columns")
            or (
                isinstance(call.func, ast.Attribute)
                and call.func.attr == "bridge_columns"
            )
        )
        for sub in ast.walk(call)
    }
    for subscript in ast.walk(tree):
        if (
            isinstance(subscript, ast.Subscript)
            and id(subscript.value) in query_literals
        ):
            query_literals.update(id(sub) for sub in ast.walk(subscript.slice))
    return query_literals


def _targets(stmt: ast.Assign | ast.AnnAssign):
    return stmt.targets if isinstance(stmt, ast.Assign) else [stmt.target]


def _popped_key(value: ast.AST | None) -> str | None:
    if (
        isinstance(value, ast.Call)
        and isinstance(value.func, ast.Attribute)
        and value.func.attr == "pop"
        and value.args
    ):
        return _str_literal(value.args[0])
    return None


def _fold_moves(stmt: ast.Assign | ast.AnnAssign, old: str | None):
    if old is None:
        return []
    return [
        (stmt.lineno, old, event.new)
        for target in _targets(stmt)
        if isinstance(target, ast.Subscript)
        for event in fn.EVENTS
        if event.kind == "fold"
        and event.old == old
        and event.new.rsplit(".", 1)[-1] == _str_literal(target.slice)
    ]


def _extract_function_fold_pairs(tree: ast.AST) -> list[tuple[int, str, str]]:
    """Find split-statement folds within each function."""
    found: list[tuple[int, str, str]] = []
    fold_pairs = {
        (event.old, part)
        for event in fn.EVENTS
        if event.kind == "fold"
        and event.old
        and event.new
        and event.old not in event.new.split(".")
        for part in (*event.new.split("."), event.new)
        if part != event.old
    }
    for node in ast.walk(tree):
        if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef)):
            # Track a popped legacy value across statements, including folds
            # whose old flat spelling is also the current nested leaf name.
            popped = {
                target.id: old
                for stmt in ast.walk(node)
                if isinstance(stmt, (ast.Assign, ast.AnnAssign))
                and (old := _popped_key(stmt.value)) is not None
                for target in _targets(stmt)
                if isinstance(target, ast.Name)
            }
            for stmt in ast.walk(node):
                if not isinstance(stmt, (ast.Assign, ast.AnnAssign)) or not isinstance(
                    stmt.value, ast.Name
                ):
                    continue
                found.extend(_fold_moves(stmt, popped.get(stmt.value.id)))
            literals = {_str_literal(sub) for sub in ast.walk(node)}
            found.extend(
                (node.lineno, old, new)
                for old, new in fold_pairs
                if old in literals and new in literals
            )
    return found


def _attribute_pairs(node: ast.AST) -> list[tuple[int, str, str]]:
    """Attribute/column associations in pairs, calls and assignments."""
    if isinstance(node, (ast.Tuple, ast.List)) and len(node.elts) == 2:
        first, second = node.elts
        left, right = _str_literal(first), _str_literal(second)
        if left and right:
            return [(node.lineno, left, right)] if left != right else []
        if left:
            return [(node.lineno, left, sub.attr) for sub in ast.walk(second)
                    if isinstance(sub, ast.Attribute) and sub.attr != left]
        if right:
            return [(node.lineno, sub.attr, right) for sub in ast.walk(first)
                    if isinstance(sub, ast.Attribute) and sub.attr != right]
    if isinstance(node, ast.Call):
        attrs = [sub.attr for arg in node.args for sub in ast.walk(arg)
                 if isinstance(sub, ast.Attribute)]
        strings = [sub.value for arg in node.args for sub in ast.walk(arg)
                   if isinstance(sub, ast.Constant) and isinstance(sub.value, str)]
        return [(node.lineno, attr, text) for attr in attrs for text in strings
                if attr != text]
    if isinstance(node, (ast.Assign, ast.AnnAssign)) and node.value is not None:
        targets = [target.attr for target in _targets(node) if isinstance(target, ast.Attribute)]
        targets.extend(value for target in _targets(node)
                       if isinstance(target, ast.Subscript)
                       and (value := _str_literal(target.slice)) is not None)
        names = [
            sub.attr if isinstance(sub, ast.Attribute) else _str_literal(sub)
            for sub in ast.walk(node.value)
        ]
        return _fold_moves(node, _popped_key(node.value)) + [
            (node.lineno, target, name)
            for target in targets
            for name in names
            if name and target != name
        ]
    return []


def _dict_pairs(node: ast.Dict) -> list[tuple[int, str, str]]:
    found = []
    for key, value in zip(node.keys, node.values):
        left = _str_literal(key)
        if not left or value is None:
            continue
        for sub in ast.walk(value):
            right = sub.attr if isinstance(sub, ast.Attribute) else _str_literal(sub)
            if right and right != left:
                found.append((key.lineno, left, right))
    return found


@cache
def _extract_string_pairs(source: str, filename: str) -> list[tuple[int, str, str]]:
    """Find mapping literals, attribute/column assignments and split fold moves."""
    found: list[tuple[int, str, str]] = []
    tree = ast.parse(source, filename=filename)
    query_literals = _ledger_query_literal_ids(tree)
    for node in ast.walk(tree):
        if isinstance(node, (ast.Call, ast.Tuple, ast.List, ast.Set, ast.BoolOp, ast.IfExp)):
            strings = sorted({sub.value for sub in ast.walk(node)
                              if isinstance(sub, ast.Constant)
                              and isinstance(sub.value, str)
                              and id(sub) not in query_literals
                              and len(sub.value) < 80
                              and not any(c.isspace() for c in sub.value)})
            found.extend((node.lineno, left, right)
                         for left, right in combinations(strings, 2))
        if isinstance(node, ast.Call) and (
            (isinstance(node.func, ast.Name) and node.func.id == "dict")
            or (isinstance(node.func, ast.Attribute) and node.func.attr == "update")
        ):
            found.extend(
                (kw.lineno, kw.arg, value)
                for kw in node.keywords
                if kw.arg is not None
                for sub in ast.walk(kw.value)
                if (value := sub.attr if isinstance(sub, ast.Attribute) else _str_literal(sub))
                and kw.arg != value
            )
        if isinstance(node, ast.Dict):
            found.extend(_dict_pairs(node))
        else:
            found.extend(_attribute_pairs(node))
    found.extend(_extract_function_fold_pairs(tree))
    return found


@pytest.mark.parametrize(
    "source",
    [
        'self._extract_aliased_numeric(surface, "soil_store_capacity", "soilstorecap")',
        '_rename_field(migrated, "path", "dir", "OutputControl", "model.control.output_file")',
        'self.raw.get("net_radiation", self.raw.get("netradiationmethod", 0))',
        '{"snow_use", "snowuse"}',
        '("water_use", "water_use_method", "waterusemethod")',
        '["water_use", "water_use_method", "waterusemethod"]',
        '"snow_use" in raw or "snowuse" in raw',
        'raw["snow_use"] if ok else raw["snowuse"]',
        'def move(raw, nested):\n    legacy = raw.pop("setpoint")\n    nested["setpoint"] = legacy',
        'forcing["file"] = control.pop("forcing_file")',
        'def move(control, forcing):\n    legacy = control.pop("forcing_file")\n    forcing["file"] = legacy',
        'def read(raw):\n    if "forcing_file" in raw:\n        return raw.get("forcing")',
        '{"baset": self.base_temperature}',

        'instance.porosity_min_deciduous = df.loc[grid_id, ("pormin_dec", "0")]',
    ],
)
def test_ast_guard_detects_every_mapping_shape(source: str) -> None:
    """Positive controls stop the guard silently missing a mapping syntax."""
    pairs = {
        (left, right) for _, left, right in _extract_string_pairs(source, "control.py")
    }
    assert pairs & _ledger_rename_pairs()


def test_field_renames_module_is_deleted_and_unimported() -> None:
    """``field_renames.py`` is retired and nothing in source, docs or MCP imports it."""
    assert not (_SRC_SUPY / "data_model" / "core" / "field_renames.py").exists()

    importers: list[str] = []
    roots = [
        _SRC_SUPY,
        _DOCS_DIR,
        _MCP_SRC,
        _REPO_ROOT / "scripts",
    ]
    files = [path for root in roots if root.exists() for path in sorted(root.rglob("*.py"))]
    for py_file in files:
        tree = ast.parse(py_file.read_text(encoding="utf-8"), filename=str(py_file))
        for node in ast.walk(tree):
            if isinstance(node, ast.ImportFrom):
                imported = (node.module or "").endswith("field_renames") or any(
                    alias.name == "field_renames" for alias in node.names
                )
            elif isinstance(node, ast.Import):
                imported = any(alias.name.endswith("field_renames") for alias in node.names)
            else:
                continue
            if imported:
                importers.append(f"{py_file.relative_to(_REPO_ROOT)}:{node.lineno}")
    assert importers == []


def test_no_old_to_new_field_name_mapping_outside_ledger() -> None:
    """No Python module under ``src/supy``, ``docs`` or ``mcp/src`` keeps a rename table."""
    ledger_pairs = _ledger_rename_pairs()
    # Non-rename pairs that happen to coincide with a field name (e.g. guarded
    # shape/unit handler diagnostics or section-path metadata) must be explicitly
    # documented here with a reason. Keep this set empty unless proven non-rename.
    allowed_non_renames: dict[tuple[str, str, str], str] = {
        # PHYSICS_OPTIONS recognises both the parent path and nested leaf path;
        # it does not map these names to each other (the ledger fold changes shape).
        (
            "src/supy/data_model/validation/pipeline/structure_checks.py",
            "enabled",
            "stebbs",
        ): "PHYSICS_OPTIONS lists the parent block and child leaf for path recognition",
    }

    allowed_non_renames[
        "src/supy/data_model/validation/applicability.py", "stebbs", "enabled"
    ] = "Reads the current nested STEBBS enable flag, not a scalar-to-block migration"

    expected_counts = Counter(dict.fromkeys(allowed_non_renames, 1))
    exception_counts: Counter = Counter()
    violations: list[str] = []
    scan_files: list[Path] = []
    for root in (_SRC_SUPY, _DOCS_DIR, _MCP_SRC):
        if root.exists():
            scan_files.extend(sorted(root.rglob("*.py")))

    for py_file in scan_files:
        rel = py_file.relative_to(_REPO_ROOT).as_posix()
        if rel == "src/supy/data_model/core/field_names.py":
            continue
        source = py_file.read_text(encoding="utf-8")
        for lineno, left, right in _extract_string_pairs(source, rel):
            if (left, right) not in ledger_pairs:
                continue
            exception = (rel, left, right)
            if exception in allowed_non_renames:
                exception_counts[exception] += 1
            else:
                violations.append(f"{rel}:{lineno}: ({left!r}, {right!r})")

    assert exception_counts == expected_counts, "Mapping exception counts differ from justified occurrences"
    assert violations == [], (
        "Old-to-new field-name mapping literal found outside field_names.tsv:\n"
        + "\n".join(violations)
    )


@cache
def _bridge_literal_hits(source: str) -> list[tuple[int, str]]:
    """Find exact and lowercased bridge names, excluding ledger query arguments."""
    names = {old for old, new in fn.bridge_renames(None).items() if old != new}
    names.update(df_renames.ANOHM_COLUMNS.values())
    names |= {name.lower() for name in names}
    tree = ast.parse(source)
    query_literals = _ledger_query_literal_ids(tree)
    return [
        (node.lineno, literal)
        for node in ast.walk(tree)
        if (literal := node.arg if isinstance(node, ast.keyword) else _str_literal(node)) in names
        and id(node) not in query_literals
    ]


@pytest.mark.parametrize("literal", ["MaxHeatingPower", "maxheatingpower", "MaxCoolingPower", "maxcoolingpower", "buildingname"])
def test_bridge_literal_guard_detects_case_projections(literal: str) -> None:
    assert _bridge_literal_hits(f'columns = [{literal!r}]') == [(1, literal)]


def _bridge_exceptions():
    """Every source module derives legacy bridge names; non-bridge uses are explicit."""
    exceptions = {
        (
            "data_model/core/site.py",
            "Occupants",
        ): "Human-readable display label, not a field lookup.",
        (
            "data_model/doc_utils.py",
            "sathydraulicconduct",
        ): "Legacy spelling recognised by documentation name-format heuristics.",
        (
            "data_model/validation/catalogue/__init__.py",
            "rcmethod",
        ): "Stable rule identifier for the capacitance rule.",
        (
            "data_model/validation/catalogue/physics_rules.py",
            "rcmethod",
        ): "Stable rule identifier for the capacitance rule.",
        (
            "data_model/validation/catalogue/rules_core.py",
            "rcmethod",
        ): "Stable rule identifier for the capacitance rule.",
        (
            "data_model/validation/rules/hard_invariants.py",
            "rcmethod",
        ): "Stable rule identifier for the capacitance rule.",
        (
            "util/converter/table/table.py",
            "faimethod",
        ): "Historical RunControl.nml header list for pre-YAML table conversion.",
    }
    exceptions.update({
        ("data_model/validation/rules/hard_invariants.py", "occupants"):
            "Current ArchetypeProperties field in the required-field list.",
        ("data_model/core/site.py", "occupants"):
            "Current ArchetypeProperties field in the integer-field list.",
        ("data_model/validation/catalogue/stebbs_rules.py", "occupants"):
            "Current YAML field read by the occupancy rule, not a bridge column.",
        ("data_model/validation/pipeline/science_checks.py", "wwr"):
            "Acronym matched in diagnostic prose, not a bridge lookup.",
    })
    exceptions = {(f"src/supy/{path}", literal): reason
                  for (path, literal), reason in exceptions.items()}
    exceptions["mcp/src/suews_mcp/tools/schema_search.py", "maxconductance"] = (
        "Free-text schema search token, not a field or bridge-column lookup."
    )
    expected_counts = Counter(dict.fromkeys(exceptions, 1))
    helper_keywords = {
        "rslmethod": 1,
        "stabilitymethod": 1,
        "storageheatmethod": 3,
        "ohmincqf": 1,
        "netradiationmethod": 3,
        "stebbsmethod": 3,
        "emissionsmethod": 1,
        "rcmethod": 2,
    }
    for literal, count in helper_keywords.items():
        key = ("src/supy/data_model/validation/catalogue/physics_rules.py", literal)
        exceptions[key] = (
            "Existing validator helper parameter, not a mapping key or bridge lookup; "
            "rcmethod also occurs once as a stable rule identifier."
        )
        expected_counts[key] = count
    tutorial_literals = {
        ("tutorial_01_quick_start.py", "evetreeh"): 1,
        ("tutorial_01_quick_start.py", "dectreeh"): 1,
        ("tutorial_06_external_coupling.py", "snowuse"): 1,
        ("tutorial_06_external_coupling.py", "emissionsmethod"): 2,
    }
    for (tutorial, literal), count in tutorial_literals.items():
        key = (f"docs/source/tutorials/{tutorial}", literal)
        exceptions[key] = (
            "User-facing Sphinx-Gallery tutorial indexing df_state directly; "
            "internal field_names.bridge_columns is not public user tutorial API."
        )
        expected_counts[key] = count
    return exceptions, expected_counts


def test_df_state_methods_contain_no_legacy_bridge_column_literals() -> None:
    """Audit every source module against the bridge ledger."""
    exceptions, expected_counts = _bridge_exceptions()
    exception_counts: Counter = Counter()
    violations: list[str] = []
    scan_files = [path for root in (_SRC_SUPY, _DOCS_DIR, _MCP_SRC)
                  for path in sorted(root.rglob("*.py"))]
    for py_file in scan_files:
        rel = py_file.relative_to(_REPO_ROOT).as_posix()
        if rel == "src/supy/data_model/core/field_names.py":
            continue
        for lineno, literal in _bridge_literal_hits(py_file.read_text(encoding="utf-8")):
            exception = (rel, literal)
            if exception in exceptions:
                exception_counts[exception] += 1
            else:
                violations.append(f"{rel}:{lineno}: {literal!r}")
    assert exception_counts == expected_counts
    assert violations == [], (
        "Hardcoded exact or lowercase legacy bridge column literal:\n"
        + "\n".join(violations)
    )


# ---------------------------------------------------------------------------
# Guard 2: Every derived view matches the ledger
# ---------------------------------------------------------------------------


def _assert_spelling_and_fold_views() -> None:
    """Check every owner's spelling groups and fold paths directly against events."""
    # Check every name group against the events, including guarded and retired names.
    for owner in fn.owners():
        assert fn.fold_targets(owner) == {
            e.old: tuple(e.new.split(".")) for e in fn.EVENTS
            if e.owner == owner and e.kind == "fold" and e.old and e.new
        }
        events = [
            e
            for e in fn.EVENTS
            if e.owner == owner
            and e.old
            and e.new
            and e.kind in {"rename", "alias", "accept"}
        ]
        for event in events:
            expected = {event.new}
            while True:
                expanded = expected | {
                    name
                    for e in events
                    if e.old in expected or e.new in expected
                    for name in (e.old, e.new)
                }
                if expanded == expected:
                    break
                expected = expanded
            actual = fn.spellings_of(owner, event.new, include_retired=True)
            assert actual[0] == event.new
            assert expected == set(actual)
            assert len(actual) == len(set(actual))


def test_fold_queries_match_event_spellings() -> None:
    """Independently expand fold sources through the TSV rename/alias edges."""
    for owner in fn.owners():
        events = [event for event in fn.EVENTS if event.owner == owner]
        expected: dict[str, str] = {}
        for fold in events:
            if fold.kind != "fold" or fold.guard:
                continue
            names = {fold.old}
            while True:
                expanded = names | {
                    spelling for event in events
                    if event.kind in {"rename", "alias", "accept"}
                    and (event.old in names or event.new in names)
                    for spelling in (event.old, event.new) if spelling
                }
                if expanded == names:
                    break
                names = expanded
            expected.update(dict.fromkeys(names, fold.new))
        blocks = {target.split(".", 1)[0] for target in expected.values()}
        for block in blocks:
            leaves = {name: target.split(".", 1)[1]
                      for name, target in expected.items()
                      if target.startswith(block + ".")}
            assert fn.folded_leaves(owner, block, own_only=True) == leaves
            recorded_flat_names = {spelling for event in events if event.kind != "fold"
                                   for spelling in (event.old, event.new) if spelling}
            roots = {name for name in leaves if name in recorded_flat_names and all(
                event.new != name for event in events
                if event.kind in {"rename", "accept", "alias"}
            )}
            # A root not renamed at 2026.5 may still be unchanged at the bridge epoch.
            expected_bridge = {leaf: name for name, leaf in leaves.items() if name in roots}
            assert fn.folded_bridge_columns(owner, block) == expected_bridge


def test_every_derived_view_matches_the_ledger() -> None:
    """Every reader view equals its derivation from ``field_names``."""
    _assert_spelling_and_fold_views()
    assert fn.spellings_of("StebbsPhysics", "parameters") == ("parameters",)
    assert set(
        fn.spellings_of("StebbsPhysics", "parameters", include_retired=True)
    ) == {"parameters", "parameter_source"}

    assert set(fn.spellings_of("ModelControl", "forcing.file")) == {
        "forcing.file", "forcing_file"
    }
    assert fn.spellings_of("UnknownOwner", "unknown") == ("unknown",)
    for canonical in ("snow_use", "soil_store_capacity", "parameters"):
        assert set(fn.spellings_of(None, canonical, include_retired=True)) == {
            spelling
            for owner in fn.owners()
            for spelling in fn.spellings_of(owner, canonical, include_retired=True)
        }

    # 1. Public physics aliases (ModelPhysics & StebbsPhysics)
    assert fn.public_aliases(
        "ModelPhysics", own_only=True
    ) == pf.PHYSICS_PUBLIC_KEY_ALIASES
    assert fn.public_aliases(
        "StebbsPhysics", own_only=True
    ) == pf.STEBBS_PUBLIC_KEY_ALIASES
    for public, internal in fn.public_aliases("ModelPhysics", own_only=True).items():
        assert structure_checks._PUBLIC_PHYSICS_DISPLAY_NAMES[internal] == public

    # 2. DataFrame column maps (all 10 owners + combined)
    per_owner_df = {
        "ModelPhysics": df_renames.MODELPHYSICS_DF_RENAMES,
        "SurfaceProperties": df_renames.SURFACEPROPERTIES_DF_RENAMES,
        "LAIParams": df_renames.LAIPARAMS_DF_RENAMES,
        "VegetatedSurfaceProperties": df_renames.VEGETATEDSURFACEPROPERTIES_DF_RENAMES,
        "EvetrProperties": df_renames.EVETRPROPERTIES_DF_RENAMES,
        "DectrProperties": df_renames.DECTRPROPERTIES_DF_RENAMES,
        "SnowParams": df_renames.SNOWPARAMS_DF_RENAMES,
        "CO2Params": df_renames.CO2PARAMS_DF_RENAMES,
    }
    for owner, table in per_owner_df.items():
        assert table == fn.bridge_renames(owner, own_only=True), owner

    for owner, table in (
        ("ArchetypeProperties", df_renames.ARCHETYPEPROPERTIES_DF_RENAMES),
        ("StebbsProperties", df_renames.STEBBSPROPERTIES_DF_RENAMES),
    ):
        expected_lower = {
            old.lower(): new.lower()
            for old, new in fn.bridge_renames(owner, own_only=True).items()
            if old.lower() != new.lower()
        }
        assert table == expected_lower, owner

    # 3. Site bridge legacy column maps
    assert {
        new: old
        for old, new in fn.bridge_renames(
            "ArchetypeProperties", own_only=True
        ).items()
    } == site_mod.ArchetypeProperties._ARCHETYPE_LEGACY_COL_NAMES
    assert {
        new: old
        for old, new in fn.bridge_renames("StebbsProperties", own_only=True).items()
    } == site_mod.StebbsProperties._STEBBS_LEGACY_COL_NAMES

    # 4. Config soil selector and soil-observation legacy key lists
    assert cfg_mod._LEGACY_SOIL_SELECTORS == (
        "soil_moisture_deficit",
        "smdmethod",
        "smd_method",
    )
    assert set(cfg_mod._LEGACY_SOIL_OBSERVATION_KEYS) == {
        "depth",
        "smcap",
        "obs_sm_depth",
        "obs_sm_smcap",
    }

    # 5. Profile alias groups (hourly & 10-minute)
    all_unguarded = fn.unguarded_renames(None)
    for section, canonical, names in prof_mod.TEN_MINUTE_PROFILE_ALIAS_GROUPS:
        expected_aliases = tuple(
            sorted(
                old
                for old, target in all_unguarded.items()
                if target == canonical and old != canonical
            )
        )
        assert names == (canonical, *expected_aliases), (section, canonical)

    # 6. Documentation extractors (doc_utils & generate_temporal_profiles_rst)
    expected_doc_legacy = {
        owner: latest
        for owner in fn.owners()
        if (latest := fn.latest_legacy_names(owner))
    }
    assert expected_doc_legacy == docs_mod._LEGACY_NAME_BY_MODEL

    spec = importlib.util.spec_from_file_location(
        "generate_temporal_profiles_rst",
        _DOCS_DIR / "generate_temporal_profiles_rst.py",
    )
    assert spec is not None and spec.loader is not None
    tp_mod = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = tp_mod
    try:
        spec.loader.exec_module(tp_mod)
    finally:
        sys.modules.pop(spec.name, None)
    assert all_unguarded == tp_mod._ALL_RENAMES

    # 7. Converter loader tables match ledger unguarded renames per class
    loader_tables = yu._loader_rename_tables()
    assert set(loader_tables) <= set(fn.owners())

    # 8. MCP knowledge lookup matches ledger bridge_renames(None) when installed
    if importlib.util.find_spec("suews_mcp.tools.knowledge") is not None:
        mcp_knowledge = importlib.import_module("suews_mcp.tools.knowledge")

        mcp_knowledge._field_renames.cache_clear()
        assert mcp_knowledge._field_renames() == fn.bridge_renames(None)


@pytest.mark.parametrize("source", ['RENAMES = dict(snowuse="snow_use")', 'd.update(snowuse="snow_use")'])
def test_r1_keyword_mapping_guard(source):
    pairs = {(left, right) for _, left, right in _extract_string_pairs(source, "control.py")}
    assert ("snowuse", "snow_use") in pairs


@pytest.mark.parametrize("source", ['dict(MaxHeatingPower=1)', 'd.update(maxheatingpower=1)'])
def test_r1_keyword_bridge_guard(source):
    assert _bridge_literal_hits(source)


@pytest.mark.parametrize("root_name", ["_SRC_SUPY", "_DOCS_DIR", "_MCP_SRC"])
@pytest.mark.parametrize("literal", ["MaxHeatingPower", "maxheatingpower"])
def test_r1_bridge_guard_visits_consumer_roots(monkeypatch, root_name, literal):
    """Inject a lookup into each real scan root without changing repository files."""
    root = globals()[root_name]
    probe = root / "r1_probe.py"
    exception_files = {_REPO_ROOT / path for path, _ in _bridge_exceptions()[0]}
    original_read = Path.read_text

    def rglob(path, pattern):
        # The unpatched guard scans all files. Keep each injected case to
        # its probe and the files containing the required exceptions.
        yield from (file for file in exception_files if file.is_relative_to(path))
        if path == root:
            yield probe

    def read_text(path, *args, **kwargs):
        if path == probe:
            return f"value = raw[{literal!r}]"
        return original_read(path, *args, **kwargs)

    monkeypatch.setattr(Path, "rglob", rglob)
    monkeypatch.setattr(Path, "read_text", read_text)
    with pytest.raises(AssertionError, match=f"r1_probe.py:1: '{literal}'"):
        test_df_state_methods_contain_no_legacy_bridge_column_literals()


@pytest.mark.parametrize("source", [
    'dict(roughness_sublayer=raw["rsl_method"])',
    'd.update(roughness_sublayer=raw["rsl_method"])',
    'dict(roughness_sublayer=raw.rsl_method)',
    'd.update(roughness_sublayer=raw.rsl_method)',
])
def test_r2_keyword_lookup_mapping_guard(source):
    pairs = {(left, right) for _, left, right in _extract_string_pairs(source, "control.py")}
    assert ("roughness_sublayer", "rsl_method") in pairs


@pytest.mark.parametrize("count", [0, 1, 2])
def test_r2_mapping_exception_counts(monkeypatch, count):
    """The real guard permits exactly one justified occurrence per exemption."""
    target = _SRC_SUPY / "data_model/validation/applicability.py"

    # The full scan is exercised independently. Only the two documented
    # exceptions contribute to this count, so parse just their source files.
    def exception_files(root, pattern):
        if root == _SRC_SUPY:
            yield target
            yield target.parent / "pipeline/structure_checks.py"

    monkeypatch.setattr(Path, "rglob", exception_files)
    original = _extract_string_pairs

    def extract(source, filename):
        hits = original(source, filename)
        if filename == target.relative_to(_REPO_ROOT).as_posix():
            hits = [(line, left, right) for line, left, right in hits
                    if (left, right) != ("stebbs", "enabled")]
            hits.extend([(1, "stebbs", "enabled")] * count)
        return hits

    monkeypatch.setattr(sys.modules[__name__], "_extract_string_pairs", extract)
    if count == 1:
        test_no_old_to_new_field_name_mapping_outside_ledger()
    else:
        with pytest.raises(AssertionError, match="Mapping exception counts"):
            test_no_old_to_new_field_name_mapping_outside_ledger()


def test_r5_internal_mass_bridge_column():
    frame = site_mod.ArchetypeProperties(area_internal_mass=237.5).to_df_state(1)
    assert ("area_internal_mass", "0") not in frame.columns
    assert frame.loc[1, ("internalmassarea", "0")] == pytest.approx(237.5, rel=0, abs=0)


def test_r5_internal_mass_legacy_round_trip():
    legacy = pd.DataFrame({("internalmassarea", "0"): [237.5]}, index=[1])
    restored = site_mod.ArchetypeProperties.from_df_state(legacy, 1)
    area = restored.area_internal_mass
    assert getattr(area, "value", area) == pytest.approx(237.5, rel=0, abs=0)
    assert restored.to_df_state(1).loc[1, ("internalmassarea", "0")] == pytest.approx(237.5, rel=0, abs=0)


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "key,preferred,older",
    [
        ("roughness_sublayer", "rsl_method", "diagmethod"),
        ("roughness_sublayer_level", "rsl_level", "localclimatemethod"),
        ("fraction_heat_capacity_roof_external", "roof_outer_heat_capacity_fraction", "Roofx1"),
        ("fraction_heat_capacity_wall_external", "wall_outer_heat_capacity_fraction", "Wallx1"),
        ("temperature_air_indoor_initial", "initial_indoor_temperature", "IndoorAirStartTemperature"),
        ("temperature_air_outdoor_initial", "initial_outdoor_temperature", "OutdoorAirStartTemperature"),
        ("fraction_heat_capacity_roof_external", "fraction_roof_heat_capacity_outer", "Roofx1"),
        ("fraction_heat_capacity_wall_external", "fraction_wall_heat_capacity_outer", "Wallx1"),
        ("temperature_air_annual_mean", "annual_mean_air_temperature", "DeepSoilTemperature"),
    ],
)
def test_r5_reader_priority(key, preferred, older, reverse):
    pairs = [(preferred, 2), (older, 1)]
    raw = dict(reversed(pairs) if reverse else pairs)
    if key == "roughness_sublayer":
        assert resolve_rsl_code(raw) == 2
    # Building aliases are outside the physics readers' namespace.
    expected = 2 if key.startswith("roughness_sublayer") else None
    assert (
        pf.read_physics_key(raw, key),
        PhysicsView(raw).read(key),
        get_value_safe(raw, key),
    ) == (expected, expected, 2)


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize(
    "preferred,other",
    list(combinations(("soil_moisture_deficit", "smdmethod", "smd_method"), 2)),
)
def test_r5_soil_context_priority(preferred, other, reverse):
    pairs = [(preferred, 1), (other, 0)]
    physics = dict(reversed(pairs) if reverse else pairs)
    context = cfg_mod.SUEWSConfig._resolve_scheme_context_kwargs({"model": {"physics": physics}})
    assert context["soil_observed"] is True


@pytest.mark.parametrize("literal", ["chanohm", "cpanohm", "kkanohm"])
def test_r5_anohm_bridge_guard(literal):
    assert _bridge_literal_hits(f"columns = [{literal!r}]") == [(1, literal)]


def test_r5_subscript_attribute_guard():
    source = 'dest["roughness_sublayer"] = source.rsl_method'
    assert (1, "roughness_sublayer", "rsl_method") in _extract_string_pairs(source, "control.py")


@pytest.mark.parametrize("keys", [("rslmethod", "diagmethod"), ("diagmethod", "rslmethod")])
def test_r6_default_raw_reader_prefers_bridge_spelling(keys):
    values = {"rslmethod": 2, "diagmethod": 1}
    data = {key: values[key] for key in keys}
    assert pf.read_renamed_key(data, "roughness_sublayer") == 2


def test_r6_guard_detects_annotated_column_assignment():
    source = 'dest["roughness_sublayer"]: int = source.rsl_method'
    assert (1, "roughness_sublayer", "rsl_method") in _extract_string_pairs(source, "control.py")


def test_r6_guard_detects_direct_same_name_fold():
    source = 'nested["setpoint"] = raw.pop("setpoint")'
    assert (1, "setpoint", "stebbs.setpoint") in _extract_string_pairs(source, "control.py")


_SAMPLE_CONFIG = files("supy") / "sample_data" / "sample_config.yml"
_SAMPLE_CACHE = yaml.safe_load(_SAMPLE_CONFIG.read_text(encoding="utf-8"))
_RELEASE_2026_4 = _REPO_ROOT / "test" / "fixtures" / "release_configs" / "2026.4.3.yml"

# ---------------------------------------------------------------------------
# Guard 3: Each public route applies the ledger views once
# ---------------------------------------------------------------------------


class _CallLog(Counter):
    def __init__(self):
        super().__init__()
        self.events = []
        self.order = []
        self.handler_depth = 0
        self.fallback_depths = []


@contextmanager
def _profile_calls(
    *targets: object,
) -> Generator[_CallLog]:
    """Profile only the selected Python functions, without replacing them."""
    monitor = sys.monitoring
    start, finish = monitor.events.PY_START, monitor.events.PY_RETURN
    targets_by_code = {target.__code__: target for target in targets}
    counts = _CallLog()

    def on_call(code, _offset):
        target = targets_by_code[code]
        counts.events.append(target)
        counts[target] += 1
        if target is yu.apply_migration_handler:
            counts.handler_depth += 1
            counts.order.append(target)
        elif target is readiness._resolve_config_model_from_raw:
            counts.fallback_depths.append(counts.handler_depth)

    def on_return(code, _offset, _result):
        target = targets_by_code[code]
        if target is yu.apply_migration_handler:
            counts.handler_depth -= 1
        else:
            counts.order.append(target)

    tool = next(index for index in range(6) if monitor.get_tool(index) is None)
    monitor.use_tool_id(tool, "entry order")
    try:
        monitor.register_callback(tool, start, on_call)
        monitor.register_callback(tool, finish, on_return)
        for code in targets_by_code:
            monitor.set_local_events(tool, code, start | finish)
        yield counts
    finally:
        for code in targets_by_code:
            monitor.set_local_events(tool, code, 0)
        monitor.register_callback(tool, start, None)
        monitor.register_callback(tool, finish, None)
        monitor.free_tool_id(tool)


def test_pr2a_converter_applies_ledger_views_once(tmp_path: Path) -> None:
    """File conversion scans the ledger once before its migration chain."""
    path = tmp_path / "older.yml"
    path.write_text(_RELEASE_2026_4.read_text(encoding="utf-8"), encoding="utf-8")
    with _profile_calls(*_ENTRY_CALLS, yu._run_migration) as calls:
        yu.upgrade_yaml(path, tmp_path / "converted.yml", from_ver="2026.4.3")
    _assert_entry_order(calls, migrate=True)
    assert calls[yu._run_migration] == 1
    assert calls.events.index(fn.find_spelling_clashes) < calls.events.index(yu._run_migration)


@pytest.mark.parametrize(
    "route",
    [
        "yaml",
        "dict",
        "converter",
        "memory",
        "mapping",
        "published",
        "cli",
        "dryrun",
        "helper",
    ],
)
@pytest.mark.parametrize("label", ["2026.6.dev24", CURRENT_SCHEMA_VERSION])
def test_pr2a_public_routes_apply_ledger_views_once(tmp_path, route, label):
    """Every accepting loader and validator scans once, before any conversion."""
    cfg = _model_sample()
    cfg["schema_version"] = label
    if label != CURRENT_SCHEMA_VERSION:
        cfg["model"]["physics"]["netradiationmethod"] = cfg["model"]["physics"].pop(
            "net_radiation"
        )
    path = tmp_path / "input.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    targets = (
        *_ENTRY_CALLS,
        yu._migrate_2026_6_dev24_to_2026_6_dev25,
    )
    with _profile_calls(*targets) as calls:
        if route == "yaml":
            cfg_mod.SUEWSConfig.from_yaml(str(path))
        elif route == "dict":
            cfg_mod.SUEWSConfig.from_dict(cfg)
        elif route == "converter":
            yu.to_current_schema(cfg)
        elif route in {"memory", "mapping", "published"}:
            assert validate_config(
                cfg if route == "mapping" else path, write_outputs=route == "published"
            ).is_valid
        elif route in {"cli", "dryrun"}:
            result = CliRunner().invoke(
                validate_cli,
                [
                    "--forcing",
                    "off",
                    "--format",
                    "json",
                    "--stop-on-error",
                    *(["--dry-run"] if route == "dryrun" else []),
                    str(path),
                ],
            )
            assert result.exit_code == 0, result.output
        else:
            assert validate_single_file(path, {})[0]
    _assert_entry_order(
        calls, migrate=label != CURRENT_SCHEMA_VERSION,
        scan_in_converter=route in {"yaml", "dict", "converter"},
    )
    if label != CURRENT_SCHEMA_VERSION:
        migrate = yu._migrate_2026_6_dev24_to_2026_6_dev25
        assert calls.events.index(fn.find_spelling_clashes) < calls.events.index(migrate)
    assert calls[yu._migrate_2026_6_dev24_to_2026_6_dev25] == (
        label != CURRENT_SCHEMA_VERSION
    )


def _load_sample() -> dict:
    return deepcopy(_SAMPLE_CACHE)


def _model_sample():
    """Keep the sample physics and site values without citations or unused schedules."""

    def without_refs(node):
        if isinstance(node, dict):
            return {k: without_refs(v) for k, v in node.items() if k != "ref"}
        if isinstance(node, list):
            return [without_refs(v) for v in node]
        return node

    cfg = _load_sample()
    props = cfg["sites"][0]["properties"]
    for key in ("stebbs", "building_archetype", "irrigation", "lumps", "spartacus"):
        props.pop(key, None)
    return without_refs(cfg)


@pytest.mark.parametrize("selector", [None, "A", "B", "C", "AB", "AC", "BC"])
def test_published_updated_yaml_writes_current_spelling_after_older_schema_conversion(
    tmp_path: Path,
    selector: str | None,
) -> None:
    """An older-labelled file is converted once at entry; the published YAML keeps the current spelling."""
    case_dir = tmp_path / "case_older"
    case_dir.mkdir()
    older_doc = _model_sample()
    older_doc["schema_version"] = "2026.6.dev24"
    older_doc["model"]["physics"]["netradiationmethod"] = older_doc["model"][
        "physics"
    ].pop("net_radiation")
    older_path = case_dir / "older_dev24.yml"
    older_path.write_text(yaml.safe_dump(older_doc, sort_keys=False), encoding="utf-8")

    if selector is None:
        result = CliRunner().invoke(
            validate_cli,
            ["--forcing", "off", "--format", "json", str(older_path)],
        )
        assert result.exit_code == 0, result.output
    else:
        with pytest.warns(DeprecationWarning):
            report = validate_config(older_path, pipeline=selector, write_outputs=True)
        assert report.is_valid

    updated_path = older_path.with_name(f"updated_{older_path.name}")
    assert updated_path.exists(), list(case_dir.iterdir())
    published_doc = yaml.safe_load(updated_path.read_text(encoding="utf-8"))
    assert published_doc["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "net_radiation" in published_doc["model"]["physics"]
    assert "netradiationmethod" not in published_doc["model"]["physics"]


def test_non_abc_pipelines_report_ledger_ranked_clashes(tmp_path: Path) -> None:
    """Non-ABC publication reports clashes and retains both written spellings."""
    base = _model_sample()
    base["model"]["physics"]["netradiationmethod"] = 3
    base["model"]["physics"]["net_radiation"] = 3

    # Library in-memory pipeline="A" and pipeline="B"
    mem_path = tmp_path / "clash_mem.yml"
    mem_path.write_text(yaml.safe_dump(base, sort_keys=False), encoding="utf-8")
    with pytest.warns(DeprecationWarning):
        rep_a = validate_config(mem_path, pipeline="A")
    assert any(
        i.code == "spelling_clash" and i.legacy_code == "A.PIPELINE.SPELLING_CLASH"
        for i in rep_a.errors
    )

    with pytest.warns(DeprecationWarning):
        rep_b = validate_config(mem_path, pipeline="B")
    assert any(
        i.code == "spelling_clash" and i.legacy_code == "B.PIPELINE.SPELLING_CLASH"
        for i in rep_b.errors
    )

    # CLI published -p A reports spelling_clash (legacy A.PIPELINE.SPELLING_CLASH) and preserves both keys
    dir_a = tmp_path / "cli_a"
    dir_a.mkdir()
    path_a = dir_a / "clash_a.yml"
    path_a.write_text(yaml.safe_dump(base, sort_keys=False), encoding="utf-8")
    res_a = CliRunner().invoke(
        validate_cli,
        ["-p", "A", "--forcing", "off", "--format", "json", str(path_a)],
    )
    assert res_a.exit_code != 0, res_a.output
    report_a_json = json.loads(
        path_a.with_name(f"report_{path_a.stem}.json").read_text(encoding="utf-8")
    )
    codes_a = {
        issue.get("code")
        for phase in report_a_json.get("phases", [])
        for issue in phase.get("issues", [])
    }
    assert "spelling_clash" in codes_a, codes_a
    updated_a = yaml.safe_load(
        path_a.with_name(f"updatedA_{path_a.name}").read_text(encoding="utf-8")
    )
    assert "netradiationmethod" in updated_a["model"]["physics"]
    assert "net_radiation" in updated_a["model"]["physics"]


@pytest.mark.medium
def test_clash_suppresses_science_fixes(tmp_path: Path) -> None:
    """Science-fix publication retains raw values when a spelling clash exists."""
    base = _load_sample()
    base["model"]["physics"].update(netradiationmethod=3, net_radiation=3)
    # CLI published -p B --science-fixes apply reports B.PIPELINE.SPELLING_CLASH
    # and suppresses science-fix application on a clashing file.
    dir_b = tmp_path / "cli_b"
    dir_b.mkdir()
    path_b = dir_b / "clash_b.yml"
    cfg_b = deepcopy(base)
    # Introduce a Phase B auto-fixable issue (sfr sum != 1) alongside the clash.
    cfg_b["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = 0.99
    path_b.write_text(yaml.safe_dump(cfg_b, sort_keys=False), encoding="utf-8")
    res_b = CliRunner().invoke(
        validate_cli,
        [
            "-p",
            "B",
            "--science-fixes",
            "apply",
            "--format",
            "json",
            str(path_b),
        ],
    )
    assert res_b.exit_code != 0, res_b.output
    report_b_json = json.loads(
        path_b.with_name(f"report_{path_b.stem}.json").read_text(encoding="utf-8")
    )
    codes_b = {
        issue.get("code")
        for phase in report_b_json.get("phases", [])
        for issue in phase.get("issues", [])
    }
    assert "spelling_clash" in codes_b, codes_b
    applied_fixes_b = [
        issue
        for phase in report_b_json.get("phases", [])
        for issue in phase.get("issues", [])
        if issue.get("fix_applied") is True
    ]
    assert applied_fixes_b == [], applied_fixes_b

    updated_b = yaml.safe_load(
        path_b.with_name(f"updatedB_{path_b.name}").read_text(encoding="utf-8")
    )
    assert {"netradiationmethod", "net_radiation"} <= updated_b["model"][
        "physics"
    ].keys()
    mem_path = tmp_path / "memory.yml"
    mem_path.write_text(yaml.safe_dump(base), encoding="utf-8")
    for selector in ("B", "C", "BC"):
        with pytest.warns(DeprecationWarning):
            report = validate_config(mem_path, pipeline=selector, write_outputs=True)
        assert any(
            i.code == "spelling_clash"
            and i.legacy_code == f"{selector[0]}.PIPELINE.SPELLING_CLASH"
            for i in report.errors
        )
        published = yaml.safe_load(
            mem_path.with_name(f"updated_{mem_path.name}").read_text(encoding="utf-8")
        )
        assert {"netradiationmethod", "net_radiation"} <= published["model"][
            "physics"
        ].keys()


_ENTRY_CALLS = (
    engine.find_spelling_clashes,
    fn.find_spelling_clashes,
    yu.to_current_schema,
    yu.apply_migration_handler,
)


def _assert_entry_order(calls, *, migrate, scan_in_converter=False):
    for scan in (engine.find_spelling_clashes, fn.find_spelling_clashes):
        assert calls[scan] == 1
        if migrate:
            assert calls[yu.apply_migration_handler] > 0
            assert calls.order.index(scan) < calls.order.index(yu.apply_migration_handler)
        else:
            assert calls[yu.apply_migration_handler] == 0
    assert calls[yu.to_current_schema] <= 1
    if migrate and calls[yu.to_current_schema]:
        converter = calls.events.index(yu.to_current_schema)
        scan = calls.events.index(engine.find_spelling_clashes)
        assert (converter < scan) == scan_in_converter


@pytest.fixture
def ranked_models(monkeypatch):
    """Capture the actual pre-migration winners before any handler can edit them."""
    ranked = []
    original = engine._ranked_copy

    def record(data, clashes):
        result = original(data, clashes)
        ranked.append(deepcopy(result.document["model"]))
        return result

    monkeypatch.setattr(engine, "_ranked_copy", record)
    return ranked


# Each route sees every selector, every label and all four mode/snow pairs.
@pytest.mark.parametrize("loser", ["model.physics.snow_use"])
@pytest.mark.parametrize(
    "selector,keep_going,snow,label,route,mode",
    [
        ("A", False, 1, CURRENT_SCHEMA_VERSION, "memory", "public"),
        ("B", True, 0, "2026.6.5", "memory", "dev"),
        ("C", False, 0, "2026.6.dev24", "memory", "public"),
        ("AB", True, 1, "2026.6.dev24", "memory", "dev"),
        ("AC", False, 1, "2026.6.5", "memory", "dev"),
        ("BC", True, 1, CURRENT_SCHEMA_VERSION, "memory", "public"),
        ("ABC", True, 0, "2026.6.5", "memory", "public"),
        ("A", True, 0, "2026.6.dev24", "mapping", "dev"),
        ("B", False, 1, CURRENT_SCHEMA_VERSION, "mapping", "public"),
        ("C", True, 1, "2026.6.5", "mapping", "dev"),
        ("AB", True, 1, "2026.6.5", "mapping", "public"),
        ("AC", True, 0, CURRENT_SCHEMA_VERSION, "mapping", "public"),
        ("BC", False, 0, "2026.6.dev24", "mapping", "dev"),
        ("ABC", True, 1, "2026.6.dev24", "mapping", "dev"),
        ("A", False, 0, "2026.6.5", "staged", "public"),
        ("B", True, 1, "2026.6.dev24", "staged", "dev"),
        ("C", False, 1, CURRENT_SCHEMA_VERSION, "staged", "dev"),
        ("AB", False, 0, CURRENT_SCHEMA_VERSION, "staged", "public"),
        ("AC", True, 1, "2026.6.dev24", "staged", "public"),
        ("BC", True, 0, "2026.6.5", "staged", "dev"),
        ("ABC", False, 1, CURRENT_SCHEMA_VERSION, "staged", "public"),
        ("A", True, 1, "2026.6.5", "cli", "dev"),
        ("B", False, 0, "2026.6.dev24", "cli", "public"),
        ("C", True, 0, CURRENT_SCHEMA_VERSION, "cli", "public"),
        ("AB", False, 0, "2026.6.5", "cli", "dev"),
        ("AC", False, 0, CURRENT_SCHEMA_VERSION, "cli", "dev"),
        ("BC", True, 1, "2026.6.dev24", "cli", "dev"),
        ("ABC", True, 1, "2026.6.5", "cli", "public"),
    ],
)
def test_policy_clashes_rank_raw_spellings_once(
    tmp_path, selector, keep_going, snow, label, route, mode, loser, ranked_models
):
    """All selectors judge policy on the public winner and retain clash evidence."""
    cfg = _model_sample()
    cfg["schema_version"] = label
    cfg["model"]["physics"].update(snow=snow, snow_use=1 - snow)
    path = tmp_path / "policy.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    with _profile_calls(*_ENTRY_CALLS) as calls:
        if route == "cli":
            result = CliRunner().invoke(
                validate_cli,
                [
                    "--pipeline",
                    selector,
                    "--mode",
                    mode,
                    "--forcing",
                    "off",
                    "--format",
                    "json",
                    "--continue-on-error" if keep_going else "--stop-on-error",
                    str(path),
                ],
            )
            assert result.exit_code == 1, result.output
            payload = json.loads(result.stdout)
            text = json.dumps(payload)
            assert [(e["code"], e["yaml_path"]) for e in payload["errors"]
                    if e["code"] == "spelling_clash"] == [
                ("spelling_clash", loser)
            ]
            restricted = (
                "RESTRICTED_FEATURE" in text
                or "experimental_features_restricted" in text
            )
            assert restricted == (bool(snow) and mode == "public"), text
            if mode == "dev":
                assert ("MODE.DEV.EXPERIMENTAL_FEATURE" in text) == bool(snow), text
        else:
            with pytest.warns(DeprecationWarning):
                report = validate_config(
                    cfg if route == "mapping" else path,
                    pipeline=selector,
                    mode=mode,
                    forcing="off",
                    continue_on_error=keep_going,
                    write_outputs=route == "staged",
                )
            issues = [i for phase in report.phases for i in phase.issues]
            assert [(i.code, i.yaml_path) for i in issues if i.code == "spelling_clash"] == [
                ("spelling_clash", loser)
            ]
            assert any(i.raw_code == "MODE.PUBLIC.RESTRICTED_FEATURE" for i in issues) == (
                bool(snow) and mode == "public"
            )
            if mode == "dev":
                assert any(
                    i.raw_code == "MODE.DEV.EXPERIMENTAL_FEATURE" for i in issues
                ) == bool(snow)
            assert not any("SCHEMA_VERSION" in i.raw_code for i in issues)
            assert "".join(p.phase for p in report.phases) == (
                selector if keep_going else selector[0]
            )
    _assert_entry_order(calls, migrate=label != CURRENT_SCHEMA_VERSION)
    [checked] = ranked_models
    assert checked["physics"]["snow"] == snow
    assert "snow_use" not in checked["physics"]


@pytest.mark.parametrize(
    "selector,label,kind,route",
    [
        ("A", "2026.6.5", "forcing", "publication"),
        ("A", "2026.6.dev24", "emissions", "pipeline"),
        ("B", "2026.6.5", "emissions", "publication"),
        ("B", "2026.6.dev24", "forcing", "pipeline"),
        ("C", "2026.6.5", "forcing", "pipeline"),
        ("C", "2026.6.dev24", "emissions", "publication"),
        ("AB", "2026.6.5", "emissions", "pipeline"),
        ("AB", "2026.6.dev24", "forcing", "publication"),
        ("AC", "2026.6.5", "forcing", "publication"),
        ("AC", "2026.6.dev24", "emissions", "pipeline"),
        ("BC", "2026.6.5", "emissions", "publication"),
        ("BC", "2026.6.dev24", "forcing", "pipeline"),
        ("ABC", "2026.6.5", "forcing", "pipeline"),
        ("ABC", "2026.6.dev24", "emissions", "publication"),
    ],
)
def test_old_schema_clashes_survive_conversion(
    tmp_path, selector, label, kind, route, ranked_models
):
    """Conversion reports a clash once even for folded keys."""
    from supy.data_model.validation.pipeline.orchestrator import run_pipeline  # ruff: ignore[import-outside-top-level]

    cfg = _model_sample()
    cfg["schema_version"] = label
    if kind == "forcing":
        cfg["model"]["control"].update(
            forcing_file="loser.txt", forcing={"file": "winner.txt"}
        )
    else:
        cfg["model"]["physics"].update(emissions=0, emissions_method=1)
    path = tmp_path / "older.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    with _profile_calls(*_ENTRY_CALLS) as calls:
        if route == "publication":
            report, document = engine.ValidationEngine()._validate_in_memory(
                path,
                pipeline_norm=selector,
                mode_norm="public",
                forcing_norm="off",
                fixes_norm="suggest",
                continue_on_error=True,
                want_document=True,
            )
            assert document is not None
        else:
            report = run_pipeline(
                str(path), pipeline=selector, forcing="off", continue_on_error=True
            )
            updated = list(tmp_path.glob("updated*.yml"))
            assert len(updated) == 1
    _assert_entry_order(calls, migrate=True)
    issues = [i for phase in report.phases for i in phase.issues]
    expected = "control.forcing_file" if kind == "forcing" else "physics.emissions_method"
    assert [i.yaml_path for i in issues if i.code == "spelling_clash"] == [
        f"model.{expected}"
    ]
    text = document.text if route == "publication" else updated[0].read_text(encoding="utf-8")
    [checked] = ranked_models
    for model in (checked, yaml.safe_load(text)["model"]):
        if kind == "forcing":
            assert model["control"]["forcing"]["file"] == "winner.txt"
            assert "forcing_file" not in model["control"]
        else:
            assert model["physics"]["emissions"] == 0
            assert "emissions_method" not in model["physics"]
    assert not any(
        i.code == "schema_version" or "SCHEMA_VERSION" in i.raw_code for i in issues
    )


@pytest.mark.parametrize(
    "selector,case,loser,winner,expected",
    [
        ("A", "legacy_pair", "physics.netradiationmethod", "physics.net_radiation_method", 3),
        ("BC", "legacy_pair", "physics.netradiationmethod", "physics.net_radiation_method", 3),
        ("B", "renamed_parent", "control.output_file.path", "control.output_file.dir", "new"),
        ("AC", "renamed_parent", "control.output_file.path", "control.output_file.dir", "new"),
        ("C", "parent_pair", "control.output_file", "control.output", {"dir": "new"}),
        ("AB", "parent_pair", "control.output_file", "control.output", {"dir": "new"}),
        ("A", "stebbs_old", "physics.capacitance", "physics.stebbs.capacitance", 1),
        ("B", "stebbs_old", "physics.capacitance", "physics.stebbs.capacitance", 1),
        ("ABC", "stebbs_old", "physics.capacitance", "physics.stebbs.capacitance", 1),
        ("C", "stebbs_current", "physics.capacitance", "physics.stebbs.capacitance", 1),
        ("BC", "stebbs_current", "physics.capacitance", "physics.stebbs.capacitance", 1),
        ("ABC", "stebbs_current", "physics.capacitance", "physics.stebbs.capacitance", 1),
    ],
)
def test_entry_clash_regressions(
    tmp_path, selector, case, loser, winner, expected, ranked_models
):
    cfg = _model_sample()
    cfg["schema_version"] = (
        CURRENT_SCHEMA_VERSION if case == "stebbs_current" else "2026.6.dev24"
    )
    physics = cfg["model"]["physics"]
    control = cfg["model"]["control"]
    if case == "legacy_pair":
        physics.pop("net_radiation")
        physics.update(netradiationmethod=2, net_radiation_method=3)
    elif case == "renamed_parent":
        control.pop("output", None)
        control["output_file"] = {"path": "old", "dir": "new"}
    elif case == "parent_pair":
        control.update(output_file={"path": "old"}, output={"dir": "new"})
    else:
        physics["capacitance"] = 0
        physics["stebbs"]["capacitance"] = 1
    path = tmp_path / "clash.yml"
    path.write_text(yaml.safe_dump(cfg), encoding="utf-8")
    result = CliRunner().invoke(
        validate_cli,
        ["--pipeline", selector, "--forcing", "off", "--format", "json", str(path)],
    )
    assert result.exit_code == 1, result.output
    payload = json.loads(result.stdout)
    codes = [e["code"] for e in payload["errors"]]
    assert codes.count("spelling_clash") == 1
    assert [e["yaml_path"] for e in payload["errors"] if e["code"] == "spelling_clash"] == [
        f"model.{loser}"
    ]
    [checked] = ranked_models
    retained = checked
    for key in winner.split("."):
        retained = retained[key]
    assert retained == expected
    parent = checked
    *parts, lost_key = loser.split(".")
    for key in parts:
        parent = parent[key]
    assert lost_key not in parent
    if case != "stebbs_current":
        issues = payload["data"]["validation_report"]["phases"][0]["issues"]
        warnings = [i["code"] for i in issues if i["severity"] == "WARNING"]
        assert warnings.count("schema_converted") == 1
    assert "schema_version" not in codes


@pytest.mark.parametrize("route", ["yaml", "dict", "converter"])
@pytest.mark.parametrize("label", ["2026.6.dev24", CURRENT_SCHEMA_VERSION, None])
def test_loader_entry_clash_rejection_once(tmp_path, route, label):
    cfg = _model_sample()
    if label is None:
        cfg.pop("schema_version")
    else:
        cfg["schema_version"] = label
    cfg["model"]["control"].update(forcing_file="old.txt", forcing={"file": "new.txt"})
    path = tmp_path / "clash.yml"
    path.write_text(yaml.safe_dump(cfg), encoding="utf-8")
    with (
        _profile_calls(*_ENTRY_CALLS) as calls,
        pytest.raises((ValueError, yu.YamlUpgradeError), match="forcing_file"),
    ):
        if route == "yaml":
            cfg_mod.SUEWSConfig.from_yaml(str(path))
        elif route == "dict":
            cfg_mod.SUEWSConfig.from_dict(cfg)
        else:
            yu.to_current_schema(cfg)
    _assert_entry_order(calls, migrate=False)


def _clash_path(tmp_path, cfg):
    path = tmp_path / "clash.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


@pytest.mark.parametrize("case", ["flat", "nested", "ohm", "snow"])
def test_competing_spellings(tmp_path, case):
    cfg = _load_sample()
    cfg["schema_version"] = "2026.6.5"
    physics = cfg["model"]["physics"]
    block = physics
    if case == "flat":
        physics["stebbs"].pop("capacitance", None)
        written = {"rcmethod": 0, "outer_cap_fraction": 1}
    elif case == "nested":
        block = physics["stebbs"]
        written = {"outer_cap_fraction": 0, "capacitance": 1}
    elif case == "ohm":
        written = {"storage_heat": {"scheme": 1, "ohm_inc_qf": 1}, "ohm_inc_qf": 0}
    else:
        written = {"snow": 0, "snow_use": 1, "snowuse": 1}
    block.update(written)
    path = _clash_path(tmp_path, cfg)
    report, _ = engine.validate_for_publication(path, forcing="off")
    clashes = [i for i in report.errors if i.code == "spelling_clash"]
    assert len(clashes) == 1
    assert not any(i.code == "schema_version" for i in report.errors)
    for name in written:
        assert name in clashes[0].message


@pytest.mark.parametrize("staged", [False, True])
@pytest.mark.parametrize("label", [CURRENT_SCHEMA_VERSION, "2026.6.dev24"])
@pytest.mark.parametrize("mismatch", [True, False])
def test_pr2a_r5_rejected_checkpoint(tmp_path, staged, label, monkeypatch, mismatch):
    snapshots = []
    resolve = readiness._resolve_config_model_from_raw

    def record(raw_data, **kwargs):
        snapshots.append(deepcopy(raw_data))
        return resolve(raw_data, **kwargs)

    monkeypatch.setattr(readiness, "_resolve_config_model_from_raw", record)
    cfg = _model_sample()
    cfg["schema_version"] = label
    cfg["model"]["control"]["tstep"] = "invalid"
    cfg["model"]["physics"].update(snow=0, snow_use=1)
    path = _clash_path(tmp_path, cfg)
    checkpoint = SUEWSCheckpoint(
        checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={(999 if mismatch else 1): json.dumps({"state": {"members": {}}})},
    )
    checkpoint.validate_for_continuation()
    with _profile_calls(
        *_ENTRY_CALLS,
        readiness._resolve_config_model_from_raw,
    ) as calls:
        if staged:
            result = orchestrator.run_pipeline(
                str(path), pipeline="ABC", forcing="off", checkpoint=checkpoint,
                continue_on_error=True,
            )
        else:
            result = validate_config(path, forcing="off", checkpoint=checkpoint)
    [snapshot] = snapshots
    assert snapshot["schema_version"] == CURRENT_SCHEMA_VERSION
    assert snapshot["model"]["control"]["tstep"] == "invalid"
    physics = snapshot["model"]["physics"]
    assert physics["snow"] == 0
    assert {"snow_use", "snowuse"}.isdisjoint(physics)
    assert any(
        issue.raw_code == "C.RUNTIME.RESTART_GRID_MISMATCH"
        for phase in result.phases for issue in phase.issues
    ) is mismatch
    assert calls[readiness._resolve_config_model_from_raw] == 1
    _assert_entry_order(calls, migrate=label != CURRENT_SCHEMA_VERSION)
    assert calls.fallback_depths == [0]
    fallback = calls.events.index(readiness._resolve_config_model_from_raw)
    assert all(calls.events.index(scan) < fallback for scan in _ENTRY_CALLS[:2])
    if label != CURRENT_SCHEMA_VERSION:
        assert max(i for i, event in enumerate(calls.events) if event is yu.apply_migration_handler) < fallback
    issues = [i for phase in result.phases for i in phase.issues]
    assert any(i.code == "spelling_clash" for i in issues)


def test_malformed_cli(tmp_path):
    path = _clash_path(tmp_path, {"schema_version": "2026.6.dev8", "model": None})
    result = CliRunner().invoke(validate_cli, ["--format", "json", str(path)])
    assert result.exit_code == 1
    payload = json.loads(result.stdout)
    assert payload["status"] == "error"
    assert payload["errors"][0]["code"] == "schema_version"
    assert payload["errors"][0]["legacy_code"] == "A.PIPELINE.SCHEMA_VERSION"
    assert "model must be a mapping" in payload["errors"][0]["message"]


@pytest.mark.parametrize("route", ["engine", "ABC", "C", "library-ABC", "library-C"])
def test_unreadable_label(tmp_path, route):
    cfg = _load_sample()
    cfg["schema_version"] = "unreadable"
    cfg["model"]["physics"].update(snow=0, snow_use=1)
    path = _clash_path(tmp_path, cfg)
    if route == "engine":
        report, document = engine.validate_for_publication(path)
        codes = [i.code for i in report.errors]
    elif route.startswith("library-"):
        selector = route.split("-")[1]
        with pytest.warns(DeprecationWarning):
            report = validate_config(path, pipeline=selector, write_outputs=True)
        codes = [i.code for i in report.errors]
    else:
        result = CliRunner().invoke(
            validate_cli, ["-p", route, "--format", "json", str(path)]
        )
        assert result.exit_code == 1
        codes = [e["code"] for e in json.loads(result.stdout)["errors"]]
    assert sorted(codes) == ["schema_version", "spelling_clash"]

    if route == "engine":
        assert document is not None
        text = document.text
    else:
        [updated] = tmp_path.glob("updated*.yml")
        text = updated.read_text(encoding="utf-8")
    assert text == path.read_text(encoding="utf-8")
    assert yaml.safe_load(text)["model"]["physics"] == cfg["model"]["physics"]


def test_processor_gate(tmp_path, monkeypatch, capsys):
    cfg = _load_sample()
    cfg["model"]["physics"].update(snow=1, snowuse=0)
    path = _clash_path(tmp_path, cfg)
    monkeypatch.setattr(sys, "argv", ["processor", str(path), "-p", "C"])
    with _profile_calls(engine.find_spelling_clashes, engine.check_public_mode_restrictions) as calls:
        assert orchestrator.main() == 1
    assert calls[engine.find_spelling_clashes] == 1
    assert calls[engine.check_public_mode_restrictions] == 1
    assert calls.events[0] is engine.find_spelling_clashes
    output = capsys.readouterr().out
    assert output.count("spelling_clash") == 1
    assert "Set snow_use" not in output


def test_clash_snapshot(tmp_path, monkeypatch):
    cfg = _load_sample()
    cfg["model"]["physics"].update(snow=0, snow_use=1)
    path = _clash_path(tmp_path, cfg)
    original = Path.read_text
    reads = []

    def read_text(self, *args, **kwargs):
        if self == path:
            reads.append(self)
        return original(self, *args, **kwargs)

    monkeypatch.setattr(Path, "read_text", read_text)
    orchestrator.run_pipeline(str(path), pipeline="C", forcing="off")
    assert reads == [path]
    assert yaml.safe_load(next(tmp_path.glob("updated*.yml")).read_text(encoding="utf-8")) == cfg


@pytest.mark.parametrize("route", ["yaml", "dict", "converter"])
def test_mixed_ohm_rejected_before_migration(tmp_path, route):
    cfg = _load_sample()
    cfg["schema_version"] = "2026.5"
    cfg["model"]["physics"]["storage_heat"]["ohm_inc_qf"] = 1
    path = _clash_path(tmp_path, cfg)
    with (
        _profile_calls(*_ENTRY_CALLS) as calls,
        pytest.raises((ValueError, yu.YamlUpgradeError)) as caught,
    ):
        if route == "yaml":
            cfg_mod.SUEWSConfig.from_yaml(str(path))
        elif route == "dict":
            cfg_mod.SUEWSConfig.from_dict(cfg)
        else:
            yu.to_current_schema(cfg)
    _assert_entry_order(calls, migrate=False)
    assert "storage_heat.ohm.include_qf" in str(caught.value)
    assert "storage_heat.ohm_inc_qf" in str(caught.value)


def test_retired_stebbs_aliases(tmp_path):
    cfg = _load_sample()
    cfg["schema_version"] = "2026.6.dev27"
    block = cfg["model"]["physics"]["stebbs"]
    block.update(parameters=1, parameter_source=2)
    path = _clash_path(tmp_path, cfg)
    with _profile_calls(*_ENTRY_CALLS) as calls:
        report, _ = engine.validate_for_publication(path, forcing="off")
    _assert_entry_order(calls, migrate=True)
    [issue] = [i for i in report.errors if i.code == "spelling_clash"]
    assert issue.yaml_path == "model.physics.stebbs.parameters"
    assert "parameter_source" in issue.message
    assert not any(i.code == "schema_version" for i in report.errors)


@pytest.mark.parametrize("library", [True, False])
@pytest.mark.parametrize("selector", ["C", "AC"])
def test_pr2a_staged_snapshot(tmp_path, monkeypatch, library, selector):
    cfg = _model_sample()
    if selector == "AC":
        del cfg["model"]["physics"]["net_radiation"]
    path = _clash_path(tmp_path, cfg)
    reads = []

    def observe(reader):
        def tracked(file, *args, **kwargs):
            if isinstance(file, (str, Path)) and Path(file) == path:
                reads.append(reader.__name__)
            return reader(file, *args, **kwargs)

        return tracked

    monkeypatch.setattr(builtins, "open", observe(builtins.open))
    monkeypatch.setattr(Path, "read_text", observe(Path.read_text))
    options = {"pipeline": selector, "forcing": "off", "continue_on_error": True}
    if library:
        with pytest.warns(DeprecationWarning):
            report = validate_config(path, write_outputs=True, **options)
    else:
        report = orchestrator.run_pipeline(str(path), **options)
    assert "".join(p.phase for p in report.phases) == selector
    if selector == "AC":
        assert report.phases[0].has_errors
    assert len(reads) == 1, reads


@pytest.mark.parametrize(
    "label, physics, paths",
    [
        (
            "2026.5",
            {"storage_heat_method": {"scheme": 1, "ohm_inc_qf": 0}, "ohm_inc_qf": 1},
            ("storage_heat_method.ohm_inc_qf", "ohm_inc_qf"),
        ),
        (
            "2026.4",
            {"stebbsmethod": {"value": 0}, "stebbs_method": {"value": 1}},
            ("stebbsmethod", "stebbs_method"),
        ),
    ],
)
@pytest.mark.parametrize("route", ["mapping", "file"])
def test_pr2a_historical_clash(tmp_path, label, physics, paths, route):
    cfg = {"schema_version": label, "model": {"physics": physics}}
    with _profile_calls(*_ENTRY_CALLS) as calls, pytest.raises(yu.YamlUpgradeError) as exc:
        if route == "mapping":
            yu.to_current_schema(cfg)
        else:
            yu.upgrade_yaml(_clash_path(tmp_path, cfg), tmp_path / "converted.yml")
    _assert_entry_order(calls, migrate=False)
    assert set(paths) <= set(re.findall(r"[a-z_]+(?:\.[a-z_]+)*", str(exc.value)))


def test_pr2a_parse_failure_is_terminal(tmp_path):
    path = tmp_path / "input.yml"
    path.write_text("[broken", encoding="utf-8")

    def replace_input(_message):
        path.write_text(_SAMPLE_CONFIG.read_text(encoding="utf-8"), encoding="utf-8")

    report = orchestrator.run_pipeline(str(path), pipeline="C", progress=replace_input)
    assert [i.code for phase in report.phases for i in phase.issues] == [
        "yaml_parse_error"
    ]


@pytest.mark.parametrize("text", ["null", "[]"])
def test_pr2a_non_mapping_snapshot(tmp_path, text):
    path = _clash_path(tmp_path, _load_sample())
    report, _ = engine.validate_for_publication(path, pipeline="C", source_text=text)
    assert any(
        i.code == "yaml_not_mapping" and i.legacy_code == "C.PIPELINE.YAML_NOT_MAPPING"
        for i in report.errors
    )
    issues, _ = readiness.evaluate_runtime_readiness_for_config(
        yaml.safe_load(text), source_path=path, forcing="off", phases=[], _entry_prepared=True
    )
    assert any("mapping is unavailable" in issue.message for issue in issues)


def test_pr2a_bad_migration_shape(tmp_path):
    cfg = {
        "schema_version": "2026.6.dev8",
        "model": {"physics": {"snow": 0, "snow_use": 1}},
        "sites": [{"properties": None}],
    }
    path = _clash_path(tmp_path, cfg)
    report, document = engine.validate_for_publication(path, forcing="off")
    assert document.text == path.read_text(encoding="utf-8")
    assert any(i.code == "spelling_clash" for i in report.errors)
    assert any("sites[0].properties" in i.message for i in report.errors)


def test_pr2a_mutated_snapshot_label():
    model = cfg_mod.SUEWSConfig.from_dict(_load_sample())
    mutated = model.model_copy(update={"schema_version": "unreadable"})
    with pytest.raises(ValueError, match="unreadable"):
        mutated.revalidate()


@pytest.mark.parametrize("text, path, marks", [
    ("model:\n  physics:\n    stebbs:\n      enabled: false\n      'enabled': true\n",
     "model.physics.stebbs.enabled", ((3, 6), (4, 6))),
    ("sites:\n- &site {x: 1, x: 1}\n- *site\n", "sites[0].x", ((1, 9), (1, 15))),
    ("1: a\n1.0: b\n", "1.0", ((0, 0), (1, 0))),
    ("model: {<<: {x: 1, x: 2}}", "model.<<.x", ((0, 13), (0, 19))),
])
def test_pr2a_r5_duplicates(tmp_path, text, path, marks):
    source = tmp_path / "input.yml"
    source.write_text(text, encoding="utf-8")
    target = tmp_path / "out.yml"
    with _profile_calls(yu.apply_migration_handler) as calls:
        with pytest.raises(yaml.constructor.ConstructorError) as caught:
            cfg_mod.SUEWSConfig.from_yaml(str(source))
        error = caught.value
        assert error.path == path
        assert tuple((m.line, m.column) for m in (error.first_mark, error.problem_mark)) == marks
        for selector in ("A", "C", "ABC"):
            [issue] = validate_config(source, pipeline=selector).errors
            assert issue.code == "yaml_parse_error"
            assert issue.legacy_code == f"{selector[0]}.PIPELINE.YAML_PARSE_ERROR"
            assert issue.yaml_path == path
            assert f"line {marks[1][0] + 1}" in issue.message
        with pytest.raises(yu.YamlUpgradeError) as refused:
            yu.upgrade_yaml(source, target)
        assert isinstance(refused.value.__cause__, type(error))
    assert calls[yu.apply_migration_handler] == 0
    assert not target.exists()
    assert source.read_text(encoding="utf-8") == text


def test_pr2a_r5_merge_controls():
    data = cfg_mod.load_user_yaml(
        "a: &a {k: 1}\nb: &b {k: 2}\nc: {<<: *a, k: 3}\n"
        "d: {k: 4, <<: *a}\ne: {<<: [*a, *b]}\nf: &f {<<: *f}\ng: {'<<': 5}"
    )
    assert [data[k]["k"] for k in "cde"] == [3, 4, 1]
    assert data["f"] == {}
    assert data["g"] == {"<<": 5}


def test_pr2a_r5_shared_anchor(tmp_path, monkeypatch):
    text = (_RELEASE_2026_4.parent / "2026.6.5.yml").read_text(encoding="utf-8")
    text = text.replace("file:\n        value: Kc_2012_data_60.txt",
                        "file: &shared\n        value: provided", 1)
    text = text.replace("frontal_area_index: observed", "frontal_area_index: *shared", 1)
    source, target = tmp_path / "shared.yml", tmp_path / "result.yml"
    # The retired selector value fits no frozen release under the reused label.
    source.write_text(text, encoding="utf-8")
    with pytest.raises(yu.YamlUpgradeError, match="no release fits"):
        yu.upgrade_yaml(source, target)
    assert not target.exists()
    # The authoritative release tag selects the source on every route.
    text = text.replace("schema_version: '2026.5'", "schema_version: '2026.6.5'", 1)
    cfg = yaml.safe_load(text)
    before = deepcopy(cfg)
    source.write_text(text, encoding="utf-8")

    def check(document):
        model = document["model"]
        assert model["physics"]["frontal_area_index"] == {"value": "observed"}
        assert model["control"]["forcing"]["file"] == {"value": "provided"}

    yu.upgrade_yaml(source, target, from_ver="2026.6.5")
    check(yaml.safe_load(target.read_text(encoding="utf-8")))
    check(yu.migrate_document(cfg, "2026.6.5"))
    check(yu.to_current_schema(cfg, from_ver="2026.6.5").document)
    check(yu.to_current_schema(cfg).document)
    for obj in (cfg_mod.SUEWSConfig.from_yaml(str(source)), cfg_mod.SUEWSConfig.from_dict(cfg)):
        assert obj.model.physics.frontal_area_index.value.name == "OBSERVED"
        assert obj.model.control.forcing.file.value == "provided"

    seen = []
    prepare = engine._prepare_validation_entry

    def capture(*args, **kwargs):
        result = prepare(*args, **kwargs)
        seen.append(deepcopy(result.document))
        return result

    monkeypatch.setattr(engine, "_prepare_validation_entry", capture)
    validate_config(source)
    validate_config(cfg)
    orchestrator.run_pipeline(str(source), pipeline="BC", forcing="off")
    assert len(seen) == 3
    for document in seen:
        check(document)
    assert cfg == before
    assert cfg["model"]["physics"]["frontal_area_index"] is cfg["model"]["control"]["forcing"]["file"]


@pytest.mark.parametrize("reverse", [True, False])
@pytest.mark.parametrize("nested", [None, {"enabled": False}, {"capacitance": 1}])
def test_pr2a_r5_master(tmp_path, nested, reverse, monkeypatch):
    keys = ["stebbs_method", "stebbsmethod"]
    preferred = "stebbs_method"
    physics = {key: 2 if key == preferred else 0 for key in keys}
    if nested is not None:
        physics["stebbs"] = nested
    if reverse:
        physics = dict(reversed(physics.items()))
    cfg = {"schema_version": "2026.4", "model": {"physics": physics}}
    with pytest.raises(yu.YamlSpellingClashError):
        yu.upgrade_yaml(_clash_path(tmp_path, cfg), tmp_path / "converted.yml")
    with pytest.raises(ValueError):
        cfg_mod.SUEWSConfig.from_dict(cfg)
    decomposed = []
    decompose = yu._decompose_stebbs_master_value

    def record(value):
        result = decompose(value)
        decomposed.append(deepcopy(result))
        return result

    monkeypatch.setattr(yu, "_decompose_stebbs_master_value", record)
    entry = engine._prepare_validation_entry(cfg, cfg, None, first_phase="A")
    [clash] = entry.clashes
    assert entry.refusal is None
    ranked = entry.ranked["model"]["physics"]
    block = entry.document["model"]["physics"]["stebbs"]
    for path in (clash.keep, *clash.removals):
        parent = cfg
        for key in path.split("."):
            assert key in parent
            parent = parent[key]
    if nested is not None:
        suffix = ".enabled" if "enabled" in nested else ""
        assert clash.keep == f"model.physics.stebbs{suffix}"
        assert set(clash.removals) == {"model.physics." + k for k in keys}
        assert ranked == {"stebbs": nested} and block == nested
        assert not engine.check_public_mode_restrictions(entry.document)
        assert not decomposed
    else:
        assert ranked == {preferred: 2}
        assert decomposed == [({"value": True}, {"value": 2})]
        assert block["enabled"] == {"value": True}
        assert "parameters" not in block


def test_pr2a_r5_output(tmp_path, capsys):
    control = {"output_file": {"path": "old"}, "output": {"dir": "new"}}
    cfg = {"schema_version": "2026.6.dev24", "model": {"control": control}}
    target = tmp_path / "converted.yml"
    with _profile_calls(yu.apply_migration_handler) as calls:
        with pytest.raises(ValueError, match="output_file"):
            cfg_mod.SUEWSConfig.from_dict(cfg)
        with pytest.raises(yu.YamlSpellingClashError):
            yu.upgrade_yaml(_clash_path(tmp_path, cfg), target)
        with pytest.raises(yu.YamlSpellingClashError):
            yu.migrate_document(cfg, cfg["schema_version"])
    assert not target.exists() and not calls[yu.apply_migration_handler]
    report = validate_config(cfg)
    assert any(i.code == "spelling_clash" and i.yaml_path == "model.control.output_file"
               for i in report.errors)
    entry = engine._prepare_validation_entry(cfg, cfg, None, first_phase="A")
    assert entry.ranked["model"]["control"] == {"output": {"dir": "new"}}
    for schema in (CURRENT_SCHEMA_VERSION, ""):
        [clash] = engine.find_spelling_clashes(cfg, schema=schema)
        assert clash.path == "model.control.output_file"
        assert clash.keep == "model.control.output"
    control["output_file"] = "legacy"
    for schema in (CURRENT_SCHEMA_VERSION, "", cfg["schema_version"]):
        assert not engine.find_spelling_clashes(cfg, schema=schema)
    converted = yu.to_current_schema(cfg)
    assert converted.document["model"]["control"]["output"] == {"dir": "new"}
    assert "output_file" not in converted.document["model"]["control"]
    yu.upgrade_yaml(_clash_path(tmp_path, cfg), target)
    assert "dropped model.control.output_file" in capsys.readouterr().err


@pytest.mark.parametrize("reverse", [False, True])
def test_pr2a_r5_all_ohm_paths(reverse):
    physics = {"storage_heat": {"ohm": {"include_qf": False}},
               "storage_heat_method": {"scheme": 1, "ohm_inc_qf": True}, "ohm_inc_qf": 0}
    cfg = {"model": {"physics": dict(reversed(physics.items())) if reverse else physics}}
    clashes = engine.find_spelling_clashes(cfg, schema="2026.5")
    assert len(clashes) == 2
    [leaf] = [item for item in clashes if len(item.removals) == 2]
    assert leaf.keep == "model.physics.storage_heat.ohm.include_qf"
    assert set(leaf.removals) == {"model.physics.storage_heat_method.ohm_inc_qf", "model.physics.ohm_inc_qf"}
    assert engine._ranked_copy(cfg, clashes).document["model"]["physics"] == {
        "storage_heat": {"ohm": {"include_qf": False}}
    }


def test_pr2a_r5_mixed_converter(tmp_path):
    ledger = {"netradiationmethod": 1, "net_radiation": 2}
    fold = {"storage_heat": {"ohm": {"include_qf": False}}, "ohm_inc_qf": 1}

    def refuse(physics):
        cfg = {"schema_version": "2026.5", "model": {"physics": physics}}
        target = tmp_path / "converted.yml"
        with pytest.raises(yu.YamlUpgradeError) as caught:
            yu.upgrade_yaml(_clash_path(tmp_path, cfg), target)
        assert not target.exists()
        return caught.value

    plain = refuse(ledger)
    assert isinstance(plain, yu.YamlSpellingClashError)
    assert str(plain) == str(fn.SpellingClashError("model.physics", plain.clashes))
    single = refuse(fold)
    assert type(single) is yu.YamlUpgradeError
    combined = refuse(ledger | fold)
    assert isinstance(combined, yu.YamlSpellingClashError)
    assert len(combined.clashes) == len(combined.fold_clashes) == 1
    assert str(combined) == f"{plain}; {single}"


@pytest.mark.parametrize(
    "selector,text",
    [
        ("A", None),
        ("B", "null"),
        ("C", "[]"),
        ("C", None),
        ("BC", "[]"),
        ("ABC", "null"),
        ("ABC", None),
    ],
)
def test_pr2a_r5_staged_replace(tmp_path, monkeypatch, selector, text):
    source = tmp_path / "input.yml"
    source.write_text(text or _SAMPLE_CONFIG.read_text(encoding="utf-8"), encoding="utf-8")
    options = {"pipeline": selector, "forcing": "off", "continue_on_error": True}
    baseline = orchestrator.run_pipeline(str(source), **options)
    reads = []
    original = Path.read_text
    opened = builtins.open

    def track(reader):
        def observe(file, *args, **kwargs):
            if isinstance(file, (Path, str)) and Path(file) == source:
                reads.append(reader.__name__)
            return reader(file, *args, **kwargs)
        return observe

    monkeypatch.setattr(Path, "read_text", track(original))
    monkeypatch.setattr(builtins, "open", track(opened))

    def replace_file(_message):
        if reads:
            source.write_text("schema_version: replacement\nmodel: {physics: {stebbs: {enabled: true}}}",
                              encoding="utf-8")

    result = orchestrator.run_pipeline(str(source), progress=replace_file, **options)
    assert "replacement" in original(source, encoding="utf-8")
    assert len(reads) == 1
    assert [i.code for p in result.phases for i in p.issues] == [
        i.code for p in baseline.phases for i in p.issues
    ]
    assert "replacement" not in str(result.phases)
    if text:
        with pytest.raises(ValueError, match="unavailable"):
            readiness._load_effective_config_forcing(yaml.safe_load(text), source)
        assert len(reads) == 1


@pytest.mark.parametrize("label", ["unreadable", "2026.5", "2099.1", 12, CURRENT_SCHEMA_VERSION.encode()])
def test_pr2a_r6_typed_label(label):
    model = cfg_mod.SUEWSConfig.from_dict(_load_sample())
    assert not validate_config(model, pipeline="C").errors
    mutated = model.model_copy(update={"schema_version": label})
    with _profile_calls(yu.apply_migration_handler) as calls:
        for source in (mutated, freeze_model(mutated)):
            for selector in ("A", "B", "C", "BC", "ABC", None):
                result = (validate_config(source, pipeline=selector) if selector
                          else engine.ValidationEngine().validate(source))
                [issue] = result.errors
                assert issue.code == "schema_version"
                assert issue.legacy_code == f"{(selector or 'A')[0]}.PIPELINE.SCHEMA_VERSION"
                assert issue.yaml_path == "schema_version" and str(label) in issue.message
        with pytest.raises(ValueError, match=str(label)):
            mutated.revalidate()
        with pytest.raises(ValueError, match=str(label)):
            cfg_mod.SUEWSConfig._prepare_raw_input({"schema_version": label}, _entry_prepared=True)
    assert calls[yu.apply_migration_handler] == 0


@pytest.mark.parametrize("label", sorted(s for s, t in yu._HANDLERS if t == CURRENT_SCHEMA_VERSION and s != t))
@pytest.mark.parametrize("shape, path", [
    ({"model": ["x"]}, "model"),
    ({"model": {"physics": []}}, "model.physics"),
    ({"model": {"control": "x"}}, "model.control"),
    ({"sites": [1]}, "sites[0]"),
    ({"sites": [{"properties": ["x"]}]}, "sites[0].properties"),
])
def test_pr2a_r5_migration_spine(label, shape, path):
    cfg = {"schema_version": label, **shape}
    before = deepcopy(cfg)
    with _profile_calls(yu.apply_migration_handler) as calls:
        for convert in (yu.to_current_schema, lambda doc: yu.migrate_document(doc, label)):
            with pytest.raises(yu.YamlUpgradeError) as caught:
                convert(cfg)
            assert path in str(caught.value)
            assert "unexpected structure" not in str(caught.value)
    assert calls[yu.apply_migration_handler] == 0 and cfg == before


def test_pr2a_r5_malformed_collect():
    cfg = {"schema_version": "2026.6.dev17",
           "model": {"control": "x", "physics": {"snow": 0, "snow_use": 1}},
           "sites": [{"properties": []}]}
    issues = validate_config(cfg).errors
    assert {i.code for i in issues} == {"spelling_clash", "schema_version"}
    [error] = [i for i in issues if i.code == "schema_version"]
    assert "model.control" in error.message and "sites[0].properties" in error.message
    with pytest.raises(yu.YamlUpgradeError, match=r"sites\[0\]\.properties\.land_cover"):
        yu.to_current_schema({"schema_version": "2026.6.dev10",
                              "sites": [{"properties": {"land_cover": [1]}}]})


@pytest.mark.parametrize("release", sorted(_RELEASE_2026_4.parent.glob("*.yml")), ids=lambda p: p.stem)
def test_pr2a_r5_release(release, tmp_path):
    target = tmp_path / release.name
    yu.upgrade_yaml(release, target, from_ver=release.stem)
    assert cfg_mod.SUEWSConfig.from_yaml(str(target)).schema_version == CURRENT_SCHEMA_VERSION


def test_pr2a_r5_below_spine():
    def handler(document):
        return document["model"]["control"]["forcing"].get("file")

    cfg = {"model": {"control": {"forcing": [1]}}}
    with pytest.raises(yu.YamlUpgradeError, match="unexpected structure") as caught:
        yu.migrate_document(cfg, "2026.6.5", steps=[(("2026.5", CURRENT_SCHEMA_VERSION), handler)])
    assert isinstance(caught.value.__cause__, AttributeError)
    assert "2026.5 -> " + CURRENT_SCHEMA_VERSION + " (handler)" in str(caught.value)


@pytest.mark.parametrize("value", [0, 1, 2])
def test_pr2a_r5_wrapped_master_and_scalar_selector(value):
    physics = {"stebbs": {"value": value}, "stebbs_method": 1, "net_radiation": 1}
    cfg = {"schema_version": "2026.4", "model": {"physics": physics}}
    entry = engine._prepare_validation_entry(cfg, cfg, None, first_phase="A")
    assert entry.ranked["model"]["physics"] == {
        "stebbs": {"value": value}, "net_radiation": 1
    }
    assert entry.document["model"]["physics"]["stebbs"]["enabled"] == {"value": bool(value)}
    assert "parameters" not in entry.document["model"]["physics"]["stebbs"]


def test_pr2a_r6_ohm_winner_in_losing_parent():
    cfg = {"model": {"physics": {
        "storage_heat": {"scheme": 1},
        "storage_heat_method": {"ohm": {"include_qf": False}},
        "ohm_inc_qf": True,
    }}}
    clashes = engine.find_spelling_clashes(cfg, schema="2026.5")
    ranked = engine._ranked_copy(cfg, clashes).document
    control = _load_sample()
    control["model"]["physics"]["storage_heat"] = {"ohm": {"include_qf": False}}
    candidate = deepcopy(control)
    candidate["model"]["physics"].update(ranked["model"]["physics"])
    assert cfg_mod.SUEWSConfig.from_dict(candidate).model.physics == (
        cfg_mod.SUEWSConfig.from_dict(control).model.physics
    )
    report = validate_config(candidate)
    assert not report.errors
    assert report.issues == validate_config(control).issues
    assert ranked["model"]["physics"] == {
        "storage_heat": {"value": 1}, "ohm_inc_qf": "exclude"
    }
    assert cfg["model"]["physics"]["storage_heat"] == {"scheme": 1}


@pytest.mark.parametrize("schema", ["2026.5", "2026.6.dev24"])
@pytest.mark.parametrize("nested", [True, False])
def test_pr2a_r6_master_window(schema, nested):
    physics = {"stebbs_method": 2}
    if nested:
        physics["stebbs"] = {"enabled": False}
    else:
        physics["stebbsmethod"] = 0
    cfg = {"schema_version": schema, "model": {"physics": physics}}
    with pytest.raises(yu.YamlSpellingClashError):
        yu.to_current_schema(cfg)
    entry = engine._prepare_validation_entry(cfg, cfg, None, first_phase="A")
    assert entry.refusal is None
    assert len(entry.clashes) == 1
    assert entry.ranked["model"]["physics"] == (
        {"stebbs": {"enabled": False}} if nested else {"stebbs_method": 2}
    )


@pytest.mark.parametrize("pipeline", ["C", "ABC"])
def test_pr2a_r6_thermal_capture(tmp_path, monkeypatch, pipeline):
    cfg = _load_sample()
    paved = cfg["sites"][0]["properties"]["land_cover"]["paved"]
    assert paved["sfr"]["value"] > 0 and "ohm" in cfg["model"]["physics"]["storage_heat"]
    layers = paved["thermal_layers"]
    assert layers["dz"] and layers["k"]
    capacity = layers.pop("rho_cp")
    source = _clash_path(tmp_path, cfg)
    baseline = validate_config(source, pipeline=pipeline)
    layers["cp"] = capacity
    replacement = yaml.safe_dump(cfg)
    reads = []
    prepare = engine._prepare_validation_entry

    def replace_after_capture(*args, **kwargs):
        source.write_text(replacement, encoding="utf-8")
        return prepare(*args, **kwargs)

    def track(reader):
        def observe(file, mode="r", *args, **kwargs):
            if "r" in mode and isinstance(file, (str, Path)) and Path(file) == source:
                reads.append(file)
            return reader(file, mode, *args, **kwargs)
        return observe

    with monkeypatch.context() as patch:
        patch.setattr(engine, "_prepare_validation_entry", replace_after_capture)
        patch.setattr(builtins, "open", track(builtins.open))
        patch.setattr(io, "open", track(io.open))
        result = validate_config(source, pipeline=pipeline)
    assert source.read_text(encoding="utf-8") == replacement
    assert len(reads) == 1
    assert result.phases[-1].phase == "C"
    assert result.issues == baseline.issues


def test_pr2a_r6_duplicate_readers(tmp_path, capsys):
    source = tmp_path / "input.yml"
    original = b"model:\n  control:\n    tstep: 300\n    tstep: 600\n"
    source.write_bytes(original)
    assert not update_yaml_schema_version(source, CURRENT_SCHEMA_VERSION)
    assert source.read_bytes() == original
    assert "duplicate key at model.control.tstep" in capsys.readouterr().out


def test_pr2a_r6_duplicate_schema_validation(tmp_path):
    source = tmp_path / "input.yml"
    source.write_text("model:\n  control:\n    tstep: 300\n    tstep: 600\n", encoding="utf-8")
    schema = tmp_path / "schema.json"
    schema.write_text("{}", encoding="utf-8")
    with pytest.raises(yu.DuplicateKeyError, match=r"model\.control\.tstep"):
        validate_config_against_schema(source, schema)


@pytest.mark.parametrize(("model", "path"), [
    (None, "model"), ({"physics": None}, "model.physics"), ({"control": None}, "model.control"),
])
def test_pr2a_r6_null_pair(tmp_path, model, path):
    cfg = {"schema_version": "2026.5", "model": model}
    source = _clash_path(tmp_path, cfg)
    forcing = tmp_path / "forcing.txt"
    forcing.write_text("iy id it imin sm\n2026 1 0 0 0.2\n", encoding="utf-8")
    outputs = [tmp_path / name for name in ("out.yml", "out.txt", "manifest.json")]
    with pytest.raises(yu.YamlUpgradeError, match=f"{path} must be a mapping"):
        convert_soil_observation_files(source, forcing, *outputs)
    assert not any(output.exists() for output in outputs)
    with pytest.raises(yu.YamlUpgradeError, match=f"{path} must be a mapping"):
        yu.to_current_schema(cfg)


def test_pr2a_r6_context_error():
    def bad_context(document):
        return document["missing"]

    with pytest.raises(yu.YamlUpgradeError, match="missing") as caught:
        yu.migrate_document({}, "2026.5", migration_context=bad_context)
    assert isinstance(caught.value.__cause__, KeyError)


def test_pr2a_r6_scalar_alias_marks():
    with pytest.raises(yu.DuplicateKeyError) as caught:
        cfg_mod.load_user_yaml("&field tstep: 300\n*field : 600\n")
    error = caught.value
    assert (error.first_mark.line + 1, error.duplicate_mark.line + 1) == (1, 2)
    with pytest.raises(yu.YamlUpgradeError) as bounded:
        yu.load_yaml_bounded("&field tstep: 300\n*field : 600\n")
    assert bounded.value.__cause__.duplicate_mark.line == 1


@pytest.mark.parametrize("parent", [1, {"value": 1}, {"scheme": 1}, {"ohm": {}}])
def test_pr2a_r7_ohm_parent(parent):
    control = _load_sample()
    control["model"]["physics"]["storage_heat"] = {"ohm": {"include_qf": False}}
    cfg = deepcopy(control)
    cfg["model"]["physics"].update({
        "storage_heat": parent,
        "storage_heat_method": {"ohm": {"include_qf": False}},
        "ohm_inc_qf": True,
    })
    ranked, issues = engine.read_without_spelling_clashes(cfg, first_phase="A")
    assert len(issues) == 2
    assert cfg_mod.SUEWSConfig.from_dict(ranked).model.physics == (
        cfg_mod.SUEWSConfig.from_dict(control).model.physics
    )
    expected = validate_config(control)
    assert not expected.errors
    assert validate_config(ranked).issues == expected.issues
    assert [i for i in validate_config(cfg).issues if i.code != "spelling_clash"] == expected.issues


@pytest.mark.parametrize("winner", [{"dir": "new"}, {}])
def test_pr2a_r7_output_parent(winner):
    cfg = {"schema_version": "2026.6.dev24", "model": {"control": {
        "output_file": {"path": "older", "dir": "stale"}, "output": winner,
    }}}
    ranked, issues = engine.read_without_spelling_clashes(cfg, first_phase="A")
    assert ranked["model"]["control"] == {"output": winner}
    assert {i.yaml_path for i in issues} == {"model.control.output_file", "model.control.output_file.path"}
    assert all(i.code == "spelling_clash" for i in issues)


@pytest.mark.parametrize("model", [None, {"control": None}, {"physics": None}])
def test_pr2a_r7_malformed_spine(model):
    cfg = {"schema_version": "2026.5", "model": model, "sites": {}}
    with pytest.raises(yu.YamlUpgradeError, match=r"model.*must be a mapping"):
        yu.to_current_schema(cfg)
    with pytest.raises(yu.YamlUpgradeError, match=r"model.*must be a mapping"):
        yu.migrate_document(cfg, "2026.5")


def test_pr2a_r7_skipped_migration():
    cfg = {"schema_version": "2026.6.5", "model": {}, "sites": {}}
    assert cfg_mod.convert_to_current_schema(cfg) == (cfg, None, None)
    assert yu.to_current_schema(cfg).source_label is None


def test_pr2a_r7_deleted_label():
    model = cfg_mod.SUEWSConfig.from_dict(_load_sample())
    del model.schema_version
    for source in (model, freeze_model(model)):
        for result in (validate_config(source), engine.ValidationEngine().validate(source)):
            [issue] = result.errors
            assert issue.code == "schema_version"
            assert issue.legacy_code == "A.PIPELINE.SCHEMA_VERSION"
            assert issue.yaml_path == "schema_version" and "missing" in issue.message
    with pytest.raises(ValueError, match=r"schema_version.*missing"):
        model.revalidate()


@pytest.mark.parametrize("legacy", [0, 1])
def test_pr2a_r7_thermal_sites(tmp_path, monkeypatch, legacy):
    cfg = _load_sample()
    cfg["sites"].append(deepcopy(cfg["sites"][0]))
    model = cfg_mod.SUEWSConfig.from_dict(deepcopy(cfg))
    layers = cfg["sites"][legacy]["properties"]["land_cover"]["paved"]["thermal_layers"]
    layers["cp"] = layers.pop("rho_cp")
    source = _clash_path(tmp_path, cfg)
    model._yaml_path = str(source)
    model._yaml_raw = cfg

    def unexpected_open(*args, **kwargs):
        pytest.fail("thermal checks reopened the captured file")

    monkeypatch.setattr(builtins, "open", unexpected_open)
    monkeypatch.setattr(io, "open", unexpected_open)
    for index, site in enumerate(model.sites):
        # Both typed surfaces need the raw-key check, even on the control site.
        site.properties.land_cover.paved.thermal_layers.rho_cp = None
        model._validation_summary["issue_types"].clear()
        model._validate_site_parameters(site, site_index=index)
        found = "Incorrect naming of thermal layer parameters" in model._validation_summary["issue_types"]
        assert found == (index == legacy)


def _deep_cycle():
    root = []
    cursor = root
    for _ in range(1100):
        child = []
        cursor.append(child)
        cursor = child
    cursor.append(root)
    return root


def _merge_graph():
    # Every merge produces just one distinct key after construction.
    rows = ["schema_version: '2026.5'", "a0: &a0 {x: 1}"]
    for i in range(1, 19):
        rows.append(f"a{i}: &a{i} {{<<: [*a{i - 1}, *a{i - 1}]}}")
    return "\n".join(rows)


def test_pr2a_r8_merge_limit(tmp_path, monkeypatch):
    text = _merge_graph()
    source = tmp_path / "input.yml"
    source.write_text(text, encoding="utf-8")
    target = tmp_path / "output.yml"

    def unexpected_construction(loader, node):
        pytest.fail("oversized merge reached construction")

    monkeypatch.setattr(yaml.SafeLoader, "construct_document", unexpected_construction)
    with pytest.raises(ValueError, match="repeated entries"):
        cfg_mod.load_user_yaml(text)
    assert any("repeated entries" in i.message for i in validate_config(source).errors)
    with pytest.raises(ValueError, match="repeated entries"):
        cfg_mod.SUEWSConfig.from_yaml(source)
    with pytest.raises(yu.YamlUpgradeError, match="repeated entries"):
        yu.upgrade_yaml(source, target)
    assert not target.exists()


@pytest.mark.parametrize("text", ["a: &a [*a]", _merge_graph(), "a: " + "[" * 140 + "]" * 140])
def test_pr2a_r8_document_text(text):
    with pytest.raises(ValueError, match=r"recursive alias|repeated entries|depth"):
        ConfigDocument.from_text(text)


@pytest.mark.parametrize("method", ["from_dict", "from_mapping"])
def test_pr2a_r8_document_mapping(method):
    capture = getattr(ConfigDocument, method)
    with pytest.raises(ValueError, match="depth"):
        capture({"deep": _deep_cycle()})
    cycle = []
    cycle.append(cycle)
    with pytest.raises(ValueError, match="recursive alias"):
        capture({"a": cycle})
    with pytest.raises(ValueError, match="repeated entries"):
        capture({"a": [[0] * 1000] * 1001})


@pytest.mark.parametrize("parent", [{"ohm": {"value": 1}}, {"ohm": {"value": 1, "ref": {"desc": "test"}}}])
def test_pr2a_r8_ohm_numeric(parent):
    control = _load_sample()
    control["model"]["physics"].update(storage_heat=parent, ohm_inc_qf="exclude")
    cfg = deepcopy(control)
    cfg["model"]["physics"].update(
        storage_heat_method={"ohm": {"include_qf": False}}, ohm_inc_qf=True
    )
    ranked, issues = engine.read_without_spelling_clashes(cfg, first_phase="A")
    assert len(issues) == 2
    assert ranked == control
    _check_ohm_control(cfg, ranked, control)


def _check_ohm_control(cfg, ranked, control):
    validate = cfg_mod.ModelPhysics.model_validate
    assert validate(ranked["model"]["physics"]) == validate(control["model"]["physics"])
    assert cfg_mod.SUEWSConfig.from_dict(ranked).model.physics == (
        cfg_mod.SUEWSConfig.from_dict(control).model.physics
    )
    expected = validate_config(control)
    assert not expected.errors
    assert validate_config(ranked).issues == expected.issues
    assert [i for i in validate_config(cfg).issues if i.code != "spelling_clash"] == expected.issues


@pytest.mark.parametrize("historical, flat", [(False, False), (True, False), (True, True)])
def test_pr2a_r8_displaced_ohm(historical, flat):
    parent, older = ("storage_heat_method", "storageheatmethod") if historical else (
        "storage_heat", "storage_heat_method"
    )
    cfg = _load_sample()
    physics = cfg["model"]["physics"]
    physics.pop("storage_heat", None)
    physics.pop("ohm_inc_qf", None)
    physics[parent] = {"ohm": {}} if historical else 1
    physics[older] = {"ohm": {"include_qf": True}}
    if flat:
        physics["ohm_inc_qf"] = "exclude"
    control = deepcopy(cfg)
    winner = control["model"]["physics"]
    winner.pop(older)
    winner.pop("ohm_inc_qf", None)
    if historical:
        cfg["schema_version"] = control["schema_version"] = "2026.6.5"
        winner[parent] = {"ohm": {"include_qf": True}}
    else:
        winner["ohm_inc_qf"] = "include"
    ranked, issues = engine.read_without_spelling_clashes(cfg, first_phase="A")
    assert len(issues) == 1 + int(flat)
    assert ranked == control
    current = yu.to_current_schema(ranked).document
    expected = yu.to_current_schema(control).document
    assert cfg_mod.ModelPhysics.model_validate(current["model"]["physics"]) == (
        cfg_mod.ModelPhysics.model_validate(expected["model"]["physics"])
    )
    # Keeping the authored True exposes the same dependency error as the control.
    report = validate_config(control)
    assert [i.code for i in report.errors] == ["option_dependencies"]
    assert [i.legacy_code for i in report.errors] == ["MODEL_OPTIONS.STORAGEHEATMETHOD-OHMINCQF"]
    assert validate_config(ranked).issues == report.issues
    # Both flat and nested transfers must name the originally authored leaf.
    expected = [
        replace(issue, yaml_path=f"model.physics.{older}.ohm.include_qf")
        if issue.raw_code == "MODEL_OPTIONS.STORAGEHEATMETHOD-OHMINCQF" else issue
        for issue in report.issues
    ]
    assert [i for i in validate_config(cfg).issues if i.code != "spelling_clash"] == expected


@pytest.mark.parametrize("label", sorted(
    {s for s, t in yu._HANDLERS if t == CURRENT_SCHEMA_VERSION and s != t}
    | set(yu._PACKAGE_TO_SCHEMA)
))
@pytest.mark.parametrize("shape, path", [
    ({"model": None}, "model"),
    ({"model": {"control": None}}, "model.control"),
    ({"model": {"physics": None}}, "model.physics"),
    ({"sites": None}, "sites"),
    ({"sites": [None]}, "sites[0]"),
    ({"sites": [{"properties": None}]}, "sites[0].properties"),
    ({"sites": [{"properties": {"land_cover": None}}]}, "sites[0].properties.land_cover"),
])
def test_pr2a_r8_null_spine(tmp_path, label, shape, path):
    cfg = {"schema_version": label, "model": {}, **shape}
    before = deepcopy(cfg)
    schema = yu._resolve_package_to_schema(label)
    for convert in (yu.to_current_schema, lambda doc: yu.migrate_document(doc, schema)):
        with pytest.raises(yu.YamlUpgradeError, match=re.escape(path)):
            convert(cfg)
    with pytest.raises(ValueError, match=re.escape(path)):
        cfg_mod.SUEWSConfig.from_dict(cfg)
    source = _clash_path(tmp_path, cfg)
    target = tmp_path / "output.yml"
    with pytest.raises(ValueError, match=re.escape(path)):
        cfg_mod.SUEWSConfig.from_yaml(source)
    with pytest.raises(yu.YamlUpgradeError, match=re.escape(path)):
        yu.upgrade_yaml(source, target)
    assert cfg == before and not target.exists()


@pytest.mark.parametrize("file", [True, False])
def test_pr2a_r8_soil_clash(tmp_path, file):
    cfg = {
        "schema_version": "2026.5",
        "model": {"physics": {"snow": 0, "snow_use": 1, "soil_moisture": 2}},
        "sites": [{"properties": {"soil_observation": {"layer_top": 0}}}],
    }
    with pytest.raises(ValueError, match="legacy xsmd") as caught:
        if file:
            cfg_mod.SUEWSConfig.from_yaml(_clash_path(tmp_path, cfg))
        else:
            cfg_mod.SUEWSConfig.from_dict(cfg)
    message = str(caught.value)
    assert "snow_use" in message and "'snow'" in message and "layer_top" in message


def test_pr2a_r9_frozen_control():
    control = {"output_file": {"path": "old"}, "output": {"dir": "new"}}
    messages = []
    for node in (control, MappingProxyType(control)):
        cfg = {"model": {"control": node}}
        with pytest.raises(yu.YamlSpellingClashError, match="output_file") as caught:
            yu.migrate_document(cfg, "2026.6.dev24")
        messages.append(str(caught.value))
        assert yu.scan_entry_clashes(cfg, schema="2026.6.dev24")
    assert messages[0] == messages[1]
    assert control == {"output_file": {"path": "old"}, "output": {"dir": "new"}}


@pytest.mark.parametrize("site", [None, {"properties": None}, {"properties": {"land_cover": None}}])
def test_pr2a_r9_tuple_sites(site):
    messages = []
    for sites in ([site], (site,)):
        with pytest.raises(yu.YamlUpgradeError, match=r"sites\[0\]") as caught:
            yu.migrate_document({"model": {}, "sites": sites}, "2026.6.dev24")
        messages.append(str(caught.value))
    assert messages[0] == messages[1]


def test_pr2a_r9_migrator_depth():
    with pytest.raises(yu.YamlUpgradeError, match="depth"):
        SchemaMigrator().migrate({"extra": _deep_cycle()}, "2026.6.dev24")


def test_pr2a_r9_large_independent_sites():
    # More than one million entries, with no shared containers.
    sites = [{"gridiv": i, "properties": dict.fromkeys(range(3200), 0)} for i in range(160)]
    assert yu._detached({"sites": sites})["sites"] == sites
    # A zero repeat budget also permits every independently written YAML pair.
    text = "sites:\n" + "".join(f"- gridiv: {i}\n  properties: {{x: 0}}\n" for i in range(160))
    assert len(cfg_mod.load_user_yaml(text, limit=0)["sites"]) == 160


def test_pr2a_r9_merge_before_construction(monkeypatch):
    def unexpected_construction(loader, node):
        pytest.fail("oversized merge reached construction")

    monkeypatch.setattr(yaml.SafeLoader, "construct_document", unexpected_construction)
    with pytest.raises(yu.YamlUpgradeError, match="repeated entries"):
        yu.load_yaml_bounded(_merge_graph())


def test_pr2a_r9_excess_boundary():
    shared = [0] * 999
    assert len(yu._detached({"sites": [shared] * 1001})["sites"]) == 1001
    with pytest.raises(yu.YamlUpgradeError, match="repeated entries"):
        yu._detached({"sites": [shared] * 1002})
    assert cfg_mod.load_user_yaml("a: [&s x, *s]", limit=1) == {"a": ["x", "x"]}
    with pytest.raises(ValueError, match="repeated entries"):
        cfg_mod.load_user_yaml("a: [&s x, *s, *s]", limit=1)


@pytest.mark.parametrize("text", ["a: &a [*a]", _merge_graph(), "a: " + "[" * 1100 + "]" * 1100])
@pytest.mark.parametrize("direct", [True, False])
def test_pr2a_r9_style_preflight(text, direct, monkeypatch):
    def unexpected_walk(*args):
        pytest.fail("unsafe graph reached style collection")

    monkeypatch.setattr(style_ledger, "_walk_yaml_node", unexpected_walk)
    with pytest.raises(ValueError, match=r"recursive alias|depth|repeated entries"):
        if direct:
            style_ledger.StyleLedger.from_yaml_text(text)
        else:
            ConfigDocument.from_mapping({}, raw_text=text)


@pytest.mark.parametrize("label", [None, CURRENT_SCHEMA_VERSION, "2026.5", "2026.6.dev24"])
@pytest.mark.parametrize("legacy", [{"path": "old"}, [], 1, 0.5, None, False, "txt"])
@pytest.mark.parametrize("output", [{"dir": "new"}, [], 0, 0.5, None, False, "other"])
@pytest.mark.parametrize("reverse", [False, True])
def test_r16_output_pair(label, legacy, output, reverse, monkeypatch):
    control = {"output_file": legacy, "output": output}
    if reverse:
        control = dict(reversed(control.items()))
    data = {"model": {"control": control}}
    if label is not None:
        data["schema_version"] = label
    clashes = engine.find_spelling_clashes(data, schema=label or "")
    if isinstance(legacy, str):
        assert not clashes
        return

    def forbidden(*args, **kwargs):
        pytest.fail("handler ran before the spelling check")

    monkeypatch.setattr(yu, "apply_migration_handler", forbidden)
    with pytest.raises(yu.YamlSpellingClashError, match=r"model\.control\.output_file"):
        yu.to_current_schema(data)
    with pytest.raises(ValueError, match=r"model\.control\.output_file"):
        cfg_mod.SUEWSConfig.from_dict(data)
    [clash] = clashes
    assert (clash.path, clash.keep) == ("model.control.output_file", "model.control.output")
    assert engine._ranked_copy(data, clashes).document["model"]["control"] == {"output": output}
    assert control == {"output_file": legacy, "output": output}


@pytest.mark.parametrize("label", ["2026.5.dev7", "2026.6.dev24"])
@pytest.mark.parametrize("control", [
    {"output_file": None}, {"output_file": False}, {"output_file": []},
    {"forcing_file": "old", "forcing": False},
])
def test_r16_malformed_legacy_control(label, control):
    cfg = {"schema_version": label, "model": {"control": control}}
    before = deepcopy(cfg)
    with pytest.raises(yu.YamlUpgradeError, match=r"model\.control\.(output_file|forcing)"):
        yu.to_current_schema(cfg)
    assert cfg == before


@pytest.mark.parametrize("route", ["publication", "pipeline", "cli"])
def test_pr2b_dimension_repair_preserves_readable_physics_and_clashes(
    tmp_path: Path, route: str
) -> None:
    """Dimension repair pads vertical_layers without flattening physics or dropping clashes."""
    cfg = _load_sample()
    expected = {
        k: deepcopy(cfg["model"]["physics"][k])
        for k in ("net_radiation", "kdown_split_method", "emissions")
    }
    # Activate vertical_layers (EHC) and shorten height so Phase A pads with null.
    cfg["model"]["physics"]["storage_heat"] = {"value": 5}
    cfg["sites"][0]["properties"]["vertical_layers"]["height"]["value"] = [0.0, 10.0]
    # Add a current-schema spelling clash alongside readable physics spellings
    # AND a nested vertical_layers thermal-layer clash (cp + rho_cp) in roofs[0].
    cfg["model"]["physics"].update(snow=0, snow_use=1)
    cfg["sites"][0]["properties"]["vertical_layers"]["roofs"][0]["thermal_layers"][
        "cp"
    ] = {"value": [1200000.0, 1200000.0, 1200000.0, 1200000.0, 1200000.0]}

    path = _clash_path(tmp_path, cfg)
    path.write_text(
        path.read_text(encoding="utf-8").replace(
            "tstep: 300\n", "tstep: 300  # keep-dim-comment\n", 1
        ),
        encoding="utf-8",
    )
    if route == "publication":
        _, document = engine.validate_for_publication(
            path, pipeline="ABC", forcing="off", continue_on_error=True
        )
        assert document is not None
        text = document.text
    elif route == "pipeline":
        orchestrator.run_pipeline(
            str(path), pipeline="A", forcing="off", continue_on_error=True
        )
        [updated] = tmp_path.glob("updated*.yml")
        text = updated.read_text(encoding="utf-8")
    else:
        res = CliRunner().invoke(
            validate_cli,
            ["-p", "A", "--forcing", "off", "--continue-on-error", "--format", "json", str(path)],
        )
        assert res.exit_code == 1, res.output
        [updated] = tmp_path.glob("updated*.yml")
        text = updated.read_text(encoding="utf-8")

    assert "# keep-dim-comment" in text
    published = yaml.safe_load(text)
    assert published["sites"][0]["properties"]["vertical_layers"]["height"]["value"] == [
        0.0,
        10.0,
        None,
        None,
    ]
    pub_roof0_tl = published["sites"][0]["properties"]["vertical_layers"]["roofs"][0][
        "thermal_layers"
    ]
    assert {"cp", "rho_cp"} <= pub_roof0_tl.keys()
    pub_physics = published["model"]["physics"]
    for key, expected_val in expected.items():
        assert pub_physics[key] == expected_val
    assert "sw_dn_direct_frac" not in pub_physics
    assert pub_physics["snow"] == 0
    assert pub_physics["snow_use"] == 1


@pytest.mark.parametrize("route", ["publication", "pipeline"])
def test_pr2b_dimension_repair_preserves_migrated_ohmincqf_and_spartacus_storage(
    tmp_path: Path, route: str
) -> None:
    """Post-migration dimension repair retains migrated ohm_inc_qf and readable selectors."""
    cfg = _load_sample()
    cfg["schema_version"] = "2026.6.dev24"
    expected_kdown = deepcopy(cfg["model"]["physics"]["kdown_split_method"])
    # Activate SPARTACUS so vertical_layers checks run with OHM storage_heat + migrated ohmincqf.
    cfg["model"]["physics"]["net_radiation"] = {"value": 1003}
    cfg["model"]["physics"]["storage_heat"] = {"value": 1}
    cfg["model"]["physics"]["ohmincqf"] = {"value": 0}
    cfg["sites"][0]["properties"]["vertical_layers"]["height"]["value"] = [0.0, 10.0]

    path = _clash_path(tmp_path, cfg)
    if route == "publication":
        _, document = engine.validate_for_publication(
            path, pipeline="ABC", forcing="off", continue_on_error=True
        )
        assert document is not None
        text = document.text
    else:
        orchestrator.run_pipeline(
            str(path), pipeline="A", forcing="off", continue_on_error=True
        )
        [updated] = tmp_path.glob("updated*.yml")
        text = updated.read_text(encoding="utf-8")

    published = yaml.safe_load(text)
    assert published["schema_version"] == CURRENT_SCHEMA_VERSION
    assert published["sites"][0]["properties"]["vertical_layers"]["height"]["value"] == [
        0.0,
        10.0,
        None,
        None,
    ]
    pub_physics = published["model"]["physics"]
    assert pub_physics["kdown_split_method"] == expected_kdown
    assert pub_physics["ohm_inc_qf"] == {"value": 0}
    assert "ohmincqf" not in pub_physics


@pytest.mark.parametrize(
    ("route", "selector"),
    [
        ("publication", "C"),
        ("publication", "ABC"),
        ("pipeline", "B"),
        ("pipeline", "C"),
        ("pipeline", "ABC"),
    ],
)
def test_pr2b_phase_b_and_abc_preserve_readable_physics_spellings(
    tmp_path: Path, route: str, selector: str
) -> None:
    """Phase B, C, and ABC publication preserve readable physics selectors and comments."""
    cfg = _load_sample()
    expected_physics = deepcopy(cfg["model"]["physics"])
    # Trigger a Phase C hourly profile key normalisation alongside Phase B/ABC.
    prof = cfg["sites"][0]["properties"]["anthropogenic_emissions"]["heat"]["ahprof_24hr"]["working_day"]
    expected_hour_1 = prof.pop("1")
    prof["01"] = expected_hour_1
    path = _clash_path(tmp_path, cfg)
    raw_text = path.read_text(encoding="utf-8").replace(
        "tstep: 300\n", "tstep: 300  # keep-phase-bc-comment\n", 1
    )
    path.write_text(raw_text, encoding="utf-8")

    if route == "publication":
        report, document = engine.validate_for_publication(
            path,
            pipeline=selector,
            forcing="off",
        )
        assert report.is_valid, report.errors
        assert document is not None
        text = document.text
    else:
        report = orchestrator.run_pipeline(
            str(path), pipeline=selector, forcing="off"
        )
        assert not report.has_errors, report.phases
        [updated] = tmp_path.glob("updated*.yml")
        text = updated.read_text(encoding="utf-8")

    assert "# keep-phase-bc-comment" in text
    published = yaml.safe_load(text)
    assert published["model"]["physics"] == expected_physics
    assert "ohm_inc_qf" not in published["model"]["physics"]
    assert "sw_dn_direct_frac" not in published["model"]["physics"]
    pub_working_day = published["sites"][0]["properties"]["anthropogenic_emissions"][
        "heat"
    ]["ahprof_24hr"]["working_day"]
    if "C" in selector:
        assert pub_working_day["1"] == expected_hour_1
        assert "01" not in pub_working_day
    if route == "publication" and selector == "ABC":
        # Revalidating previously published YAML must not duplicate the processor header.
        reval_path = tmp_path / "reval.yml"
        reval_path.write_text(text, encoding="utf-8")
        report2, doc2 = engine.validate_for_publication(
            reval_path, pipeline="ABC", forcing="off"
        )
        assert report2.is_valid, report2.errors
        assert doc2 is not None
        assert doc2.text.count("# Updated YAML") == 1
        assert "# keep-phase-bc-comment" in doc2.text
