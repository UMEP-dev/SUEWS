"""Guard tests for the single field-name ledger (#2690).

Verifies the ledger-consumer retirement scope of #2690:

1. No old-to-new field-name mapping literal exists outside ``field_names.tsv`` /
   ``field_names.py``, and ``field_renames.py`` is gone and unimported.
2. Every consumer view derived from the ledger matches the ledger.
"""

from __future__ import annotations

import ast
from collections import Counter
import importlib.util
from itertools import combinations
from pathlib import Path
import sys

import pandas as pd
import pytest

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
from supy.data_model.validation.core.yaml_helpers import get_value_safe
from supy.data_model.validation.pipeline import structure_checks
from supy.data_model.validation.rules.typed_view import PhysicsView
from supy.util.converter import yaml_upgrade as yu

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
