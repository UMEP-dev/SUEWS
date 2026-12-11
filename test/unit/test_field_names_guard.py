"""Guard tests for the single field-name ledger (#2690).

Verifies all four completion criteria on #2690:

1. No old-to-new field-name mapping literal exists outside ``field_names.tsv`` /
   ``field_names.py``, and ``field_renames.py`` is gone and unimported.
2. Every consumer view derived from the ledger matches the ledger.
3. Every public route applies the ledger views once per invocation (observed via
   ``sys.setprofile`` without patching the system under test).
4. For every clash and legacy spelling, the published updated YAML keeps the
   exact spelling(s) named by the validation report.
"""

from __future__ import annotations

import ast
from collections import Counter
from contextlib import contextmanager
from copy import deepcopy
import importlib.util
from itertools import combinations
import json
from pathlib import Path
import sys
from typing import Iterator

from click.testing import CliRunner
import pytest
import yaml

from supy._env import trv_supy_module
from supy.cmd.validate_config import cli as validate_cli, validate_single_file
from supy.data_model import doc_utils
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION
from supy.data_model.core import (
    config as cfg_mod,
    df_column_renames as df_renames,
    field_names as fn,
    physics_families as pf,
    profile as prof_mod,
    site as site_mod,
)
from supy.data_model.validation import engine, validate_config
from supy.data_model.validation.pipeline import structure_checks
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
_SAMPLE_CONFIG = trv_supy_module / "sample_data" / "sample_config.yml"
_RELEASE_2026_4 = _REPO_ROOT / "test" / "fixtures" / "release_configs" / "2026.4.3.yml"


# ---------------------------------------------------------------------------
# Guard 1: No old-to-new field-name mapping outside the ledger
# ---------------------------------------------------------------------------


def _ledger_rename_pairs() -> set[tuple[str, str]]:
    """Return every (old, new) and (new, old) pair recorded in ``field_names.tsv``."""
    pairs: set[tuple[str, str]] = set()
    for event in fn.EVENTS:
        if event.kind not in {"rename", "alias", "accept", "fold"}:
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
                target.id: _str_literal(stmt.value.args[0])
                for stmt in ast.walk(node)
                if isinstance(stmt, ast.Assign)
                and isinstance(stmt.value, ast.Call)
                and isinstance(stmt.value.func, ast.Attribute)
                and stmt.value.func.attr == "pop"
                and stmt.value.args
                for target in stmt.targets
                if isinstance(target, ast.Name)
            }
            for stmt in ast.walk(node):
                if not isinstance(stmt, ast.Assign) or not isinstance(
                    stmt.value, ast.Name
                ):
                    continue
                old = popped.get(stmt.value.id)
                for target in stmt.targets:
                    if not isinstance(target, ast.Subscript):
                        continue
                    leaf = _str_literal(target.slice)
                    found.extend(
                        (stmt.lineno, old, event.new)
                        for event in fn.EVENTS
                        if event.kind == "fold"
                        and event.old == old
                        and event.new.rsplit(".", 1)[-1] == leaf
                    )
            literals = {_str_literal(sub) for sub in ast.walk(node)}
            found.extend(
                (node.lineno, old, new)
                for old, new in fold_pairs
                if old in literals and new in literals
            )
    return found


def _extract_string_pairs(source: str, filename: str) -> list[tuple[int, str, str]]:
    """Return ``(lineno, left, right)`` for every AST mapping shape in *source*.

    Inspect literal groups recursively as well as attribute-to-string mappings.

    Attribute mapping shapes:
    1. Dict literals ``{"old": "new"}`` (string-to-string).
    2. Dict literals ``{"old": <expr referencing .new or "new">}``.
    3. 2-element tuple/list literals ``("old", "new")`` or ``("old", <expr referencing .new>)``.
    4. Calls pairing an attribute access argument with a string literal argument.
    5. Assignments ``obj.<field> = <expr referencing "legacy">``.
    """
    found: list[tuple[int, str, str]] = []
    tree = ast.parse(source, filename=filename)
    query_literals = _ledger_query_literal_ids(tree)
    for node in ast.walk(tree):
        if isinstance(
            node, (ast.Call, ast.Tuple, ast.List, ast.Set, ast.BoolOp, ast.IfExp)
        ):
            strings = sorted({
                sub.value
                for sub in ast.walk(node)
                if isinstance(sub, ast.Constant)
                and isinstance(sub.value, str)
                and id(sub) not in query_literals
                and len(sub.value) < 80
                and not any(c.isspace() for c in sub.value)
            })
            found.extend(
                (node.lineno, left, right) for left, right in combinations(strings, 2)
            )
        if isinstance(node, ast.Dict):
            for key, value in zip(node.keys, node.values):
                left = _str_literal(key)
                if not left or value is None:
                    continue
                right = _str_literal(value)
                if right is not None:
                    if left != right:
                        found.append((key.lineno, left, right))
                else:
                    for sub in ast.walk(value):
                        if isinstance(sub, ast.Attribute) and sub.attr != left:
                            found.append((key.lineno, left, sub.attr))
                        else:
                            sub_str = _str_literal(sub)
                            if sub_str and sub_str != left:
                                found.append((key.lineno, left, sub_str))
        elif isinstance(node, (ast.Tuple, ast.List)) and len(node.elts) == 2:
            first, second = node.elts
            left = _str_literal(first)
            right = _str_literal(second)
            if left and right:
                if left != right:
                    found.append((node.lineno, left, right))
            elif left:
                for sub in ast.walk(second):
                    if isinstance(sub, ast.Attribute) and sub.attr != left:
                        found.append((node.lineno, left, sub.attr))
            elif right:
                for sub in ast.walk(first):
                    if isinstance(sub, ast.Attribute) and sub.attr != right:
                        found.append((node.lineno, sub.attr, right))
        elif isinstance(node, ast.Call):
            attrs = [
                sub.attr
                for arg in node.args
                for sub in ast.walk(arg)
                if isinstance(sub, ast.Attribute)
            ]
            strs = [
                sub.value
                for arg in node.args
                for sub in ast.walk(arg)
                if isinstance(sub, ast.Constant) and isinstance(sub.value, str)
            ]
            for attr in attrs:
                for text in strs:
                    if attr != text:
                        found.append((node.lineno, attr, text))
        elif isinstance(node, ast.Assign):
            target_attrs = [
                target.attr
                for target in node.targets
                if isinstance(target, ast.Attribute)
            ]
            target_attrs.extend(
                value
                for target in node.targets
                if isinstance(target, ast.Subscript)
                and (value := _str_literal(target.slice)) is not None
            )
            if target_attrs:
                strs = [
                    sub.value
                    for sub in ast.walk(node.value)
                    if isinstance(sub, ast.Constant) and isinstance(sub.value, str)
                ]
                for attr in target_attrs:
                    for text in strs:
                        if attr != text:
                            found.append((node.lineno, attr, text))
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
    for root in roots:
        if not root.exists():
            continue
        for py_file in sorted(root.rglob("*.py")):
            tree = ast.parse(
                py_file.read_text(encoding="utf-8"), filename=str(py_file)
            )
            for node in ast.walk(tree):
                if isinstance(node, ast.ImportFrom) and (node.module or "").endswith(
                    "field_renames"
                ):
                    importers.append(
                        f"{py_file.relative_to(_REPO_ROOT)}:{node.lineno}"
                    )
                elif isinstance(node, ast.Import):
                    for alias in node.names:
                        if alias.name.endswith("field_renames"):
                            importers.append(
                                f"{py_file.relative_to(_REPO_ROOT)}:{node.lineno}"
                            )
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
            if (left, right) in ledger_pairs and (
                rel,
                left,
                right,
            ) not in allowed_non_renames:
                violations.append(f"{rel}:{lineno}: ({left!r}, {right!r})")

    assert violations == [], (
        "Old-to-new field-name mapping literal found outside field_names.tsv:\n"
        + "\n".join(violations)
    )


def test_df_state_methods_contain_no_legacy_bridge_column_literals() -> None:
    """Every source module derives legacy bridge names; non-bridge uses are explicit."""
    legacy_bridge_cols = {
        old for old, new in fn.bridge_renames(None).items() if old != new
    }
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
    exception_counts: Counter = Counter()
    violations: list[str] = []
    for py_file in sorted(_SRC_SUPY.rglob("*.py")):
        rel = py_file.relative_to(_REPO_ROOT).as_posix()
        if rel == "src/supy/data_model/core/field_names.py":
            continue
        tree = ast.parse(py_file.read_text(encoding="utf-8"), filename=rel)
        for node in ast.walk(tree):
            literal = _str_literal(node)
            exception = (py_file.relative_to(_SRC_SUPY).as_posix(), literal)
            if exception in exceptions:
                exception_counts[exception] += 1
            if (
                literal in legacy_bridge_cols
                and (py_file.relative_to(_SRC_SUPY).as_posix(), literal)
                not in exceptions
            ):
                violations.append(f"{rel}:{node.lineno}: {literal!r}")
    assert exception_counts == Counter(dict.fromkeys(exceptions, 1))
    assert violations == [], (
        "Hardcoded legacy bridge column literal in df_state method:\n"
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
    assert pf.PHYSICS_PUBLIC_KEY_ALIASES == fn.public_aliases(
        "ModelPhysics", own_only=True
    )
    assert pf.STEBBS_PUBLIC_KEY_ALIASES == fn.public_aliases(
        "StebbsPhysics", own_only=True
    )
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
    assert site_mod.ArchetypeProperties._ARCHETYPE_LEGACY_COL_NAMES == {
        new: old
        for old, new in fn.bridge_renames(
            "ArchetypeProperties", own_only=True
        ).items()
    }
    assert site_mod.StebbsProperties._STEBBS_LEGACY_COL_NAMES == {
        new: old
        for old, new in fn.bridge_renames("StebbsProperties", own_only=True).items()
    }

    # 4. Config soil selector and soil-observation legacy key lists
    assert cfg_mod._LEGACY_SOIL_SELECTORS == tuple(
        sorted(
            old
            for old, current in fn.unguarded_renames(
                "ModelPhysics", own_only=True
            ).items()
            if current == "soil_moisture"
        )
    )
    assert set(cfg_mod._LEGACY_SOIL_SELECTORS) == {
        "soil_moisture_deficit",
        "smdmethod",
        "smd_method",
    }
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
    assert doc_utils._LEGACY_NAME_BY_MODEL == expected_doc_legacy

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
    assert tp_mod._ALL_RENAMES == all_unguarded

    # 7. Converter loader tables match ledger unguarded renames per class
    loader_tables = yu._loader_rename_tables()
    assert set(loader_tables) <= set(fn.owners())

    # 8. MCP knowledge lookup matches ledger bridge_renames(None) when installed
    if importlib.util.find_spec("suews_mcp.tools.knowledge") is not None:
        from suews_mcp.tools import knowledge as mcp_knowledge

        mcp_knowledge._field_renames.cache_clear()
        assert mcp_knowledge._field_renames() == fn.bridge_renames(None)


# ---------------------------------------------------------------------------
# Guard 3: Each public route applies the ledger views once
# ---------------------------------------------------------------------------


@contextmanager
def _profile_calls(
    *targets: object,
) -> Iterator[Counter[object]]:
    """Count invocations of *targets* using ``sys.setprofile`` (zero patching)."""
    code_to_target = {fn_obj.__code__: fn_obj for fn_obj in targets}
    counts: Counter[object] = Counter()
    previous = sys.getprofile()

    def _tracer(frame, event, _arg):
        if event == "call":
            target = code_to_target.get(frame.f_code)
            if target is not None:
                counts[target] += 1

    sys.setprofile(_tracer)
    try:
        yield counts
    finally:
        sys.setprofile(previous)


def test_public_routes_apply_ledger_views_once(tmp_path: Path) -> None:
    """Every public route runs clash detection / conversion / normalise once."""
    older_path = tmp_path / "older.yml"
    older_path.write_text(_RELEASE_2026_4.read_text(encoding="utf-8"), encoding="utf-8")
    current_path = tmp_path / "current.yml"
    current_path.write_text(_SAMPLE_CONFIG.read_text(encoding="utf-8"), encoding="utf-8")

    targets = (
        fn.find_spelling_clashes,
        engine.find_spelling_clashes,
        yu.migrate_document,
        yu._migrate_2026_6_dev24_to_2026_6_dev25,
    )

    # 1. Converter route (suews convert / upgrade_yaml)
    converted_out = tmp_path / "converted.yml"
    with _profile_calls(*targets) as counts:
        yu.upgrade_yaml(older_path, converted_out, from_ver="2026.4.3")
    assert counts[fn.find_spelling_clashes] == 1
    assert counts[yu.migrate_document] == 1

    # Use a labelled 2026.6.dev24 file for auto-detected older-schema routes
    labelled_older_doc = deepcopy(_load_sample())
    labelled_older_doc["schema_version"] = "2026.6.dev24"
    labelled_older_doc["model"]["physics"]["netradiationmethod"] = (
        labelled_older_doc["model"]["physics"].pop("net_radiation")
    )
    labelled_older_path = tmp_path / "older_dev24.yml"
    labelled_older_path.write_text(
        yaml.safe_dump(labelled_older_doc, sort_keys=False), encoding="utf-8"
    )

    # 2. Loader route (SUEWSConfig.from_yaml on older labelled config)
    with _profile_calls(*targets) as counts:
        cfg_mod.SUEWSConfig.from_yaml(str(labelled_older_path))
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 1
    assert counts[yu.migrate_document] == 0

    # 3. Validation library route (validate_config on older labelled config)
    with _profile_calls(*targets) as counts:
        validate_config(str(labelled_older_path))
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 1
    assert counts[engine.find_spelling_clashes] == 1
    assert counts[fn.find_spelling_clashes] == 1

    # 4. Validation library route (validate_config on current config)
    with _profile_calls(*targets) as counts:
        validate_config(str(current_path))
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 0
    assert counts[engine.find_spelling_clashes] == 1
    assert counts[fn.find_spelling_clashes] == 1
    assert counts[yu.migrate_document] == 0

    # 5. CLI dry-run route (suews validate --dry-run)
    with _profile_calls(*targets) as counts:
        result = CliRunner().invoke(
            validate_cli, ["--dry-run", "--format", "json", str(labelled_older_path)]
        )
    assert result.exit_code == 0, result.output
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 1
    assert counts[engine.find_spelling_clashes] == 1
    assert counts[fn.find_spelling_clashes] == 1

    # 6. CLI full route (suews validate --forcing off --format json)
    cli_current_dir = tmp_path / "cli_current"
    cli_current_dir.mkdir()
    cli_current_path = cli_current_dir / "current.yml"
    cli_current_path.write_text(
        _SAMPLE_CONFIG.read_text(encoding="utf-8"), encoding="utf-8"
    )
    with _profile_calls(*targets) as counts:
        result = CliRunner().invoke(
            validate_cli,
            ["--forcing", "off", "--format", "json", str(cli_current_path)],
        )
    assert result.exit_code == 0, result.output
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 0
    assert counts[engine.find_spelling_clashes] == 1
    assert counts[fn.find_spelling_clashes] == 1
    assert counts[yu.migrate_document] == 0

    # 7. CLI single-file helper (validate_single_file)
    with _profile_calls(*targets) as counts:
        is_valid, _errors = validate_single_file(current_path, {})
    assert is_valid is True
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 0
    assert counts[engine.find_spelling_clashes] == 1
    assert counts[fn.find_spelling_clashes] == 1
    assert counts[yu.migrate_document] == 0

    # 8. Validation library published route (validate_config(..., write_outputs=True))
    pub_older_dir = tmp_path / "pub_older"
    pub_older_dir.mkdir()
    pub_older_path = pub_older_dir / "older_dev24.yml"
    pub_older_path.write_text(
        yaml.safe_dump(labelled_older_doc, sort_keys=False), encoding="utf-8"
    )
    with _profile_calls(*targets) as counts:
        pub_report = validate_config(str(pub_older_path), write_outputs=True)
    assert pub_report.is_valid is True
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 1
    assert counts[engine.find_spelling_clashes] == 1
    assert counts[fn.find_spelling_clashes] == 1
    assert counts[yu.migrate_document] == 0

    for selector in ("A", "B", "C", "AB", "AC", "BC"):
        with _profile_calls(*targets) as counts, pytest.warns(DeprecationWarning):
            report = validate_config(
                labelled_older_path, pipeline=selector, write_outputs=True
            )
        assert report.is_valid
        assert sum(
            i.code.endswith(".PIPELINE.SCHEMA_CONVERTED")
            for phase in report.phases
            for i in phase.issues
        ) == 1
        assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 1
        assert counts[fn.find_spelling_clashes] == 1

    # 9. CLI --stop-on-error on current config
    cli_stop_dir = tmp_path / "cli_stop_current"
    cli_stop_dir.mkdir()
    cli_stop_path = cli_stop_dir / "current.yml"
    cli_stop_path.write_text(
        _SAMPLE_CONFIG.read_text(encoding="utf-8"), encoding="utf-8"
    )
    with _profile_calls(*targets) as counts:
        result = CliRunner().invoke(
            validate_cli,
            [
                "--stop-on-error",
                "--forcing",
                "off",
                "--format",
                "json",
                str(cli_stop_path),
            ],
        )
    assert result.exit_code == 0, result.output
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 0
    assert counts[engine.find_spelling_clashes] == 1
    assert counts[fn.find_spelling_clashes] == 1
    assert counts[yu.migrate_document] == 0

    # 10. CLI --stop-on-error on older labelled config
    cli_stop_older_dir = tmp_path / "cli_stop_older"
    cli_stop_older_dir.mkdir()
    cli_stop_older_path = cli_stop_older_dir / "older_dev24.yml"
    cli_stop_older_path.write_text(
        yaml.safe_dump(labelled_older_doc, sort_keys=False), encoding="utf-8"
    )
    with _profile_calls(*targets) as counts:
        result = CliRunner().invoke(
            validate_cli,
            [
                "--stop-on-error",
                "--forcing",
                "off",
                "--format",
                "json",
                str(cli_stop_older_path),
            ],
        )
    assert result.exit_code == 0, result.output
    assert counts[yu._migrate_2026_6_dev24_to_2026_6_dev25] == 1
    assert counts[engine.find_spelling_clashes] == 1
    assert counts[fn.find_spelling_clashes] == 1
    assert counts[yu.migrate_document] == 0


# ---------------------------------------------------------------------------
# Guard 4: Published updated YAML keeps every spelling the report names
# ---------------------------------------------------------------------------


def _load_sample() -> dict:
    return yaml.safe_load(_SAMPLE_CONFIG.read_text(encoding="utf-8"))


@pytest.mark.parametrize(
    "case_name, mutator, expect_clash_code, expected_report_tokens, expected_yaml_check",
    [
        (
            "public_vs_internal_clash",
            lambda cfg: cfg["model"]["physics"].update({"snow": 0, "snow_use": 1}),
            True,
            ("snow", "snow_use"),
            lambda doc: "snow" in doc["model"]["physics"]
            and "snow_use" in doc["model"]["physics"],
        ),
        (
            "legacy_vs_current_physics_clash",
            lambda cfg: cfg["model"]["physics"].update(
                {"netradiationmethod": 3, "net_radiation": 3}
            ),
            True,
            ("netradiationmethod", "net_radiation"),
            lambda doc: "netradiationmethod" in doc["model"]["physics"]
            and "net_radiation" in doc["model"]["physics"],
        ),
        (
            "legacy_vs_current_archetype_clash",
            lambda cfg: cfg["sites"][0]["properties"]["building_archetype"].update(
                {"WallextThickness": {"value": 0.2}, "thickness_wall_outer": {"value": 0.3}}
            ),
            True,
            ("WallextThickness", "thickness_wall_outer"),
            lambda doc: "WallextThickness"
            in doc["sites"][0]["properties"]["building_archetype"]
            and "thickness_wall_outer"
            in doc["sites"][0]["properties"]["building_archetype"],
        ),
        (
            "flat_vs_nested_fold_clash",
            lambda cfg: cfg["model"]["control"].update(
                {"forcing_file": "legacy.txt", "forcing": {"file": "current.txt"}}
            ),
            True,
            ("forcing_file", "forcing.file"),
            lambda doc: "forcing_file" in doc["model"]["control"]
            and "file" in doc["model"]["control"]["forcing"],
        ),
        (
            "legacy_spelling_in_current_schema",
            lambda cfg: cfg["model"]["physics"].update(
                {"netradiationmethod": cfg["model"]["physics"].pop("net_radiation")}
            ),
            False,
            ("netradiationmethod", "Missing parameter: model.physics.net_radiation"),
            lambda doc: doc["model"]["physics"].get("netradiationmethod")
            == {"narp": {"ldown": "air"}}
            and doc["model"]["physics"].get("net_radiation") == {"value": None},
        ),
        (
            "retired_legacy_spelling_in_current_schema",
            lambda cfg: cfg["sites"][0]["properties"]["building_archetype"].update(
                {"BuildingType": "Residential"}
            ),
            False,
            ("BuildingType",),
            lambda doc: doc["sites"][0]["properties"]["building_archetype"].get(
                "BuildingType"
            )
            == "Residential"
            and "building_type"
            not in doc["sites"][0]["properties"]["building_archetype"],
        ),
    ],
)
def test_published_updated_yaml_keeps_spellings_named_in_report(
    tmp_path: Path,
    case_name: str,
    mutator,
    expect_clash_code: bool,
    expected_report_tokens: tuple[str, ...],
    expected_yaml_check,
) -> None:
    """For every clash and legacy spelling, the published updated YAML agrees with the report."""
    cfg = deepcopy(_load_sample())
    assert cfg["schema_version"] == CURRENT_SCHEMA_VERSION
    mutator(cfg)
    case_dir = tmp_path / f"case_{case_name}"
    case_dir.mkdir()
    src_path = case_dir / f"{case_name}.yml"
    src_path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        validate_cli,
        ["--forcing", "off", "--format", "json", str(src_path)],
    )
    assert result.exit_code != 0, f"{case_name} unexpectedly passed: {result.output}"

    report_path = src_path.with_name(f"report_{src_path.stem}.txt")
    report_json_path = src_path.with_name(f"report_{src_path.stem}.json")
    updated_path = src_path.with_name(f"updated_{src_path.name}")
    assert report_path.exists(), (
        f"missing report file for {case_name}: {list(case_dir.iterdir())}"
    )
    assert report_json_path.exists(), (
        f"missing JSON report file for {case_name}: {list(case_dir.iterdir())}"
    )
    assert updated_path.exists(), (
        f"missing updated YAML for {case_name}: {list(case_dir.iterdir())}"
    )

    report_text = report_path.read_text(encoding="utf-8")
    for token in expected_report_tokens:
        assert token in report_text, (
            f"Expected {token!r} in validation report for {case_name}:\n{report_text}"
        )

    if expect_clash_code:
        report_json = json.loads(report_json_path.read_text(encoding="utf-8"))
        issue_codes = {
            issue.get("code")
            for phase in report_json.get("phases", [])
            for issue in phase.get("issues", [])
        }
        assert "A.PIPELINE.SPELLING_CLASH" in issue_codes, (
            f"Expected A.PIPELINE.SPELLING_CLASH for {case_name}: {issue_codes}"
        )

    published_doc = yaml.safe_load(updated_path.read_text(encoding="utf-8"))
    assert expected_yaml_check(published_doc), (
        f"Published updated YAML for {case_name} diverged from report spellings"
    )


@pytest.mark.parametrize("selector", [None, "A", "B", "C", "AB", "AC", "BC"])
def test_published_updated_yaml_writes_current_spelling_after_older_schema_conversion(
    tmp_path: Path,
    selector: str | None,
) -> None:
    """An older-labelled file is converted once at entry; the published YAML keeps the current spelling."""
    case_dir = tmp_path / "case_older"
    case_dir.mkdir()
    older_doc = deepcopy(_load_sample())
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
    base = deepcopy(_load_sample())
    base["model"]["physics"]["netradiationmethod"] = 3
    base["model"]["physics"]["net_radiation"] = 3

    # Library in-memory pipeline="A" and pipeline="B"
    mem_path = tmp_path / "clash_mem.yml"
    mem_path.write_text(yaml.safe_dump(base, sort_keys=False), encoding="utf-8")
    with pytest.warns(DeprecationWarning):
        rep_a = validate_config(mem_path, pipeline="A")
    assert any(i.code == "A.PIPELINE.SPELLING_CLASH" for i in rep_a.errors)

    with pytest.warns(DeprecationWarning):
        rep_b = validate_config(mem_path, pipeline="B")
    assert any(i.code == "B.PIPELINE.SPELLING_CLASH" for i in rep_b.errors)

    # CLI published -p A reports A.PIPELINE.SPELLING_CLASH and preserves both keys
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
    assert "A.PIPELINE.SPELLING_CLASH" in codes_a, codes_a
    updated_a = yaml.safe_load(
        path_a.with_name(f"updatedA_{path_a.name}").read_text(encoding="utf-8")
    )
    assert "netradiationmethod" in updated_a["model"]["physics"]
    assert "net_radiation" in updated_a["model"]["physics"]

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
    assert "B.PIPELINE.SPELLING_CLASH" in codes_b, codes_b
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
    for selector in ("B", "C", "BC"):
        with pytest.warns(DeprecationWarning):
            report = validate_config(mem_path, pipeline=selector, write_outputs=True)
        assert any(
            i.code == f"{selector[0]}.PIPELINE.SPELLING_CLASH" for i in report.errors
        )
        published = yaml.safe_load(
            mem_path.with_name(f"updated_{mem_path.name}").read_text(encoding="utf-8")
        )
        assert {"netradiationmethod", "net_radiation"} <= published["model"][
            "physics"
        ].keys()


@pytest.mark.parametrize("selector", ["A", "B", "C", "AB", "AC", "BC", "ABC"])
@pytest.mark.parametrize("keep_going", [False, True])
@pytest.mark.parametrize("snow", [0, 1])
@pytest.mark.parametrize("label", [CURRENT_SCHEMA_VERSION, "2026.5", "2026.6.dev24"])
@pytest.mark.parametrize("route", ["memory", "mapping", "staged", "cli"])
def test_policy_clashes_rank_raw_spellings_once(
    tmp_path, selector, keep_going, snow, label, route
):
    """All selectors judge policy on the public winner and retain clash evidence."""
    cfg = _load_sample()
    cfg["schema_version"] = label
    cfg["model"]["physics"].update(snow=snow, snow_use=1 - snow)
    path = tmp_path / "policy.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    targets = (engine.find_spelling_clashes, fn.find_spelling_clashes, yu.to_current_schema)
    with _profile_calls(*targets) as calls:
        if route == "cli":
            result = CliRunner().invoke(
                validate_cli,
                [
                    "--pipeline",
                    selector,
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
            assert "SPELLING_CLASH" in text, text
            restricted = (
                "RESTRICTED_FEATURE" in text
                or "experimental_features_restricted" in text
            )
            assert restricted == bool(snow), text
        else:
            with pytest.warns(DeprecationWarning):
                report = validate_config(
                    cfg if route == "mapping" else path,
                    pipeline=selector,
                    forcing="off",
                    continue_on_error=keep_going,
                    write_outputs=route == "staged",
                )
            issues = [i for phase in report.phases for i in phase.issues]
            assert sum(i.code.endswith("SPELLING_CLASH") for i in issues) == 1
            assert any(
                i.code == "MODE.PUBLIC.RESTRICTED_FEATURE" for i in issues
            ) == bool(snow)
            assert not any("SCHEMA_VERSION" in i.code for i in issues)
            if not snow or keep_going:
                assert "".join(p.phase for p in report.phases) == selector
    assert calls[engine.find_spelling_clashes] == 1
    assert calls[fn.find_spelling_clashes] <= 1
    assert calls[yu.to_current_schema] <= 1
    if route in {"staged", "cli"} and (keep_going or not snow):
        updated = list(tmp_path.glob("updated*.yml"))
        assert len(updated) == 1
        published = yaml.safe_load(updated[0].read_text(encoding="utf-8"))
        assert published["schema_version"] == CURRENT_SCHEMA_VERSION
        assert published["model"]["physics"]["snow"] == snow
        assert published["model"]["physics"]["snow_use"] == 1 - snow


@pytest.mark.parametrize("selector", ["A", "B", "C", "AB", "AC", "BC", "ABC"])
@pytest.mark.parametrize("label", ["2026.5", "2026.6.dev24"])
@pytest.mark.parametrize("kind", ["forcing", "emissions"])
@pytest.mark.parametrize("route", ["publication", "pipeline"])
def test_old_schema_clashes_survive_conversion_and_publication(
    tmp_path, selector, label, kind, route
):
    """Conversion keeps both reported spellings and runs once even for folded keys."""
    from supy.data_model.validation.pipeline.orchestrator import run_pipeline  # ruff: ignore[import-outside-top-level]

    cfg = _load_sample()
    cfg["schema_version"] = label
    if kind == "forcing":
        cfg["model"]["control"].update(
            forcing_file="loser.txt", forcing={"file": "winner.txt"}
        )
    else:
        cfg["model"]["physics"].update(emissions=0, emissions_method=1)
    path = tmp_path / "older.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    with _profile_calls(engine.find_spelling_clashes, yu.to_current_schema) as calls:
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
            text = document.text
        else:
            report = run_pipeline(
                str(path), pipeline=selector, forcing="off", continue_on_error=True
            )
            updated = list(tmp_path.glob("updated*.yml"))
            assert len(updated) == 1
            text = updated[0].read_text(encoding="utf-8")
    assert calls[engine.find_spelling_clashes] == 1
    assert calls[yu.to_current_schema] <= 1
    issues = [i for phase in report.phases for i in phase.issues]
    assert sum(i.code.endswith("SPELLING_CLASH") for i in issues) == 1
    assert not any("SCHEMA_VERSION" in i.code for i in issues)
    published = yaml.safe_load(text)
    assert published["schema_version"] == CURRENT_SCHEMA_VERSION
    if kind == "forcing":
        assert published["model"]["control"]["forcing_file"] == "loser.txt"
        assert published["model"]["control"]["forcing"]["file"] == "winner.txt"
    else:
        assert published["model"]["physics"]["emissions"] == 0
        assert published["model"]["physics"]["emissions_method"] == 1
