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
from pathlib import Path
import json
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


def _extract_string_pairs(source: str, filename: str) -> list[tuple[int, str, str]]:
    """Return ``(lineno, left, right)`` for every string-to-string dict/pair literal."""
    found: list[tuple[int, str, str]] = []
    tree = ast.parse(source, filename=filename)
    for node in ast.walk(tree):
        if isinstance(node, ast.Dict):
            for key, value in zip(node.keys, node.values):
                left, right = _str_literal(key), _str_literal(value)
                if left and right and left != right:
                    found.append((node.lineno, left, right))
        elif isinstance(node, (ast.Tuple, ast.List)) and len(node.elts) == 2:
            left, right = _str_literal(node.elts[0]), _str_literal(node.elts[1])
            if left and right and left != right:
                found.append((node.lineno, left, right))
    return found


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
    allowed_non_renames: dict[tuple[str, str, str], str] = {}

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


# ---------------------------------------------------------------------------
# Guard 2: Every derived view matches the ledger
# ---------------------------------------------------------------------------


def test_every_derived_view_matches_the_ledger() -> None:
    """Every reader view equals its derivation from ``field_names``."""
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


def test_published_updated_yaml_writes_current_spelling_after_older_schema_conversion(
    tmp_path: Path,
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

    result = CliRunner().invoke(
        validate_cli,
        ["--forcing", "off", "--format", "json", str(older_path)],
    )
    assert result.exit_code == 0, result.output

    updated_path = older_path.with_name(f"updated_{older_path.name}")
    assert updated_path.exists(), list(case_dir.iterdir())
    published_doc = yaml.safe_load(updated_path.read_text(encoding="utf-8"))
    assert published_doc["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "net_radiation" in published_doc["model"]["physics"]
    assert "netradiationmethod" not in published_doc["model"]["physics"]
