"""Tests for check_schema_version_bump.py and export_yaml_schema.py in scripts/lint."""

from __future__ import annotations

import importlib.util
import os
from pathlib import Path
import shutil
import subprocess
import sys
from types import ModuleType, SimpleNamespace

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-SCHEMA", "C-TOOLING")]

SCRIPTS = Path(__file__).resolve().parents[2] / "scripts"
if str(SCRIPTS / "lint") not in sys.path:
    sys.path.insert(0, str(SCRIPTS / "lint"))


def _load(name: str) -> ModuleType:
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / f"lint/{name}.py")
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


audit = _load("check_schema_version_bump")
exporter = _load("export_yaml_schema")

PACKAGE = "src/supy/__init__.py"
VERSION = "src/supy/data_model/configuration/version.py"
CORE = "src/supy/data_model/core/__init__.py"
FAMILIES = "src/supy/data_model/core/physics_families.py"
GUIDE = "docs/source/inputs/transition_guide.rst"

MODEL = '''
from typing import Literal

from pydantic import BaseModel, ConfigDict, Field


class Lai(BaseModel):
    """Leaf area index."""

    model_config = ConfigDict(
        extra="forbid",
        json_schema_extra=lambda schema: schema.pop("additionalProperties", None),
    )

    lai_max: float = Field(
        default=5.5,
        ge=0,
        description="Full leaf-on value",
        json_schema_extra={"unit": "m2 m-2", "read_when": {"any_of": []}},
    )
    lai_type: Literal["old", "new"] = "old"


class Snow(BaseModel):
    depth: float = Field(
        default=0.1,
        json_schema_extra={
            "conditional_unit": {
                "selector_field": "kind",
                "cases": {"1": {"unit": "m", "note": "fresh"}, "2": {"unit": "kg m-2"}},
            }
        },
    )
    albedo: float = 0.7


class SUEWSConfig(BaseModel):
    name: str
    trees: list[Lai]
    snow: Snow = Field(default_factory=lambda: Snow(depth=0.3))
    title: str | None = None
'''


def _statements(
    source: str, public_names: dict[str, dict[str, str]] | None = None
) -> dict[str, list[str]]:
    """Return what the export says about the schema that `source` defines."""
    namespace: dict = {}
    exec(compile(source, "model", "exec", dont_inherit=True), namespace)
    schema = namespace["SUEWSConfig"].model_json_schema(
        schema_generator=exporter.Schema
    )
    return exporter.statements(schema, public_names or {})


def _changed_paths(old: str, new: str) -> list[str]:
    """Return the paths that the audit reports between two versions of a model."""
    report = audit._differences(_statements(old), _statements(new))
    return [line for line in report.splitlines() if not line.startswith("  ")]


@pytest.mark.parametrize(
    ("old", "new"),
    [
        pytest.param("Leaf area index.", "LAI of one tree.", id="docstring"),
        pytest.param("Full leaf-on value", "Largest value", id="description"),
        pytest.param('{"any_of": []}', '{"any_of": [[]]}', id="read-condition"),
        pytest.param('"note": "fresh"', '"note": "new"', id="note-on-a-unit"),
        pytest.param("Lai", "LeafAreaIndex", id="class-name"),
        pytest.param(
            "name: str\n    trees: list[Lai]",
            "trees: list[Lai]\n    name: str",
            id="field-order",
        ),
        pytest.param('["old", "new"]', '["new", "old"]', id="option-order"),
        pytest.param("Snow(depth=0.3)", "Snow(depth=0.3, albedo=0.7)", id="factory"),
        pytest.param(
            "Field(default_factory=lambda: Snow(depth=0.3))",
            "Snow(depth=0.3)",
            id="no-factory",
        ),
    ],
)
def test_a_change_no_yaml_file_notices_is_no_difference(old: str, new: str) -> None:
    changed = MODEL.replace(old, new)
    assert changed != MODEL
    assert _changed_paths(MODEL, changed) == []


@pytest.mark.parametrize(
    ("old", "new", "paths"),
    [
        pytest.param(
            "lai_max", "lai_peak", ["trees.lai_max", "trees.lai_peak"], id="renamed"
        ),
        pytest.param("title: str | None = None", "", ["title"], id="removed"),
        pytest.param("ge=0", "ge=1", ["trees.lai_max"], id="limit"),
        pytest.param("ge=0", "ge=0, gt=0", ["trees.lai_max"], id="new-limit-gt"),
        pytest.param("ge=0", "ge=0, le=9", ["trees.lai_max"], id="new-limit-le"),
        pytest.param("ge=0", "ge=0, lt=9", ["trees.lai_max"], id="new-limit-lt"),
        pytest.param("default=5.5", "default=6", ["trees.lai_max"], id="default"),
        pytest.param("depth=0.3", "depth=0.4", ["snow"], id="default-by-factory"),
        pytest.param("= 0.7", "= 0.8", ["snow.albedo"], id="default-a-factory-keeps"),
        pytest.param('"m2 m-2"', '"1"', ["trees.lai_max"], id="unit"),
        pytest.param('"kg m-2"', '"m"', ["snow.depth.kind=2"], id="unit-by-option"),
        pytest.param("lai_max: float", "lai_max: str", ["trees.lai_max"], id="type"),
        pytest.param('["old", "new"]', '["old"]', ["trees.lai_type"], id="option"),
        pytest.param(
            "str | None = None", "str", ["(top level)", "title"], id="required"
        ),
        pytest.param("title: str", "title: int", ["title"], id="type-in-a-union"),
        pytest.param("title: str", "title: str | int", ["title"], id="longer-union"),
        pytest.param('"forbid"', '"ignore"', ["trees"], id="unknown-keys"),
    ],
)
def test_a_change_a_yaml_file_notices_names_its_path(
    old: str, new: str, paths: list[str]
) -> None:
    changed = MODEL.replace(old, new)
    assert changed != MODEL
    assert _changed_paths(MODEL, changed) == paths


def test_a_field_that_goes_is_reported_without_its_subfields() -> None:
    changed = MODEL.replace("trees: list[Lai]", "")
    assert _changed_paths(MODEL, changed) == ["(top level)", "trees"]


@pytest.mark.parametrize("use", ["Lai", "Lai | None", "list[Lai]", "dict[str, Lai]"])
def test_a_definition_is_compared_wherever_a_field_uses_it(use: str) -> None:
    model = MODEL.replace("list[Lai]", use)
    assert _changed_paths(model, model.replace("ge=0", "ge=1")) == ["trees.lai_max"]


def test_paths_with_the_same_change_share_an_entry() -> None:
    old = {"a": ["1"], "b": ["1"], "c": ["1"]}
    new = {"a": ["2"], "b": ["2"], "c": ["3"]}
    assert audit._differences(old, new) == "a and 1 more\n  - 1\n  + 2\nc\n  - 1\n  + 3"


def test_a_long_line_is_cut_in_the_report() -> None:
    old = {"a": ["1" * 900], "b": ["1" * 900]}
    new = {"a": ["1" * 899 + "2"], "b": ["1" * 899 + "3"]}
    cut = ("1" * 298) + " ..."
    entry = f"\n  - {cut}\n  + {cut}"
    assert audit._differences(old, new) == f"a{entry}\nb{entry}"


def test_a_definition_the_audit_would_not_compare_is_an_error() -> None:
    """A keyword that holds definitions must be followed, not compared by name."""
    source = MODEL.replace("list[Lai]", "tuple[Lai, int]")
    with pytest.raises(ValueError, match="trees: a definition behind an unknown"):
        _statements(source)


def test_a_path_uses_the_public_name_of_a_field() -> None:
    paths = _statements(MODEL, {"Lai": {"lai_max": "maximum"}})
    assert "trees.maximum" in paths
    assert "trees.lai_max" not in paths


def test_option_names_come_with_their_codes() -> None:
    families = SimpleNamespace(
        PHYSICS_ENUM_FIELDS=("emissions",),
        PHYSICS_FAMILIES={"emissions": {"simple": frozenset({8, 1})}},
        REFUSED_CODES={"storage_heat": (3, 4)},
        _PHYSICS_NAME_SPECS={"emissions": [(1, "l11", ()), (2, "j11", ())]},
        accepted_physics_names=lambda field: ("l11", "j11"),
        resolve_scalar_name=lambda field, name: {"l11": 1, "j11": 2}[name],
    )
    orthogonal = SimpleNamespace(
        _NARP_CODES={("air", "zenith"): 300},
        _QF_KEYS=("include_qf", "ohm_inc_qf"),
        _MISSING=object(),
        known_spellings=len,
    )
    written = SimpleNamespace(
        _PHYSICS_NAME_SPECS=families._PHYSICS_NAME_SPECS,
        _FRACTION="sw_dn_direct_frac",
        WRITTEN_FORMS={"net_radiation": {300: {"narp": {"ldown": "air"}}, 0: "off"}},
    )
    assert exporter.option_names(families, orthogonal, written) == {
        "option names of emissions": ["j11: 2", "l11: 1"],
        "PHYSICS_FAMILIES": ["emissions: simple: [1, 8]"],
        "REFUSED_CODES": ["storage_heat: [3, 4]"],
        "_NARP_CODES": ["('air', 'zenith'): 300"],
        "_QF_KEYS": ['["include_qf", "ohm_inc_qf"]'],
        "_FRACTION": ['"sw_dn_direct_frac"'],
        "WRITTEN_FORMS": [
            'net_radiation: 0: "off"',
            'net_radiation: 300: narp: ldown: "air"',
        ],
    }


def test_the_schema_of_this_repository_can_be_exported() -> None:
    export = audit._export(SCRIPTS.parent)
    assert {
        "model.physics.emissions",
        "option names of emissions",
        "WRITTEN_FORMS",
    } <= export.keys()


@pytest.fixture
def repo(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Path:
    """Return a repository on branch `feature`, one commit after `master`."""
    monkeypatch.chdir(tmp_path)
    for name, value in {
        "GIT_AUTHOR_NAME": "test",
        "GIT_AUTHOR_EMAIL": "test@example.com",
        "GIT_COMMITTER_NAME": "test",
        "GIT_COMMITTER_EMAIL": "test@example.com",
    }.items():
        monkeypatch.setenv(name, value)
    core = Path(CORE).parent
    for path, text in {
        PACKAGE: 'DEPTH = 0.3\nprint("What a module prints is no schema.")\n',
        "src/supy/data_model/__init__.py": "",
        VERSION: 'CURRENT_SCHEMA_VERSION = "1"\n',
        CORE: f"from supy import DEPTH\n{MODEL.replace('depth=0.3', 'depth=DEPTH')}",
        FAMILIES: (
            'PHYSICS_ENUM_FIELDS = ("snow_use",)\n'
            "PHYSICS_FAMILIES = REFUSED_CODES = {}\n"
            'NAMES = {"disabled": 0, "enabled": 1}\n'
            "def accepted_physics_names(field):\n"
            "    return tuple(NAMES)\n"
            "def resolve_scalar_name(field, name):\n"
            "    return NAMES[name]\n"
        ),
        f"{core}/physics_orthogonal.py": "",
        f"{core}/physics_written.py": "",
        f"{core}/field_names.py": (
            "def owners():\n"
            '    return ("Lai",)\n'
            "def public_aliases(owner):\n"
            '    return {"maximum": "lai_max"}\n'
        ),
        GUIDE: "Migrations\n",
    }.items():
        Path(path).parent.mkdir(parents=True, exist_ok=True)
        Path(path).write_text(text, encoding="utf-8")
    _git("init", "-q")
    _git("symbolic-ref", "HEAD", "refs/heads/master")
    _commit("base")
    _git("checkout", "-qb", "feature")
    return tmp_path


def _git(*args: str) -> None:
    subprocess.run(["git", *args], check=True, capture_output=True)


def _commit(message: str) -> None:
    _git("add", "-A")
    _git("commit", "-qm", message)


def _replace(path: str, old: str, new: str) -> None:
    text = Path(path).read_text(encoding="utf-8")
    assert old in text
    Path(path).write_text(text.replace(old, new), encoding="utf-8")


@pytest.mark.parametrize("guide", [GUIDE, "dev-ref/schema/schema_versioning.rst"])
def test_a_schema_change_needs_a_bump_and_a_bump_needs_a_guide_entry(
    repo: Path, capsys: pytest.CaptureFixture[str], guide: str
) -> None:
    _replace(CORE, "Full leaf-on value", "Largest value")
    _commit("reword a description")
    assert audit.main(["--base", "master"]) == 0

    _replace(CORE, "ge=0", "ge=1")
    _commit("raise a limit")
    assert audit.main(["--base", "master"]) == 1
    error = capsys.readouterr().err
    assert "CURRENT_SCHEMA_VERSION is still '1'" in error
    assert "trees.maximum\n" in error

    _replace(VERSION, '"1"', '"2"')
    _commit("bump")
    assert audit.main(["--base", "master"]) == 1
    assert "moved from '1' to '2'" in capsys.readouterr().err

    Path(guide).parent.mkdir(parents=True, exist_ok=True)
    Path(guide).write_text("From 1 to 2\n", encoding="utf-8")
    _commit("describe the migration")
    assert audit.main(["--base", "master"]) == 0


def test_two_edits_within_a_second_are_both_seen(repo: Path) -> None:
    """Python's bytecode cache knows a file only by its size and that second."""
    _replace(CORE, "Full leaf-on value", "Largest value")
    written = Path(CORE).stat().st_mtime
    assert audit.main(["--base", "master"]) == 0

    _replace(CORE, "ge=0", "ge=1")
    os.utime(CORE, (written, written))
    assert audit.main(["--base", "master"]) == 1


def test_the_code_of_an_option_name_is_part_of_the_schema(
    repo: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    _replace(FAMILIES, '"enabled": 1', '"enabled": 2')
    assert audit.main(["--base", "master"]) == 1
    error = capsys.readouterr().err
    assert "option names of snow_use\n  - enabled: 1\n  + enabled: 2\n" in error


def test_a_bump_on_master_after_the_branch_point_is_not_this_branch_s(
    repo: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    _replace(CORE, "ge=0", "ge=1")
    _commit("raise a limit")
    _git("checkout", "-q", "master")
    _replace(VERSION, '"1"', '"2"')
    _commit("bump on master")
    _git("checkout", "-q", "feature")
    assert audit.main(["--base", "master"]) == 1
    assert "CURRENT_SCHEMA_VERSION is still '1'" in capsys.readouterr().err


@pytest.mark.parametrize(
    ("path", "old", "new", "error"),
    [
        (CORE, "from pydantic", "from pydantics", "No module named 'pydantics'"),
        (VERSION, '"1"', "str(1)", "malformed node"),
        (VERSION, "= ", "= = ", "invalid syntax"),
        (VERSION, "CURRENT_SCHEMA_VERSION", "V", "could not read CURRENT_SCHEMA"),
    ],
)
def test_a_tree_that_cannot_be_read_is_not_a_pass(
    repo: Path,
    capsys: pytest.CaptureFixture[str],
    path: str,
    old: str,
    new: str,
    error: str,
) -> None:
    _replace(path, old, new)
    assert audit.main(["--base", "master"]) == 2
    assert error in capsys.readouterr().err


def test_a_module_that_leaves_the_package_is_not_a_pass(
    repo: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    _git("mv", FAMILIES, "physics_families.py")
    assert audit.main(["--base", "master"]) == 2
    assert "add the label 0-ci:schema-audit-ok" in capsys.readouterr().err


def test_a_version_file_missing_on_either_side_is_not_a_pass(repo: Path) -> None:
    version = Path(VERSION).read_text(encoding="utf-8")
    Path(VERSION).unlink()
    assert audit.main(["--base", "master"]) == 2

    _commit("remove the version")
    Path(VERSION).write_text(version, encoding="utf-8")
    assert audit.main(["--base", "HEAD"]) == 2


def test_an_error_in_the_base_says_so(
    repo: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    _replace(CORE, "from pydantic", "from pydantics")
    _commit("break the model")
    _replace(CORE, "from pydantics", "from pydantic")
    assert audit.main(["--base", "HEAD"]) == 2
    assert "/base-" in capsys.readouterr().err


def test_the_command_works_from_any_directory_of_the_repository(repo: Path) -> None:
    _replace(PACKAGE, "0.3", "0.4")
    for name in ("lint", "suews"):
        shutil.copytree(SCRIPTS / name, repo / "scripts" / name)
    script = repo / "scripts/lint/check_schema_version_bump.py"
    result = subprocess.run(
        [sys.executable, str(script), "--base", "master"],
        cwd=repo / "src",
        check=False,
        capture_output=True,
        text=True,
    )
    assert result.returncode == 1, result.stderr
    assert "\nsnow\n" in result.stderr
