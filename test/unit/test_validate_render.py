"""The integer codes of ``suews validate --dry-run`` and ``validate_single_file``.

gh#2874 moves both routes onto the one producer, ``validate``. The envelope's
integer ``code`` and its ``code_name`` are what tools dispatch on, so every
case below pins the pairs each route gave before the move, together with the
finding's problem code (``issue_code``), and the exit status or validity.
"""

from __future__ import annotations

from importlib.resources import files
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.validate_config import cli, validate_single_file
from supy.data_model.validation import engine

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_SAMPLE = (files("supy") / "sample_data" / "sample_config.yml").read_text(
    encoding="utf-8"
)
_OLDER = (
    Path(__file__).parents[1] / "fixtures" / "release_configs" / "2026.6.5.yml"
).read_text(encoding="utf-8")
_OLDER_VERSION = "2026.5"
#: A saved schema small enough to say which keyword each case fails.
_SMALL_SCHEMA = {
    "type": "object",
    "required": ["model"],
    "additionalProperties": False,
    "properties": {
        "model": {"type": "object"},
        "sites": {"type": "array"},
        "name": {"enum": ["a", "b"]},
    },
}


def _edited(text: str, edit) -> str:
    doc = yaml.safe_load(text)
    edit(doc)
    return yaml.safe_dump(doc, sort_keys=False)


def _set(*path, value):
    def edit(doc):
        for key in path[:-1]:
            doc = doc[key]
        doc[path[-1]] = value

    return edit


def _drop(*path):
    def edit(doc):
        for key in path[:-1]:
            doc = doc[key]
        del doc[path[-1]]

    return edit


#: name -> (file name, content); ``None`` is a directory, bytes are written raw.
_CURRENT = {
    "clean": ("cfg.yml", _SAMPLE),
    "yaml_syntax": ("cfg.yml", "a: [1, 2\n"),
    "not_mapping": ("cfg.yml", "- 1\n- 2\n"),
    "duplicate_key": ("cfg.yml", "a: 1\na: 2\n"),
    "empty": ("cfg.yml", ""),
    "non_utf8": ("cfg.yml", b"# caf\xe9\n" + _SAMPLE.encode("utf-8")),
    "suffix": ("cfg.txt", _SAMPLE),
    "directory": ("cfg.yml", None),
    "schema_unsupported": ("cfg.yml", _edited(_SAMPLE, _set("schema_version", value="9999.1"))),
    "type_error": ("cfg.yml", _edited(_SAMPLE, _set("model", "control", "tstep", value="bad"))),
    "missing_required": ("cfg.yml", _edited(_SAMPLE, _drop("sites", 0, "properties", "lat"))),
    "out_of_range": (
        "cfg.yml",
        _edited(_SAMPLE, _set("sites", 0, "properties", "lat", value={"value": 999})),
    ),
    "stebbs_public": (
        "cfg.yml",
        _edited(_SAMPLE, _set("model", "physics", "stebbs", "enabled", value=True)),
    ),
    "graph_refusal": ("cfg.yml", "a: &x [*x]\n"),
    "unknown_field": ("cfg.yml", _edited(_SAMPLE, _set("model", "control", "not_a_field", value=1))),
    "internal_error": ("cfg.yml", _SAMPLE),
}
_OLDER_CASES = {
    "clean": ("old.yml", _OLDER),
    "no_model": ("old.yml", _edited(_OLDER, _drop("model"))),
    "type_error": ("old.yml", _edited(_OLDER, _set("sites", value="notalist"))),
    "unknown_field": ("old.yml", _edited(_OLDER, _set("not_a_field", value=1))),
    "yaml_syntax": ("old.yml", "a: [1, 2\n"),
    "duplicate_key": ("old.yml", "a: 1\na: 2\n"),
    "graph_refusal": ("old.yml", "a: &x [*x]\n"),
    "non_utf8": ("old.yml", b"# caf\xe9\n" + _OLDER.encode("utf-8")),
    "directory": ("old.yml", None),
    "suffix": ("old.txt", _OLDER),
}
_SMALL_CASES = {
    "clean": ("old.yml", "model: {}\n"),
    "missing_and_unknown": ("old.yml", "other: 1\n"),
    "type_error": ("old.yml", "model: {}\nsites: x\n"),
    "not_allowed": ("old.yml", "model: {}\nname: c\n"),
    "yaml_syntax": ("old.yml", "a: [1, 2\n"),
    "duplicate_key": ("old.yml", "model: {}\nmodel: {}\n"),
    "graph_refusal": ("old.yml", "a: &x [*x]\n"),
    "non_utf8": ("old.yml", b"# caf\xe9\nmodel: {}\n"),
    "directory": ("old.yml", None),
    "missing": ("nothere.yml", False),
}


def _make(directory: Path, name: str, content) -> Path:
    directory.mkdir(parents=True)
    path = directory / name
    if content is None:
        path.mkdir()
    elif isinstance(content, bytes):
        path.write_bytes(content)
    elif content is not False:
        path.write_text(content, encoding="utf-8")
    return path


@pytest.fixture
def break_on(monkeypatch):
    def apply(case: str) -> None:
        if case == "internal_error":
            def boom(*_args, **_kwargs):
                raise RuntimeError("boom")

            monkeypatch.setattr(engine, "_ranked_copy", boom)

    return apply


def _dry_run(path: Path, *options: str) -> tuple[int, list[tuple]]:
    result = CliRunner().invoke(
        cli, ["--dry-run", *options, "--format", "json", str(path)]
    )
    payload = json.loads(result.stdout)
    return result.exit_code, [
        (error["code"], error["code_name"], error.get("issue_code"))
        for error in payload["errors"] or []
    ]


def _single_file(path: Path, schema: dict, version: str | None) -> tuple[bool, list[tuple]]:
    ok, errors = validate_single_file(path, schema, schema_version=version)
    return ok, sorted(
        {(e.code.value, e.code.name, e.details.get("issue_code")) for e in errors}
    )


_INVALID_YAML = (2004, "INVALID_YAML")
_READ_ERROR = (2002, "FILE_READ_ERROR")
_FAILED = (1001, "VALIDATION_FAILED")
_INVALID_VALUE = (1003, "INVALID_VALUE")
_TYPE_ERROR = (1004, "TYPE_ERROR")
_MISSING = (1002, "MISSING_REQUIRED_FIELD")

#: The dry run on master: exit status and errors in envelope order.
DRY_RUN_CURRENT = {
    "clean": (0, []),
    "yaml_syntax": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "not_mapping": (1, [(*_INVALID_YAML, "document.not_mapping")] * 3),
    "duplicate_key": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "empty": (1, [(*_INVALID_YAML, "document.not_mapping")] * 3),
    "non_utf8": (1, [(*_INVALID_YAML, "document.unreadable")]),
    "suffix": (1, [(*_READ_ERROR, "document.unreadable")]),
    "directory": (1, [(*_READ_ERROR, "document.unreadable")]),
    "schema_unsupported": (
        1,
        [(4001, "SCHEMA_VERSION_MISMATCH", "document.schema_unsupported")],
    ),
    "type_error": (
        1,
        [(*_TYPE_ERROR, "value.wrong_type"), (*_INVALID_VALUE, "value.wrong_type")],
    ),
    "missing_required": (1, [(*_INVALID_VALUE, "field.missing")]),
    "out_of_range": (1, [(*_INVALID_VALUE, "value.out_of_range")]),
    "stebbs_public": (1, [(*_FAILED, "scheme.experimental")]),
    "graph_refusal": (1, [(*_FAILED, "document.invalid")]),
    "unknown_field": (1, [(*_INVALID_VALUE, "field.unknown")]),
    "internal_error": (1, [(*_FAILED, "validator.internal_error")]),
}
#: The dry run against an older saved schema (``--schema-version``) on master.
DRY_RUN_OLDER = {
    "clean": (0, []),
    "no_model": (0, []),
    "type_error": (1, [(*_TYPE_ERROR, "value.wrong_type")]),
    "unknown_field": (0, []),
    "yaml_syntax": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "duplicate_key": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "graph_refusal": (1, [(*_FAILED, "document.invalid")]),
    "non_utf8": (1, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "directory": (1, [(*_FAILED, "validator.internal_error")]),
    "suffix": (0, []),
}
#: ``validate_single_file`` for the current schema on master (codes as a set).
SINGLE_FILE_CURRENT = {
    "clean": (True, []),
    "yaml_syntax": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "not_mapping": (False, [(*_INVALID_YAML, "document.not_mapping")]),
    "duplicate_key": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "empty": (False, [(*_INVALID_YAML, "document.not_mapping")]),
    "non_utf8": (False, [(*_INVALID_YAML, "document.unreadable")]),
    "suffix": (False, [(*_READ_ERROR, "document.unreadable")]),
    "directory": (False, [(*_READ_ERROR, "document.unreadable")]),
    "schema_unsupported": (
        False,
        [(4001, "SCHEMA_VERSION_MISMATCH", "document.schema_unsupported")],
    ),
    "type_error": (
        False,
        [(*_INVALID_VALUE, "value.wrong_type"), (*_TYPE_ERROR, "value.wrong_type")],
    ),
    "missing_required": (False, [(*_INVALID_VALUE, "field.missing")]),
    "out_of_range": (False, [(*_INVALID_VALUE, "value.out_of_range")]),
    # Experimental features are warnings here: the function checks in dev mode.
    "stebbs_public": (True, []),
    "graph_refusal": (False, [(*_FAILED, "document.invalid")]),
    "unknown_field": (False, [(*_INVALID_VALUE, "field.unknown")]),
    "internal_error": (False, [(*_FAILED, "validator.internal_error")]),
}
#: ``validate_single_file`` against the caller's older schema on master.
SINGLE_FILE_OLDER = {
    "clean": (True, []),
    "missing_and_unknown": (
        False,
        [(*_MISSING, "field.missing"), (*_INVALID_VALUE, "field.unknown")],
    ),
    "type_error": (False, [(*_TYPE_ERROR, "value.wrong_type")]),
    "not_allowed": (False, [(*_INVALID_VALUE, "value.not_allowed")]),
    "yaml_syntax": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "duplicate_key": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "graph_refusal": (False, [(*_FAILED, "document.invalid")]),
    "non_utf8": (False, [(*_INVALID_YAML, "document.yaml_syntax")]),
    "directory": (False, [(*_FAILED, "validator.internal_error")]),
    "missing": (False, [(2001, "FILE_NOT_FOUND", "document.not_found")]),
}


@pytest.mark.parametrize("case", sorted(_CURRENT))
def test_the_dry_run_keeps_its_codes(tmp_path, break_on, case):
    name, content = _CURRENT[case]
    path = _make(tmp_path / case, name, content)
    break_on(case)

    assert _dry_run(path) == DRY_RUN_CURRENT[case]


@pytest.mark.parametrize("case", sorted(_OLDER_CASES))
def test_the_older_schema_dry_run_keeps_its_codes(tmp_path, case):
    name, content = _OLDER_CASES[case]
    path = _make(tmp_path / case, name, content)

    assert _dry_run(path, "--schema-version", _OLDER_VERSION) == DRY_RUN_OLDER[case]


@pytest.mark.parametrize("case", sorted({*_CURRENT, "missing"}))
def test_validate_single_file_keeps_its_codes(tmp_path, break_on, case):
    name, content = _CURRENT.get(case, ("nothere.yml", False))
    path = _make(tmp_path / case, name, content)
    break_on(case)

    expected = SINGLE_FILE_CURRENT.get(
        case, (False, [(2001, "FILE_NOT_FOUND", "document.not_found")])
    )
    ok, codes = _single_file(path, _SMALL_SCHEMA, None)
    assert (ok, codes) == (expected[0], sorted(expected[1]))


@pytest.mark.parametrize("case", sorted(_SMALL_CASES))
def test_validate_single_file_keeps_its_older_schema_codes(tmp_path, case):
    name, content = _SMALL_CASES[case]
    path = _make(tmp_path / case, name, content)

    ok, codes = _single_file(path, _SMALL_SCHEMA, _OLDER_VERSION)
    expected = SINGLE_FILE_OLDER[case]
    assert (ok, codes) == (expected[0], sorted(expected[1]))
