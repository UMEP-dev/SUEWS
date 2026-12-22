"""The configuration must be a readable UTF-8 file named ``.yml`` or ``.yaml``.

The cases are the examples of the ``read_error`` rule on gh#2874, and further
ones written from that text alone by a reviewer who had not seen the code.
Each looks only at this rule's own findings.
"""

from __future__ import annotations

from importlib.resources import files
import json
import os
from pathlib import Path

from click.testing import CliRunner
import pytest

import supy
from supy.cmd.validate_config import cli, validate_single_file
from supy.cmd.validate_render import envelope_code
from supy.data_model.core._yaml_io import safe_dump_yaml, safe_load_yaml
from supy.data_model.core.config import SUEWSConfig

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_SAMPLE = (files("supy") / "sample_data" / "sample_config.yml").read_bytes()


def _write(path: Path, content: bytes = _SAMPLE) -> Path:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(content)
    return path


def _link(path: Path, target: Path) -> Path:
    try:
        path.symlink_to(target)
    except OSError:
        pytest.skip("this account cannot create symbolic links")
    return path


def _findings(source, rule_id: str = "read_error", **settings) -> list:
    settings = {
        "mode": "public",
        "forcing": "off",
        "science_fixes": "suggest",
        **settings,
    }
    report = supy.validate_config(source, **settings)
    return [issue for issue in report.issues if issue.rule_id == rule_id]


def _assert_name_refused(findings: list, name: str) -> None:
    (finding,) = findings
    assert finding.severity == "ERROR"
    assert finding.suggested_value is None
    for fact in (name, ".yml", ".yaml"):
        assert fact in finding.message
    assert envelope_code(finding)["code_name"] == "FILE_READ_ERROR"


@pytest.mark.parametrize("name", ["config.yml", "config.YAML", "config.txt.yaml"])
def test_yaml_names_are_accepted(tmp_path: Path, name: str) -> None:
    assert _findings(_write(tmp_path / name)) == []


@pytest.mark.parametrize(
    "name", ["config.txt", "config", "config.yml.txt", "run.yml/config"]
)
@pytest.mark.parametrize("as_type", [str, Path])
def test_other_names_are_refused(tmp_path: Path, name: str, as_type: type) -> None:
    path = _write(tmp_path / name)

    _assert_name_refused(_findings(as_type(path)), Path(name).name)


def test_a_trailing_slash_does_not_hide_the_name(tmp_path: Path) -> None:
    """``config.txt/`` opens ``config.txt``, so its name is judged."""
    _write(tmp_path / "config.txt")
    _write(tmp_path / "config.yml")

    _assert_name_refused(_findings(f"{tmp_path / 'config.txt'}/"), "config.txt")
    assert _findings(f"{tmp_path / 'config.yml'}/") == []


def test_a_dot_dot_segment_does_not_hide_the_name(tmp_path: Path) -> None:
    """``nosuchdir/../config.txt`` opens ``config.txt``, so its name is judged."""
    _write(tmp_path / "config.txt")

    _assert_name_refused(
        _findings(tmp_path / "nosuchdir" / ".." / "config.txt"), "config.txt"
    )


def test_other_names_are_refused_in_dev_mode(tmp_path: Path) -> None:
    path = _write(tmp_path / "config.json")

    _assert_name_refused(_findings(path, mode="dev"), "config.json")


@pytest.mark.parametrize("write_outputs", [False, True])
def test_a_link_is_judged_by_the_name_given(
    tmp_path: Path, write_outputs: bool
) -> None:
    """Writing the outputs resolves the link, but does not change the answer."""
    accepted = _link(tmp_path / "config.yml", _write(tmp_path / "a" / "stored.txt"))
    refused = _link(tmp_path / "config.txt", _write(tmp_path / "b" / "stored.yml"))

    assert _findings(accepted, write_outputs=write_outputs) == []
    _assert_name_refused(_findings(refused, write_outputs=write_outputs), "config.txt")


@pytest.mark.parametrize("options", [[], ["--dry-run"]])
def test_the_command_gives_the_same_answers(tmp_path: Path, options: list[str]) -> None:
    """``suews validate`` refuses the same names, and accepts the same link."""

    def rules(path: Path) -> list[str | None]:
        result = CliRunner().invoke(cli, [*options, "--format", "json", str(path)])
        return [error.get("rule_id") for error in json.loads(result.stdout)["errors"]]

    stored = _write(tmp_path / "a" / "stored.txt")

    assert "read_error" not in rules(_link(tmp_path / "config.yml", stored))
    assert rules(stored) == ["read_error"]


def test_a_refused_file_leaves_no_outputs(tmp_path: Path) -> None:
    path = _write(tmp_path / "config.txt")

    _assert_name_refused(_findings(path, write_outputs=True), "config.txt")
    assert list(tmp_path.iterdir()) == [path]


@pytest.mark.parametrize("name", ["missing.yml", "missing.txt"])
def test_a_missing_file_is_not_found_whatever_its_name(
    tmp_path: Path, name: str
) -> None:
    path = tmp_path / name

    assert _findings(path) == []
    (finding,) = _findings(path, "file_not_found")
    assert finding.severity == "ERROR"


def test_rule_does_not_apply_without_a_path(tmp_path: Path) -> None:
    """A configuration read from ``config.txt`` earlier is not a path."""
    mapping = safe_load_yaml(
        _write(tmp_path / "config.txt").read_text(encoding="utf-8")
    )

    assert _findings(mapping) == []
    assert _findings(SUEWSConfig.from_dict(mapping)) == []


def test_only_utf8_text_is_accepted(tmp_path: Path) -> None:
    text = "# caf\u00e9 \u00b0 \u5317\u4eac\n"
    utf8 = _write(tmp_path / "utf8.yml", text.encode("utf-8") + _SAMPLE)
    latin1 = _write(tmp_path / "latin1.yml", b"# caf\xe9\n" + _SAMPLE)

    assert _findings(utf8) == []
    (finding,) = _findings(latin1)
    assert finding.severity == "ERROR"
    assert "latin1.yml" in finding.message
    assert envelope_code(finding)["code_name"] == "INVALID_YAML"


def test_a_directory_is_not_a_readable_file(tmp_path: Path) -> None:
    path = tmp_path / "config.yml"
    path.mkdir()

    (finding,) = _findings(path)
    assert "config.yml" in finding.message
    assert envelope_code(finding)["code_name"] == "FILE_READ_ERROR"


@pytest.mark.skipif(
    os.name == "nt" or getattr(os, "geteuid", lambda: 1)() == 0,
    reason="read permission cannot be removed for this account",
)
def test_a_file_without_read_permission_is_reported(tmp_path: Path) -> None:
    path = _write(tmp_path / "config.yml")
    path.chmod(0)

    (finding,) = _findings(path)
    assert "config.yml" in finding.message
    assert envelope_code(finding)["code_name"] == "FILE_READ_ERROR"


def _loop(path: Path) -> Path:
    """A link at *path* that points at itself, so it can never be followed."""
    return _link(path, path)


@pytest.mark.os_compat
@pytest.mark.parametrize("name", ["loop.yml", "loop.txt"])
@pytest.mark.parametrize("as_type", [str, Path])
@pytest.mark.parametrize("write_outputs", [False, True])
def test_a_link_that_cannot_be_followed_is_a_read_error(
    tmp_path: Path, name: str, as_type: type, write_outputs: bool
) -> None:
    """A link loop exists but cannot be read: ``read_error``, not a crash.

    ``Path.resolve`` raises on a loop on Python 3.12, which made it an internal
    error; reading the file names the loop instead.
    """
    path = _loop(tmp_path / name)

    report = supy.validate_config(
        as_type(path), forcing="off", write_outputs=write_outputs
    )

    (finding,) = report.errors
    assert finding.rule_id == "read_error"
    assert finding.code == "document.unreadable"
    assert name in finding.message
    assert envelope_code(finding)["code_name"] == "FILE_READ_ERROR"
    assert report.verdict == "cannot_run"
    assert sorted(p.name for p in tmp_path.iterdir()) == [name]


def test_missing_settings_are_left_to_other_rules(tmp_path: Path) -> None:
    assert _findings(_write(tmp_path / "config.yml", b"name: test\n")) == []


@pytest.mark.parametrize("options", [[], ["--dry-run"]])
def test_command_json_holds_a_value_json_cannot(
    tmp_path: Path, options: list[str]
) -> None:
    """A binary ``gridiv`` is a finding, not a crash of the JSON output."""
    data = safe_load_yaml(_SAMPLE.decode("utf-8"))
    data["sites"][0]["gridiv"] = b"raw"
    path = _write(
        tmp_path / "config.yml", safe_dump_yaml(data, sort_keys=False).encode("utf-8")
    )

    result = CliRunner().invoke(cli, [*options, "--format", "json", str(path)])

    payload = json.loads(result.stdout)
    assert payload["status"] == "error"
    assert "sites[0].gridiv" in result.stdout
    assert "<unserialisable bytes>" in result.stdout


@pytest.mark.parametrize(
    "key",
    ["1" * 5000, "-" + "1" * 5000, "+" + "1" * 5000, "1" * 5000 + ".5"],
    ids=["digits", "minus", "plus", "decimal"],
)
def test_a_very_long_numeric_site_key_is_reported(tmp_path: Path, key: str) -> None:
    """``sites`` written as a mapping gives a finding however long its key."""
    data = safe_load_yaml(_SAMPLE.decode("utf-8"))
    data["sites"] = {key: data["sites"][0]}

    report = supy.validate_config(data, forcing="off")

    assert report.has_errors
    assert "incomplete" not in {issue.verdict for issue in report.issues}


# --- every command route admits a file the same way (gh#2874) ---------------

_ROUTES = {
    "full": [],
    "dry-run": ["--dry-run"],
    "older-schema": ["--dry-run", "--schema-version", "2000.1"],
}


@pytest.fixture
def _older_schema(monkeypatch):
    """Let ``--schema-version 2000.1`` generate a schema any mapping satisfies."""
    from supy.data_model.configuration import publisher  # ruff: ignore[import-outside-top-level]
    from supy.data_model.validation.older_schema import schema_for_version  # ruff: ignore[import-outside-top-level]

    monkeypatch.setattr(
        publisher,
        "generate_json_schema",
        lambda version=None, include_internal=False: {"type": "object"},
    )
    schema_for_version.cache_clear()
    yield
    schema_for_version.cache_clear()


def _unreadable(tmp_path: Path, case: str) -> Path:
    if case == "missing":
        return tmp_path / "missing.yml"
    if case == "not-yaml":
        return _write(tmp_path / "config.txt")
    if case == "loop":
        return _loop(tmp_path / "loop.yml")
    if case == "directory":
        path = tmp_path / "config.yml"
        path.mkdir()
        return path
    return _write(tmp_path / "config.yml", b"name: \xff\n")


_ADMISSION_CASES = {
    "missing": ("FILE_NOT_FOUND", "file_not_found"),
    "not-yaml": ("FILE_READ_ERROR", "read_error"),
    "loop": ("FILE_READ_ERROR", "read_error"),
    "directory": ("FILE_READ_ERROR", "read_error"),
    "not-utf8": ("INVALID_YAML", "read_error"),
}


@pytest.mark.usefixtures("_older_schema")
@pytest.mark.parametrize("case", list(_ADMISSION_CASES))
@pytest.mark.parametrize("route", list(_ROUTES))
def test_every_route_reports_a_file_it_cannot_read(
    tmp_path: Path, route: str, case: str
) -> None:
    """A missing or unreadable file is an entry with exit 1, not a usage error."""
    path = _unreadable(tmp_path, case)
    before = sorted(tmp_path.iterdir())

    result = CliRunner().invoke(cli, [*_ROUTES[route], "--format", "json", str(path)])

    assert result.exit_code == 1, result.output
    payload = json.loads(result.stdout)
    assert [(e["code_name"], e["rule_id"], e["file"]) for e in payload["errors"]] == [
        (*_ADMISSION_CASES[case], str(path))
    ]
    assert sorted(tmp_path.iterdir()) == before


@pytest.mark.usefixtures("_older_schema")
def test_every_route_words_a_missing_file_alike(tmp_path: Path) -> None:
    """The not-found message is the same on every route, older schema included."""
    path = tmp_path / "missing.yml"
    messages = {}
    for route, args in _ROUTES.items():
        result = CliRunner().invoke(cli, [*args, "--format", "json", str(path)])
        assert result.exit_code == 1, result.output
        (error,) = json.loads(result.stdout)["errors"]
        assert (error["code"], error["code_name"]) == (2001, "FILE_NOT_FOUND"), error
        messages[route] = error["message"]

    assert messages["full"].startswith("File not found: [Errno 2] "), messages
    assert str(path) in messages["full"], messages
    assert set(messages.values()) == {messages["full"]}, messages


@pytest.mark.parametrize("route", ["full", "dry-run"])
def test_a_missing_file_in_table_output_exits_1(tmp_path: Path, route: str) -> None:
    result = CliRunner().invoke(cli, [*_ROUTES[route], str(tmp_path / "missing.yml")])

    assert result.exit_code == 1, result.output
    assert "Usage:" not in result.output


@pytest.mark.usefixtures("_older_schema")
@pytest.mark.parametrize("route", ["dry-run", "older-schema"])
def test_a_batch_checks_the_files_after_one_it_cannot_read(
    tmp_path: Path, route: str
) -> None:
    missing = tmp_path / "missing.yml"
    present = _write(tmp_path / "config.yml")

    result = CliRunner().invoke(
        cli, [*_ROUTES[route], "--format", "json", str(missing), str(present)]
    )

    assert result.exit_code == 1, result.output
    payload = json.loads(result.stdout)
    assert [(f["file"], f["valid"]) for f in payload["data"]["files"]] == [
        (str(missing), False),
        (str(present), True),
    ]
    assert [e["code_name"] for e in payload["errors"]] == ["FILE_NOT_FOUND"]


# --- independent counter-examples (CX<n>, reviewer of the #3047 sections) ----
#
# Written from the posted rule text alone by a reviewer who had not seen the
# code; each test runs the example with its stated settings and looks only at
# the file_not_found / read_error findings.


def _sample_project(directory: Path) -> Path:
    """The packaged sample and its forcing file in *directory*; returns the YAML."""
    directory.mkdir(parents=True, exist_ok=True)
    for item in (files("supy") / "sample_data").iterdir():
        if item.is_file():
            (directory / item.name).write_bytes(item.read_bytes())
    return directory / "sample_config.yml"


def _json_run(args: list) -> tuple[int, dict]:
    result = CliRunner().invoke(cli, [*map(str, args)])
    return result.exit_code, json.loads(result.stdout)


def _admission_errors(payload: dict) -> list[tuple]:
    return [
        (Path(e["file"]).name, e["code_name"], e["rule_id"])
        for e in payload["errors"]
        if e.get("rule_id") in {"file_not_found", "read_error"}
    ]


@pytest.mark.parametrize(
    ("mode", "out_format"), [("dev", "json"), ("public", "table")]
)
def test_counter_example_cx2_dry_run_batch_after_a_missing_file(
    tmp_path: Path, mode: str, out_format: str
) -> None:
    """CX2, on the dry run: the full command takes one file only (exit 2).

    ``nothere.yml`` is not found and ``config.yml`` is still checked; exit 1.
    """
    missing = tmp_path / "nothere.yml"
    present = _write(tmp_path / "config.yml")
    args = ["--dry-run", "--mode", mode]
    if out_format == "json":
        args += ["--format", "json"]

    result = CliRunner().invoke(cli, [*args, str(missing), str(present)])

    assert result.exit_code == 1, result.output
    if out_format == "json":
        payload = json.loads(result.stdout)
        assert _admission_errors(payload) == [
            ("nothere.yml", "FILE_NOT_FOUND", "file_not_found")
        ]
        assert [(Path(f["file"]).name, f["valid"]) for f in payload["data"]["files"]] == [
            ("nothere.yml", False),
            ("config.yml", True),
        ]
    else:
        assert "document.not_found" in result.output
        assert "Summary: 1/2 files valid" in result.output
        (row,) = [line for line in result.output.splitlines() if "config.yml" in line]
        assert "[OK] Valid" in row


def test_counter_example_cx3_links_that_cannot_be_followed_in_a_batch(
    tmp_path: Path, _older_schema
) -> None:
    """CX3: a dangling link and a two-link cycle are each ``read_error``.

    A link that cannot be followed counts as something existing there, so
    it is not ``file_not_found``, whatever its name; ``config.yml`` after
    them is still checked, and the dry run exits 1.
    """
    ghost = _link(tmp_path / "ghost.yml", tmp_path / "missing.yml")
    ghost_txt = _link(tmp_path / "ghost.txt", tmp_path / "missing.yml")
    first = tmp_path / "a.yml"
    second = _link(tmp_path / "b.yml", first)
    _link(first, second)
    present = _write(tmp_path / "config.yml")

    for route in ("dry-run", "older-schema"):
        exit_code, payload = _json_run([
            *_ROUTES[route], "--format", "json",
            ghost, ghost_txt, first, second, present,
        ])

        assert exit_code == 1, route
        assert _admission_errors(payload) == [
            ("ghost.yml", "FILE_READ_ERROR", "read_error"),
            ("ghost.txt", "FILE_READ_ERROR", "read_error"),
            ("a.yml", "FILE_READ_ERROR", "read_error"),
            ("b.yml", "FILE_READ_ERROR", "read_error"),
        ], route
        files = {Path(f["file"]).name: f["valid"] for f in payload["data"]["files"]}
        assert files["config.yml"] is True, route

    for name, link in (("ghost.yml", ghost), ("ghost.txt", ghost_txt)):
        (finding,) = _findings(link)
        assert finding.severity == "ERROR"
        assert name in finding.message
        assert _findings(link, rule_id="file_not_found") == []

    exit_code, payload = _json_run(["--format", "json", ghost])
    assert exit_code == 1
    assert _admission_errors(payload) == [("ghost.yml", "FILE_READ_ERROR", "read_error")]
    assert sorted(p.name for p in tmp_path.iterdir()) == [
        "a.yml", "b.yml", "config.yml", "ghost.txt", "ghost.yml",
    ]


def _unreadable_file(path: Path) -> Path:
    _write(path)
    path.chmod(0)
    try:
        with open(path, "rb"):
            pass
    except PermissionError:
        return path
    path.chmod(0o644)
    pytest.skip("this account can read a file without read permission")


@pytest.mark.skipif(os.name == "nt", reason="read permission cannot be removed")
@pytest.mark.usefixtures("_older_schema")
@pytest.mark.parametrize(
    "route", ["python", "dry-run", "full", "older-schema", "single-file"]
)
def test_counter_example_cx4_a_file_without_read_permission_on_every_route(
    tmp_path: Path, route: str
) -> None:
    """CX4: ``chmod 000 config.yml`` is read_error on each route; exit 1, nothing written."""
    path = _unreadable_file(tmp_path / "config.yml")
    try:
        if route == "python":
            findings = _findings(path)
            assert [(f.rule_id, envelope_code(f)["code_name"]) for f in findings] == [
                ("read_error", "FILE_READ_ERROR")
            ]
        elif route == "single-file":
            for version in (None, "2000.1"):
                ok, errors = validate_single_file(path, None, schema_version=version)
                assert not ok
                assert [(e.code.name, e.details["rule_id"]) for e in errors] == [
                    ("FILE_READ_ERROR", "read_error")
                ]
        else:
            code, payload = _json_run([*_ROUTES[route], "--format", "json", path])
            assert code == 1
            assert _admission_errors(payload) == [
                ("config.yml", "FILE_READ_ERROR", "read_error")
            ]
        assert sorted(p.name for p in tmp_path.iterdir()) == ["config.yml"]
    finally:
        path.chmod(0o644)


@pytest.mark.usefixtures("_older_schema")
@pytest.mark.parametrize("suffix", [".yml", ".txt"])
@pytest.mark.parametrize("case", ["long-name", "locked-folder"])
def test_a_path_that_cannot_be_examined_is_read_error(
    tmp_path: Path, case: str, suffix: str
) -> None:
    """The file system refuses even to look at the path; that is not an internal error."""
    folder = tmp_path / "locked"
    if case == "long-name":
        path = tmp_path / ("a" * 300 + suffix)
    else:
        path = _write(folder / f"config{suffix}")
        folder.chmod(0)
    try:
        try:
            os.lstat(path)
        except FileNotFoundError:
            pytest.skip("this platform reports the path as missing")
        except OSError:
            pass
        else:
            pytest.skip("this account can search a folder without permission")
        (finding,) = _findings(path)
        assert envelope_code(finding)["code_name"] == "FILE_READ_ERROR"
        for route, args in _ROUTES.items():
            code, payload = _json_run([*args, "--format", "json", path])
            assert code == 1, route
            assert _admission_errors(payload) == [
                (path.name, "FILE_READ_ERROR", "read_error")
            ], route
    finally:
        if folder.exists():
            folder.chmod(0o755)


@pytest.mark.parametrize(
    "name", ["config.yml.txt", "config.yaml.bak", "config.ym", "configyml"]
)
def test_counter_example_cx5_full_command_refuses_other_names(
    tmp_path: Path, name: str
) -> None:
    """CX5: each name is read_error on the full command; exit 1, nothing written."""
    path = _write(tmp_path / name)

    code, payload = _json_run(["--format", "json", path])

    assert code == 1
    assert _admission_errors(payload) == [(name, "FILE_READ_ERROR", "read_error")]
    assert list(tmp_path.iterdir()) == [path]


def test_counter_example_cx6_mixed_case_suffixes_are_accepted_on_the_dry_run(
    tmp_path: Path,
) -> None:
    """CX6: ``config.Yml`` and ``config.yAmL`` are admitted (the suffix is matched case-insensitively)."""
    paths = [_write(tmp_path / name) for name in ("config.Yml", "config.yAmL")]

    code, payload = _json_run(["--dry-run", "--format", "json", *paths])

    assert _admission_errors(payload) == []
    assert code == 0


@pytest.mark.usefixtures("_older_schema")
@pytest.mark.parametrize("route", ["dry-run", "older-schema"])
def test_counter_example_cx7_text_that_is_not_utf8_in_a_batch(
    tmp_path: Path, route: str
) -> None:
    """CX7: a Latin-1 byte and a UTF-16LE file with BOM are each read_error.

    The byte is refused wherever it is: ``bad3.yml`` ends with it, past the
    first block the YAML reader would decode. ``config.yml`` after them is
    still checked; exit 1.
    """
    bad1 = _write(tmp_path / "bad1.yml", b"# caf\xe9\n" + _SAMPLE)
    bad2 = _write(
        tmp_path / "bad2.yml", b"\xff\xfe" + _SAMPLE.decode("utf-8").encode("utf-16-le")
    )
    bad3 = _write(tmp_path / "bad3.yml", _SAMPLE + b"\n# caf\xe9\n")
    present = _write(tmp_path / "config.yml")

    code, payload = _json_run([
        *_ROUTES[route], "--format", "json", bad1, bad2, bad3, present,
    ])

    assert code == 1
    assert _admission_errors(payload) == [
        ("bad1.yml", "INVALID_YAML", "read_error"),
        ("bad2.yml", "INVALID_YAML", "read_error"),
        ("bad3.yml", "INVALID_YAML", "read_error"),
    ]
    assert [(Path(f["file"]).name, f["valid"]) for f in payload["data"]["files"]] == [
        ("bad1.yml", False),
        ("bad2.yml", False),
        ("bad3.yml", False),
        ("config.yml", True),
    ]


@pytest.mark.parametrize("filled", [False, True], ids=["empty", "non-empty"])
def test_counter_example_cx8_a_directory_is_read_error_not_not_found(
    tmp_path: Path, filled: bool
) -> None:
    """CX8: ``dir.yml/`` on validate_config and validate_single_file; nothing raises."""
    path = tmp_path / "dir.yml"
    path.mkdir()
    if filled:
        _write(path / "config.yml")

    assert _findings(path, "file_not_found") == []
    (finding,) = _findings(path)
    assert envelope_code(finding)["code_name"] == "FILE_READ_ERROR"
    ok, errors = validate_single_file(path, None)
    assert not ok
    assert [(e.code.name, e.details["rule_id"]) for e in errors] == [
        ("FILE_READ_ERROR", "read_error")
    ]


@pytest.mark.os_compat
@pytest.mark.parametrize("route", ["full", "older-schema", "single-file"])
def test_counter_example_cx9_a_link_to_a_shared_sample_is_admitted(
    tmp_path: Path, route: str
) -> None:
    """CX9: ``config.yml -> ../shared/sample.yml`` gives no file_not_found or read_error."""
    sample = _sample_project(tmp_path / "shared")
    (tmp_path / "project").mkdir()
    link = _link(tmp_path / "project" / "config.yml", Path("..") / "shared" / sample.name)

    if route == "single-file":
        _ok, errors = validate_single_file(link, None)
        assert not [
            e for e in errors if e.details.get("rule_id") in {"file_not_found", "read_error"}
        ]
        return
    args = ["--format", "json", link]
    if route == "older-schema":
        args = ["--dry-run", "--schema-version", "2026.5", *args]
    _code, payload = _json_run(args)
    assert _admission_errors(payload) == []


def test_counter_example_cx10_a_mapping_or_loaded_configuration_is_not_a_path(
    tmp_path: Path,
) -> None:
    """CX10: neither file_not_found nor read_error applies to a mapping or a loaded config."""
    mapping = safe_load_yaml(_SAMPLE.decode("utf-8"))

    for source in (mapping, SUEWSConfig.from_dict(mapping)):
        assert _findings(source, "file_not_found") == []
        assert _findings(source, "read_error") == []
