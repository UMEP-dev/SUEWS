"""What ``suews validate`` leaves on disk, and says.

A run writes three files beside the configuration: the updated YAML and the report as
text and as JSON. The updated YAML is the same configuration, with the suggestions made
if the run is told to; where the run refuses the configuration it holds what was written.

The three are replaced together: a run that fails or is stopped with Ctrl-C before the
last one is in place puts the earlier ones back, and says so if it could not.
``test_validator_publication.py`` tests the function that does this. Here the whole
command runs: twice at the same time, stopped at each stage, and on a terminal that
cannot show every character.

None of this is about a rule, so the rule table has no row for it.
"""

from __future__ import annotations

from collections.abc import Iterator
from contextlib import contextmanager
import copy
from inspect import signature
import io
import json
import logging
import os
from pathlib import Path
import shlex
import subprocess
from types import SimpleNamespace
from typing import Any

from click.testing import CliRunner, Result
from conftest import resolve_suews_cli_command
from edited_sample import in_plain_numbers, sample_with
import pytest
from rich.console import Console
import yaml

from supy._env import logger_supy  # ruff: ignore[import-private-name]
from supy.cmd import validate_config
from supy.cmd.suews_cli import cli
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import engine
from supy.data_model.validation.pipeline import orchestrator, science_checks

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR", "C-ISOLATION"),
]

#: Not all in ASCII or in the code page of a Windows terminal, and with what the library
#: that prints takes for a colour.
NAME = "caf\u00e9[red]\u7ad9"
UPDATED, TEXT, JSON = (
    f"updated_{NAME}.yml",
    f"report_{NAME}.txt",
    f"report_{NAME}.json",
)

UNCHANGED = "the earlier outputs were left as they were"
REPLACED = "the new outputs were written, but temporary files may remain"
UNKNOWN = "the outputs may be a mix of earlier and new files"

#: The two commands publish only when both have written their files to a folder of their
#: own. The test finds a copy of each in ``STAGED``.
MEET_BEFORE_PUBLISHING = """
import os, shutil, time
from pathlib import Path
from supy.data_model.validation.pipeline import orchestrator

publish = orchestrator._publish_abc_outputs

def publish_after_both_are_staged(outputs, workspace, report_path):
    staged = Path(os.environ["STAGED"])
    shutil.copytree(workspace, staged / f"unfinished{workspace.name}")
    os.replace(staged / f"unfinished{workspace.name}", staged / workspace.name)
    deadline = time.monotonic() + 120
    while len(list(staged.glob(".suews-validate-*"))) < 2:
        if time.monotonic() > deadline:
            raise TimeoutError("the other command did not get this far")
        time.sleep(0.01)
    publish(outputs, workspace, report_path)

orchestrator._publish_abc_outputs = publish_after_both_are_staged
"""


@pytest.fixture
def source(tmp_path: Path) -> Path:
    """Return a configuration that lies beside the outputs of an earlier run."""
    folder = tmp_path / "project"
    folder.mkdir()
    path = folder / f"{NAME}.yml"
    path.write_text(yaml.safe_dump(sample_with({}), sort_keys=False), encoding="utf-8")
    for name in (UPDATED, TEXT, JSON):
        (folder / name).write_text("earlier", encoding="utf-8")
    return path


def _validate(
    *arguments: str | Path, charset: str = "utf-8", forcing: str = "off"
) -> Result:
    options: dict[str, Any] = {"charset": charset}
    if "mix_stderr" in signature(CliRunner).parameters:  # Click before 8.2
        options["mix_stderr"] = False
    arguments = ("validate", *map(str, arguments), "--forcing", forcing)
    return CliRunner(**options).invoke(cli, arguments)


def _stop(*args: object, **kwargs: object) -> None:
    raise KeyboardInterrupt("stopped by the test")


def _put_back(source: Path) -> set[str]:
    """Return the outputs that are those of the earlier run."""
    names = {UPDATED, TEXT, JSON}
    return {n for n in names if source.with_name(n).read_bytes() == b"earlier"}


def _escaped(text: str | Path) -> str:
    return str(text).encode("ascii", "backslashreplace").decode("ascii")


def test_the_updated_file_is_the_same_configuration(source: Path) -> None:
    """Of two sites in plain numbers, with a time step that is a text.

    The three fields that are left out have a default, but may not be null.
    """
    left_out = (
        "properties.land_cover.water.flowchange",
        "initial_states.evetr.sdd_id",
        "initial_states.snowalb",
    )
    edits = {"model.control.tstep": "300"}
    edits.update({f"sites[0].{path}": ... for path in left_out})
    document = in_plain_numbers(sample_with(edits))
    document["sites"].append({**copy.deepcopy(document["sites"][0]), "gridiv": 2})
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    written = source.read_bytes()

    result = _validate(source, "--format", "json")
    answer = json.loads(result.stdout)
    assert (result.exit_code, answer["status"], answer["errors"]) == (0, "warning", [])
    assert source.read_bytes() == written
    given, updated = (
        SUEWSConfig.from_yaml(path).model_dump(mode="json", exclude={"_yaml_path"})
        for path in (source, source.with_name(UPDATED))
    )
    assert [site["gridiv"] for site in updated["sites"]] == [1, 2]
    assert updated == given


#: What the suggestions change in an exported configuration, and what is then there.
SUGGESTED = {
    "no STEBBS": (
        {"model.physics.stebbs.enabled": False},
        {"properties.building_archetype.age_19_64": 0.0},
    ),
    "another annual mean": (
        {
            "model.physics.stebbs.enabled": True,
            "sites[0].properties.temperature_air_annual_mean": {"value": 5.0},
        },
        {"properties.temperature_air_annual_mean": 13.0},
    ),
    "a start in summer": (
        {
            "model.control.start_time": "2012-07-01",
            "model.control.end_time": "2012-07-31",
        },
        {"initial_states.snowalb": None},
    ),
}


@pytest.mark.parametrize("kind", SUGGESTED)
def test_the_updated_file_with_the_suggestions_passes_too(
    source: Path, monkeypatch: pytest.MonkeyPatch, kind: str
) -> None:
    edits, changed = SUGGESTED[kind]
    monkeypatch.setattr(
        science_checks, "get_mean_annual_air_temperature", lambda lat, lng: 13.0
    )
    SUEWSConfig.from_dict(sample_with(edits)).to_yaml(source)
    options = ("--mode", "dev", "--science-fixes", "apply")
    assert _validate(source, *options).exit_code == 0

    updated = source.with_name(UPDATED)
    site = yaml.safe_load(updated.read_text(encoding="utf-8"))["sites"][0]
    for path, value in changed.items():
        block, _, name = path.rpartition(".")
        for step in block.split("."):
            site = site[step]
        assert in_plain_numbers(site.get(name)) == value
    result = _validate(updated, *options, "--format", "json")
    assert (result.exit_code, json.loads(result.stdout)["errors"]) == (0, [])


class NoKeyTwice(yaml.SafeLoader):
    """Refuses a mapping with a key twice, of which YAML would take the last one."""

    def construct_mapping(self, node: yaml.MappingNode, deep: bool = False) -> Any:
        keys = [key.value for key, _ in node.value]
        assert len(keys) == len(set(keys)), keys
        return super().construct_mapping(node, deep=deep)


@pytest.mark.parametrize(
    ("option", "choice"),
    [
        ("stability", None),
        ("stability", {"value": None, "ref": {"desc": "observed"}}),
        ("snow", None),
    ],
)
def test_the_updated_file_keeps_an_explicit_null_once(
    source: Path, option: str, choice: dict | None
) -> None:
    """Only the absent option needs a new place to enter a value."""
    data = sample_with(
        {f"model.physics.{option}": choice, "model.physics.net_radiation": ...}
    )
    source.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    assert _validate(source).exit_code == 1

    updated = source.with_name(UPDATED)
    text = updated.read_text(encoding="utf-8")
    data["model"]["physics"]["net_radiation"] = {"value": None}
    assert yaml.load(text, Loader=NoKeyTwice) == data

    assert _validate(updated).exit_code == 1
    again = updated.with_name(f"updated_{UPDATED}").read_text(encoding="utf-8")
    assert yaml.load(again, Loader=NoKeyTwice) == data


def test_the_suggested_rename_works_in_the_updated_file(source: Path) -> None:
    """Correcting a spelling as advised must leave just one copy of that key."""
    text = source.read_text(encoding="utf-8")
    source.write_text(text.replace(" stability:", " stabilty:"), encoding="utf-8")
    result = _validate(source, "--format", "json")
    assert result.exit_code == 1
    findings = json.loads(result.stdout)["data"]["validation_report"]["findings"]
    assert any(
        f["suggested_value"] == "Rename 'stabilty' to 'stability'" for f in findings
    )

    updated = source.with_name(UPDATED)
    text = updated.read_text(encoding="utf-8")
    repaired = text.replace(" stabilty:", " stability:")
    assert yaml.load(repaired, Loader=NoKeyTwice) == sample_with({})
    updated.write_text(repaired, encoding="utf-8")
    assert _validate(updated, "--dry-run").exit_code == 0


def test_the_updated_file_still_marks_what_to_fill_in_under_a_bare_key(
    source: Path,
) -> None:
    data = sample_with({"model.physics": None})
    text = yaml.safe_dump(data, sort_keys=False).replace("  physics: null", "  physics:")
    source.write_text(text, encoding="utf-8")
    assert _validate(source).exit_code == 1
    updated = source.with_name(UPDATED).read_text(encoding="utf-8")
    physics = yaml.load(updated, Loader=NoKeyTwice)["model"]["physics"]
    assert physics["stability"] == {"value": None}


@pytest.mark.parametrize(
    ("old", "new"),
    [
        ("    net_radiation:", "    netradiationmethod: 1\n    net_radiation:"),
        ("    net_radiation:", "    netradiationmethod: 1\n    'net_radiation':"),
        ("    net_radiation:", '    netradiationmethod: 1\n    "net\\u005fradiation":'),
        ("  physics:", "  physics:\n    <<: &old\n      netradiationmethod: 1"),
    ],
    ids=["plain", "quoted", "escaped", "merged in"],
)
def test_a_refused_file_keeps_the_old_and_the_new_name_of_an_option(
    source: Path, old: str, new: str
) -> None:
    """Which are in conflict. Renamed, the old one would be there twice, or lost."""
    text = source.read_text(encoding="utf-8")
    assert text.count(f"\n{old}\n") == 1
    source.write_text(text.replace(f"\n{old}\n", f"\n{new}\n"), encoding="utf-8")
    result = _validate(source, forcing="on")
    assert result.exit_code == 1
    text = source.with_name(UPDATED).read_text(encoding="utf-8")
    physics = yaml.load(text, Loader=NoKeyTwice)["model"]["physics"]
    assert physics["netradiationmethod"] == 1
    assert (
        physics["net_radiation"] == sample_with({})["model"]["physics"]["net_radiation"]
    )


@pytest.mark.parametrize(
    ("old", "current"),
    [
        ("storageheatmethod", "storage_heat"),
        ("netradiationmethod", "net_radiation"),
        ("diagmethod", "roughness_sublayer"),
    ],
)
def test_fill_the_current_entry_once_when_the_value_has_an_old_name(
    source: Path, old: str, current: str
) -> None:
    """Here the value already has the form the current option expects."""
    data = sample_with({})
    physics = data["model"]["physics"]
    physics[old] = physics.pop(current)
    source.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    assert _validate(source).exit_code == 1

    updated = source.with_name(UPDATED)
    result = yaml.load(updated.read_text(encoding="utf-8"), Loader=NoKeyTwice)
    options = result["model"]["physics"]
    assert options[current] == {"value": None}
    options[current] = options.pop(old)
    assert result == sample_with({})
    updated.write_text(yaml.safe_dump(result, sort_keys=False), encoding="utf-8")
    assert _validate(updated, "--dry-run").exit_code == 0


def test_a_block_that_merges_itself_is_no_obstacle(source: Path) -> None:
    text = source.read_text(encoding="utf-8")
    assert text.count("\nmodel:\n") == 1
    text = text.replace("\nmodel:\n", "\nmodel: &model\n  <<: *model\n")
    source.write_text(text, encoding="utf-8")
    result = _validate(source, "--format", "json", forcing="on")
    errors = json.loads(result.stdout)["errors"]
    assert [error["rule_id"] for error in errors] == ["forcing_data"]
    assert not _put_back(source)


@pytest.mark.parametrize("options", [["--dry-run"], []], ids=["dry run", "full run"])
def test_only_the_answer_is_printed_as_json(
    source: Path, monkeypatch: pytest.MonkeyPatch, options: list[str]
) -> None:
    """Whatever the library logs or prints meanwhile."""
    run, logged = engine.validate, io.StringIO()

    def run_aloud(*args: Any, **kwargs: Any) -> Any:
        print("printed")
        logger_supy.critical("logged")
        return run(*args, **kwargs)

    monkeypatch.setattr(logger_supy, "handlers", [logging.StreamHandler(logged)])
    monkeypatch.setattr(engine, "validate", run_aloud)
    result = _validate(source, "--format", "json", *options)
    assert json.loads(result.stdout)["errors"] == []
    assert not logged.getvalue()
    assert _put_back(source) == ({UPDATED, TEXT, JSON} if options else set())


def test_the_command_that_schema_info_recommends_runs(
    source: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    said = CliRunner().invoke(cli, ["schema", "info"]).stdout
    program, *arguments = shlex.split(
        said.partition("Use with CI/CD:")[2].splitlines()[0]
    )
    source.rename(source.with_name("config.yml"))
    monkeypatch.chdir(source.parent)
    result = CliRunner().invoke(cli, arguments)
    assert (program, result.exit_code) == ("suews", 0)
    assert json.loads(result.stdout)["errors"] == []


@pytest.mark.e2e
@pytest.mark.medium  # Two commands that run at the same time.
def test_two_commands_at_once_leave_the_files_of_one(
    source: Path, tmp_path: Path
) -> None:
    """They get different options, so that each writes other files.

    Two processes seldom meet while they replace the files. That the second one waits is
    tested with a pause in between, in ``test_validator_publication.py``.
    """
    staged, hooks = tmp_path / "staged", tmp_path / "hooks"
    staged.mkdir()
    hooks.mkdir()
    (hooks / "sitecustomize.py").write_text(MEET_BEFORE_PUBLISHING, encoding="utf-8")
    search = [str(hooks), *filter(None, [os.environ.get("PYTHONPATH")])]
    env = {**os.environ, "PYTHONPATH": os.pathsep.join(search), "STAGED": str(staged)}
    configuration = source.read_bytes()
    options = [str(source), "--forcing", "off", "--format", "json", "--science-fixes"]
    commands = [
        [*resolve_suews_cli_command("suews"), "validate", *options, "off"],
        [*resolve_suews_cli_command("suews-validate"), *options, "suggest"],
    ]
    pipes = {"stdout": subprocess.PIPE, "stderr": subprocess.PIPE, "text": True}
    running = [subprocess.Popen(command, env=env, **pipes) for command in commands]
    try:
        answers = [process.communicate(timeout=180) for process in running]
    finally:
        for process in running:
            process.kill()
    assert [process.returncode for process in running] == [0, 0], answers
    assert ["DEPRECATED: 'suews-validate'" in err for _, err in answers] == [
        False,
        True,
    ]

    printed = [json.loads(out)["data"]["validation_report"] for out, _ in answers]
    written = [
        {path.name: path.read_bytes() for path in folder.iterdir()}
        for folder in staged.iterdir()
    ]
    assert printed[0] != printed[1]
    assert all(json.loads(files[JSON]) in printed for files in written)
    found = {path.name: path.read_bytes() for path in source.parent.iterdir()}
    assert found.pop(source.name) == configuration
    assert found in written


def _stop_at(stage: str, monkeypatch: pytest.MonkeyPatch) -> None:
    """Press Ctrl-C at one stage of writing the outputs."""
    replace = os.replace

    @contextmanager
    def lock(report_path: Path) -> Iterator[None]:
        if stage == "waiting for the lock":
            _stop()
        try:
            yield
        finally:
            if stage == "releasing the lock":
                _stop()

    def replace_or_stop(file: Path, destination: Path) -> None:
        if stage.startswith("replacing") and file.name == "publish_2":
            _stop()
        if stage.endswith("putting back") and file.name.startswith("previous_"):
            _stop()
        replace(file, destination)

    monkeypatch.setattr(orchestrator, "_abc_publication_lock", lock)
    monkeypatch.setattr(orchestrator.os, "replace", replace_or_stop)
    if stage == "writing the report":
        writer = SimpleNamespace(write=_stop)
        monkeypatch.setattr(orchestrator, "JSON_REPORT_WRITER", writer)
    if stage == "cleaning up":
        monkeypatch.setattr(orchestrator.shutil, "rmtree", _stop)


@pytest.mark.parametrize(
    ("stage", "says", "put_back"),
    [
        ("writing the report", UNCHANGED, {UPDATED, TEXT, JSON}),
        ("waiting for the lock", UNCHANGED, {UPDATED, TEXT, JSON}),
        ("replacing the last file", UNCHANGED, {UPDATED, TEXT, JSON}),
        ("replacing the last file and putting back", UNKNOWN, {JSON}),
        ("releasing the lock", REPLACED, set()),
        ("cleaning up", REPLACED, set()),
    ],
)
def test_a_stopped_command_says_what_it_left(
    source: Path,
    monkeypatch: pytest.MonkeyPatch,
    stage: str,
    says: str,
    put_back: set[str],
) -> None:
    _stop_at(stage, monkeypatch)
    result = _validate(source, "--format", "json")
    assert result.exit_code == 1
    assert "Aborted!" in result.stderr
    answer = json.loads(result.stdout)
    [error] = answer["errors"]
    assert (error["code"], error["rule_id"]) == (2003, "pipeline_exception")
    assert "stopped by the test" in error["message"]
    said = [text for text in (UNCHANGED, REPLACED, UNKNOWN) if text in error["message"]]
    assert said == [says]
    assert _put_back(source) == put_back
    paths = [str(source.with_name(name)) for name in (TEXT, UPDATED)]
    data = answer["data"]
    named = [data["report_file"], data["updated_yaml"]]
    assert named == (paths if says == REPLACED else [None, None])
    assert data["unrestored_outputs"] == []
    # The folder with its own copies stays, except when these are not complete.
    kept = [str(folder) for folder in source.parent.glob(".suews-validate-*")]
    assert len(kept) == (0 if stage == "writing the report" else 1)
    assert data.get("evidence_dir") == (kept[0] if kept else None)
    # The report says that the run did not finish, and why.
    report = data["validation_report"]
    assert (data["verdict"], report["verdict"]) == ("incomplete", "incomplete")
    for findings in (data["findings"], report["findings"]):
        assert [f["message"] for f in findings if f["rule_id"] == error["rule_id"]] == [
            error["message"]
        ]


@pytest.mark.parametrize("out_format", ["json", "table"])
def test_a_file_that_could_not_be_put_back_is_named(
    source: Path, monkeypatch: pytest.MonkeyPatch, out_format: str
) -> None:
    """The message has the reason, and the place of a copy of its earlier content."""
    replace = os.replace

    def replace_or_fail(file: Path, destination: Path) -> None:
        if file.name == "publish_2":
            _stop()
        if file.name == "previous_1":
            raise OSError("held by another program")
        replace(file, destination)

    monkeypatch.setattr(orchestrator.os, "replace", replace_or_fail)
    result = _validate(source, "--format", out_format)
    assert "Aborted!" in result.stderr
    [workspace] = source.parent.glob(".suews-validate-*")
    lost, copy = source.with_name(TEXT), workspace / "previous_1"
    assert _put_back(source) == {UPDATED, JSON}
    assert copy.read_bytes() == b"earlier"
    message = (
        "Validation interrupted during output publication (stopped by the test); "
        f"outputs not restored: {lost}\n"
        f"  {lost}: held by another program (previous copy kept at {copy})"
    )
    if out_format == "json":
        answer = json.loads(result.stdout)
        assert answer["errors"][0]["message"] == message
        assert answer["data"]["evidence_dir"] == str(workspace)
        assert answer["data"]["unrestored_outputs"] == [
            {"path": str(lost), "error": "held by another program", "backup": str(copy)}
        ]
    else:
        assert _escaped(message) in result.stdout
        assert f"Validation evidence: {_escaped(workspace)}\n" in result.stdout


def test_a_command_stopped_before_it_writes_says_nothing(
    source: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setattr(engine, "validate", _stop)
    result = _validate(source, "--format", "json")
    assert result.exit_code == 1
    assert "Aborted!" in result.stderr
    assert not result.stdout
    assert _put_back(source) == {UPDATED, TEXT, JSON}
    assert len([*source.parent.iterdir()]) == 4  # With the configuration.


def test_a_name_that_the_terminal_cannot_show_is_escaped(
    source: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The names of the files, and in the table of a dry run that of a wrong key."""
    result = _validate(source, charset="cp1252")
    assert result.exit_code == 0, result.output
    assert result.stdout.isascii()
    assert "[OK] Validation completed\n" in result.stdout
    for label, name in (("Report", TEXT), ("Updated YAML", UPDATED)):
        assert f"{label}: {_escaped(source.with_name(name))}\n" in result.stdout

    wrong = sample_with({})
    wrong["sites"][0]["properties"][NAME] = 1
    path = source.with_name("wrong.yml")
    path.write_text(yaml.safe_dump(wrong), encoding="utf-8")
    monkeypatch.setattr(validate_config, "console", Console(width=240))
    result = _validate(source, path, "--dry-run", charset="cp1252")
    assert result.exit_code == 1
    assert result.stdout.isascii()
    table = " ".join(result.stdout.split())
    assert f"| {_escaped(source.name)} | [OK] Valid |" in table
    issue = f"field.unknown sites[0].properties.{_escaped(NAME)}:"
    assert f"| wrong.yml | [X] Invalid | {issue}" in table
    assert "1/2 files valid" in result.stdout


@pytest.mark.parametrize("latitude", [51.5, 200])
def test_the_terminal_says_how_many_warnings_the_report_lists(
    source: Path, latitude: float
) -> None:
    """Whether the file passes or not; suggestions and notes do not count (gh#3366)."""
    changed = sample_with({"sites[0].properties.lat.value": latitude})
    source.write_text(yaml.safe_dump(changed), encoding="utf-8")
    result = _validate(source)
    assert result.exit_code == (latitude == 200)
    report = source.with_name(TEXT).read_text(encoding="utf-8")
    listed = report.split("## REVIEW ADVISED")[1].split("\n## ")[0].count("\n-- ")
    assert listed
    lines = result.stdout.splitlines()
    place = lines.index(f"Warnings: {listed} (listed in the report)")
    assert lines[place + 1].startswith("Report: ")


#: Every option that changes what is checked -> what the engine is then asked for.
ASKED: dict[str, dict[str, object]] = {
    "": {},
    "--mode dev": {"mode": "dev"},
    "--forcing on": {"forcing": "on"},
    "--forcing off": {"forcing": "off"},
    "--science-fixes apply": {"science_fixes": "apply"},
    "--science-fixes off": {"science_fixes": "off"},
    "--accept a --accept b": {"accept": ("a", "b")},
    "--stop-on-error": {"continue_on_error": False},
}


@pytest.mark.parametrize("dry_run", [False, True])
@pytest.mark.parametrize("options", ASKED)
def test_a_command_asks_the_engine_for_what_it_is_told(
    monkeypatch: pytest.MonkeyPatch, options: str, dry_run: bool
) -> None:
    """A dry run asks for the same, but looks at the forcing only if told to."""
    asked = []

    def _ask(source: str, options: engine.ValidationOptions) -> None:
        asked.append((source, options))
        raise RuntimeError("asked")

    monkeypatch.setattr(engine, "validate", _ask)
    words = ["validate", "site.yml", *options.split(), *["--dry-run"] * dry_run]
    assert str(CliRunner().invoke(cli, words).exception) == "asked"
    expected = {
        "mode": "public",
        "forcing": "off" if dry_run else "on",
        "science_fixes": "suggest",
        "accept": (),
        "continue_on_error": True,
        "render_document": not dry_run,
    }
    expected = engine.ValidationOptions(**{**expected, **ASKED[options]})
    assert asked == [("site.yml", expected)]


@pytest.mark.parametrize(
    ("options", "says"),
    [
        (["--dry-run"], "[X] Provide one or more YAML files for --dry-run"),
        ([], "[X] Provide exactly one YAML FILE for validation"),
    ],
)
def test_a_command_without_a_file_says_what_it_needs(
    options: list[str], says: str
) -> None:
    result = _validate(*options)
    assert result.exit_code == 2
    assert says in result.stdout
