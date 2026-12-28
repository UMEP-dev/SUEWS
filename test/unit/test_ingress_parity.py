"""What a configuration may hold, and how each way in refuses the rest.

A file, a mapping and a loaded model go through one reader, ``core/_yaml_io.py``. It
refuses a value that does not fit its YAML tag, a document that unfolds without end, and
a value that no rule can read. The commands report this as a fault of the file.
"""

from datetime import UTC, datetime
import json
import os
from pathlib import Path
from threading import Lock
from types import MappingProxyType, SimpleNamespace
from zoneinfo import ZoneInfo

from click.testing import CliRunner
from edited_sample import sample_with
import numpy as np
import pandas as pd
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION
from supy.data_model.core._yaml_io import (  # ruff: ignore[import-private-name]
    GraphError,
    InvalidTagError,
    load_user_yaml,
)
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import engine, validate_config
from supy.data_model.validation.readiness import assess_simulation_readiness
from supy.util.converter.soil_forcing import convert_soil_observation_files
from supy.util.converter.yaml_upgrade import (
    YamlUpgradeError,
    to_current_schema,
    upgrade_yaml,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-MIGRATE", "C-VALID"),
]


# -- What a YAML text means --------------------------------------------------

#: Values with tags, merge keys and aliases, and what they mean.
READ = {
    "!!map {a: !!seq [1, 2]}": {"a": [1, 2]},
    "!!omap [{a: 1}, {b: 2}]": [("a", 1), ("b", 2)],
    "!!pairs [{a: 1}, {a: 2}]": [("a", 1), ("a", 2)],
    "!!binary 'YQ=='": b"a",
    "!!null ''": None,
    "!!set {a: ~}": {"a"},
    "!!str null": "null",
    "!!bool off": False,
    "!!int 012": 10,
    "!!float 1.25": 1.25,
    "{!!merge '<<': [{a: 1}, {b: 2}], b: 3}": {"a": 1, "b": 3},
    "{= : 300}": {"=": 300},
    "{? !!str {= : name} : 1}": {"name": 1},
    # A mapping that merges itself gains nothing by it.
    "&m {<<: *m, k: 1}": {"k": 1},
}


def test_tags_and_merge_keys_are_read_as_yaml_says():
    assert {text: load_user_yaml(f"x: {text}")["x"] for text in READ} == READ


MISTAGGED = [
    "!!seq {}",
    "!!seq x",
    "!!map []",
    "!!pairs [x]",
    "!!pairs [{}]",
    "!!omap [x]",
    "!!omap [{a: 1}, {a: 2}]",
    "!!set [a]",
    "!!set {a: 1}",
    "!!set {a: 'null'}",
    "!!null x",
    "!!null {}",
    "!!bool x",
    "!!int ''",
    "!!int 1:99",
    "!!float 2:75.0",
    "!!timestamp x",
    "!!timestamp 2026-02-30",
    "!!binary YR==",
    "!!binary 'Y!Q=='",
    "!!str {=: x, other: y}",
    "!!value x",
    "{!!merge wrong: {a: 1}}",
    "{!!merge '<<': 1}",
    "{? !!bool {=: x} : 1}",
    "{!!value a: 1}",
]


def _refusal(text):
    """Return the error with which the reader refuses *text*, or None."""
    try:
        load_user_yaml(text)
    except (GraphError, InvalidTagError) as refused:
        return refused
    return None


def test_a_value_that_does_not_fit_its_tag_is_refused_at_the_tag():
    for value in MISTAGGED:
        text = f"x: {value}"
        refused = _refusal(text)
        assert isinstance(refused, InvalidTagError), value
        assert refused.problem_mark.column == text.index("!!"), value


def _nested(levels):
    return "[" * levels + "]" * levels


#: Short texts that mean more than any configuration can hold.
ENDLESS = {
    "&a [*a]": "recursive alias",
    "&m {<<: [{y: *m}]}": "recursive alias",
    _nested(130): "depth",
    _nested(1100): "depth",
    "\n  &m\n" + "  <<: *m\n" * 1100: "depth",
    "\n  &m\n" + "  <<: *m\n" * 100 + "  <<: {k: 1}": "repeated entries",
    "[&a [0], "
    + ", ".join(
        f"&{b} [*{a}, *{a}]"
        for a, b in zip("abcdefghijklmnopqrstu", "bcdefghijklmnopqrstuv", strict=True)
    )
    + "]": "repeated entries",
}


@pytest.mark.timeout(10)
def test_a_document_that_unfolds_without_end_is_refused():
    for value, reason in ENDLESS.items():
        refused = _refusal(f"x: {value}")
        assert isinstance(refused, GraphError), value[:60]
        assert reason in str(refused), value[:60]
    # Long is not endless.
    wide = "&m {<<: [" + ", ".join(["*m"] * 3000) + "]}"
    assert load_user_yaml(f"x: {wide}\ny: {_nested(100)}")["x"] == {}


def test_a_number_that_is_too_long_to_write_is_refused():
    """Python reads a hexadecimal number of any length and cannot print it."""
    for number in (
        "0x" + "f" * 4000,
        "01" + "0" * 5000,
        "0b1" + "0" * 17000,
        ":".join(["1"] * 3000),
    ):
        for value in (number, f"[{number}]"):
            with pytest.raises(GraphError, match="integer value"):
                load_user_yaml(f"x: {value}")
        with pytest.raises(GraphError, match="mapping key"):
            load_user_yaml(f"? {number}\n: 1")
    label = {"schema_version": 10**5000}
    [issue] = validate_config(label).errors
    assert issue.yaml_path == "schema_version"
    assert "cannot be represented as text" in issue.message


# -- A file that cannot be read ----------------------------------------------


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_text_that_is_not_yaml_gives_one_finding_with_its_place(mode, tmp_path):
    source = tmp_path / "input.yml"
    for text in (
        "x: [",
        "x: *missing",
        "x: !!int y",
        "x: 2026-02-30",
        r'x: "\U00110000"',
        "? [1, 2]\n: 1",
    ):
        source.write_text(text, encoding="utf-8")
        report = validate_config(source, mode=mode)
        [issue] = report.issues
        assert (issue.rule_id, issue.code, issue.yaml_path) == (
            "yaml_parse_error",
            "document.yaml_syntax",
            None,
        )
        assert "line 1, column" in issue.message
        assert report.verdict == "cannot_run"


#: Each command that reads a configuration, with its options for JSON.
COMMANDS = {
    "convert": ["convert", "--json", "-i", "old.yml", "-o", "new.yml"],
    "migrate": ["schema", "migrate", "--format", "json", "old.yml"],
    "validate": ["validate", "--format", "json", "--dry-run", "old.yml"],
}
PAIR = ["--forcing", "old.txt", "--forcing-output", "new.txt", "--manifest", "new.json"]
for _name in ("convert", "schema convert-soil"):
    _command = [*_name.split(), *COMMANDS["convert"][1:], *PAIR]
    COMMANDS |= {
        f"{_name} with forcing": _command,
        f"{_name} with forcing, dry run": [*_command, "--dry-run"],
    }


def _run(*args):
    """Run ``suews`` in the current folder and return its exit code and its JSON."""
    result = CliRunner().invoke(cli, [str(arg) for arg in args])
    return result.exit_code, json.loads(result.stdout)


@pytest.mark.parametrize("command", COMMANDS)
def test_a_command_tells_broken_yaml_from_an_endless_document(
    command, tmp_path, monkeypatch
):
    monkeypatch.chdir(tmp_path)
    table = b"iy id it imin sm\n2026 1 0 0 0.2\n"
    Path("old.txt").write_bytes(table)
    for text, word in (
        (b"x: [", "line 1, column"),
        (b"x: !!int y", "line 1, column"),
        (b"x: \xff", "utf-8"),
        (b"x: &a [*a]", "recursive alias"),
    ):
        Path("old.yml").write_bytes(text)
        code, answer = _run(*COMMANDS[command])
        [error] = answer["errors"]
        assert (code, answer["status"]) == (1, "error")
        assert word in error["message"]
        broken = error.get("code_name") == "INVALID_YAML"
        assert broken is (word != "recursive alias")
        if not broken:
            assert error["issue_code"] == (
                "document.invalid" if command == "validate" else "INVALID_DOCUMENT"
            )
        assert {path.name for path in tmp_path.iterdir()} == {"old.yml", "old.txt"}


# -- What the commands report about each file --------------------------------


def test_a_migration_says_what_became_of_a_file(tmp_path, monkeypatch):
    """The table is plain ASCII, which every terminal can show."""
    monkeypatch.chdir(tmp_path)
    old = "schema_version: 2026.6.dev9"
    for text, options, code, status in (
        (old, [], 0, "[OK] Success"),
        (f"{old}\nsites: []", [], 0, "[!] Needs review"),
        (f"schema_version: {CURRENT_SCHEMA_VERSION}", [], 0, "Skipped"),
        (old, ["--dry-run"], 0, "Would migrate"),
        ("a: &a [*a]", [], 1, "[X] Failed"),
    ):
        Path("old.yml").write_text(text, encoding="utf-8")
        result = CliRunner().invoke(cli, ["schema", "migrate", *options, "old.yml"])
        assert (result.exit_code, result.output.isascii()) == (code, True)
        assert status in result.output


def _migrate(*args):
    """Run a migration that fails; return what it did and said for each file."""
    code, answer = _run("schema", "migrate", "--format", "json", *args)
    assert (code, answer["status"]) == (1, "error")
    assert answer["data"]["target_version"] == CURRENT_SCHEMA_VERSION
    return (
        {row["source_path"]: row["status"] for row in answer["data"]["results"]},
        {error["source_path"]: error["message"] for error in answer["errors"]},
    )


def test_a_migration_names_every_file_that_it_cannot_read(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    for name, text in {
        "good.yml": "schema_version: 2026.6.dev9",
        "release.yml": "schema_version: '9999.1'",
        "syntax.yml": "x: [",
        "endless.yml": "a: &a [*a]",
        "label.yml": "schema_version: 0x" + "f" * 4000,
        "locked.yml": "",
    }.items():
        Path(name).write_text(text, encoding="utf-8")
    Path("folder.yml").mkdir()
    Path("link.yml").symlink_to("gone.yml")
    monkeypatch.setattr(os, "access", lambda path, _: Path(path).name != "locked.yml")
    no_file = {
        "locked.yml": "Permission denied",
        "folder.yml": "Expected a regular file",
        "link.yml": "Broken symbolic link",
        "missing.yml": "does not exist",
    }
    expected = no_file | {
        "release.yml": "No migration path",
        "syntax.yml": "line 1, column",
        "endless.yml": "recursive alias",
        "label.yml": "cannot be represented as text",
    }
    done, said = _migrate("--dry-run", "good.yml", *expected)
    assert done == {"good.yml": "would_migrate"}
    assert said.keys() == expected.keys()
    assert all(words in said[name] for name, words in expected.items()), said
    # A path that is not a file stops the whole run before anything is written.
    before = set(tmp_path.iterdir())
    done, said = _migrate("good.yml", *expected)
    assert (done, said.keys()) == ({}, no_file.keys())
    assert set(tmp_path.iterdir()) == before
    done, said = _migrate("good.yml", "syntax.yml")
    assert (done, list(said)) == ({"good.yml": "success"}, ["syntax.yml"])
    _, answer = _run(*COMMANDS["migrate"], "gone/site.yml")
    assert [error["file"] for error in answer["errors"]] == ["old.yml", "site.yml"]


def test_two_files_that_would_become_one_are_both_named(tmp_path, monkeypatch):
    """The third one, whose name is its own, is not."""
    monkeypatch.chdir(tmp_path)
    sources = ["other.yml", "a/site.yml", "b/site.yml"]
    for name in sources:
        Path(name).parent.mkdir(exist_ok=True)
        Path(name).touch()
    done, said = _migrate("-o", "out", *sources)
    assert (done, list(said)) == ({}, sources[1:])
    assert not Path("out").exists()


def test_an_output_folder_that_is_a_file_is_refused(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    sources = ["first.yml", "second.yml"]
    for name in sources:
        Path(name).touch()
    Path("out").write_text("kept", encoding="utf-8")
    done, said = _migrate("-o", "out", *sources)
    assert (done, list(said)) == ({}, sources)
    assert Path("out").read_text(encoding="utf-8") == "kept"


SOIL = Path(__file__).parents[1] / "fixtures" / "soil_observation"


def test_the_files_of_a_soil_conversion_need_names_of_their_own(tmp_path, monkeypatch):
    """The manifest lists each file by its name, without the folder."""
    monkeypatch.chdir(tmp_path)
    for folder in ("site", "forcing"):
        Path(folder).mkdir()
    names = [
        "site/in.dat",
        "forcing/data.dat",
        "site/new.dat",
        "forcing/new.txt",
        "new.json",
    ]
    for index, name in ((1, "forcing/in.dat"), (3, "forcing/new.dat"), (4, "new.dat")):
        clash = [*names[:index], name, *names[index + 1 :]]
        for path, suffix in zip(clash, (".yml", ".txt"), strict=False):
            Path(path).write_bytes((SOIL / f"legacy_method1{suffix}").read_bytes())
        before = set(tmp_path.rglob("*"))
        layer = {"layer_top": 0, "layer_depth": 0.2}
        with pytest.raises(YamlUpgradeError, match="basename"):
            convert_soil_observation_files(*clash, **layer)
        report = convert_soil_observation_files(*clash, **layer, dry_run=True)
        assert "basename" in report["errors"][0]
        assert set(tmp_path.rglob("*")) == before


def test_an_unreadable_forcing_table_is_not_a_fault_of_the_yaml(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    Path("old.yml").write_bytes((SOIL / "legacy_method1.yml").read_bytes())
    Path("old.txt").write_bytes(b"iy id it imin sm\n2026 1 0 0 \xff\n")
    for command, options in COMMANDS.items():
        if "forcing" in command:
            code, answer = _run(*options)
            [error] = answer["errors"]
            assert "utf-8" in error["message"]
            assert (code, "code_name" in error) == (1, False)


# -- Values that are set in Python -------------------------------------------


@pytest.fixture(scope="module")
def loaded():
    return SUEWSConfig.from_dict(sample_with({}))


def _refused_document(report):
    """The words of the one finding about a document that no rule can read."""
    [issue] = report.issues
    assert (issue.rule_id, issue.code, issue.yaml_path, issue.severity) == (
        "invalid_document",
        "document.invalid",
        None,
        "ERROR",
    )
    assert report.verdict == "cannot_run"
    return issue.message


def test_a_value_that_no_rule_can_read_is_named_by_its_type(loaded):
    """The same holds for a value inside a model that stands in the mapping."""
    for value in (pd.Timestamp("2012-01-01"), pd.NaT, pd.Series([1.0]), len):
        kind = type(value).__name__
        document = sample_with({"model.control.start_time": value})
        assert f"'{kind}'" in _refused_document(validate_config(document))
        block = loaded.model.control.model_copy(update={"start_time": value})
        message = _refused_document(
            validate_config(sample_with({"model.control": block}))
        )
        assert "Cannot read the ModelControl model" in message
        assert f"'{kind}'" in message


@pytest.mark.parametrize(
    "path, value",
    [
        ("model.control.forcing.file", Path("forcing.txt")),
        # YAML makes this value of 2011-01-01T00:00:00Z.
        ("model.control.start_time", datetime(2011, 1, 1, tzinfo=UTC)),
        (
            "model.control.start_time",
            datetime(2011, 1, 1, tzinfo=ZoneInfo("Asia/Tokyo")),
        ),
    ],
)
def test_a_value_of_another_type_is_refused_in_its_place(path, value):
    errors = validate_config(sample_with({path: value})).errors
    assert "value.wrong_type" in {issue.code for issue in errors}
    assert {issue.yaml_path for issue in errors} == {path}


def _loop():
    """A list that holds itself."""
    items = []
    items.append(items)
    return items


def test_a_value_that_cannot_be_copied_is_named(loaded):
    document = sample_with({})
    document["_metadata"] = {"lock": Lock()}
    with pytest.raises(GraphError, match="object of type 'lock'"):
        SUEWSConfig.from_dict(document)
    model = loaded.model_copy(deep=True)
    model.model.control = model.model.control.model_copy(update={"start_time": Lock()})
    [issue] = validate_config(model).issues
    assert issue.rule_id == "invalid_model_state"
    assert "Could not snapshot configuration safely" in issue.message


def test_a_mapping_that_unfolds_without_end_is_refused():
    """One list can stand in many places in Python, as an alias does in a file."""
    twice = [0]
    for _ in range(22):
        twice = [twice, twice]
    for value, reason in ((twice, "repeated entries"), (_loop(), "recursive alias")):
        document = sample_with({}) | {"notes": value}
        assert reason in _refused_document(validate_config(document))
        with pytest.raises(GraphError, match=reason):
            SUEWSConfig.from_dict(document)


def test_numpy_values_count_as_the_numbers_they_hold():
    plain = {"sites[0].properties.lat": 100.0, "sites[0].properties.z": [1.0, 2.0]}
    numpy = {
        "sites[0].properties.lat": np.float64(100.0),
        "sites[0].properties.z": np.array([1.0, 2.0]),
    }
    found, expected = (
        sorted(
            (issue.code, issue.yaml_path or "")
            for issue in validate_config(sample_with(values)).errors
        )
        for values in (numpy, plain)
    )
    assert found == expected


def _blocks(model, *paths):
    """The sample as a mapping, with the blocks at *paths* taken from *model*."""
    document = sample_with({})
    for path in paths:
        holder, block = document, model
        for key in path[:-1]:
            holder = holder[key]
        for key in path:
            block = block[key] if isinstance(key, int) else getattr(block, key)
        holder[path[-1]] = block
    return document


SITE = ("sites", 0)
COVER = (*SITE, "properties", "land_cover")


def _findings(document):
    report = validate_config(document, mode="dev")
    # A message may list the same fields in the order of the model.
    return report.verdict, sorted(
        (issue.severity, issue.code, issue.yaml_path or "", len(issue.message))
        for issue in report.issues
    )


def _read_only(value):
    """The same document in mappings and sequences that nobody can change."""
    if isinstance(value, dict):
        return MappingProxyType({
            key: _read_only(child) for key, child in value.items()
        })
    return tuple(map(_read_only, value)) if isinstance(value, list) else value


def test_a_model_in_place_of_a_block_reads_like_the_block(loaded):
    expected = _findings(sample_with({}))
    assert _findings(_read_only(sample_with({}))) == expected
    for paths in (
        [("model",), SITE],
        [("model", "physics", "stebbs"), (*SITE, "properties")],
        [
            (*COVER, "paved"),
            (*SITE, "properties", "anthropogenic_emissions", "co2"),
            (*SITE, "initial_states"),
        ],
    ):
        assert _findings(_blocks(loaded, *paths)) == expected


def test_an_edit_in_a_block_that_the_file_left_out_is_checked():
    """The model knows which fields were written; the edited one is none of them."""
    config = SUEWSConfig.from_dict(
        sample_with({"model.control.output": ..., "sites[0].initial_states.paved": ...})
    )
    config.model.control.output.freq = -5
    config.sites[0].initial_states.paved.state = -999.0
    document = _blocks(config, ("model",), (*SITE, "initial_states"))
    report = validate_config(document, mode="dev")
    assert {issue.yaml_path for issue in report.errors} >= {
        "model.control.output.freq",
        "sites[0].initial_states.paved.state",
    }


def test_a_block_that_lost_a_field_is_refused(loaded):
    control = loaded.model.control.model_copy()
    del control.tstep
    message = _refused_document(
        validate_config(sample_with({"model.control": control}))
    )
    assert "Cannot read the ModelControl model" in message
    assert "tstep" in message


# -- A loaded model ----------------------------------------------------------


def test_a_model_that_unfolds_without_end_is_refused(loaded, tmp_path):
    """Nothing is run or written after the refusal."""
    itself = loaded.model_copy(deep=True)
    itself.__pydantic_extra__ = {"x": itself}
    deep = loaded.model_copy(deep=True)
    deep.__pydantic_extra__ = {"x": yaml.safe_load(_nested(200))}
    target = tmp_path / "out.yml"
    for model, reason in ((itself, "recursive alias"), (deep, "depth")):
        simulation = SimpleNamespace(
            _config=model, _df_forcing=object(), _checkpoint=object()
        )
        for report in (validate_config(model), assess_simulation_readiness(simulation)):
            assert reason in _refused_document(report)
        for export in (
            model.revalidate,
            model.validate_for_engine,
            lambda model=model: model.to_yaml(str(target)),
        ):
            with pytest.raises(GraphError, match=reason):
                export()
    assert not target.exists()


def test_a_validation_leaves_the_model_as_it_was():
    """The rules look at a copy, which also keeps which fields were written."""
    model = SUEWSConfig()
    model.__pydantic_extra__ = {"notes": ["kept"]}
    before = model.model_dump(), set(model.model_fields_set)
    validate_config(model, science_fixes="apply")
    assert (model.model_dump(), model.model_fields_set) == before


# -- Sites that are not a list -----------------------------------------------


BAD_SITES = ["17", '"invalid"', "{gridiv: 1}"]


@pytest.mark.parametrize("sites", BAD_SITES)
def test_sites_that_are_not_a_list_are_refused(sites, tmp_path):
    """A unique lineage works as a number or text. Only conversion adds a notice."""
    source = tmp_path / "input.yml"
    for label in ("2026.4", '"2026.4"', CURRENT_SCHEMA_VERSION):
        text = f"schema_version: {label} # a note\nsites: {sites}\n"
        source.write_text(text, encoding="utf-8")
        document = load_user_yaml(text)
        result = to_current_schema(document)
        assert result.source_label is None
        assert result.document == {
            **document, "schema_version": str(document["schema_version"])
        }
        for load, given in (
            (SUEWSConfig.from_yaml, source),
            (SUEWSConfig.from_dict, document),
        ):
            with pytest.raises(
                ValueError, match=r"sites\s+Input should be a valid list"
            ):
                load(given)
        assert document == load_user_yaml(text)
        report = validate_config(source, write_outputs=True)
        [issue] = [issue for issue in report.issues if issue.yaml_path == "sites"]
        assert (issue.code, issue.severity) == ("value.wrong_type", "ERROR")
        labels = [i for i in report.issues if i.yaml_path == "schema_version"]
        if label == CURRENT_SCHEMA_VERSION:
            assert not labels
        else:
            [notice] = labels
            assert (notice.code, notice.severity) == ("document.schema_older", "WARNING")
            assert "original file" in notice.message and "suews convert" not in notice.message
        published = (tmp_path / "updated_input.yml").read_text(encoding="utf-8")
        assert published.endswith(text)


@pytest.mark.parametrize("sites", BAD_SITES)
@pytest.mark.parametrize("label", ["2026.5", '"2026.5"', '"2025.12"', '"0.1"'])
def test_invalid_sites_fit_no_release_that_wrote_the_label(label, sites, tmp_path):
    """Even the single writer of 2026.5 requires a content match before conversion."""
    source, target = tmp_path / "input.yml", tmp_path / "new.yml"
    text = f"schema_version: {label} # a note\nsites: {sites}\n"
    source.write_text(text, encoding="utf-8")
    document = load_user_yaml(text)
    reason = f"label '{document['schema_version']}': no release fits"
    code, response = _run("convert", "--json", "-i", source, "-o", target)
    assert code == 1 and not target.exists()
    [error] = response["errors"]
    assert reason in error["message"] and "sites: wrong type: expected a list" in error["message"]
    assert "original file" in error["message"] and "suews convert" not in error["message"]
    for load, given in ((SUEWSConfig.from_yaml, source), (SUEWSConfig.from_dict, document)):
        with pytest.raises(ValueError) as caught:
            load(given)
        assert error["message"] in str(caught.value)

    report = validate_config(source, write_outputs=True)
    assert report.verdict == "cannot_run"
    [head, place] = [i for i in report.errors if i.rule_id == "schema_version"]
    assert (head.yaml_path, head.code) == ("schema_version", "document.schema_unsupported")
    assert reason in head.message
    assert (place.yaml_path, place.code) == ("sites", "value.wrong_type")
    assert "expected a list" in place.message
    assert not any(i.rule_id == "schema_converted" for i in report.issues)
    assert not (tmp_path / "updated_input.yml").exists()
    assert document == load_user_yaml(text) and source.read_text(encoding="utf-8") == text


@pytest.mark.parametrize(
    "label, sites, physics, reason",
    [
        ("2026.6.dev32", None, {"emissions": True}, "sites must be a list of mappings"),
        ("2026.6.dev32", [None], {"emissions": True}, "sites[0] must be a mapping"),
        ("2026.6.dev8", {"gridiv": 1}, {"soil_moisture_deficit": 1}, "xsmd forcing"),
    ],
)
def test_invalid_sites_do_not_hide_a_converter_refusal(label, sites, physics, reason, tmp_path):
    document = {"schema_version": label, "model": {"physics": physics}, "sites": sites}
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    with pytest.raises(YamlUpgradeError) as refused:
        upgrade_yaml(source, target)
    assert reason in str(refused.value) and not target.exists()
    for load, given in ((SUEWSConfig.from_yaml, source), (SUEWSConfig.from_dict, document)):
        with pytest.raises(ValueError) as caught:
            load(given)
        assert reason in str(caught.value)
    report = validate_config(source, write_outputs=True)
    [failure] = report.errors
    assert failure.code == "document.schema_unsupported" and reason in failure.message
    if label == "2026.6.dev8":
        assert "original file" in failure.message and "suews convert" not in failure.message
    assert not (tmp_path / "updated_old.yml").exists()


def _check_unchecked_sites_error(document, tmp_path):
    source = tmp_path / "input.yml"
    text = yaml.safe_dump(document)
    source.write_text(text, encoding="utf-8")
    kind = type(document["sites"]).__name__
    for load, given in (
        (SUEWSConfig.from_yaml, source),
        (SUEWSConfig.from_dict, document),
    ):
        with pytest.raises(ValueError) as caught:
            load(given, use_conditional_validation=False)
        assert str(caught.value) == f"sites\n  Input should be a valid list (got {kind})"
    assert document == load_user_yaml(text)
    assert source.read_text(encoding="utf-8") == text


@pytest.mark.parametrize("sites", BAD_SITES)
@pytest.mark.parametrize(
    ("label", "soil"),
    [
        ("2026.6.dev32", "true"),
        ("2026.6.dev32", "observed"),
        (CURRENT_SCHEMA_VERSION, "observed"),
    ],
)
def test_unchecked_observed_soil_requires_a_site_list(label, soil, sites, tmp_path):
    document = load_user_yaml(
        f"schema_version: {label}\n"
        f"model:\n  physics:\n    soil_moisture: {soil}\n"
        f"sites: {sites}\n"
    )
    _check_unchecked_sites_error(document, tmp_path)


@pytest.fixture
def dev24_with_irrfrac():
    original = sample_with({"schema_version": "2026.6.dev24", "model.physics.emissions": True})
    [site] = original["sites"]
    paved = site["properties"]["land_cover"]["paved"]
    paved["irrfrac"] = paved.pop("irrigation_fraction")
    return original


def test_unchecked_loading_refuses_unmigrated_sites(dev24_with_irrfrac, tmp_path):
    [site] = dev24_with_irrfrac["sites"]
    _check_unchecked_sites_error(dev24_with_irrfrac | {"sites": site}, tmp_path)


def test_to_current_schema_migrates_sites_after_repair(dev24_with_irrfrac):
    [site] = dev24_with_irrfrac["sites"]
    original = dev24_with_irrfrac | {"sites": site}
    result = to_current_schema(original)
    assert result.source_label is None and result.document == original
    assert result.document["sites"] is not site

    result.document["sites"] = [result.document["sites"]]
    converted = to_current_schema(result.document)
    assert converted.source_label == original["schema_version"]
    assert converted.document["schema_version"] == CURRENT_SCHEMA_VERSION
    paved = converted.document["sites"][0]["properties"]["land_cover"]["paved"]
    assert "irrfrac" not in paved
    old_paved = site["properties"]["land_cover"]["paved"]
    assert paved["irrigation_fraction"] == old_paved["irrfrac"]
    assert converted.document["model"]["physics"]["emissions"] == {"heat": "L11"}


def test_fixing_sites_in_the_published_copy_still_migrates_old_fields(
    tmp_path, dev24_with_irrfrac
):
    """A missing list dash must not strand dev24 spellings under a current label."""
    original = dev24_with_irrfrac
    [site] = original["sites"]
    paved = site["properties"]["land_cover"]["paved"]
    source = tmp_path / "site.yml"
    text = "# Site survey\n" + yaml.safe_dump(original | {"sites": site}, sort_keys=False)
    source.write_text(text, encoding="utf-8")

    report = validate_config(source, write_outputs=True, science_fixes="apply")
    assert any(i.yaml_path == "sites" and i.code == "value.wrong_type" for i in report.errors)
    published = (tmp_path / "updated_site.yml").read_text(encoding="utf-8")
    assert published.endswith(text)
    repaired = load_user_yaml(published)
    repaired["sites"] = [repaired["sites"]]
    converted = to_current_schema(repaired).document
    assert converted == to_current_schema(original).document
    current = converted["sites"][0]["properties"]["land_cover"]["paved"]
    assert "irrfrac" not in current and current["irrigation_fraction"] == paved["irrfrac"]
    assert converted["model"]["physics"]["emissions"] == {"heat": "L11"}


# -- Notes in the published file ---------------------------------------------


def _republished(text, **changes):
    """Publish a document that was read from *text*."""
    return engine.phase_a._dump_yaml_text(
        load_user_yaml(text) | changes, source_text=text
    )


def test_the_published_file_keeps_the_notes_of_its_author():
    for text, published in (
        ("# Survey\n\nx: 1 # one\ny: [2]\n", "# Survey\n\nx: 1 # one\ny:\n- 2\n"),
        ("sites:\n- x: 1 # first\n- x: 1 # second\n",) * 2,
        # The quotes go, and the note must not become part of the value.
        ("x: 'abc'#text\n", "x: abc #text\n"),
        ("m: &m\n  <<: *m\n  x: 1 # note\n", "m:\n  x: 1 # note\n"),
    ):
        assert _republished(text) == published
        assert load_user_yaml(published) == load_user_yaml(text)
    for end in ("\x85", "\u2028", "\u2029", "\r\n"):
        text = f"# Survey{end}x: 1 # one{end}"
        assert _republished(text) == "# Survey\nx: 1 # one\n"


def test_a_note_on_a_value_that_changed_is_dropped():
    assert _republished("# Survey\nx: 2 # two\n", x=1) == "# Survey\nx: 1\n"


def test_the_note_of_a_parameter_that_is_gone_goes_with_it(tmp_path):
    source = tmp_path / "input.yml"
    source.write_text(
        "# Survey of 2024\n"
        "schema_version: 2026.6.dev27\n"
        "model:\n"
        "  control:\n"
        "    tstep: wrong # ask the site team\n"
        "  physics:\n"
        "    stebbs:\n"
        "      parameters: 1 # chosen by the survey\n"
        "      capacitance: 1\n",
        encoding="utf-8",
    )
    validate_config(source, write_outputs=True)
    published = (tmp_path / "updated_input.yml").read_text(encoding="utf-8")
    assert load_user_yaml(published)["model"]["physics"]["stebbs"] == {
        "capacitance": "provided"
    }
    assert "# Survey of 2024\n" in published
    assert "    tstep: wrong # ask the site team\n" in published
    assert "chosen by the survey" not in published


def test_the_heading_of_the_validator_is_written_once():
    text = "# Updated YAML\n# Written by the site team\n\nsites: [] # inline\n"
    once = engine.restamp_yaml_header(text)
    assert once.endswith(text)
    assert once.count("SUEWS processor") == 1
    assert engine.restamp_yaml_header(once) == once
