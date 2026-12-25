"""What a run needs besides a correct configuration.

``validate_config`` looks at the forcing, the period, the state that a run starts from
and the compiled model only when it is asked to, and its verdict says how far it got.
One row gives one reason for a verdict; the commands are asked once for each verdict.
The rule table has no rows for this, because its configurations are checked without a
file beside them. The compiled model is replaced by a stand-in here;
``test/native/test_readiness_runtime.py`` compares the verdict with real runs.
"""

from importlib import import_module
import json

from click.testing import CliRunner
from edited_sample import sample_with
import pytest
import yaml

from supy import validate_config
from supy.cmd.validate_config import cli
from supy.suews_checkpoint import SUEWSCheckpoint

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

ALL = ("forcing", "period", "restart", "backend")
ASKED = {"forcing": "on"}
SITE = sample_with({})["sites"][0]
UNNUMBERED = {key: value for key, value in SITE.items() if key != "gridiv"}


def _streamed(*groups):
    """The output written while the model runs, in these *groups*."""
    return {"model.control.output": {"stream_chunk": 30, "groups": list(groups)}}


@pytest.fixture
def case(tmp_path, short_sample_yaml_path):
    """Write the sample for January 2012, changed as asked, and return its path."""

    def write(changes):
        forcing = short_sample_yaml_path.with_name("Kc_2012_data_60_jan.txt")
        january = {
            "model.control.end_time": "2012-01-31",
            "model.control.forcing.file": str(forcing),
        }
        path = tmp_path / "config.yml"
        text = yaml.safe_dump(sample_with({**january, **changes}), sort_keys=False)
        path.write_text(text, encoding="utf-8")
        return path

    return write


class CompiledModel:
    """A stand-in that writes the expected output, but for the groups given."""

    def __init__(self, **columns):
        run_rust = import_module("supy._run_rust")
        self.columns = {**run_rust._GROUP_DATA_COLS_BY_NAME, **columns}

    def output_group_ncolumns(self):
        return list(self.columns.items())


@pytest.fixture(autouse=True)
def compiled_model(monkeypatch):
    """Let ``supy`` find the stand-in, or what the test puts in its place."""

    def put(load):
        monkeypatch.setattr("supy._run_rust._check_rust_available", load)

    put(CompiledModel)
    return put


# What the configuration changes and what is asked for: the verdict and what is missing.
VERDICTS = {
    "nothing more is asked for": ({}, {}, "config_runnable", ALL),
    "all is there": ({}, ASKED, "run_ready", ()),
    "the forcing comes with the run": (
        {"model.control.forcing.file": None},
        ASKED,
        "config_runnable",
        ALL,
    ),
    "two sites": ({"sites": [SITE, {**SITE, "gridiv": 2}]}, ASKED, "run_ready", ()),
    "streamed output": (_streamed("SUEWS", "DailyState"), ASKED, "run_ready", ()),
    "a gap that a suggestion fills": (
        {"sites[0].initial_states.paved.soilstore": None},
        {**ASKED, "science_fixes": "apply"},
        "run_ready",
        (),
    ),
}


@pytest.mark.parametrize("name", VERDICTS)
def test_the_verdict_says_what_was_looked_at(case, name):
    changes, options, verdict, missing = VERDICTS[name]
    report = validate_config(case(changes), **options)
    assert report.is_valid, report.errors
    assert (report.verdict, report.readiness.missing_for_run_ready) == (
        verdict,
        missing,
    )


DRAINAGE = "sites[0].properties.land_cover.paved.storage_drain_params"
# What the configuration changes and what is asked for: the rule, where and what it says.
REFUSED = {
    "one number for two sites": (
        {"sites": [SITE, SITE]},
        ASKED,
        ("site_gridiv_unique", "sites", "gridiv 1 is shared by sites[0], sites[1]"),
    ),
    "two sites without a number": (
        {"sites": [UNNUMBERED, UNNUMBERED]},
        ASKED,
        ("site_gridiv_unique", "sites", "gridiv 1 is shared by sites[0], sites[1]"),
    ),
    "streamed output in no group": (
        _streamed(),
        ASKED,
        ("restart_readiness", "model.control.output", "names no group"),
    ),
    "streamed output in a group that may change": (
        _streamed("STEBBS"),
        ASKED,
        ("restart_readiness", "model.control.output", "STEBBS are provisional"),
    ),
    "a surface without its drainage": (
        {DRAINAGE: ...},
        ASKED,
        ("drainage_blocks_present", DRAINAGE, "Missing drainage block"),
    ),
    "a surface without its drainage, the forcing not looked at": (
        {DRAINAGE: ...},
        {},
        ("drainage_blocks_present", DRAINAGE, "Missing drainage block"),
    ),
    "a state that is not there": (
        {},
        {**ASKED, "checkpoint": "absent.json"},
        ("restart_readiness", None, "Checkpoint cannot be used for restart"),
    ),
}


@pytest.mark.filterwarnings("ignore:output.groups names provisional:UserWarning")
@pytest.mark.parametrize("name", REFUSED)
def test_a_run_that_cannot_start_is_refused(case, name):
    changes, options, (rule_id, path, words) = REFUSED[name]
    report = validate_config(case(changes), **options)
    assert report.verdict == "cannot_run"
    (error,) = report.errors
    assert (error.rule_id, error.yaml_path) == (rule_id, path)
    assert words in error.message


@pytest.mark.parametrize(
    ("version", "state", "words"),
    [
        (3, {"state": {"members": {}}}, "Checkpoint schema version 3"),
        (
            5,
            {"state": {"members": {"stebbs_state": {"schema_version": 1}}}},
            "stebbs_state",
        ),
    ],
)
def test_a_state_of_an_older_layout_is_refused(case, tmp_path, version, state, words):
    """As an object and from its file, and also when nothing else is asked for."""
    saved = SUEWSCheckpoint(
        checkpoint_schema_version=version,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={1: json.dumps({"checkpoint_schema_version": version, **state})},
    )
    path = case({})
    for options in (
        {"checkpoint": saved},
        {"checkpoint": saved.to_file(tmp_path / "state.json"), **ASKED},
    ):
        report = validate_config(path, **options)
        assert report.verdict == "cannot_run"
        (error,) = report.errors
        assert error.rule_id == "restart_readiness"
        assert words in error.message


def _no_model():
    raise RuntimeError("no compiled model")


@pytest.mark.parametrize(
    ("load", "words"),
    [
        (_no_model, "no compiled model"),
        (lambda: CompiledModel(SUEWS=1), "SUEWS: Python registry expects"),
    ],
    ids=["absent", "another layout"],
)
def test_the_model_does_not_make_the_configuration_wrong(
    case, compiled_model, load, words
):
    """Without a model that fits, the verdict only stops one step earlier."""
    compiled_model(load)
    report = validate_config(case({}), **ASKED)
    assert report.is_valid
    assert (report.verdict, report.readiness.missing_for_run_ready) == (
        "config_runnable",
        ("backend",),
    )
    (record,) = [
        record
        for record in report.rule_evaluations
        if record["rule_id"] == "backend_readiness"
    ]
    assert (record["status"], record["reason"]) == ("blocked", "backend_unavailable")
    assert words in record["error"]


@pytest.mark.parametrize(
    ("changes", "options", "verdict"),
    [
        ({}, ["--forcing", "off"], "config_runnable"),
        ({}, ["--forcing", "on"], "run_ready"),
        ({DRAINAGE: ...}, [], "cannot_run"),
    ],
)
def test_the_commands_give_the_verdict(case, changes, options, verdict):
    path = case(changes)
    files = sorted(path.parent.iterdir())
    code = 1 if verdict == "cannot_run" else 0
    asked = [str(path), *options]

    dry = CliRunner().invoke(cli, ["--dry-run", "--format", "json", *asked])
    answer = json.loads(dry.stdout)
    data = answer["data"]
    assert dry.exit_code == code
    # The sample itself gives a few warnings.
    assert answer["status"] == ("error" if code else "warning")
    assert (data["verdict"], data["files"][0]["verdict"]) == (verdict, verdict)
    assert data["is_valid"] is (code == 0)
    assert sorted(path.parent.iterdir()) == files

    full = CliRunner().invoke(cli, asked)
    assert full.exit_code == code
    assert f"Readiness: {verdict}" in full.output.splitlines()
    text = path.with_name("report_config.txt").read_text(encoding="utf-8")
    assert f"# Readiness: {verdict}" in text.splitlines()
    record = path.with_name("report_config.json").read_text(encoding="utf-8")
    assert json.loads(record)["verdict"] == verdict
