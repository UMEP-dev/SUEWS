"""One run reports everything that is wrong, the same by every route (gh#2671, gh#2680).

A row of the rule table holds one problem of one rule. This file holds what no row can:
a problem for each stage of a run, all in one configuration; and values written at two
places, where the row of ``spelling_clash`` holds one pair and this file seven others.
"""

from __future__ import annotations

from collections import Counter
import copy
import json
from pathlib import Path
import re
from typing import Any

from click.testing import CliRunner
from edited_sample import sample_with
from pydantic import ValidationError
import pytest
import yaml

from supy.cmd.validate_config import cli
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation import engine, validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

PHYSICS = "model.physics"
COVER = "sites[0].properties.land_cover.paved"
NESTED = f"{PHYSICS}.storage_heat.ohm.include_qf"
SPLIT = f"{PHYSICS}.kdown_split_method.constant.sw_dn_direct_frac"

Edits = dict[str, Any]
Errors = list[tuple[str, str, str | None]]


def _file(folder: Path, config: dict[str, Any]) -> Path:
    path = folder / "config.yml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    return path


def _clash(path: str) -> tuple[str, str, str]:
    return ("spelling_clash", "field.spelling_clash", path)


NO_FORCING = ("forcing_data", "forcing.invalid", None)
NO_CHECKPOINT = ("restart_readiness", "runtime.restart_invalid", None)

# What each stage of a run finds, in the order of the stages: the change to the sample,
# and the errors by rule, code and path. No forcing file lies beside the configuration.
STAGES: list[tuple[Edits, Errors]] = [
    # The mode: a public run refuses an experimental scheme.
    (
        {f"{PHYSICS}.stebbs.enabled": True},
        [("experimental_features", "scheme.experimental", PHYSICS)],
    ),
    # The structure and the forcing.
    (
        {f"{PHYSICS}.net_radiation": "not_a_scheme"},
        [
            NO_FORCING,
            ("invalid_field_value", "scheme.unknown_name", f"{PHYSICS}.net_radiation"),
        ],
    ),
    # The structure too, without any other error there: values at two places.
    (
        {
            f"{PHYSICS}.snow_use": "enabled",
            f"{PHYSICS}.ohm_inc_qf": "include",
            f"{PHYSICS}.sw_dn_direct_frac": 0.4,
        },
        [
            _clash(f"{PHYSICS}.snow_use"),
            _clash(f"{PHYSICS}.ohm_inc_qf"),
            _clash(f"{PHYSICS}.sw_dn_direct_frac"),
        ],
    ),
    # The rules.
    (
        {f"{COVER}.sfr": 0.53},
        [("land_cover", "land_cover.fraction_sum", f"{COVER}.sfr")],
    ),
    # The model.
    (
        {"sites[0].name": 5},
        [("pydantic_model", "value.wrong_type", "sites[0].name")],
    ),
    # What the engine reads.
    (
        {f"{COVER}.storage_drain_params": ...},
        [("drainage_blocks_present", "field.missing", f"{COVER}.storage_drain_params")],
    ),
]
COMMANDS = {
    "command": (),
    "dry run": ("--dry-run",),
    "dry run with fixes": ("--dry-run", "--science-fixes", "apply"),
}


def _stages(first: int) -> tuple[Edits, Errors, Errors]:
    """Return the problems of all stages from *first* on, all errors, the first ones.

    Values at two places are found while the file is read, before any stage, so they are
    listed wherever the run stops.
    """
    stages = STAGES[first:]
    edits = {path: value for change, _ in stages for path, value in change.items()}
    everything = [error for _, errors in stages for error in errors]
    clashes = [error for error in everything if error[0] == "spelling_clash"]
    return edits, everything, list({*stages[0][1], *clashes})


def _found(report: Any) -> Errors:
    return sorted(((i.rule_id, i.code, i.yaml_path) for i in report.errors), key=str)


def _wrong_records(report: Any) -> list[dict[str, Any]]:
    """Return each record of a rule that disagrees with what the run reports of it."""
    own = Counter(issue.rule_id for issue in report.issues)
    refused = {
        rule_id
        for issue in report.errors
        for rule_id in (issue.rule_id, *issue.also_reported_by)
    }
    return [
        record
        for record in report.rule_evaluations
        if record["issue_count"] != own[record["rule_id"]]
        or record["blocks"] != (record["rule_id"] in refused)
        or record["blocks"] != (record.get("verdict") == "needs_input")
    ]


@pytest.mark.parametrize("first", range(len(STAGES)))
def test_a_run_lists_every_error_or_stops_at_the_first_stage(tmp_path, first) -> None:
    edits, everything, stopped = _stages(first)
    path = _file(tmp_path, sample_with(edits))
    forcing = "on" if first < 2 else "off"

    for go_on, errors in ((True, everything), (False, stopped)):
        report = validate_config(path, forcing=forcing, continue_on_error=go_on)
        assert _found(report) == sorted(errors, key=str)
        assert _wrong_records(report) == []


@pytest.mark.parametrize("restart", [False, True])
def test_what_the_engine_lacks_is_listed_once_when_the_file_can_be_loaded(
    tmp_path, restart
) -> None:
    """Then two checks look for it: the rule, and the one before a run.

    A restart is judged after an error, too, and takes nothing out of the list.
    """
    edits, errors = STAGES[-1]
    path = _file(tmp_path, sample_with(edits))
    checkpoint = tmp_path / "missing.json" if restart else None

    report = validate_config(path, forcing="on", checkpoint=checkpoint)

    errors = [NO_FORCING, *errors, *([NO_CHECKPOINT] if restart else [])]
    assert _found(report) == sorted(errors, key=str)
    assert _wrong_records(report) == []


@pytest.mark.parametrize("options", COMMANDS.values(), ids=COMMANDS)
def test_the_command_lists_what_the_library_lists(tmp_path, options) -> None:
    edits, everything, stopped = _stages(0)
    path = _file(tmp_path, sample_with(edits))
    options = [str(path), "--forcing", "on", "--format", "json", *options]

    for more, expected in ([], everything), (["--stop-on-error"], stopped):
        result = CliRunner().invoke(cli, [*options, *more])

        assert result.exit_code == 1, result.output
        answer = json.loads(result.stdout)
        errors = [
            (error["rule_id"], error["issue_code"], error.get("yaml_path"))
            for error in answer["errors"]
        ]
        assert sorted(errors, key=str) == sorted(expected, key=str)

        # Two of the warnings are on the shares of the surfaces; none is merged.
        report = validate_config(path, forcing="on", continue_on_error=not more)
        warnings = [(item.rule_id, item.message) for item in report.warnings]
        assert [rule_id for rule_id, _ in warnings].count("land_cover") == (
            0 if more else 2
        )
        said = [(item["rule_id"], item["message"]) for item in answer["warnings"]]
        assert said == warnings


def _entry(config: dict[str, Any]) -> Any:
    """Return what reading *config* gives: the clashes, and what the checks judge."""
    return engine._prepare_validation_entry(config, config, None, first_phase="A")


def _refusal(config: dict[str, Any]) -> str:
    """Return the words with which loading refuses a value written at two places."""
    with pytest.raises(ValidationError) as caught:
        SUEWSConfig.model_validate(copy.deepcopy(config))
    (error,) = caught.value.errors()
    return str(error["ctx"]["error"])


# The place to keep, the place to remove, and a value for the second that differs.
CLASHES = [
    (f"{PHYSICS}.leaf_area_index", f"{PHYSICS}.laimethod", 0),
    (f"{PHYSICS}.snow", f"{PHYSICS}.snow_use", "enabled"),
    (NESTED, f"{PHYSICS}.ohm_inc_qf", "include"),
    (NESTED, f"{PHYSICS}.ohmincqf", "include"),
    (NESTED, f"{PHYSICS}.storage_heat.ohm.ohm_inc_qf", "include"),
    (NESTED, f"{PHYSICS}.storage_heat.ohm.ohmincqf", "include"),
    (SPLIT, f"{PHYSICS}.sw_dn_direct_frac", 0.4),
]


@pytest.mark.parametrize(
    ("keep", "remove", "value"), CLASHES, ids=[remove for _, remove, _ in CLASHES]
)
def test_a_value_at_two_places_is_named_once_and_judged_where_it_stays(
    keep, remove, value
) -> None:
    """The check speaks as loading does, and the checks read the place to keep."""
    config = sample_with({remove: value})

    entry = _entry(config)

    (clash,) = entry.clashes
    assert (clash.keep, clash.path) == (keep, remove)
    assert str(clash.error) == _refusal(config)
    assert entry.ranked == sample_with({})
    assert [(issue.rule_id, issue.yaml_path) for issue in entry.entry_issues("A")] == [
        ("spelling_clash", remove)
    ]


OLD_STORAGE = f"{PHYSICS}.storage_heat_method"


@pytest.mark.parametrize(
    ("kept", "judged"),
    [
        ("ohm", {"storage_heat": "ohm", "ohm_inc_qf": "include"}),
        ({"value": "ohm"}, {"storage_heat": {"value": "ohm"}, "ohm_inc_qf": "include"}),
        (
            {"scheme": "ohm", "ref": {}},
            {"storage_heat": {"value": "ohm", "ref": {}}, "ohm_inc_qf": "include"},
        ),
        ({"ohm": {}}, {"storage_heat": {"ohm": {"include_qf": True}}}),
        (1, {"storage_heat": 1, "ohm_inc_qf": "include"}),
        ({"value": 1}, {"storage_heat": {"value": 1}, "ohm_inc_qf": "include"}),
    ],
    ids=str,
)
def test_an_option_only_the_place_to_remove_holds_is_judged_too(kept, judged) -> None:
    """``include_qf`` goes with the heat storage that stays, and is named as written."""
    option = {OLD_STORAGE: {"ohm": {"include_qf": True}}}
    entry = _entry(sample_with({f"{PHYSICS}.storage_heat": kept, **option}))

    assert entry.ranked == sample_with({
        f"{PHYSICS}.{name}": value for name, value in judged.items()
    })
    assert [clash.path for clash in entry.clashes] == [OLD_STORAGE]
    written = entry.written_switch_paths[f"{PHYSICS}.ohm_inc_qf"]
    assert written == f"{OLD_STORAGE}.ohm.include_qf"


@pytest.mark.parametrize(
    "value", [None, 1, "x", [], {}, {"value": None}, {1: 2}], ids=str
)
def test_an_odd_value_at_either_place_is_still_a_clash(value) -> None:
    missed = []
    for keep, remove, other in CLASHES:
        for odd in (keep, remove):
            entry = _entry(sample_with({remove: other, odd: value}))
            if [clash.path for clash in entry.clashes] != [remove]:
                missed.append((keep, remove, odd))

    assert not missed


@pytest.mark.parametrize(
    ("switch", "value"),
    [
        ("storage_heat", {"ohm": {"include_qf": True}, 1: "x", "a": "y"}),
        ("storage_heat", {"ohm": {"include_qf": True, 1: 2, "b": 3}}),
        ("kdown_split_method", {"constant": {"sw_dn_direct_frac": 0.4, 1: 2, "b": 3}}),
    ],
    ids=["scheme", "option", "fraction"],
)
def test_keys_of_two_types_are_no_clash_and_end_in_a_report(switch, value) -> None:
    config = sample_with({f"{PHYSICS}.{switch}": value})

    assert not _entry(config).clashes
    errors = {error.rule_id for error in validate_config(config, forcing="off").errors}
    assert errors
    assert "pipeline_exception" not in errors


def test_the_written_file_keeps_both_places(tmp_path) -> None:
    """The author removes one of them."""
    config = sample_with({remove: value for _, remove, value in CLASHES})

    validate_config(_file(tmp_path, config), write_outputs=True, forcing="off")

    written = (tmp_path / "updated_config.yml").read_text(encoding="utf-8")
    assert yaml.safe_load(written)["model"]["physics"] == config["model"]["physics"]


def test_a_clash_that_reading_missed_is_still_an_error(monkeypatch) -> None:
    config = sample_with({f"{PHYSICS}.laimethod": 0})
    monkeypatch.setattr(engine, "find_spelling_clashes", lambda _, *, schema: ())

    errors = validate_config(config, forcing="off").errors

    (error,) = (error for error in errors if error.rule_id == "normalisation_error")
    assert _refusal(config) in error.message


@pytest.mark.parametrize(
    ("path", "shape", "scheme"),
    [
        # One mapping belongs here: a stray "-" before its first key makes it a list.
        ("sites[0].properties.land_cover.dectr.lai", [{"base_temperature": 5.0}], {}),
        ("model.control.output", [{}], {}),
        # A list belongs here, and SPARTACUS reads it.
        (
            "sites[0].properties.vertical_layers.roofs",
            {"alb": 0.1},
            {f"{PHYSICS}.net_radiation": 1003},
        ),
    ],
)
def test_a_list_and_a_mapping_confused_are_named_beside_the_other_errors(
    path, shape, scheme
) -> None:
    """The search for missing values passes over what has the wrong shape (gh#3151)."""
    report = validate_config(sample_with({**scheme, path: shape, f"{COVER}.sfr": 0.9}))
    found = {(code, where) for _, code, where in _found(report)}
    assert {
        ("value.wrong_type", path),
        ("land_cover.fraction_sum", f"{COVER}.sfr"),
    } <= found
    assert "validator.internal_error" not in {code for code, _ in found}


@pytest.mark.parametrize(
    ("path", "value", "where", "refusal"),
    [
        # One field for each class that defines its own __init__. YAML reads an
        # unquoted "on" as True, which counts as the number 1.
        (
            "model.control.tstep",
            {"value": 300, True: 1},
            "model.control.tstep.1",
            "Keys should be strings",
        ),
        *(
            (path, {0: 1}, f"{path}.0", "Keys should be strings")
            for path in (
                "sites[0].properties.land_cover.dectr.waterdist",
                "sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr",
                "sites[0].properties.stebbs.profile_appliance",
            )
        ),
        # The top level of the file, which has no path.
        ("[0]", 1, None, "Unknown top-level configuration key(s): 0."),
    ],
)
def test_a_number_as_key_is_named_beside_the_other_errors(
    path, value, where, refusal
) -> None:
    """Python would take it as the name of an argument (gh#3171)."""
    config = sample_with({path: value, f"{COVER}.sfr": 0.9})

    errors = validate_config(config).errors
    assert any(e.yaml_path == where and refusal in e.message for e in errors), errors
    codes = {error.code for error in errors}
    assert "land_cover.fraction_sum" in codes
    assert "validator.internal_error" not in codes

    with pytest.raises(ValueError, match=re.escape(refusal)) as refused:
        SUEWSConfig.from_dict(config)
    assert (where or "").replace("sites[0]", "sites[gridiv=1]") in str(refused.value)
