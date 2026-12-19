"""Validation collects every issue; checks that depend on an invalid field are skipped.

By default every check runs, so one report lists everything a user has to
correct. A Phase B rule that reads a field whose own value is invalid (an
unknown scheme name, for example) cannot judge anything that depends on
it: it is recorded as skipped, naming the field, instead of being reported
as a validator fault. The field itself is reported once as a blocking
error by the scientific check, and again by the model check when it runs. ``continue_on_error=False`` keeps the stop-at-first-failure
behaviour.
"""

from __future__ import annotations

import ast
import copy
from functools import lru_cache
from importlib.resources import files
import inspect
import json
from typing import Any

from click.testing import CliRunner
from pydantic import ValidationError as PydanticValidationError
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.core import SUEWSConfig, physics_families, physics_orthogonal
from supy.data_model.core.physics_families import (
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PUBLIC_KEY_ALIASES,
    SpellingClashError,
)
from supy.data_model.validation import engine, validate_config
from supy.data_model.validation.catalogue.rules_core import (
    RuleEvaluationRecord,
    _has_full_config_completion_evidence,
)
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    SEVERITY_ERROR,
    merge_phase_findings,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

INVALID_FIELD = "model.physics.net_radiation"


def _dump_yaml(data, **kwargs):
    return yaml.dump(data, Dumper=getattr(yaml, "CSafeDumper", yaml.SafeDumper), **kwargs)


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    # These tests inspect diagnostics and authored values, never citations.
    sample = yaml.safe_load(text)
    pending = [sample]
    while pending:
        node = pending.pop()
        if isinstance(node, dict):
            node.pop("ref", None)
            pending.extend(node.values())
        elif isinstance(node, list):
            pending.extend(node)
    return sample


def _config(*, bad_scheme: bool = False, sfr_off: bool = False) -> dict[str, Any]:
    cfg = copy.deepcopy(_sample())
    if bad_scheme:
        cfg["model"]["physics"]["net_radiation"] = "not_a_scheme"
    if sfr_off:
        paved = cfg["sites"][0]["properties"]["land_cover"]["paved"]
        paved["sfr"] = {"value": 0.53}
    return cfg


def _rule_ids(report) -> list[str]:
    return [issue.rule_id for phase in report.phases for issue in phase.issues]


def _records(report) -> list[dict[str, Any]]:
    return list(report.rule_evaluations)


def test_rule_reading_an_invalid_scheme_is_skipped_not_failed() -> None:
    """An unknown scheme name skips the rules that read it and is itself reported as an error."""
    # ACT
    report = validate_config(_config(bad_scheme=True))

    # ASSERT
    issues = [issue for phase in report.phases for issue in phase.issues]
    assert not [i for i in issues if i.code == "validator.rule_failed"]
    blocked = [r for r in _records(report) if r.get("blocked_by")]
    assert blocked, "no rule recorded as blocked over the invalid field"
    field_errors = [
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.severity == "ERROR" and issue.yaml_path == INVALID_FIELD
    ]
    assert field_errors, "the invalid field itself is not reported"
    invalid_finding = next(i for i in field_errors if i.rule_id == "invalid_field_value")
    for record in blocked:
        assert record["status"] == "blocked"
        assert record["reason"] == "invalid_input"
        assert record["blocked_by"] == [INVALID_FIELD]
        assert record["rule_id"] in invalid_finding.blocked_rules
    assert report.verdict == "cannot_run"


def test_skip_notice_names_the_field_and_does_not_block() -> None:
    """Blocked checks are not emitted as findings; they appear on the invalid-field error."""
    report = validate_config(_config(bad_scheme=True))

    assert not [
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "validator.rule_skipped"
    ]
    invalid_finding = next(
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.rule_id == "invalid_field_value" and issue.yaml_path == INVALID_FIELD
    )
    blocked_ids = sorted(
        r["rule_id"]
        for r in _records(report)
        if r.get("status") == "blocked" and INVALID_FIELD in (r.get("blocked_by") or ())
    )
    assert list(invalid_finding.blocked_rules) == blocked_ids
    assert invalid_finding.to_finding_dict()["blocked_rules"] == blocked_ids


@pytest.mark.parametrize("continue_on_error", [None, True])
def test_default_collects_issues_from_every_check(continue_on_error) -> None:
    """A science error does not hide a model error: both are in one report."""
    kwargs = {} if continue_on_error is None else {"continue_on_error": True}
    report = validate_config(_config(bad_scheme=True, sfr_off=True), **kwargs)

    assert [p.phase for p in report.phases] == ["A", "B", "C"]
    rule_ids = _rule_ids(report)
    assert "land_cover" in rule_ids
    assert any(
        issue.rule_id == "land_cover"
        and issue.code == "land_cover.fraction_sum"
        for issue in report.errors
    )
    by_phase = {
        phase.phase: {
            issue.rule_id
            for issue in phase.issues
            if issue.severity == "ERROR" and issue.yaml_path == INVALID_FIELD
        }
        for phase in report.phases
    }
    # The invalid field is merged across stages by (rule_id, path) and reported once.
    assert "invalid_field_value" in by_phase["B"]
    assert not by_phase["C"]


def test_an_invalid_nested_stebbs_selector_is_named_at_its_own_path() -> None:
    """A STEBBS option is reported under ``model.physics.stebbs``, where it is written."""
    cfg = _config()
    cfg["model"]["physics"]["stebbs"].update(enabled=True, setpoint="not_a_scheme")

    report = validate_config(cfg, mode="dev")

    paths = {
        issue.yaml_path
        for phase in report.phases
        for issue in phase.issues
        if issue.rule_id == "invalid_field_value"
    }
    assert paths == {"model.physics.stebbs.setpoint"}
    blocked = {
        path
        for record in _records(report)
        for path in record.get("blocked_by") or ()
    }
    assert blocked == {"model.physics.stebbs.setpoint"}
    records = {r["rule_id"]: r for r in _records(report)}
    assert records["setpoint"]["blocked_by"] == ["model.physics.stebbs.setpoint"]


def test_an_invalid_stebbs_capacitance_is_named_as_written() -> None:
    """An invalid STEBBS switch is reported once under its written path and blocks dependents."""
    cfg = _config()
    cfg["model"]["physics"]["stebbs"]["enabled"] = True
    cfg["model"]["physics"]["stebbs"]["capacitance"] = "not_a_scheme"

    report = validate_config(cfg, mode="dev")

    path = "model.physics.stebbs.capacitance"
    paths = {
        issue.yaml_path
        for phase in report.phases
        for issue in phase.issues
        if issue.rule_id == "invalid_field_value"
    }
    assert paths == {path}
    blocked = {
        blocked_path
        for record in _records(report)
        for blocked_path in record.get("blocked_by") or ()
    }
    assert blocked == {path}


def test_an_invalid_emissions_name_skips_the_option_dependency_check() -> None:
    """The option-dependency check reads ``emissions``; an unknown name skips it."""
    cfg = _config()
    cfg["model"]["physics"]["emissions"] = {"value": "not_a_scheme"}

    report = validate_config(cfg)

    records = {r["rule_id"]: r for r in _records(report)}
    assert records["option_dependencies"]["status"] == "blocked"
    assert records["option_dependencies"]["reason"] == "invalid_input"
    assert records["option_dependencies"]["blocked_by"] == ["model.physics.emissions"]


def test_an_invalid_selector_does_not_hide_the_land_cover_findings() -> None:
    """The surface-fraction sum is still checked when ``soil_moisture`` names no scheme."""
    cfg = _config(sfr_off=True)
    cfg["model"]["physics"]["soil_moisture"] = "not_a_scheme"

    report = validate_config(cfg)

    rule_ids = _rule_ids(report)
    assert "land_cover" in rule_ids
    assert any(
        issue.rule_id == "land_cover"
        and issue.code == "land_cover.fraction_sum"
        for issue in report.errors
    )
    assert "invalid_field_value" in rule_ids


def _missing_drainage(cfg: dict[str, Any]) -> dict[str, Any]:
    cfg["sites"][0]["properties"]["land_cover"]["paved"].pop("storage_drain_params")
    return cfg


def test_an_unrelated_error_does_not_hide_the_engine_contract(tmp_path) -> None:
    """A missing forcing file does not hide a missing drainage block.

    The forcing file named by the sample is not beside the written config, so
    the structural check fails on it; the configuration itself is still
    checked against the engine contract. ``continue_on_error=False`` stops at
    the forcing error as before.
    """
    path = tmp_path / "config.yml"
    path.write_text(
        _dump_yaml(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )

    report = validate_config(path, forcing="on")
    rule_ids = [issue.rule_id for issue in report.errors]
    assert "forcing_data" in rule_ids
    contract = [i for i in report.errors if i.rule_id == "drainage_blocks_present"]
    assert contract and "storage_drain_params" in contract[0].message

    stopped = validate_config(path, forcing="on", continue_on_error=False)
    assert [i.rule_id for i in stopped.errors] == ["forcing_data"]


# Every place a value can be written twice, as (place to keep, place to
# remove): the two spellings of each aliased field, and the two forms of the
# values a fold moves (OHMIncQF, the constant kdown direct fraction). These
# are the forms the loader's folds refuse (``fold_physics_spellings`` and the
# STEBBS alias fold); ``test_each_case_is_refused_by_the_loader_as_listed``
# ties each row to the loader's own refusal.
_OHM = "model.physics.storage_heat.ohm.include_qf"
_CLASH_CASES = [
    *(
        (f"model.physics.{new}", f"model.physics.{old}")
        for new, old in PHYSICS_PUBLIC_KEY_ALIASES.items()
    ),
    *(
        (f"model.physics.stebbs.{new}", f"model.physics.stebbs.{old}")
        for new, old in STEBBS_PUBLIC_KEY_ALIASES.items()
    ),
    *((_OHM, f"model.physics.{flat}") for flat in ("ohm_inc_qf", "ohmincqf")),
    *(
        (_OHM, f"model.physics.storage_heat.ohm.{inner}")
        for inner in ("ohm_inc_qf", "ohmincqf")
    ),
    (
        "model.physics.kdown_split_method.constant.sw_dn_direct_frac",
        "model.physics.sw_dn_direct_frac",
    ),
]
_CASE_IDS = [remove.removeprefix("model.physics.") for _, remove in _CLASH_CASES]
# One row of each form, where every row behaves alike: a public alias,
# flat OHMIncQF beside the nested form, a second spelling inside
# ``storage_heat.ohm``, and the flat kdown fraction.
_ONE_CASE_PER_FORM = [
    _CLASH_CASES[0],
    (_OHM, "model.physics.ohm_inc_qf"),
    (_OHM, "model.physics.storage_heat.ohm.ohm_inc_qf"),
    _CLASH_CASES[-1],
]
_ONE_CASE_PER_FORM_IDS = [
    remove.removeprefix("model.physics.") for _, remove in _ONE_CASE_PER_FORM
]


def _parent(cfg: dict[str, Any], dotted: str) -> tuple[dict[str, Any], str]:
    *parents, leaf = dotted.split(".")
    for key in parents:
        cfg = cfg[key]
    return cfg, leaf


def _clash_config(*cases: tuple[str, str], stebbs_value: bool = False) -> dict:
    """The sample with each case's kept value also written at its other place."""
    cfg = _config()
    for keep, remove in cases:
        block, leaf = _parent(cfg, keep)
        target, other = _parent(cfg, remove)
        target[other] = copy.deepcopy(block[leaf])
    if stebbs_value:
        cfg["model"]["physics"]["stebbs"]["value"] = 1
    return cfg


def _clash_file(tmp_path, *cases: tuple[str, str], stebbs_value: bool = False):
    """:func:`_clash_config` written to a file; no forcing file beside it."""
    path = tmp_path / "config.yml"
    cfg = _clash_config(*cases, stebbs_value=stebbs_value)
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    return path


def _loader_refusal(cfg: dict[str, Any]) -> SpellingClashError:
    """The clash the loader itself refuses *cfg* with."""
    with pytest.raises(PydanticValidationError) as caught:
        SUEWSConfig.model_validate(cfg)
    refused = [
        err["ctx"]["error"]
        for err in caught.value.errors()
        if isinstance(err.get("ctx", {}).get("error"), SpellingClashError)
    ]
    assert len(refused) == 1, caught.value.errors()
    return refused[0]


@pytest.mark.parametrize(("keep", "remove"), _CLASH_CASES, ids=_CASE_IDS)
def test_each_case_is_refused_by_the_loader_as_listed(keep: str, remove: str) -> None:
    """Each row is a clash the loader refuses, naming the same place to remove."""
    refusal = _loader_refusal(_clash_config((keep, remove)))

    block = "model.physics.stebbs." if ".stebbs." in remove else "model.physics."
    assert block + refusal.remove == remove
    assert block + refusal.keep == keep


def test_no_fold_refuses_two_places_with_a_plain_value_error() -> None:
    """A fold that refuses a value written twice raises the shared clash type.

    The entry's scan recognises only :class:`SpellingClashError`, so a new
    two-place refusal written as a plain ``ValueError`` would be reported by
    the later checks instead, and more than once.
    """
    plain = []
    for module in (physics_families, physics_orthogonal):
        tree = ast.parse(inspect.getsource(module))
        for node in ast.walk(tree):
            if not (
                isinstance(node, ast.Raise)
                and isinstance(node.exc, ast.Call)
                and getattr(node.exc.func, "id", None) == "ValueError"
            ):
                continue
            text = " ".join(
                part.value
                for part in ast.walk(node.exc)
                if isinstance(part, ast.Constant) and isinstance(part.value, str)
            )
            if "are present" in text or "spellings" in text:
                plain.append(f"{module.__name__}:{node.lineno}")
    assert plain == []


def _is_repeat(issue) -> bool:
    """True for the findings each check used to repeat a clash as."""
    return (
        issue.code == "document.normalisation_failed"
        or (issue.category == "INITIALIZATION" and issue.yaml_path == "model.control")
        or (issue.rule_id == "pydantic_model" and issue.code == "value.invalid")
    )


def _clash_issues(report) -> list:
    return [i for i in report.errors if i.rule_id == "spelling_clash"]


def _other_errors(report) -> list[tuple[str, str | None, str]]:
    """Every error but the clashes, as (code, path, message), sorted."""
    clashes = {id(i) for i in _clash_issues(report)}
    return sorted(
        (i.code, i.yaml_path, i.message)
        for i in report.errors
        if id(i) not in clashes
    )


def _expected_clash_paths(cases):
    # The current OHM block outranks the flat keys, with the canonical
    # internal name first among the alternatives in that block.
    paths = [remove for keep, remove in cases if keep != _OHM]
    ohm = [remove for keep, remove in cases if keep == _OHM]
    if ohm:
        paths.append(max(ohm, key=lambda path: path.count(".")))
    return sorted(paths)


def _assert_each_clash_once_beside_the_other_faults(report, cases, without) -> None:
    """*report* is *without* (the same file minus the clashes) plus each clash once."""
    clashes = _clash_issues(report)
    # One issue per quantity. Every displaced path must still be named.
    assert sorted(i.yaml_path for i in clashes) == _expected_clash_paths(cases)
    ohm = [remove for keep, remove in cases if keep == _OHM]
    if ohm:
        [issue] = [i for i in clashes if "include_qf" in i.message]
        if len(ohm) == 1:
            assert issue.yaml_path == ohm[0]
            assert issue.message == str(_loader_refusal(_clash_config((_OHM, ohm[0]))))
        else:
            listed = issue.message.split("(", 1)[1].split(")", 1)[0].split(", ")
            assert sorted(listed) == sorted(
                path.removeprefix("model.physics.") for path in [_OHM, *ohm]
            )
    assert {i.rule_id for i in clashes} == {"spelling_clash"}
    for clash in clashes:
        assert [i for i in report.errors if clash.message in i.message] == [clash]
    assert not [issue for issue in report.errors if _is_repeat(issue)]
    # Every other check ran and found exactly what it finds without the clash.
    assert _other_errors(report) == _other_errors(without)
    assert [p.phase for p in report.phases] == [p.phase for p in without.phases]
    assert report.verdict == "cannot_run"


def _validate_with_and_without(tmp_path, cases, *, faults=None, **kwargs):
    """Validate the clash file, then the same path with the clashes removed."""
    path = _clash_file(tmp_path, *cases)
    if faults is not None:
        cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
        faults(cfg)
        path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    report = validate_config(path, **kwargs)
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    for _, remove in cases:
        block, leaf = _parent(cfg, remove)
        del block[leaf]
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    return report, validate_config(path, **kwargs)


def _out_of_range_and_missing(cfg: dict[str, Any]) -> None:
    """Two faults no clash touches: a latitude out of range, a missing scheme."""
    cfg["sites"][0]["properties"]["lat"] = {"value": 500.0}
    del cfg["model"]["physics"]["net_radiation"]


@pytest.mark.parametrize(
    ("keep", "remove"), _ONE_CASE_PER_FORM, ids=_ONE_CASE_PER_FORM_IDS
)
def test_other_faults_beside_a_clash_are_all_reported(
    tmp_path, keep: str, remove: str
) -> None:
    """A clash hides nothing: every check still judges the rest (gh#2671).

    The clash is found at the entry, in the loader's own words; every check
    reads the document without the duplicate, so the missing forcing file,
    the latitude out of range and the missing scheme are reported exactly as
    without the clash. (With ``continue_on_error=False`` the run stops at the
    first failure; all eight clashes in one file cover that mode and every
    row; the command's test below ties every row to the loader's words.)
    """
    case = (keep, remove)

    report, without = _validate_with_and_without(
        tmp_path, [case], faults=_out_of_range_and_missing, forcing="on"
    )

    _assert_each_clash_once_beside_the_other_faults(report, [case], without)
    assert "forcing_data" in {i.rule_id for i in report.errors}
    [clash] = _clash_issues(report)
    assert clash.message == str(_loader_refusal(_clash_config(case)))
    paths = {i.yaml_path for i in report.errors}
    assert "model.physics.net_radiation" in paths
    assert any("lat" in (p or "") for p in paths), paths


@pytest.mark.parametrize("continue_on_error", [True, False])
def test_every_clash_in_one_file_is_named_once_by_the_library(
    tmp_path, continue_on_error: bool
) -> None:
    """Every case in one file: the loader stops at the first; the entry names all."""
    report, without = _validate_with_and_without(
        tmp_path, _CLASH_CASES, forcing="on", continue_on_error=continue_on_error
    )

    _assert_each_clash_once_beside_the_other_faults(report, _CLASH_CASES, without)


_COMMAND_ROUTES = pytest.mark.parametrize(
    "extra",
    [(), ("--dry-run",), ("--dry-run", "--science-fixes", "apply")],
    ids=["run", "dry-run", "dry-run-apply"],
)


def _command_errors(path, extra: tuple[str, ...]) -> list[dict[str, Any]]:
    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "on", "--format", "json", *extra]
    )
    assert result.exit_code != 0
    return json.loads(result.output).get("errors", [])


def _assert_each_message_once(errors: list[dict[str, Any]], messages) -> None:
    for message in messages:
        named = [e for e in errors if message in e.get("message", "")]
        assert len(named) == 1, (message, errors)
    assert any("Forcing file not found" in e.get("message", "") for e in errors)


@_COMMAND_ROUTES
@pytest.mark.parametrize(("keep", "remove"), _CLASH_CASES, ids=_CASE_IDS)
def test_a_spelling_clash_is_reported_once_beside_a_missing_forcing_file_by_the_command(
    tmp_path, keep: str, remove: str, extra: tuple[str, ...]
) -> None:
    """The command and both dry runs report the same two faults, the clash once.

    All JSON envelope routes carry the validator's problem code as
    ``issue_code`` and its location as ``yaml_path`` (gh#2874).
    """
    case = (keep, remove)
    path = _clash_file(tmp_path, case)
    message = str(_loader_refusal(_clash_config(case)))

    errors = _command_errors(path, extra)

    _assert_each_message_once(errors, [message])
    [clash] = [e for e in errors if message in e.get("message", "")]
    assert (clash.get("issue_code"), clash.get("yaml_path")) == (
        "field.spelling_clash",
        remove,
    )
    assert clash.get("rule_id") == "spelling_clash"
    assert not any(e.get("rule_id") == "pydantic_model" for e in errors)


@_COMMAND_ROUTES
def test_every_clash_in_one_file_is_named_once_by_the_command(
    tmp_path, extra: tuple[str, ...]
) -> None:
    """Every case in one file: each command route names each clash once."""
    path = _clash_file(tmp_path, *_CLASH_CASES)
    messages = [i.message for i in _clash_issues(validate_config(path))]
    assert len(messages) == len(_expected_clash_paths(_CLASH_CASES))

    errors = _command_errors(path, extra)

    _assert_each_message_once(errors, messages)
    if not extra:
        assert sorted(
            e.get("yaml_path")
            for e in errors
            if e.get("rule_id") == "spelling_clash"
        ) == _expected_clash_paths(_CLASH_CASES)


@pytest.mark.parametrize(("keep", "remove"), _ONE_CASE_PER_FORM, ids=_ONE_CASE_PER_FORM_IDS)
def test_the_published_file_keeps_both_places(tmp_path, keep: str, remove: str) -> None:
    """``write_outputs=True`` publishes the updated YAML from the file as written.

    The structure check now judges a clash file (on master it stopped at the
    clash and published nothing), and the published file keeps the
    duplicate for its author to remove: loading it refuses the same clash.
    """
    case = (keep, remove)
    path = _clash_file(tmp_path, case)

    validate_config(path, write_outputs=True)

    published = tmp_path / "updated_config.yml"
    assert published.exists()
    cfg = yaml.safe_load(published.read_text(encoding="utf-8"))
    assert str(_loader_refusal(cfg)) == str(_loader_refusal(_clash_config(case)))


def test_stopping_at_the_first_failure_stops_after_the_clash(tmp_path) -> None:
    """With ``continue_on_error=False`` a clash is the first failure.

    The clash is found at the entry, so the run stops after the structure
    check as at any other structural error: a latitude out of range beside it
    is reported only when the run goes on (``continue_on_error=True``).
    """
    case = _CLASH_CASES[0]
    cfg = _clash_config(case)
    cfg["sites"][0]["properties"]["lat"] = {"value": 500.0}
    path = tmp_path / "config.yml"
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")

    stopped = validate_config(path, forcing="off", continue_on_error=False)
    collected = validate_config(path, forcing="off", continue_on_error=True)

    assert [p.phase for p in stopped.phases] == ["A"]
    assert [(i.rule_id, i.yaml_path) for i in stopped.errors] == [
        ("spelling_clash", case[1])
    ]
    assert "geographic" in [i.rule_id for i in collected.errors]


def _restricted_clash_file(tmp_path):
    """A clash beside a feature public mode refuses (STEBBS switched on)."""
    path = _clash_file(tmp_path, _CLASH_CASES[0])
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    cfg["model"]["physics"]["stebbs"]["enabled"] = True
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    return path


@pytest.mark.parametrize("write_outputs", [False, True])
def test_a_policy_stop_lists_the_clash_beside_the_policy_error(
    tmp_path, write_outputs: bool
) -> None:
    """Stopped by the public-mode gate, the run still names the clash once."""
    path = _restricted_clash_file(tmp_path)

    report = validate_config(path, continue_on_error=False, write_outputs=write_outputs)

    rule_ids = [issue.rule_id for issue in report.errors]
    assert "experimental_features" in rule_ids
    assert [(i.rule_id, i.yaml_path) for i in _clash_issues(report)] == [
        ("spelling_clash", _CLASH_CASES[0][1])
    ]


def test_written_run_stopped_by_policy_reports_entry_clash(
    tmp_path,
) -> None:
    """Written runs report entry clashes even when policy stops the run."""
    path = _restricted_clash_file(tmp_path)

    report = validate_config(
        path, continue_on_error=False, write_outputs=True
    )

    rule_ids = [issue.rule_id for issue in report.errors]
    assert "experimental_features" in rule_ids
    assert len(_clash_issues(report)) == 1
    assert _clash_issues(report)[0].rule_id == "spelling_clash"


def _two_snow_values(tmp_path, kept: Any, removed: Any | None):
    """The sample with ``snow`` = *kept* and, unless None, ``snow_use`` = *removed*.

    The two places hold different values, so a check that read the place to
    remove would judge the file differently (public mode refuses snow on).
    """
    cfg = _config()
    physics = cfg["model"]["physics"]
    physics["snow"] = kept
    if removed is not None:
        physics["snow_use"] = removed
    folder = tmp_path / ("with" if removed is not None else "without")
    folder.mkdir()
    path = folder / "config.yml"
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    return path


def _command_errors_json(path, *extra: str) -> list[tuple[Any, Any]]:
    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "off", "--format", "json", *extra]
    )
    envelope = json.loads(result.stdout)
    errors = sorted((e.get("issue_code"), e.get("yaml_path")) for e in envelope["errors"])
    assert result.exit_code == (1 if errors else 0), result.output
    return errors


_SNOW_CLASH = ("field.spelling_clash", "model.physics.snow_use")


@pytest.mark.parametrize(
    ("kept", "removed"),
    [
        pytest.param("disabled", 1, id="refused-value-in-the-duplicate"),
        pytest.param(1, "disabled", id="refused-value-kept"),
    ],
)
@pytest.mark.parametrize("route", ["library", "command"])
@pytest.mark.parametrize("keep_going", [True, False])
def test_the_checks_judge_the_value_kept_not_the_duplicate(
    tmp_path, kept: Any, removed: Any, route, keep_going
) -> None:
    """Where the two places disagree, every route judges the place to keep.

    The report is the report of the file holding only the kept value, plus
    the clash once: on the library (stopping or not) and on the command,
    including the command's own public-mode gate under ``--stop-on-error``,
    which lists the clash beside its policy error.
    """
    with_clash = _two_snow_values(tmp_path, kept, removed)
    without = _two_snow_values(tmp_path, kept, None)

    if route == "library":
        report = validate_config(
            with_clash,
            forcing="off",
            continue_on_error=keep_going,
            write_outputs=keep_going,
        )
        clean = validate_config(
            without,
            forcing="off",
            continue_on_error=keep_going,
            write_outputs=keep_going,
        )
        assert [(i.code, i.yaml_path) for i in _clash_issues(report)] == [
            _SNOW_CLASH
        ]
        assert _other_errors(report) == _other_errors(clean)
    else:
        extra = () if keep_going else ("--stop-on-error",)
        expected = sorted([*_command_errors_json(without, *extra), _SNOW_CLASH])
        assert _command_errors_json(with_clash, *extra) == expected


def test_a_stop_at_the_command_gate_prints_the_clash(tmp_path) -> None:
    """The table output of the command's policy stop names the clash too."""
    path = _two_snow_values(tmp_path, 1, "disabled")

    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "off", "--stop-on-error"]
    )

    assert result.exit_code == 1, result.output
    assert "restricted in public mode" in result.output
    assert "Values written in two places:" in result.output
    assert "model.physics.snow_use:" in result.output


@pytest.mark.parametrize(
    "block",
    [
        {"storage_heat": {"ohm": {"include_qf": True}, 1: "x", "a": "y"}},
        {"storage_heat": {"ohm": {"include_qf": True, 1: 2, "b": 3}}},
        {"kdown_split_method": {"constant": {"sw_dn_direct_frac": 0.4, 1: 2, "b": 3}}},
    ],
    ids=["ohm-outer", "ohm-inner", "kdown-inner"],
)
@pytest.mark.parametrize("extra", [()], ids=["run"])
def test_a_fold_error_of_another_kind_still_gives_a_report(
    tmp_path, block: dict[str, Any], extra: tuple[str, ...]
) -> None:
    """A fold that fails with a ``TypeError`` (mixed-type keys) is no clash.

    The entry's scan leaves it to the checks, which report it; validation
    itself does not fail.
    """
    cfg = _config()
    cfg["model"]["physics"].update(copy.deepcopy(block))
    path = tmp_path / "config.yml"
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")

    if not extra:
        report = validate_config(path, forcing="on")
        assert report.errors
        assert not _clash_issues(report)
    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "on", "--format", "json", *extra]
    )
    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    assert envelope["errors"]
    assert envelope["data"]["validation_report"]["overall_status"] == "FAILED"
    assert all(
        err.get("rule_id") != "pipeline_exception" for err in envelope["errors"]
    ), envelope["errors"]


@pytest.mark.parametrize(
    ("keep", "remove"), _ONE_CASE_PER_FORM, ids=_ONE_CASE_PER_FORM_IDS
)
def test_a_clash_the_entry_does_not_list_is_still_reported(
    tmp_path, monkeypatch, keep: str, remove: str
) -> None:
    """Nothing silences a clash: one the scan missed reaches the structure check."""
    monkeypatch.setattr(engine, "find_spelling_clashes", lambda _, *, schema: ())
    case = (keep, remove)
    path = _clash_file(tmp_path, case)
    message = str(_loader_refusal(_clash_config(case)))

    report = validate_config(path, forcing="on")

    assert not _clash_issues(report)
    structure = [p for p in report.phases if p.phase == "A"][0]
    assert [
        i.rule_id
        for i in structure.issues
        if i.severity == "ERROR" and message in i.message
    ] == ["normalisation_error"]


def test_a_checkpoint_does_not_hide_the_engine_contract(tmp_path) -> None:
    """Validating a restart reports the missing drainage block too."""
    import json

    from supy.suews_checkpoint import SUEWSCheckpoint

    path = tmp_path / "config.yml"
    path.write_text(
        _dump_yaml(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )
    checkpoint = SUEWSCheckpoint(
        checkpoint_schema_version=3,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={1: json.dumps({"state": {"members": {}}})},
    )

    report = validate_config(path, forcing="on", checkpoint=checkpoint)

    rule_ids = [issue.rule_id for issue in report.errors]
    assert "forcing_data" in rule_ids
    assert "restart_readiness" in rule_ids
    contract = [i for i in report.errors if i.rule_id == "drainage_blocks_present"]
    assert len(contract) == 1
    assert "storage_drain_params" in contract[0].message


def test_reported_findings_are_merged_by_rule_id_and_path() -> None:
    """Routes merge duplicate land-cover fraction-sum findings by ``(rule_id, path)``."""
    report = validate_config(_config(sfr_off=True), forcing="off")
    sum_errors = [
        issue
        for issue in report.errors
        if issue.rule_id == "land_cover" and "Surface fractions" in issue.message
    ]
    assert len(sum_errors) == 1, sum_errors

    first_b = Issue(
        phase="B",
        severity=SEVERITY_ERROR,
        code="land_cover.fraction_sum",
        message="first finding",
        yaml_path="paved.sfr",
        site_index=0,
        rule_id="land_cover",
    )
    dup_c = Issue(
        phase="C",
        severity=SEVERITY_ERROR,
        code="land_cover.fraction_sum",
        message="sites[0] (North; East, gridiv=1): Surface fractions sum to 1.1000",
        yaml_path="paved.sfr",
        site_index=0,
        rule_id="land_cover",
    )
    other_c = Issue(
        phase="C",
        severity=SEVERITY_ERROR,
        code="value.out_of_range",
        message="site B: lambda_c must be positive",
        yaml_path="sites[1].properties.lambda_c",
        site_index=1,
        rule_id="dyohm_storage_inputs",
    )
    phases = [
        PhaseReport(phase="B", issues=[first_b]),
        PhaseReport(phase="C", issues=[dup_c, other_c]),
    ]
    merge_phase_findings(phases)

    assert phases[0].issues == [first_b]
    assert phases[1].issues == [other_c]


def test_the_engine_contract_does_not_repeat_a_reported_error() -> None:
    """When the engine contract fails on an error already reported, it adds nothing."""
    report = validate_config(_missing_drainage(_config(sfr_off=True)))

    rule_ids = [issue.rule_id for issue in report.errors]
    assert "land_cover" in rule_ids
    assert any(
        issue.rule_id == "land_cover"
        and issue.code == "land_cover.fraction_sum"
        for issue in report.errors
    )
    # The exit gate reports engine-contract failures as phase C
    # CONFIG_CONSISTENCY errors; it must add none here.
    assert not [
        issue
        for issue in report.errors
        if issue.phase == "C" and issue.category == "CONFIG_CONSISTENCY"
    ]


def test_stop_on_error_keeps_first_failure_behaviour() -> None:
    """``continue_on_error=False`` stops after the first check with a blocking error."""
    report = validate_config(_config(sfr_off=True), continue_on_error=False)

    assert [p.phase for p in report.phases] == ["A", "B"]
    assert report.verdict == "cannot_run"


def test_blocked_by_is_recorded_only_on_a_skipped_rule() -> None:
    """``blocked_by`` belongs to a skip; other records keep their earlier shape."""
    blocked_rec = RuleEvaluationRecord(
        rule_id="r",
        status="blocked",
        reason="invalid_input",
        blocked_by=(INVALID_FIELD,),
    )
    assert blocked_rec.to_dict()["blocked_by"] == [INVALID_FIELD]
    assert blocked_rec.to_dict()["reason"] == "invalid_input"
    completed_dict = RuleEvaluationRecord(rule_id="r", status="completed").to_dict()
    assert "blocked_by" not in completed_dict
    assert "reason" not in completed_dict
    with pytest.raises(ValueError, match="blocked"):
        RuleEvaluationRecord(
            rule_id="r", status="completed", blocked_by=(INVALID_FIELD,)
        )
    with pytest.raises(ValueError, match="Invalid evaluation status"):
        RuleEvaluationRecord(rule_id="r", status="skipped")  # type: ignore[arg-type]


def test_a_blocked_rule_does_not_count_as_checked() -> None:
    """A rule skipped over an invalid field never makes a config runnable.

    Every other required check completed cleanly; the conditional rule was
    blocked, not judged inapplicable, so the configuration is not fully
    checked. A plain skip (predicate false) of the same rule is accepted.
    """
    required_completed = frozenset({"a"})
    required_accounted = frozenset({"cond"})

    plain = [
        RuleEvaluationRecord(rule_id="a", status="completed"),
        RuleEvaluationRecord(
            rule_id="cond", status="not_applicable", reason="inapplicable_physics"
        ),
    ]
    blocked = [
        RuleEvaluationRecord(rule_id="a", status="completed"),
        RuleEvaluationRecord(
            rule_id="cond",
            status="blocked",
            reason="invalid_input",
            blocked_by=(INVALID_FIELD,),
        ),
    ]
    assert _has_full_config_completion_evidence(
        plain,
        required_completed=required_completed,
        required_accounted=required_accounted,
    )
    assert not _has_full_config_completion_evidence(
        blocked,
        required_completed=required_completed,
        required_accounted=required_accounted,
    )


def _run_command(tmp_path, cfg: dict[str, Any], *extra: str):
    """Run ``suews validate --format json`` on *cfg* written beside the sample forcing."""
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    path = tmp_path / "config.yml"
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    result = CliRunner().invoke(
        cli,
        ["validate", str(path), "--forcing", "off", "--format", "json", *extra],
    )
    return result, json.loads(result.stdout)


def test_command_default_collects_issues_from_every_check(tmp_path) -> None:
    """``suews validate`` reports the science and the model errors in one run."""
    result, envelope = _run_command(tmp_path, _config(bad_scheme=True, sfr_off=True))

    assert result.exit_code == 1, result.output
    assert "phases_run" not in envelope["data"]
    rule_ids = [issue["rule_id"] for issue in envelope["errors"]]
    assert "land_cover" in rule_ids
    assert any(
        issue["rule_id"] == "land_cover"
        and "sum" in issue.get("message", "").lower()
        for issue in envelope["errors"]
    )
    field_rules = {
        issue["rule_id"]
        for issue in envelope["errors"]
        if issue["yaml_path"] == INVALID_FIELD
    }
    assert field_rules == {"invalid_field_value"}
    assert not any(
        issue.get("verdict") == "incomplete" for issue in envelope["errors"]
    )
    val_report = envelope["data"]["validation_report"]
    assert not any(
        finding.get("verdict") == "incomplete"
        for finding in val_report["findings"]
    )
    assert not any(
        rec.get("status") == "incomplete"
        for rec in val_report.get("rule_evaluations", ())
    )


def test_command_public_restriction_is_reported_with_the_other_issues(tmp_path) -> None:
    """In public mode an experimental feature is one blocking issue among the rest.

    With ``--stop-on-error`` the command keeps refusing at start-up instead.
    """
    cfg = _config(sfr_off=True)
    cfg["model"]["physics"]["stebbs"]["enabled"] = {"value": True}

    result, envelope = _run_command(tmp_path, cfg)
    assert result.exit_code == 1, result.output
    assert "phases_run" not in envelope["data"]
    rule_ids = [issue["rule_id"] for issue in envelope["errors"]]
    assert "experimental_features" in rule_ids
    assert "land_cover" in rule_ids
    assert any(
        issue["rule_id"] == "land_cover"
        and "sum" in issue.get("message", "").lower()
        for issue in envelope["errors"]
    )

    stop_result, stop_envelope = _run_command(tmp_path, cfg, "--stop-on-error")
    assert stop_result.exit_code == 1, stop_result.output
    assert stop_envelope["errors"][0]["code"] == 1005
    assert stop_envelope["errors"][0]["code_name"] == "PHYSICS_INCOMPATIBLE"
    assert stop_envelope["errors"][0]["issue_code"] == "scheme.experimental"
    assert stop_envelope["errors"][0]["rule_id"] == "experimental_features"


@pytest.mark.parametrize("dry_run", [False, True])
def test_command_reports_the_engine_contract_beside_a_missing_forcing_file(
    tmp_path, dry_run: bool
) -> None:
    """``suews validate --forcing on`` names the missing drainage block too."""
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    path = tmp_path / "config.yml"
    path.write_text(
        _dump_yaml(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if dry_run:
        args.append("--dry-run")

    collect = CliRunner().invoke(cli, args)
    stop = CliRunner().invoke(cli, [*args, "--stop-on-error"])

    assert collect.exit_code == 1, collect.output
    assert stop.exit_code == 1, stop.output

    def _issue_rules(result) -> set[str]:
        return {
            err.get("rule_id")
            for err in json.loads(result.stdout)["errors"]
        }

    assert {"forcing_data", "drainage_blocks_present"} <= _issue_rules(collect)
    assert "storage_drain_params" in json.dumps(json.loads(collect.stdout)["errors"])
    assert _issue_rules(stop) == {"forcing_data"}


def _missing_switch(cfg: dict[str, Any]) -> None:
    del cfg["model"]["physics"]["net_radiation"]


def _wrong_type(cfg: dict[str, Any]) -> None:
    cfg["name"] = 5


def _restricted_feature(cfg: dict[str, Any]) -> None:
    cfg["model"]["physics"]["stebbs"]["enabled"] = {"value": True}


def _clash_beside_other_faults(cfg: dict[str, Any]) -> None:
    keep, remove = _ONE_CASE_PER_FORM[0]
    parent, leaf = _parent(cfg, keep)
    removed_parent, removed_leaf = _parent(cfg, remove)
    removed_parent[removed_leaf] = copy.deepcopy(parent[leaf])
    _out_of_range_and_missing(cfg)


# Each set of faults stops a run at a different stage.
_STOP_CASES = {
    "missing-switch": (_missing_switch, False),
    "wrong-type": (_wrong_type, False),
    "out-of-range-and-missing": (_out_of_range_and_missing, False),
    "missing-drainage": (_missing_drainage, False),
    "restricted-feature": (_restricted_feature, True),
    "clash-beside-other-faults": (_clash_beside_other_faults, False),
}


@pytest.mark.parametrize("science_fixes", ["suggest", "apply"])
@pytest.mark.parametrize("case", list(_STOP_CASES))
def test_a_dry_run_stops_at_the_stage_the_library_stops_at(
    tmp_path, case: str, science_fixes: str
) -> None:
    """``--dry-run --stop-on-error`` reports the library's first failure (gh#2680).

    The dry run is the full run without publishing: it stops where
    ``validate_config(..., continue_on_error=False)`` stops, with the same
    findings, with and without ``--science-fixes apply``.
    """
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    fault, sfr_off = _STOP_CASES[case]
    cfg = _config(sfr_off=sfr_off)
    fault(cfg)
    path = tmp_path / "config.yml"
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        cli,
        [
            "validate", str(path), "--forcing", "on", "--format", "json",
            "--dry-run", "--stop-on-error", "--science-fixes", science_fixes,
        ],
    )
    library = validate_config(
        path, forcing="on", science_fixes=science_fixes, continue_on_error=False
    )

    assert result.exit_code == 1, result.output
    dry_errors = json.loads(result.stdout)["errors"]
    assert all("phase" not in err for err in dry_errors)
    dry_run = {
        (err.get("issue_code"), err.get("yaml_path")) for err in dry_errors
    }
    assert dry_run == {(issue.code, issue.yaml_path) for issue in library.errors}
    assert len({issue.phase for issue in library.errors}) == 1


def test_dry_run_refuses_an_unreadable_label_at_the_entry(tmp_path) -> None:
    """A schema version this SUEWS cannot read is refused at the entry.

    No check can say what such a file means, so no check reads its content
    (gh#2671); the dry run meets the same refusal (gh#2680). An older readable
    label is converted in memory instead (gh#2690).
    """
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    cfg = _config(sfr_off=True)
    cfg["schema_version"] = "2099.1"
    path = tmp_path / "config.yml"
    path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        cli,
        ["validate", str(path), "--forcing", "off", "--format", "json", "--dry-run"],
    )

    assert result.exit_code == 1, result.output
    errors = json.loads(result.stdout)["errors"]
    assert [err.get("rule_id") for err in errors] == ["schema_version"]


def test_dry_run_reports_a_missing_drainage_block_once(tmp_path) -> None:
    """With the other checks clean, the drainage error is not repeated."""
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    path = tmp_path / "config.yml"
    path.write_text(
        _dump_yaml(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )
    result = CliRunner().invoke(
        cli,
        ["validate", str(path), "--forcing", "off", "--format", "json", "--dry-run"],
    )

    assert result.exit_code == 1, result.output
    errors = json.loads(result.stdout)["errors"]
    drainage = [err for err in errors if "storage_drain_params" in json.dumps(err)]
    assert len(drainage) == 1, errors


@pytest.mark.parametrize(("keep", "remove"), _ONE_CASE_PER_FORM, ids=_ONE_CASE_PER_FORM_IDS)
@pytest.mark.parametrize("value", [None, 1, "x", [], {}, {"value": None}, {1: 2}])
def test_r20_ranking_is_total(keep, remove, value):
    """Neither a bad winner nor a bad loser is a graph refusal."""
    for path in (keep, remove):
        cfg = _clash_config((keep, remove))
        block, leaf = _parent(cfg, path)
        block[leaf] = value
        if keep == _OHM:
            cfg["model"]["physics"]["ohmincqf"] = False
        report = validate_config(cfg, continue_on_error=True)
        assert _clash_issues(report)
        assert not any(i.rule_id == "invalid_document" for i in report.errors)


@pytest.mark.parametrize("shape", [1, {"value": 1}, {"scheme": 1, "ref": {}}, {"ohm": {}}])
def test_r20_valid_displaced_value_unchanged(shape):
    cfg = _config()
    physics = cfg["model"]["physics"]
    physics["storage_heat"] = shape
    physics["storage_heat_method"] = {"ohm": {"include_qf": True}}
    ranked, issues = engine.read_without_spelling_clashes(cfg, first_phase="A")
    assert len(issues) == 1 and issues[0].rule_id == "spelling_clash"
    expected = copy.deepcopy(physics)
    del expected["storage_heat_method"]
    if shape == {"ohm": {}}:
        expected["storage_heat"] = {"ohm": {"include_qf": True}}
    else:
        expected["ohm_inc_qf"] = "include"
        if isinstance(shape, dict) and "scheme" in shape:
            expected["storage_heat"] = {"value": 1, "ref": {}}
    entry = engine._prepare_validation_entry(cfg, cfg, None, first_phase="A")
    assert entry.written_switch_paths["model.physics.ohm_inc_qf"] == (
        "model.physics.storage_heat_method.ohm.include_qf"
    )
    assert ranked["model"]["physics"] == expected


@pytest.mark.parametrize("shape", [1, {"value": 1}, {"scheme": 1, "ref": {}}, {"ohm": {}}])
def test_r22_displaced_ohm_diagnostic_path(shape):
    cfg = _config()
    physics = cfg["model"]["physics"]
    physics["storage_heat"] = shape
    physics["storage_heat_method"] = {"ohm": {"include_qf": True}}
    report = validate_config(cfg, continue_on_error=True)
    assert _clash_issues(report)
    assert any(
        issue.yaml_path == "model.physics.storage_heat_method.ohm.include_qf"
        and "OhmIncQf" in issue.message
        for issue in report.errors
    )
