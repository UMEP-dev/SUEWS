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
from supy.data_model.validation.pipeline.phase_b_rules.rules_core import (
    RuleEvaluationRecord,
    _has_full_config_completion_evidence,
)
from supy.data_model.validation.readiness import _drop_reported_findings

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

INVALID_FIELD = "model.physics.net_radiation"


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _config(*, bad_scheme: bool = False, sfr_off: bool = False) -> dict[str, Any]:
    cfg = copy.deepcopy(_sample())
    if bad_scheme:
        cfg["model"]["physics"]["net_radiation"] = "not_a_scheme"
    if sfr_off:
        paved = cfg["sites"][0]["properties"]["land_cover"]["paved"]
        paved["sfr"] = {"value": 0.53}
    return cfg


def _codes(report) -> list[str]:
    return [issue.code for phase in report.phases for issue in phase.issues]


def _records(report) -> list[dict[str, Any]]:
    return list(report.rule_evaluations)


def test_rule_reading_an_invalid_scheme_is_skipped_not_failed() -> None:
    """An unknown scheme name skips the rules that read it and is itself reported as an error."""
    # ACT
    report = validate_config(_config(bad_scheme=True))

    # ASSERT
    codes = _codes(report)
    assert not [c for c in codes if c.startswith("VALIDATOR.RULE_FAILED.")]
    blocked = [r for r in _records(report) if r.get("blocked_by")]
    assert blocked, "no rule recorded as skipped over the invalid field"
    for record in blocked:
        assert record["status"] == "skipped"
        assert record["blocked_by"] == [INVALID_FIELD]
        assert f"VALIDATOR.RULE_SKIPPED.{record['rule_id']}".upper() in codes
    field_errors = [
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.severity == "ERROR" and issue.yaml_path == INVALID_FIELD
    ]
    assert field_errors, "the invalid field itself is not reported"
    assert report.verdict == "cannot_run"


def test_skip_notice_names_the_field_and_does_not_block() -> None:
    """The skip notice is a warning that tells the user which field to correct."""
    report = validate_config(_config(bad_scheme=True))

    notices = [
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.code.startswith("VALIDATOR.RULE_SKIPPED.")
    ]
    assert notices
    for notice in notices:
        assert notice.severity == "WARNING"
        assert INVALID_FIELD in notice.message


@pytest.mark.parametrize("continue_on_error", [None, True])
def test_default_collects_issues_from_every_check(continue_on_error) -> None:
    """A science error does not hide a model error: both are in one report."""
    kwargs = {} if continue_on_error is None else {"continue_on_error": True}
    report = validate_config(_config(bad_scheme=True, sfr_off=True), **kwargs)

    assert [p.phase for p in report.phases] == ["A", "B", "C"]
    codes = _codes(report)
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes
    by_phase = {
        phase.phase: {
            issue.code
            for issue in phase.issues
            if issue.severity == "ERROR" and issue.yaml_path == INVALID_FIELD
        }
        for phase in report.phases
    }
    # Each check reports the field in its own words: the model check is not
    # merely echoing the scientific check's error.
    assert "VALIDATOR.INVALID_FIELD_VALUE" in by_phase["B"]
    assert "C.PYDANTIC.VALUE_ERROR" in by_phase["C"]


@pytest.mark.parametrize("pipeline", ["B", "AB"])
def test_scientific_check_alone_blocks_on_an_invalid_field(pipeline: str) -> None:
    """Without the model check, the invalid field still blocks, once."""
    report = validate_config(_config(bad_scheme=True), pipeline=pipeline)

    assert "C" not in [p.phase for p in report.phases]
    field_errors = [
        issue
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    assert len(field_errors) == 1
    assert field_errors[0].severity == "ERROR"
    assert field_errors[0].yaml_path == INVALID_FIELD
    assert report.verdict == "cannot_run"


def test_an_invalid_nested_stebbs_selector_is_named_at_its_own_path() -> None:
    """A STEBBS option is reported under ``model.physics.stebbs``, where it is written."""
    cfg = _config()
    cfg["model"]["physics"]["stebbs"]["capacitance"] = "not_a_scheme"

    report = validate_config(cfg, pipeline="B")

    paths = {
        issue.yaml_path
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "VALIDATOR.INVALID_FIELD_VALUE"
    }
    assert paths == {"model.physics.stebbs.capacitance"}
    blocked = {
        path
        for record in _records(report)
        for path in record.get("blocked_by") or ()
    }
    assert blocked == {"model.physics.stebbs.capacitance"}


def test_an_invalid_public_stebbs_spelling_is_named_as_written() -> None:
    """``parameter_source`` is reported under that name, not its internal field."""
    cfg = _config()
    assert "parameter_source" in cfg["model"]["physics"]["stebbs"]
    cfg["model"]["physics"]["stebbs"]["parameter_source"] = "not_a_scheme"

    report = validate_config(cfg, pipeline="B")

    path = "model.physics.stebbs.parameter_source"
    paths = {
        issue.yaml_path
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "VALIDATOR.INVALID_FIELD_VALUE"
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
    assert records["option_dependencies"]["status"] == "skipped"
    assert records["option_dependencies"]["blocked_by"] == ["model.physics.emissions"]


def test_an_invalid_selector_does_not_hide_the_land_cover_findings() -> None:
    """The surface-fraction sum is still checked when ``soil_moisture`` names no scheme."""
    cfg = _config(sfr_off=True)
    cfg["model"]["physics"]["soil_moisture"] = "not_a_scheme"

    report = validate_config(cfg, pipeline="B")

    codes = _codes(report)
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes
    assert "VALIDATOR.INVALID_FIELD_VALUE" in codes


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
        yaml.safe_dump(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )

    report = validate_config(path, forcing="on")
    codes = [issue.code for issue in report.errors]
    assert "A.FORCING" in codes
    contract = [i for i in report.errors if i.code == "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"]
    assert contract and "storage_drain_params" in contract[0].message

    stopped = validate_config(path, forcing="on", continue_on_error=False)
    assert [i.code for i in stopped.errors] == ["A.FORCING"]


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
# One row of each form, where every row behaves alike: a public alias, a
# STEBBS alias, flat OHMIncQF beside the nested form, a second spelling inside
# ``storage_heat.ohm``, and the flat kdown fraction.
_ONE_CASE_PER_FORM = [
    _CLASH_CASES[0],
    next(c for c in _CLASH_CASES if ".stebbs." in c[1]),
    (_OHM, "model.physics.ohm_inc_qf"),
    (_OHM, "model.physics.storage_heat.ohm.ohm_inc_qf"),
    _CLASH_CASES[-1],
]
_ONE_CASE_PER_FORM_IDS = [
    remove.removeprefix("model.physics.") for _, remove in _ONE_CASE_PER_FORM
]
_STEBBS_CASE = (
    "model.physics.stebbs.parameter_source",
    "model.physics.stebbs.parameters",
)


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
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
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


# The codes each check used to repeat a clash under.
_REPEATS = {
    "A.PIPELINE.NORMALISATION_ERROR",
    "INITIALIZATION.MODEL_CONTROL",
    "C.PYDANTIC.VALUE_ERROR",
}


def _clash_issues(report) -> list:
    return [i for i in report.errors if i.code.endswith(".PIPELINE.SPELLING_CLASH")]


def _other_errors(report) -> list[tuple[str, str | None, str]]:
    """Every error but the clashes, as (code, path, message), sorted."""
    clashes = {id(i) for i in _clash_issues(report)}
    return sorted(
        (i.code, i.yaml_path, i.message)
        for i in report.errors
        if id(i) not in clashes
    )


def _assert_each_clash_once_beside_the_other_faults(report, cases, without) -> None:
    """*report* is *without* (the same file minus the clashes) plus each clash once."""
    clashes = _clash_issues(report)
    # One issue per case, at the place to remove.
    assert sorted(i.yaml_path for i in clashes) == sorted(r for _, r in cases)
    assert {i.code for i in clashes} == {"A.PIPELINE.SPELLING_CLASH"}
    for clash in clashes:
        assert [i for i in report.errors if clash.message in i.message] == [clash]
    assert not _REPEATS & {issue.code for issue in report.errors}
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
        path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    report = validate_config(path, **kwargs)
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    for _, remove in cases:
        block, leaf = _parent(cfg, remove)
        del block[leaf]
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return report, validate_config(path, **kwargs)


def _out_of_range_and_missing(cfg: dict[str, Any]) -> None:
    """Two faults no clash touches: a latitude out of range, a missing scheme."""
    cfg["sites"][0]["properties"]["lat"] = {"value": 500.0}
    del cfg["model"]["physics"]["net_radiation"]


@pytest.mark.parametrize(("keep", "remove"), _CLASH_CASES, ids=_CASE_IDS)
def test_other_faults_beside_a_clash_are_all_reported(
    tmp_path, keep: str, remove: str
) -> None:
    """A clash hides nothing: every check still judges the rest (gh#2671).

    The clash is found at the entry, in the loader's own words; every check
    reads the document without the duplicate, so the missing forcing file,
    the latitude out of range and the missing scheme are reported exactly as
    without the clash. (With ``continue_on_error=False`` the run stops at the
    first failure; all eight clashes in one file cover that mode.)
    """
    case = (keep, remove)

    report, without = _validate_with_and_without(
        tmp_path, [case], faults=_out_of_range_and_missing, forcing="on"
    )

    _assert_each_clash_once_beside_the_other_faults(report, [case], without)
    assert "A.FORCING" in {i.code for i in report.errors}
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


@pytest.mark.parametrize("pipeline", [None, "B", "C", "BC"])
def test_a_stebbs_clash_beside_a_value_key_is_still_reported(
    tmp_path, pipeline: str | None
) -> None:
    """The entry's scan reads the STEBBS block as the loader's fold does."""
    path = _clash_file(tmp_path, _STEBBS_CASE, stebbs_value=True)

    report = (
        validate_config(path, pipeline=pipeline) if pipeline else validate_config(path)
    )

    first = (pipeline or "A")[0]
    clashes = _clash_issues(report)
    assert [(i.code, i.yaml_path) for i in clashes] == [
        (f"{first}.PIPELINE.SPELLING_CLASH", _STEBBS_CASE[1])
    ]
    assert report.verdict == "cannot_run"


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


@pytest.mark.parametrize(("keep", "remove"), _CLASH_CASES, ids=_CASE_IDS)
@pytest.mark.parametrize("extra", [(), ("--dry-run",)], ids=["run", "dry-run"])
def test_a_spelling_clash_is_reported_once_beside_a_missing_forcing_file_by_the_command(
    tmp_path, keep: str, remove: str, extra: tuple[str, ...]
) -> None:
    """The command reports the same two faults, the clash once (gh#2671).

    The apply dry run shares the plain dry run's file check; all eight
    clashes in one file cover it.
    """
    case = (keep, remove)
    path = _clash_file(tmp_path, case)
    message = str(_loader_refusal(_clash_config(case)))

    errors = _command_errors(path, extra)

    _assert_each_message_once(errors, [message])
    if not extra:
        [clash] = [e for e in errors if message in e.get("message", "")]
        assert (clash.get("code"), clash.get("yaml_path")) == (
            "A.PIPELINE.SPELLING_CLASH",
            remove,
        )
        assert not _REPEATS & {e.get("code") for e in errors}


@_COMMAND_ROUTES
def test_every_clash_in_one_file_is_named_once_by_the_command(
    tmp_path, extra: tuple[str, ...]
) -> None:
    """Every case in one file: each command route names each clash once."""
    path = _clash_file(tmp_path, *_CLASH_CASES)
    messages = [i.message for i in _clash_issues(validate_config(path))]
    assert len(messages) == len(_CLASH_CASES)

    errors = _command_errors(path, extra)

    _assert_each_message_once(errors, messages)
    if not extra:
        assert sorted(
            e.get("yaml_path")
            for e in errors
            if e.get("code") == "A.PIPELINE.SPELLING_CLASH"
        ) == sorted(remove for _, remove in _CLASH_CASES)


@_COMMAND_ROUTES
def test_a_stebbs_clash_beside_a_value_key_is_reported_once_by_the_command(
    tmp_path, extra: tuple[str, ...]
) -> None:
    """The dry run's file check meets this clash in the loader's own words."""
    path = _clash_file(tmp_path, _STEBBS_CASE, stebbs_value=True)
    message = str(_loader_refusal(_clash_config(_STEBBS_CASE, stebbs_value=True)))

    _assert_each_message_once(_command_errors(path, extra), [message])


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
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")

    stopped = validate_config(path, forcing="off", continue_on_error=False)
    collected = validate_config(path, forcing="off", continue_on_error=True)

    assert [p.phase for p in stopped.phases] == ["A"]
    assert [(i.code, i.yaml_path) for i in stopped.errors] == [
        ("A.PIPELINE.SPELLING_CLASH", case[1])
    ]
    assert "GEOGRAPHY.LAT" in [i.code for i in collected.errors]


def _restricted_clash_file(tmp_path):
    """A clash beside a feature public mode refuses (STEBBS switched on)."""
    path = _clash_file(tmp_path, _CLASH_CASES[0])
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    cfg["model"]["physics"]["stebbs"]["enabled"] = True
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


@pytest.mark.parametrize("write_outputs", [False, True])
def test_a_policy_stop_lists_the_clash_beside_the_policy_error(
    tmp_path, write_outputs: bool
) -> None:
    """Stopped by the public-mode gate, the run still names the clash once."""
    path = _restricted_clash_file(tmp_path)

    report = validate_config(path, continue_on_error=False, write_outputs=write_outputs)

    codes = [issue.code for issue in report.errors]
    assert "MODE.PUBLIC.RESTRICTED_FEATURE" in codes
    assert [(i.code, i.yaml_path) for i in _clash_issues(report)] == [
        ("A.PIPELINE.SPELLING_CLASH", _CLASH_CASES[0][1])
    ]


def test_a_staged_selector_stopped_by_the_policy_reports_the_clash_as_before(
    tmp_path,
) -> None:
    """The legacy staged selectors are left as they were."""
    path = _restricted_clash_file(tmp_path)

    with pytest.warns(DeprecationWarning):
        report = validate_config(
            path, pipeline="A", continue_on_error=False, write_outputs=True
        )

    codes = [issue.code for issue in report.errors]
    assert "MODE.PUBLIC.RESTRICTED_FEATURE" in codes
    assert not _clash_issues(report)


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
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


def _command_errors_json(path, *extra: str) -> list[tuple[Any, Any]]:
    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "off", "--format", "json", *extra]
    )
    envelope = json.loads(result.stdout)
    errors = sorted((e.get("code"), e.get("yaml_path")) for e in envelope["errors"])
    assert result.exit_code == (1 if errors else 0), result.output
    return errors


_SNOW_CLASH = ("A.PIPELINE.SPELLING_CLASH", "model.physics.snow_use")


@pytest.mark.parametrize(
    ("kept", "removed"),
    [
        pytest.param(
            "disabled",
            1,
            id="refused-value-in-the-duplicate",
            # CI measured about 20 CPU-s on the Linux reference runner.
            marks=pytest.mark.medium,
        ),
        pytest.param(1, "disabled", id="refused-value-kept"),
    ],
)
def test_the_checks_judge_the_value_kept_not_the_duplicate(
    tmp_path, kept: Any, removed: Any
) -> None:
    """Where the two places disagree, every route judges the place to keep.

    The report is the report of the file holding only the kept value, plus
    the clash once: on the library (stopping or not) and on the command,
    including the command's own public-mode gate under ``--stop-on-error``,
    which lists the clash beside its policy error.
    """
    with_clash = _two_snow_values(tmp_path, kept, removed)
    without = _two_snow_values(tmp_path, kept, None)

    for continue_on_error in (True, False):
        for write_outputs in (False, True):
            report = validate_config(
                with_clash,
                forcing="off",
                continue_on_error=continue_on_error,
                write_outputs=write_outputs,
            )
            clean = validate_config(
                without,
                forcing="off",
                continue_on_error=continue_on_error,
                write_outputs=write_outputs,
            )
            assert [(i.code, i.yaml_path) for i in _clash_issues(report)] == [
                _SNOW_CLASH
            ]
            assert _other_errors(report) == _other_errors(clean)

    for extra in ((), ("--stop-on-error",)):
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
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")

    if not extra:
        report = validate_config(path, forcing="on")
        assert report.errors
        assert not _clash_issues(report)
    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "on", "--format", "json", *extra]
    )
    assert result.exit_code == 1, result.output
    assert "pipeline_execution_failed" not in result.output


@pytest.mark.parametrize(("keep", "remove"), _CLASH_CASES, ids=_CASE_IDS)
def test_a_clash_the_entry_does_not_list_is_still_reported(
    tmp_path, monkeypatch, keep: str, remove: str
) -> None:
    """Nothing silences a clash: one the scan missed reaches the structure check."""
    monkeypatch.setattr(engine, "find_spelling_clashes", lambda _: [])
    case = (keep, remove)
    path = _clash_file(tmp_path, case)
    message = str(_loader_refusal(_clash_config(case)))

    report = validate_config(path, forcing="on")

    assert not _clash_issues(report)
    structure = [p for p in report.phases if p.phase == "A"][0]
    assert [
        i.code
        for i in structure.issues
        if i.severity == "ERROR" and message in i.message
    ] == ["A.PIPELINE.NORMALISATION_ERROR"]


def test_a_checkpoint_does_not_hide_the_engine_contract(tmp_path) -> None:
    """Validating a restart reports the missing drainage block too."""
    import json

    from supy.suews_checkpoint import SUEWSCheckpoint

    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )
    checkpoint = SUEWSCheckpoint(
        checkpoint_schema_version=3,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={1: json.dumps({"state": {"members": {}}})},
    )

    report = validate_config(path, forcing="on", checkpoint=checkpoint)

    codes = [issue.code for issue in report.errors]
    assert "A.FORCING" in codes
    assert "C.RUNTIME.RESTART_INVALID" in codes
    contract = [i for i in report.errors if i.code == "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"]
    assert len(contract) == 1
    assert "storage_drain_params" in contract[0].message


def test_reported_findings_are_dropped_line_by_line() -> None:
    """Only the findings already reported leave an aggregated contract error."""
    message = "Critical validation failed:\nfirst finding\nsecond finding"

    assert (
        _drop_reported_findings(message, ["first finding"])
        == "Critical validation failed:\nsecond finding"
    )
    assert _drop_reported_findings(message, ["first finding", "second finding"]) is None
    assert _drop_reported_findings(message, ["unrelated"]) == message
    assert _drop_reported_findings("sites[0]: sum is off", ["sum is off"]) is None

    # Findings for several sites joined on one line are judged one by one.
    joined = "site A: lambda_c must be positive; site B: lambda_c must be positive"
    assert (
        _drop_reported_findings(joined, ["site A: lambda_c must be positive"])
        == "site B: lambda_c must be positive"
    )
    # A finding already reported inside a longer, multi-line message counts.
    reported = "Critical validation failed:\nsites[0]: storage_drain_params is missing"
    assert (
        _drop_reported_findings(
            "Critical validation failed:\nsites[0]: storage_drain_params is missing",
            [reported],
        )
        is None
    )
    # A separator inside a bracketed site name is part of the name.
    named = "sites[0] (North; East, gridiv=1): Surface fractions sum to 1.1000"
    assert _drop_reported_findings(named, ["Surface fractions sum to 1.1000"]) is None
    assert _drop_reported_findings(named, ["unrelated"]) == named


def test_the_engine_contract_does_not_repeat_a_reported_error() -> None:
    """When the engine contract fails on an error already reported, it adds nothing."""
    report = validate_config(_missing_drainage(_config(sfr_off=True)))

    codes = [issue.code for issue in report.errors]
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes
    assert "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT" not in codes


def test_stop_on_error_keeps_first_failure_behaviour() -> None:
    """``continue_on_error=False`` stops after the first check with a blocking error."""
    report = validate_config(_config(sfr_off=True), continue_on_error=False)

    assert [p.phase for p in report.phases] == ["A", "B"]
    assert report.verdict == "cannot_run"


def test_blocked_by_is_recorded_only_on_a_skipped_rule() -> None:
    """``blocked_by`` belongs to a skip; other records keep their earlier shape."""
    skipped = RuleEvaluationRecord(
        rule_id="r", status="skipped", blocked_by=(INVALID_FIELD,)
    )
    assert skipped.to_dict()["blocked_by"] == [INVALID_FIELD]
    assert "blocked_by" not in RuleEvaluationRecord(
        rule_id="r", status="completed"
    ).to_dict()
    with pytest.raises(ValueError, match="skipped"):
        RuleEvaluationRecord(
            rule_id="r", status="completed", blocked_by=(INVALID_FIELD,)
        )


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
        RuleEvaluationRecord(rule_id="cond", status="skipped"),
    ]
    blocked = [
        RuleEvaluationRecord(rule_id="a", status="completed"),
        RuleEvaluationRecord(
            rule_id="cond", status="skipped", blocked_by=(INVALID_FIELD,)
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
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    result = CliRunner().invoke(
        cli,
        ["validate", str(path), "--forcing", "off", "--format", "json", *extra],
    )
    return result, json.loads(result.stdout)


def test_command_default_collects_issues_from_every_check(tmp_path) -> None:
    """``suews validate`` reports the science and the model errors in one run."""
    result, envelope = _run_command(tmp_path, _config(bad_scheme=True, sfr_off=True))

    assert result.exit_code == 1, result.output
    assert envelope["data"]["phases_run"] == ["A", "B", "C"]
    codes = [issue["code"] for issue in envelope["errors"]]
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes
    field_codes = {
        issue["code"]
        for issue in envelope["errors"]
        if issue["yaml_path"] == INVALID_FIELD
    }
    assert {"VALIDATOR.INVALID_FIELD_VALUE", "C.PYDANTIC.VALUE_ERROR"} <= field_codes
    assert not any(code.startswith("VALIDATOR.RULE_FAILED") for code in codes)


@pytest.mark.parametrize("pipeline", ["B", "AB"])
def test_command_scientific_check_alone_fails_on_an_invalid_field(
    tmp_path, pipeline: str
) -> None:
    """``suews validate -p B`` exits 1 on an unknown scheme name."""
    result, envelope = _run_command(
        tmp_path, _config(bad_scheme=True), "--pipeline", pipeline
    )

    assert result.exit_code == 1, result.output
    assert any(
        issue["code"] == "VALIDATOR.INVALID_FIELD_VALUE"
        and issue["yaml_path"] == INVALID_FIELD
        for issue in envelope["errors"]
    )


def test_command_public_restriction_is_reported_with_the_other_issues(tmp_path) -> None:
    """In public mode an experimental feature is one blocking issue among the rest.

    With ``--stop-on-error`` the command keeps refusing at start-up instead.
    """
    cfg = _config(sfr_off=True)
    cfg["model"]["physics"]["stebbs"]["enabled"] = {"value": True}

    result, envelope = _run_command(tmp_path, cfg)
    assert result.exit_code == 1, result.output
    assert envelope["data"]["phases_run"] == ["A", "B", "C"]
    codes = [issue["code"] for issue in envelope["errors"]]
    assert "MODE.PUBLIC.RESTRICTED_FEATURE" in codes
    assert "LAND_COVER.SURFACE_FRACTIONS.SUM_ERROR" in codes

    stop_result, stop_envelope = _run_command(tmp_path, cfg, "--stop-on-error")
    assert stop_result.exit_code == 1, stop_result.output
    assert stop_envelope["errors"][0]["code"] == "experimental_features_restricted"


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
        yaml.safe_dump(_missing_drainage(_config()), sort_keys=False),
        encoding="utf-8",
    )
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if dry_run:
        args.append("--dry-run")

    collect = CliRunner().invoke(cli, args)
    stop = CliRunner().invoke(cli, [*args, "--stop-on-error"])

    assert collect.exit_code == 1, collect.output
    assert stop.exit_code == 1, stop.output

    def _issue_codes(result) -> set[str]:
        # The dry run carries the validator's code as ``issue_code``.
        return {
            err.get("issue_code") if dry_run else err.get("code")
            for err in json.loads(result.stdout)["errors"]
        }

    assert {"A.FORCING", "C.CONFIG_CONSISTENCY.ENGINE_CONTRACT"} <= _issue_codes(collect)
    assert "storage_drain_params" in json.dumps(json.loads(collect.stdout)["errors"])
    assert _issue_codes(stop) == {"A.FORCING"}


def test_dry_run_apply_stop_on_error_waits_for_the_structural_check(tmp_path) -> None:
    """With ``--science-fixes apply`` too, the model check waits for the structural stage.

    The structural stage reports the omitted switch itself
    (``A.MISSING_PARAM.CRITICAL``); the model check's own missing-field error
    must not appear before it has passed.
    """
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    cfg = _config()
    del cfg["model"]["physics"]["net_radiation"]
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    args = [
        "validate", str(path), "--forcing", "on", "--format", "json",
        "--dry-run", "--science-fixes", "apply",
    ]

    stop = CliRunner().invoke(cli, [*args, "--stop-on-error"])
    collect = CliRunner().invoke(cli, args)

    stop_errors = json.loads(stop.stdout)["errors"]
    assert stop.exit_code == 1, stop.output
    assert {err.get("phase") for err in stop_errors} == {"A"}, stop_errors
    assert {err.get("issue_code") for err in stop_errors} == {
        "A.MISSING_PARAM.CRITICAL",
        "A.FORCING",
    }
    # Collecting every issue still runs the model check alongside.
    assert any(
        err.get("phase") is None for err in json.loads(collect.stdout)["errors"]
    )


def test_dry_run_stop_on_error_stops_at_the_file_check(tmp_path) -> None:
    """A failed file check is the first failing stage under ``--stop-on-error``.

    A value of the wrong type fails the file check, so neither the structural
    nor the scientific check runs; collecting every issue still reports the
    surface fractions too.

    A schema version this SUEWS cannot read is different: no check can say
    what such a file means, so it is refused at the entry and no check reads
    its content, with or without ``--stop-on-error`` (gh#2671). (An older
    readable label is converted in memory instead, gh#2690.)
    """
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli
    from supy.cmd.validate_config import ErrorCode

    cfg = _config(sfr_off=True)
    cfg["name"] = 5
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    args = [
        "validate", str(path), "--forcing", "off", "--format", "json", "--dry-run",
    ]

    stop = CliRunner().invoke(cli, [*args, "--stop-on-error"])
    collect = CliRunner().invoke(cli, args)

    type_error = ErrorCode.TYPE_ERROR.value
    stop_errors = json.loads(stop.stdout)["errors"]
    assert stop.exit_code == 1, stop.output
    assert [err.get("code") for err in stop_errors] == [type_error], stop_errors
    collect_errors = json.loads(collect.stdout)["errors"]
    assert type_error in [err.get("code") for err in collect_errors]
    assert any(
        "SURFACE_FRACTIONS" in str(err.get("issue_code")) for err in collect_errors
    ), collect_errors

    cfg = _config(sfr_off=True)
    cfg["schema_version"] = "2099.1"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    collect = CliRunner().invoke(cli, args)
    collect_errors = json.loads(collect.stdout)["errors"]
    assert collect.exit_code == 1, collect.output
    assert ErrorCode.SCHEMA_VERSION_MISMATCH.value in [
        err.get("code") for err in collect_errors
    ]
    assert not any(
        "SURFACE_FRACTIONS" in str(err.get("issue_code")) for err in collect_errors
    ), collect_errors


def test_dry_run_reports_a_missing_drainage_block_once(tmp_path) -> None:
    """With the other checks clean, the drainage error is not repeated."""
    import json

    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_missing_drainage(_config()), sort_keys=False),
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


def test_stop_on_error_dry_run_runs_the_deferred_model_check(
    tmp_path, monkeypatch
) -> None:
    """Under ``--stop-on-error`` the command runs the model check once the others pass.

    The first file check leaves the model check out; once the structural and
    scientific checks report nothing, the command runs it.
    """
    import json

    from click.testing import CliRunner

    from supy.cmd import validate_config as command
    from supy.cmd.suews_cli import cli

    calls: list[dict[str, Any]] = []
    real = command.validate_single_file

    def recording(*args, **kwargs):
        calls.append(kwargs)
        return real(*args, **kwargs)

    monkeypatch.setattr(command, "validate_single_file", recording)
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(_config(), sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        cli,
        [
            "validate", str(path), "--forcing", "off", "--format", "json",
            "--dry-run", "--stop-on-error",
        ],
    )

    assert json.loads(result.stdout)["errors"] == [], result.output
    assert [
        (call.get("run_pydantic"), call.get("run_critical_physics", True))
        for call in calls
    ] == [(False, False), (True, True)]
    assert calls[1].get("run_schema") is False
