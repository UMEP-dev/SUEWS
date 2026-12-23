"""Validation reads a file as the loader does, also one in an outdated form.

A file that is labelled with an older schema is converted once, when it is read, and
a notice says so. Nothing after that renames or moves a value (gh#2671), so an older
form under the current label, or under none, is refused by the loader and by every
way to validate. ``test_validator_normalise.py`` goes through all older names of the
sample; the forms here are more than another name.

This is not in a row of the rule table, because it is not about one rule, but about how
a file is read, by the loader and by each way to validate.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
import json
from pathlib import Path
from typing import Any

from click.testing import CliRunner
from edited_sample import sample_with
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.core import SUEWSConfig
from supy.data_model.core._yaml_io import (  # ruff: ignore[import-private-name]
    safe_dump_yaml,
)
from supy.data_model.validation import validate_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

RELEASE = Path(__file__).parents[1] / "fixtures" / "release_configs" / "2026.6.5.yml"
CONVERTED = "schema_converted"
UNKNOWN = "field.unknown"
PHYSICS = "model.physics"


def _read(source: Any) -> dict[str, Any]:
    return yaml.safe_load(source.read_text(encoding="utf-8"))


def _older(label: str = "2026.5") -> dict[str, Any]:
    """Return a configuration in the form of an older release, labelled as such."""
    config = _read(RELEASE)
    for bound in ("start_time", "end_time"):
        config["model"]["control"][bound] = sample_with({})["model"]["control"][bound]
    _forcing_file(config)
    config["schema_version"] = label
    return config


def _physics(**changes: Any) -> Callable[[dict[str, Any]], None]:
    return lambda config: config["model"]["physics"].update(copy.deepcopy(changes))


def _forcing_file(config: dict[str, Any]) -> None:
    control = config["model"]["control"]
    control["forcing_file"] = control.pop("forcing")["file"]


def _heat_in_storage(config: dict[str, Any]) -> None:
    storage = config["model"]["physics"]["storage_heat"]
    storage["ohm_inc_qf"] = storage.pop("ohm")["include_qf"]


@pytest.mark.parametrize("labelled", [True, False])
@pytest.mark.parametrize(
    ("change", "findings"),
    [
        (_forcing_file, {("model.control.forcing_file", UNKNOWN)}),
        (
            _heat_in_storage,
            {
                (f"{PHYSICS}.storage_heat", "scheme.unknown_name"),
                (f"{PHYSICS}.storage_heat.ohm_inc_qf", UNKNOWN),
            },
        ),
        (_physics(stebbs=0), {(f"{PHYSICS}.stebbs", "value.wrong_type")}),
        (
            _physics(stebbs={"value": 9}),
            {
                (f"{PHYSICS}.stebbs.capacitance", "field.needed_by_scheme"),
                (f"{PHYSICS}.stebbs.setpoint", "field.needed_by_scheme"),
                (f"{PHYSICS}.stebbs.value", UNKNOWN),
            },
        ),
        (_physics(stebbsmethod={"value": 0}), {(f"{PHYSICS}.stebbsmethod", UNKNOWN)}),
        (
            _physics(setpoint="variable"),
            {(f"{PHYSICS}.setpoint", "field.spelling_clash")},
        ),
    ],
    ids=["forcing_file", "ohm_inc_qf", "switch", "option", "stebbsmethod", "setpoint"],
)
def test_an_outdated_form_is_refused_where_it_stands(
    change, findings, labelled
) -> None:
    config = sample_with({})
    change(config)
    if not labelled:
        del config["schema_version"]
    with pytest.raises(ValueError):
        SUEWSConfig.from_dict(copy.deepcopy(config))
    report = validate_config(config)
    assert report.verdict == "cannot_run"
    assert {(issue.yaml_path, issue.code) for issue in report.errors} >= findings


def _older_file(folder: Path, config: dict[str, Any]) -> Path:
    path = folder / "older.yml"
    path.write_text(safe_dump_yaml(config, sort_keys=False), encoding="utf-8")
    return path


def _validate(way: str, path: Path, **choices: Any) -> tuple[bool, list[Any]]:
    """Return whether *path* is refused, and the rule, code and text of each finding."""
    if way.startswith("library"):
        report = validate_config(
            path, write_outputs=way == "library_written", **choices
        )
        findings = [vars(issue) for issue in report.issues]
        return report.verdict == "cannot_run", findings
    command = ["validate", str(path), "--forcing", "off", "--format", "json"]
    result = CliRunner().invoke(cli, command + ["--dry-run"] * (way == "dry_run"))
    data = json.loads(result.stdout)["data"]
    report = data["files"][0] if way == "dry_run" else data["validation_report"]
    return result.exit_code == 1, report["findings"]


WAYS = ("library", "library_written", "command", "dry_run")


@pytest.mark.parametrize("way", WAYS)
def test_an_older_file_is_converted_once_when_it_is_read(
    way: str, tmp_path: Path
) -> None:
    """The refusal of another field names the label that the user wrote."""
    config = _older("2026.1")
    paved = config["sites"][0]["properties"]["land_cover"]["paved"]
    paved["soildepth"] = paved.pop("soil_depth")
    config["sites"][0]["properties"]["not_a_field"] = 123
    refused, findings = _validate(way, _older_file(tmp_path, config))
    assert refused
    assert [f["rule_id"] for f in findings].count(CONVERTED) == 1
    unknown = [f["message"] for f in findings if f["code"] == UNKNOWN]
    assert len(unknown) == 1, unknown
    assert "labelled 2026.1 and was converted in memory" in unknown[0]
    updated = [_read(written) for written in tmp_path.glob("updated_*")]
    assert len(updated) == (way in {"library_written", "command"})
    for config in updated:
        paved = config["sites"][0]["properties"]["land_cover"]["paved"]
        assert "soil_depth" in paved
        assert "soildepth" not in paved


def test_an_older_mapping_is_converted_and_left_as_it_is() -> None:
    config = _older()
    before = copy.deepcopy(config)
    report = validate_config(config)
    assert config == before
    assert report.errors == []
    assert [issue.rule_id for issue in report.issues].count(CONVERTED) == 1


@pytest.mark.parametrize("way", ["library", "library_written"])
def test_the_notice_stays_when_the_mode_ends_the_check(
    way: str, tmp_path: Path
) -> None:
    config = _older()
    config["model"]["physics"]["stebbs"]["enabled"] = True
    path = _older_file(tmp_path, config)
    refused, findings = _validate(way, path, continue_on_error=False)
    assert refused
    rule_ids = [finding["rule_id"] for finding in findings]
    assert "experimental_features" in rule_ids
    assert rule_ids.count(CONVERTED) == 1


def _refused_for_its_label(config: dict[str, Any], reason: str) -> list[str]:
    """Load and validate; return the rules that report an error."""
    with pytest.raises(ValueError, match=reason):
        SUEWSConfig.from_dict(copy.deepcopy(config))
    report = validate_config(config)
    assert report.verdict == "cannot_run"
    assert reason in report.errors[0].message
    return [error.rule_id for error in report.errors]


def test_a_file_from_a_newer_suews_is_refused_and_not_judged() -> None:
    """Its fields may have another meaning there, so its empty latitude is no finding."""
    config = sample_with({"schema_version": "2099.1", "sites[0].properties.lat": None})
    reason = "it was written by a newer SUEWS"
    assert _refused_for_its_label(config, reason) == ["schema_version"]


def test_a_file_that_fits_no_release_is_refused() -> None:
    """It has an older name beside fields that only the current schema has."""
    config = sample_with({"schema_version": "2026.5"})
    _forcing_file(config)
    reason = "no release fits. Candidates: 2026.6.5"
    assert _refused_for_its_label(config, reason)[0] == "schema_version"
