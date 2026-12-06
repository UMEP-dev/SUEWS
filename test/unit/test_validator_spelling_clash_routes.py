"""A spelling clash does not hide the other faults, on any validation route.

An option given under two spellings is an error, but the checks after it read
the configuration with the spelling the error says to keep (#2671). So, when
every issue is collected (the default), a configuration with a spelling clash
and one other fault reports both, on each public route: the library
(``validate_config``), the command (``suews validate``) and its two dry runs.
Every error reported must belong to one of the two faults, and the library and
the command report the clash exactly once.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from functools import lru_cache
from importlib.resources import files
import json
import sys
from typing import Any, NamedTuple

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.validation import validate_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_SAMPLE_DIR = files("supy") / "sample_data"
_FORCING_NAME = "Kc_2012_data_60.txt"

ROUTES = ("library", "command", "dry_run", "dry_run_apply")
# The dry runs read the file a second time before the engine runs, so they
# may repeat the clash; the next change in this series makes them read it
# once.
_ROUTES_REPORTING_ONCE = ("library", "command")


class Entry(NamedTuple):
    """One reported error: its code, message, and the field it names."""

    code: str
    message: str
    location: str


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    return yaml.safe_load((_SAMPLE_DIR / "sample_config.yml").read_text("utf-8"))


def _physics(cfg: dict[str, Any]) -> dict[str, Any]:
    return cfg["model"]["physics"]


def _paved(cfg: dict[str, Any]) -> dict[str, Any]:
    return cfg["sites"][0]["properties"]["land_cover"]["paved"]


# Each clash: how to give one option two spellings, and its diagnostic.
CLASHES: dict[str, tuple[Callable[[dict], None], Callable[[Entry], bool]]] = {
    "public_and_internal": (
        lambda cfg: _physics(cfg).update(snow_use=copy.deepcopy(_physics(cfg)["snow"])),
        lambda e: "both 'snow' and 'snow_use' are present" in e.message,
    ),
    "deprecated_and_current": (
        lambda cfg: _physics(cfg).update(
            netradiationmethod=copy.deepcopy(_physics(cfg)["net_radiation"])
        ),
        lambda e: "'netradiationmethod' (deprecated) and 'net_radiation'" in e.message,
    ),
    "nested_and_flat_stebbs": (
        lambda cfg: _physics(cfg).update(setpoint={"value": 0}),
        lambda e: (
            "both nested 'stebbs' and flat STEBBS physics switches (setpoint)"
            in e.message
        ),
    ),
    "nested_and_flat_ohm": (
        lambda cfg: _physics(cfg).update(ohm_inc_qf={"value": 0}),
        lambda e: (
            "both flat 'ohm_inc_qf' and nested 'storage_heat.ohm.include_qf'"
            in e.message
        ),
    ),
}

# The other faults: each fails validation on its own; recognised by what only
# it produces.
FAULTS: dict[str, tuple[Callable[[dict], None], Callable[[Entry], bool]]] = {
    "missing_forcing": (
        lambda cfg: cfg["model"]["control"]["forcing"].update(
            file={"value": "no_such_forcing.txt"}
        ),
        lambda e: (
            "Forcing file not found" in e.message and "no_such_forcing.txt" in e.message
        ),
    ),
    "unknown_scheme": (
        lambda cfg: _physics(cfg).update(net_radiation={"value": "not_a_scheme"}),
        lambda e: "not_a_scheme" in e.message,
    ),
    "fraction_sum": (
        lambda cfg: _paved(cfg).update(sfr={"value": 0.53}),
        lambda e: "Surface fractions sum to 1.1000" in e.message,
    ),
    "missing_drainage": (
        lambda cfg: _paved(cfg).pop("storage_drain_params"),
        lambda e: (
            "land_cover.paved.storage_drain_params" in e.message
            and "Missing drainage block" in e.message
        ),
    ),
}

# Every clash against every other fault, plus each further clash beside one
# fault the scientific check finds.
PAIRS = [("public_and_internal", fault) for fault in FAULTS] + [
    (clash, "missing_drainage") for clash in CLASHES if clash != "public_and_internal"
]


def _write(tmp_path, clash: str, fault: str):
    cfg = copy.deepcopy(_sample())
    FAULTS[fault][0](cfg)
    CLASHES[clash][0](cfg)
    (tmp_path / _FORCING_NAME).write_bytes((_SAMPLE_DIR / _FORCING_NAME).read_bytes())
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


def _errors(route: str, path) -> list[Entry]:
    """Run *route* on *path*, collecting every issue; return each error."""
    if route == "library":
        report = validate_config(path, forcing="on")
        return [
            Entry(issue.code, issue.message, issue.yaml_path or "")
            for issue in report.errors
        ]
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if route == "dry_run":
        args.append("--dry-run")
    elif route == "dry_run_apply":
        args += ["--dry-run", "--science-fixes", "apply"]
    result = CliRunner().invoke(cli, args)
    if result.exception is not None and not isinstance(result.exception, SystemExit):
        raise result.exception
    assert result.exit_code == 1, result.output
    entries = []
    for error in json.loads(result.stdout)["errors"]:
        if isinstance(error, dict):
            code = str(error.get("issue_code") or error.get("code") or "")
            location = str(
                error.get("schema_path")
                or error.get("field")
                or error.get("path")
                or ""
            )
            entries.append(Entry(code, str(error.get("message") or ""), location))
        else:
            entries.append(Entry("", str(error), ""))
    return entries


def _belongs(entry: Entry, matchers) -> bool:
    """Whether *entry* is the diagnostic of one of the injected faults.

    An engine-contract error lists one finding per line under a heading;
    each finding must belong to a fault.
    """
    if entry.code.startswith("VALIDATOR.RULE_FAILED") or entry.location == "pipeline":
        return False
    if "ENGINE_CONTRACT" in entry.code:
        findings = [
            line
            for line in entry.message.splitlines()
            if line.strip()
            and not line.rstrip().endswith(":")
            and not line.lstrip().startswith("(")
        ]
        return bool(findings) and all(
            any(match(entry._replace(message=line)) for match in matchers)
            for line in findings
        )
    return any(match(entry) for match in matchers)


# The dry run's own schema check still reads the file as written, and a flat
# OHMIncQF beside the nested form fails its schema with an unrelated message.
# The next change in this series makes the dry run read the configuration
# through the validator's entry; it removes this entry.
_DRY_RUN_GAPS = {("nested_and_flat_ohm", "missing_drainage", "dry_run")}


_DRY_RUN_GAP = pytest.mark.xfail(
    strict=True, reason="the dry run's schema check reads the file as written"
)


def _cases():
    for clash, fault in PAIRS:
        for route in ROUTES:
            if (clash, fault, route) in _DRY_RUN_GAPS:
                yield pytest.param(clash, fault, route, marks=_DRY_RUN_GAP)
            else:
                yield pytest.param(clash, fault, route)


@pytest.mark.parametrize("clash, fault, route", list(_cases()))
def test_a_spelling_clash_and_another_fault_are_both_reported(
    tmp_path, route: str, clash: str, fault: str
) -> None:
    is_clash = CLASHES[clash][1]
    is_fault = FAULTS[fault][1]

    entries = _errors(route, _write(tmp_path, clash, fault))

    stray = [e for e in entries if not _belongs(e, (is_clash, is_fault))]
    assert stray == [], entries
    clash_reports = [e for e in entries if is_clash(e)]
    assert clash_reports, entries
    assert any(is_fault(e) for e in entries), entries
    if route in _ROUTES_REPORTING_ONCE:
        assert len(clash_reports) == 1, clash_reports
        assert clash_reports[0].code == "A.PIPELINE.NORMALISATION_ERROR"


@pytest.mark.parametrize("route", _ROUTES_REPORTING_ONCE)
def test_the_configuration_file_is_read_once(tmp_path, monkeypatch, route) -> None:
    """The library and the command read the file once, through the entry."""
    path = _write(tmp_path, "public_and_internal", "missing_drainage").resolve()
    reads: list[str] = []
    read_text = type(path).read_text
    builtin_open = open

    def counting_read_text(self, *args, **kwargs):
        if self.resolve() == path:
            reads.append("read_text")
        return read_text(self, *args, **kwargs)

    def counting_open(file, mode="r", *args, **kwargs):
        # The command first opens the file to read one byte, so that a
        # missing or unreadable file gets its own message; no check reads
        # that byte, so the probe is not a read of the configuration.
        probe = sys._getframe(1).f_code.co_name == "validate_input_file"
        if (
            not probe
            and "r" in mode
            and isinstance(file, (str, type(path)))
            and type(path)(file).resolve() == path
        ):
            reads.append("open")
        return builtin_open(file, mode, *args, **kwargs)

    monkeypatch.setattr(type(path), "read_text", counting_read_text)
    monkeypatch.setattr("builtins.open", counting_open)

    _errors(route, path)

    assert reads == ["read_text"]


def test_the_published_document_keeps_each_spelling_as_written(tmp_path) -> None:
    """After a clash, the updated YAML is the file as written.

    Folding the two STEBBS spellings would publish one of the two values
    under one name, so the published file would read as if the clash had
    been settled; with the file as written, the user decides which to keep.
    """
    cfg = copy.deepcopy(_sample())
    stebbs = _physics(cfg)["stebbs"]
    given = stebbs["parameter_source"]
    other = "provided" if given != "provided" else "default"
    stebbs["parameters"] = other
    (tmp_path / _FORCING_NAME).write_bytes((_SAMPLE_DIR / _FORCING_NAME).read_bytes())
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(cli, ["validate", str(path), "--format", "json"])

    assert result.exit_code == 1, result.output
    published = [p for p in tmp_path.iterdir() if p.name.startswith("updated")]
    assert len(published) == 1, sorted(p.name for p in tmp_path.iterdir())
    written = _physics(yaml.safe_load(published[0].read_text("utf-8")))["stebbs"]
    assert written["parameter_source"] == given
    assert written["parameters"] == other
