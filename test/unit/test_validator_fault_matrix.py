"""Every pair of independent faults is reported on every validation route.

Validation collects every issue by default (#2615). A review that reads the
diff samples one combination of fault and route at a time; this module runs
all of them. Each fault below is independent of the others and, on its own,
fails validation and is the only fault recognised; the unaltered sample
passes with no error. Two rules then hold for every pair of faults on every
route:

- collecting every issue reports both faults;
- stopping at the first failure (``continue_on_error=False`` or
  ``--stop-on-error``) reports exactly the pair's faults in its earliest
  stage on that route (``STOP_STAGES``), and no diagnostic the collecting
  run does not.

Every error reported must be the diagnostic of an injected fault, so an
internal validator failure or any other error fails the test. Pairs where
collecting still loses a fault are listed in ``KNOWN_GAPS`` with the fault
lost and the reason. The pair test asserts exactly that outcome and then
reports an expected failure, so a different fault lost, another error, or a
fix that closes the gap fails here until the entry is updated."""

from __future__ import annotations

from collections.abc import Callable
import copy
from dataclasses import dataclass
from functools import lru_cache
from importlib.resources import files
import itertools
import json
from typing import Any, NamedTuple

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SAMPLE_DIR = files("supy") / "sample_data"
_FORCING_NAME = "Kc_2012_data_60.txt"


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    return yaml.safe_load(
        (_SAMPLE_DIR / "sample_config.yml").read_text(encoding="utf-8")
    )


def _paved(cfg: dict[str, Any]) -> dict[str, Any]:
    return cfg["sites"][0]["properties"]["land_cover"]["paved"]


def _missing_forcing(cfg: dict[str, Any]) -> None:
    cfg["model"]["control"]["forcing"]["file"] = {"value": "no_such_forcing.txt"}


def _unknown_scheme(cfg: dict[str, Any]) -> None:
    cfg["model"]["physics"]["net_radiation"] = {"value": "not_a_scheme"}


def _fraction_sum(cfg: dict[str, Any]) -> None:
    _paved(cfg)["sfr"] = {"value": 0.53}


def _missing_drainage(cfg: dict[str, Any]) -> None:
    _paved(cfg).pop("storage_drain_params")


def _spelling_clash(cfg: dict[str, Any]) -> None:
    physics = cfg["model"]["physics"]
    physics["snow_use"] = copy.deepcopy(physics["snow"])


class Entry(NamedTuple):
    """One reported error: its code, message, and the field it names, if any."""

    code: str
    message: str
    location: str


# Each fault: how to inject it, and how to recognise its own diagnostic in a
# report entry. Each recogniser matches what only that fault produces (the
# configured file name, the value given on its field, the sum it makes), so a
# different diagnostic, or the same value on another field, does not count.
FAULTS: dict[str, tuple[Callable[[dict[str, Any]], None], Callable[[Entry], bool]]] = {
    "missing_forcing": (
        _missing_forcing,
        lambda e: (
            "FORCING" in e.code
            and "Forcing file not found" in e.message
            and "no_such_forcing.txt" in e.message
        ),
    ),
    "unknown_scheme": (
        _unknown_scheme,
        # The schema check of a dry run gives the field only as its path.
        lambda e: (
            "not_a_scheme" in e.message
            and (
                "'net_radiation' got unknown scheme name" in e.message
                or (
                    "is not valid under any of the given schemas" in e.message
                    and e.location == "model -> physics -> net_radiation"
                )
            )
        ),
    ),
    "fraction_sum": (
        _fraction_sum,
        lambda e: "Surface fractions sum to 1.1000" in e.message,
    ),
    "missing_drainage": (
        _missing_drainage,
        lambda e: (
            "land_cover.paved.storage_drain_params" in e.message
            and "Missing drainage block" in e.message
        ),
    ),
    "spelling_clash": (
        _spelling_clash,
        lambda e: "both 'snow' and 'snow_use' are present" in e.message,
    ),
}

ROUTES = ("library", "command", "dry_run", "dry_run_apply")

PAIRS = list(itertools.combinations(FAULTS, 2))

# Pairs where collecting every issue still loses a fault: the fault lost, and
# why. The pair test asserts exactly this outcome, so a different fault lost,
# an extra fault, or the gap closing all fail until the entry is updated.
KNOWN_GAPS: dict[tuple[str, str], tuple[str, str]] = {
    ("unknown_scheme", "missing_drainage"): (
        "missing_drainage",
        "#2670: the engine contract is not checked when the model cannot be "
        "built because a scheme name is invalid",
    ),
    ("fraction_sum", "missing_drainage"): (
        "missing_drainage",
        "#2670: the engine contract stops at the wrong surface-fraction sum, "
        "before the drainage check",
    ),
    ("missing_drainage", "spelling_clash"): (
        "missing_drainage",
        "#2671: with a spelling clash, the missing drainage block is not reported",
    ),
    ("unknown_scheme", "spelling_clash"): (
        "unknown_scheme",
        "#2671: with a spelling clash, the unknown scheme name is not reported",
    ),
    ("fraction_sum", "spelling_clash"): (
        "fraction_sum",
        "#2671: with a spelling clash, the wrong surface-fraction sum is not reported",
    ),
}

# The stage at which each route reports each fault, in the order the stages
# run. Stopping at the first failure reports the faults of the pair's
# earliest stage, all of them, since the rest of a failing stage still runs.
# The library and the command check structure (forcing file, spellings),
# then science (scheme names, fractions), then the model (engine contract).
# A dry run first normalises spellings and checks the JSON schema (which
# rejects the scheme name); with --science-fixes apply it skips that schema
# check and judges scheme names with the science.
_COMMAND_STAGES = {
    "missing_forcing": 0,
    "spelling_clash": 0,
    "unknown_scheme": 1,
    "fraction_sum": 1,
    "missing_drainage": 2,
}
STOP_STAGES: dict[str, dict[str, int]] = {
    "library": _COMMAND_STAGES,
    "command": _COMMAND_STAGES,
    "dry_run": {
        "spelling_clash": 0,
        "unknown_scheme": 1,
        "missing_forcing": 2,
        "fraction_sum": 3,
        "missing_drainage": 4,
    },
    "dry_run_apply": {
        "spelling_clash": 0,
        "missing_forcing": 1,
        "unknown_scheme": 2,
        "fraction_sum": 2,
        "missing_drainage": 3,
    },
}


def _first_stage(route: str, pair: tuple[str, ...]) -> set[str]:
    """The faults of *pair* in its earliest stage on *route*."""
    stages = STOP_STAGES[route]
    first = min(stages[fault] for fault in pair)
    return {fault for fault in pair if stages[fault] == first}


# A report that the validator itself failed, rather than a finding.
_INTERNAL_FAILURE_PREFIXES = ("Extended A/B/C dry-run validation failed",)
_INTERNAL_FAILURE_CODES = ("VALIDATOR.RULE_FAILED",)


@dataclass(frozen=True)
class Outcome:
    """What one validation run reported."""

    passed: bool
    entries: list[Entry]


def _write(tmp_path, faults: tuple[str, ...]):
    cfg = copy.deepcopy(_sample())
    for name in faults:
        FAULTS[name][0](cfg)
    # The genuine forcing file is always present, so a missing-forcing
    # diagnostic must name the file the configuration gives.
    (tmp_path / _FORCING_NAME).write_bytes((_SAMPLE_DIR / _FORCING_NAME).read_bytes())
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


def _run(route: str, path, *, stop: bool) -> Outcome:
    """Run *route* on *path*: whether it passed, and each error reported."""
    if route == "library":
        if stop:
            report = validate_config(path, forcing="on", continue_on_error=False)
        else:
            # Collecting is the default; the argument is left out on purpose.
            report = validate_config(path, forcing="on")
        return Outcome(
            report.is_config_runnable,
            [
                Entry(issue.code, issue.message, issue.yaml_path or "")
                for issue in report.errors
            ],
        )
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if route == "dry_run":
        args.append("--dry-run")
    elif route == "dry_run_apply":
        args += ["--dry-run", "--science-fixes", "apply"]
    if stop:
        args.append("--stop-on-error")
    result = CliRunner().invoke(cli, args)
    if result.exception is not None and not isinstance(result.exception, SystemExit):
        raise result.exception
    assert result.exit_code in {0, 1}, result.output
    entries = []
    for error in json.loads(result.stdout)["errors"]:
        if isinstance(error, dict):
            # A dry run carries the validator's code as ``issue_code``.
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
    return Outcome(result.exit_code == 0, entries)


def _found(entries: list[Entry]) -> set[str]:
    """The injected faults reported; every error must belong to one of them."""
    _assert_all_recognised(entries)
    return {
        name
        for name, (_, matches) in FAULTS.items()
        if any(matches(entry) for entry in entries)
    }


def _recognised(entry: Entry) -> bool:
    """True when *entry* is the diagnostic of an injected fault, and nothing else.

    A report of the validator's own failure never counts, even when it quotes
    a fault's message. An engine-contract error lists one finding per line
    under a heading; each finding must belong to a fault, so an unrelated
    finding beside an expected one is caught.
    """
    if entry.location == "pipeline" or entry.message.startswith(
        _INTERNAL_FAILURE_PREFIXES
    ):
        return False
    if entry.code.startswith(_INTERNAL_FAILURE_CODES):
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
            any(matches(entry._replace(message=line)) for _, matches in FAULTS.values())
            for line in findings
        )
    return any(matches(entry) for _, matches in FAULTS.values())


def _assert_all_recognised(entries: list[Entry]) -> None:
    """Every reported error is the diagnostic of one of the injected faults.

    An internal validator failure, or any other error, fails the test even
    when the expected faults are also reported.
    """
    unrecognised = [entry for entry in entries if not _recognised(entry)]
    assert not unrecognised, f"errors that match no injected fault: {unrecognised}"


def _messages(entries: list[Entry]) -> set[str]:
    """Each diagnostic by its message, whitespace normalised."""
    return {" ".join(entry.message.split()) for entry in entries}


@pytest.mark.parametrize("route", ROUTES)
def test_the_unaltered_sample_passes(tmp_path, route: str) -> None:
    """The matrix starts from a configuration that passes with no error."""
    outcome = _run(route, _write(tmp_path, ()), stop=False)
    assert outcome.entries == []
    assert outcome.passed


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("fault", list(FAULTS))
def test_each_fault_alone_is_reported(tmp_path, route: str, fault: str) -> None:
    """A fault on its own fails validation and is the only fault recognised."""
    outcome = _run(route, _write(tmp_path, (fault,)), stop=False)
    assert not outcome.passed
    assert _found(outcome.entries) == {fault}


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("pair", PAIRS, ids=["+".join(p) for p in PAIRS])
def test_each_pair_of_faults(tmp_path, route: str, pair) -> None:
    """Stopping reports the first stage's faults; collecting reports both.

    One test runs both modes on the same file, so collecting is run once per
    pair and route, and the stop-mode diagnostics can be compared with it.
    """
    path = _write(tmp_path, pair)
    stopped = _run(route, path, stop=True)
    collected = _run(route, path, stop=False)

    assert not stopped.passed
    assert _found(stopped.entries) == _first_stage(route, pair)
    extra = _messages(stopped.entries) - _messages(collected.entries)
    assert not extra, f"stopping reported what collecting did not: {extra}"

    assert not collected.passed
    found = _found(collected.entries)
    if pair not in KNOWN_GAPS:
        assert found == set(pair)
        return
    lost, reason = KNOWN_GAPS[pair]
    assert found != set(pair), (
        f"the gap is closed: remove {pair} from KNOWN_GAPS ({reason})"
    )
    assert found == set(pair) - {lost}, f"the known gap changed ({reason})"
    pytest.xfail(reason)
