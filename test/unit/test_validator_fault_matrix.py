"""Every pair of independent faults is reported on every validation route.

Validation collects every issue by default (#2615). A review that reads the
diff samples one combination of fault and route at a time; this module runs
all of them. Each fault below is independent of the others and, on its own,
fails validation and is the only fault recognised; the unaltered sample
passes with no error. Two rules then hold for every pair of faults on every
route:

- collecting every issue reports both faults;
- stopping at the first failure (``continue_on_error=False`` or
  ``--stop-on-error``) reports at least one of them, only faults of the pair,
  and no diagnostic the collecting run does not; two pairs show where each
  route stops (``STOP_WITNESSES``).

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
from typing import Any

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


# Each fault: how to inject it, and how to recognise its own diagnostic from
# a report entry's code and message. Each recogniser matches what only that
# fault produces (the configured file name, the value given, the sum it makes),
# so a different diagnostic on the same field does not count.
FAULTS: dict[
    str, tuple[Callable[[dict[str, Any]], None], Callable[[str, str], bool]]
] = {
    "missing_forcing": (
        _missing_forcing,
        lambda code, message: (
            "FORCING" in code
            and "Forcing file not found" in message
            and "no_such_forcing.txt" in message
        ),
    ),
    "unknown_scheme": (
        _unknown_scheme,
        # The schema check of a dry run names the value but not the field.
        lambda code, message: (
            "not_a_scheme" in message
            and (
                "'net_radiation' got unknown scheme name" in message
                or "is not valid under any of the given schemas" in message
            )
        ),
    ),
    "fraction_sum": (
        _fraction_sum,
        lambda code, message: "Surface fractions sum to 1.1000" in message,
    ),
    "missing_drainage": (
        _missing_drainage,
        lambda code, message: (
            "land_cover.paved.storage_drain_params" in message
            and "Missing drainage block" in message
        ),
    ),
    "spelling_clash": (
        _spelling_clash,
        lambda code, message: "both 'snow' and 'snow_use' are present" in message,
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

# Pairs that show where each route stops: faults in different stages report
# only the first stage's fault, and faults in the same stage both report,
# since the rest of the failing stage still runs. A dry run first loads the
# configuration in a file check of its own, which a spelling clash fails, so
# a dry run that stops on error stops there, before the structural stage.
_SAME_STAGE = ("missing_forcing", "spelling_clash")
STOP_WITNESSES = (
    (
        ("missing_forcing", "missing_drainage"),
        {route: {"missing_forcing"} for route in ROUTES},
    ),
    (
        _SAME_STAGE,
        {
            "library": set(_SAME_STAGE),
            "command": set(_SAME_STAGE),
            "dry_run": {"spelling_clash"},
            "dry_run_apply": {"spelling_clash"},
        },
    ),
)


@dataclass(frozen=True)
class Outcome:
    """What one validation run reported."""

    passed: bool
    entries: list[tuple[str, str]]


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
    """Run *route* on *path*: whether it passed, and each error as ``(code, message)``."""
    if route == "library":
        if stop:
            report = validate_config(path, forcing="on", continue_on_error=False)
        else:
            # Collecting is the default; the argument is left out on purpose.
            report = validate_config(path, forcing="on")
        return Outcome(
            report.is_config_runnable,
            [(issue.code, issue.message) for issue in report.errors],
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
            entries.append((code, str(error.get("message") or "")))
        else:
            entries.append(("", str(error)))
    return Outcome(result.exit_code == 0, entries)


def _found(entries: list[tuple[str, str]]) -> set[str]:
    """The injected faults reported; every error must belong to one of them."""
    _assert_all_recognised(entries)
    return {
        name
        for name, (_, matches) in FAULTS.items()
        if any(matches(code, message) for code, message in entries)
    }


def _assert_all_recognised(entries: list[tuple[str, str]]) -> None:
    """Every reported error is the diagnostic of one of the injected faults.

    An internal validator failure, or any other error, fails the test even
    when the expected faults are also reported.
    """
    unrecognised = [
        (code, message)
        for code, message in entries
        if not any(matches(code, message) for _, matches in FAULTS.values())
    ]
    assert not unrecognised, f"errors that match no injected fault: {unrecognised}"


def _messages(entries: list[tuple[str, str]]) -> set[str]:
    """Each diagnostic by its message, whitespace normalised."""
    return {" ".join(message.split()) for _, message in entries}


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
def test_collecting_reports_both_faults(tmp_path, route: str, pair) -> None:
    """Collecting every issue reports each fault of the pair."""
    outcome = _run(route, _write(tmp_path, pair), stop=False)
    assert not outcome.passed
    found = _found(outcome.entries)
    if pair not in KNOWN_GAPS:
        assert found == set(pair)
        return
    lost, reason = KNOWN_GAPS[pair]
    assert found != set(pair), (
        f"the gap is closed: remove {pair} from KNOWN_GAPS ({reason})"
    )
    assert found == set(pair) - {lost}, f"the known gap changed ({reason})"
    pytest.xfail(reason)


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("pair", PAIRS, ids=["+".join(p) for p in PAIRS])
def test_stopping_reports_a_subset(tmp_path, route: str, pair) -> None:
    """Stopping at the first failure reports a fault, and nothing collecting does not."""
    path = _write(tmp_path, pair)
    stopped = _run(route, path, stop=True)
    collected = _run(route, path, stop=False)
    assert not stopped.passed
    found = _found(stopped.entries)
    assert found, "stopping reported none of the faults"
    assert found <= set(pair)
    extra = _messages(stopped.entries) - _messages(collected.entries)
    assert not extra, f"stopping reported what collecting did not: {extra}"


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize(
    ("pair", "expected"),
    STOP_WITNESSES,
    ids=["+".join(pair) for pair, _ in STOP_WITNESSES],
)
def test_stopping_stops_after_the_failing_stage(
    tmp_path, route: str, pair, expected
) -> None:
    """Stopping leaves out a later stage's fault and keeps the failing stage's."""
    outcome = _run(route, _write(tmp_path, pair), stop=True)
    assert _found(outcome.entries) == expected[route]
