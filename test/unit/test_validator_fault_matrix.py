"""Every pair of independent faults is reported on every validation route.

Validation collects every issue by default (#2615). A review that reads the
diff samples one combination of fault and route at a time; this module runs
all of them. Each fault below is independent of the others and is reported
when it is the only fault. Two rules then hold for every pair of faults on
every route:

- collecting every issue reports both faults;
- stopping at the first failure (``continue_on_error=False`` or
  ``--stop-on-error``) reports at least one of them and nothing the
  collecting run does not.

Pairs where collecting still loses a fault are listed in ``KNOWN_GAPS`` with
the reason, as strict expected failures, so a fix that closes a gap fails
here until its entry is removed.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from functools import lru_cache
from importlib.resources import files
import itertools
import json
import shutil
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


# Each fault: how to inject it, and how to recognise it in a report entry
# given as (code, text), where text holds the entry's message and path.
FAULTS: dict[
    str, tuple[Callable[[dict[str, Any]], None], Callable[[str, str], bool]]
] = {
    "missing_forcing": (
        _missing_forcing,
        lambda code, text: "FORCING" in code or "no_such_forcing.txt" in text,
    ),
    "unknown_scheme": (_unknown_scheme, lambda code, text: "not_a_scheme" in text),
    "fraction_sum": (
        _fraction_sum,
        lambda code, text: (
            "SURFACE_FRACTIONS" in code or "Surface fractions sum" in text
        ),
    ),
    "missing_drainage": (
        _missing_drainage,
        lambda code, text: "storage_drain_params" in text,
    ),
    "spelling_clash": (
        _spelling_clash,
        lambda code, text: (
            "NORMALISATION" in code or ("'snow'" in text and "'snow_use'" in text)
        ),
    ),
}

ROUTES = ("library", "command", "dry_run", "dry_run_apply")

PAIRS = list(itertools.combinations(FAULTS, 2))

# Pairs where collecting every issue still loses a fault, with the reason.
KNOWN_GAPS: dict[tuple[str, str], str] = {
    ("unknown_scheme", "missing_drainage"): (
        "#2670: the engine contract cannot build the model when a scheme name "
        "is invalid"
    ),
    ("fraction_sum", "missing_drainage"): (
        "#2670: validate_for_engine stops at its first failing check"
    ),
    ("missing_drainage", "spelling_clash"): (
        "#2671: a normalisation error stops every check after the structural stage"
    ),
    ("unknown_scheme", "spelling_clash"): (
        "#2671: a normalisation error stops every check after the structural stage"
    ),
    ("fraction_sum", "spelling_clash"): (
        "#2671: a normalisation error stops every check after the structural stage"
    ),
}


def _write(tmp_path, faults: tuple[str, ...]):
    cfg = copy.deepcopy(_sample())
    for name in faults:
        FAULTS[name][0](cfg)
    if "missing_forcing" not in faults:
        shutil.copyfile(str(_SAMPLE_DIR / _FORCING_NAME), tmp_path / _FORCING_NAME)
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


def _entries(route: str, path, *, stop: bool) -> list[tuple[str, str]]:
    """Run *route* on *path*; return each reported error as ``(code, text)``."""
    if route == "library":
        report = validate_config(path, forcing="on", continue_on_error=not stop)
        return [
            (issue.code, f"{issue.message} {issue.yaml_path or ''}")
            for issue in report.errors
        ]
    args = ["validate", str(path), "--forcing", "on", "--format", "json"]
    if route == "dry_run":
        args.append("--dry-run")
    elif route == "dry_run_apply":
        args += ["--dry-run", "--science-fixes", "apply"]
    if stop:
        args.append("--stop-on-error")
    result = CliRunner().invoke(cli, args)
    entries = []
    for error in json.loads(result.stdout)["errors"]:
        if isinstance(error, dict):
            # A dry run carries the validator's code as ``issue_code``.
            code = str(error.get("issue_code") or error.get("code") or "")
            entries.append((code, json.dumps(error)))
        else:
            entries.append(("", str(error)))
    return entries


def _found(entries: list[tuple[str, str]]) -> set[str]:
    return {
        name
        for name, (_, matches) in FAULTS.items()
        if any(matches(code, text) for code, text in entries)
    }


@pytest.mark.parametrize("route", ROUTES)
def test_the_unaltered_sample_reports_no_fault(tmp_path, route: str) -> None:
    """The matrix starts from a configuration none of the faults match."""
    assert _found(_entries(route, _write(tmp_path, ()), stop=False)) == set()


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("fault", list(FAULTS))
def test_each_fault_alone_is_reported(tmp_path, route: str, fault: str) -> None:
    """A fault on its own is reported, and is the only fault recognised."""
    found = _found(_entries(route, _write(tmp_path, (fault,)), stop=False))
    assert found == {fault}


def _pair_params():
    for route in ROUTES:
        for pair in PAIRS:
            marks = []
            if pair in KNOWN_GAPS:
                marks.append(pytest.mark.xfail(strict=True, reason=KNOWN_GAPS[pair]))
            yield pytest.param(route, pair, marks=marks, id=f"{route}-{'+'.join(pair)}")


@pytest.mark.parametrize(("route", "pair"), list(_pair_params()))
def test_collecting_reports_both_faults(tmp_path, route: str, pair) -> None:
    """Collecting every issue reports each fault of the pair."""
    found = _found(_entries(route, _write(tmp_path, pair), stop=False))
    assert found == set(pair)


@pytest.mark.parametrize("route", ROUTES)
@pytest.mark.parametrize("pair", PAIRS, ids=["+".join(p) for p in PAIRS])
def test_stopping_reports_a_subset(tmp_path, route: str, pair) -> None:
    """Stopping at the first failure reports a fault, and nothing collecting does not."""
    path = _write(tmp_path, pair)
    stopped = _found(_entries(route, path, stop=True))
    collected = _found(_entries(route, path, stop=False))
    assert stopped, "stopping reported none of the faults"
    assert stopped <= set(pair)
    assert stopped <= collected
