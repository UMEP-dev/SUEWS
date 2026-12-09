"""Every validate route gives the loader's verdict on outdated names and forms.

``suews validate`` and ``validate_config`` answer one question: will
``SUEWSConfig.from_yaml`` load this file? Before gh#2671 the pre-check renamed
outdated spellings and folded older forms itself, so a current or unlabelled
file that the loader refuses could be reported runnable. Now the only
conversion is the converter's, at the entry, for files labelled with an older
schema; nothing after the entry renames or moves a value.

Each case writes the sample configuration with one outdated name or older form
and runs the loader and every public route on it. The check is that the route
agrees with the loader: refused by the loader means the library reports
``cannot_run`` and the command exits 1; loaded means neither. Two controls keep
the test honest: the unchanged sample loads, and an outdated name in a file
labelled with an older schema is converted and loads.

What it does not cover: spellings older than a file's own label (the
older-than-label check belongs to the conversion line, gh#2734), and inputs
other than the sample configuration.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from importlib.resources import files
from pathlib import Path
from typing import Any

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import validate_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_SAMPLE_DIR = files("supy") / "sample_data"
_FORCING_NAME = "Kc_2012_data_60.txt"
_BASE = yaml.safe_load((_SAMPLE_DIR / "sample_config.yml").read_text(encoding="utf-8"))


def _paved(cfg: dict) -> dict:
    return cfg["sites"][0]["properties"]["land_cover"]["paved"]


def _soildepth(cfg: dict) -> None:
    _paved(cfg)["soildepth"] = _paved(cfg).pop("soil_depth")


def _netradiationmethod(cfg: dict) -> None:
    physics = cfg["model"]["physics"]
    physics["netradiationmethod"] = physics.pop("net_radiation")


def _forcing_file(cfg: dict) -> None:
    control = cfg["model"]["control"]
    control["forcing_file"] = control.pop("forcing")["file"]


def _nested_ohm_inc_qf(cfg: dict) -> None:
    # The 2026.5 spelling, storage_heat.ohm_inc_qf.
    storage = cfg["model"]["physics"]["storage_heat"]
    storage["ohm_inc_qf"] = storage.pop("ohm")["include_qf"]


def _flat_stebbs_toggle(cfg: dict) -> None:
    # The flat master toggle that predates the nested stebbs block.
    cfg["model"]["physics"]["stebbs"] = 0


def _unchanged(cfg: dict) -> None:
    return None


# (name, edit, schema_version written: None drops the label, "keep" keeps it).
_CASES: list[tuple[str, Callable[[dict], None], str | None]] = [
    ("soildepth_unlabelled", _soildepth, None),
    ("soildepth_current", _soildepth, "keep"),
    ("netradiationmethod_unlabelled", _netradiationmethod, None),
    ("forcing_file_unlabelled", _forcing_file, None),
    ("forcing_file_current", _forcing_file, "keep"),
    ("nested_ohm_inc_qf_unlabelled", _nested_ohm_inc_qf, None),
    ("flat_stebbs_toggle_unlabelled", _flat_stebbs_toggle, None),
    # Controls: these load.
    ("sample_unchanged", _unchanged, "keep"),
    ("forcing_file_labelled_2026_5", _forcing_file, "2026.5"),
]
_LOADS = {"sample_unchanged", "forcing_file_labelled_2026_5"}

_ROUTES: dict[str, list[str] | None] = {
    "library": None,
    "command": [],
    "command_dev": ["--mode", "dev"],
    "dry_run": ["--dry-run"],
    "dry_run_apply": ["--dry-run", "--science-fixes", "apply"],
}


def _write(tmp_path: Path, edit: Callable[[dict], None], label: str | None) -> Path:
    cfg: dict[str, Any] = copy.deepcopy(_BASE)
    edit(cfg)
    if label is None:
        cfg.pop("schema_version", None)
    elif label != "keep":
        cfg["schema_version"] = label
    (tmp_path / _FORCING_NAME).write_bytes((_SAMPLE_DIR / _FORCING_NAME).read_bytes())
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


def _loader_refuses(path: Path) -> bool:
    try:
        SUEWSConfig.from_yaml(str(path))
    except ValueError:  # pydantic's ValidationError is a ValueError
        return True
    return False


def _route_refuses(route: str, path: Path) -> bool:
    extra = _ROUTES[route]
    if extra is None:
        return validate_config(path, forcing="on").verdict == "cannot_run"
    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "on", "--format", "json", *extra]
    )
    if result.exception is not None and not isinstance(result.exception, SystemExit):
        raise result.exception
    assert result.exit_code in {0, 1}, result.output
    return result.exit_code == 1


@pytest.mark.parametrize("route", tuple(_ROUTES))
@pytest.mark.parametrize(
    ("case", "edit", "label"), _CASES, ids=[name for name, _, _ in _CASES]
)
def test_route_gives_the_loader_verdict(
    tmp_path: Path,
    case: str,
    edit: Callable[[dict], None],
    label: str | None,
    route: str,
) -> None:
    """The route refuses exactly when the loader refuses."""
    path = _write(tmp_path, edit, label)
    refused = _loader_refuses(path)
    # Pin the loader side too, so a case that stops exercising a refusal
    # (or a control that stops loading) fails here rather than passing.
    assert refused == (case not in _LOADS)
    assert _route_refuses(route, path) == refused
