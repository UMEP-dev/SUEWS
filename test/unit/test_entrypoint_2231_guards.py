"""Entry-point CLI regression tests for #2231 (#2202, #2204, #2203, #2145)."""

from __future__ import annotations

from importlib.resources import files
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli as suews_cli
from supy.cmd.validate_config import cli as validate_cli

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR", "C-STRICT"),
]


def _copy_sample_case(dest_dir: Path, mutator=None) -> Path:
    dest_dir.mkdir(parents=True, exist_ok=True)
    sample_dir = files("supy") / "sample_data"
    for item in sample_dir.iterdir():
        if item.is_file():
            (dest_dir / item.name).write_bytes(item.read_bytes())
    cfg_path = dest_dir / "sample_config.yml"
    if mutator is not None:
        data = yaml.safe_load(cfg_path.read_text(encoding="utf-8"))
        mutator(data)
        cfg_path.write_text(
            yaml.safe_dump(data, default_flow_style=False, sort_keys=False),
            encoding="utf-8",
        )
    return cfg_path


def test_2202_suews_run_rejects_zero_lai_max_on_active_vegetation(
    tmp_path: Path,
) -> None:
    """#2202: ``suews run`` rejects ``lai_max <= 0`` on active vegetation with clear error."""

    def _zero_grass_lai_max(data: dict) -> None:
        grass = data["sites"][0]["properties"]["land_cover"]["grass"]
        assert float(grass["sfr"]["value"]) > 0.0
        grass["lai"]["lai_max"] = {"value": 0.0}

    cfg_path = _copy_sample_case(tmp_path / "lai_max_zero", mutator=_zero_grass_lai_max)
    res = CliRunner().invoke(suews_cli, ["run", str(cfg_path)])
    assert res.exit_code != 0, res.output
    assert "grass.lai.lai_max" in res.output
    assert "must be greater than 0" in res.output


@pytest.mark.parametrize(
    ("label", "value"),
    [("code-5", {"value": 5}), ("name-alternative", "alternative")],
)
def test_2204_suews_validate_rejects_roughlenmommethod_5_with_report_and_exit_status(
    tmp_path: Path, label: str, value: object
) -> None:
    """#2204: ``suews validate`` rejects RoughLenMomMethod=5 with clear report and exit code 1."""
    case_dir = tmp_path / f"roughlen_{label}"
    cfg_path = _copy_sample_case(
        case_dir,
        mutator=lambda d: d["model"]["physics"].__setitem__(
            "roughness_length_momentum", value
        ),
    )
    runner = CliRunner()

    # 1. Dry-run JSON envelope
    res_dry = runner.invoke(
        validate_cli, ["--dry-run", "--format", "json", str(cfg_path)]
    )
    assert res_dry.exit_code == 1, res_dry.output
    env = json.loads(res_dry.stdout)
    assert env["status"] == "error"
    assert env["data"]["is_valid"] is False
    assert env["data"]["verdict"] == "cannot_run"
    assert any(
        "roughness_length_momentum" in str(err.get("message", "")).lower()
        or "roughness_length_momentum" in str(err.get("yaml_path", "")).lower()
        or "alternative" in str(err.get("message", "")).lower()
        for err in env["errors"]
    ), env["errors"]

    # 2. Full validation pipeline with written report and JSON sidecar
    res_full = runner.invoke(
        validate_cli, ["--forcing", "off", "--format", "json", str(cfg_path)]
    )
    assert res_full.exit_code == 1, res_full.output
    report_path = case_dir / "report_sample_config.txt"
    assert report_path.is_file()
    report_text = report_path.read_text(encoding="utf-8")
    assert "## ACTION NEEDED" in report_text
    assert (
        "roughness_length_momentum" in report_text.lower()
        or "alternative" in report_text.lower()
    ), report_text
    sidecar = json.loads(
        (case_dir / "report_sample_config.json").read_text(encoding="utf-8")
    )
    assert sidecar["overall_status"] == "FAILED"
    assert sidecar["verdict"] == "cannot_run"


@pytest.mark.parametrize(
    ("label", "mutate", "expected_fragment"),
    [
        (
            "malformed-key",
            lambda wd: (wd.pop("1"), wd.__setitem__("+1", 0.5)),
            "+1",
        ),
        (
            "colliding-key",
            lambda wd: wd.__setitem__("01", 0.9),
            "01",
        ),
    ],
)
def test_2203_full_cli_validate_pipeline_rejects_invalid_24hr_profile_keys(
    tmp_path: Path, label: str, mutate, expected_fragment: str
) -> None:
    """#2203: Full ABC ``suews validate`` rejects malformed/colliding 24-hr keys with exit code 1."""

    def _mutate_profile(data: dict) -> None:
        wd = data["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
            "ahprof_24hr"
        ]["working_day"]
        mutate(wd)

    case_dir = tmp_path / f"profile_{label}"
    cfg_path = _copy_sample_case(case_dir, mutator=_mutate_profile)
    runner = CliRunner()

    # 1. Full default ABC pipeline (not just -p C)
    res_full = runner.invoke(
        validate_cli, ["--forcing", "off", "--format", "json", str(cfg_path)]
    )
    assert res_full.exit_code == 1, res_full.output
    env_full = json.loads(res_full.stdout)
    assert env_full["status"] == "error"
    assert env_full["data"]["verdict"] == "cannot_run"
    combined_errors = " ".join(
        str(err.get("message", "")) for err in env_full["errors"]
    )
    assert expected_fragment in combined_errors, env_full["errors"]

    report_text = (case_dir / "report_sample_config.txt").read_text(encoding="utf-8")
    assert "## ACTION NEEDED" in report_text
    assert expected_fragment in report_text

    # 2. Full ABC dry-run JSON
    res_dry = runner.invoke(
        validate_cli, ["--dry-run", "--format", "json", str(cfg_path)]
    )
    assert res_dry.exit_code == 1, res_dry.output
    env_dry = json.loads(res_dry.stdout)
    assert env_dry["status"] == "error"
    assert env_dry["data"]["verdict"] == "cannot_run"
    assert any(
        expected_fragment in str(err.get("message", "")) for err in env_dry["errors"]
    ), env_dry["errors"]


def test_2145_drainage_coefficient_errors_rejected_by_suews_validate_and_suews_run(
    tmp_path: Path,
) -> None:
    """#2145: Active drainage coefficient omission fails in ``suews validate`` and ``suews run``."""

    def _drop_paved_drain_coef_1(data: dict) -> None:
        sdp = data["sites"][0]["properties"]["land_cover"]["paved"][
            "storage_drain_params"
        ]
        sdp["drain_eq"] = {"value": 3}
        sdp["drain_coef_1"] = None

    case_dir = tmp_path / "bad_drainage"
    cfg_path = _copy_sample_case(case_dir, mutator=_drop_paved_drain_coef_1)
    runner = CliRunner()

    # 1. suews validate --dry-run --format json
    res_dry = runner.invoke(
        validate_cli, ["--dry-run", "--format", "json", str(cfg_path)]
    )
    assert res_dry.exit_code == 1, res_dry.output
    env_dry = json.loads(res_dry.stdout)
    assert env_dry["status"] == "error"
    assert env_dry["data"]["verdict"] == "cannot_run"
    assert any(
        "drain_coef_1" in str(err.get("message", ""))
        or "storage_drain_params" in str(err.get("yaml_path", ""))
        for err in env_dry["errors"]
    ), env_dry["errors"]

    # 2. suews validate full pipeline (writes report)
    res_full = runner.invoke(
        validate_cli, ["--forcing", "off", "--format", "json", str(cfg_path)]
    )
    assert res_full.exit_code == 1, res_full.output
    env_full = json.loads(res_full.stdout)
    assert env_full["status"] == "error"
    assert env_full["data"]["verdict"] == "cannot_run"
    report_text = (case_dir / "report_sample_config.txt").read_text(encoding="utf-8")
    assert "drain_coef_1" in report_text or "storage_drain_params" in report_text

    # 3. suews run (in-process CliRunner)
    res_run = runner.invoke(suews_cli, ["run", str(cfg_path)])
    assert res_run.exit_code != 0, res_run.output
    assert (
        "drain_coef_1" in res_run.output or "storage_drain_params" in res_run.output
    ), res_run.output
