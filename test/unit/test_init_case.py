"""Tests for ``suews init`` (gh#1362).

Covers:
- JSON envelope success on the simple-urban template.
- Default text output mode.
- Refusal to overwrite an existing config in the target directory.
- Reserved-but-unshipped templates return a structured error envelope.
- Acceptance criterion: the scaffolded YAML parses under ``suews validate``.
"""

from __future__ import annotations

from importlib.resources import as_file, files
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

import supy.suews_sim as suews_sim
from supy.cmd.init_case import init_case_cmd
from supy.cmd.suews_cli import cli as dispatcher
from supy.suews_sim import SUEWSSimulation

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API", "C-SAVE")]


def test_init_simple_urban_json(tmp_path: Path) -> None:
    """Successful scaffold produces a config file and a parseable envelope."""
    out_dir = tmp_path / "case01"

    runner = CliRunner()
    result = runner.invoke(
        init_case_cmd,
        [str(out_dir), "--template", "simple-urban", "--format", "json"],
    )
    assert result.exit_code == 0, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "success"

    data = envelope["data"]
    assert data["template"] == "simple-urban"
    assert data["target_dir"] == str(out_dir)
    assert data["files_created"], "files_created list must be non-empty"
    assert data["schema_version"], "schema_version must be reported"
    assert data["next_steps"], "next_steps must be non-empty"
    assert data["next_steps"][-1] == f"suews run {out_dir / 'sample_config.yml'}"
    assert "--output" not in data["next_steps"][-1]

    # Config file must exist on disk and look like a SUEWS YAML.
    path_yaml = out_dir / "sample_config.yml"
    assert path_yaml.exists()
    parsed = yaml.safe_load(path_yaml.read_text(encoding="utf-8"))
    assert "schema_version" in parsed
    assert "model" in parsed


def test_init_text_format_succeeds(tmp_path: Path) -> None:
    """Default text mode prints a human-readable summary."""
    out_dir = tmp_path / "case02"

    runner = CliRunner()
    result = runner.invoke(init_case_cmd, [str(out_dir)])
    assert result.exit_code == 0, result.output
    assert "Initialised" in result.output
    assert f"suews run {out_dir}/sample_config.yml" in result.output
    assert "--output" not in result.output
    assert (out_dir / "sample_config.yml").exists()


def test_init_unshipped_template_returns_structured_error(tmp_path: Path) -> None:
    """Reserved-but-unshipped templates must return a clear envelope error."""
    out_dir = tmp_path / "case03"

    runner = CliRunner()
    result = runner.invoke(
        init_case_cmd,
        [str(out_dir), "--template", "multi-site", "--format", "json"],
    )
    assert result.exit_code != 0
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    assert envelope["errors"]
    msg = envelope["errors"][0]["message"]
    assert "not yet shipped" in msg.lower() or "reserved" in msg.lower()


def test_init_refuses_overwrite(tmp_path: Path) -> None:
    """A second init into the same directory must refuse to clobber."""
    out_dir = tmp_path / "case04"

    runner = CliRunner()
    result_first = runner.invoke(
        init_case_cmd,
        [str(out_dir), "--template", "simple-urban", "--format", "json"],
    )
    assert result_first.exit_code == 0, result_first.output

    result_second = runner.invoke(
        init_case_cmd,
        [str(out_dir), "--template", "simple-urban", "--format", "json"],
    )
    assert result_second.exit_code != 0
    envelope = json.loads(result_second.stdout)
    assert envelope["status"] == "error"


def test_init_companion_forcing_copied(tmp_path: Path) -> None:
    """Bundled forcing file is copied so the case runs out of the box."""
    out_dir = tmp_path / "case05"

    runner = CliRunner()
    result = runner.invoke(init_case_cmd, [str(out_dir)])
    assert result.exit_code == 0, result.output
    assert (out_dir / "Kc_2012_data_60.txt").exists()


def test_init_output_validates_via_dispatcher(tmp_path: Path) -> None:
    """Acceptance: ``suews validate`` accepts the scaffolded YAML.

    Drives the validate subcommand the same way users will -- through the
    unified dispatcher group -- so the chain mirrors the spec in gh#1362.
    """
    out_dir = tmp_path / "case06"
    runner = CliRunner()
    result_init = runner.invoke(init_case_cmd, [str(out_dir), "--format", "json"])
    assert result_init.exit_code == 0, result_init.output

    path_yaml = out_dir / "sample_config.yml"
    assert path_yaml.exists()

    # Use dry-run pipeline C: read-only schema validation, no side files.
    result_validate = CliRunner().invoke(
        dispatcher,
        ["validate", "--dry-run", str(path_yaml)],
    )
    assert result_validate.exit_code == 0, (
        "suews validate (dry-run pipeline C) failed on scaffolded config:\n"
        f"{result_validate.output}"
    )


def test_init_run_output_path_resolves_under_case_dir(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Scaffolded configs save relative outputs beside the generated YAML."""
    out_dir = tmp_path / "case07"
    runner = CliRunner()
    result_init = runner.invoke(init_case_cmd, [str(out_dir)])
    assert result_init.exit_code == 0, result_init.output

    captured: dict[str, str] = {}

    def fake_save_supy(**kwargs):
        captured["path_dir_save"] = kwargs["path_dir_save"]
        return []

    monkeypatch.setattr(suews_sim, "_save_supy", fake_save_supy)

    sim = SUEWSSimulation()
    sim.update_config(out_dir / "sample_config.yml", auto_load_forcing=False)
    sim._run_completed = True
    sim._df_output = object()
    sim._df_state_final = object()

    expected_output_dir = (out_dir / "Output").resolve()
    saved_paths = sim.save()
    assert Path(captured["path_dir_save"]) == expected_output_dir
    assert saved_paths == [expected_output_dir / "provenance.json"]
    assert saved_paths[0].is_file()


@pytest.mark.parametrize("chosen", [None, "results"])
def test_packaged_sample_saves_into_the_working_folder(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, chosen: str | None
) -> None:
    """The packaged sample's relative output never lands in the package (gh#3057)."""
    captured: dict[str, str] = {}

    def fake_save_supy(**kwargs):
        captured["path_dir_save"] = kwargs["path_dir_save"]
        return []

    monkeypatch.setattr(suews_sim, "_save_supy", fake_save_supy)
    monkeypatch.chdir(tmp_path)

    with as_file(files("supy") / "sample_data" / "sample_config.yml") as sample:
        sim = SUEWSSimulation()
        sim.update_config(sample, auto_load_forcing=False)
        if chosen is not None:
            sim.config.model.control.output.dir = chosen
        sim._run_completed = True
        sim._df_output = object()
        sim._df_state_final = object()
        packaged = sample.parent / (chosen or "Output")
        existed = packaged.exists()

        saved_paths = sim.save()

        assert packaged.exists() == existed

    expected = (tmp_path / (chosen or "Output")).resolve()
    assert Path(captured["path_dir_save"]) == expected
    assert saved_paths == [expected / "provenance.json"]
    assert saved_paths[0].is_file()
