"""Regression tests for ``suews run`` CLI error handling and traceback suppression.

Verifies that expected configuration, validation, YAML syntax, and missing-file
errors exit non-zero with crisp field-attributed diagnostics on stderr and zero
Python tracebacks by default, while ``SUEWS_DEBUG=1`` opts into full tracebacks
for debugging (gh#2348).
"""

from __future__ import annotations

from importlib.resources import files
from pathlib import Path
import sys

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli, main
from supy.suews_sim import SUEWSSimulation

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API", "C-ERROR")]


def _stderr_or_output(result) -> str:
    """Return captured stderr when Click separates streams, else combined output."""
    try:
        return result.stderr
    except ValueError:  # Click < 8.2 without mix_stderr=False
        return result.output


def _load_sample_config_dict() -> dict:
    """Load a fresh copy of the packaged ``sample_config.yml`` mapping."""
    sample = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _write_active_null_config(
    tmp_path: Path, case: str, null_value: object
) -> tuple[Path, tuple[str, ...]]:
    """Write a sample YAML config with an active-scheme null fault injected."""
    data = _load_sample_config_dict()
    site_props = data["sites"][0]["properties"]
    if case == "active_lumps_raincover_null":
        site_props["lumps"]["raincover"] = null_value
        expected_tokens = ("lumps", "raincover")
    elif case == "active_ohm_summer_wet_a1_null":
        site_props["land_cover"]["paved"]["ohm_coef"]["summer_wet"]["a1"] = null_value
        expected_tokens = ("ohm_coef", "summer_wet", "a1")
    else:  # pragma: no cover - guarded by parametrize values
        raise AssertionError(f"Unknown fault case: {case!r}")

    config_path = tmp_path / f"{case}.yml"
    config_path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return config_path, expected_tokens


def _assert_no_traceback(text: str) -> None:
    """Assert that raw Python traceback markers do not appear in CLI output."""
    assert "Traceback (most recent call last):" not in text, text
    assert "Full traceback:" not in text, text
    assert "Traceback" not in text, text


@pytest.mark.parametrize(
    "case",
    ["active_lumps_raincover_null", "active_ohm_summer_wet_a1_null"],
)
@pytest.mark.parametrize("null_value", [None, {"value": None}])
def test_run_active_scheme_null_fails_cleanly_without_traceback(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    case: str,
    null_value: object,
) -> None:
    """Active-scheme null configs fail with field attribution and zero traceback."""
    monkeypatch.delenv("SUEWS_DEBUG", raising=False)
    config_path, expected_tokens = _write_active_null_config(tmp_path, case, null_value)

    result = CliRunner().invoke(cli, ["run", str(config_path)])

    assert result.exit_code == 1, result.output
    err = _stderr_or_output(result)
    for token in expected_tokens:
        assert token in err, f"Expected field token {token!r} in stderr:\n{err}"
    _assert_no_traceback(result.output)
    _assert_no_traceback(err)


def test_run_active_scheme_null_entrypoint_emits_to_stderr_without_traceback(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """The console-script ``main()`` entry point reports validation errors cleanly on stderr."""
    monkeypatch.delenv("SUEWS_DEBUG", raising=False)
    config_path, expected_tokens = _write_active_null_config(
        tmp_path, "active_lumps_raincover_null", None
    )
    monkeypatch.setattr(sys, "argv", ["suews", "run", str(config_path)])

    with pytest.raises(SystemExit) as excinfo:
        main()

    assert excinfo.value.code == 1
    captured = capsys.readouterr()
    for token in expected_tokens:
        assert token in captured.err, captured.err
    _assert_no_traceback(captured.out)
    _assert_no_traceback(captured.err)


def test_run_invalid_yaml_syntax_fails_cleanly_without_traceback(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Malformed YAML syntax exits non-zero cleanly without a Python traceback."""
    monkeypatch.delenv("SUEWS_DEBUG", raising=False)
    bad_yaml = tmp_path / "malformed.yml"
    bad_yaml.write_text(
        "model:\n  control:\n    tstep: [unterminated\n", encoding="utf-8"
    )

    result = CliRunner().invoke(cli, ["run", str(bad_yaml)])

    assert result.exit_code == 1, result.output
    err = _stderr_or_output(result)
    assert "Error:" in err, err
    _assert_no_traceback(result.output)
    _assert_no_traceback(err)


@pytest.mark.parametrize("content", ["", "- item1\n- item2\n", "42\n"])
def test_run_non_mapping_yaml_fails_cleanly_without_traceback(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    content: str,
) -> None:
    """Empty or non-mapping YAML files fail cleanly without a raw TypeError traceback."""
    monkeypatch.delenv("SUEWS_DEBUG", raising=False)
    non_mapping = tmp_path / "non_mapping.yml"
    non_mapping.write_text(content, encoding="utf-8")

    result = CliRunner().invoke(cli, ["run", str(non_mapping)])

    assert result.exit_code == 1, result.output
    err = _stderr_or_output(result)
    assert "YAML mapping" in err, err
    _assert_no_traceback(result.output)
    _assert_no_traceback(err)


def test_run_missing_config_and_directory_fail_cleanly_without_traceback(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Missing paths, missing default configs, and directory paths emit no traceback."""
    monkeypatch.delenv("SUEWS_DEBUG", raising=False)
    runner = CliRunner()

    missing_res = runner.invoke(cli, ["run", str(tmp_path / "does_not_exist.yml")])
    assert missing_res.exit_code != 0, missing_res.output
    _assert_no_traceback(missing_res.output)
    _assert_no_traceback(_stderr_or_output(missing_res))

    monkeypatch.chdir(tmp_path)
    no_default_res = runner.invoke(cli, ["run"])
    assert no_default_res.exit_code == 1, no_default_res.output
    assert "No configuration file found" in _stderr_or_output(no_default_res)
    _assert_no_traceback(no_default_res.output)
    _assert_no_traceback(_stderr_or_output(no_default_res))

    dir_yaml = tmp_path / "as_dir.yml"
    dir_yaml.mkdir()
    dir_res = runner.invoke(cli, ["run", str(dir_yaml)])
    assert dir_res.exit_code == 1, dir_res.output
    assert "Error:" in _stderr_or_output(dir_res)
    _assert_no_traceback(dir_res.output)
    _assert_no_traceback(_stderr_or_output(dir_res))


@pytest.mark.parametrize("debug_value", ["1", "true", "YES"])
def test_run_suews_debug_enables_traceback_on_validation_error(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    debug_value: str,
) -> None:
    """Explicit ``SUEWS_DEBUG`` opt-in preserves the full diagnostic traceback."""
    monkeypatch.setenv("SUEWS_DEBUG", debug_value)
    config_path, expected_tokens = _write_active_null_config(
        tmp_path, "active_ohm_summer_wet_a1_null", None
    )

    result = CliRunner().invoke(cli, ["run", str(config_path)])

    assert result.exit_code == 1, result.output
    err = _stderr_or_output(result)
    for token in expected_tokens:
        assert token in err, err
    assert "Full traceback:" in err, err
    assert "Traceback (most recent call last):" in err, err


@pytest.mark.parametrize("debug_value", ["", "0", "false", "no"])
def test_run_suews_debug_falsy_values_keep_traceback_suppressed(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    debug_value: str,
) -> None:
    """Falsy ``SUEWS_DEBUG`` values keep raw tracebacks suppressed."""
    monkeypatch.setenv("SUEWS_DEBUG", debug_value)
    config_path, _ = _write_active_null_config(
        tmp_path, "active_lumps_raincover_null", None
    )

    result = CliRunner().invoke(cli, ["run", str(config_path)])

    assert result.exit_code == 1, result.output
    _assert_no_traceback(result.output)
    _assert_no_traceback(_stderr_or_output(result))


def test_run_unexpected_error_suppresses_traceback_by_default_and_supports_debug(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Unexpected internal errors report type, notes, and debug hint without raw traceback."""
    sample_dir = files("supy") / "sample_data"
    forcing = tmp_path / "Kc_2012_data_60.txt"
    forcing.write_bytes((sample_dir / forcing.name).read_bytes())
    config_path = tmp_path / "config.yml"
    config_path.write_bytes((sample_dir / "sample_config.yml").read_bytes())

    def fail_unexpectedly(self):
        exc = RuntimeError("internal simulation failure")
        exc.add_note("diagnostic context note")
        raise exc

    monkeypatch.setattr(SUEWSSimulation, "run", fail_unexpectedly)

    monkeypatch.delenv("SUEWS_DEBUG", raising=False)
    default_res = CliRunner().invoke(cli, ["run", str(config_path)])
    assert default_res.exit_code == 1, default_res.output
    default_err = _stderr_or_output(default_res)
    assert "Unexpected error (RuntimeError): internal simulation failure" in default_err
    assert "diagnostic context note" in default_err
    assert "SUEWS_DEBUG=1" in default_err
    _assert_no_traceback(default_res.output)
    _assert_no_traceback(default_err)

    monkeypatch.setenv("SUEWS_DEBUG", "1")
    debug_res = CliRunner().invoke(cli, ["run", str(config_path)])
    assert debug_res.exit_code == 1, debug_res.output
    debug_err = _stderr_or_output(debug_res)
    assert "Unexpected error (RuntimeError): internal simulation failure" in debug_err
    assert "diagnostic context note" in debug_err
    assert "Full traceback:" in debug_err
    assert "Traceback (most recent call last):" in debug_err


def test_run_namelist_error_suppresses_traceback_by_default(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Legacy namelist errors also suppress raw tracebacks unless ``SUEWS_DEBUG=1``."""
    dir_nml = tmp_path / "RunControl.nml"
    dir_nml.mkdir()
    runner = CliRunner()

    monkeypatch.delenv("SUEWS_DEBUG", raising=False)
    default_res = runner.invoke(cli, ["run", str(dir_nml)])
    assert default_res.exit_code == 1, default_res.output
    default_err = _stderr_or_output(default_res)
    assert "Error:" in default_err
    _assert_no_traceback(default_res.output)
    _assert_no_traceback(default_err)

    monkeypatch.setenv("SUEWS_DEBUG", "1")
    debug_res = runner.invoke(cli, ["run", str(dir_nml)])
    assert debug_res.exit_code == 1, debug_res.output
    debug_err = _stderr_or_output(debug_res)
    assert "Full traceback:" in debug_err
    assert "Traceback (most recent call last):" in debug_err
