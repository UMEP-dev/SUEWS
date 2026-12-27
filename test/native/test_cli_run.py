"""Tests for the ``suews run`` CLI command.

Tests YAML and namelist format support, auto-detection,
backward compatibility, and deprecation warnings.

Uses Click's CliRunner for in-process testing to avoid subprocess overhead.
This is especially important for editable installs where each subprocess
triggers a ninja rebuild check (10-20+ seconds).
"""

import os
from pathlib import Path
import shlex
import shutil

from conftest import run_cli_command
import pandas as pd
import pytest
import yaml

from supy.cmd.SUEWS import SUEWS

pytestmark = [pytest.mark.native, pytest.mark.contract("C-API", "C-ERROR")]


@pytest.fixture(autouse=True)
def isolated_working_directory(tmp_path, monkeypatch):
    """Keep default-file searches and simulation outputs local to each test."""
    monkeypatch.chdir(tmp_path)


class TestCLIRun:
    """Test ``suews run`` CLI command functionality."""

    @pytest.fixture
    def test_data_dir(self):
        """Get the path to test data fixtures."""
        return Path(__file__).parent.parent / "fixtures"

    @pytest.fixture
    def benchmark_dir(self, test_data_dir):
        """Get the path to benchmark1 fixtures."""
        return test_data_dir / "benchmark1"

    @pytest.fixture
    def sample_yaml(self, benchmark_dir, tmp_path):
        """Copy the committed short case with its relative forcing dependency."""
        yaml_file = tmp_path / "benchmark1_short.yml"
        shutil.copyfile(benchmark_dir / yaml_file.name, yaml_file)
        forcing_dir = tmp_path / "forcing"
        forcing_dir.mkdir()
        forcing_name = "Kc1_2011_data_5_short.txt"
        shutil.copyfile(benchmark_dir / "forcing" / forcing_name, forcing_dir / forcing_name)
        return yaml_file

    @pytest.fixture
    def sample_nml(self, test_data_dir):
        """Path to sample namelist configuration."""
        nml_file = test_data_dir / "data_test/AVL_1_LDN1/RunControl.nml"
        if not nml_file.exists():
            pytest.skip(f"Sample namelist not found: {nml_file}")
        return nml_file

    def run_suews_run(self, cli_runner, *args, check=True):
        """Run suews-run command in-process using shared CLI utilities.

        Parameters
        ----------
        cli_runner : CliRunner
            Click test runner (from conftest fixture)
        *args : str
            Command-line arguments
        check : bool, optional
            Whether to raise on non-zero exit code

        Returns
        -------
        CliResultAdapter
            Result with returncode, stdout, stderr (subprocess-compatible)
        """
        return run_cli_command(cli_runner, SUEWS, args, check=check)

    # ========== HELP AND VERSION TESTS ==========

    def test_cli_help(self, cli_runner):
        """Test that the CLI help works."""
        result = self.run_suews_run(cli_runner, "--help", check=False)
        assert result.returncode == 0
        assert "YAML" in result.stdout
        assert "config.yml" in result.stdout
        assert "DEPRECATED" in result.stdout or "deprecated" in result.stdout.lower()

    # ========== YAML FORMAT TESTS ==========

    def test_yaml_missing_forcing(self, cli_runner, tmp_path):
        """Test error handling when YAML config lacks forcing data."""
        # Create minimal YAML without forcing_file
        minimal_yaml = tmp_path / "minimal.yml"
        minimal_yaml.write_text(
            """
model:
  control:
    tstep: 3600
sites:
  - name: TestSite
    gridiv: 1
    properties:
      lat: 51.5
      lng: -0.1
      alt: 40.0
      timezone: 0
      surfacearea: 100.0
      z: 49.0
      z0m_in: 1.9
      zdm_in: 14.2
      pipecapacity: 100.0
      runofftowater: 0.1
""",
            encoding="utf-8",
        )

        result = self.run_suews_run(cli_runner, str(minimal_yaml), check=False)
        assert result.returncode != 0
        # Error may be in stdout (click echo) or stderr
        assert "No forcing data" in result.stderr or "No forcing data" in result.stdout

    def test_yaml_unloadable_forcing_ends_with_the_reason(
        self, cli_runner, sample_yaml, tmp_path
    ):
        """A forcing file with a gap is named as the cause, not a missing setting."""
        path_forcing = next((tmp_path / "forcing").iterdir())
        lines = path_forcing.read_text(encoding="utf-8").splitlines(keepends=True)
        path_forcing.write_text("".join(lines[:10] + lines[12:]), encoding="utf-8")

        with pytest.warns(UserWarning, match="Could not load forcing"):
            result = self.run_suews_run(cli_runner, str(sample_yaml), check=False)

        assert result.returncode == 1
        last_line = result.stderr.strip().splitlines()[-1]
        assert last_line.startswith("Error: Could not load forcing from config:")
        assert "gaps/duplicates" in last_line
        assert "No forcing data found" not in result.stderr

    # ========== NAMELIST FORMAT TESTS ==========

    def test_namelist_with_p_option(self, cli_runner, sample_nml):
        """Test running with namelist using -p option (deprecated)."""
        result = self.run_suews_run(cli_runner, "-p", str(sample_nml), check=False)

        # Should show both deprecation warnings (for -p option and namelist format)
        combined = (result.stderr + result.stdout).lower()
        assert "deprecat" in combined
        # Should show SUEWS version banner
        assert "SUEWS version" in result.stdout

    def test_namelist_positional_argument(self, cli_runner, sample_nml):
        """Test running with namelist as positional argument."""
        result = self.run_suews_run(cli_runner, str(sample_nml), check=False)

        # Should show namelist deprecation warning (may be in stdout with CliRunner)
        combined = result.stderr + result.stdout
        assert "DEPRECATION WARNING" in combined
        assert "suews convert -i" in combined
        # Should show SUEWS version banner
        assert "SUEWS version" in result.stdout

    def test_namelist_auto_detection(self, cli_runner, sample_nml):
        """Test that .nml extension is auto-detected as namelist format."""
        result = self.run_suews_run(cli_runner, str(sample_nml), check=False)
        # Should show deprecation warning for namelist format
        combined = result.stderr + result.stdout
        assert "DEPRECATION WARNING" in combined
        assert "Namelist format is deprecated" in combined

    # Exercises the legacy DFState adapter, which deprecates itself on use.
    @pytest.mark.filterwarnings("default::DeprecationWarning:supy")
    def test_namelist_frame_adapter_preserves_unvalidated_forcing(
        self, sample_data_loaded
    ):
        """The legacy CLI must not impose the OOP forcing-validation contract."""
        from supy.cmd.SUEWS import _run_namelist_frames

        df_state, df_forcing = sample_data_loaded
        df_forcing_legacy = df_forcing.iloc[:2].copy()
        df_forcing_legacy.loc[:, "rain"] = -999.0

        df_output, df_state_final = _run_namelist_frames(
            df_forcing_legacy,
            df_state.copy(),
        )

        assert len(df_output) == len(df_forcing_legacy)
        assert not df_state_final.empty

    # ========== DEFAULT FILE SEARCH TESTS ==========

    def test_default_yaml_search(self, cli_runner, sample_yaml):
        """A default config must be discovered and complete its simulation."""
        sample_yaml.rename(sample_yaml.with_name("config.yml"))

        result = self.run_suews_run(cli_runner)

        assert "Using default configuration: config.yml" in result.stdout
        assert "successfully done" in result.stdout

    def test_no_default_file_error(self, cli_runner):
        """Test error when no default config file exists."""
        result = self.run_suews_run(cli_runner, check=False)
        assert result.returncode != 0
        assert "No configuration file found" in result.stderr
        assert "config.yml" in result.stderr
        assert "No configuration file found" not in result.stdout

    # ========== ERROR HANDLING TESTS ==========

    def test_invalid_file_path(self, cli_runner):
        """Test that CLI handles non-existent file gracefully."""
        # Click's exists=True validator catches this before our code
        result = self.run_suews_run(cli_runner, "/nonexistent/config.yml", check=False)
        assert result.returncode != 0

    def test_invalid_yaml_syntax(self, cli_runner, tmp_path):
        """Test error handling for malformed YAML."""
        bad_yaml = tmp_path / "bad.yml"
        bad_yaml.write_text("model:\n  control\n    invalid yaml", encoding="utf-8")

        result = self.run_suews_run(cli_runner, str(bad_yaml), check=False)
        assert result.returncode != 0

    # ========== INTEGRATION TESTS ==========

    def test_yaml_full_simulation(self, cli_runner, sample_yaml, tmp_path):
        """An explicit YAML path is detected, run successfully, and saved."""
        result = self.run_suews_run(cli_runner, str(sample_yaml))

        # Cover positional arguments and format detection in this same run.
        assert "YAML configuration" in result.stdout
        assert "DEPRECATION WARNING" not in result.stderr
        assert "successfully done" in result.stdout
        assert "The following files have been written out:" in result.stdout
        output_files = list(tmp_path.glob("*_SUEWS_output.parquet"))
        assert len(output_files) == 1
        output = pd.read_parquet(output_files[0])
        assert not output.empty
        assert output_files[0].name in result.stdout

    # ========== DEPRECATION WARNING TESTS ==========

    def test_p_option_deprecation_warning(self, cli_runner, sample_yaml):
        """Test that -p option shows deprecation warning."""
        result = self.run_suews_run(cli_runner, "-p", str(sample_yaml), check=False)

        # Should show deprecation for -p option (may be in stdout with CliRunner)
        combined = (result.stderr + result.stdout).lower()
        assert "deprecated" in combined
        assert "positional argument" in combined

    def test_namelist_pre_2025a_tables_report_conversion(self, cli_runner, tmp_path):
        """Pre-2025a tables stop with the conversion to run, not a KeyError.

        Before gh#2553 ``suews run RunControl.nml`` on 2024a tables failed with
        ``Unexpected error (KeyError): ('n_buildings', 'base', 'base')``.
        """
        # A space and shell metacharacters: the command must quote the path
        run_dir = tmp_path / "run $case & 2024a"
        shutil.copytree(
            Path(__file__).parent.parent / "fixtures/legacy_format/2024a", run_dir
        )

        result = self.run_suews_run(
            cli_runner, str(run_dir / "RunControl.nml"), check=False
        )

        combined = result.stderr + result.stdout
        assert result.returncode == 1
        assert "Unexpected error" not in combined
        assert "appears to use SUEWS 2024a tables" in combined
        assert "supports 2025a tables only" in combined
        # The loader's own error is kept, in case detection is wrong
        assert "n_buildings" in combined
        path_runcontrol = str((run_dir / "RunControl.nml").resolve())
        if os.name == "nt":
            path_quoted = f'"{path_runcontrol}"'
        else:
            path_quoted = shlex.quote(path_runcontrol)
        assert f"suews convert -i {path_quoted} -o config.yml" in combined
        if os.name != "nt":
            # The quoted path splits back into the one unchanged argument
            assert shlex.split(path_quoted) == [path_runcontrol]
        assert not (run_dir / "Output").exists()

    def test_migration_guide_in_warning(self, cli_runner, sample_nml):
        """Test that namelist deprecation includes migration guide."""
        result = self.run_suews_run(cli_runner, str(sample_nml), check=False)

        # Should show migration instructions (may be in stdout with CliRunner)
        combined = result.stderr + result.stdout
        assert "suews convert -i" in combined
        assert "config.yml" in combined


def test_yaml_run_reports_only_the_simulated_period(
    cli_runner, short_sample_yaml_path, tmp_path
):
    """A single day of model steps uses only part of the January forcing."""
    config = yaml.safe_load(short_sample_yaml_path.read_text(encoding="utf-8"))
    control = config["model"]["control"]
    control.update(start_time="2012-01-02 00:05:00", end_time="2012-01-03 00:00:00")
    forcing = control["forcing"]["file"]
    forcing["value"] = str(short_sample_yaml_path.parent / forcing["value"])
    path = tmp_path / "one_day.yml"
    path.write_text(yaml.safe_dump(config, sort_keys=False), encoding="utf-8")

    result = run_cli_command(cli_runner, SUEWS, [str(path)], check=True)

    assert "Forcing period:\n2012-01-01 00:05:00 - 2012-02-01 00:00:00" in result.stdout
    assert result.stdout.count("Simulation period:") == 1
    assert (
        "Simulation period:\n2012-01-02 00:05:00 - 2012-01-03 00:00:00" in result.stdout
    )


@pytest.mark.parametrize(
    ("run_ver", "neighbour_ver", "drop_table", "expected_error"),
    [
        pytest.param("2025a", "2024a", None, None, id="current-beside-old"),
        pytest.param(
            "2025a",
            "2024a",
            "SUEWS_AnthropogenicEmission.txt",
            FileNotFoundError,
            id="broken-current-beside-old",
        ),
        pytest.param("2024a", "2025a", None, KeyError, id="old-beside-current"),
    ],
)
def test_namelist_under_another_name_is_not_judged_by_neighbour(
    tmp_path, run_ver, neighbour_ver, drop_table, expected_error
):
    """A namelist not named RunControl.nml is not judged by a neighbour.

    Release detection reads ``RunControl.nml``; a differently named namelist
    beside one that points at other tables must keep its own result: it loads
    if its tables load, and a load failure keeps the loader's own error
    rather than being explained by the neighbour's release (gh#2553).
    """
    from supy._supy_module import _load_namelist_state

    fixture_root = Path(__file__).parent.parent / "fixtures/legacy_format"
    site_dir = tmp_path / "site"
    site_dir.mkdir()
    for ver in (run_ver, neighbour_ver):
        shutil.copytree(fixture_root / ver / "Input", site_dir / f"Input_{ver}")
    for name, ver in (("site.nml", run_ver), ("RunControl.nml", neighbour_ver)):
        text = (fixture_root / ver / "RunControl.nml").read_text(encoding="utf-8")
        (site_dir / name).write_text(
            text.replace('"./Input/"', f'"./Input_{ver}/"'), encoding="utf-8"
        )
    if drop_table:
        (site_dir / f"Input_{run_ver}" / drop_table).unlink()

    if expected_error is None:
        df_state = _load_namelist_state(site_dir / "site.nml")
        assert ("n_buildings", "0") in df_state.columns
    else:
        # The loader's own error type, not the release explanation
        with pytest.raises(expected_error):
            _load_namelist_state(site_dir / "site.nml")


def test_namelist_commented_current_tables_still_load(tmp_path):
    """2025a tables that load are never refused on a detected release.

    Detection misreads a SiteSelect table with a ``!`` line above its header
    as an older release; the loader skips the line and reads the tables. The
    release is consulted only after a load fails (gh#2553).
    """
    from supy._supy_module import _load_namelist_state
    from supy.util.converter.table import detect_table_version

    fixture = Path(__file__).parent.parent / "fixtures/legacy_format/2025a"
    run_dir = tmp_path / "run"
    shutil.copytree(fixture, run_dir)
    path_siteselect = run_dir / "Input" / "SUEWS_SiteSelect.txt"
    lines = path_siteselect.read_text(encoding="utf-8").splitlines(keepends=True)
    lines.insert(1, "! site notes kept with the table\n")
    path_siteselect.write_text("".join(lines), encoding="utf-8")
    # The case is meaningful only while detection misreads these tables
    assert detect_table_version(run_dir) not in {None, "2025a"}

    df_state = _load_namelist_state(run_dir / "RunControl.nml")

    assert ("n_buildings", "0") in df_state.columns
