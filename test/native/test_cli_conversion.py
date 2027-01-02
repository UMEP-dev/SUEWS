"""Streamlined SUEWS CLI conversion tests.

Focuses on end-to-end testing that verifies converted configs can actually run,
reducing redundancy by replacing multiple low-level tests with comprehensive
simulation tests.

Uses Click's CliRunner for in-process testing to avoid subprocess overhead.
This is especially important for editable installs where each subprocess
triggers a ninja rebuild check (10-20+ seconds).
"""

import json
import tempfile
from pathlib import Path

import pytest
import yaml

pytestmark = [pytest.mark.native, pytest.mark.contract("C-MIGRATE")]

# Import shared CLI testing utilities from conftest
from conftest import run_cli_command


def _paired_forcing(input_file: Path, folder: Path) -> list[str]:
    """Return the options that convert the forcing with the tables.

    These fixtures set ``WaterUseMethod=1``, whose ``Wuh`` was in m3, so they
    convert only together with their forcing.
    """
    return [
        "--forcing", str(input_file.parent / "Input" / "test_2017_data_15.txt"),
        "--forcing-output", str(folder / "forcing.txt"),
        "--manifest", str(folder / "manifest.json"),
    ]


def _force_modelled_water_use(yaml_path: Path) -> None:
    """Override ``model.physics.water_use`` to MODELLED (0) in-place.

    The bundled ``Kc1_2011_data_5_tiny.txt`` forcing fixture stores
    ``wuh`` as the SUEWS missing-data sentinel (-999). The gh#1372
    forcing/physics validator rejects ``water_use=1`` (OBSERVED)
    against an all-sentinel ``wuh`` column. These end-to-end tests
    exercise the converter's roofs/walls plumbing, not water-use
    semantics, so we opt out by forcing the MODELLED branch on the
    converted YAML before loading.
    """
    payload = yaml.safe_load(yaml_path.read_text(encoding="utf-8"))
    physics = payload.get("model", {}).get("physics", {})
    water_use = physics.get("water_use")
    if isinstance(water_use, dict):
        water_use["value"] = "modelled"
    else:
        physics["water_use"] = "modelled"
    yaml_path.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")

# Import for simulation testing and CLI
try:
    from supy import SUEWSSimulation
    from supy.util.converter import detect_table_version
    from supy.cmd.table_converter import convert_table_cmd

    SUPY_AVAILABLE = True
except ImportError:
    SUPY_AVAILABLE = False
    convert_table_cmd = None


class TestCLIConversion:
    """Streamlined CLI conversion tests - end-to-end focus."""

    @pytest.fixture
    def test_data_dir(self):
        """Get the path to test data fixtures."""
        return Path(__file__).parent.parent / "fixtures/data_test"

    @pytest.fixture
    def legacy_format_dir(self):
        """Get the path to legacy format fixtures."""
        return Path(__file__).parent.parent / "fixtures/legacy_format"

    def run_suews_convert(self, cli_runner, *args):
        """Run suews-convert command in-process using shared CLI utilities.

        Parameters
        ----------
        cli_runner : CliRunner
            Click test runner (from conftest fixture)
        *args : str
            Command-line arguments

        Returns
        -------
        CliResultAdapter
            Result with returncode, stdout, stderr (subprocess-compatible)
        """
        if convert_table_cmd is None:
            pytest.skip("supy.cmd.table_converter not available")
        return run_cli_command(cli_runner, convert_table_cmd, args, check=False)

    # ========== BASIC CLI INTERFACE TESTS ==========

    def test_cli_help(self, cli_runner):
        """Test that the CLI help works."""
        result = self.run_suews_convert(cli_runner, "--help")
        assert result.returncode == 0
        assert "Convert SUEWS tables" in result.stdout or "Usage:" in result.stdout

    def test_invalid_input_via_cli(self, cli_runner):
        """Test that CLI handles invalid input gracefully."""
        with tempfile.TemporaryDirectory() as tmpdir:
            result = self.run_suews_convert(
                cli_runner,
                "-i",
                "/nonexistent/file.nml",
                "-o",
                str(Path(tmpdir) / "output.yml"),
            )
            assert result.returncode != 0
            combined = result.stdout + result.stderr
            assert (
                "Error" in combined
                or "not found" in combined.lower()
                or "does not exist" in combined.lower()
            )

    # ========== END-TO-END SIMULATION TESTS ==========
    # These replace redundant conversion/validation tests

    @pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
    @pytest.mark.skipif(
        not (Path(__file__).parent.parent / "fixtures/data_test/AVL_1_LDN1").exists(),
        reason="Single-layer test data not available",
    )
    def test_single_layer_end_to_end(self, cli_runner, test_data_dir):
        """End-to-end test: nlayer=1 conversion → load → simulate.

        Replaces:
        - test_single_layer_conversion_via_cli (conversion check)
        - test_single_layer_yaml_validation (validation check)

        By actually running a simulation, we verify:
        - CLI conversion works
        - YAML structure is valid
        - Roofs/walls arrays populated correctly
        - Config can be loaded
        - Simulation executes successfully

        Tests fix for issues #707, #708.
        """
        input_file = test_data_dir / "AVL_1_LDN1/RunControl.nml"
        forcing_file = (
            test_data_dir.parent / "benchmark1/forcing/Kc1_2011_data_5_tiny.txt"
        )

        with tempfile.TemporaryDirectory() as tmpdir:
            output_file = Path(tmpdir) / "single_layer.yml"

            # Convert NML → YAML (in-process)
            result = self.run_suews_convert(
                cli_runner, "-i", str(input_file), "-o", str(output_file),
                *_paired_forcing(input_file, Path(tmpdir)),
            )
            assert result.returncode == 0, f"Conversion failed: {result.stderr}"
            assert output_file.exists()

            _force_modelled_water_use(output_file)

            # Load and validate
            sim = SUEWSSimulation(str(output_file))
            nlayer = sim.config.sites[0].properties.vertical_layers.nlayer.value
            assert nlayer == 1

            # gh#2001: AVL_1_LDN1 has no vegetation, so the converter starts
            # the senescence degree days at 0 instead of the NaN of a 0/0
            # weighted mean (which reached the YAML as null).
            init = sim.config.sites[0].initial_states
            for surf in ("evetr", "dectr", "grass"):
                sdd = getattr(init, surf).sdd_id
                assert getattr(sdd, "value", sdd) == 0.0

            # Verify roofs/walls (core bug fix)
            roofs = sim.config.sites[0].initial_states.roofs
            walls = sim.config.sites[0].initial_states.walls
            assert len(roofs) == 1, "Bug #707: Empty roofs array!"
            assert len(walls) == 1, "Bug #707: Empty walls array!"

            # Run simulation - the ultimate test
            sim.update_forcing(str(forcing_file))
            results = sim.run()

            assert results is not None
            assert len(results) > 0
            output_vars = results.columns.get_level_values("var")
            assert "QH" in output_vars
            assert "QE" in output_vars

    @pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
    @pytest.mark.skipif(
        not (Path(__file__).parent.parent / "fixtures/data_test/AVL_6_310").exists(),
        reason="Multi-layer test data not available",
    )
    def test_multi_layer_end_to_end(self, cli_runner, test_data_dir):
        """End-to-end test: nlayer=7 conversion → load → simulate.

        Replaces:
        - test_multi_layer_conversion_via_cli (conversion check)
        - test_multi_layer_yaml_validation (validation check)
        - test_version_detection_via_cli (auto-detection covered)

        By actually running a simulation, we verify:
        - CLI conversion works
        - Version auto-detection works
        - YAML structure is valid
        - Roofs/walls arrays match nlayer count
        - Config can be loaded
        - Simulation executes successfully

        Tests fix for issues #706, #708.
        """
        input_file = test_data_dir / "AVL_6_310/RunControl.nml"
        forcing_file = (
            test_data_dir.parent / "benchmark1/forcing/Kc1_2011_data_5_tiny.txt"
        )

        with tempfile.TemporaryDirectory() as tmpdir:
            output_file = Path(tmpdir) / "multi_layer.yml"

            # Convert NML → YAML (in-process, auto-detects version)
            result = self.run_suews_convert(
                cli_runner, "-i", str(input_file), "-o", str(output_file),
                *_paired_forcing(input_file, Path(tmpdir)),
            )
            assert result.returncode == 0, f"Conversion failed: {result.stderr}"
            assert output_file.exists()

            _force_modelled_water_use(output_file)

            # Load and validate
            sim = SUEWSSimulation(str(output_file))
            nlayer = sim.config.sites[0].properties.vertical_layers.nlayer.value
            assert nlayer > 1

            # Verify roofs/walls match nlayer (core bug fix)
            roofs = sim.config.sites[0].initial_states.roofs
            walls = sim.config.sites[0].initial_states.walls
            assert len(roofs) == nlayer, (
                f"Bug #708: Expected {nlayer} roofs, got {len(roofs)}"
            )
            assert len(walls) == nlayer, (
                f"Bug #708: Expected {nlayer} walls, got {len(walls)}"
            )

            # Run simulation - the ultimate test
            sim.update_forcing(str(forcing_file))
            results = sim.run()

            assert results is not None
            assert len(results) > 0
            output_vars = results.columns.get_level_values("var")
            assert "QH" in output_vars
            assert "QE" in output_vars

    # ========== LEGACY FORMAT MIGRATION TESTS ==========

    @pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
    @pytest.mark.parametrize("version", ["2020a", "2019a", "2018a"])
    def test_legacy_version_auto_detection(
        self, cli_runner, version, legacy_format_dir
    ):
        """Test auto-detection of legacy table versions."""
        test_dir = legacy_format_dir / version
        if not test_dir.exists():
            pytest.skip(f"Test data for {version} not available")

        with tempfile.TemporaryDirectory() as tmpdir:
            output_file = Path(tmpdir) / f"{version}_detected.yml"

            # Find RunControl.nml
            nml_files = list(test_dir.glob("**/RunControl.nml"))
            if not nml_files:
                pytest.skip(f"No RunControl.nml found for {version}")

            result = self.run_suews_convert(
                cli_runner, "-i", str(nml_files[0]), "-o", str(output_file)
            )
            assert result.returncode == 0

    @pytest.mark.parametrize("output_format", ["text", "json"])
    def test_legacy_porosity_bounds_convert_to_loadable_yaml(
        self, cli_runner, legacy_format_dir, tmp_path, output_format
    ):
        """Legacy PorosityMin 0 / PorosityMax 1 convert to a YAML that loads.

        The 2019a fixture, like the 2018a-2021a table sets, carries the
        deciduous porosity bounds 0 and 1, outside the [0.1, 0.9] range the
        data model accepts. ``suews convert`` must write the nearest bounds,
        report each change (on stderr in text mode, as envelope warnings with
        status ``warning`` in JSON mode) and produce a configuration that
        loads (gh#2627).
        """
        from supy.data_model.core import SUEWSConfig

        output_file = tmp_path / "2019a.yml"
        result = self.run_suews_convert(
            cli_runner,
            "-i",
            str(legacy_format_dir / "2019a" / "RunControl.nml"),
            "-o",
            str(output_file),
            "--format",
            output_format,
        )
        assert result.returncode == 0, result.stderr
        if output_format == "json":
            envelope = json.loads(result.stdout)
            assert envelope["status"] == "warning"
            reported = " ".join(envelope["warnings"])
        else:
            reported = result.stderr
        assert "porosity_min_deciduous 0.0" in reported
        assert "porosity_max_deciduous 1.0" in reported

        config = SUEWSConfig.from_yaml(str(output_file))
        dectr = config.sites[0].properties.land_cover.dectr
        assert dectr.porosity_min_deciduous.value == pytest.approx(0.1)
        assert dectr.porosity_max_deciduous.value == pytest.approx(0.9)


# ========== PUBLIC API: TABLE RELEASE DETECTION (gh#2553) ==========

_LEGACY_FORMAT_DIR = Path(__file__).parent.parent / "fixtures/legacy_format"


def _copy_current_tables_with_comment(dest: Path) -> Path:
    """Copy the 2025a tables with a comment line above the SiteSelect header.

    The loader skips ``!`` lines, so the copy still loads; release detection
    reads the second line of ``SUEWS_SiteSelect.txt`` as the header and so
    misreads it as an older release. Returns the copy's ``RunControl.nml``.
    """
    import shutil

    shutil.copytree(_LEGACY_FORMAT_DIR / "2025a", dest)
    path_siteselect = dest / "Input" / "SUEWS_SiteSelect.txt"
    lines = path_siteselect.read_text(encoding="utf-8").splitlines(keepends=True)
    lines.insert(1, "! site notes kept with the table\n")
    path_siteselect.write_text("".join(lines), encoding="utf-8")
    return dest / "RunControl.nml"


def _site_without_paths(path_yaml: Path) -> dict:
    """Return the first site of a converted YAML, for content comparison."""
    payload = yaml.safe_load(path_yaml.read_text(encoding="utf-8"))
    return payload["sites"][0]


@pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
def test_convert_to_yaml_detects_legacy_release_without_from_ver(tmp_path):
    """``convert_to_yaml`` without ``from_ver`` converts 2024a tables.

    Before gh#2553 the tables were read as 2025a and loading failed with
    ``Failed to load SUEWS tables: ('n_buildings', 'base', 'base')``. The
    detected release must give the same site as naming it explicitly.
    """
    from supy.util.converter import convert_to_yaml

    path_runcontrol = _LEGACY_FORMAT_DIR / "2024a" / "RunControl.nml"
    path_detected = tmp_path / "detected" / "config.yml"
    path_named = tmp_path / "named" / "config.yml"
    path_detected.parent.mkdir()
    path_named.parent.mkdir()

    convert_to_yaml(str(path_runcontrol), str(path_detected))
    convert_to_yaml(str(path_runcontrol), str(path_named), from_ver="2024a")

    assert _site_without_paths(path_detected) == _site_without_paths(path_named)


@pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
def test_convert_to_yaml_undetected_release_names_from_ver(tmp_path, monkeypatch):
    """A load failure on undetected tables tells the caller to pass ``from_ver``."""
    import click

    from supy.util.converter import convert_to_yaml, yaml as yaml_converter

    # raising=False: master has no detect_table_version in this module, and
    # the test must still reach the message check there and fail on it
    monkeypatch.setattr(
        yaml_converter, "detect_table_version", lambda _: None, raising=False
    )

    with pytest.raises(click.ClickException) as excinfo:
        convert_to_yaml(
            str(_LEGACY_FORMAT_DIR / "2024a" / "RunControl.nml"),
            str(tmp_path / "config.yml"),
        )

    message = excinfo.value.message
    assert "n_buildings" in message
    assert "from_ver" in message
    assert "2024a" in message  # listed among the supported releases


@pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
def test_convert_to_yaml_load_failure_after_detection_names_both_releases(
    tmp_path, monkeypatch
):
    """After a detected conversion, a load failure names source and target."""
    import click

    from supy.util.converter import convert_to_yaml, yaml as yaml_converter

    def _fail(_path):
        raise KeyError("probe")

    monkeypatch.setattr(yaml_converter, "load_InitialCond_grid_df", _fail)

    with pytest.raises(click.ClickException) as excinfo:
        convert_to_yaml(
            str(_LEGACY_FORMAT_DIR / "2024a" / "RunControl.nml"),
            str(tmp_path / "config.yml"),
        )

    message = excinfo.value.message
    assert "detected as release 2024a and converted to 2025a" in message


@pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
def test_convert_to_yaml_commented_current_tables_load_directly(
    tmp_path, monkeypatch
):
    """2025a tables that load are converted as they are, whatever detection says.

    Detection misreads a SiteSelect table with a ``!`` line above its header
    as an older release. Converting from that release would rewrite tables
    the loader already reads, so detection is consulted only after a direct
    load fails (gh#2553).
    """
    from supy.util.converter import convert_to_yaml, yaml as yaml_converter
    from supy.util.converter.table import detect_table_version

    def _no_table_conversion(*args, **kwargs):
        raise AssertionError("tables that load as 2025a were converted")

    monkeypatch.setattr(yaml_converter, "convert_table", _no_table_conversion)

    path_runcontrol = _copy_current_tables_with_comment(tmp_path / "tables")
    # The case is meaningful only while detection misreads these tables
    assert detect_table_version(path_runcontrol.parent) not in {None, "2025a"}
    path_yaml = tmp_path / "config.yml"

    convert_to_yaml(str(path_runcontrol), str(path_yaml))

    assert path_yaml.is_file()


# ========== CLI: DF_STATE FROM A RUN (gh#2554) ==========


@pytest.fixture(scope="module")
def sample_state_init():
    """The bundled sample's initial state, built once for this module."""
    if not SUPY_AVAILABLE:
        pytest.skip("SuPy not available")
    return SUEWSSimulation.from_sample_data().state_init


def _write_df_state(path_csv: Path, state_init, *, run_final: bool = True) -> None:
    """Write ``state_init`` (the bundled sample state) as a df_state CSV.

    With ``run_final`` the frame is shaped like a run's final state: the
    initial state plus the ``("version", "0")`` column the run adds, which
    is why the converter treats it as an older format and passes it through
    ``convert_df_state_format``. Without it the frame is in the current
    format and is converted directly.
    """
    df_state = state_init.copy()
    if run_final:
        df_state["version", "0"] = "0.0.0"
    df_state.to_csv(path_csv)


@pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
def test_cli_converts_run_final_df_state_without_warning(
    cli_runner, tmp_path, caplog, sample_state_init
):
    """A valid df_state converts with exit 0 and nothing on stderr.

    Before gh#2554 this printed ``[WARNING] Validation warning: 'Level var
    not found'``; restoring the level names alone would have let the legacy
    ``check_state`` log its stale rule-file findings as errors instead.
    """
    import logging

    from supy.data_model.core import SUEWSConfig

    path_csv = tmp_path / "df_state.csv"
    path_yaml = tmp_path / "config.yml"
    _write_df_state(path_csv, sample_state_init)
    caplog.clear()

    with caplog.at_level(logging.WARNING):
        result = run_cli_command(
            cli_runner,
            convert_table_cmd,
            ["-i", str(path_csv), "-o", str(path_yaml)],
            check=False,
        )

    assert result.returncode == 0, result.stderr
    assert "Detected format: old" in result.stdout
    assert result.stderr == ""
    assert "Validation" not in result.stdout
    list_logged = [
        r.getMessage() for r in caplog.records if r.levelno >= logging.WARNING
    ]
    assert list_logged == []
    SUEWSConfig.from_yaml(str(path_yaml))


@pytest.mark.skipif(not SUPY_AVAILABLE, reason="SuPy not available")
@pytest.mark.parametrize(
    ("run_final", "detected"),
    [
        pytest.param(True, "old", id="run-final-old-format"),
        pytest.param(False, "current", id="current-format"),
    ],
)
def test_cli_invalid_df_state_fails_with_reason(
    cli_runner, tmp_path, run_final, detected, sample_state_init
):
    """A df_state the data model refuses still stops with the reason.

    Covers both formats ``detect_df_state_version`` returns; it never
    returns ``unknown``, so that branch of ``convert_to_yaml`` is not
    exercised here.
    """
    import pandas as pd

    path_csv = tmp_path / "df_state.csv"
    path_yaml = tmp_path / "config.yml"
    _write_df_state(path_csv, sample_state_init, run_final=run_final)
    df_state = pd.read_csv(path_csv, header=[0, 1], index_col=0)
    df_state["netradiationmethod", "0"] = 999
    df_state.to_csv(path_csv)

    result = run_cli_command(
        cli_runner,
        convert_table_cmd,
        ["-i", str(path_csv), "-o", str(path_yaml)],
        check=False,
    )

    assert f"Detected format: {detected}" in result.stdout
    assert result.returncode == 1
    assert "Conversion failed" in result.stderr
    assert "999" in result.stderr
    assert not path_yaml.exists()
