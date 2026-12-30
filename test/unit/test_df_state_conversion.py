"""Test df_state conversion functionality."""

import pytest
import pandas as pd
import numpy as np
from pathlib import Path
import tempfile
import shutil

import yaml

import supy as sp
from supy.data_model.core import SUEWSConfig
from supy.suews_sim import SUEWSSimulation
from supy.util.converter import (
    detect_input_type,
    load_df_state_file,
    detect_df_state_version,
    convert_df_state_format,
    convert_to_yaml,
)
from supy.util.converter.df_state import validate_converted_df_state

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE")]


class TestDfStateDetection:
    """Test input type and version detection."""

    def test_detect_nml_input(self, tmp_path):
        """Test detection of RunControl.nml input."""
        nml_file = tmp_path / "RunControl.nml"
        nml_file.write_text("&runcontrol\n/\n", encoding="utf-8")

        assert detect_input_type(nml_file) == "nml"

    def test_detect_csv_input(self, tmp_path):
        """Test detection of CSV df_state input."""
        csv_file = tmp_path / "df_state.csv"
        csv_file.touch()

        assert detect_input_type(csv_file) == "df_state"

    def test_detect_pkl_input(self, tmp_path):
        """Test detection of pickle df_state input."""
        pkl_file = tmp_path / "state.pkl"
        pkl_file.touch()

        assert detect_input_type(pkl_file) == "df_state"

    def test_detect_invalid_input(self, tmp_path):
        """Test error on invalid input type."""
        txt_file = tmp_path / "invalid.txt"
        txt_file.touch()

        with pytest.raises(ValueError, match="Unknown input file type"):
            detect_input_type(txt_file)

    def test_detect_directory_input(self, tmp_path):
        """Test error on directory input."""
        with pytest.raises(ValueError, match="Input must be a file"):
            detect_input_type(tmp_path)


class TestCsvFileConversion:
    """Test conversion of actual CSV file."""

    @pytest.fixture
    def old_csv_path(self):
        """Path to the provided old format CSV."""
        # Use __file__-based path to work regardless of CWD
        return Path(__file__).parent.parent / "fixtures/legacy_format/old_df_state.csv"

    def test_load_old_csv(self, old_csv_path):
        """Test loading the provided old CSV file."""
        df = load_df_state_file(old_csv_path)

        assert isinstance(df, pd.DataFrame)
        assert isinstance(df.columns, pd.MultiIndex)
        assert len(df) == 1  # Single grid
        assert len(df.columns) == 1397  # Expected number of columns

    def test_detect_old_csv_version(self, old_csv_path):
        """Test version detection on provided CSV."""
        df = load_df_state_file(old_csv_path)
        version = detect_df_state_version(df)

        assert version == "old"

    def test_convert_old_csv(self, old_csv_path):
        """Test converting the provided old CSV."""
        df_old = load_df_state_file(old_csv_path)
        df_new = convert_df_state_format(df_old)

        # Check structure
        assert len(df_new) == len(df_old)

        # Avoid brittle total-column assertions or add here a more robust/reproducible logic to calculate len df_new columns.
        # Verify specific expected changes:
        def top_name(col):
            return (col[0] if isinstance(col, tuple) else col).lower()

        new_names = {top_name(c) for c in df_new.columns}

        # consolidated outdoor parameter present
        assert "initialoutdoortemperature" in new_names
        # consolidated indoor parameter present
        assert "initialindoortemperature" in new_names

        # old per-surface OUTDOOR parameters removed
        for removed in (
            "walloutdoorsurfacetemperature",
            "windowoutdoorsurfacetemperature",
            "roofoutdoorsurfacetemperature",
            "outdoorairstarttemperature",
        ):
            assert removed not in new_names
        # old per-surface INDOOR parameters removed
        for removed in (
            "indoorairstarttemperature",
            "externalwalldhwvesseltemperature",
            "externalwallwatertanktemperature",
            "groundfloorindoorsurfacetemperature",
            "indoormassstarttemperature",
            "roofindoorsurfacetemperature",
            "wallindoorsurfacetemperature",
            "windowindoorsurfacetemperature",
        ):
            assert removed not in new_names

        # old hot water INDOOR parameters removed
        for removed in (
            "domestichotwatertemperatureinuseinbuilding",
            "internalwalldhwvesseltemperature",
            "watertanktemperature",
            "internalwallwatertanktemperature",
        ):
            assert removed not in new_names

        # old deep soil parameter removed
        for removed in (
            "groundflooroutdoorsurfacetemperature",
            "outdoorairannualtemperature",
        ):
            assert removed not in new_names

        # Check old columns removed
        col_names = {
            col[0] if isinstance(col, tuple) else col for col in df_new.columns
        }
        assert "age_0_4" not in col_names
        assert "age_5_11" not in col_names

        # Check new columns added
        assert "buildingname" in col_names
        # building_type dropped (gh#1392): no longer a df_state column

    def test_convert_keeps_column_level_names(self, old_csv_path):
        """The converted frame keeps the ``var`` and ``ind_dim`` level names.

        Before gh#2554 the frame was rebuilt from a dict and lost them, so
        anything selecting by level name failed with ``Level var not found``.
        """
        df_new = convert_df_state_format(load_df_state_file(old_csv_path))

        assert list(df_new.columns.names) == ["var", "ind_dim"]
        assert "tstep" in df_new.columns.get_level_values("var")

    def test_out_of_range_porosity_converts_to_loadable_yaml(
        self, old_csv_path, tmp_path
    ):
        """Porosity bounds 0 and 1 in a df_state file convert to a YAML that loads.

        Mirrors the legacy-table regression for the df_state route: the
        converter writes the nearest bounds of the data model's [0.1, 0.9]
        and returns one warning per value it moved (gh#2627).
        """
        df_state = load_df_state_file(old_csv_path)
        df_state["pormin_dec", "0"] = 0.0
        df_state["pormax_dec", "0"] = 1.0
        input_csv = tmp_path / "df_state_porosity.csv"
        df_state.to_csv(input_csv)
        output_yaml = tmp_path / "config.yml"

        list_warnings = convert_to_yaml(
            input_file=str(input_csv), output_file=str(output_yaml)
        )

        assert len(list_warnings) == 2
        assert "porosity_min_deciduous 0.0" in list_warnings[0]
        assert "written as 0.1" in list_warnings[0]
        assert "porosity_max_deciduous 1.0" in list_warnings[1]
        assert "written as 0.9" in list_warnings[1]
        config = SUEWSConfig.from_yaml(str(output_yaml))
        dectr = config.sites[0].properties.land_cover.dectr
        assert dectr.porosity_min_deciduous.value == pytest.approx(0.1)
        assert dectr.porosity_max_deciduous.value == pytest.approx(0.9)

    @pytest.mark.parametrize(
        ("pormin", "pormax"),
        [
            pytest.param(-999.0, np.inf, id="sentinel-and-infinity"),
            pytest.param(np.nan, 1.5, id="nan-and-above-one"),
            pytest.param(-np.inf, 0.3, id="negative-infinity-and-in-range"),
            pytest.param(-0.2, 0.5, id="negative-and-in-range"),
        ],
    )
    def test_non_porosity_values_are_not_clamped(
        self, old_csv_path, tmp_path, pormin, pormax
    ):
        """Values that are not porosities in [0, 1] are left as given (gh#2627).

        The df_state route does not replace missing-value sentinels before
        conversion, so a -999 sentinel, NaN, an infinity or a value outside
        [0, 1] must not be turned into the physical bounds 0.1 or 0.9; it is
        left for validation to report, and no clamp warning is returned.
        """
        df_state = load_df_state_file(old_csv_path)
        df_state["pormin_dec", "0"] = pormin
        df_state["pormax_dec", "0"] = pormax
        input_csv = tmp_path / "df_state_porosity.csv"
        df_state.to_csv(input_csv)
        output_yaml = tmp_path / "config.yml"

        list_warnings = convert_to_yaml(
            input_file=str(input_csv), output_file=str(output_yaml)
        )

        dectr = yaml.safe_load(output_yaml.read_text(encoding="utf-8"))["sites"][0][
            "properties"
        ]["land_cover"]["dectr"]
        for field_name, value_in in (
            ("porosity_min_deciduous", pormin),
            ("porosity_max_deciduous", pormax),
        ):
            value_out = dectr.get(field_name, {}).get("value")
            if np.isfinite(value_in):
                assert value_out == pytest.approx(value_in)
            else:
                # The YAML writer has no NaN or infinity: it leaves either
                # missing, never as a physical bound
                assert value_out is None
        assert list_warnings == []

    @pytest.mark.filterwarnings(
        "error:Setting an item of incompatible dtype:FutureWarning"
    )
    def test_integer_porosity_columns_convert_to_loadable_yaml(self, tmp_path):
        """Whole-number bounds read as int64 are clamped without a dtype error.

        A current-format df_state CSV holding ``0`` and ``1`` is read back
        with int64 porosity columns and skips the old-format dtype
        alignment. Writing 0.1 into an int64 column is an error on pandas 3
        (a FutureWarning on pandas 2, raised here), so the clamp must
        upcast rather than assign in place (gh#2627).
        """
        df_state = SUEWSSimulation.from_sample_data().state_init
        df_state["pormin_dec", "0"] = 0
        df_state["pormax_dec", "0"] = 1
        input_csv = tmp_path / "df_state_current.csv"
        df_state.to_csv(input_csv)
        df_read = load_df_state_file(input_csv)
        assert detect_df_state_version(df_read) == "current"
        assert df_read["pormin_dec", "0"].dtype == np.int64
        assert df_read["pormax_dec", "0"].dtype == np.int64
        output_yaml = tmp_path / "config.yml"

        list_warnings = convert_to_yaml(
            input_file=str(input_csv), output_file=str(output_yaml)
        )

        assert len(list_warnings) == 2
        config = SUEWSConfig.from_yaml(str(output_yaml))
        dectr = config.sites[0].properties.land_cover.dectr
        assert dectr.porosity_min_deciduous.value == pytest.approx(0.1)
        assert dectr.porosity_max_deciduous.value == pytest.approx(0.9)

    def test_convert_maps_legacy_wuday_id_to_per_surface_budgets(self, old_csv_path):
        """Legacy wuday_id values move to wu_day_* slots, not dropped (gh#243)."""
        df_old = load_df_state_file(old_csv_path)
        grid = df_old.index[0]
        assert ("wuday_id", "(4,)") in df_old.columns
        df_old[("wuday_id", "(4,)")] = 2.0  # dectr, automatic
        df_old[("wuday_id", "(8,)")] = 0.5  # grass, manual

        df_new = convert_df_state_format(df_old)

        assert "wuday_id" not in df_new.columns.get_level_values(0)
        assert df_new.loc[grid, ("wu_day_auto", "(3,)")] == 2.0
        assert df_new.loc[grid, ("wu_day_manual", "(4,)")] == 0.5
        assert df_new.loc[grid, ("wu_day_total", "(2,)")] == 0.0

    def test_convert_refuses_conflicting_old_and_new_budget_layouts(
        self, old_csv_path
    ):
        """A frame with both layouts must not lose a value to either (gh#243)."""
        df_old = load_df_state_file(old_csv_path)
        df_old[("wuday_id", "(4,)")] = 0.0
        df_old[("wu_day_auto", "(3,)")] = 2.0

        with pytest.raises(ValueError, match=r"both wuday_id\(4,\) and wu_day_auto"):
            convert_df_state_format(df_old)

        # Agreeing duplicates are accepted and keep the shared value.
        df_old[("wuday_id", "(4,)")] = 2.0
        df_new = convert_df_state_format(df_old)
        assert df_new.loc[df_new.index[0], ("wu_day_auto", "(3,)")] == 2.0

    def test_yaml_conversion_refuses_nonzero_legacy_wuday_id(
        self, old_csv_path, tmp_path
    ):
        """A non-zero legacy irrigation budget is refused, not silently lost."""
        df_old = load_df_state_file(old_csv_path)
        df_old[("wuday_id", "(4,)")] = 2.0
        path_csv = tmp_path / "df_state_wuday.csv"
        df_old.to_csv(path_csv)

        with pytest.raises(Exception, match=r"wu_day_auto\[3\] cannot initialise"):
            convert_to_yaml(
                input_file=str(path_csv),
                output_file=str(tmp_path / "config.yml"),
            )

    def test_full_yaml_conversion(self, old_csv_path, tmp_path):
        """Test full conversion from old CSV to YAML."""
        output_yaml = tmp_path / "config.yml"

        # Convert to YAML
        convert_to_yaml(
            input_file=str(old_csv_path),
            output_file=str(output_yaml),
        )

        # Check output exists
        assert output_yaml.exists()

        # Check it's valid YAML
        import yaml

        with open(output_yaml, encoding="utf-8") as f:
            config = yaml.safe_load(f)

        assert "sites" in config
        assert len(config["sites"]) == 1
