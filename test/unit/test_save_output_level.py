"""Writer-boundary regression tests for ``SUEWS`` ``output_level`` filtering."""

import json
from pathlib import Path

import numpy as np
import pandas as pd
import pytest

from supy._save import save_df_output  # ruff: ignore[import-private-name]

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SAVE", "C-OUTPUT")]


def _make_suews_frame(columns: dict[str, list[float]]) -> pd.DataFrame:
    """Build a small single-grid hourly ``SUEWS`` output frame."""
    idx_dt = pd.date_range("2012-06-01 01:00", periods=3, freq="h")
    index = pd.MultiIndex.from_product([[1], idx_dt], names=["grid", "datetime"])
    col_index = pd.MultiIndex.from_tuples(
        [("SUEWS", name) for name in columns],
        names=["group", "var"],
    )
    data = np.column_stack([columns[name] for name in columns]).astype(float)
    df = pd.DataFrame(data, index=index, columns=col_index)
    df.attrs["supy_output_interval_s"] = 3600
    return df


@pytest.mark.parametrize(
    ("output_level", "expected_cols"),
    [
        (0, ["Tsurf", "QN", "Ts"]),
        (1, ["Tsurf", "QN", "SWE", "Ts"]),
        (2, ["QN", "Ts"]),
    ],
)
def test_save_df_output_filters_tsurf_by_output_level(
    tmp_path: Path,
    output_level: int,
    expected_cols: list[str],
) -> None:
    """``Tsurf`` is written at levels 0 and 1, omitted at level 2, while ``Ts`` stays in all three."""
    # ARRANGE
    df_output = _make_suews_frame({
        "Tsurf": [11.25, 12.5, 13.75],
        "QN": [100.0, 200.0, 300.0],
        "SWE": [0.0, 0.5, 1.0],
        "Ts": [21.5, 24.0, 26.25],
    })

    # ACT
    list_paths = save_df_output(
        df_output,
        freq_s=3600,
        site="Kc",
        path_dir_save=tmp_path,
        output_level=output_level,
        output_groups=["SUEWS"],
    )

    # ASSERT
    assert [p.name for p in list_paths] == ["Kc1_2012_SUEWS_60.txt"]
    path_txt = list_paths[0]
    header = path_txt.read_text(encoding="utf-8").splitlines()[0].split()
    assert header == ["Year", "DOY", "Hour", "Min", "Dectime", *expected_cols]

    df_saved = pd.read_csv(path_txt, sep=r"\s+")
    np.testing.assert_allclose(df_saved["Ts"].to_numpy(), [21.5, 24.0, 26.25])
    np.testing.assert_allclose(df_saved["QN"].to_numpy(), [100.0, 200.0, 300.0])
    if output_level in {0, 1}:
        assert "Tsurf" in df_saved.columns
        np.testing.assert_allclose(df_saved["Tsurf"].to_numpy(), [11.25, 12.5, 13.75])
    else:
        assert "Tsurf" not in df_saved.columns

    meta = json.loads(
        (tmp_path / "Kc1_2012_SUEWS_60.txt.units.json").read_text(encoding="utf-8")
    )
    assert meta["output_contract_version"] == "3.1.0"
    assert ("Tsurf" in meta["columns"]) is (output_level in {0, 1})
    assert "Ts" in meta["columns"]


@pytest.mark.parametrize("output_level", [0, 1])
def test_save_df_output_tsurf_only_subset_written_at_levels_0_and_1(
    tmp_path: Path,
    output_level: int,
) -> None:
    """A ``Tsurf``-only ``SUEWS`` frame is still written at levels 0 and 1."""
    df_output = _make_suews_frame({"Tsurf": [14.25, 15.5, 16.75]})

    list_paths = save_df_output(
        df_output,
        freq_s=3600,
        site="Kc",
        path_dir_save=tmp_path,
        output_level=output_level,
        output_groups=["SUEWS"],
    )

    assert [p.name for p in list_paths] == ["Kc1_2012_SUEWS_60.txt"]
    df_saved = pd.read_csv(list_paths[0], sep=r"\s+")
    assert list(df_saved.columns) == ["Year", "DOY", "Hour", "Min", "Dectime", "Tsurf"]
    np.testing.assert_allclose(df_saved["Tsurf"].to_numpy(), [14.25, 15.5, 16.75])


def test_save_df_output_tsurf_only_subset_excluded_at_level_2(tmp_path: Path) -> None:
    """A ``SUEWS`` frame holding only excluded known variables writes nothing at level 2."""
    df_output = _make_suews_frame({"Tsurf": [14.25, 15.5, 16.75]})

    list_paths = save_df_output(
        df_output,
        freq_s=3600,
        site="Kc",
        path_dir_save=tmp_path,
        output_level=2,
        output_groups=["SUEWS"],
    )

    assert list_paths == []
    assert list(tmp_path.iterdir()) == []


def test_save_df_output_preserves_custom_unknown_suews_columns(tmp_path: Path) -> None:
    """Synthetic ``SUEWS`` frames with only unknown custom columns are not dropped."""
    df_output = _make_suews_frame({
        "CustomA": [1.25, 2.5, 3.75],
        "CustomB": [4.0, 5.0, 6.0],
    })

    list_paths = save_df_output(
        df_output,
        freq_s=3600,
        site="Kc",
        path_dir_save=tmp_path,
        output_level=2,
        output_groups=["SUEWS"],
    )

    assert [p.name for p in list_paths] == ["Kc1_2012_SUEWS_60.txt"]
    df_saved = pd.read_csv(list_paths[0], sep=r"\s+")
    assert list(df_saved.columns) == [
        "Year",
        "DOY",
        "Hour",
        "Min",
        "Dectime",
        "CustomA",
        "CustomB",
    ]
    np.testing.assert_allclose(df_saved["CustomA"].to_numpy(), [1.25, 2.5, 3.75])
    np.testing.assert_allclose(df_saved["CustomB"].to_numpy(), [4.0, 5.0, 6.0])


@pytest.mark.parametrize("excluded_var", ["Tsurf", "SWE"])
def test_save_df_output_mixed_excluded_and_custom_suews_columns(
    tmp_path: Path,
    excluded_var: str,
) -> None:
    """At level 2, disallowed known SUEWS columns are dropped while custom columns stay."""
    df_output = _make_suews_frame({
        excluded_var: [14.25, 15.5, 16.75],
        "CustomA": [1.25, 2.5, 3.75],
    })

    list_paths = save_df_output(
        df_output,
        freq_s=3600,
        site="Kc",
        path_dir_save=tmp_path,
        output_level=2,
        output_groups=["SUEWS"],
    )

    assert [p.name for p in list_paths] == ["Kc1_2012_SUEWS_60.txt"]
    df_saved = pd.read_csv(list_paths[0], sep=r"\s+")
    assert list(df_saved.columns) == [
        "Year",
        "DOY",
        "Hour",
        "Min",
        "Dectime",
        "CustomA",
    ]
    np.testing.assert_allclose(df_saved["CustomA"].to_numpy(), [1.25, 2.5, 3.75])


def test_save_df_output_mixed_allowed_excluded_and_custom_suews_columns(
    tmp_path: Path,
) -> None:
    """At level 2, allowed known columns and custom columns are both kept."""
    df_output = _make_suews_frame({
        "Tsurf": [11.25, 12.5, 13.75],
        "Ts": [21.5, 24.0, 26.25],
        "CustomA": [1.25, 2.5, 3.75],
    })

    list_paths = save_df_output(
        df_output,
        freq_s=3600,
        site="Kc",
        path_dir_save=tmp_path,
        output_level=2,
        output_groups=["SUEWS"],
    )

    assert [p.name for p in list_paths] == ["Kc1_2012_SUEWS_60.txt"]
    df_saved = pd.read_csv(list_paths[0], sep=r"\s+")
    assert list(df_saved.columns) == [
        "Year",
        "DOY",
        "Hour",
        "Min",
        "Dectime",
        "Ts",
        "CustomA",
    ]
    np.testing.assert_allclose(df_saved["Ts"].to_numpy(), [21.5, 24.0, 26.25])
    np.testing.assert_allclose(df_saved["CustomA"].to_numpy(), [1.25, 2.5, 3.75])
