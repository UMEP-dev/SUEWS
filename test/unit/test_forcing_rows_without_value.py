"""How the forcing check treats a row without a value."""

from __future__ import annotations

from collections.abc import Callable
from decimal import Decimal
from importlib.resources import files
import logging
from pathlib import Path
from types import SimpleNamespace
from typing import Any

import numpy as np
import pandas as pd
import pytest
import yaml

from supy._check import check_forcing  # ruff: ignore[import-private-name]
from supy.data_model.core.forcing_validation import (
    validate_forcing_columns_against_physics,
)
from supy.data_model.core.model import ModelPhysics
from supy.data_model.forcing import FORCING_REGISTRY
from supy.data_model.validation.engine import validate_config
import supy.data_model.validation.forcing_facts as facts
import supy.data_model.validation.pipeline.structure_checks as phase_a
from supy.suews_forcing import SUEWSForcing
import supy.suews_sim as simulating
from supy.suews_sim import SUEWSSimulation
from supy.util._io import (  # ruff: ignore[import-private-name]
    prepare_dataframe_forcing,
    read_forcing,
)
from supy.util._missing import as_floats  # ruff: ignore[import-private-name]

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SAMPLE = files("supy") / "sample_data"
HOUR = "2012-08-25 15:00:00"
DRIVERS = FORCING_REGISTRY.baseline_driver_columns
WITH_LIMITS = tuple(FORCING_REGISTRY.runtime_validation_ranges)


@pytest.fixture(scope="module")
def year() -> pd.DataFrame:
    """Return the hourly weather of the sample as it is read."""
    return read_forcing(str(SAMPLE / "Kc_2012_data_60.txt"), tstep_mod=None)


@pytest.fixture
def day(year: pd.DataFrame) -> pd.DataFrame:
    """Return one day of the sample, whose row 14 is HOUR."""
    return year.loc["2012-08-25 01:00:00":"2012-08-26 00:00:00"].copy()


def _with(frame: pd.DataFrame, column: str, values: Any, dtype: str) -> pd.DataFrame:
    """Return *frame* with a column of whole numbers and *values* in row 14."""
    changed = frame.copy()
    changed[column] = changed[column].round().astype(dtype)
    changed.loc[HOUR, column] = values
    assert changed[column].dtype == dtype
    return changed


@pytest.mark.parametrize("dtype", ["Float64", "Int64"])
@pytest.mark.parametrize("mark", [pd.NA, -999, -950, -900])
@pytest.mark.parametrize("column", WITH_LIMITS)
def test_a_nullable_column_is_judged_like_plain_numbers(
    day: pd.DataFrame, column: str, mark: Any, dtype: str
) -> None:
    """The type of a column does not decide if a row is missing."""
    day[column] = day[column].clip(lower=1)
    plain = check_forcing(
        _with(day, column, np.nan if mark is pd.NA else mark, "float64")
    )
    assert check_forcing(_with(day, column, mark, dtype)) == plain
    if column in DRIVERS:
        assert len(plain) == 1
        assert "[14]" in plain[0]
    if column.lower().startswith("wuh") and mark is pd.NA:
        assert "[14]" in plain[0]


@pytest.mark.parametrize("dtype", ["Float64", "Int64"])
@pytest.mark.parametrize("name", ["lai", "qn"])
def test_an_observation_that_a_method_needs_may_not_be_missing(
    day: pd.DataFrame, name: str, dtype: str
) -> None:
    """An empty row of a nullable column does not serve a method that reads it."""
    day[name] = 2.0
    option = {"lai": "leaf_area_index", "qn": "net_radiation"}[name]
    physics = ModelPhysics(**{option: "observed"})
    old = {"lai": {"laimethod": 0}, "qn": {"netradiationmethod": 0}}[name]
    whole = _with(day, name, 2, dtype)
    assert check_forcing(whole, physics=old) is None
    validate_forcing_columns_against_physics(whole, physics)
    empty = _with(day, name, pd.NA, dtype)
    assert len(check_forcing(empty, physics=old)) == 1
    with pytest.raises(ValueError, match=name):
        validate_forcing_columns_against_physics(empty, physics)


@pytest.mark.parametrize("dtype", ["float32", "Float32", "float[pyarrow]"])
@pytest.mark.parametrize("column", WITH_LIMITS)
def test_a_limit_counts_in_the_precision_of_the_column(
    day: pd.DataFrame, column: str, dtype: str
) -> None:
    """0.01 in a column of single precision is the limit, not a little less."""
    if "pyarrow" in dtype:
        pytest.importorskip("pyarrow")
    low, high, _ = FORCING_REGISTRY.runtime_validation_ranges[column]
    for limit, beyond in ((low, -np.inf), (high, np.inf)):
        if limit is None:
            continue
        frame = day.assign(**{column: max(low or 0, 1)}).astype({column: dtype})
        frame.loc[HOUR, column] = limit
        before = frame[column].copy()
        assert check_forcing(frame) is None
        fixed = check_forcing(frame, fix=True)
        pd.testing.assert_series_equal(fixed[column], before, check_exact=True)
        frame.loc[HOUR, column] = np.nextafter(np.float32(limit), np.float32(beyond))
        assert "[14]" in check_forcing(frame)[0]
        fixed = check_forcing(frame, fix=True)
        pd.testing.assert_series_equal(fixed[column], before, check_exact=True)
        assert check_forcing(fixed) is None


@pytest.mark.parametrize("name", ["U", "Wuh"])
def test_a_complex_number_is_no_forcing(year: pd.DataFrame, name: str) -> None:
    """Its real part alone would pass: 60 m/s of wind, or the mark -999."""
    value = {"U": 60 + 1j, "Wuh": -999 + 2j}[name]
    frame = year.iloc[:3].assign(**{name: [1, value, 2]})
    with pytest.raises(TypeError, match=f"'{name}' is of type 'complex128'"):
        check_forcing(frame)


@pytest.mark.parametrize("name", ["U", "Wuh"])
def test_a_decimal_number_is_no_forcing(year: pd.DataFrame, name: str) -> None:
    """As a float it would be 60 m/s of wind, or the mark -999."""
    arrow = pytest.importorskip("pyarrow")
    value = {"U": "60.000000000000001", "Wuh": "-999.000000000000001"}[name]
    kind = pd.ArrowDtype(arrow.decimal128(24, 18))
    numbers = [Decimal(1), Decimal(value), Decimal(2)]
    frame = year.iloc[:3].copy()
    frame[name] = pd.Series(numbers, index=frame.index, dtype=kind)
    with pytest.raises(TypeError, match=f"'{name}' is of type 'decimal128"):
        check_forcing(frame)


def test_flags_are_numbers(year: pd.DataFrame) -> None:
    """Snow that is there or not, in each type for it."""
    for dtype in ("bool", "boolean", "bool[pyarrow]"):
        if "pyarrow" in dtype:
            pytest.importorskip("pyarrow")
        frame = year.iloc[:3].copy()
        frame["snow"] = pd.Series([True, False, True], frame.index, dtype=dtype)
        assert check_forcing(frame) is None
        pd.testing.assert_frame_equal(check_forcing(frame, fix=True), frame)


class _Label(pd.api.extensions.ExtensionDtype):
    """A type of another library that says it is stored as whole numbers."""

    name, type, kind = "label", str, "O"
    numpy_dtype = np.dtype("int64")


def test_only_the_types_named_count_as_numbers() -> None:
    """A sparse column of integers can lose which of its rows are empty."""
    sparse = pd.Series([0, 1, 2], name="rain", dtype=pd.SparseDtype("int8", 0))
    with pytest.raises(TypeError, match=r"'rain' is of type 'Sparse\[int8"):
        as_floats(sparse)
    with pytest.raises(TypeError, match="'rain' is of type 'label'"):
        as_floats(SimpleNamespace(name="rain", dtype=_Label()))


def test_an_arrow_type_counts_by_what_it_is_stored_as(year: pd.DataFrame) -> None:
    """It can name the type float64 and hold -999.000000000000001."""
    arrow = pytest.importorskip("pyarrow")

    class Exact(arrow.ExtensionType):
        def __init__(self) -> None:
            super().__init__(arrow.decimal128(24, 18), "exact")

        def __arrow_ext_serialize__(self) -> bytes:  # ruff: ignore[bad-dunder-method-name]
            return b""

        def to_pandas_dtype(self) -> Any:  # ruff: ignore[unused-self]
            return np.float64

    with pytest.raises(TypeError, match="'Wuh' is of type"):
        as_floats(SimpleNamespace(name="Wuh", dtype=pd.ArrowDtype(Exact())))


def test_an_empty_row_of_a_sparse_column_is_not_taken_for_zero(
    year: pd.DataFrame,
) -> None:
    """Made dense, the first row would be no rain."""
    frame = year.iloc[:3].copy()
    sparse = pd.SparseDtype("int8", np.nan)
    frame["rain"] = pd.Series([np.nan, 1, 2], index=frame.index, dtype=sparse)
    for fix in (False, True):
        with pytest.raises(TypeError, match="'rain' is of type 'Sparse"):
            check_forcing(frame, fix=fix)


@pytest.mark.parametrize("name", ["Wuh", "wuh_grass"])
def test_water_use_is_judged_alike_before_it_is_brought_to_the_time_step(
    day: pd.DataFrame, name: str
) -> None:
    """An empty row is no value, nor the mark -999 that stands for none."""
    values = [-999.0, 0.0, 1.0] * 8
    for dtype, empty in (("float64", np.nan), ("Float64", pd.NA)):
        frame = day.assign(**{name: pd.Series(values, index=day.index, dtype=dtype)})
        prepare_dataframe_forcing(frame, tstep_mod=300)
        frame.iloc[1, frame.columns.get_loc(name)] = empty
        with pytest.raises(ValueError, match=rf"'{name}'.*position\(s\): \[1\]"):
            prepare_dataframe_forcing(frame, tstep_mod=300)
        frame.iloc[2, frame.columns.get_loc(name)] = -1
        with pytest.raises(ValueError, match=rf"'{name}'.*position\(s\): \[1, 2\]"):
            prepare_dataframe_forcing(frame, tstep_mod=300)


@pytest.mark.parametrize("dtype", ["object", "string"])
def test_numbers_that_are_not_stored_as_such_are_refused(
    day: pd.DataFrame, dtype: str
) -> None:
    """The run cannot calculate with them, so that the check may not pass them."""
    value = {"object": 1000.0, "string": "1000"}[dtype]
    day["pres"] = pd.Series([value] * len(day), index=day.index, dtype=dtype)
    with pytest.raises(TypeError, match="'pres' is of type"):
        check_forcing(day)


@pytest.mark.parametrize(
    ("values", "start"),
    [
        ([0.0, 2.0, 61.0], "`u` should be between [0.01, 60.0] but 2 outliers"),
        ([1.0, 2.0, 61.0], "`u` should be between [0.01, 60.0] but 1 outliers"),
        ([0.0, 2.0, 2.0], "Wind speed (`U`) must be >= 0.01 m/s"),
    ],
)
def test_too_much_wind_is_not_called_too_little(
    year: pd.DataFrame, values: list[float], start: str
) -> None:
    """Only too little wind makes the model divide by zero."""
    (said,) = check_forcing(year.iloc[:3].assign(U=values))
    assert said.startswith(start)


@pytest.mark.parametrize(
    ("values", "counts"),
    [
        ([0.0, 0.0, 1.0], "2 values below 0.01 m/s found at:"),
        ([np.nan, 0.0, 1.0], "1 values below 0.01 m/s and 1 row(s) without a value"),
        ([np.nan, -950.0, 1.0], "calculations. 2 row(s) without a value found at:"),
    ],
)
def test_a_missing_wind_speed_is_not_called_too_low(
    year: pd.DataFrame, values: list[float], counts: str
) -> None:
    """A row without a value is counted as such."""
    (said,) = check_forcing(year.iloc[:3].assign(U=values))
    assert counts in said
    assert said.endswith("[0, 1]")


def test_a_row_of_leaf_area_counts_under_one_heading(year: pd.DataFrame) -> None:
    """Minus infinity is below the limit of a mark too, and is told as infinite."""
    frame = year.iloc[:5].assign(lai=[-np.inf, np.nan, -999.0, -1.0, 2.0])
    (said,) = [
        text
        for text in check_forcing(frame, physics={"laimethod": 0})
        if "Physics option" in text
    ]
    assert (
        "Found 4 invalid row(s): 1 row(s) with missing/NaN values; "
        "1 row(s) with infinite values; "
        "1 row(s) with a missing sentinel (at or below -900); "
        "1 row(s) with negative values in (-900, 0). "
    ) in said


def test_the_text_on_leaf_area_names_the_limit_of_a_mark(year: pd.DataFrame) -> None:
    """-950 stands for no value, and is not at or below -999."""
    frame = year.iloc[:3].assign(lai=[-950.0, 1.0, 2.0])
    (said,) = check_forcing(frame, physics={"laimethod": 0})
    assert "1 row(s) with a missing sentinel (at or below -900)" in said


def _simulation(day: pd.DataFrame) -> SUEWSSimulation:
    """Return the sample site with *day* as its weather, at the time step of it."""
    config = yaml.safe_load((SAMPLE / "sample_config.yml").read_text(encoding="utf-8"))
    control = config["model"]["control"]
    control.update(
        tstep=3600, start_time=str(day.index[0]), end_time=str(day.index[-1])
    )
    control["forcing"]["file"] = {"value": None}
    simulation = SUEWSSimulation(config)
    simulation.update_forcing(day)
    return simulation


@pytest.mark.parametrize("dtype", ["float64", "Float64"])
@pytest.mark.parametrize("mark", [-950.0, -999.0, pd.NA])
def test_every_check_finds_that_rain_is_missing(
    day: pd.DataFrame, mark: Any, dtype: str
) -> None:
    """The check, the forcing object and the readiness say the same."""
    day["rain"] = day["rain"].astype(dtype)
    simulation = _simulation(day)
    physics = simulation.config.model.physics
    assert check_forcing(day) is None
    assert SUEWSForcing(day).validate(physics).is_valid
    issues = simulation.check_readiness(mode="public").issues
    codes = {issue.code for issue in issues}
    assert not codes & {"forcing.run_period", "forcing.invalid"}

    day.loc[HOUR, "rain"] = np.nan if mark is pd.NA and dtype == "float64" else mark
    assert "[14]" in check_forcing(day)[0]
    assert not SUEWSForcing(day).validate(physics).is_valid
    ready = _simulation(day).check_readiness(mode="public")
    assert ready.verdict == "cannot_run"
    assert any("`rain`" in issue.message for issue in ready.issues)


def test_a_run_does_not_start_without_rain(
    day: pd.DataFrame, monkeypatch: pytest.MonkeyPatch
) -> None:
    """It asks for the compiled model first, and then looks at the weather."""
    monkeypatch.setattr(simulating, "_check_rust_available", lambda: None)
    with pytest.raises(ValueError, match=r"`rain`.*\[14\]"):
        _simulation(_with(day, "rain", -950, "Float64")).run(n_jobs=1)


@pytest.fixture
def said(monkeypatch: pytest.MonkeyPatch) -> list[str]:
    """Return what the check logs, whatever the level of the log."""
    texts: list[str] = []
    for level in ("info", "warning"):
        monkeypatch.setattr(
            logging.getLogger("SuPy"), level, lambda text, *_: texts.append(text)
        )
    return texts


@pytest.mark.parametrize(
    ("column", "values", "repaired", "observed"),
    [
        ("rain", [-999.0, 0.0, 0.0], [-999.0, 0.0, 0.0], False),
        ("lai", [-999.0, -1.0, 2.0], [-999.0, 0.0, 2.0], True),
        ("lai", [-999.0, 1.0, 2.0], [-999.0, 1.0, 2.0], True),
        ("Tair", [-999.0, 15.0, 15.0], [-999.0, 15.0, 15.0], False),
        ("Tair", [-950.0, 99.0, -99.0], [-950.0, 90.0, -60.0], False),
        ("rain", [-900.0, -1.0, 1.0], [-900.0, 0.0, 1.0], False),
    ],
)
def test_the_repair_leaves_a_missing_row_missing(
    year: pd.DataFrame,
    said: list[str],
    column: str,
    values: list[float],
    repaired: list[float],
    observed: bool,
) -> None:
    """Clipping makes no observation, and the log says that one is still needed."""
    options = ModelPhysics(leaf_area_index="observed").model_dump(mode="python")
    physics = options if observed else None
    frame = year.iloc[:3].copy()
    frame[column] = values
    fixed = check_forcing(frame, physics=physics, fix=True)
    assert frame[column].tolist() == values
    assert fixed[column].tolist() == repaired
    left = check_forcing(fixed, physics=physics)
    assert len(left) == 1
    assert column.lower() in left[0].lower()
    assert any("are left" in text and left[0] in text for text in said)
    assert not any("have been fixed" in text for text in said)


def test_the_log_of_the_repair_lists_all_that_is_left(
    year: pd.DataFrame, said: list[str]
) -> None:
    """Two columns without a value are two issues."""
    frame = year.iloc[:3].assign(rain=[-999.0, 0, 0], Tair=[15.0, np.nan, 15.0])
    left = check_forcing(check_forcing(frame, fix=True))
    said.clear()
    check_forcing(frame, fix=True)
    (text,) = [text for text in said if "are left" in text]
    assert len(left) == 2
    assert all(issue in text for issue in left)


@pytest.mark.parametrize(
    ("column", "dtype", "values", "repaired", "repaired_type"),
    [
        ("rain", "int64", [-1, 2, 3], [0, 2, 3], "int64"),
        ("rain", "Int64", [-1, pd.NA, 3], [0, pd.NA, 3], "Int64"),
        ("rain", "Int8", [-1, pd.NA, 3], [0, pd.NA, 3], "Int8"),
        ("pres", "Int8", [pd.NA, 100, 100], [pd.NA, 680, 680], "Float64"),
        ("U", "int64", [0, 2, -999], [0.01, 2, -999], "float64"),
        ("U", "Int64", [0, pd.NA, 3], [0.01, pd.NA, 3], "Float64"),
        ("U", "Float64", [0, pd.NA, -950], [0.01, pd.NA, -950], "Float64"),
        ("U", "Int64", [pd.NA, -950, 3], [pd.NA, -950, 3], "Int64"),
        ("Wuh", "Int8", [pd.NA, -1, 3], [-999, 0, 3], "Float64"),
        ("wuh_grass", "Float64", [pd.NA, -950, 3], [-999, 0, 3], "Float64"),
    ],
)
def test_the_repair_keeps_the_type_where_it_can(
    year: pd.DataFrame,
    column: str,
    dtype: str,
    values: list[Any],
    repaired: list[Any],
    repaired_type: str,
) -> None:
    """Whole numbers become floats only where their type cannot hold the limit."""
    frame = year.iloc[:3].copy()
    frame[column] = pd.Series(values, index=frame.index, dtype=dtype)
    expected = pd.Series(repaired, index=frame.index, dtype=repaired_type, name=column)
    fixed = check_forcing(frame, fix=True)[column]
    pd.testing.assert_series_equal(fixed, expected, check_exact=True)


def test_the_repair_always_returns_a_copy(year: pd.DataFrame) -> None:
    """To change what it returns does not change the data of the caller."""
    frame = year.iloc[:3].copy()
    fixed = check_forcing(frame, fix=True)
    pd.testing.assert_frame_equal(fixed, frame, check_exact=True)
    fixed["rain"] = 99.0
    assert (frame["rain"] < 99).all()
    assert fixed is not frame


@pytest.mark.parametrize("dtype", ["float64", "Float64", "Int64"])
def test_the_repair_says_when_nothing_is_left(
    day: pd.DataFrame, said: list[str], dtype: str
) -> None:
    """A value outside the limits is clipped. An observation that no method needs waits."""
    day["U"] = day["U"].round().clip(lower=1).astype(dtype)
    day.loc[HOUR, "U"] = -3
    day["lai"] = [-999.0, -1.0, *[2.0] * 22]
    fixed = check_forcing(day, fix=True)
    wind = day["U"].tolist()
    assert fixed["U"].tolist() == [*wind[:14], 0.01, *wind[15:]]
    assert fixed["lai"].tolist()[:3] == [-999.0, 0.0, 2.0]
    assert check_forcing(fixed) is None
    assert any("have been fixed" in text for text in said)


@pytest.fixture
def case(tmp_path: Path) -> Path:
    """Return the sample configuration beside a file with its first two days."""
    text = (SAMPLE / "Kc_2012_data_60.txt").read_text(encoding="utf-8")
    config = yaml.safe_load((SAMPLE / "sample_config.yml").read_text(encoding="utf-8"))
    control = config["model"]["control"]
    control["forcing"]["file"] = {"value": "test.txt"}
    control.update(start_time="2012-01-01", end_time="2012-01-02")
    (tmp_path / "test.txt").write_text(
        "\n".join(text.splitlines()[:49]) + "\n", encoding="utf-8"
    )
    path = tmp_path / "config.yml"
    path.write_text(yaml.safe_dump(config, sort_keys=False), encoding="utf-8")
    return path


def _leaf_area(path: Path, values: list[str]) -> list[str]:
    """Return the lines of a file with *values* as its first leaf areas."""
    header, *rows = path.read_text(encoding="utf-8").splitlines()
    at = header.split().index("lai")
    held = [row.split() for row in rows]
    for row, value in zip(held, [*values, *["2"] * len(held)], strict=False):
        row[at] = value
    return [header, *(" ".join(row) for row in held)]


#: Rows 1 to 7 and 9 have no value, and rows 8 and 12 a wrong one.
LEAF_AREA = [*["-999"] * 7, "-1", "-999", "2", "2", "-1"]


@pytest.mark.parametrize("setting", ["functions", "graph"])
@pytest.mark.parametrize(
    ("change", "expected"),
    [
        (lambda lines: lines, [9, 13]),
        (lambda lines: [*lines[:4], "! a note", "", *lines[4:]], [11, 15]),
        (lambda lines: [*lines[:10], lines[9], *lines[10:]], [9, 14]),
    ],
    ids=["as-is", "comment", "repeated"],
)
def test_a_wrong_value_is_named_where_it_stands(
    case: Path,
    monkeypatch: pytest.MonkeyPatch,
    change: Callable[[list[str]], list[str]],
    expected: list[int],
    setting: str,
) -> None:
    """Missing values before it move neither its row nor its line."""
    monkeypatch.setenv("SUEWS_VALIDATOR", setting)
    weather = case.with_name("test.txt")
    lines = change(_leaf_area(weather, LEAF_AREA))
    weather.write_text("\n".join(lines) + "\n", encoding="utf-8")
    (said,) = check_forcing(read_forcing(str(weather), tstep_mod=None))
    assert said.endswith("[7, 11]")
    report = validate_config(case, mode="public", forcing="on")
    told = [issue.message for issue in report.errors if "lai" in issue.message]
    assert len(told) == 1
    if setting == "functions":
        assert f"line(s): {expected}" in told[0]
    else:
        assert f"first line: {expected[0]}." in told[0]


def test_rows_with_one_time_are_named_one_by_one(year: pd.DataFrame) -> None:
    """A repeated time does not change what the other row is called."""
    frame = year.iloc[[0, 1, 1, 2]].copy()
    frame["lai"] = [-999.0, 2.0, -1.0, -1.0]
    assert any(text.endswith("[2, 3]") for text in check_forcing(frame))


def test_the_rows_of_a_directory_are_named_by_time(case: Path) -> None:
    """They come from several files, so that a line says too little."""
    weather = case.with_name("test.txt")
    header, *rows = _leaf_area(weather, LEAF_AREA)
    both = case.with_name("both")
    both.mkdir()
    for name, part in (("a.txt", rows[:10]), ("b.txt", rows[10:])):
        (both / name).write_text("\n".join([header, *part]) + "\n", encoding="utf-8")
    (said,) = phase_a._validate_single_forcing_file(both, both.parent)
    assert "found at time(s): 2012-01-01 08:00:00, 2012-01-01 12:00:00" in said


def test_a_fault_is_told_where_no_line_can_be_counted(
    case: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The time then says which row it is."""

    monkeypatch.setattr(facts, "lines_of_rows", lambda *_: None)
    weather = case.with_name("test.txt")
    lines = _leaf_area(weather, LEAF_AREA)
    weather.write_text("\n".join(lines) + "\n", encoding="utf-8")
    (said,) = phase_a._validate_single_forcing_file(weather, weather.parent)
    assert "`lai`" in said
    assert "found at time(s): 2012-01-01 08:00:00, 2012-01-01 12:00:00" in said
