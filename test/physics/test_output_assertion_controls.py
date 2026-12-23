"""The shared output checks refuse incomplete output instead of skipping it.

A check that drops missing cells, or looks only at the rows it is given, passes
on output that lacks the very value it is about (gh#2152). Each test hands one
check an intact table, which it must accept, and then damaged ones. The checks
stand in ``test_rslprof.py``, ``test_dyohm_building.py`` and
``test_option_sweep.py``. Of ``layer5_checks.py`` only the comparison of clocks
is tested here, the rest in ``test_parameter_sensitivity.py``.
"""

import layer5_checks
import numpy as np
import pandas as pd
import pytest
import test_dyohm_building as dyohm
import test_option_sweep as sweep
import test_rslprof as wind

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-BALANCE", "C-RESPONSE", "C-CLOCK", "C-OUTPUT"),
]

TIMES = pd.date_range("2012-06-01 00:05", periods=4, freq="5min")


@pytest.fixture
def output():
    """Rain of 2 mm a step on built grid 7 and of 1 mm on paved grid 1, all stored."""
    index = pd.MultiIndex.from_product([[7, 1], TIMES], names=["grid", "datetime"])
    surfaces = ("Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water")
    columns = [("SUEWS", x) for x in ("State", "Rain", "Irr", "Evap", "RO", "U10")]
    columns += [("debug", f"ss_{surface}_next") for surface in surfaces]
    table = pd.DataFrame(0.0, index=index, columns=pd.MultiIndex.from_tuples(columns))
    for grid, surface, rain in ((7, "Bldgs", 2.0), (1, "Paved", 1.0)):
        table.loc[grid, ("SUEWS", "Rain")] = rain
        table.loc[grid, ("debug", f"ss_{surface}_next")] = rain * np.arange(4)
    return table


@pytest.fixture
def state():
    """Surface fractions, with grids and surfaces in another order than the output."""
    columns = pd.MultiIndex.from_product([["sfr_surf"], [f"({i},)" for i in range(7)]])
    return pd.DataFrame(np.eye(7)[:2], index=[1, 7], columns=columns).iloc[:, ::-1]


def _damage(table, column):
    """Pair each way to lose the second step of ``column`` with what must be named."""
    row, name = table.index[1], column if isinstance(column, str) else column[1]
    pairs = []
    for value in (np.nan, np.inf, -999.0):
        damaged = table.copy()
        damaged.loc[row, column] = value
        pairs.append((damaged, f"{name}.*{row[1]}.*{value}"))
    return [
        *pairs,
        (table.drop(columns=[column]), name),
        (table.drop(index=row), str(row[1])),
    ]


def test_wind_output_must_be_complete(output, state):
    def check(table):
        forcing = pd.DataFrame(index=TIMES)
        wind._required_output(table, state, forcing, "SUEWS", ["U10"])

    check(output)
    for damaged, named in _damage(output, ("SUEWS", "U10")):
        with pytest.raises(AssertionError, match=named):
            check(damaged)


def test_storage_heat_output_must_be_complete(output):
    # The other storage columns do not apply to every scheme and may be missing.
    fluxes = output.loc[[7], "SUEWS"].assign(QS=1.0, QS_Bldgs=np.nan)
    forcing = pd.DataFrame(index=TIMES)

    dyohm._assert_qs_complete(fluxes, forcing, 7)
    for damaged, named in _damage(fluxes, "QS"):
        with pytest.raises(AssertionError, match=named):
            dyohm._assert_qs_complete(damaged, forcing, 7)


def test_water_balance_input_must_be_complete(output, state):
    assert sweep.water_balance_residual_mm(output, state, grid=7) == pytest.approx(0.0)
    for column in (("SUEWS", "State"), ("debug", "ss_Bldgs_next")):
        *refused, (gap, _) = _damage(output, column)
        for damaged, named in refused:
            with pytest.raises(AssertionError, match=named):
                sweep.water_balance_residual_mm(damaged, state, grid=7)
        # Without the second step, the third has to store the rain of both.
        residual = sweep.water_balance_residual_mm(gap, state, grid=7)
        assert residual == pytest.approx(2.0)


def test_water_balance_matches_grid_surface_and_time(output, state):
    def residuals():
        return [sweep.water_balance_residual_mm(output, state, grid=g) for g in (1, 7)]

    assert residuals() == pytest.approx([0.0, 0.0])
    output.loc[(7, TIMES[1]), ("SUEWS", "Rain")] += 0.5
    assert residuals() == pytest.approx([0.0, 0.5])
    # What was stored before the first step is unknown, so its rain does not count.
    output.loc[(1, TIMES[0]), ("SUEWS", "Rain")] = 9.0
    assert residuals() == pytest.approx([0.0, 0.5])


def test_clocks_match_only_at_the_same_instants():
    """The unit in which pandas stores a time may differ, no instant or zone may."""
    match = layer5_checks._same_datetime_instants
    seconds, fine = TIMES.as_unit("s"), TIMES.as_unit("ns")
    gap, utc = fine.where(fine != fine[1]), fine.tz_localize("UTC")

    assert match(seconds, fine)
    assert not match(seconds, fine + pd.Timedelta(1, "ns"))
    assert not match(gap, gap)
    assert not match(utc, utc.tz_convert("Europe/London"))
    for other in (
        gap,
        fine[::-1],
        fine[:-1],
        utc,
        pd.RangeIndex(4),
        pd.date_range("2500-01-01", periods=4, freq="5min", unit="s"),
    ):
        assert not match(fine, other)
