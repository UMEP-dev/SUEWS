"""The nightly random-configuration check must notice a fault that it is meant to find.

The sweep itself runs in the nightly workflow only. Here one configuration is
run, and errors are planted in its output.
"""

import os
from pathlib import Path
import sys

import pandas as pd
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "scripts" / "suews"))
import random_configuration_check as sweep

pytestmark = [
    pytest.mark.physics,
    pytest.mark.contract("C-BALANCE"),
]

# A site without snow whose output passes every check.
CLEAN_SEED = 20261224000
# A site with deep snow and neither irrigation nor open water, whose budgets close.
SNOW_SEED = 20261224332
NO_WARNINGS = pd.DataFrame({
    "datetime": pd.Series(dtype="datetime64[ns]"),
    "message": pd.Series(dtype=str),
})
T2_WARNING = (
    "T2 is further from the forcing air temperature than the wind normally explains"
)


def _plant(output, group, column, offset, position=-1):
    """Return a copy of the output with one value changed."""
    broken = output.copy()
    broken.loc[broken.index[position], (group, column)] += offset
    return broken


def _warnings(output, message, positions):
    """Kernel warnings with one message at the given steps."""
    return pd.DataFrame({"datetime": output.index[positions], "message": message})


@pytest.fixture(scope="module")
def snow_run():
    """One drawn configuration with a snowpack, its output and kernel warnings."""
    drawn = sweep.draw_configuration(SNOW_SEED)
    assert drawn.options["snow"]
    assert not drawn.options["irrigated"]
    assert drawn.fractions[6] == 0
    output, kernel_warnings = sweep.run_configuration(drawn)
    assert output["snow"]["SWE_Bldgs"].iloc[-1] > 10
    return drawn, output, kernel_warnings


@pytest.fixture(scope="module")
def clean_run():
    """One drawn configuration with its output and kernel warnings."""
    drawn = sweep.draw_configuration(CLEAN_SEED)
    assert not drawn.options["snow"]
    output, kernel_warnings = sweep.run_configuration(drawn)
    return drawn, output, kernel_warnings


def test_seed_repeats_the_same_configuration():
    first, second = (sweep.draw_configuration(CLEAN_SEED) for _ in range(2))
    assert first.config == second.config
    pd.testing.assert_frame_equal(first.forcing, second.forcing)
    assert first.config != sweep.draw_configuration(CLEAN_SEED + 1).config


def test_clean_output_passes(clean_run, snow_run):
    assert sweep.check_output(*clean_run) == {}
    assert sweep.check_output(*snow_run) == {}


@pytest.mark.parametrize(
    ("group", "column", "offset", "expected"),
    [
        ("SUEWS", "Lup", 1.0, {"radiation budget"}),
        ("SUEWS", "QH", 1.0, {"heat budget"}),
        ("SUEWS", "QE", 1.0, {"heat budget", "surfaces sum to QE"}),
        ("debug", "QN_Paved", 100.0, {"surfaces sum to QN"}),
        ("debug", "QS_Paved", 100.0, {"surfaces sum to QS"}),
        ("SUEWS", "Evap", 0.01, {"water budget"}),
        ("SUEWS", "RO", -5.0, {"water budget", "runoff is not negative"}),
        ("SUEWS", "Irr", 0.01, {"reported irrigation"}),
        ("SUEWS", "T2", 30.0, {"T2 near air temperature"}),
        ("SUEWS", "RH2", 200.0, {"RH2 within 0-100 %"}),
        ("SUEWS", "U10", 100.0, {"U10 near forcing wind"}),
        ("SUEWS", "QH", float("nan"), {"heat budget", "QH within range"}),
        (
            "SUEWS",
            "QE",
            2000.0,
            {"heat budget", "surfaces sum to QE", "QE within range"},
        ),
    ],
)
def test_planted_error_is_reported(clean_run, group, column, offset, expected):
    drawn, output, kernel_warnings = clean_run
    assert output.index[-1] not in set(kernel_warnings["datetime"])
    broken = _plant(output, group, column, offset)
    assert set(sweep.check_output(drawn, broken, kernel_warnings)) == expected


@pytest.mark.parametrize(
    ("group", "column", "offset"),
    [
        ("snow", "SWE_Bldgs", 0.1),
        ("snow", "MwStore_Bldgs", 0.1),
        ("snow", "fr_Bldgs", -0.1),
        ("SUEWS", "Evap", 0.01),
        ("SUEWS", "Rain", 0.01),
    ],
)
def test_planted_error_in_the_snow_water_budget_is_reported(
    snow_run, group, column, offset
):
    drawn, output, kernel_warnings = snow_run
    broken = _plant(output, group, column, offset)
    assert set(sweep.check_output(drawn, broken, kernel_warnings)) == {"water budget"}


def test_step_that_suews_calls_doubtful_is_not_a_silent_fault(clean_run):
    drawn, output, _ = clean_run
    broken = _plant(output, "SUEWS", "T2", 30.0)
    warned = _warnings(output, T2_WARNING, [-1])
    assert sweep.check_output(drawn, broken, warned) == {}


def test_other_kernel_messages_do_not_hide_an_error(clean_run):
    drawn, output, _ = clean_run
    broken = _plant(output, "SUEWS", "T2", 30.0)
    note = "z_x above array maximum, using boundary value"
    warned = _warnings(output, note, [-1])
    assert set(sweep.check_output(drawn, broken, warned)) == {"T2 near air temperature"}


def test_full_warning_log_leaves_only_later_temperature_and_humidity_open(clean_run):
    """A warning about T2 can be missing after the log is full, not before."""
    drawn, output, _ = clean_run
    size = sweep.WARNING_LOG_SIZE
    assert size < len(output) - 1
    full = _warnings(output, "note", range(size))
    late = _plant(output, "SUEWS", "T2", 30.0)
    assert sweep.check_output(drawn, late, full) == {}
    early = _plant(output, "SUEWS", "T2", 30.0, position=size - 10)
    assert set(sweep.check_output(drawn, early, full)) == {"T2 near air temperature"}
    wind = _plant(output, "SUEWS", "U10", 100.0)
    assert set(sweep.check_output(drawn, wind, full)) == {"U10 near forcing wind"}


def test_stopped_run_is_a_failure(monkeypatch):
    def stop(drawn):
        raise RuntimeError("kernel stopped")

    monkeypatch.setattr(sweep, "run_configuration", stop)
    seed, _, failures = sweep.check_seed(CLEAN_SEED)
    assert seed == CLEAN_SEED
    assert failures == {"run stopped": "RuntimeError: kernel stopped"}


@pytest.mark.parametrize(
    ("failures", "status"),
    [
        ({}, 0),
        ({"U10 near forcing wind": "known"}, 0),
        ({"U10 near forcing wind": "known", "heat budget": "new"}, 1),
    ],
)
def test_exit_status_tells_new_from_known_faults(monkeypatch, capsys, failures, status):
    result = (7, {"weather": "calm"}, failures)
    monkeypatch.setattr(sweep, "check_seeds", lambda seeds, jobs: iter([result]))
    assert sweep.main(["--seed", "7", "--count", "1"]) == status
    assert ("--seed 7 --count 1" in capsys.readouterr().out) == bool(status)


def _die_on_one_seed(seed):
    """Stand in for ``check_seed``: seed 2 kills its process."""
    if seed == 2:
        os._exit(1)
    return seed, {}, {}


def test_run_that_kills_its_process_is_named(monkeypatch):
    monkeypatch.setattr(sweep, "check_seed", _die_on_one_seed)
    results = {seed: failures for seed, _, failures in sweep.check_seeds([1, 2, 3], 2)}
    assert results == {1: {}, 2: {"run stopped": "the process of this run died"}, 3: {}}


def test_known_fault_needs_its_own_kind_of_configuration():
    calm, windy = {"weather": "calm"}, {"weather": "windy"}
    assert sweep.known_issues(calm, "U10 near forcing wind") == [3195]
    assert sweep.known_issues(windy, "U10 near forcing wind") == []
    assert sweep.known_issues(calm, "heat budget") == []


def test_known_stop_needs_a_dense_site_with_modelled_frontal_area():
    dense = {
        "roughness": "macdonald",
        "frontal_area": "modelled",
        "fractions": [0.2, 0.8, 0.0, 0.0, 0.0, 0.0, 0.0],
    }
    assert sweep.known_issues(dense, "run stopped") == [3165]
    assert (
        sweep.known_issues({**dense, "frontal_area": "observed"}, "run stopped") == []
    )
