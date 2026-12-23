"""The nightly random-configuration check must notice a fault that it is meant to find.

The sweep itself runs in the nightly workflow only. Here one configuration is
run, and errors are planted in its output.
"""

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


def test_clean_output_passes(clean_run):
    assert sweep.check_output(*clean_run) == {}


@pytest.mark.parametrize(
    ("column", "offset", "expected"),
    [
        ("Lup", 1.0, {"radiation budget"}),
        ("QH", 1.0, {"heat budget"}),
        ("QE", 1.0, {"heat budget", "surfaces sum to QE"}),
        ("Evap", 0.01, {"water budget"}),
        ("RO", -5.0, {"water budget", "runoff is not negative"}),
        ("Irr", 0.01, {"reported irrigation"}),
        ("T2", 30.0, {"T2 near air temperature"}),
        ("RH2", 200.0, {"RH2 within 0-100 %"}),
        ("U10", 100.0, {"U10 near forcing wind"}),
        ("QH", float("nan"), {"heat budget", "QH within range"}),
    ],
)
def test_planted_error_is_reported(clean_run, column, offset, expected):
    drawn, output, kernel_warnings = clean_run
    broken = output.copy()
    # The last step is after spin-up; choose one that SUEWS did not warn about.
    step = broken.index[-1]
    assert step not in set(kernel_warnings["datetime"])
    broken.loc[step, ("SUEWS", column)] += offset
    assert set(sweep.check_output(drawn, broken, kernel_warnings)) == expected


def test_step_with_a_kernel_warning_is_not_a_silent_fault(clean_run):
    drawn, output, _ = clean_run
    broken = output.copy()
    broken.loc[broken.index[-1], ("SUEWS", "T2")] += 30.0
    warned = pd.DataFrame({"datetime": [broken.index[-1]]})
    assert sweep.check_output(drawn, broken, warned) == {}


def test_known_fault_needs_its_own_kind_of_configuration():
    calm, windy = {"weather": "calm"}, {"weather": "windy"}
    assert sweep.known_issues(calm, "U10 near forcing wind") == [3195]
    assert sweep.known_issues(windy, "U10 near forcing wind") == []
    assert sweep.known_issues(calm, "heat budget") == []
