"""The nightly random-configuration check must notice a fault that it is meant to find.

The sweep itself runs in the nightly workflow only. Here one configuration is
run, and errors are planted in its output.
"""

import dataclasses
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
# A tall, dense site with DyOHM and almost no wind between the buildings (#3194).
STILL_AIR_SEED = 2034
# A site with snow and open water, but no irrigation.
LAKE_SEED = 20330101644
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
def lake_run():
    """One drawn configuration with snow and open water, its output and kernel warnings."""
    drawn = sweep.draw_configuration(LAKE_SEED)
    assert drawn.options["snow"]
    assert not drawn.options["irrigated"]
    assert drawn.fractions[6] > 0
    output, kernel_warnings = sweep.run_configuration(drawn)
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
        ("SUEWS", "RH2", -200.0, {"RH2 within 0-100 %"}),
        ("SUEWS", "U10", 100.0, {"U10 near forcing wind"}),
        (
            "SUEWS",
            "QH",
            float("nan"),
            {"no value is missing", "heat budget", "QH within range"},
        ),
        ("SUEWS", "Q2", float("nan"), {"no value is missing"}),
        ("SUEWS", "Lob", float("inf"), {"no value is missing"}),
        (
            "SUEWS",
            "QE",
            4000.0,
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


def test_error_early_in_the_run_is_reported(clean_run):
    """Budgets count from the start, near-surface output only after spin-up."""
    drawn, output, kernel_warnings = clean_run
    broken = _plant(output, "SUEWS", "Evap", 0.01, position=5)
    assert set(sweep.check_output(drawn, broken, kernel_warnings)) == {"water budget"}
    broken = _plant(output, "SUEWS", "U10", 100.0, position=5)
    assert sweep.check_output(drawn, broken, kernel_warnings) == {}


@pytest.mark.parametrize(("excess", "count"), [(-0.01, 0), (0.01, 1)])
def test_u10_limit(clean_run, excess, count):
    drawn, output, kernel_warnings = clean_run
    limit = 3.0 * drawn.forcing["U"].iloc[-1] + 1.5
    offset = limit + excess - output["SUEWS", "U10"].iloc[-1]
    broken = _plant(output, "SUEWS", "U10", offset)
    assert len(sweep.check_output(drawn, broken, kernel_warnings)) == count


@pytest.mark.parametrize(
    ("stability", "wind", "check"),
    [
        (-1.0, 4.9, "U10 in unstable air"),
        (-1.0, 5.1, "U10 near forcing wind"),
        (-1.0, -0.1, "U10 near forcing wind"),
        (-1.0, float("nan"), "U10 near forcing wind"),
        (0.5, 4.9, "U10 near forcing wind"),
    ],
)
def test_gust_speed_is_told_from_other_wind_errors(clean_run, stability, wind, check):
    """Only a moderate wind in unstable air can come from the known fault."""
    drawn, output, kernel_warnings = clean_run
    calm = drawn.forcing.assign(U=0.1)
    broken = output.copy()
    broken["SUEWS", "U10"] = 0.1
    broken.loc[broken.index[-1], [("SUEWS", "zL"), ("SUEWS", "U10")]] = stability, wind
    failures = sweep.check_output(
        dataclasses.replace(drawn, forcing=calm), broken, kernel_warnings
    )
    assert check in failures
    assert not ({"U10 in unstable air", "U10 near forcing wind"} - {check}) & set(
        failures
    )


@pytest.mark.parametrize(
    ("share_of_vapour", "available", "humidity", "check"),
    [
        (1.1, -100.0, -5.0, "RH2 with too much dew"),
        (0.9, -100.0, -5.0, "RH2 within 0-100 %"),  # the air can supply this dew
        (1.1, -100.0, -9.0, "RH2 within 0-100 %"),  # lower than this dew explains
        (1.1, -20.0, -5.0, "RH2 within 0-100 %"),  # more dew than the energy allows
        (1.1, -100.0, 105.0, "RH2 within 0-100 %"),
        (1.1, -100.0, float("nan"), "RH2 within 0-100 %"),
    ],
)
def test_too_much_dew_is_told_from_other_humidity_errors(
    clean_run, share_of_vapour, available, humidity, check
):
    """Only dew beyond the vapour in the air can explain a humidity below zero.

    A tenth too much dew leaves 5 % too little of the vapour that saturates the
    air. The limit is half as much again: -7.5 %.
    """
    drawn, output, kernel_warnings = clean_run
    # Air at 20 degC and 50 % holds 8.64 g of vapour per m3, that is 21.6 kJ of
    # latent heat; a resistance of 1000 s m-1 lets 21.6 W m-2 of it through.
    humid = drawn.forcing.assign(Tair=20.0, RH=50.0)
    broken = output.copy()
    last = broken.index[-1]
    broken["SUEWS", "T2"] = 20.0
    broken.loc[last, [("SUEWS", name) for name in ("RA", "QE", "RH2")]] = (
        1000.0,
        -21.6 * share_of_vapour,
        humidity,
    )
    broken.loc[last, [("SUEWS", name) for name in ("QN", "QF", "QS")]] = (
        available,
        0.0,
        0.0,
    )
    failures = sweep.check_output(
        dataclasses.replace(drawn, forcing=humid), broken, kernel_warnings
    )
    assert check in failures
    assert not ({"RH2 with too much dew", "RH2 within 0-100 %"} - {check}) & set(
        failures
    )


def test_lost_irrigation_with_snow_is_told_from_other_water_errors(snow_run):
    """Only an error that lost irrigation can account for is the known fault."""
    drawn, output, kernel_warnings = snow_run
    irrigated = _plant(output, "debug", "wu_Bldgs", 1.0)
    irrigated = _plant(irrigated, "SUEWS", "Irr", drawn.fractions[1])
    failures = sweep.check_output(drawn, irrigated, kernel_warnings)
    assert set(failures) == {"irrigation with snow"}
    broken = _plant(irrigated, "SUEWS", "Rain", 0.01)
    failures = sweep.check_output(drawn, broken, kernel_warnings)
    assert set(failures) == {"irrigation with snow", "water budget"}


def test_evaporation_kept_by_open_water_is_told_from_other_water_errors(lake_run):
    """Only the evaporation of the water body itself is the known fault."""
    drawn, output, kernel_warnings = lake_run
    known = {"evaporation of open water with snow"}
    assert set(sweep.check_output(*lake_run)) == known
    noon = sweep._open_water_evaporation(output).argmax()
    for offset in (-0.01, 0.01, 2e-4):
        broken = _plant(output, "SUEWS", "Evap", offset, position=noon)
        failures = sweep.check_output(drawn, broken, kernel_warnings)
        assert set(failures) == known | {"water budget"}


def test_open_water_that_loses_its_evaporation_is_no_fault(lake_run):
    """The check stays quiet once the known fault is repaired."""
    drawn, output, kernel_warnings = lake_run
    repaired = output.copy()
    evaporated = sweep._open_water_evaporation(output)
    repaired["SUEWS", "StWater"] -= evaporated.cumsum()
    assert sweep.check_output(drawn, repaired, kernel_warnings) == {}


@pytest.mark.parametrize(("run", "error"), [("clean_run", 2e-6), ("snow_run", 2e-5)])
def test_small_water_error_in_every_step_is_reported(request, run, error):
    drawn, output, kernel_warnings = request.getfixturevalue(run)
    broken = output.copy()
    broken["SUEWS", "Evap"] += error
    failures = sweep.check_output(drawn, broken, kernel_warnings)
    assert set(failures) == {"water budget"}


def test_radiation_is_not_judged_where_the_temperature_ran_away(clean_run):
    drawn, output, kernel_warnings = clean_run
    broken = _plant(output, "SUEWS", "Lup", 1.0)
    broken = _plant(broken, "debug", "iter", sweep.MAX_ITERATIONS)
    assert sweep.check_output(drawn, broken, kernel_warnings) == {}
    broken = _plant(broken, "SUEWS", "QH", 1.0)
    assert set(sweep.check_output(drawn, broken, kernel_warnings)) == {"heat budget"}


def test_t2_warning_excuses_only_temperature_and_humidity(clean_run):
    drawn, output, _ = clean_run
    warned = _warnings(output, T2_WARNING, [-1])
    broken = _plant(output, "SUEWS", "T2", 300.0)
    assert sweep.check_output(drawn, broken, warned) == {}
    # not silent, but not hidden either
    assert "T2 as far as" in sweep.describe_doubtful(drawn, broken, warned)
    broken = _plant(output, "SUEWS", "U10", 100.0)
    assert set(sweep.check_output(drawn, broken, warned)) == {"U10 near forcing wind"}


def test_missing_number_of_passes_excuses_nothing(clean_run):
    drawn, output, kernel_warnings = clean_run
    broken = _plant(output, "SUEWS", "U10", 100.0)
    broken["debug", "iter"] = float("nan")
    failures = sweep.check_output(drawn, broken, kernel_warnings)
    assert set(failures) == {"U10 near forcing wind"}


def test_step_that_did_not_converge_is_not_a_silent_fault(clean_run):
    drawn, output, kernel_warnings = clean_run
    broken = _plant(output, "SUEWS", "U10", 100.0)
    warned = _warnings(output, sweep.NOT_CONVERGED, [-1])
    assert sweep.check_output(drawn, broken, warned) == {}
    broken["debug", "iter"] = float(sweep.MAX_ITERATIONS)
    assert sweep.check_output(drawn, broken, kernel_warnings) == {}
    doubtful = sweep.describe_doubtful(drawn, broken, kernel_warnings)
    assert "1080 of 1080 steps did not converge" in doubtful


def test_ordinary_run_is_not_called_doubtful(clean_run):
    assert not sweep.describe_doubtful(*clean_run)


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


@pytest.mark.parametrize(
    ("column", "offset", "check"),
    [
        ("RH2", -500.0, "RH2 within 0-100 %"),
        ("RH2", float("nan"), "RH2 within 0-100 %"),
        ("T2", float("nan"), "T2 near air temperature"),
    ],
)
def test_full_warning_log_hides_no_step_that_could_not_get_a_warning(
    clean_run, column, offset, check
):
    """SUEWS warns only when T2 is far from the air temperature."""
    drawn, output, _ = clean_run
    full = _warnings(output, "note", range(sweep.WARNING_LOG_SIZE))
    broken = _plant(output, "SUEWS", column, offset)
    failures = sweep.check_output(drawn, broken, full)
    assert set(failures) - {"no value is missing"} == {check}


def test_what_follows_from_a_runaway_storage_heat_flux_is_no_second_fault(snow_run):
    drawn, output, kernel_warnings = snow_run
    assert drawn.fractions[1] > 0
    broken = _plant(output, "debug", "QS_Bldgs", 5000.0, position=-20)
    broken = _plant(broken, "SUEWS", "T2", -300.0)
    found = {"building QS within range"}
    assert set(sweep.check_output(drawn, broken, kernel_warnings)) == found
    # Before the runaway, and for a missing value, the checks still count.
    early = _plant(broken, "SUEWS", "T2", -300.0, position=-30)
    late = _plant(broken, "SUEWS", "T2", float("nan"))
    for case in (early, late):
        failures = sweep.check_output(drawn, case, kernel_warnings)
        reported = set(failures) - {"no value is missing"}
        assert reported == found | {"T2 near air temperature"}


def _plant_storage_heat(output, days_of_wind, planted):
    """Give each day a wind between the buildings, and some steps a building QS."""
    broken = output.copy()
    days = broken.index.normalize()
    broken["RSL", "U_10"] = pd.Series(days_of_wind, days.unique()[:5])[days].to_numpy()
    for (day, time), value in planted.items():
        step = days.unique()[day] + pd.Timedelta(time)
        broken.loc[step, ("debug", "QS_Bldgs")] = value
    return broken


@pytest.mark.parametrize(
    ("days_of_wind", "time", "value", "check"),
    [
        ([0.02, 0.02, 1, 1, 1], "12h", 5000.0, "building QS in still air"),
        ([0.02, 0.02, 1, 1, 1], "12h", -5000.0, "building QS in still air"),
        ([0.02, 0.02, 1, 1, 1], "0h", 5000.0, "building QS in still air"),
        ([0.02, 0.02, 1, 1, 1], "23h", 5000.0, "building QS in still air"),
        ([0.04, 0.04, 1, 1, 1], "12h", 5000.0, "building QS within range"),
        # The mean still remembers a windy day before the last one.
        ([1, 0.02, 1, 1, 1], "12h", 5000.0, "building QS within range"),
        ([0.02, 1, 1, 1, 1], "0h", 5000.0, "building QS within range"),
        # It forgets faster than the mean since the start, here 0.0325 m s-1.
        ([0.05, 0.015, 0.02, 1, 1], "12h", 5000.0, "building QS in still air"),
        # Still air on the same day does not count yet.
        ([1, 1, 0.02, 1, 1], "23h", 5000.0, "building QS within range"),
        # DyOHM uses 0.1 m s-1 for no wind at all.
        ([0, 0, 0, 0, 0], "12h", 5000.0, "building QS within range"),
        ([1, float("nan"), 1, 1, 1], "12h", 5000.0, "building QS within range"),
        ([0.02, 0.02, 1, 1, 1], "12h", float("nan"), "building QS within range"),
        ([0.02, 0.02, 1, 1, 1], "12h", float("inf"), "building QS within range"),
    ],
)
def test_storage_heat_in_still_air_is_told_from_other_runaways(
    snow_run, days_of_wind, time, value, check
):
    """DyOHM takes a running mean of the wind between the buildings at midnight."""
    drawn, output, kernel_warnings = snow_run
    broken = _plant_storage_heat(output, days_of_wind, {(2, time): value})
    assert set(sweep.check_output(drawn, broken, kernel_warnings)) == {check}


def test_still_air_excuses_only_the_day_that_uses_it(snow_run):
    """On the first day DyOHM has no daily mean yet and uses fixed coefficients."""
    drawn, output, kernel_warnings = snow_run
    planted = {(0, "18h"): 5000.0, (1, "18h"): 6000.0, (3, "18h"): 7000.0}
    broken = _plant_storage_heat(output, [0.02, 1, 1, 1, 1], planted)
    failures = sweep.check_output(drawn, broken, kernel_warnings)
    assert set(failures) == {"building QS in still air", "building QS within range"}
    assert "(1 steps" in failures["building QS in still air"]
    assert "(2 steps" in failures["building QS within range"]


def test_dyohm_site_with_still_air_is_recognised():
    """The wind that the check reads is the one that DyOHM uses.

    Remove this test and the entry in ``KNOWN_FAULTS`` once #3194 is repaired.
    """
    result = sweep.check_seed(STILL_AIR_SEED)
    assert result.options["storage"] == "dyohm"
    assert set(result.failures) == {"building QS in still air"}


class RustPanic(BaseException):
    """What a panic of the bridge raises: not an ``Exception``."""


@pytest.mark.parametrize(
    ("radiation", "per_grid", "fails"),
    [("narp", 1000, True), ("spartacus", 1000, False), ("spartacus", 2000, True)],
)
def test_building_storage_heat_counts_walls_with_spartacus(
    clean_run, radiation, per_grid, fails
):
    drawn, output, kernel_warnings = clean_run
    share = 0.2
    options = {"radiation": radiation, "fractions": [0.8, share, 0, 0, 0, 0, 0]}
    drawn = dataclasses.replace(drawn, options={**drawn.options, **options})
    broken = output.copy()
    broken.loc[broken.index[-20], ("debug", "QS_Bldgs")] = per_grid / share
    failures = sweep.check_output(drawn, broken, kernel_warnings)
    assert ("building QS within range" in failures) == fails


def test_humidity_may_be_missing_only_in_impossible_cold(clean_run):
    drawn, output, kernel_warnings = clean_run
    missing = _plant(output, "SUEWS", "RH2", float("nan"))
    failures = sweep.check_output(drawn, missing, kernel_warnings)
    assert "no value is missing" in failures
    cold = _plant(missing, "SUEWS", "T2", -300.0)
    failures = sweep.check_output(drawn, cold, kernel_warnings)
    assert "no value is missing" not in failures
    assert "T2 near air temperature" in failures


@pytest.mark.parametrize("stopped", [RuntimeError, RustPanic])
def test_stopped_run_is_a_failure(monkeypatch, stopped):
    def stop(drawn):
        raise stopped("kernel stopped")

    monkeypatch.setattr(sweep, "run_configuration", stop)
    result = sweep.check_seed(CLEAN_SEED)
    assert result.seed == CLEAN_SEED
    assert result.failures == {"run stopped": f"{stopped.__name__}: kernel stopped"}


def test_run_that_ends_early_is_a_failure(monkeypatch, clean_run):
    _, output, kernel_warnings = clean_run
    short = (output.iloc[:500], kernel_warnings)
    monkeypatch.setattr(sweep, "run_configuration", lambda drawn: short)
    result = sweep.check_seed(CLEAN_SEED)
    assert result.failures == {"run stopped": "500 of 1152 steps in output"}


def test_error_of_the_check_itself_names_its_seed(monkeypatch):
    def refuse(seed, sample):
        raise KeyError("no such option")

    monkeypatch.setattr(sweep, "draw_configuration", refuse)
    result = sweep.check_seed(7)
    assert result.seed == 7
    assert result.failures == {"check stopped": "KeyError: 'no such option'"}
    assert sweep.known_issues(result.options, "check stopped") == []


@pytest.mark.parametrize(
    ("failures", "status"),
    [
        ({}, 0),
        ({"U10 in unstable air": "known"}, 0),
        ({"U10 in unstable air": "known", "heat budget": "new"}, 1),
    ],
)
def test_exit_status_tells_new_from_known_faults(monkeypatch, capsys, failures, status):
    result = sweep.SeedResult(7, {"weather": "calm"}, failures, "many steps")
    monkeypatch.setattr(sweep, "check_seeds", lambda seeds, jobs: iter([result]))
    assert sweep.main(["--seed", "7", "--count", "1"]) == status
    printed = capsys.readouterr().out
    assert "[doubtful] seed 7: many steps" in printed
    assert ("--seed 7 --count 1" in printed) == bool(status)


def _die_on_one_seed(seed):
    """Stand in for ``check_seed``: seed 2 kills its process."""
    if seed == 2:
        os._exit(1)
    return sweep.SeedResult(seed, {}, {})


def test_run_that_kills_its_process_is_named(monkeypatch):
    monkeypatch.setattr(sweep, "check_seed", _die_on_one_seed)
    results = {found.seed: found.failures for found in sweep.check_seeds([1, 2, 3], 2)}
    assert results == {1: {}, 2: {"run stopped": "the process of this run died"}, 3: {}}


def _die_once(seed):
    """Stand in for ``check_seed``: seed 2 kills its process the first time only."""
    marker = Path(os.environ["DIED_ONCE"])
    if seed == 2 and not marker.exists():
        marker.touch()
        os._exit(1)
    return sweep.SeedResult(seed, {}, {})


def test_process_that_dies_only_once_is_reported(monkeypatch, tmp_path):
    monkeypatch.setenv("DIED_ONCE", str(tmp_path / "died"))
    monkeypatch.setattr(sweep, "check_seed", _die_once)
    failures = [
        found.failures for found in sweep.check_seeds([1, 2, 3], 1) if found.failures
    ]
    assert len(failures) == 1
    assert "in none run alone" in failures[0]["run stopped"]


# For each known fault: a check, a configuration that its issue describes, and
# single changes that take the configuration out of it.
TOWN = [0.2, 0.8, 0.0, 0.0, 0.0, 0.0, 0.0]
SUBURB = [0.42, 0.58, 0.0, 0.0, 0.0, 0.0, 0.0]
LAKE = [0.1, 0.0, 0.0, 0.0, 0.4, 0.0, 0.5]
PLAIN = {
    "radiation": "narp",
    "storage": "ehc",
    "roughness": "fixed",
    "frontal_area": "observed",
    "fractions": SUBURB,
    "snow": False,
    "irrigated": False,
    "weather": "as is",
    "lowest_wind": 2.0,
}
KNOWN = [
    (
        3162,
        "irrigation with snow",
        {"snow": True, "irrigated": True, "fractions": TOWN},
        [{"snow": False}, {"irrigated": False}],
    ),
    (
        1927,
        "evaporation of open water with snow",
        {"snow": True, "irrigated": False, "fractions": LAKE},
        [{"snow": False}, {"fractions": TOWN}],
    ),
    (
        3194,
        "building QS within range",
        {"storage": "dyohm", "weather": "windy", "fractions": TOWN},
        [{"storage": "ohm"}, {"weather": "as is"}, {"fractions": LAKE}],
    ),
    (3194, "building QS in still air", {"storage": "dyohm"}, [{"storage": "ehc"}]),
    (
        3165,
        "run stopped",
        {
            "storage": "ehc",
            "roughness": "macdonald",
            "frontal_area": "modelled",
            "fractions": TOWN,
        },
        [{"roughness": "fixed"}, {"frontal_area": "observed"}, {"fractions": SUBURB}],
    ),
    (
        3230,
        "run stopped",
        {
            "storage": "stebbs",
            "roughness": "fixed",
            "fractions": SUBURB,
            "lowest_wind": 0.5,
        },
        [{"storage": "ehc"}, {"fractions": LAKE}, {"lowest_wind": 1.0}],
    ),
    (
        3230,
        "run stopped",
        {
            "storage": "stebbs",
            "roughness": "macdonald",
            "fractions": TOWN,
            "lowest_wind": 1.2,
        },
        [{"roughness": "fixed"}, {"fractions": SUBURB}, {"lowest_wind": 2.0}],
    ),
    (3195, "U10 in unstable air", {}, []),
    (3216, "RH2 with too much dew", {}, []),
]


def test_every_known_fault_has_a_case():
    assert {case[0] for case in KNOWN} == {fault.issue for fault in sweep.KNOWN_FAULTS}


@pytest.mark.parametrize(("issue", "check", "options", "changes"), KNOWN)
def test_known_fault_covers_only_what_its_issue_describes(
    issue, check, options, changes
):
    detail = "code 110: cal_Stab: non-finite sensible heat flux"
    options = {**PLAIN, **options}
    assert sweep.known_issues(options, check, detail) == [issue]
    assert sweep.known_issues(options, "heat budget", detail) == []
    for change in changes:
        assert sweep.known_issues({**options, **change}, check, detail) == []


@pytest.mark.parametrize("issue", [3165, 3230])
def test_known_stop_does_not_cover_another_stop(issue):
    _, check, options, _ = next(case for case in KNOWN if case[0] == issue)
    refused = sweep.known_issues({**PLAIN, **options}, check, "ValueError: refused")
    assert refused == []
