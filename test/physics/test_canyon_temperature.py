"""Checks of the output-only street-canyon temperature diagnostic.

The kernel module ``module_phys_canyon_temperature`` evaluates the frozen heated
street-canyon profile scheme of the RSL-scalar project. These tests

* compare it, through a small Fortran probe, with outputs of the Python
  reference adapter stored in ``test/fixtures/canyon_temperature/parity.json``
  (provenance in that file; regenerate with
  ``scripts/suews/gen_canyon_temperature.py``);
* reach every status code, including those decided on the SUEWS side
  (geometry from the plan and frontal area indices, the 2H anchor on the
  RSL profile);
* check that a full run feeds the kernel the RSL friction velocity, QH and
  the RSL temperature at 2H;
* run the model with the option off, on at the sample geometry and on at a
  supported geometry, and require every pre-existing output column to be
  bitwise identical across the three: the default is unchanged and the
  diagnostic never feeds back.
"""

from functools import cache
import json
import math
from pathlib import Path
import subprocess

from conftest import TIMESTEPS_PER_DAY, require_fortran_probe_toolchain
import numpy as np
import pytest

from supy.data_model.core import SUEWSConfig

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE", "C-OUTPUT"),
]

ROOT = Path(__file__).resolve().parents[2]
FIXTURE = json.loads(
    (ROOT / "test" / "fixtures" / "canyon_temperature" / "parity.json").read_text()
)
CODES = FIXTURE["status_codes"]
CANYON_COLUMNS = ["T2_canyon", "status_canyon", "B_canyon", "dT_canyon"]
MISSING = -999.0


@pytest.fixture(scope="module")
def probe(tmp_path_factory):
    """Compile the probe against the source-build physics library."""
    compiler, suews = require_fortran_probe_toolchain(
        "canyon temperature probe",
        libraries=("libsuewsphys.a", "libsuewsutil.a"),
        modules=(
            "module_phys_canyon_temperature.mod",
            "module_phys_canyon_temperature_data.mod",
        ),
    )
    executable = tmp_path_factory.mktemp("canyon_temperature") / "probe"
    compiled = subprocess.run(
        [
            compiler,
            str(ROOT / "test" / "fixtures" / "canyon_temperature_probe.f95"),
            "-I",
            str(suews / "mod"),
            "-L",
            str(suews / "lib"),
            "-lsuewsphys",
            "-lsuewsutil",
            "-fopenmp",
            "-o",
            str(executable),
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    assert compiled.returncode == 0, compiled.stderr

    def run(lines):
        result = subprocess.run(
            [str(executable)],
            input="\n".join(lines) + "\n",
            capture_output=True,
            text=True,
            check=False,
        )
        assert result.returncode == 0, result.stdout + result.stderr
        return [line.split() for line in result.stdout.splitlines()]

    return run


def _num(value):
    return (
        "nan"
        if value is None or (isinstance(value, float) and math.isnan(value))
        else repr(float(value))
    )


def _evaluate_line(inputs):
    keys = [
        "height_building",
        "aspect_ratio",
        "qh",
        "ustar",
        "temperature_anchor",
        "rho_cp",
        "height_target",
    ]
    return ["evaluate", " ".join(_num(inputs[k]) for k in keys)]


def _parse(fields):
    status = int(fields[0])
    return status, [float(v) for v in fields[1:]]


def _expect_missing(value):
    assert value == MISSING


def test_parity_with_the_python_reference(probe):
    """Every fixture case: same status, and the same T(2 m), B and dT."""
    cases = FIXTURE["cases"]
    lines = [line for case in cases for line in _evaluate_line(case["inputs"])]
    results = probe(lines)
    assert len(results) == len(cases)
    for case, fields in zip(cases, results):
        status, (temperature, buoyancy, delta) = _parse(fields)
        expected = case["expected"]
        assert status == expected["status_code"], case
        for value, name in [
            (temperature, "temperature_target"),
            (buoyancy, "buoyancy"),
            (delta, "delta_temperature"),
        ]:
            if expected[name] is None:
                _expect_missing(value)
            else:
                assert value == pytest.approx(expected[name], rel=1e-10, abs=1e-12), (
                    case,
                    name,
                )


def test_fixture_covers_aspect_ratios_off_the_sampled_nodes():
    """Interpolation in W/H is exercised, not only the four LES aspect ratios."""
    ok = [
        c["inputs"]["aspect_ratio"]
        for c in FIXTURE["cases"]
        if c["expected"]["status"] == "ok"
    ]
    assert any(w not in {0.5, 1.0, 1.5, 2.0} for w in ok)
    assert len(ok) >= 6


def _profile_lines(
    height, fraction, fai, z, t, ustar=0.4, qh=150.0, rho_cp=1206.0, target=2.0
):
    return [
        "profile",
        f"{height!r} {fraction!r} {fai!r} {len(z)} {ustar!r} {qh!r} {rho_cp!r} {target!r}",
        " ".join(map(repr, z)),
        " ".join(map(repr, t)),
    ]


def test_profile_anchor_matches_direct_evaluation(probe):
    """At 2H the profile route interpolates T and then equals the scheme."""
    height, fraction, fai = 20.0, 0.25, 0.5  # W/H = 1.5 exactly
    z = [20.0, 30.0, 50.0, 60.0]
    t = [25.0, 24.0, 22.0, 21.0]
    # 2H = 40 m: T = 23.0 by linear interpolation
    results = probe([
        *_profile_lines(height, fraction, fai, z, t),
        "evaluate",
        f"{height!r} 1.5 150.0 0.4 23.0 1206.0 2.0",
    ])
    via_profile, direct = (_parse(r) for r in results)
    assert via_profile[0] == CODES["ok"]
    assert via_profile == direct


@pytest.mark.parametrize(
    ("fraction", "fai", "expected"),
    [
        (0.4, 0.4, 1.5),
        (0.0, 0.5, 2.0),
        (0.4, 0.0, None),
        (1.0, 0.3, None),
        (-0.1, 0.3, None),
        (float("nan"), 0.3, None),
    ],
)
def test_aspect_ratio_from_plan_and_frontal_area(probe, fraction, fai, expected):
    (fields,) = probe(["aspect", f"{_num(fraction)} {_num(fai)}"])
    value = float(fields[0])
    if expected is None:
        assert math.isnan(value)
    else:
        assert value == pytest.approx(expected, rel=1e-15)


def test_every_status_code_is_reachable(probe):
    """Each code 0-9 from a minimal input; outputs missing where the code says so."""
    z = [20.0, 30.0, 50.0, 60.0]
    t = [25.0, 24.0, 22.0, 21.0]
    requests = {
        "ok": _profile_lines(20.0, 0.4, 0.4, z, t),
        "invalid_input": _profile_lines(
            20.0, 0.4, 0.4, z, [25.0, float("nan"), 22.0, 21.0]
        ),
        "invalid_geometry": _profile_lines(20.0, 0.4, 0.0, z, t),
        "geometry_outside_support": _profile_lines(20.0, 0.38, 0.11, z, t),
        "anchor_outside_profile": _profile_lines(40.0, 0.4, 0.4, z, t),
        "nonpositive_ustar": _profile_lines(20.0, 0.4, 0.4, z, t, ustar=0.0),
        "nonpositive_flux": _profile_lines(20.0, 0.4, 0.4, z, t, qh=0.0),
        "flux_below_support": _profile_lines(20.0, 0.4, 0.4, z, t, qh=1e-3),
        "flux_above_support": _profile_lines(20.0, 0.4, 0.4, z, t, ustar=0.1, qh=800.0),
        "ok_with_unsupported_target_heights": _profile_lines(
            20.0, 0.4, 0.4, z, t, target=70.0
        ),
    }
    names = list(requests)
    results = probe([line for name in names for line in requests[name]])
    seen = {}
    for name, fields in zip(names, results):
        status, (temperature, buoyancy, delta) = _parse(fields)
        assert status == CODES[name], name
        seen[status] = name
        if status == CODES["ok"]:
            assert MISSING not in {temperature, buoyancy, delta}
        elif status == CODES["ok_with_unsupported_target_heights"]:
            _expect_missing(temperature)
            assert buoyancy > 0 and delta > 0
        else:
            for value in (temperature, buoyancy, delta):
                _expect_missing(value)
    assert sorted(seen) == list(range(10))


# ---------------------------------------------------------------------------
# Full model runs
# ---------------------------------------------------------------------------

N_STEPS = 3 * TIMESTEPS_PER_DAY


def _set_option(cfg, on, geometry=None):
    cfg["model"]["physics"].pop("control_canyon_temperature", None)
    if on is not None:
        cfg["model"]["physics"]["control_canyon_temperature"] = on
    if geometry is not None:
        bldgs = cfg["sites"][0]["properties"]["land_cover"]["bldgs"]
        bldgs["bldgh"] = {"value": geometry["bldgh"]}
        bldgs["faibldg"] = {"value": geometry["faibldg"]}


# Supported geometry: W/H = (1 - 0.38)/0.4 = 1.55 and 2H = 30 m below the
# 40 m forcing height. The sample itself has W/H = 5.6 and 2H = 44 m.
SUPPORTED = {"bldgh": 15.0, "faibldg": 0.4}
SUPPORTED_FRACTION = 0.38  # building plan fraction of the short sample


@pytest.fixture(scope="module")
def canyon_runs(short_sample_sim):
    """Read-only grid-1 outputs of short runs; consumers must not mutate them."""

    @cache
    def completed(on, supported):
        sim = short_sample_sim()
        if on is not None or supported:
            # the default run keeps the shipped YAML, where the option is absent
            cfg = sim.config.model_dump(mode="json")
            _set_option(cfg, on, SUPPORTED if supported else None)
            sim.update_config(SUEWSConfig.from_dict(cfg), auto_load_forcing=False)
        sim.update_forcing(sim.forcing.df.iloc[:N_STEPS])
        index = sim.forcing.df.index
        output = sim.run(start_date=index[0], end_date=index[-1], n_jobs=1)
        return output.df.xs(1, level="grid")

    return completed


def _without_canyon(df):
    return df.drop(columns=[("RSL", c) for c in CANYON_COLUMNS])


def test_default_leaves_the_canyon_columns_missing(canyon_runs):
    df = canyon_runs(None, False)
    assert df["RSL"][CANYON_COLUMNS].isna().all().all()
    explicit_off = canyon_runs(False, False)
    assert explicit_off.equals(df)


@pytest.mark.parametrize("supported", [False, True])
def test_diagnostic_never_changes_other_outputs(canyon_runs, supported):
    """Every pre-existing column is bitwise identical with the option on.

    Runs at the supported geometry change bldgh and faibldg, so they are
    compared with an option-off run at the same geometry.
    """
    reference = _without_canyon(canyon_runs(None, supported))
    on = _without_canyon(canyon_runs(True, supported))
    assert list(on.columns) == list(reference.columns)
    np.testing.assert_array_equal(on.to_numpy(), reference.to_numpy())


def test_sample_geometry_is_reported_outside_support(canyon_runs):
    rsl = canyon_runs(True, False)["RSL"]
    assert (rsl["status_canyon"] == CODES["geometry_outside_support"]).all()
    assert rsl[["T2_canyon", "B_canyon", "dT_canyon"]].isna().all().all()


def _direct_evaluation_lines(rsl, qh):
    """Probe requests for the steps whose kernel inputs the outputs determine.

    Under the RSL branch with UStar_RSL >= 0.15 m s-1, UStar_heat equals
    UStar_RSL and theta* = QH/(rho cp u*) = -TStar_RSL, so rho cp is recovered
    from the outputs; T(2H) is read from the RSL temperature profile.
    """
    height = SUPPORTED["bldgh"]
    aspect = (1.0 - SUPPORTED_FRACTION) / SUPPORTED["faibldg"]
    z_anchor = FIXTURE["constants"]["z_over_h_anchor"] * height
    checked = rsl["status_canyon"] == CODES["ok"]
    checked &= (rsl["flag_RSL"] == 1) & (rsl["UStar_RSL"] >= 0.15)
    checked &= rsl["UStar_heat"] == rsl["UStar_RSL"]
    lines = []
    for stamp, row in rsl[checked].iterrows():
        z = [row[f"z_{i}"] for i in range(1, 31)]
        t = [row[f"T_{i}"] for i in range(1, 31)]
        rho_cp = qh.loc[stamp] / (-row["TStar_RSL"] * row["UStar_RSL"])
        inputs = [height, aspect, qh.loc[stamp], row["UStar_RSL"]]
        inputs += [np.interp(z_anchor, z, t), rho_cp, 2.0]
        lines += ["evaluate", " ".join(repr(float(v)) for v in inputs)]
    return rsl[checked], lines


def test_supported_geometry_is_anchored_on_the_rsl_profile(canyon_runs, probe):
    """Where the scheme runs, it equals the kernel fed the RSL u*, QH and T(2H)."""
    df = canyon_runs(True, True)
    rsl, qh = df["RSL"], df["SUEWS"]["QH"]
    status = rsl["status_canyon"]
    assert status.notna().all()
    assert set(status.unique()) <= set(CODES.values())
    ok = status == CODES["ok"]
    assert ok.sum() > 0
    assert rsl.loc[ok, "T2_canyon"].notna().all()
    assert rsl.loc[~ok, "T2_canyon"].isna().all()
    # a non-positive QH is the only reason left once geometry and anchor pass
    assert (status[qh <= 0] == CODES["nonpositive_flux"]).all()

    rows, lines = _direct_evaluation_lines(rsl, qh)
    assert len(rows) > 0
    for (_, row), fields in zip(rows.iterrows(), probe(lines)):
        code, (temperature, buoyancy, delta) = _parse(fields)
        assert code == CODES["ok"]
        assert row["T2_canyon"] == pytest.approx(temperature, rel=1e-9)
        assert row["B_canyon"] == pytest.approx(buoyancy, rel=1e-9)
        assert row["dT_canyon"] == pytest.approx(delta, rel=1e-9)
