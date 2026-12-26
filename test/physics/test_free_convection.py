"""Free-convection and minimum velocity scales in the aerodynamic resistance.

On every step r_a uses an effective wind in place of U, so every part of
r_a, the interfacial part ln(z0m/z0v)/(k u*) included, scales by U/U_e. U_e
adds the minimum velocity scale W_MIN in quadrature to U on every stability
branch of resistance method 2, the neutral equation (zero (z-d)/L, or u* = 0, with L non-zero) included (#1979);
on the unstable branch the larger of W_MIN and the free-convection velocity
w_f = (g/T H zzd)**(1/3) from the pass heat flux takes its place:
U_e = sqrt(U**2 + MAX(W_MIN, w_f)**2). The stable resistance does not see
w_f. With the same W_MIN on both sides, r_a is continuous where (z-d)/L
changes sign whenever w_f <= W_MIN, and at fixed wind and roughness W_MIN
introduces no additional stable-side dip; a retained w_f above W_MIN can still make r_a differ across the sign
change. The routine does not modify u*. Between outer passes w_f is under-relaxed with
the (z-d)/L rule. The previous pass's value is a local of the timestep
call that owns the outer loop, reset to zero at the start of every timestep:
it is never in a saved local, a module variable or the carried state, so
grids run together give the same output as each grid alone.
"""

import copy
import gzip
from importlib import import_module
import json
import os
from pathlib import Path
import shutil
import subprocess

import numpy as np
import pytest

import supy

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE", "C-ISOLATION"),
]

_run_rust = import_module("supy._run_rust")

GRAV = float(np.float32(9.80665))  # single-precision literal in the Fortran
C2K = 273.15  # defining Celsius-to-Kelvin offset [K]
K2 = float(np.float32(0.16))  # single-precision literal in the Fortran
PASS_RELAX = 0.3  # relax_pass factor at the start of a timestep
PASS_RELAX_SHRINK = 0.7  # applied each time the change turns round
MAX_OUTER_PASSES = 60  # max_iter_default in the driver
RA_FLOOR = 10.0  # retained lower limit [s m-1]
W_MIN = 0.1  # minimum velocity scale, every step [m s-1] (#1979)
U_FLOOR = 0.01  # AVU1_use lower limit in AerodynamicResistance [m s-1]
ROUNDOFF_RTOL = 1e-12

# A rough urban site (the sample's geometry, rounded).
ZZD, Z0M, VEG_FRACTION = 25.8, 1.9, 0.3
ROUGH_LEN_HEAT_METHOD = 2  # Kawai et al. (2007), the sample's setting

PROBE = """program probe
use module_phys_resist, only: AerodynamicResistance
use module_phys_atmmoiststab, only: free_convection_velocity, relax_free_convection, dts_pass_damping, &
                                    stab_psi_mom, stab_psi_heat
use module_ctrl_type, only: SUEWS_STATE
use module_ctrl_const_datain, only: SuppressWarnings
implicit none
integer :: mode, n, i, meth, rlh
real(kind(1d0)) :: a, b, c, d, e, f, g, ra, z0v, psim, psih
type(SUEWS_STATE) :: state
type(dts_pass_damping) :: damping
SuppressWarnings = 0
read(*, *) mode, n
do i = 1, n
  if (mode == 1) then
    ! kinematic heat flux, air temperature, zzd
    read(*, *) a, b, c
    write(*, '(ES26.17E3)') free_convection_velocity(a, b, c)
  else if (mode == 2) then
    ! previous w_f, new w_f, pass number, relaxation flag (1 or 0)
    read(*, *) a, b, c, d
    ! pass 1 starts a new timestep
    if (nint(c) == 1) damping = dts_pass_damping()
    call relax_free_convection(a, b, nint(c), d > 0.5d0, damping, e)
    write(*, '(ES26.17E3)') e
  else
    ! zzd, z0m, U, L, u*, w_f, VegFraction, stability method, roughness-length method
    read(*, *) a, b, c, d, e, f, g, meth, rlh
    call AerodynamicResistance(a, b, c, a/d, e, f, g, 2, meth, rlh, ra, z0v, state)
    psim = stab_psi_mom(meth, a/d) - stab_psi_mom(meth, b/d)
    psih = stab_psi_heat(meth, a/d) - stab_psi_heat(meth, z0v/d)
    write(*, '(4ES26.17E3)') ra, z0v, psim, psih
  end if
end do
end program
"""


def _probe_unavailable(reason):
    if os.environ.get("SUEWS_REQUIRE_FORTRAN_PROBES") == "1":
        pytest.fail(reason)
    pytest.skip(reason)


@pytest.fixture(scope="module")
def probe(tmp_path_factory):
    """Compile a probe against the source-build libraries; no copied physics."""
    compiler = shutil.which("gfortran")
    suews = Path(__file__).resolve().parents[2] / "src" / "suews"
    if compiler is None or not (suews / "lib" / "libsuewsphys.a").exists():
        _probe_unavailable(
            "Native probe needs gfortran and source-build libraries; run tests cover wheels"
        )
    try:
        with gzip.open(suews / "mod" / "module_phys_resist.mod", "rb") as stream:
            is_gnu = stream.readline().startswith(b"GFORTRAN")
    except (gzip.BadGzipFile, FileNotFoundError):
        is_gnu = False
    if not is_gnu:
        _probe_unavailable("Native probe needs GNU Fortran module files")
    directory = tmp_path_factory.mktemp("free_convection_probe")
    source = directory / "probe.f95"
    source.write_text(PROBE, encoding="ascii")
    executable = directory / "probe"
    compiled = subprocess.run(
        [
            compiler,
            str(source),
            "-I",
            str(suews / "mod"),
            "-L",
            str(suews / "lib"),
            "-lsuewsphys",
            "-lsuewsutil",
            "-lspartacus",
            "-fopenmp",
            "-o",
            str(executable),
        ],
        check=False,
        capture_output=True,
        text=True,
    )
    assert compiled.returncode == 0, compiled.stderr

    def run(mode, rows):
        lines = [f"{mode} {len(rows)}"]
        for row in rows:
            lines.append(
                " ".join(str(v) if isinstance(v, int) else repr(float(v)) for v in row)
            )
        result = subprocess.run(
            [str(executable)],
            input="\n".join(lines) + "\n",
            check=True,
            capture_output=True,
            text=True,
        )
        values = np.array([float(v) for v in result.stdout.split()])
        return values if mode != 3 else values.reshape(-1, 4)

    return run


def _resistance_cases(z_over_l, w_f, method, winds=(0.3, 0.8, 1.5)):
    """Rows for probe mode 3 over wind speeds; u* from the log profile."""
    rows = []
    for wind in winds:
        ustar = 0.4 * wind / np.log(ZZD / Z0M)
        for zl in z_over_l:
            for wf in w_f:
                rows.append([
                    ZZD,
                    Z0M,
                    wind,
                    ZZD / zl,
                    ustar,
                    wf,
                    VEG_FRACTION,
                    method,
                    ROUGH_LEN_HEAT_METHOD,
                ])
    return np.array(rows, dtype=object)


def _pr_resistance(rows, out):
    """The resistance without any velocity scale, from the probe's z0v and psi."""
    wind = rows[:, 2].astype(float)
    z0v, psim, psih = out[:, 1], out[:, 2], out[:, 3]
    return (np.log(ZZD / Z0M) - psim) * (np.log(ZZD / z0v) - psih) / (K2 * wind)


def _velocity_factor(rows):
    """U/U_e, U floored as in the Fortran: U_e**2 = U**2 + W_MIN**2, with
    MAX(W_MIN, w_f) in place of W_MIN on unstable rows that do not take the
    neutral equation."""
    wind = np.maximum(rows[:, 2].astype(float), U_FLOOR)
    z_over_l = rows[:, 0].astype(float) / rows[:, 3].astype(float)
    w_f = rows[:, 5].astype(float)
    ustar = rows[:, 4].astype(float)
    unstable = (z_over_l < 0) & (w_f > 0) & (ustar != 0)
    wind_eff2 = wind**2 + W_MIN**2
    wind_eff2 = np.where(unstable, wind**2 + np.maximum(W_MIN, w_f) ** 2, wind_eff2)
    return wind / np.sqrt(wind_eff2)


@pytest.mark.parametrize("method", [2, 3, 4])
def test_zero_free_convection_leaves_the_minimum_velocity_scale(probe, method):
    # ARRANGE: unstable (z-d)/L, including the near-neutral -1e-12
    rows = _resistance_cases([-2.0, -0.5, -0.05, -1e-12], [0.0], method)

    # ACT
    out = probe(3, rows)

    # ASSERT: with w_f = 0 the unstable resistance scales by
    # U/sqrt(U**2 + W_MIN**2) only
    assert out[:, 0].min() > RA_FLOOR
    expected = _pr_resistance(rows, out) * _velocity_factor(rows)
    np.testing.assert_allclose(out[:, 0], expected, rtol=ROUNDOFF_RTOL, atol=0)
    wind = rows[:, 2].astype(float)
    np.testing.assert_allclose(
        _velocity_factor(rows), wind / np.sqrt(wind**2 + W_MIN**2), rtol=0, atol=0
    )


@pytest.mark.parametrize("method", [2, 3, 4])
def test_stable_resistance_uses_the_minimum_velocity_scale(probe, method):
    # ARRANGE: stable (z-d)/L from the near-neutral +1e-12 to the 0.5 clip,
    # with and without a (stale) w_f, which the stable branch must ignore
    rows = _resistance_cases(
        [1e-12, 1e-3, 0.05, 0.1, 0.5], [0.0, 0.05, 0.3, 1.0], method
    )

    # ACT
    out = probe(3, rows)

    # ASSERT: the whole resistance scales by U/sqrt(U**2 + W_MIN**2)
    expected = _pr_resistance(rows, out) * _velocity_factor(rows)
    np.testing.assert_allclose(
        out[:, 0], np.maximum(expected, RA_FLOOR), rtol=ROUNDOFF_RTOL, atol=0
    )


@pytest.mark.parametrize("method", [2, 3, 4])
def test_zero_friction_velocity_takes_the_neutral_equation(probe, method):
    """u* = 0 with a finite, positive or negative L selects the neutral
    equation, which takes W_MIN but never w_f, whatever (z-d)/L the caller
    passed. L = 0 is not tested: the stability functions divide by L before
    that test, so the routine requires a non-zero L."""
    # ARRANGE: u* = 0 selects the neutral equation, on both sides of neutral,
    # with a w_f that must be ignored, below and above W_MIN
    rows = _resistance_cases(
        [-0.5, -1e-12, 1e-12, 0.05, 0.1, 0.5], [0.0, 0.05, 0.3, 1.0], method
    )
    rows[:, 4] = 0.0

    # ACT
    out = probe(3, rows)

    # ASSERT: ln(zzd/z0m) ln(zzd/z0v)/(k**2 U) times U/sqrt(U**2 + W_MIN**2)
    wind = rows[:, 2].astype(float)
    neutral = np.log(ZZD / Z0M) * np.log(ZZD / out[:, 1]) / (K2 * wind)
    neutral = neutral * _velocity_factor(rows)
    np.testing.assert_allclose(
        out[:, 0], np.maximum(neutral, RA_FLOOR), rtol=ROUNDOFF_RTOL, atol=0
    )


@pytest.mark.parametrize("method", [2, 3, 4])
def test_calm_stable_resistance_is_finite_and_bounded(probe, method):
    """At the stable clip and the wind floor, r_a without the minimum
    velocity scale grows as 1/U (thousands of s m-1 here); with it r_a is
    finite and below the wind-independent calm limit, the stable expression
    times U/W_MIN."""
    # ARRANGE: the 0.5 clip at the wind floor and just above it
    rows = _resistance_cases([0.5], [0.0], method, winds=(U_FLOOR, 0.05))

    # ACT
    out = probe(3, rows)
    ra = out[:, 0]

    # ASSERT
    assert np.all(np.isfinite(ra))
    uncapped = _pr_resistance(rows, out)
    calm_limit = uncapped * rows[:, 2].astype(float) / W_MIN
    assert np.all(ra <= calm_limit * (1 + ROUNDOFF_RTOL))
    # at the wind floor the scale cuts r_a by U_e/U, about ten-fold
    assert ra[0] < uncapped[0] / 8


@pytest.mark.parametrize("method", [2, 3, 4])
def test_stable_resistance_is_continuous_in_wind_and_stability(probe, method):
    """Within the stable branch r_a varies smoothly with U and (z-d)/L: no
    neighbouring pair on fine geometric sweeps differs by more than the
    smooth function itself allows (a few per cent per step)."""
    # ARRANGE: 200-point sweeps in U at (z-d)/L = 0.1, and in (z-d)/L at
    # U = 0.5 from just above the neutral limit to the clip
    winds = np.geomspace(U_FLOOR, 3.0, 200)
    by_wind = _resistance_cases([0.1], [0.0], method, winds=tuple(winds))
    by_zl = _resistance_cases(
        list(np.geomspace(2e-4, 0.5, 200)), [0.0], method, winds=(0.5,)
    )

    # ACT / ASSERT
    for rows in (by_wind, by_zl):
        ra = probe(3, rows)[:, 0]
        assert np.all(np.isfinite(ra))
        step = np.abs(np.diff(np.log(ra)))
        assert step.max() < 0.05


@pytest.mark.parametrize("method", [2, 3, 4])
def test_resistance_is_continuous_across_neutral_as_free_convection_vanishes(
    probe, method
):
    """Whenever w_f <= W_MIN (w_f = 0, 1e-9, 0.05 or W_MIN here), with the same W_MIN
    on both sides, r_a is continuous where (z-d)/L changes sign, at every wind
    down to the floor. A stable-only W_MIN would change r_a there by U_e/U,
    about ten-fold at the wind floor (#1979). A retained w_f above W_MIN is
    covered by the test below."""
    # ARRANGE: (z-d)/L = -+1e-12, where every psi is zero, and -+1e-6, at
    # w_f = 0, a vanishing w_f and a w_f below W_MIN, down to the wind floor
    winds = (U_FLOOR, 0.05, 0.3, 1.5)
    ra = {}
    for zl in (1e-12, 1e-6):
        w_f = [0.0, 1e-9, 0.05, W_MIN]
        unstable = _resistance_cases([-zl], w_f, method, winds=winds)
        stable = _resistance_cases([zl], w_f, method, winds=winds)

        # ACT
        ra[zl] = (probe(3, unstable)[:, 0], probe(3, stable)[:, 0])

    # ASSERT: equal at +-1e-12; within a part in 1e5 at +-1e-6, where psi is
    # at most of order 1e-5
    for zl, rtol in ((1e-12, 1e-9), (1e-6, 1e-5)):
        ra_unstable, ra_stable = ra[zl]
        assert ra_stable.min() > RA_FLOOR
        np.testing.assert_allclose(ra_unstable / ra_stable, 1.0, rtol=rtol, atol=0)


@pytest.mark.parametrize("method", [2, 3, 4])
def test_minimum_velocity_scale_adds_no_stable_dip_at_fixed_inputs(probe, method):
    """At fixed wind, u* and roughness, W_MIN introduces no additional dip on
    the stable side (#1979): the factor U/U_e does not depend on (z-d)/L, so
    each relative step of stable r_a in (z-d)/L equals that of the resistance
    without any velocity scale. That resistance has small falls of its own
    (a few parts in 1e4, where the psi switch at |(z-d)/L| = 1e-4 acts on the
    roughness-height terms), which W_MIN neither adds to nor removes. The
    driver recomputes u* (and hence z0v) from the accepted stability, which
    this fixed-input check does not cover."""
    # ARRANGE: (z-d)/L from just above neutral to the clip, at winds from the
    # floor upwards
    z_over_l = list(np.geomspace(1e-9, 0.5, 400))
    winds = (U_FLOOR, 0.05, 0.3, 1.0, 4.0)
    rows = _resistance_cases(z_over_l, [0.0], method, winds=winds)

    # ACT
    out = probe(3, rows)
    ra = out[:, 0].reshape(len(winds), -1)
    ra_plain = _pr_resistance(rows, out).reshape(len(winds), -1)

    # ASSERT: the same relative steps as without W_MIN, and the full factor
    # at every stability
    step = np.diff(ra, axis=1) / ra[:, :-1]
    step_plain = np.diff(ra_plain, axis=1) / ra_plain[:, :-1]
    np.testing.assert_allclose(step, step_plain, rtol=0, atol=1e-10)
    np.testing.assert_allclose(
        out[:, 0],
        _pr_resistance(rows, out) * _velocity_factor(rows),
        rtol=ROUNDOFF_RTOL,
        atol=0,
    )


@pytest.mark.parametrize("method", [2, 3, 4])
def test_retained_free_convection_still_differs_across_neutral(probe, method):
    """Documents existing (#1956) behaviour, not a requirement of #1979: the
    outer iteration relaxes w_f separately from (z-d)/L, so a pass can reach
    (z-d)/L near zero with a non-zero w_f retained. Just below neutral r_a
    then takes MAX(W_MIN, w_f); just above it takes W_MIN only. The two
    differ by sqrt(U**2 + W_MIN**2)/sqrt(U**2 + w_f**2) when w_f > W_MIN,
    about 0.37 at U = 0.3 and w_f = 0.8 m s-1, and not at all below W_MIN."""
    # ARRANGE: (z-d)/L = -+1e-12, where every psi is zero, with w_f retained
    winds = (0.3, 1.5)
    retained_wf = 0.8
    unstable = _resistance_cases([-1e-12], [retained_wf], method, winds=winds)
    stable = _resistance_cases([1e-12], [retained_wf], method, winds=winds)

    # ACT
    ra_unstable = probe(3, unstable)[:, 0]
    ra_stable = probe(3, stable)[:, 0]

    # ASSERT
    wind = np.array(winds)
    expected = np.sqrt(wind**2 + W_MIN**2) / np.sqrt(wind**2 + retained_wf**2)
    assert ra_stable.min() > RA_FLOOR
    np.testing.assert_allclose(ra_unstable / ra_stable, expected, rtol=1e-9, atol=0)
    assert ra_unstable[0] / ra_stable[0] < 0.9


@pytest.mark.parametrize("method", [2, 3, 4])
def test_free_convection_term_follows_its_equation(probe, method):
    # ARRANGE
    rows = _resistance_cases([-2.0, -0.5, -0.05], [1e-9, 0.05, 0.3, 1.0], method)

    # ACT
    out = probe(3, rows)

    # ASSERT: the whole resistance scales by U/U_e with
    # U_e = sqrt(U**2 + MAX(W_MIN, w_f)**2), and z0v keeps the original u*
    expected = _pr_resistance(rows, out) * _velocity_factor(rows)
    np.testing.assert_allclose(
        out[:, 0], np.maximum(expected, RA_FLOOR), rtol=ROUNDOFF_RTOL, atol=0
    )


@pytest.mark.parametrize("method", [2, 3, 4])
def test_free_convection_lowers_unstable_resistance_only_above_minimum(
    probe, method
):
    # ARRANGE: w_f increasing within each (wind, (z-d)/L) block, through
    # W_MIN and its one-sided neighbours
    w_f = [0.0, 1e-9, 0.02, 0.05, W_MIN * (1 - 1e-6), W_MIN, W_MIN * (1 + 1e-6), 1.0]
    rows = _resistance_cases([-2.0, -0.5, -0.05, -1e-12], w_f, method)

    # ACT
    ra = probe(3, rows)[:, 0].reshape(-1, len(w_f))

    # ASSERT: never above the resistance without it, non-increasing in w_f,
    # and unchanged while w_f <= W_MIN; the tolerance admits round-off only
    roundoff = 1e-14 * ra[:, :1]
    assert np.all(ra <= ra[:, :1] + roundoff)
    assert np.all(np.diff(ra, axis=1) <= roundoff)
    np.testing.assert_allclose(ra[:, 1], ra[:, 0], rtol=1e-14, atol=0)
    above_floor = ra[:, 7] > RA_FLOOR
    assert above_floor.sum() >= len(ra) // 2
    assert np.all(ra[above_floor, 7] < ra[above_floor, 0])
    # up to and at W_MIN, w_f leaves the resistance unchanged
    np.testing.assert_array_equal(ra[:, 1:6], np.repeat(ra[:, :1], 5, axis=1))
    # just above W_MIN r_a falls continuously, by about one part in 1e6 at
    # most: a slope break, not a jump
    near = ra[:, 6] > RA_FLOOR
    assert near.sum() >= len(ra) // 2
    step = (ra[near, 5] - ra[near, 6]) / ra[near, 5]
    assert np.all(step > 0) and np.all(step < 1.1e-6)


@pytest.mark.parametrize("method", [2, 3, 4])
def test_stable_and_neutral_resistance_ignore_free_convection(probe, method):
    """w_f never acts on the stable side or in the neutral equation, which
    take W_MIN only (tested above)."""
    # ARRANGE: stable (z-d)/L, and the neutral equation (u* = 0)
    w_f = [0.0, 0.05, 0.3, 1.0]
    stable = _resistance_cases([1e-12, 0.1, 0.5], w_f, method)
    neutral = stable.copy()
    neutral[:, 4] = 0.0

    # ACT / ASSERT: bit-identical whatever w_f is
    for rows in (stable, neutral):
        ra = probe(3, rows)[:, 0].reshape(-1, len(w_f))
        np.testing.assert_array_equal(ra, np.repeat(ra[:, :1], len(w_f), axis=1))


def test_free_convection_velocity(probe):
    # ARRANGE: kinematic heat flux [K m s-1], air temperature [degC], zzd [m]
    rows = np.array([
        [0.1, 20.0, 25.8],
        [0.002, 5.0, 10.0],
        [0.3, 35.0, 40.0],
        [0.0, 20.0, 25.8],
        [-0.05, 20.0, 25.8],
    ])

    # ACT
    w_f = probe(1, rows)

    # ASSERT: (g/T H zzd)**(1/3) for upward flux, zero otherwise
    expected = np.cbrt(
        np.maximum(0.0, GRAV / (rows[:, 1] + C2K) * rows[:, 0] * rows[:, 2])
    )
    np.testing.assert_allclose(w_f, expected, rtol=ROUNDOFF_RTOL, atol=0)
    np.testing.assert_array_equal(w_f[3:], [0.0, 0.0])


def test_relaxed_free_convection_follows_the_stability_rule(probe):
    # ARRANGE: a unit step up on passes 1 to 30, then down, then up again
    passes = np.arange(1, MAX_OUTER_PASSES + 1, dtype=float)
    down = (passes > 30) & (passes <= 40)
    previous, new = np.where(down, 1.0, 0.0), np.where(down, 0.0, 1.0)
    relaxed = np.column_stack([previous, new, passes, np.ones_like(passes)])
    unrelaxed = relaxed.copy()
    unrelaxed[:, 3] = 0.0

    # ACT
    w_f = probe(2, relaxed)
    w_f_unrelaxed = probe(2, unrelaxed)

    # ASSERT: pass 1 and the undamped call take the new value; later passes move
    # by the full factor, which shrinks once each time the change turns round
    turns = np.where(passes > 40, 2, np.where(passes > 30, 1, 0))
    factor = np.where(passes == 1, 1.0, PASS_RELAX * PASS_RELAX_SHRINK**turns)
    np.testing.assert_allclose(w_f, previous + factor * (new - previous), rtol=1e-14, atol=0)
    np.testing.assert_array_equal(w_f_unrelaxed, new)


def test_relaxed_free_convection_keeps_fixed_points(probe):
    # ARRANGE: previous and new values in both directions, and an equal pair
    rows = np.array(
        [[0.4, 0.1, 2, 1], [0.1, 0.4, 5, 1], [0.25, 0.25, 30, 1], [0.0, 0.7, 12, 1]],
        dtype=float,
    )

    # ACT
    out = probe(2, rows)

    # ASSERT
    np.testing.assert_array_equal(out[2], 0.25)
    assert np.all(out >= np.minimum(rows[:, 0], rows[:, 1]))
    assert np.all(out <= np.maximum(rows[:, 0], rows[:, 1]))


# --- model level ------------------------------------------------------------

LEAK_STEPS = 288 * 7  # one week at the sample 5-minute timestep
# Measurement heights that make the grids differ, so a grid reading another
# grid's w_f would depart from its own run.
LEAK_GRID_Z = [40.0, 45.0, 50.0, 55.0]
LEAK_REPEATS = 5


@pytest.fixture(scope="module")
def leak_inputs():
    sim = supy.SUEWSSimulation.from_sample_data()
    df_forcing = sim._df_forcing.iloc[:LEAK_STEPS]
    return {
        "rust": _run_rust._check_rust_available(),
        "config_dict": _run_rust._engine_document(sim.config),
        "forcing_flat": _run_rust
        ._prepare_forcing_block(df_forcing)
        .ravel(order="C")
        .tolist(),
        "len_sim": len(df_forcing),
    }


def _grid_config(config_dict, gridiv, z):
    site = copy.deepcopy(config_dict["sites"][0])
    site["gridiv"] = gridiv
    site["properties"]["z"] = {"value": z}
    grid_dict = dict(config_dict)
    grid_dict["sites"] = [site]
    return json.dumps(grid_dict)


def _run_grids(inputs, grids, max_workers):
    """Run (gridiv, z) grids together; output blocks keyed by grid id."""
    configs = [_grid_config(inputs["config_dict"], gridiv, z) for gridiv, z in grids]
    results = inputs["rust"].run_suews_multi(
        configs, inputs["forcing_flat"], inputs["len_sim"], max_workers
    )
    # each result starts with the grid's position in the input list
    return {grids[result[0]][0]: bytes(result[1]) for result in results}


@pytest.mark.medium
def test_free_convection_carry_does_not_leak_between_grids(leak_inputs):
    """Each grid in a run of four, in parallel and serially and in either
    order, gives the output of that grid run alone: the previous-pass w_f is
    local to each grid's timestep call, so no grid can read another's."""
    # ARRANGE: every grid on its own
    grids = list(enumerate(LEAK_GRID_Z, start=1))
    alone = {}
    for grid in grids:
        alone.update(_run_grids(leak_inputs, [grid], max_workers=1))
    assert len(set(alone.values())) == len(alone), "grids gave identical output"

    # ACT / ASSERT
    for max_workers, repeats in ((1, 1), (4, LEAK_REPEATS)):
        for _ in range(repeats):
            for order in (grids, grids[::-1]):
                assert _run_grids(leak_inputs, order, max_workers) == alone


@pytest.mark.medium
def test_sample_year_converges_with_free_convection(sample_run_cached):
    """The w_f feedback (QH -> w_f -> r_a -> QE -> QH) two-cycles across
    QH = 0 when undamped; relaxed, no sample step reaches the pass limit."""
    # ARRANGE / ACT
    df_output, _ = sample_run_cached(None)

    # ASSERT
    assert (df_output["debug", "iter"] < MAX_OUTER_PASSES).all()
    assert (df_output["SUEWS", "QH"] * df_output["SUEWS", "zL"] <= 0).all()


def _alternating_runs(values, rel_threshold, min_alternations=4):
    """Count maximal runs of at least ``min_alternations`` consecutive sign
    changes in the step-to-step increment, each increment above
    ``rel_threshold`` of the smaller neighbouring value."""
    values = np.asarray(values, dtype=float)
    step = np.diff(values)
    size = np.abs(step) / np.minimum(np.abs(values[1:]), np.abs(values[:-1]))
    flips = (step[1:] * step[:-1] < 0) & (size[1:] > rel_threshold) & (
        size[:-1] > rel_threshold
    )
    runs, length = 0, 0
    for flip in flips:
        length = length + 1 if flip else 0
        if length == min_alternations:
            runs += 1
    return runs


def test_alternating_run_counter_detects_a_sawtooth():
    # ARRANGE: a 10% sawtooth and a smooth ramp
    sawtooth = 100.0 + 5.0 * (-1.0) ** np.arange(40)
    ramp = np.linspace(50.0, 120.0, 40)

    # ACT / ASSERT
    assert _alternating_runs(sawtooth, 0.02) == 1
    assert _alternating_runs(ramp, 0.02) == 0


def test_sample_year_resistance_does_not_alternate(sample_run_cached):
    """The outer loop stops only once (z-d)/L and w_f have settled. On the
    surface-temperature test alone, neighbouring timesteps stopped at
    different distances from the solution and r_a alternated between them
    (about 200 such runs in the sample year)."""
    # ARRANGE / ACT
    df_output, _ = sample_run_cached(None)

    # ASSERT: no run of four or more alternations of 2% or more in r_a
    assert _alternating_runs(df_output["SUEWS", "RA"].to_numpy(), 0.02) == 0
