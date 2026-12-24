"""Aerodynamic resistance without an upper cap, and the (z-d)/L relaxation.

The hard cap MIN(RA, 120) and the u* floor of 0.001 m s-1 are gone: the
(z-d)/L clip in `cal_Stab` is the only physical bound on stability. Without
the cap the outer surface-temperature loop could two-cycle on near-neutral
nights (one pass unstable, the next on the stable clip), so (z-d)/L is
under-relaxed between passes by `relax_pass`. Its factor shrinks only when the
change turns round: a factor that shrank with the pass number could stop the
loop with (z-d)/L still on the wrong side of neutral for the heat flux.
`wrong_side_of_neutral` keeps a step from converging in that state.
"""

import gzip
import os
from pathlib import Path
import shutil
import subprocess

import numpy as np
import pandas as pd
import pytest

import supy

pytestmark = [pytest.mark.physics, pytest.mark.core, pytest.mark.contract("C-RESPONSE")]

RA_FORMER_CAP = 120.0  # removed hard cap [s m-1]
RA_FLOOR = 10.0  # retained lower limit [s m-1]
PASS_RELAX = 0.3  # relaxation factor at the start of a timestep (module_phys_atmmoiststab)
PASS_RELAX_SHRINK = 0.7  # applied each time the change turns round
MAX_OUTER_PASSES = 60  # max_iter_default in the driver
# Neutral method: RA = ln(zzd/z0m)**2 / (k2 * U); k2 is a single-precision 0.16
# in the Fortran, so a double-precision reconstruction agrees to ~1e-8 only.
K2 = 0.16
NEUTRAL_RTOL = 1e-6
# Sample-year steps where the plain (unrelaxed) iteration two-cycled once the
# cap was removed, and where the capped code also failed to converge.
SIGN_FLIP_WINDOW = ("2012-04-13 20:25", "2012-04-13 21:05")

PROBE = """program probe
use module_phys_resist, only: AerodynamicResistance
use module_phys_atmmoiststab, only: relax_pass, wrong_side_of_neutral, dts_pass_damping
use module_ctrl_type, only: SUEWS_STATE
use module_ctrl_const_datain, only: SuppressWarnings
implicit none
integer :: mode, n, i
real(kind(1d0)) :: zzd, z0m, u, ra, z0v, a, b, c, zl, ustar
type(dts_pass_damping) :: damping
type(SUEWS_STATE) :: state
SuppressWarnings = 0
read(*, *) mode, n
do i = 1, n
  if (mode == 1) then
    ! previous and new value; c > 0 starts a new timestep
    read(*, *) a, b, c
    if (c > 0.0d0) damping = dts_pass_damping()
    call relax_pass(a, b, damping, zl)
    write(*, '(ES25.17)') zl
  else if (mode == 5) then
    read(*, *) a, b, c
    if (c > 0.0d0) damping = dts_pass_damping()
    call relax_pass(a, b, damping, zl)
    write(*, '(I0)') merge(1, 0, wrong_side_of_neutral(zl, damping))
  else if (mode == 4) then
    read(*, *) zzd, z0m, u, zl, ustar
    ! stability method 2 (with the minimum velocity scale), K75 functions, no w_f
    call state%errorstate%clear_log()
    call AerodynamicResistance(zzd, z0m, u, zzd/zl, ustar, 0.0d0, 0.0d0, 2, 3, 2, ra, z0v, state)
    write(*, '(ES25.17)') ra
  else
    read(*, *) zzd, z0m, u
    ! neutral method (1); stability inputs are unused by it
    call state%errorstate%clear_log()
    call AerodynamicResistance(zzd, z0m, u, -999.0d0, 0.3d0, 0.0d0, 0.0d0, 1, 3, 2, ra, z0v, state)
    if (mode == 3) then
      write(*, '(I0)') state%errorstate%count
    else
      write(*, '(ES25.17)') ra
    end if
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
        _probe_unavailable("Native probe needs gfortran and source-build libraries; run tests cover wheels")
    try:
        with gzip.open(suews / "mod" / "module_phys_resist.mod", "rb") as stream:
            is_gnu = stream.readline().startswith(b"GFORTRAN")
    except (gzip.BadGzipFile, FileNotFoundError):
        is_gnu = False
    if not is_gnu:
        _probe_unavailable("Native probe needs GNU Fortran module files")
    directory = tmp_path_factory.mktemp("stability_probe")
    source = directory / "probe.f95"
    source.write_text(PROBE, encoding="ascii")
    executable = directory / "probe"
    compiled = subprocess.run(
        [compiler, str(source), "-I", str(suews / "mod"),
         "-L", str(suews / "lib"), "-lsuewsphys", "-lsuewsutil",
         "-lspartacus", "-fopenmp", "-o", str(executable)],
        check=False, capture_output=True, text=True,
    )
    assert compiled.returncode == 0, compiled.stderr

    def run(mode, rows):
        lines = [f"{mode} {len(rows)}"] + [" ".join(repr(float(v)) for v in row) for row in rows]
        result = subprocess.run(
            [str(executable)], input="\n".join(lines) + "\n",
            check=True, capture_output=True, text=True,
        )
        return np.array([float(v) for v in result.stdout.split()])

    return run


def test_aerodynamic_resistance_has_no_upper_cap(probe):
    # ARRANGE: neutral RA = ln(10)**2/(0.16 U) sweeps well past the former cap
    zzd, z0m = 10.0, 1.0
    wind = np.geomspace(0.05, 2.0, 400)
    raw = np.log(zzd / z0m) ** 2 / (K2 * wind)

    # ACT
    ra = probe(2, [[zzd, z0m, u] for u in wind])

    # ASSERT: the routine returns its raw value above the former cap
    assert raw.max() > 3 * RA_FORMER_CAP and raw.min() > RA_FLOOR
    np.testing.assert_allclose(ra, raw, rtol=NEUTRAL_RTOL)


def test_lower_floor_and_its_warning_are_preserved(probe):
    # Avoid round-off at the boundaries when reconstructing the neutral wind.
    raw = np.array([5.0, 10.1, 100.0, 119.9, 120.1, 200.0, 1000.0])
    wind = np.log(10.0) ** 2 / (K2 * raw)
    rows = [[10.0, 1.0, u] for u in wind]

    ra = probe(2, rows)
    warnings = probe(3, rows)

    assert ra[0] == pytest.approx(RA_FLOOR, abs=0.0)
    np.testing.assert_allclose(ra[1:], raw[1:], rtol=NEUTRAL_RTOL)
    # Only the lower limit warns; large resistance is no longer clipped or flagged.
    np.testing.assert_array_equal(warnings, [1, 0, 0, 0, 0, 0, 0])


def test_relax_pass_keeps_fixed_points_and_moves_part_way(probe):
    # ARRANGE: previous and new (z-d)/L across both stability regimes and the
    # clips, each as the first relaxed pass of a timestep
    prev = np.array([-2.0, -0.18, 0.0, 0.1, 0.5, 0.3])
    new = np.array([-2.0, 0.5, -0.47, 0.1, -0.18, 0.5])

    # ACT
    out = probe(1, np.column_stack([prev, new, np.ones_like(prev)]))

    # ASSERT: a converged pass is left exactly where it is, and otherwise the
    # step is the stated fraction of the change, so it stays inside the clips
    fixed = prev == new
    np.testing.assert_array_equal(out[fixed], prev[fixed])
    np.testing.assert_allclose(out, prev + PASS_RELAX * (new - prev), rtol=0, atol=1e-15)
    assert np.all(out >= np.minimum(prev, new)) and np.all(out <= np.maximum(prev, new))


def test_relax_pass_factor_holds_while_the_change_keeps_its_sign(probe):
    """However many passes it takes, a steady approach keeps the full factor, so
    a small step means a small distance to the solution."""
    # ARRANGE: the same unit change on every pass up to the limit
    rows = np.column_stack([np.zeros(59), np.ones(59), np.eye(59)[0]])

    # ACT: with a previous value of 0 and a new one of 1 the result is the factor
    factor = probe(1, rows)

    # ASSERT
    np.testing.assert_allclose(factor, PASS_RELAX, rtol=1e-14, atol=0)


def test_relax_pass_factor_shrinks_each_time_the_change_turns_round(probe):
    # ARRANGE: changes with two reversals, a zero change, then a new timestep
    change = np.array([1.0, 1.0, -1.0, -1.0, 1.0, 0.0, -1.0, 1.0])
    start = np.array([1, 0, 0, 0, 0, 0, 0, 1])

    # ACT
    step = probe(1, np.column_stack([np.zeros_like(change), change, start]))

    # ASSERT: one shrink per reversal; a zero change is not one, nor is the
    # change after it; a new timestep starts from the full factor
    reversals = np.array([0, 0, 1, 1, 2, 2, 2, 0])
    expected = change * PASS_RELAX * PASS_RELAX_SHRINK**reversals
    np.testing.assert_allclose(step, expected, rtol=1e-14, atol=0)


def test_relax_pass_settles_at_a_jump(probe):
    """A map that jumps across the iterate has no fixed point; the shrinking
    factor brings the iterate to the jump instead of stepping across it."""
    # ARRANGE: the solve returns the stable clip below the jump, -0.3 above it
    jump, value, start = 0.2, 0.0, 1
    history = []

    # ACT: the probe is stateless between calls, so replay the whole history
    for _ in range(40):
        history.append([value, 0.5 if value < jump else -0.3, start])
        value, start = probe(1, history)[-1], 0

    # ASSERT
    assert abs(value - jump) < 0.01


def test_stable_clip_resistance_exceeds_the_former_cap(probe):
    """The stability-corrected resistance, minimum velocity scale included,
    is returned above the former cap of 120 s m-1 on light-wind stable steps:
    at the (z-d)/L clip it stays finite and well above it at every wind up to
    1 m s-1 (#1979). It is not monotone in U there, because z0v follows u*."""
    # ARRANGE: the stable clip at light winds, u* from the log profile
    zzd, z0m = 10.0, 1.0
    wind = np.geomspace(0.01, 1.0, 50)
    ustar = 0.4 * wind / np.log(zzd / z0m)
    rows = [[zzd, z0m, u, 0.5, us] for u, us in zip(wind, ustar)]

    # ACT
    ra = probe(4, rows)

    # ASSERT: finite and above twice the former cap at every wind
    assert np.isfinite(ra).all()
    assert ra.min() > 2 * RA_FORMER_CAP


@pytest.mark.medium
def test_former_sign_flip_steps_converge_without_the_cap(sample_run_cached):
    """On 13 April 2012 the uncapped plain iteration flipped (z-d)/L between
    unstable and the stable clip on every pass and stopped at the pass limit;
    the capped code also failed there. With relaxation the whole sample year
    converges, the published RA still exceeds the former cap, and no sensible
    heat flux has the sign opposite to (z-d)/L."""
    # ARRANGE / ACT
    df_output, _ = sample_run_cached(None)
    passes = df_output[("debug", "iter")]
    ra = df_output[("SUEWS", "RA")]
    window = pd.IndexSlice[:, slice(*SIGN_FLIP_WINDOW)]

    # ASSERT
    assert len(passes.loc[window]) == 9
    assert passes.loc[window].max() < MAX_OUTER_PASSES
    assert (passes < MAX_OUTER_PASSES).all()
    assert np.isfinite(ra).all() and ra.min() >= RA_FLOOR
    assert ra.max() > RA_FORMER_CAP
    assert (df_output[("SUEWS", "QH")] * df_output[("SUEWS", "zL")] <= 0).all()


@pytest.mark.medium
@pytest.mark.parametrize("method", [2, 3, 4])
def test_sample_year_converges_with_roughness_sublayer_off(method):
    """With roughness_sublayer = 0, a fixed relaxation factor left 4, 6 and 8
    steps on 13 April 2012 cycling to the pass limit for methods 2, 3 and 4:
    the stability solve jumps between a small (z-d)/L and the stable clip there.
    The shrinking factor settles them, as the capped code did."""
    # ARRANGE
    sample = supy.SUEWSSimulation.from_sample_data()
    config = sample.config.model_copy(deep=True)
    config.model.physics.stability = method
    config.model.physics.roughness_sublayer = 0
    simulation = supy.SUEWSSimulation()
    simulation.update_config(config, auto_load_forcing=False)
    simulation.update_forcing(sample.forcing.df)

    # ACT
    output = simulation.run(n_jobs=1).df
    passes = output[("debug", "iter")]
    assert (output[("SUEWS", "QH")] * output[("SUEWS", "zL")] <= 0).all()

    # ASSERT
    assert (passes < MAX_OUTER_PASSES).all()


@pytest.mark.medium
def test_wrong_side_of_neutral_is_told_from_a_closing_iterate(probe):
    # ARRANGE: previous (z-d)/L, the value the heat flux asks for, new timestep
    rows = [
        [-0.05, 0.5, 1],  # relaxed 0.115: stable, as the flux asks
        [-0.4, 0.5, 1],  # relaxed -0.13 while the flux asks for stable air
        [0.4, -0.5, 1],  # and the other way round
        [0.4, 0.1, 1],  # the same side, still far away
        [-0.004, 0.004, 1],  # an iterate that closes in on neutral
        [0.4, -0.5, 1],  # relaxed 0.13 with the full factor ...
        [-0.5, 0.4, 0],  # ... and with the factor after one reversal
    ]

    # ACT, ASSERT
    assert probe(5, rows).tolist() == [0, 1, 1, 0, 0, 1, 1]


def test_calm_night_resistance_matches_the_surface_temperatures():
    """On calm nights QH crosses zero while (z-d)/L is still being relaxed. When
    the factor shrank with the pass number, a step could pass the convergence
    test with (z-d)/L still unstable and QH downward; the resistance was then
    recomputed after the loop, and the published RA was not the one behind the
    published surface temperatures (up to 14.5 K apart on 10 January 2012 with
    the wind at a tenth of the sample's)."""
    # ARRANGE
    sample = supy.SUEWSSimulation.from_sample_data()
    config = sample.config.model_copy(deep=True)
    config.model.physics.net_radiation = 1003
    config.model.physics.storage_heat = 5
    forcing = sample.forcing.df.loc["2012-01-10":"2012-01-11"].copy()
    forcing["U"] = np.maximum(0.1 * forcing["U"], 0.1)
    config.model.control.start_time = str(forcing.index[0])
    config.model.control.end_time = str(forcing.index[-1])
    simulation = supy.SUEWSSimulation()
    simulation.update_config(config, auto_load_forcing=False)
    simulation.update_forcing(forcing)

    # ACT: the surface temperatures the published fluxes and resistance imply
    output = simulation.run(n_jobs=1).df.loc[1]
    debug = output["debug"]
    conductance = debug["avdens"] * debug["avcp"] / debug["RA"]
    air = forcing["Tair"].reindex(output.index)
    mismatch = pd.DataFrame({
        tile: air
        + (debug[f"QN_{tile}"] - debug[f"QS_{tile}"] - debug[f"QE_{tile}"]) / conductance
        - debug[f"Ts_{tile}"]
        for tile in ("Paved", "EveTr", "Grass", "BSoil", "Water")
    })

    # ASSERT: every step converges; the loop stops at temperature changes below
    # 0.05 K, and the resistance of the last pass adds a little to that
    assert (debug["iter"] < MAX_OUTER_PASSES).all()
    assert mismatch.abs().max().max() < 0.2
