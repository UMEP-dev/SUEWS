"""Ground absorption and the budget of each surface through the compiled SPARTACUS routine."""

from pathlib import Path
import subprocess

from conftest import require_fortran_probe_toolchain
import numpy as np
import pytest

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-BALANCE", "C-NATIVE-ERROR"),
]

GROUND = [0, 4, 5, 6]
TREES = [2, 3]
LAND = [0, 2, 3, 4, 5, 6]  # all but buildings; these share the longwave of the ground
MIXED = np.array([0.25, 0.25, 0.15, 0.05, 0.2, 0.05, 0.05])
ALBEDO = np.array([0.1, 0.2, 0.35, 0.3, 0.2, 0.25, 0.05])
# Algebraic budgets at fixed temperatures, rather than observational comparisons.
FLUX_ATOL = 1e-8
SIGMA = 5.670374419e-8  # Stefan-Boltzmann constant of the kernel (SBConst)


def facet_budget(values, fractions):
    """Roof and wall net radiation per grid area; wall area is 4*h*f_b/scale, h=scale."""
    return fractions[1] * values[12] + 4 * fractions[1] * values[13]


def unassigned(values, fractions=MIXED):
    """Grid net radiation held by no roof, wall, ground or leaf."""
    return values[7] - facet_budget(values, fractions) - values[[8, 9, 14, 21]].sum()


def tree_shortwave(values, fractions=MIXED):
    """Tree net shortwave per unit area: what leaves absorb and what the ground below keeps."""
    longwave = values[21] / fractions[TREES].sum() + shared_longwave(values, fractions)
    return values[TREES] - longwave - unassigned(values, fractions)


def open_shortwave(values, fractions=MIXED):
    """Net shortwave of the open ground categories per unit area."""
    return values[GROUND] - shared_longwave(values, fractions) - unassigned(values, fractions)


def ground_below_crowns(values, fractions=MIXED):
    """Shortwave the ground of the trees absorbs, per unit area of trees."""
    return tree_shortwave(values, fractions) - values[14] / fractions[TREES].sum()


def shared_longwave(values, fractions=MIXED):
    """Longwave of the ground per unit area, for one temperature and emissivity."""
    return values[9] / fractions[LAND].sum()


@pytest.fixture(scope="module")
def ground_radiation(tmp_path_factory):
    """Compile a one-layer call to the full routine, with no copied physics."""
    root = Path(__file__).resolve().parents[2]
    compiler, suews = require_fortran_probe_toolchain(
        "Native radiation probe",
        libraries=("libsuewsphys.a", "libsuewsutil.a", "libspartacus.a"),
        modules=(
            "module_ctrl_const_allocate.mod",
            "module_ctrl_error_state.mod",
            "module_ctrl_type.mod",
            "module_phys_spartacus.mod",
        ),
    )
    executable = tmp_path_factory.mktemp("ground_budget") / "probe"
    compiled = subprocess.run(
        [
            compiler, str(root / "test" / "fixtures" / "spartacus_ground_budget.f95"),
            "-I", str(suews / "mod"), "-L", str(suews / "lib"),
            "-lsuewsphys", "-lsuewsutil", "-lspartacus", "-fopenmp",
            "-o", str(executable),
        ],
        capture_output=True, text=True, check=False,
    )
    assert compiled.returncode == 0, compiled.stderr

    def run(fractions, albedo=ALBEDO, incoming=500.0, direct_fraction=0.6,
            direct_albedo=False, multiplier=1.0, expected_error=0, expected_warnings=0,
            allocation_only=False, ground_budget=0.0, roof_multiplier=1.0,
            canopy_storage=None, temperature=20.0, emissivity=0.95, air_ext_lw=0.0,
            tree_longwave=None, leaf_area=2.0, crowns=None, clear_light=1.0,
            building_layer=None, vegetation_regions=1):
        crowns = fractions[TREES].sum() if crowns is None else crowns
        building_layer = fractions[1] if building_layer is None else building_layer
        rows = [
            " ".join(map(str, fractions)), " ".join(map(str, albedo)),
            f"{incoming} {direct_fraction} {int(direct_albedo)} {multiplier} {roof_multiplier}",
            f"{int(allocation_only)} {ground_budget}",
        ]
        if canopy_storage is not None:
            rows[-1] = f"2 {ground_budget}"
        elif tree_longwave is not None:
            rows[-1] = f"3 {ground_budget}"
        rows += [
            " ".join(map(str, np.broadcast_to(temperature, 7))),
            " ".join(map(str, np.broadcast_to(emissivity, 7))),
            f"{air_ext_lw} {tree_longwave or 0.0}",
            f"{leaf_area} {max(1 - fractions[1] - crowns, 0.0)} {crowns} {clear_light}",
            f"{building_layer} {vegetation_regions}",
        ]
        if canopy_storage is not None:
            rows.append(" ".join(map(str, canopy_storage)))
        result = subprocess.run(
            [str(executable)], input="\n".join(rows) + "\n",
            capture_output=True, text=True, check=False,
        )
        assert result.returncode == 0, result.stdout + result.stderr
        lines = result.stdout.splitlines()
        values = np.fromstring(lines[0], sep=" ")
        error_flag, error_code, warning_count = map(int, lines[1].split())
        assert error_flag == bool(expected_error), result.stdout
        assert error_code == expected_error, result.stdout
        assert warning_count == expected_warnings, result.stdout
        if expected_error:
            assert "SPARTACUS: effective direct" in lines[2]
            np.testing.assert_array_equal(values[:14], -999.0)
        if expected_warnings:
            assert ("vegetation SW" if canopy_storage is not None else "ground SW") in result.stdout
            assert lines[-1] == "SPARTACUS"
        assert values.size == 22, result.stdout
        assert np.isfinite(values).all()
        return values

    return run


@pytest.mark.parametrize(
    "canopy_storage,expected_tree_sw,warnings",
    [
        ((2, 2, 5, 2), 25.0, 0),  # Offset canopy; surrounding slots/spectrum are -999.
        ((16, 2, 18, 2), 200.0, 0),  # Complete budget extends beyond 15 diagnostics.
        ((2, 1, -1, 1), 0.0, 1),  # Unallocated absorption.
        ((2, 2, 2, 1), 0.0, 1),  # Storage ends before the canopy does.
        ((2, 1, 2, 0), 0.0, 1),  # Missing spectral component.
        ((0, 1, -1, 1), 0.0, 0),  # No canopy layers require no absorption storage.
    ],
)
def test_tree_shortwave_uses_complete_solver_canopy(
    ground_radiation, canopy_storage, expected_tree_sw, warnings
):
    values = ground_radiation(
        MIXED, canopy_storage=canopy_storage, ground_budget=100.0,
        expected_warnings=warnings,
    )
    # No LW in this probe mode: QN is the mapped SW. Missing tree absorption
    # must not contaminate tree QN or the independently supplied ground budget.
    np.testing.assert_allclose(values[14], expected_tree_sw, rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(
        values[TREES], expected_tree_sw / MIXED[TREES].sum(), rtol=0, atol=FLUX_ATOL
    )
    np.testing.assert_allclose(values[GROUND] @ MIXED[GROUND], 100.0, rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(values[:7] @ MIXED, 100.0 + expected_tree_sw, rtol=0, atol=FLUX_ATOL)
    assert np.all(values[TREES] != -999.0)


def test_inactive_shortwave_needs_no_canopy_absorption(ground_radiation):
    values = ground_radiation(MIXED, incoming=0.0, canopy_storage=(2, 1, -1, 1))
    np.testing.assert_array_equal(values[:7], 0.0)


def test_uniform_flat_ground_surface_matches_bulk(ground_radiation):
    fractions = np.array([0.0, 0.0, 0.0, 0.0, 1.0, 0.0, 0.0])
    values = ground_radiation(fractions, albedo=np.full(7, 0.2))
    np.testing.assert_allclose(values[4], values[7], rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(values[8], 400.0, rtol=0, atol=FLUX_ATOL)


@pytest.mark.parametrize("direct_fraction", [0.0, 0.6, 1.0])
@pytest.mark.parametrize("direct_albedo,multiplier", [(False, 1.0), (True, 1.4)])
def test_mixed_ground_absorption_conserves_solver_budget(
    ground_radiation, direct_fraction, direct_albedo, multiplier
):
    values = ground_radiation(
        MIXED, direct_fraction=direct_fraction,
        direct_albedo=direct_albedo, multiplier=multiplier,
    )
    surface_sw = open_shortwave(values)
    tree_ground = ground_below_crowns(values)
    np.testing.assert_allclose(tree_ground[0], tree_ground[1], rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(
        surface_sw @ MIXED[GROUND] + tree_ground @ MIXED[TREES], values[8], rtol=0, atol=FLUX_ATOL
    )
    # All open categories see one light, direct and diffuse, and differ by albedo.
    absorptance = np.column_stack([
        1 - ALBEDO[GROUND] * (multiplier if direct_albedo else 1.0), 1 - ALBEDO[GROUND]
    ])
    light = np.linalg.lstsq(absorptance, surface_sw, rcond=None)[0]
    np.testing.assert_allclose(absorptance @ light, surface_sw, rtol=0, atol=FLUX_ATOL)
    # At this site the crowns shade the ground more than the walls do.
    mean_absorptance = 1 - ALBEDO[GROUND] @ MIXED[GROUND] / MIXED[GROUND].sum()
    assert 0 < tree_ground[0] < surface_sw @ MIXED[GROUND] / MIXED[GROUND].sum()
    assert surface_sw.max() < 500.0 * mean_absorptance


@pytest.mark.parametrize("direct_fraction", [0.0, 0.6])
def test_transparent_crowns_light_all_ground_alike(ground_radiation, direct_fraction):
    # Hardly any leaves and no walls: every ground receives the incoming light.
    fractions = np.array([0.3, 0.0, 0.4, 0.2, 0.1, 0.0, 0.0])
    values = ground_radiation(fractions, direct_fraction=direct_fraction, leaf_area=1e-4)
    present = [0, 1]
    np.testing.assert_allclose(
        open_shortwave(values, fractions)[present], 500.0 * (1 - ALBEDO[[0, 4]]), rtol=0, atol=0.1
    )
    mean_albedo = (0.3 * ALBEDO[0] + 0.1 * ALBEDO[4]) / 0.4
    np.testing.assert_allclose(
        ground_below_crowns(values, fractions), 500.0 * (1 - mean_albedo), rtol=0, atol=0.1
    )


@pytest.mark.parametrize("direct_fraction", [0.0, 0.6])
def test_open_ground_keeps_its_light_as_it_shrinks(ground_radiation, direct_fraction):
    """Neither the open ground nor the trees jump where the last open ground goes (GH#3215).

    Two jumps are not SUEWS's sharing rule, and the test avoids them. Beside walls the
    solver itself jumps where its clear region vanishes, so there are no buildings.
    Without open ground the solver's ground takes the mean albedo of all surfaces, so
    all albedos are equal.
    """
    open_sw, tree_sw = [], []
    for paved in (0.1, 0.01, 0.001, 0.0):
        fractions = np.array([paved, 0.0, 0.0, 1.0 - paved, 0.0, 0.0, 0.0])
        albedo = np.full(7, 0.1)
        values = ground_radiation(fractions, albedo=albedo, direct_fraction=direct_fraction)
        open_sw.append(open_shortwave(values, fractions)[0])
        tree_sw.append(tree_shortwave(values, fractions)[1])
        np.testing.assert_allclose(values[:7] @ fractions, values[7], rtol=0, atol=FLUX_ATOL)
    # 90 % of the light at open ground is absorbed, and shade can only reduce it.
    assert 0 < min(open_sw[:3]) and max(open_sw[:3]) < 450.0
    assert abs(open_sw[1] - open_sw[2]) < 3.0
    assert abs(tree_sw[2] - tree_sw[3]) < 1.0


def test_forest_ignores_the_building_fraction_of_the_layers(ground_radiation):
    """The forest solver knows no buildings, so a leftover fraction must not move sunlight."""
    fractions = np.array([0.4, 0.0, 0.0, 0.6, 0.0, 0.0, 0.0])
    expected = ground_radiation(fractions)
    values = ground_radiation(fractions, building_layer=0.3)
    np.testing.assert_allclose(values[:8], expected[:8], rtol=0, atol=FLUX_ATOL)


@pytest.mark.parametrize("buildings", [0.0, 0.25])
def test_ground_light_with_two_vegetation_regions(ground_radiation, buildings):
    fractions = np.array([0.7 - buildings, buildings, 0.0, 0.3, 0.0, 0.0, 0.0])
    values = ground_radiation(fractions, vegetation_regions=2)
    paved, below = open_shortwave(values, fractions)[0], ground_below_crowns(values, fractions)[1]
    np.testing.assert_allclose(
        fractions[0] * paved + fractions[3] * below, values[8], rtol=0, atol=FLUX_ATOL
    )
    assert 0 < below < paved < 500.0 * (1 - ALBEDO[0])


def test_layer_building_fraction_that_differs_from_the_land_cover(ground_radiation):
    """The light per area follows the solver's division of the lowest layer."""
    albedo = np.full(7, 0.1)
    # In the solver both sites are the same: 15 % buildings, 20 % crowns, 65 % clear.
    solver = np.array([0.65, 0.15, 0.0, 0.2, 0.0, 0.0, 0.0])
    values = ground_radiation(solver, albedo=albedo)
    clear, below = open_shortwave(values, solver)[0], ground_below_crowns(values, solver)[1]
    cover = np.array([0.55, 0.25, 0.0, 0.2, 0.0, 0.0, 0.0])
    values = ground_radiation(cover, albedo=albedo, building_layer=0.15)
    # The land cover has 0.75 of ground, the solver 0.85: the total must fit in.
    fit = 0.85 / 0.75
    np.testing.assert_allclose(open_shortwave(values, cover)[0], fit * clear, rtol=0, atol=FLUX_ATOL)
    # Clear ground that the open cover leaves over goes to the trees.
    spare = (0.65 / 0.85 - 0.55 / 0.75) / (0.2 / 0.75)
    np.testing.assert_allclose(
        ground_below_crowns(values, cover)[1], fit * (spare * clear + (1 - spare) * below),
        rtol=0, atol=FLUX_ATOL,
    )


def test_crowns_and_buildings_that_overfill_the_layer(ground_radiation):
    """Without clear ground there is one light, that below crowns."""
    values = ground_radiation(MIXED, albedo=np.full(7, 0.1), crowns=0.9)
    ground = values[8] / MIXED[LAND].sum()
    np.testing.assert_allclose(open_shortwave(values), ground, rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(ground_below_crowns(values), ground, rtol=0, atol=FLUX_ATOL)


@pytest.mark.parametrize("buildings", [0.0, 0.25])
def test_direct_albedo_does_not_touch_diffuse_light(ground_radiation, buildings):
    fractions = np.array([0.4 - buildings, buildings, 0.0, 0.3, 0.3, 0.0, 0.0])
    plain = ground_radiation(fractions, direct_fraction=0.0)
    values = ground_radiation(fractions, direct_fraction=0.0, direct_albedo=True, multiplier=1.4)
    np.testing.assert_allclose(values[:8], plain[:8], rtol=0, atol=FLUX_ATOL)


@pytest.mark.parametrize(
    "crowns,clear_light,open_light,tree_light",
    [
        # Light of the clear ground, 0.75 of 500 W m-2 on 0.5 of the grid area: 750;
        # below crowns 0.25 of it on 0.25: 500. Trees cover 0.2, open ground 0.55.
        (0.25, 0.75, (0.5 * 750 + 0.05 * 500) / 0.55, 500.0),
        # Clear ground 0.65 for 0.55 open: the trees take the other 0.1.
        (0.1, 0.78, 600.0, (0.1 * 600 + 0.1 * 1100) / 0.2),
        # Crowns only above the lowest layer: one light for all ground.
        (0.0, 1.0, 500 / 0.75, 500 / 0.75),
        # Crowns over all ground: again one light.
        (0.75, 0.0, 500 / 0.75, 500 / 0.75),
    ],
)
def test_crown_cover_that_differs_from_tree_cover(
    ground_radiation, crowns, clear_light, open_light, tree_light
):
    mean_albedo = ALBEDO[GROUND] @ MIXED[GROUND] / MIXED[GROUND].sum()
    values = ground_radiation(
        MIXED, allocation_only=True, crowns=crowns, clear_light=clear_light,
        ground_budget=500.0 * (1 - ALBEDO[GROUND] @ MIXED[GROUND] / MIXED[GROUND].sum())
        if open_light == tree_light else
        0.55 * open_light * (1 - mean_albedo) + 0.2 * tree_light * (1 - mean_albedo),
    )
    np.testing.assert_allclose(values[GROUND], open_light * (1 - ALBEDO[GROUND]), rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(values[TREES], tree_light * (1 - mean_albedo), rtol=0, atol=FLUX_ATOL)


def test_building_holds_only_its_roofs_and_walls(ground_radiation):
    # Before GH#3133 the building was the residual of the grid budget and so
    # took the longwave of the tree canopy.
    values = ground_radiation(MIXED)
    expected_building = facet_budget(values, MIXED) / MIXED[1] + unassigned(values)
    np.testing.assert_allclose(values[1], expected_building, rtol=0, atol=FLUX_ATOL)
    assert abs(values[21]) > 1.0  # the canopy longwave is not negligible here
    assert abs(unassigned(values)) < 0.01  # only solver round-off is left over


@pytest.mark.parametrize("incoming,albedo", [(0.0, 0.2), (500.0, 0.0), (500.0, 1.0)])
def test_zero_shortwave_black_and_reflecting_ground(ground_radiation, incoming, albedo):
    values = ground_radiation(MIXED, albedo=np.full(7, albedo), incoming=incoming)
    surface_sw = open_shortwave(values)
    ground_sw = surface_sw @ MIXED[GROUND] + ground_below_crowns(values) @ MIXED[TREES]
    np.testing.assert_allclose(surface_sw, surface_sw[0], rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(ground_sw, values[11] if albedo == 0 else 0.0, rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(values[8], values[11] if albedo == 0 else 0.0, rtol=0, atol=FLUX_ATOL)
    if incoming == 0:
        np.testing.assert_allclose(values[14], 0.0, rtol=0, atol=FLUX_ATOL)


def test_tree_free_building_matches_independent_facet_budget(ground_radiation):
    fractions = np.array([0.45, 0.25, 0.0, 0.0, 0.2, 0.05, 0.05])
    values = ground_radiation(fractions)
    # Roof area equals building plan area; wall area is 4*h*f_b/scale
    # with height=scale=10 m. No trees or absorbing air remain above ground.
    # Native LW integration leaves a measured 0.00211 W m-2 closure
    # residual in this fixed-temperature case. Allow 0.01 W m-2 of grid
    # (under five times that residual); test SW separately at round-off.
    np.testing.assert_allclose(values[1] * fractions[1], facet_budget(values, fractions), rtol=0, atol=0.01)
    np.testing.assert_allclose(
        values[15] - values[8], fractions[1] * values[17] + 4 * fractions[1] * values[18],
        rtol=0, atol=FLUX_ATOL,
    )
    np.testing.assert_allclose(values[19:21], 0.0, rtol=0, atol=FLUX_ATOL)


def test_tree_dominated_ground_and_canopy_are_distinct(ground_radiation):
    fractions = np.array([0.05, 0.25, 0.4, 0.3, 0.0, 0.0, 0.0])
    albedo = np.array([0.0, 0.2, 1.0, 1.0, 0.2, 0.3, 0.1])
    values = ground_radiation(fractions, albedo=albedo)
    # The ground below crowns is as black as the paving, but it belongs to the trees.
    # The paving gets no more than what falls on it (GH#3215).
    paving = open_shortwave(values, fractions)[0]
    assert 0 < paving < 500.0
    np.testing.assert_allclose(
        ground_below_crowns(values, fractions), (values[11] - 0.05 * paving) / 0.7, rtol=0, atol=FLUX_ATOL
    )
    assert values[14] > 0  # tree surface albedo 1 does not replace leaf SSA
    changed = albedo.copy()
    changed[TREES] = 0.0
    comparison = ground_radiation(fractions, albedo=changed)
    np.testing.assert_allclose(values, comparison, rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(values[:7] @ fractions, values[7], rtol=0, atol=FLUX_ATOL)


def test_invalid_individual_direct_albedo_rejected_before_solver(ground_radiation):
    albedo = np.zeros(7)
    albedo[4] = 1.0
    assert albedo[GROUND] @ MIXED[GROUND] * 1.4 / MIXED[GROUND].sum() < 1
    ground_radiation(MIXED, albedo=albedo, direct_albedo=True, multiplier=1.4, expected_error=109)


def test_direct_albedo_of_one_runs_where_the_cover_mean_rounds_above_it(ground_radiation):
    # 0.2 * 5 is exactly 1, but the mean of 0.2 over these ground covers rounds up,
    # so its product with 5 was just above 1 and stopped the run (GH#3317).
    fractions = np.array([0.19, 0.29, 0.0, 0.0, 0.21, 0.3, 0.01])
    ground = fractions[GROUND]
    assert (0.2 * ground).sum() / ground.sum() * 5.0 > 1.0
    values, just_below_one = (
        ground_radiation(fractions, albedo=np.full(7, 0.2), direct_albedo=True, multiplier=m)
        for m in (5.0, 5.0 * (1.0 - 1e-12))
    )
    np.testing.assert_allclose(values, just_below_one, rtol=0, atol=FLUX_ATOL)


def test_mean_direct_albedo_really_above_one_is_fatal(ground_radiation):
    # Without ground surfaces only the mean over buildings and trees is checked.
    fractions = np.array([0.0, 0.5, 0.2, 0.3, 0.0, 0.0, 0.0])
    albedo = np.full(7, 0.2)
    ground_radiation(fractions, albedo=albedo, direct_albedo=True, multiplier=5.0)
    ground_radiation(fractions, albedo=albedo, direct_albedo=True,
                     multiplier=5.0 * (1 + 1e-10), expected_error=109)


@pytest.mark.parametrize("multiplier", [float("nan"), float("inf"), -1.0])
def test_nonphysical_direct_albedo_is_fatal(ground_radiation, multiplier):
    ground_radiation(MIXED, direct_albedo=True, multiplier=multiplier, expected_error=109)


@pytest.mark.parametrize("albedo,ground_budget,warnings", [(1.0, 0.0, 0), (1.0, 2.0, 1), (1.1, 2.0, 1)])
def test_unresolved_absorption_is_diagnosed(ground_radiation, albedo, ground_budget, warnings):
    # Exercise the mapping with a deliberately inconsistent solver budget;
    # physical reflecting ground must take the silent zero branch instead.
    values = ground_radiation(MIXED, albedo=np.full(7, albedo), allocation_only=True,
                             ground_budget=ground_budget, expected_warnings=warnings)
    np.testing.assert_allclose(values[LAND], ground_budget / MIXED[LAND].sum(), rtol=0, atol=FLUX_ATOL)


def test_trees_of_a_closed_forest_take_all_ground(ground_radiation):
    fractions = np.array([0.0, 0.0, 0.4, 0.6, 0.0, 0.0, 0.0])
    values = ground_radiation(fractions, allocation_only=True, ground_budget=20.0)
    np.testing.assert_allclose(values[TREES], 20.0, rtol=0, atol=FLUX_ATOL)


def test_invalid_direct_roof_albedo_is_fatal(ground_radiation):
    ground_radiation(MIXED, direct_albedo=True, roof_multiplier=6.0, expected_error=109)


def test_tree_albedo_is_not_a_direct_ground_albedo(ground_radiation):
    albedo = np.zeros(7)
    albedo[TREES] = 1.0
    values = ground_radiation(MIXED, albedo=albedo, direct_albedo=True, multiplier=1.4)
    # All ground is black here, also below the crowns.
    np.testing.assert_allclose(
        open_shortwave(values) @ MIXED[GROUND] + ground_below_crowns(values) @ MIXED[TREES],
        values[11], rtol=0, atol=FLUX_ATOL,
    )
    assert np.all(ground_below_crowns(values) > 0)


def test_every_facet_keeps_its_own_longwave_at_night(ground_radiation):
    # Leaves are at the 20 degC air temperature, the building is at 20 degC and
    # each ground category has its own temperature and emissivity.
    temperature = np.array([5.0, 20.0, 12.0, 12.0, 0.0, 8.0, 15.0])
    emissivity = np.array([0.95, 0.95, 0.9, 0.9, 0.93, 0.94, 0.97])
    values = ground_radiation(MIXED, incoming=0.0, temperature=temperature, emissivity=emissivity)
    spare = unassigned(values)
    longwave = values[:7] - spare
    longwave[TREES] -= values[21] / MIXED[TREES].sum()
    np.testing.assert_allclose(longwave[LAND] @ MIXED[LAND], values[9], rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(
        (values[1] - spare) * MIXED[1], facet_budget(values, MIXED), rtol=0, atol=FLUX_ATOL
    )
    np.testing.assert_allclose(values[:7] @ MIXED, values[7], rtol=0, atol=FLUX_ATOL)
    # On the ground they receive one flux and differ by their own emission.
    received = longwave[LAND] + SIGMA * emissivity[LAND] * (temperature[LAND] + 273.15) ** 4
    np.testing.assert_allclose(received, received[0], rtol=0, atol=1e-6)


def test_longwave_opposes_a_temperature_difference_the_solver_cannot_see(ground_radiation):
    """A warm open ground beside cool trees loses more longwave, the trees less.

    The solver knows only the mean ground temperature, which is the same in both
    runs. If the open ground alone held the ground longwave, a windy site with
    paving and trees would run away along this difference and stop (GH#3133).
    """
    fractions = np.array([0.3, 0.2, 0.0, 0.5, 0.0, 0.0, 0.0])
    even = ground_radiation(fractions, incoming=0.0, temperature=10.0)
    apart = np.array([15.0, 10.0, 10.0, 7.0, 10.0, 10.0, 10.0])
    uneven = ground_radiation(fractions, incoming=0.0, temperature=apart)
    np.testing.assert_allclose(uneven[7], even[7], rtol=0, atol=FLUX_ATOL)
    # 4*emissivity*sigma*T^3 at 10 degC is 4.9 W m-2 K-1
    assert uneven[0] - even[0] < -15.0
    assert uneven[3] - even[3] > 9.0


@pytest.mark.parametrize("fractions", [
    np.array([0.0, 0.0, 0.4, 0.6, 0.0, 0.0, 0.0]),  # closed forest
    np.array([0.1, 0.0, 0.3, 0.2, 0.4, 0.0, 0.0]),  # trees over open ground
])
@pytest.mark.parametrize("incoming", [0.0, 500.0])
def test_canopy_longwave_is_kept_without_buildings(ground_radiation, fractions, incoming):
    # Without a building tile the canopy longwave used to belong to no surface.
    values = ground_radiation(fractions, incoming=incoming, temperature=10.0)
    assert abs(values[21]) > 1.0
    np.testing.assert_allclose(values[:7] @ fractions, values[7], rtol=0, atol=FLUX_ATOL)


def test_absorbing_air_still_closes_the_surface_budget(ground_radiation):
    values = ground_radiation(MIXED, air_ext_lw=0.01, temperature=5.0)
    assert abs(unassigned(values)) > 0.1  # the air holds part of the budget
    np.testing.assert_allclose(values[:7] @ MIXED, values[7], rtol=0, atol=FLUX_ATOL)


def test_longwave_mapping_without_and_with_open_ground(ground_radiation):
    forest = np.array([0.0, 0.0, 0.4, 0.6, 0.0, 0.0, 0.0])
    values = ground_radiation(forest, ground_budget=-20.0, tree_longwave=-30.0)
    np.testing.assert_allclose(values[TREES], -50.0, rtol=0, atol=FLUX_ATOL)
    # Land covers that are absent read the longwave of the ground too.
    np.testing.assert_allclose(values[GROUND], -20.0, rtol=0, atol=FLUX_ATOL)
    assert values[1] == 0.0
    values = ground_radiation(MIXED, ground_budget=-20.0, tree_longwave=-30.0)
    np.testing.assert_allclose(values[TREES], -30.0 / 0.2 - 20.0 / 0.75, rtol=0, atol=FLUX_ATOL)
    np.testing.assert_allclose(values[GROUND], -20.0 / 0.75, rtol=0, atol=FLUX_ATOL)
    assert values[1] == 0.0
