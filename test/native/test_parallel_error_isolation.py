"""Fatal error isolation between parallel grid workers (gh#1736).

The Rust bridge runs one grid per Rayon worker thread. The Fortran fatal
error store used to be a single process-global ``SAVE`` block, so a fatal
error raised by one grid was visible to, and could be reset by, every other
grid running at the same time. These tests pin the per-thread behaviour:
the failing grid is named deterministically, and a valid batch run after a
failed one completes with the expected grid ids and lengths.
"""

from __future__ import annotations

import copy
from importlib import import_module
import json
from pathlib import Path

import numpy as np
import pytest

import supy as sp
from supy.data_model.core.physics_written import respell_options

_run_rust = import_module("supy._run_rust")

pytestmark = [
    pytest.mark.native,
    pytest.mark.rust,
    pytest.mark.core,
    pytest.mark.contract("C-ISOLATION", "C-NATIVE-ERROR"),
]

# ErrorHint code raised by the roughness calculation when the measurement
# height sits below the displacement height (z < zd): fatal, raised on every
# timestep. The driver stops the timestep at its flag check after storage
# heat (gh#1802), so this error is the one pending there; the stability
# scheme's error 32, which used to run later and overwrite it, no longer runs.
FATAL_CODE = 14
N_STEPS = 288 * 2  # two days at the sample 5-minute timestep


def _named_dump(sim) -> dict:
    """Dump the configuration with its options by name, as the bridge reads them."""
    document = sim.config.model_dump(exclude_none=True, mode="json")
    respell_options(document)
    return document


@pytest.fixture(scope="module")
def bridge_inputs():
    sim = sp.SUEWSSimulation.from_sample_data()
    df_forcing = sim._df_forcing.iloc[:N_STEPS]
    config_dict = _named_dump(sim)
    forcing_block = _run_rust._prepare_forcing_block(df_forcing)
    return {
        "rust": _run_rust._check_rust_available(),
        "config_dict": config_dict,
        "forcing_flat": forcing_block.ravel(order="C").tolist(),
        "len_sim": len(df_forcing),
    }


def _grid_json(
    config_dict: dict, gridiv: int, failing: bool, z: float | None = None
) -> str:
    site = copy.deepcopy(config_dict["sites"][0])
    site["gridiv"] = gridiv
    if failing:
        # Measurement height below the displacement height of the sample
        # site: the roughness calculation raises fatal ErrorHint 14 on the
        # first timestep.
        site["properties"]["z"] = {"value": 0.5}
    elif z is not None:
        site["properties"]["z"] = {"value": z}
    grid_dict = dict(config_dict)
    grid_dict["sites"] = [site]
    return json.dumps(grid_dict)


def _run_multi(inputs: dict, failing_flags: list[bool], max_workers: int):
    configs = [
        _grid_json(inputs["config_dict"], idx + 1, failing)
        for idx, failing in enumerate(failing_flags)
    ]
    return inputs["rust"].run_suews_multi(
        configs, inputs["forcing_flat"], inputs["len_sim"], max_workers
    )


def _describe_mismatch(label: str, left: bytes, right: bytes) -> str | None:
    """Constant-size explanation of how two byte blocks differ, or None.

    pytest's default explanation for ``assert left == right`` runs
    ``difflib.ndiff`` over the reprs of both operands, which is quadratic in
    the number of differing lines; on the multi-megabyte output blocks
    compared below it stalled the Windows API lane for the whole per-test
    budget (#1762). Reporting the first differing byte keeps a failing
    comparison cheap to explain.
    """
    if left == right:
        return None
    if len(left) != len(right):
        return f"{label} differ in length: {len(left)} vs {len(right)} bytes"
    diff = np.frombuffer(left, dtype=np.uint8) != np.frombuffer(right, dtype=np.uint8)
    positions = np.flatnonzero(diff)
    return (
        f"{label} differ at byte {int(positions[0])} of {len(left)} "
        f"({int(positions.size)} bytes differ)"
    )


def _as_bytes(value) -> bytes:
    return value.encode() if isinstance(value, str) else bytes(value)


def _assert_names_grid(exc_info, grid_index: int) -> None:
    message = str(exc_info.value)
    assert message.startswith(f"grid {grid_index}: "), message
    assert f"(code {FATAL_CODE})" in message, message


@pytest.mark.parametrize("trial", range(5))
def test_parallel_failure_names_the_failing_grid(bridge_inputs, trial):
    """A valid grid must never be reported as the failing one.

    Before gh#1736 the process-global flag set by grid 1 was copied into
    grid 0's state at the end of grid 0's next timestep, so the batch error
    was attributed to grid 0 in a large fraction of runs.
    """
    with pytest.raises(RuntimeError) as exc_info:
        _run_multi(bridge_inputs, [False, True, False, False], max_workers=4)
    _assert_names_grid(exc_info, 1)


def test_serial_and_parallel_name_the_same_grid(bridge_inputs):
    with pytest.raises(RuntimeError) as serial_exc:
        _run_multi(bridge_inputs, [False, True, False, False], max_workers=1)
    with pytest.raises(RuntimeError) as parallel_exc:
        _run_multi(bridge_inputs, [False, True, False, False], max_workers=4)
    assert str(serial_exc.value) == str(parallel_exc.value)


def test_failing_grid_survives_later_grid_resets(bridge_inputs):
    """More grids than workers: later grids start (and reset their own
    error store) while the failing grid is still running. The failure must
    still be reported, and against the right grid."""
    with pytest.raises(RuntimeError) as exc_info:
        _run_multi(bridge_inputs, [True] + [False] * 7, max_workers=2)
    _assert_names_grid(exc_info, 0)


def test_valid_batch_after_failure_runs_clean(bridge_inputs):
    """A failed parallel batch leaves no residue: the next valid batch runs to
    completion for every grid with the right grid ids and lengths."""
    with pytest.raises(RuntimeError):
        _run_multi(bridge_inputs, [False, True, False, False], max_workers=4)

    results = sorted(_run_multi(bridge_inputs, [False] * 4, max_workers=4))
    assert [r[0] for r in results] == [0, 1, 2, 3]
    assert all(r[3] == bridge_inputs["len_sim"] for r in results)
    assert all(len(r[1]) == len(results[0][1]) for r in results)


@pytest.fixture(scope="module")
def serial_reference(bridge_inputs):
    """Serial output per grid count, computed once and shared by every trial."""
    cache: dict[int, list] = {}

    def get(n_grids: int) -> list:
        if n_grids not in cache:
            cache[n_grids] = sorted(
                _run_multi(bridge_inputs, [False] * n_grids, max_workers=1)
            )
        return cache[n_grids]

    return get


@pytest.mark.parametrize("trial", range(5))
@pytest.mark.parametrize(
    ("n_grids", "max_workers"),
    [(4, 4), (8, 2)],
    ids=["one-worker-per-grid", "workers-reused-across-grids"],
)
def test_parallel_output_matches_serial(
    bridge_inputs, serial_reference, n_grids, max_workers, trial
):
    """Identical valid grids must give bit-identical output in serial and
    parallel execution, on every run.

    Before gh#1741 Fortran locals with declaration initialisers were
    implicitly SAVEd, so grids running on different threads shared them: the
    wet-bulb iteration flags in ``Lat_vap`` let one grid pick another grid's
    step size, and the first diverging row changed from run to run. The race
    does not fire on every run, hence the repeated trials; the two shapes
    cover a worker per grid and workers picking up a new grid after finishing
    one.
    """
    parallel = sorted(
        _run_multi(bridge_inputs, [False] * n_grids, max_workers=max_workers)
    )
    serial = serial_reference(n_grids)
    for parallel_result, serial_result in zip(parallel, serial, strict=True):
        idx_p, out_p, state_p, len_p, _warnings_p = parallel_result
        idx_s, out_s, state_s, len_s, _warnings_s = serial_result
        assert idx_p == idx_s
        assert len_p == len_s
        mismatch = _describe_mismatch("output blocks", bytes(out_p), bytes(out_s))
        assert mismatch is None, mismatch
        mismatch = _describe_mismatch(
            "state strings", _as_bytes(state_p), _as_bytes(state_s)
        )
        assert mismatch is None, mismatch


STEBBS_STEPS = 48  # four hours at the fixture 5-minute timestep
STEBBS_CONFIG = (
    Path(__file__).parent.parent / "fixtures" / "data_test" / "stebbs_test"
) / "sample_config.yml"


# Measurement heights that make the four STEBBS grids differ: the RSL air
# temperature and wind speed STEBBS reads at building height depend on z, so
# a grid computing from another grid's coupling inputs drifts from its own
# serial run rather than matching it by coincidence.
STEBBS_GRID_Z = [49.6, 54.6, 59.6, 64.6]


def _run_stebbs_grids(inputs: dict, max_workers: int) -> list:
    configs = [
        _grid_json(inputs["config_dict"], idx + 1, False, z=z)
        for idx, z in enumerate(STEBBS_GRID_Z)
    ]
    return sorted(
        inputs["rust"].run_suews_multi(
            configs, inputs["forcing_flat"], inputs["len_sim"], max_workers
        )
    )


@pytest.fixture(scope="module")
def stebbs_inputs():
    """Bridge inputs for four distinct STEBBS grids, plus their serial output."""
    sim = sp.SUEWSSimulation(STEBBS_CONFIG)
    # Before gh#1801 the shared coupling state was overwritten on every
    # timestep and parallel output diverged within the first 25 steps, so a
    # few hours of forcing are enough.
    df_forcing = sim.forcing.df.loc["2017-08-26"].iloc[:STEBBS_STEPS].copy()
    # The fixture uses -999 as a dry-period sentinel.
    df_forcing["rain"] = df_forcing["rain"].clip(lower=0)
    inputs = {
        "rust": _run_rust._check_rust_available(),
        "config_dict": _named_dump(sim),
        "forcing_flat": _run_rust
        ._prepare_forcing_block(df_forcing)
        .ravel(order="C")
        .tolist(),
        "len_sim": len(df_forcing),
    }
    inputs["serial"] = _run_stebbs_grids(inputs, max_workers=1)
    return inputs


def test_stebbs_grids_are_distinct(stebbs_inputs):
    """The perturbed measurement heights must produce different serial output
    per grid, or the parallel comparison below could pass by coincidence."""
    blocks = [bytes(result[1]) for result in stebbs_inputs["serial"]]
    assert len(set(blocks)) == len(blocks), "STEBBS grids gave identical output"


@pytest.mark.parametrize("trial", range(3))
def test_parallel_stebbs_output_matches_serial(stebbs_inputs, trial):
    """Each STEBBS grid must give bit-identical output in serial and parallel
    execution, on every run (gh#1801).

    STEBBS used to hand its per-timestep coupling inputs from
    ``stebbsonlinecouple`` to ``suewsstebbscouple`` through module variables
    shared by every grid thread; they now travel by argument. A race shows
    only when the scheduler interleaves grids, so the check is repeated, and
    the grids differ so that one grid reading another's inputs shows up as a
    departure from its own serial output; with the module-variable coupling
    all three trials failed.
    """
    serial = stebbs_inputs["serial"]
    parallel = _run_stebbs_grids(stebbs_inputs, max_workers=4)
    for parallel_result, serial_result in zip(parallel, serial, strict=True):
        assert parallel_result[0] == serial_result[0]
        mismatch = _describe_mismatch(
            "output blocks", bytes(parallel_result[1]), bytes(serial_result[1])
        )
        assert mismatch is None, mismatch


DISTINCT_STEPS = 288 * 7  # one week at the sample 5-minute timestep
# Measurement heights that make the sample grids differ: the stability
# corrections in the aerodynamic resistance depend on z, so a grid reading
# another grid's value gives a different QH from its own serial run.
DISTINCT_GRID_Z = [40.0, 45.0, 50.0, 55.0]
DISTINCT_REPEATS = 10


def _run_distinct_grids(inputs: dict, max_workers: int) -> list:
    configs = [
        _grid_json(inputs["config_dict"], idx + 1, False, z=z)
        for idx, z in enumerate(DISTINCT_GRID_Z)
    ]
    return sorted(
        inputs["rust"].run_suews_multi(
            configs, inputs["forcing_flat"], inputs["len_sim"], max_workers
        )
    )


@pytest.fixture(scope="module")
def distinct_inputs():
    """Bridge inputs for four distinct sample grids, plus their serial output."""
    sim = sp.SUEWSSimulation.from_sample_data()
    df_forcing = sim._df_forcing.iloc[:DISTINCT_STEPS]
    inputs = {
        "rust": _run_rust._check_rust_available(),
        "config_dict": _named_dump(sim),
        "forcing_flat": _run_rust
        ._prepare_forcing_block(df_forcing)
        .ravel(order="C")
        .tolist(),
        "len_sim": len(df_forcing),
    }
    inputs["serial"] = _run_distinct_grids(inputs, max_workers=1)
    return inputs


def test_distinct_grids_are_distinct(distinct_inputs):
    """The perturbed measurement heights must produce different serial output
    per grid, or the parallel comparison below could pass by coincidence."""
    blocks = [bytes(result[1]) for result in distinct_inputs["serial"]]
    assert len(set(blocks)) == len(blocks), "sample grids gave identical output"


def test_parallel_distinct_grids_match_serial(distinct_inputs):
    """Distinct grids must give bit-identical output in serial and parallel
    execution, on every one of repeated runs (gh#1926).

    ``AerodynamicResistance`` stored its heat stability correction in the
    module variable ``psih``, shared by every grid thread, between computing
    it and using it, so one grid could take another grid's value and its QH
    and QE departed from its serial run. Identical grids compute the same
    value and hide the race, hence the distinct measurement heights. With the
    shared variable, about two in three parallel runs of this set-up diverged
    in a checked build, so ten repeats miss it with a probability below 1e-4.
    """
    serial = distinct_inputs["serial"]
    list_mismatch = []
    for repeat in range(DISTINCT_REPEATS):
        parallel = _run_distinct_grids(distinct_inputs, max_workers=4)
        for parallel_result, serial_result in zip(parallel, serial, strict=True):
            assert parallel_result[0] == serial_result[0]
            mismatch = _describe_mismatch(
                f"run {repeat} grid {serial_result[0]} output blocks",
                bytes(parallel_result[1]),
                bytes(serial_result[1]),
            )
            if mismatch is not None:
                list_mismatch.append(mismatch)
    assert not list_mismatch, (
        f"{len(list_mismatch)} grid outputs of {DISTINCT_REPEATS} parallel runs "
        f"differ from serial; first: {list_mismatch[0]}"
    )


@pytest.mark.parametrize("failing_id", [2, 2**53 + 1])
def test_public_multi_grid_run_names_the_failing_grid(failing_id):
    """Public callers receive the site label; raw native callers use positions."""
    sim = sp.SUEWSSimulation.from_sample_data()
    config = sim.config
    base = config.sites[0]
    sites = []
    for idx in range(4):
        site = base.model_copy(deep=True)
        site.gridiv = idx + 1
        if idx == 1:
            site.gridiv = failing_id
            site.properties.z.value = 0.5
        sites.append(site)
    config.sites = sites
    df_forcing = sim._df_forcing.iloc[:N_STEPS]

    with pytest.raises(RuntimeError) as exc_info:
        _run_rust.run_suews_rust_multi(config, df_forcing, max_workers=4)
    _assert_names_grid(exc_info, failing_id)
