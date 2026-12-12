"""Ordinary OHM must not advance or expose inactive conductive diagnostics."""

from math import prod

import numpy as np
import pandas as pd
import pytest

from supy import SUEWSCheckpoint, SUEWSSimulation

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE", "C-RESTART"),
]

DIAGNOSTICS = [
    f"Ts_{surface}_dyohm"
    for surface in ("Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water")
]


def _inactive_slots(payload):
    """Locate the two DyOHM arrays in HeatState::to_flat_checked packing order."""
    heat = payload["grid_states"]["1"]["state"]["members"]["heat_state"]
    assert heat["schema_version"] == 1
    dims = heat["dims"]
    assert dims["temp_surf_dyohm"] == [7, 5]
    assert dims["tsfc_surf_dyohm"] == [7]
    # The serialised dims mapping is alphabetical, unlike the flat values.
    slots = []
    offset = 0
    for field in (
        "temp_roof",
        "temp_wall",
        "temp_surf",
        "temp_surf_dyohm",
        "tsfc_roof",
        "tsfc_wall",
        "tsfc_surf",
        "tsfc_surf_dyohm",
    ):
        end = offset + prod(dims[field])
        if field in {"temp_surf_dyohm", "tsfc_surf_dyohm"}:
            slots.extend(range(offset, end))
        offset = end
    return heat["values"], slots


def _assert_inactive_temperatures(payload, expected):
    values, slots = _inactive_slots(payload)
    assert [values[i] for i in slots] == expected


def _set_inactive_temperatures(payload, temperatures):
    values, slots = _inactive_slots(payload)
    for slot, value in zip(slots, temperatures, strict=True):
        values[slot] = value


@pytest.fixture(scope="module", params=[300, 600])
def ohm_continuation(sample_yaml_path, tmp_path_factory, request):
    """Run each matched timestep once for the output and restart assertions."""
    tstep = request.param
    tmp_path = tmp_path_factory.mktemp(f"ohm-{tstep}")
    sim = SUEWSSimulation(sample_yaml_path)
    sim.update_config({"model": {"control": {"tstep": tstep}}})
    # Reprepare the original weather at the selected integration interval.
    forcing_path = sample_yaml_path.parent / "Kc_2012_data_60.txt"
    sim.update_forcing(forcing_path)
    forcing = sim.forcing.df.iloc[: 7200 // tstep].copy()
    first_air = forcing["Tair"].iloc[0]
    sim.update_forcing(forcing)
    continuous = sim.run(
        start_date=forcing.index[0], end_date=forcing.index[-1], n_jobs=1
    )

    split = SUEWSSimulation(sample_yaml_path)
    split.update_config({"model": {"control": {"tstep": tstep}}})
    half = len(forcing) // 2
    split.update_forcing(forcing.iloc[:half])
    first = split.run(
        start_date=forcing.index[0], end_date=forcing.index[half - 1], n_jobs=1
    )
    checkpoint = tmp_path / "ohm.json"
    first.checkpoint.to_file(checkpoint)

    def resume(source):
        resumed = SUEWSSimulation.from_checkpoint(split.config, source)
        resumed.update_forcing(forcing.iloc[half:])
        return resumed.run(
            start_date=forcing.index[half], end_date=forcing.index[-1], n_jobs=1
        )

    second = resume(checkpoint)
    # Use a separate decoded copy so the real disk restart remains a control.
    modified = first.checkpoint.to_dict()
    distinct = [20.0 + i / 8 for i in range(42)]
    _set_inactive_temperatures(modified, distinct)
    perturbed = resume(SUEWSCheckpoint.from_dict(modified))
    return continuous, first, second, first_air, perturbed, distinct


def test_ohm_inactive_diagnostic_restart(ohm_continuation):
    """Missing diagnostics survive aggregation and restart without warning spam."""
    continuous, first, second, first_air, perturbed, distinct = ohm_continuation
    for run in (first, continuous, second):
        _assert_inactive_temperatures(run.checkpoint.to_dict(), [first_air] * 42)
    _assert_inactive_temperatures(perturbed.checkpoint.to_dict(), distinct)
    pd.testing.assert_frame_equal(perturbed.df, second.df, check_exact=True)
    assert continuous.SUEWS[DIAGNOSTICS].isna().all().all()
    assert continuous.resample("1h").SUEWS[DIAGNOSTICS].isna().all().all()
    assert np.isfinite(continuous.SUEWS[["QS", "QN", "QH", "QE", "Ts"]]).all().all()
    assert not continuous.kernel_warnings["location"].eq("cal_tsfc_dyohm").any()

    pd.testing.assert_frame_equal(
        pd.concat([first.df, second.df]), continuous.df, check_exact=True
    )
    actual = second.checkpoint.to_dict()
    expected = continuous.checkpoint.to_dict()
    actual.pop("created_at")
    expected.pop("created_at")
    assert actual == expected

    # Every other checkpoint value must also be independent of inactive state.
    _set_inactive_temperatures(expected, distinct)
    modified = perturbed.checkpoint.to_dict()
    modified.pop("created_at")
    assert modified == expected
