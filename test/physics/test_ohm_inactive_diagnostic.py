"""Ordinary OHM must not advance or expose inactive conductive diagnostics."""

import numpy as np
import pandas as pd
import pytest

from supy import SUEWSSimulation

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-RESPONSE", "C-RESTART"),
]

DIAGNOSTICS = [
    f"Ts_{surface}_dyohm"
    for surface in ("Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water")
]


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
    resumed = SUEWSSimulation.from_checkpoint(split.config, checkpoint)
    resumed.update_forcing(forcing.iloc[half:])
    second = resumed.run(
        start_date=forcing.index[half], end_date=forcing.index[-1], n_jobs=1
    )
    return continuous, first, second


def test_ohm_inactive_diagnostic_restart(ohm_continuation):
    """Missing diagnostics survive aggregation and restart without warning spam."""
    continuous, first, second = ohm_continuation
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
