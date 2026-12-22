"""Exercise a targeted SPARTACUS configuration change on the existing sample.

This checks validation and execution, not agreement with observations.
The test changes only the radiation, storage-heat and diffuse-split options;
the vertical-layer geometry is the packaged sample's own.
"""

import numpy as np
import pytest
from supy.data_model.core.physics_written import respell_options

pytestmark = [pytest.mark.physics, pytest.mark.rust, pytest.mark.contract("C-RESPONSE")]


@pytest.mark.parametrize("split_method", ["perez", "reindl"])
def test_spartacus_config_patch_runs_and_reports_radiation(
    split_method, short_sample_sim
):
    sim = short_sample_sim()
    config = sim.config.model_dump(exclude_none=True, mode="json")
    respell_options(config)
    # The sample has no observed incoming longwave: select the air-derived mode.
    config["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "air"}}
    # SPARTACUS with buildings needs facet-resolved storage heat (gh#1834):
    # EHC replaces the sample's OHM.
    config["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    config["model"]["physics"]["kdown_split_method"] = split_method
    for key in ("_yaml_path", "_auto_generate_annotated", "_yaml_raw"):
        config.pop(key, None)
    sim.update_config(config, auto_load_forcing=False)

    assert sim.config.model.physics.net_radiation.value.value == 1003
    output = sim.run(end_date=sim.forcing.df.index[143], n_jobs=1)
    df = output.df
    qn = df["SUEWS", "QN"].to_numpy()
    assert qn.shape[0] == 144
    assert np.isfinite(qn).all()
    kup_spc = df["SPARTACUS", "Kup"].to_numpy()
    assert kup_spc.shape[0] == 144
    assert np.isfinite(kup_spc).all()
