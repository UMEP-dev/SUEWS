"""Regression tests for the metabolic term in STEBBS ``QEC_bldg`` (GH#1881).

Occupants release ``metabolic_rate`` in total; STEBBS splits it by
``ratio_latent_sensible`` into a sensible part (``QH_metabolism_FA``) and a
latent part. ``QEC_bldg_FA`` carries the whole metabolic release, so it equals
the other consumption terms plus ``QH_metabolism_FA * (1 + ratio)``, and its
metabolic share does not depend on the ratio.

The hot-water efficiency half of GH#1881 is covered by
``test_stebbs_parameter_wiring.py::test_hot_water_energy_consumption_uses_water_heater_efficiency``.
"""

from importlib import import_module
from pathlib import Path

import numpy as np
import pytest

import supy as sp

pytestmark = [
    pytest.mark.physics,
    pytest.mark.core,
    pytest.mark.contract("C-BALANCE", "C-OUTPUT"),
]

STEBBS_CONFIG = (
    Path(__file__).parents[1]
    / "fixtures"
    / "data_test"
    / "stebbs_test"
    / "sample_config.yml"
)

N_STEPS = 6
LATENT_RATIO = 0.5

NON_METABOLIC_TERMS = (
    "QEC_heating_FA",
    "QEC_cooling_FA",
    "QEC_dhw_FA",
    "QH_appliance_FA",
    "QH_lighting_FA",
)


_BRIDGE_MODULES = ("supy.suews_bridge", "suews_bridge")


def _rust_library_available() -> bool:
    """Return True when the Rust Python bridge exposes run_suews().

    Only a bridge module that is genuinely absent counts as "not available".
    Any other import failure (a missing dependency inside the extension, an
    ABI or loader error, an initialisation error) propagates, so a broken
    compiled extension fails collection loudly instead of skipping the tests.
    """
    for module_name in _BRIDGE_MODULES:
        try:
            module = import_module(module_name)
        except ModuleNotFoundError as exc:
            if exc.name == module_name:
                continue
            raise
        if hasattr(module, "run_suews"):
            return True
    return False


requires_rust = pytest.mark.skipif(
    not _rust_library_available(), reason="Rust backend not available"
)


def _run_probe(latent_ratio):
    """Run six native steps of the STEBBS fixture with the given latent ratio."""
    simulation = sp.SUEWSSimulation(STEBBS_CONFIG)
    forcing = simulation.forcing.df.loc["2017-08-26"].iloc[:N_STEPS].copy()
    # The fixture forcing carries -999 rain; the probe needs a dry, valid slice.
    forcing["rain"] = 0.0
    stebbs = simulation.config.sites[0].properties.stebbs
    stebbs.ratio_latent_sensible.value = latent_ratio
    simulation.update_config(simulation.config, auto_load_forcing=False)
    simulation.update_forcing(forcing)
    output = simulation.run(
        start_date=forcing.index[0], end_date=forcing.index[-1], n_jobs=1
    )
    return output.df.STEBBS


def _metabolic_share(stebbs_out):
    """Return QEC_bldg minus every non-metabolic consumption term."""
    others = sum(stebbs_out[name].to_numpy() for name in NON_METABOLIC_TERMS)
    return stebbs_out["QEC_bldg_FA"].to_numpy() - others


@requires_rust
def test_qec_includes_latent_metabolism():
    """QEC_bldg adds the latent metabolic heat to the sensible part."""
    out = _run_probe(LATENT_RATIO)
    qh_metab = out["QH_metabolism_FA"].to_numpy()

    assert len(qh_metab) == N_STEPS
    assert (qh_metab > 0.0).all(), "the probe needs occupants present"
    # A sensible-only QEC would give qh_metab here, a third less than expected.
    np.testing.assert_allclose(
        _metabolic_share(out),
        qh_metab * (1.0 + LATENT_RATIO),
        rtol=1e-10,
        atol=1e-10,
    )


@requires_rust
def test_qec_metabolic_share_does_not_depend_on_latent_ratio():
    """Changing the latent/sensible split moves QH_metabolism but not the total."""
    sensible_only = _run_probe(0.0)
    with_latent = _run_probe(LATENT_RATIO)

    np.testing.assert_allclose(
        with_latent["QH_metabolism_FA"].to_numpy() * (1.0 + LATENT_RATIO),
        sensible_only["QH_metabolism_FA"].to_numpy(),
        rtol=1e-10,
        atol=1e-10,
    )
    np.testing.assert_allclose(
        _metabolic_share(with_latent),
        _metabolic_share(sensible_only),
        rtol=1e-10,
        atol=1e-10,
    )
