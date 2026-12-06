"""A legacy ``df_state`` with a bad irrigation weekday flag is refused (gh#517).

``SUEWSSimulation.from_state`` keeps the frame and rebuilds the configuration
when it is needed, so the refusal comes from ``check_readiness`` or ``run``,
before the kernel.
"""

from __future__ import annotations

import pytest

from supy import SUEWSSimulation

pytestmark = [pytest.mark.native, pytest.mark.contract("C-VALID", "C-API")]


@pytest.fixture(scope="module")
def _sample() -> SUEWSSimulation:
    return SUEWSSimulation.from_sample_data()


def _from_state_with_fractional_monday(sample: SUEWSSimulation) -> SUEWSSimulation:
    """The sample (modelled water use) with Monday's flag set to 0.5 in its state."""
    df_state = sample.state_init.copy()
    df_state[("daywat", "(1,)")] = 0.5  # (1,) is Monday
    return SUEWSSimulation.from_state(df_state)


def test_check_readiness_reports_fractional_flag(_sample: SUEWSSimulation) -> None:
    report = _from_state_with_fractional_monday(_sample).check_readiness()

    assert not report.is_valid
    messages = [
        issue.message
        for phase in report.phases
        for issue in phase.issues
        if issue.code == "C.CONFIG_CONSISTENCY.NO_CONFIG"
    ]
    assert any("monday=0.5" in message for message in messages), report.errors


def test_run_refuses_fractional_flag(_sample: SUEWSSimulation) -> None:
    sim = _from_state_with_fractional_monday(_sample)
    sim.update_forcing(_sample.forcing.df)

    with pytest.raises(ValueError, match=r"monday=0\.5"):
        sim.run(n_jobs=1)
