"""Compatibility tests for the one retained procedural forwarding shim."""

from __future__ import annotations

from pathlib import Path
import warnings

import pandas as pd
import pytest

import supy._supy_module as supy_module

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API")]


class _ForcingResult:
    def __init__(self, df_forcing):
        self._df_forcing = df_forcing

    def to_dataframe(self, include_extras=False):
        assert include_extras is True
        return self._df_forcing


@pytest.mark.parametrize("units", [None, {"Tair": "K"}])
def test_load_forcing_grid_warns_and_forwards_to_simulation(monkeypatch, units):
    """The UMEP shim delegates YAML loading to ``SUEWSSimulation``."""
    df_forcing = pd.DataFrame({"Tair": [10.0]})
    calls = []

    class FakeSimulation:
        def __init__(self, path_init, *, units=None):
            calls.append((path_init, units))
            self.forcing = _ForcingResult(df_forcing)

    monkeypatch.setattr("supy.suews_sim.SUEWSSimulation", FakeSimulation)

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        result = supy_module.load_forcing_grid(
            "sample.yml",
            grid=0,
            df_state_init=object(),
            units=units,
        )

    assert result is df_forcing
    assert calls == [(Path("sample.yml"), units)]
    assert [item.category for item in caught] == [FutureWarning]
    assert "SUEWSSimulation(path).forcing" in str(caught[0].message)


def test_load_forcing_grid_rejects_namelist_input():
    """The public shim is deliberately limited to the supported YAML workflow."""
    with pytest.warns(FutureWarning):
        with pytest.raises(ValueError, match="YAML configuration"):
            supy_module.load_forcing_grid("RunControl.nml", grid=0)


def test_load_forcing_grid_says_why_forcing_failed_to_load(monkeypatch):
    """The shim passes on the reason the simulation recorded."""

    class FakeSimulation:
        forcing = None

        def __init__(self, path_init, *, units=None):
            pass

        def _forcing_load_error(self):
            return "Could not load forcing from config: the file has gaps"

    monkeypatch.setattr("supy.suews_sim.SUEWSSimulation", FakeSimulation)
    with pytest.warns(FutureWarning):
        with pytest.raises(RuntimeError, match="the file has gaps"):
            supy_module.load_forcing_grid("sample.yml", grid=0)
