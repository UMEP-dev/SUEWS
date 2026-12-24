"""Unit tests for rule-catalogue enforcement and hash caching in ``SUEWSSimulation.run()`` (#2623)."""

from __future__ import annotations

import copy
from importlib.resources import files
from pathlib import Path
from typing import Any

import pandas as pd
import pytest
import yaml

import supy
from supy import SUEWSSimulation
from supy._run_rust import KernelWarningLog  # ruff: ignore[import-private-name]
from supy.data_model import RefValue
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation.engine import ValidationEngine
from supy.data_model.validation.readiness import (
    clear_simulation_validation_cache,
    config_validation_hash,
    validate_simulation_config_catalogue,
)
import supy.suews_sim as sim_mod

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-API"),
]


def _load_sample_dict() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _stub_run_backend(monkeypatch: pytest.MonkeyPatch, calls: list[int]) -> None:
    """Stub the Rust execution boundary so ``sim.run()`` can be exercised in unit tests."""
    monkeypatch.setattr(sim_mod, "_check_rust_available", lambda: None)
    monkeypatch.setattr(
        sim_mod,
        "run_suews_rust_chunked",
        lambda **kwargs: (
            calls.append(1) or pd.DataFrame(),
            {},
            KernelWarningLog(),
        ),
    )


def _make_stubbed_sim(
    data: dict[str, Any], *, n_steps: int = 2
) -> SUEWSSimulation:
    sim_sample = SUEWSSimulation.from_sample_data()
    forcing = sim_sample.forcing.df.iloc[:n_steps].copy()
    cfg = copy.deepcopy(data)
    cfg["model"]["control"]["forcing"]["file"] = None
    cfg["model"]["control"]["start_time"] = str(forcing.index[0])
    cfg["model"]["control"]["end_time"] = str(forcing.index[-1])
    sim = SUEWSSimulation(cfg)
    sim.update_forcing(forcing)
    return sim


def test_run_refuses_blocking_catalogue_issue_matching_validate_config(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """``sim.run()`` refuses a config that ``validate_config`` marks ``cannot_run``."""
    clear_simulation_validation_cache()
    bad = _load_sample_dict()
    bad["sites"][0]["properties"]["z"] = {"value": 5.0}

    # Confirm the gap #2623 closes: SUEWSConfig + validate_for_engine() accept this,
    # whereas validate_config() reports a blocking config_runnable catalogue failure.
    cfg_obj = SUEWSConfig.from_dict(copy.deepcopy(bad))
    cfg_obj.validate_for_engine()
    report = supy.validate_config(
        cfg_obj, mode="dev", forcing="off", science_fixes="off"
    )
    assert report.verdict == "cannot_run"
    assert not report.is_config_runnable

    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)
    sim = _make_stubbed_sim(bad)

    with pytest.raises(ValueError, match=r"forcing_height|forcing height"):
        sim.run(_validate_forcing=False)
    assert rust_calls == []


def test_run_allows_non_blocking_catalogue_warnings(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Non-blocking warnings (such as experimental snow in dev mode) do not block ``run()``."""
    clear_simulation_validation_cache()
    warn_cfg = _load_sample_dict()
    warn_cfg["model"]["physics"]["snow"] = True

    report = supy.validate_config(
        copy.deepcopy(warn_cfg), mode="dev", forcing="off", science_fixes="off"
    )
    assert report.is_config_runnable
    assert report.has_warnings

    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)
    sim = _make_stubbed_sim(warn_cfg)
    sim.run(_validate_forcing=False)
    assert len(rust_calls) == 1


def test_run_caches_catalogue_verdict_by_config_hash_and_invalidates_on_change(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Repeated ``sim.run()`` calls reuse the hash-cached verdict; mutations invalidate it."""
    clear_simulation_validation_cache()
    validate_calls: list[int] = []
    orig_validate = ValidationEngine.validate

    def _counting_validate(self, *args, **kwargs):
        validate_calls.append(1)
        return orig_validate(self, *args, **kwargs)

    monkeypatch.setattr(ValidationEngine, "validate", _counting_validate)

    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)

    good = _load_sample_dict()
    sim = _make_stubbed_sim(good)

    # First run evaluates the catalogue once.
    sim.run(_validate_forcing=False)
    assert len(validate_calls) == 1
    assert len(rust_calls) == 1

    # Second run on the unchanged config hits the hash cache.
    sim.run(_validate_forcing=False)
    assert len(validate_calls) == 1
    assert len(rust_calls) == 2

    # A separate simulation with the same configuration content also hits the cache.
    sim_same = _make_stubbed_sim(good)
    sim_same.run(_validate_forcing=False)
    assert len(validate_calls) == 1
    assert len(rust_calls) == 3

    # In-memory mutation invalidates the hash and triggers re-validation.
    sim.config.sites[0].properties.z = RefValue(5.0)
    with pytest.raises(ValueError, match=r"forcing_height|forcing height"):
        sim.run(_validate_forcing=False)
    assert len(validate_calls) == 2
    assert len(rust_calls) == 3

    # Re-running the same broken config hits the cached refusal without re-validating.
    with pytest.raises(ValueError, match=r"forcing_height|forcing height"):
        sim.run(_validate_forcing=False)
    assert len(validate_calls) == 2

    # Fixing the config via update_config invalidates the hash again and succeeds.
    sim.update_config(
        {"sites": {0: {"properties": {"z": 40.0}}}},
        auto_load_forcing=False,
    )
    sim.run(_validate_forcing=False)
    assert len(validate_calls) == 3
    assert len(rust_calls) == 4


def test_config_validation_hash_distinguishes_types_nulls_and_base_dir(
    tmp_path: Path,
) -> None:
    """Config hash avoids collisions across type differences, explicit nulls, and base dirs."""
    base = _load_sample_dict()
    cfg_a = SUEWSConfig.from_dict(copy.deepcopy(base))
    cfg_b = SUEWSConfig.from_dict(copy.deepcopy(base))
    hash_a = config_validation_hash(cfg_a)
    assert hash_a is not None
    assert hash_a == config_validation_hash(cfg_b)

    # Explicit None vs resolved default changes hash.
    cfg_null = SUEWSConfig.from_dict(copy.deepcopy(base))
    cfg_null.model.physics.__dict__["storage_heat"] = None
    assert config_validation_hash(cfg_null) != hash_a

    # Different _yaml_path parent directories change hash because relative
    # forcing resolution depends on base_dir.
    dir_1 = tmp_path / "d1"
    dir_2 = tmp_path / "d2"
    dir_1.mkdir()
    dir_2.mkdir()
    cfg_a._yaml_path = str(dir_1 / "config.yml")
    cfg_b._yaml_path = str(dir_2 / "config.yml")
    assert config_validation_hash(cfg_a) != config_validation_hash(cfg_b)

    # Different filenames in the same directory share the same base_dir hash.
    cfg_b._yaml_path = str(dir_1 / "other.yml")
    assert config_validation_hash(cfg_a) == config_validation_hash(cfg_b)

    # Cyclic object graph returns None (falls back to uncached validation safely).
    cfg_cyclic = SUEWSConfig.from_dict(copy.deepcopy(base))
    cyclic_dict: dict[str, Any] = {}
    cyclic_dict["self"] = cyclic_dict
    cfg_cyclic.sites[0].properties.land_cover.paved.alb = cyclic_dict
    assert config_validation_hash(cfg_cyclic) is None


def test_incomplete_verdict_is_not_cached_and_refuses_run(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """An ``incomplete`` verdict refuses execution and is not cached across retries."""
    clear_simulation_validation_cache()
    cfg = SUEWSConfig.from_dict(_load_sample_dict())

    class _FakeIncompleteReport:
        verdict = "incomplete"
        is_config_runnable = False
        incomplete_rules = ("dummy_rule",)

        @staticmethod
        def partition_findings():
            return [], []

    calls: list[int] = []
    monkeypatch.setattr(
        ValidationEngine,
        "validate",
        lambda self, *args, **kwargs: (calls.append(1), _FakeIncompleteReport())[1],
    )

    with pytest.raises(ValueError, match="dummy_rule"):
        validate_simulation_config_catalogue(cfg)
    with pytest.raises(ValueError, match="dummy_rule"):
        validate_simulation_config_catalogue(cfg)
    assert len(calls) == 2


def test_run_bypasses_cache_when_missing_bounds_depend_on_forcing_file(
    tmp_path: Path,
) -> None:
    """Replacing a forcing file at the same path re-evaluates year-dependent rules."""
    clear_simulation_validation_cache()
    forcing_path = tmp_path / "forcing.txt"
    header = (
        "iy id it imin qn qh qe qs qf U RH Tair pres rain kdown "
        "snow ldown fcld wuh sm lai kdiff kdir wdir\n"
    )
    row_tpl = (
        "{year} 1 {hour} 0 -999 -999 -999 -999 -999 4.0 80.0 10.0 "
        "100.0 0 0.0 -999 -999 -999 -999 -999 -999 -999 -999 -999\n"
    )
    forcing_path.write_text(
        header
        + row_tpl.format(year=2012, hour=1)
        + row_tpl.format(year=2012, hour=2),
        encoding="utf-8",
    )

    data = _load_sample_dict()
    data["model"]["control"]["start_time"] = None
    data["model"]["control"]["end_time"] = None
    data["model"]["control"]["forcing"]["file"] = {"value": str(forcing_path)}
    # Enable irrigation so ie_end=366 is validated: valid in leap year 2012, invalid in 2013.
    data["sites"][0]["properties"]["irrigation"]["daywat"]["monday"] = 1.0
    cfg = SUEWSConfig.from_dict(data)

    validate_simulation_config_catalogue(cfg)

    forcing_path.write_text(
        header
        + row_tpl.format(year=2013, hour=1)
        + row_tpl.format(year=2013, hour=2),
        encoding="utf-8",
    )

    with pytest.raises(ValueError, match=r"366|ie_end|irrigation"):
        validate_simulation_config_catalogue(cfg)


def test_run_uses_loaded_forcing_bounds_over_stale_forcing_file(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Public ``sim.run()`` uses runtime forcing bounds when config dates are omitted."""
    clear_simulation_validation_cache()
    stale_2013 = tmp_path / "forcing_2013.txt"
    header = (
        "iy id it imin qn qh qe qs qf U RH Tair pres rain kdown "
        "snow ldown fcld wuh sm lai kdiff kdir wdir\n"
    )
    row_tpl = (
        "{year} 1 {hour} 0 -999 -999 -999 -999 -999 4.0 80.0 10.0 "
        "100.0 0 0.0 -999 -999 -999 -999 -999 -999 -999 -999 -999\n"
    )
    stale_2013.write_text(
        header
        + row_tpl.format(year=2013, hour=1)
        + row_tpl.format(year=2013, hour=2),
        encoding="utf-8",
    )

    sim_sample = SUEWSSimulation.from_sample_data()
    forcing_2012 = sim_sample.forcing.df.iloc[:2].copy()
    forcing_2013 = forcing_2012.copy()
    forcing_2013.index += pd.DateOffset(years=1)

    data = _load_sample_dict()
    data["model"]["control"]["start_time"] = None
    data["model"]["control"]["end_time"] = None
    data["model"]["control"]["forcing"]["file"] = {"value": str(stale_2013)}
    # Active irrigation with ie_end=366 is valid in 2012 (leap year) and invalid in 2013.
    data["sites"][0]["properties"]["irrigation"]["daywat"]["monday"] = 1.0

    validate_calls: list[int] = []
    orig_validate = ValidationEngine.validate

    def _counting_validate(self, *args, **kwargs):
        validate_calls.append(1)
        return orig_validate(self, *args, **kwargs)

    monkeypatch.setattr(ValidationEngine, "validate", _counting_validate)
    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)

    sim = SUEWSSimulation()
    sim.update_config(data, auto_load_forcing=False)
    sim.update_forcing(forcing_2012)

    # Runtime leap-year DataFrame overrides the stale 2013 file on disk and caches.
    sim.run(_validate_forcing=False)
    sim.run(_validate_forcing=False)
    assert len(validate_calls) == 1
    assert len(rust_calls) == 2

    # Switching runtime forcing to non-leap-year 2013 invalidates cache and refuses.
    sim.update_forcing(forcing_2013)
    with pytest.raises(ValueError, match=r"366|ie_end|irrigation"):
        sim.run(_validate_forcing=False)
    assert len(validate_calls) == 2
    assert len(rust_calls) == 2


def test_run_refuses_mixed_canopy_rsl_height_above_bldgh(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Tall trees raising effective RSL canopy height above z block active RSL runs."""
    clear_simulation_validation_cache()
    cfg = _load_sample_dict()
    site_props = cfg["sites"][0]["properties"]
    lc = site_props["land_cover"]
    # bldgh=10 < z=16, but tall evergreen trees lift zH_RSL > 16 under active RSL.
    lc["paved"]["sfr"] = {"value": 0.50}
    lc["bldgs"]["sfr"] = {"value": 0.25}
    lc["bldgs"]["bldgh"] = {"value": 10.0}
    lc["evetr"]["sfr"] = {"value": 0.25}
    lc["evetr"]["height_evergreen_tree"] = {"value": 30.0}
    lc["dectr"]["sfr"] = {"value": 0.0}
    lc["grass"]["sfr"] = {"value": 0.0}
    lc["bsoil"]["sfr"] = {"value": 0.0}
    lc["water"]["sfr"] = {"value": 0.0}
    site_props["z"] = {"value": 16.0}
    # The sample's 14.2 leaves less than z0m_in between zdm_in and z.
    site_props["zdm_in"] = {"value": 10.0}
    cfg["model"]["physics"]["roughness_sublayer"] = {"value": "variable"}
    cfg["model"]["physics"]["stability"] = {"value": "CN98"}

    report = supy.validate_config(
        copy.deepcopy(cfg), mode="dev", forcing="off", science_fixes="off"
    )
    assert report.verdict == "cannot_run"
    assert not report.is_config_runnable

    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)
    sim = _make_stubbed_sim(cfg)
    with pytest.raises(ValueError, match=r"zH_RSL|forcing_height"):
        sim.run(_validate_forcing=False)
    assert rust_calls == []

    # Under MOST (roughness_sublayer=0), z > bldgh is advisory only and runs cleanly.
    cfg_most = copy.deepcopy(cfg)
    cfg_most["model"]["physics"]["roughness_sublayer"] = {"value": "most"}
    sim_most = _make_stubbed_sim(cfg_most)
    sim_most.run(_validate_forcing=False)
    assert len(rust_calls) == 1


def _error_rule_ids(report: Any) -> set[str]:
    """Return the rule ids of the ERROR findings in a readiness report.

    Tests read rule ids rather than the overall verdict, which also depends
    on whether the lane's build has the Rust backend.
    """
    return {f["rule_id"] for f in report.findings if f["severity"] == "ERROR"}


def _clipped_calendar_sim(
    monkeypatch: pytest.MonkeyPatch, request_year: int, forcing_year: int
) -> tuple[SUEWSSimulation, list[int]]:
    """Return a stubbed simulation whose request is clipped to one year of forcing.

    The request starts on 31 December of *request_year*, before the forcing's
    first row in *forcing_year*, so clipping keeps only the forcing's year.
    Irrigation is active with ``ie_end=366``, valid only in a leap year.
    """
    clear_simulation_validation_cache()
    forcing = SUEWSSimulation.from_sample_data().forcing.df.iloc[:2].copy()
    forcing.index += pd.DateOffset(years=forcing_year - 2012)
    data = _load_sample_dict()
    data["model"]["control"]["forcing"]["file"] = None
    data["model"]["control"]["start_time"] = f"{request_year}-12-31"
    data["model"]["control"]["end_time"] = str(forcing.index[-1])
    data["sites"][0]["properties"]["irrigation"]["daywat"]["monday"] = 1.0
    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)
    sim = SUEWSSimulation(data)
    sim.update_forcing(forcing)
    return sim, rust_calls


def test_run_judges_clipped_run_on_non_leap_forcing_year(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """A request from leap-year 2012 clipped to 2013 forcing is judged on 2013 (#2836)."""
    sim, rust_calls = _clipped_calendar_sim(monkeypatch, 2012, 2013)
    # check_readiness() with the same clipping reaches the same verdict.
    assert "irrigation" in _error_rule_ids(sim.check_readiness(clip_to_forcing=True))
    with pytest.raises(ValueError, match=r"366|ie_end|irrigation"):
        sim.run(clip_to_forcing=True, _validate_forcing=False)
    assert rust_calls == []


def test_run_judges_clipped_run_on_leap_forcing_year(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """A request from non-leap 2011 clipped to 2012 forcing is judged on 2012 (#2836)."""
    sim, rust_calls = _clipped_calendar_sim(monkeypatch, 2011, 2012)
    assert "irrigation" not in _error_rule_ids(
        sim.check_readiness(clip_to_forcing=True)
    )
    sim.run(clip_to_forcing=True, _validate_forcing=False)
    assert rust_calls == [1]


def test_check_readiness_judges_explicit_run_dates(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """``check_readiness(start_date=..., end_date=...)`` judges those dates, as ``run()`` does (#2836)."""
    sim, _ = _clipped_calendar_sim(monkeypatch, 2010, 2012)
    sim.update_config(
        {"model": {"control": {"start_time": "2011-01-01", "end_time": "2011-12-31"}}}
    )
    forcing = sim.forcing.df
    assert "irrigation" in _error_rule_ids(sim.check_readiness())
    report = sim.check_readiness(
        start_date=str(forcing.index[0]), end_date=str(forcing.index[-1])
    )
    assert "irrigation" not in _error_rule_ids(report)


def test_check_readiness_keeps_omitted_dates_for_run_period_check() -> None:
    """Forcing-derived bounds reach the catalogue only, not the run-period check (#2836).

    With ``start_time`` / ``end_time`` omitted, the catalogue is judged on the
    loaded forcing's dates; the run-period check must still see the omitted
    bounds, or the date-only end (the last row's day) would ask for a day of
    forcing that is not loaded.
    """
    clear_simulation_validation_cache()
    forcing = SUEWSSimulation.from_sample_data().forcing.df.iloc[: 3 * 288].copy()
    data = _load_sample_dict()
    data["model"]["control"]["forcing"]["file"] = None
    data["model"]["control"]["start_time"] = None
    data["model"]["control"]["end_time"] = None
    sim = SUEWSSimulation(data)
    sim.update_forcing(forcing)
    report = sim.check_readiness()
    # The runtime run-period check ran (the configuration pass skips it).
    assert any(
        r["rule_id"] == "run_period" and r["status"] == "completed"
        for r in report.rule_evaluations
    )
    assert "run_period" not in _error_rule_ids(report)

def _forcing_height_errors(cfg: dict[str, Any]) -> list[str]:
    """Return the forcing_height error messages ``validate_config`` reports."""
    report = supy.validate_config(
        copy.deepcopy(cfg), mode="dev", forcing="off", science_fixes="off"
    )
    return [
        f["message"]
        for f in report.findings
        if f["rule_id"] == "forcing_height" and f["severity"] == "ERROR"
    ]


def _rsl_land_cover(cfg: dict[str, Any], **sfr: float) -> dict[str, Any]:
    """Set every surface fraction of site 0, zero for those not named."""
    lc = cfg["sites"][0]["properties"]["land_cover"]
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
        lc[surf]["sfr"] = {"value": sfr.get(surf, 0.0)}
    cfg["model"]["physics"]["stability"] = {"value": "CN98"}
    return lc


def test_rsl_activation_uses_single_precision_kernel_thresholds(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """PAI just under float32(0.68) activates RSL, as in the kernel (#2836).

    With ``bldgs.sfr=0.544`` and ``evetr.sfr=0.2`` the kernel's PAI is
    0.6800000014 (evergreen porosity float32(0.32)), below float32(0.68), so
    RSL runs with ``zH_RSL = 16 m`` and ``z = 15 m`` breaks the kernel's
    ``z > zH_RSL`` guard (error 119).
    """
    clear_simulation_validation_cache()
    cfg = _load_sample_dict()
    lc = _rsl_land_cover(cfg, paved=0.256, bldgs=0.544, evetr=0.2)
    lc["bldgs"]["bldgh"] = {"value": 10.0}
    lc["evetr"]["height_evergreen_tree"] = {"value": 40.0}
    cfg["sites"][0]["properties"]["z"] = {"value": 15.0}
    cfg["model"]["physics"]["roughness_sublayer"] = {"value": "variable"}

    errors = _forcing_height_errors(cfg)
    assert any("zH_RSL=16.00" in msg for msg in errors), errors

    # Evergreen trees alone at the lower bound: PAI is 0.1000000025 with the
    # kernel's float32(0.32) porosity, above float32(0.1), so RSL runs; with
    # porosity 0.32 in double it would be 0.1000000015, at the bound, and off.
    cfg_low = _load_sample_dict()
    lc_low = _rsl_land_cover(cfg_low, paved=0.8529411743, evetr=0.1470588257)
    lc_low["evetr"]["height_evergreen_tree"] = {"value": 30.0}
    cfg_low["sites"][0]["properties"]["z"] = {"value": 25.0}
    cfg_low["model"]["physics"]["roughness_sublayer"] = {"value": "variable"}
    errors_low = _forcing_height_errors(cfg_low)
    assert any("zH_RSL=30.00" in msg for msg in errors_low), errors_low

    # PAI 0.100000001 lies between 0.1 and float32(0.1): the kernel keeps MOST,
    # so the 25 m canopy of buildings (10 m) and bare deciduous trees (40 m,
    # porosity 0) does not bind z = 21 m.
    cfg_off = _load_sample_dict()
    lc_off = _rsl_land_cover(
        cfg_off, paved=0.899999999, bldgs=0.05, dectr=0.050000001
    )
    lc_off["bldgs"]["bldgh"] = {"value": 10.0}
    lc_off["dectr"]["height_deciduous_tree"] = {"value": 40.0}
    cfg_off["sites"][0]["initial_states"]["dectr"]["porosity_id"] = {"value": 0.0}
    cfg_off["sites"][0]["properties"]["z"] = {"value": 21.0}
    cfg_off["model"]["physics"]["roughness_sublayer"] = {"value": "variable"}
    assert _forcing_height_errors(cfg_off) == []

    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)
    with pytest.raises(ValueError, match=r"zH_RSL|forcing_height"):
        _make_stubbed_sim(cfg).run(_validate_forcing=False)
    assert rust_calls == []


def test_rsl_omitted_porosity_id_uses_state_default(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Omitted ``porosity_id`` takes the state default in raw YAML and ``run()`` alike (#2836).

    With the default 0.2: PAI 0.6, ``zH_RSL = 23.33 m``, so ``z = 21 m`` fails.
    The old fallback to ``porosity_min_deciduous`` (0.6 here) gave 20 m and passed.
    """
    clear_simulation_validation_cache()
    cfg = _load_sample_dict()
    lc = _rsl_land_cover(cfg, paved=0.3, bldgs=0.2, dectr=0.5)
    lc["bldgs"]["bldgh"] = {"value": 10.0}
    lc["dectr"]["height_deciduous_tree"] = {"value": 30.0}
    lc["dectr"]["porosity_min_deciduous"] = {"value": 0.6}
    lc["dectr"]["porosity_max_deciduous"] = {"value": 0.9}
    cfg["sites"][0]["initial_states"]["dectr"].pop("porosity_id")
    cfg["sites"][0]["properties"]["z"] = {"value": 21.0}
    cfg["model"]["physics"]["roughness_sublayer"] = {"value": "variable"}

    errors = _forcing_height_errors(cfg)
    assert any("zH_RSL=23.33" in msg for msg in errors), errors

    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)
    with pytest.raises(ValueError, match=r"zH_RSL=23.33"):
        _make_stubbed_sim(cfg).run(_validate_forcing=False)
    assert rust_calls == []


def test_forced_rsl_without_canopy_keeps_two_metre_floor(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Forced RSL with no buildings or trees still needs ``z > 2 m`` (#2836)."""
    clear_simulation_validation_cache()
    cfg = _load_sample_dict()
    _rsl_land_cover(cfg, paved=0.5, grass=0.5)
    cfg["sites"][0]["properties"]["z"] = {"value": 1.5}
    cfg["model"]["physics"]["roughness_sublayer"] = {"value": "HF08"}

    errors = _forcing_height_errors(cfg)
    assert any("zH_RSL=2.00" in msg for msg in errors), errors

    rust_calls: list[int] = []
    _stub_run_backend(monkeypatch, rust_calls)
    with pytest.raises(ValueError, match=r"zH_RSL|forcing_height"):
        _make_stubbed_sim(cfg).run(_validate_forcing=False)
    assert rust_calls == []

    # Under the automatic choice (roughness_sublayer=2) PAI == 0 keeps MOST.
    cfg_auto = copy.deepcopy(cfg)
    cfg_auto["model"]["physics"]["roughness_sublayer"] = {"value": "variable"}
    assert _forcing_height_errors(cfg_auto) == []
