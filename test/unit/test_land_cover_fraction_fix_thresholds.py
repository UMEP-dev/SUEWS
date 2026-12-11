"""Threshold-preserving land-cover auto-normalisation and multi-round planner convergence (gh#2667).

Verifies:
1. When ``sum(sfr)`` lies within the ``1e-4`` auto-fix band and ``bldgs.sfr``
   is within the correction of ``0.68`` (``rslmethod == 2`` RST boundary) or
   ``0.35`` (forcing-height lower-multiple boundary), ``validate_config``
   returns the same verdict under ``science_fixes="suggest"`` and
   ``science_fixes="apply"`` in both crossing directions.
2. When ``bldgs.sfr`` is far from regime thresholds, ``bldgs.sfr`` remains the
   normalisation target when it is the largest fraction.
3. Under ``science_fixes="apply"``, when a first planner's fix enables a second
   planner on the next round, the fix-recheck loop applies both and reaches a
   subsequent round with no further changes.
"""

from __future__ import annotations

from importlib.resources import files
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

import supy
from supy.data_model import SUEWSConfig
from supy.data_model.validation.pipeline import (
    patches as patches_mod,
    science_checks as science_checks_mod,
)
from supy.data_model.validation.rules.hard_invariants import (
    check_land_cover_fraction_sum,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _load_sample_raw() -> dict:
    sample_path = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample_path.read_text(encoding="utf-8"))


def _set_sfrs(cfg: dict, fractions: dict[str, float]) -> None:
    lc = cfg["sites"][0]["properties"]["land_cover"]
    for surf in _SURFACES:
        lc[surf]["sfr"] = {"value": fractions.get(surf, 0.0)}


def _write_yaml(path: Path, data: dict) -> Path:
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return path


def _updated_yaml_path(source_path: Path) -> Path:
    return source_path.parent / f"updated_{source_path.name}"


@pytest.mark.parametrize(
    ("bldgs_sfr", "paved_sfr", "expected_verdict"),
    [
        # 0.68004 - 0.00008 would drop bldgs.sfr below float32(0.68), making
        # h_std=-1 active and turning config_runnable into cannot_run.
        (0.68004, 0.32004, "config_runnable"),
        # Reverse crossing: 0.67996 + 0.00008 would push bldgs.sfr above
        # float32(0.68), hiding h_std=-1 and turning cannot_run into runnable.
        (0.67996, 0.31996, "cannot_run"),
    ],
    ids=["above_0p68_runnable", "below_0p68_cannot_run"],
)
def test_land_cover_fix_preserves_verdict_across_rsl_0p68_threshold(
    tmp_path: Path,
    bldgs_sfr: float,
    paved_sfr: float,
    expected_verdict: str,
) -> None:
    cfg = _load_sample_raw()
    cfg["model"]["physics"]["roughness_sublayer"] = {"value": 2}
    _set_sfrs(cfg, {"bldgs": bldgs_sfr, "paved": paved_sfr})
    cfg["sites"][0]["properties"]["h_std"] = {"value": -1.0}

    cfg_path = _write_yaml(tmp_path / "rsl_0p68.yml", cfg)
    suggest_report = supy.validate_config(
        cfg_path, science_fixes="suggest", forcing="off"
    )
    apply_report = supy.validate_config(
        cfg_path,
        science_fixes="apply",
        forcing="off",
        write_outputs=(expected_verdict == "config_runnable"),
    )

    assert suggest_report.verdict == expected_verdict, suggest_report.to_text()
    assert apply_report.verdict == suggest_report.verdict, apply_report.to_text()

    if expected_verdict == "config_runnable":
        assert any(
            i.yaml_path == "paved.sfr" and i.severity == "SUGGESTION"
            for i in suggest_report.issues
        ), suggest_report.issues
        assert any(
            i.yaml_path == "paved.sfr" and i.severity == "APPLIED_FIX"
            for i in apply_report.issues
        ), apply_report.issues
        updated = yaml.safe_load(
            _updated_yaml_path(cfg_path).read_text(encoding="utf-8")
        )
        lc = updated["sites"][0]["properties"]["land_cover"]
        assert lc["bldgs"]["sfr"]["value"] == pytest.approx(bldgs_sfr)
        assert lc["bldgs"]["sfr"]["value"] >= float(np.float32(0.68))
        total = sum(lc[s]["sfr"]["value"] for s in _SURFACES)
        assert math.isclose(total, 1.0, abs_tol=1e-9)
        loaded = SUEWSConfig.from_yaml(str(_updated_yaml_path(cfg_path)))
        loaded.validate_for_engine()


@pytest.mark.parametrize(
    ("bldgs_sfr", "paved_sfr", "grass_sfr", "expected_verdict"),
    [
        # 0.35004 - 0.00008 would drop bldgs.sfr below 0.35, raising the lower
        # forcing-height multiple from 1.5*22=33 to 2.0*22=44 (> z=40).
        (0.35004, 0.34004, 0.31, "config_runnable"),
        # Reverse crossing: 0.34996 + 0.00008 would push bldgs.sfr above 0.35.
        (0.34996, 0.33996, 0.31, "cannot_run"),
    ],
    ids=["above_0p35_runnable", "below_0p35_cannot_run"],
)
def test_land_cover_fix_preserves_verdict_across_forcing_height_0p35_threshold(
    tmp_path: Path,
    bldgs_sfr: float,
    paved_sfr: float,
    grass_sfr: float,
    expected_verdict: str,
) -> None:
    cfg = _load_sample_raw()
    _set_sfrs(cfg, {"bldgs": bldgs_sfr, "paved": paved_sfr, "grass": grass_sfr})
    cfg["sites"][0]["properties"]["land_cover"]["bldgs"]["bldgh"] = {"value": 22.0}
    cfg["sites"][0]["properties"]["z"] = {"value": 40.0}

    cfg_path = _write_yaml(tmp_path / "forcing_0p35.yml", cfg)
    suggest_report = supy.validate_config(
        cfg_path, science_fixes="suggest", forcing="off"
    )
    apply_report = supy.validate_config(
        cfg_path,
        science_fixes="apply",
        forcing="off",
        write_outputs=(expected_verdict == "config_runnable"),
    )

    assert suggest_report.verdict == expected_verdict, suggest_report.to_text()
    assert apply_report.verdict == suggest_report.verdict, apply_report.to_text()

    if expected_verdict == "config_runnable":
        assert any(
            i.yaml_path == "paved.sfr" and i.severity == "SUGGESTION"
            for i in suggest_report.issues
        ), suggest_report.issues
        assert any(
            i.yaml_path == "paved.sfr" and i.severity == "APPLIED_FIX"
            for i in apply_report.issues
        ), apply_report.issues
        updated = yaml.safe_load(
            _updated_yaml_path(cfg_path).read_text(encoding="utf-8")
        )
        lc = updated["sites"][0]["properties"]["land_cover"]
        assert lc["bldgs"]["sfr"]["value"] == pytest.approx(bldgs_sfr)
        assert lc["bldgs"]["sfr"]["value"] >= 0.35
        total = sum(lc[s]["sfr"]["value"] for s in _SURFACES)
        assert math.isclose(total, 1.0, abs_tol=1e-9)


def test_land_cover_fix_still_targets_bldgs_away_from_thresholds() -> None:
    result = check_land_cover_fraction_sum({
        "paved": 0.30004,
        "bldgs": 0.50004,
        "evetr": 0.0,
        "dectr": 0.0,
        "grass": 0.20,
        "bsoil": 0.0,
        "water": 0.0,
    })
    assert result.band == "auto_fix"
    assert result.max_surface == "bldgs"
    assert result.correction == pytest.approx(-0.00008)


def test_land_cover_fix_skips_threshold_crossing_surfaces_for_next_safe_surface() -> (
    None
):
    # Near 1.0 with only bldgs active (far from 0.68/0.35), bldgs absorbs +5e-5.
    result_single = check_land_cover_fraction_sum({"bldgs": 0.99995, "paved": 0.0})
    assert result_single.band == "auto_fix"
    assert result_single.max_surface == "bldgs"
    assert result_single.correction == pytest.approx(0.00005)

    # When bldgs would cross 0.68 and water would drop below float32(1e-7),
    # the next-largest threshold-safe surface (paved) absorbs the remainder.
    barely_active_water = float(np.float32(1e-7)) * 1.2
    result_guarded = check_land_cover_fraction_sum({
        "bldgs": 0.68004,
        "water": barely_active_water,
        "paved": 1.00008 - 0.68004 - barely_active_water,
    })
    assert result_guarded.band == "auto_fix"
    assert result_guarded.max_surface == "paved"
    assert result_guarded.correction == pytest.approx(-0.00008)


def test_apply_converges_to_no_change_round_when_first_fix_enables_second_planner(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """First planner enables a second planner on round 2; round 3 emits no patches."""
    cfg = _load_sample_raw()
    # Keep a small auto-fixable sfr drift so land_cover_fraction_fix fires in
    # round 1, and set paved.soilstore above soil_store_capacity so
    # soilstore_initialisation has a real fix to apply once enabled.
    lc = cfg["sites"][0]["properties"]["land_cover"]
    lc["paved"]["sfr"]["value"] = float(lc["paved"]["sfr"]["value"]) + 5e-5
    cap = float(lc["paved"]["soil_store_capacity"]["value"])
    cfg["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": cap + 25.0}

    real_soilstore_planner = patches_mod.plan_soilstore_initialisation_patches
    round_log: list[tuple[int, float, int]] = []

    def _gated_soilstore_planner(yaml_data: dict) -> patches_mod.PatchPlan:
        site_lc = yaml_data["sites"][0]["properties"]["land_cover"]
        total = sum(
            float(
                site_lc[s]["sfr"]["value"]
                if isinstance(site_lc[s]["sfr"], dict)
                else site_lc[s]["sfr"]
            )
            for s in _SURFACES
        )
        # Only enabled once land_cover_fraction_fix has normalised sum(sfr) to 1.0.
        if abs(total - 1.0) > 1e-6:
            round_log.append((len(round_log) + 1, total, 0))
            return patches_mod.PatchPlan()
        plan = real_soilstore_planner(yaml_data)
        round_log.append((len(round_log) + 1, total, len(plan.patches)))
        return plan

    monkeypatch.setattr(
        science_checks_mod,
        "plan_soilstore_initialisation_patches",
        _gated_soilstore_planner,
    )

    cfg_path = _write_yaml(tmp_path / "chained_planners.yml", cfg)
    report = supy.validate_config(
        cfg_path,
        science_fixes="apply",
        forcing="off",
        write_outputs=True,
    )

    assert report.verdict == "config_runnable", report.to_text()
    # Round 1: sum != 1.0 -> gated planner emits 0 patches while land_cover_fraction_fix fires.
    # Round 2: sum == 1.0 -> gated planner enabled and emits 1 soilstore clamp patch.
    # Round 3: both fixes settled -> gated planner emits 0 patches (fixed point reached).
    assert len(round_log) == 3, round_log
    assert abs(round_log[0][1] - 1.0) > 1e-6 and round_log[0][2] == 0
    assert abs(round_log[1][1] - 1.0) <= 1e-6 and round_log[1][2] == 1
    assert abs(round_log[2][1] - 1.0) <= 1e-6 and round_log[2][2] == 0

    applied_paths = {i.yaml_path for i in report.issues if i.severity == "APPLIED_FIX"}
    assert "paved.sfr" in applied_paths
    assert "initial_states.paved.soilstore" in applied_paths

    evals = {rec["rule_id"]: rec for rec in report.rule_evaluations}
    assert evals["land_cover_fraction_fix"]["status"] == "completed"
    assert evals["land_cover_fraction_fix"]["issue_count"] == 1
    assert evals["soilstore_initialisation"]["status"] == "completed"
    assert evals["soilstore_initialisation"]["issue_count"] == 1

    updated = yaml.safe_load(_updated_yaml_path(cfg_path).read_text(encoding="utf-8"))
    assert updated["sites"][0]["initial_states"]["paved"]["soilstore"][
        "value"
    ] == pytest.approx(cap)
    updated_lc = updated["sites"][0]["properties"]["land_cover"]
    assert math.isclose(
        sum(updated_lc[s]["sfr"]["value"] for s in _SURFACES), 1.0, abs_tol=1e-9
    )
