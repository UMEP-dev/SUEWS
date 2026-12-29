"""Threshold-preserving land-cover auto-normalisation and multi-round planner convergence (gh#2667).

Verifies:
1. When ``sum(sfr)`` is off by no more than ``1e-4`` and ``bldgs.sfr`` is within
   the correction of ``0.68`` (``rslmethod == 2`` RST boundary) or ``0.35``
   (forcing-height lower-multiple boundary), another surface takes the
   correction, so that ``bldgs.sfr`` stays on its side of the threshold.
2. When ``bldgs.sfr`` is far from regime thresholds, ``bldgs.sfr`` remains the
   normalisation target when it is the largest fraction.
3. Multi-round planner convergence without monkeypatching the system under
   test:
   - Through ``run_fix_recheck_loop``'s callable ``planner_fn`` interface, a
     first planner's round-1 patch enables a second planner on round 2, and
     round 3 emits an empty ``PatchPlan`` (no further change).
   - Through un-mocked ``supy.validate_config(..., science_fixes="apply")``, a
     real configuration triggering multiple production planners converges to a
     fixed point whose written YAML yields zero remaining suggestions or
     applied fixes on re-validation.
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
from supy.data_model.core.type import RefValue
from supy.data_model.validation.catalogue import ValidationContext, ValidationResult
from supy.data_model.validation.catalogue.other_rules import (
    validate_land_cover_consistency,
)
from supy.data_model.validation.pipeline.document import (
    apply_patches_in_place,
    deep_freeze,
)
from supy.data_model.validation.pipeline.patches import (
    PatchPlan,
    plan_land_cover_fraction_patches,
    plan_soilstore_initialisation_patches,
)
from supy.data_model.validation.pipeline.science_checks import run_fix_recheck_loop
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
def test_land_cover_fix_keeps_buildings_on_their_side_of_0p68(
    tmp_path: Path,
    bldgs_sfr: float,
    paved_sfr: float,
    expected_verdict: str,
) -> None:
    cfg = _load_sample_raw()
    cfg["model"]["physics"]["roughness_sublayer"] = {"value": "variable"}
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

    assert suggest_report.verdict == "cannot_run", suggest_report.to_text()
    assert apply_report.verdict == expected_verdict, apply_report.to_text()
    assert any(
        i.yaml_path == "sites[0].properties.land_cover.paved.sfr"
        and i.code == "land_cover.fraction_drift"
        and i.suggested_value == pytest.approx(1.0 - bldgs_sfr, abs=1e-12)
        for i in suggest_report.errors
    ), suggest_report.issues

    if expected_verdict == "config_runnable":
        assert any(
            i.yaml_path == "sites[0].properties.land_cover.paved.sfr" and i.severity == "APPLIED_FIX"
            for i in apply_report.issues
        ), apply_report.issues
        lc_rec = next(
            rec for rec in apply_report.rule_evaluations if rec["rule_id"] == "land_cover"
        )
        assert lc_rec["issue_count"] == sum(
            1 for i in apply_report.issues if i.rule_id == "land_cover"
        )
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
    ("bldgs_sfr", "paved_sfr", "grass_sfr", "expect_forcing_warning"),
    [
        # 0.35004 - 0.00008 would drop bldgs.sfr below 0.35, raising the lower
        # forcing-height warning multiple from 1.5*22=33 to 2.0*22=44 (> z=40).
        (0.35004, 0.34004, 0.31, False),
        # Reverse crossing: 0.34996 + 0.00008 would push bldgs.sfr above 0.35.
        (0.34996, 0.33996, 0.31, True),
    ],
    ids=["above_0p35_clean", "below_0p35_warning"],
)
def test_land_cover_fix_keeps_buildings_on_their_side_of_0p35(
    tmp_path: Path,
    bldgs_sfr: float,
    paved_sfr: float,
    grass_sfr: float,
    expect_forcing_warning: bool,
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
        write_outputs=True,
    )

    assert suggest_report.verdict == "cannot_run", suggest_report.to_text()
    assert apply_report.verdict == "config_runnable", apply_report.to_text()

    def _has_forcing_warning(report) -> bool:
        return any(
            i.rule_id == "forcing_height" and i.severity == "WARNING"
            for i in report.issues
        )

    assert _has_forcing_warning(suggest_report) is expect_forcing_warning
    assert _has_forcing_warning(apply_report) is expect_forcing_warning

    expected_paved = pytest.approx(1.0 - bldgs_sfr - grass_sfr, abs=1e-12)
    assert any(
        i.yaml_path == "sites[0].properties.land_cover.paved.sfr"
        and i.code == "land_cover.fraction_drift"
        and i.suggested_value == expected_paved
        for i in suggest_report.errors
    ), suggest_report.issues
    assert any(
        i.yaml_path == "sites[0].properties.land_cover.paved.sfr" and i.severity == "APPLIED_FIX"
        for i in apply_report.issues
    ), apply_report.issues
    updated = yaml.safe_load(
        _updated_yaml_path(cfg_path).read_text(encoding="utf-8")
    )
    lc = updated["sites"][0]["properties"]["land_cover"]
    assert lc["bldgs"]["sfr"]["value"] == pytest.approx(bldgs_sfr)
    if not expect_forcing_warning:
        assert lc["bldgs"]["sfr"]["value"] >= 0.35
    else:
        assert lc["bldgs"]["sfr"]["value"] < 0.35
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
    assert result.band == "error"
    assert result.max_surface == "bldgs"
    assert result.correction == pytest.approx(-0.00008)


def test_land_cover_fix_skips_threshold_crossing_surfaces_for_next_safe_surface() -> (
    None
):
    # Near 1.0 with only bldgs active (far from 0.68/0.35), bldgs absorbs +5e-5.
    result_single = check_land_cover_fraction_sum({"bldgs": 0.99995, "paved": 0.0})
    assert result_single.band == "error"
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
    assert result_guarded.band == "error"
    assert result_guarded.max_surface == "paved"
    assert result_guarded.correction == pytest.approx(-0.00008)


@pytest.mark.parametrize(
    "fractions,band",
    [
        ((0.083571, 0.022433, 0.157951, 0.016259, 0.141259, 0.247856, 0.330672), "pass"),
        ((0.083571, 0.022433, 0.157951, 0.016259, 0.141259, 0.247856, 0.33067), "pass"),
        ((0.283629, 0.250188, 0.032174, 0.184466, 0.115764, 0.103459, 0.030321), "pass"),
        ((0.283629, 0.250188, 0.032174, 0.184466, 0.115764, 0.103459, 0.030319), "pass"),
        ((0.283629, 0.250188, 0.032174, 0.184466, 0.115764, 0.103459, 0.0303211), "error"),
        ((0.283629, 0.250188, 0.032174, 0.184466, 0.115764, 0.103459, 0.0303189), "error"),
    ],
)
def test_the_limit_of_the_sum(fractions, band):
    """A sum of 1.000001 or 0.999999 is accepted and the next step is not.

    The engine gives the same answers: see ``land_cover_sfr_sum_contract_enforced_at_native_boundary`` in
    ``yaml_config.rs`` for the same cases.
    """
    fractions = dict(zip(_SURFACES, fractions, strict=True))
    result = check_land_cover_fraction_sum(fractions)
    assert result.band == band
    if band == "error":
        # The sum is not shown as one that is accepted.
        assert "sum to 1.0000011," in result.violation.message or (
            "sum to 0.9999989," in result.violation.message
        )


@pytest.mark.parametrize("total", [1.0001, 0.9999])
def test_every_sum_that_is_off_by_one_in_the_fourth_decimal_gets_a_value(total):
    """The last bit of the sum does not decide whether the error proposes a value."""
    for paved in range(1000, 5000, 7):
        fractions = {
            "paved": paved / 1e4,
            "water": 0.1234,
            "grass": round(total - paved / 1e4 - 0.1234, 4),
        }
        result = check_land_cover_fraction_sum(fractions)
        assert result.band == "error"
        assert result.correction is not None, fractions


def test_run_fix_recheck_loop_reaches_no_change_round_when_first_fix_enables_second_planner() -> (
    None
):
    """First planner enables a second planner on round 2; round 3 emits no patches.

    Today's eight production planners in ``patches.py`` have pairwise disjoint
    write targets and activation preconditions, so ``run_fix_recheck_loop`` is
    exercised directly through its public ``planner_fn`` parameter (without
    monkeypatching any module) to compose two production planners across rounds.
    """
    cfg = _load_sample_raw()
    lc = cfg["sites"][0]["properties"]["land_cover"]
    lc["paved"]["sfr"]["value"] = float(lc["paved"]["sfr"]["value"]) + 5e-5
    cap = float(lc["paved"]["soil_store_capacity"]["value"])
    cfg["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": cap + 25.0}

    round_patch_counts: list[int] = []

    def _composed_two_planner_pass(doc: dict) -> PatchPlan:
        combined = PatchPlan()
        lc_plan = plan_land_cover_fraction_patches(doc)
        combined.extend(lc_plan)

        site_lc = doc["sites"][0]["properties"]["land_cover"]
        fractions = {
            s: float(
                site_lc[s]["sfr"]["value"]
                if isinstance(site_lc[s]["sfr"], dict)
                else site_lc[s]["sfr"]
            )
            for s in _SURFACES
        }
        # Second planner is enabled only once round 1 brings sum(sfr) to pass.
        if check_land_cover_fraction_sum(fractions).band == "pass":
            combined.extend(plan_soilstore_initialisation_patches(doc))

        round_patch_counts.append(len(combined.patches))
        return combined

    errs: list[ValidationResult] = []
    updated, applied = run_fix_recheck_loop(
        cfg,
        _composed_two_planner_pass,
        max_rounds=5,
        errors=errs,
    )

    assert errs == []
    # Round 1: land_cover_fraction_fix emits 1 patch (sum(sfr) -> 1.0).
    # Round 2: soilstore_initialisation is now enabled and emits 1 clamp patch.
    # Round 3: both planners emit 0 patches -> fixed point reached.
    assert round_patch_counts == [1, 1, 0], round_patch_counts
    applied_rule_ids = [adj.rule_id for adj in applied]
    assert applied_rule_ids == ["land_cover_fraction_fix", "soilstore_initialisation"]

    updated_lc = updated["sites"][0]["properties"]["land_cover"]
    assert math.isclose(
        sum(updated_lc[s]["sfr"]["value"] for s in _SURFACES), 1.0, abs_tol=1e-9
    )
    assert updated["sites"][0]["initial_states"]["paved"]["soilstore"][
        "value"
    ] == pytest.approx(cap)


def test_validate_config_apply_converges_to_fixed_point_across_production_planners(
    tmp_path: Path,
) -> None:
    """Un-mocked validate_config(..., science_fixes='apply') settles to a no-change state."""
    cfg = _load_sample_raw()
    lc = cfg["sites"][0]["properties"]["land_cover"]
    lc["paved"]["sfr"]["value"] = float(lc["paved"]["sfr"]["value"]) + 5e-5
    cap = float(lc["paved"]["soil_store_capacity"]["value"])
    cfg["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": cap + 25.0}
    cfg["sites"][0]["properties"]["timezone"] = {"value": 5}

    cfg_path = _write_yaml(tmp_path / "multi_planner.yml", cfg)
    apply_report = supy.validate_config(
        cfg_path,
        science_fixes="apply",
        forcing="off",
        write_outputs=True,
    )
    assert apply_report.verdict == "config_runnable", apply_report.to_text()
    applied_paths = {
        i.yaml_path for i in apply_report.issues if i.severity == "APPLIED_FIX"
    }
    assert "sites[0].properties.land_cover.paved.sfr" in applied_paths
    assert "sites[0].initial_states.paved.soilstore" in applied_paths
    assert "sites[0].properties.timezone" in applied_paths

    updated_path = _updated_yaml_path(cfg_path)
    updated = yaml.safe_load(updated_path.read_text(encoding="utf-8"))
    updated_lc = updated["sites"][0]["properties"]["land_cover"]
    assert math.isclose(
        sum(updated_lc[s]["sfr"]["value"] for s in _SURFACES), 1.0, abs_tol=1e-9
    )
    assert updated["sites"][0]["initial_states"]["paved"]["soilstore"][
        "value"
    ] == pytest.approx(cap)

    # Re-validating the written config in both suggest and apply modes emits no
    # further scientific suggestions or applied fixes (fixed point reached).
    recheck_suggest = supy.validate_config(
        updated_path, science_fixes="suggest", forcing="off"
    )
    recheck_apply = supy.validate_config(
        updated_path, science_fixes="apply", forcing="off"
    )
    assert recheck_suggest.verdict == "config_runnable", recheck_suggest.to_text()
    assert recheck_apply.verdict == "config_runnable", recheck_apply.to_text()
    assert not [i for i in recheck_suggest.issues if i.severity == "SUGGESTION"]
    assert not [i for i in recheck_apply.issues if i.severity == "APPLIED_FIX"]


@pytest.mark.parametrize(
    "bad", [{"typo": 0.2}, {"value": 0.2, "extra": 1}, {}, {"ref": {"desc": "survey"}}]
)
def test_unsafe_fraction_suppresses_site(bad):
    cfg = _load_sample_raw()
    _set_sfrs(cfg, {"paved": 0.99995})
    land = cfg["sites"][0]["properties"]["land_cover"]
    land["grass"]["sfr"] = bad
    assert not plan_land_cover_fraction_patches(cfg).patches
    land["grass"] = []
    assert not plan_land_cover_fraction_patches(cfg).patches


def test_malformed_store_is_not_null():
    cfg = _load_sample_raw()
    site = cfg["sites"][0]
    site["initial_states"]["paved"]["soilstore"] = {"typo": 20}
    assert not any(
        "paved.soilstore" in p.path
        for p in plan_soilstore_initialisation_patches(cfg).patches
    )


@pytest.mark.parametrize("frozen", [True, False])
def test_native_fraction_keeps_its_reference(frozen):

    cfg = _load_sample_raw()
    _set_sfrs(cfg, dict.fromkeys(_SURFACES, 0.79995 / 6))
    paved = cfg["sites"][0]["properties"]["land_cover"]["paved"]
    entry = RefValue(0.2, ref={"desc": "survey"})
    paved["sfr"] = deep_freeze(entry) if frozen else entry
    patches = plan_land_cover_fraction_patches(cfg).patches
    assert len(patches) == 1
    apply_patches_in_place(cfg, patches)
    assert paved["sfr"] == {"value": pytest.approx(0.20005), "ref": {"desc": "survey"}}


@pytest.mark.parametrize("container", ["land_cover", "paved", "grass"])
def test_wrapped_fraction_container_withholds_site(container):
    cfg = _load_sample_raw()
    _set_sfrs(cfg, {"paved": 0.6, "grass": 0.39995})
    props = cfg["sites"][0]["properties"]
    patches = plan_land_cover_fraction_patches(cfg).patches
    assert len(patches) == 1
    assert patches[0].path.endswith("paved.sfr")
    parent = props if container == "land_cover" else props["land_cover"]
    parent[container] = {"value": parent[container]}
    assert not plan_land_cover_fraction_patches(cfg).patches


def test_soilstore_proposal_uses_the_default_fraction():
    cfg = _load_sample_raw()
    site = cfg["sites"][0]
    paved = site["properties"]["land_cover"]["paved"]
    paved["soil_store_capacity"] = 100
    site["initial_states"]["paved"]["soilstore"] = None

    def proposals():
        return [
            p.new_value
            for p in plan_soilstore_initialisation_patches(cfg).patches
            if p.path.endswith("paved.soilstore")
        ]

    del paved["sfr"]
    omitted = proposals()
    paved["sfr"] = 1 / 7
    assert omitted == proposals() == [50]
    for unsafe in (None, {"value": None}, {}, {"typo": 1}, "bad", 0):
        paved["sfr"] = unsafe
        assert proposals() == []


@pytest.mark.parametrize("placeholder", [{}, {"ref": {"desc": "survey"}}])
def test_placeholder_fraction_needs_input(placeholder):
    cfg = _load_sample_raw()
    _set_sfrs(cfg, {})
    land = cfg["sites"][0]["properties"]["land_cover"]
    land["paved"]["sfr"] = placeholder
    results = validate_land_cover_consistency(ValidationContext(cfg))
    assert not any(r.status == "PASS" for r in results)
    assert [(r.status, r.verdict) for r in results if r.parameter == "paved.sfr"] == [
        ("ERROR", "needs_input")
    ]
    land["grass"]["sfr"] = 0.99995
    assert not plan_land_cover_fraction_patches(cfg).patches


@pytest.mark.parametrize(
    "path",
    [
        "properties",
        "properties.land_cover",
        "properties.land_cover.paved",
        "initial_states",
        "initial_states.paved",
    ],
)
def test_wrapped_container_withholds_the_soilstore_proposal(path):
    cfg = _load_sample_raw()
    site = cfg["sites"][0]
    site["properties"]["land_cover"]["paved"] = {"soil_store_capacity": 100}
    site["initial_states"]["paved"]["soilstore"] = None

    def proposed():
        return any(
            p.path.endswith("paved.soilstore")
            for p in plan_soilstore_initialisation_patches(cfg).patches
        )

    assert proposed()
    block = site
    for name in path.split("."):
        block = block[name]
    block["value"] = {"sfr": 0}
    assert not proposed()
