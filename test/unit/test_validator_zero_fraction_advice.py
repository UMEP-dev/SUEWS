"""Tests for safe zero-fraction land-cover warnings (gh#2883).

Each specification test starts from the packaged sample configuration and runs
through ``supy.validate_config`` with explicit settings, asserting on the
``land_cover`` rule's own findings and evaluation record. Includes all four
specification examples verbatim, active-scheme safety regressions (albedo bounds
and default OHM coefficients), edge-case regressions (full settings matrix,
rejected non-parameter children, rejected physics, malformed ``land_cover``),
and independent blind counter-examples derived from the specification alone.
"""

from __future__ import annotations

import copy
from importlib.resources import files
import re
from typing import Any

import pytest
import yaml

import supy

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SURFACE_PATH_RE = re.compile(
    r"^sites\[\d+\]\.properties\.land_cover\."
    r"(paved|bldgs|evetr|dectr|grass|bsoil|water)$"
)
_PROHIBITED_ADVICE_RE = re.compile(
    r"(?:\b(?:remove|delete|drop|increase|raise|activate)\b|>\s*0|\bnot checked\b)",
    re.IGNORECASE,
)


def _load_sample_dict() -> dict[str, Any]:
    sample = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _land_cover_eval(report: Any) -> dict[str, Any]:
    return next(r for r in report.rule_evaluations if r["rule_id"] == "land_cover")


def _zero_sfr_warnings(report: Any) -> list[Any]:
    """Return surface-level zero-fraction warnings emitted by ``land_cover``."""
    return [
        issue
        for issue in report.issues
        if issue.rule_id == "land_cover"
        and issue.severity == "WARNING"
        and _SURFACE_PATH_RE.match(issue.yaml_path or "")
    ]


def _assert_neutral_zero_sfr_warning(warning: Any, report: Any) -> None:
    assert warning.severity == "WARNING", warning
    assert warning.verdict == "notice", warning
    assert warning not in report.blocking_findings, warning
    assert warning.suggested_value is None, warning
    assert not warning.applied_fix, warning

    msg = warning.message
    msg_lower = msg.lower()
    assert "surface fraction 0" in msg_lower, msg
    assert "completeness" in msg_lower and "skip" in msg_lower, msg
    assert "active schemes" in msg_lower and (
        "validate" in msg_lower or "read" in msg_lower
    ), msg
    assert not _PROHIBITED_ADVICE_RE.search(msg), msg


# --- Specification examples from gh#2883 (validation-rules.md item 1) -----


def test_spec_pass_1_all_seven_surfaces_active() -> None:
    """Spec pass example 1: all seven surfaces active -> completed, no zero-fraction warning."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["evetr"]["sfr"]["value"] = 0.01
    doc["sites"][0]["properties"]["land_cover"]["bsoil"]["sfr"]["value"] = 0.01
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = 0.41
    doc["sites"][0]["initial_states"]["evetr"]["soilstore"]["value"] = 50.0
    doc["sites"][0]["initial_states"]["bsoil"]["soilstore"]["value"] = 50.0

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    assert _zero_sfr_warnings(report) == []


def test_spec_pass_2_zero_fraction_bsoil_with_only_sfr() -> None:
    """Spec pass example 2: bsoil carrying only sfr=0.0 emits no warning for bsoil."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["bsoil"] = {"sfr": {"value": 0.0}}

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    warnings = _zero_sfr_warnings(report)
    paths = [w.yaml_path for w in warnings]
    assert "sites[0].properties.land_cover.bsoil" not in paths
    assert paths == ["sites[0].properties.land_cover.evetr"]
    _assert_neutral_zero_sfr_warning(warnings[0], report)


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("science_fixes", ["off", "suggest", "apply"])
def test_spec_fail_1_packaged_sample_across_all_settings(
    mode: str, science_fixes: str
) -> None:
    """Spec fail example 1 across all 2x3 (mode, science_fixes) settings."""
    doc = _load_sample_dict()

    report = supy.validate_config(
        doc, mode=mode, forcing="off", science_fixes=science_fixes
    )
    lc_eval = _land_cover_eval(report)
    assert lc_eval["status"] == "completed"
    assert lc_eval["blocks"] is False

    warnings = _zero_sfr_warnings(report)
    assert len(warnings) == 2, warnings
    assert sorted(w.yaml_path for w in warnings) == [
        "sites[0].properties.land_cover.bsoil",
        "sites[0].properties.land_cover.evetr",
    ]
    for warning in warnings:
        _assert_neutral_zero_sfr_warning(warning, report)


def test_spec_fail_2_zero_fraction_bldgs_bare_and_ref_only() -> None:
    """Spec fail example 2: zero-fraction bldgs with bare scalar and ref-only params warns neutrally."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = 0.81
    doc["sites"][0]["properties"]["land_cover"]["bldgs"] = {
        "sfr": 0.0,
        "bldgh": 10.0,
        "faibldg": {"ref": {"desc": "placeholder"}},
    }

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    bldgs_warnings = [
        w
        for w in _zero_sfr_warnings(report)
        if w.yaml_path == "sites[0].properties.land_cover.bldgs"
    ]
    assert len(bldgs_warnings) == 1, bldgs_warnings
    _assert_neutral_zero_sfr_warning(bldgs_warnings[0], report)


# --- Safety regressions proving why removal advice was unsafe -------------


def test_removing_zero_fraction_evetr_albedo_or_ohm_breaks_sample() -> None:
    """Active schemes still check zero-fraction evetr albedo bounds and OHM coefficients.

    Confirms why a blanket removal list on zero-fraction surfaces was unsafe:
    removing ``evetr.alb_min`` or ``evetr.ohm_coef.summer_dry.a1`` turns the
    valid packaged sample into a blocking error.
    """
    base = _load_sample_dict()
    base_report = supy.validate_config(
        copy.deepcopy(base), mode="public", forcing="off", science_fixes="suggest"
    )
    assert base_report.verdict == "config_runnable"

    # Removing evetr.alb_min lets default 0.2 exceed sample alb_max 0.1.
    no_alb_min = copy.deepcopy(base)
    no_alb_min["sites"][0]["properties"]["land_cover"]["evetr"].pop("alb_min")
    alb_report = supy.validate_config(
        no_alb_min, mode="public", forcing="off", science_fixes="suggest"
    )
    assert alb_report.verdict == "cannot_run"
    assert any(
        e.rule_id == "vegetation_albedo_range"
        and "evetr" in (e.yaml_path or "")
        for e in alb_report.errors
    ), alb_report.errors

    # Removing evetr.ohm_coef.summer_dry.a1 breaks OHM (default is None).
    no_ohm_a1 = copy.deepcopy(base)
    no_ohm_a1["sites"][0]["properties"]["land_cover"]["evetr"]["ohm_coef"][
        "summer_dry"
    ].pop("a1")
    ohm_report = supy.validate_config(
        no_ohm_a1, mode="public", forcing="off", science_fixes="suggest"
    )
    assert ohm_report.verdict == "cannot_run"
    assert any(
        e.yaml_path == "sites[0].properties.land_cover.evetr.ohm_coef.summer_dry.a1"
        for e in ohm_report.errors
    ), ohm_report.errors


# --- Edge-case negative regressions ---------------------------------------


def test_zero_fraction_surface_with_only_rejected_children_emits_no_warning() -> None:
    """A zero-fraction surface carrying only rejected non-parameter children emits no notice."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["bsoil"] = {
        "sfr": 0.0,
        "ref": {"desc": "surface-level ref metadata"},
        "ohm_coef": "not-a-mapping",
        "alb": {"value": 0.2, "unexpected_meta": 1},
    }

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    bsoil_warnings = [
        w
        for w in _zero_sfr_warnings(report)
        if w.yaml_path == "sites[0].properties.land_cover.bsoil"
    ]
    assert bsoil_warnings == []


def test_rejected_physics_skips_zero_fraction_scanning() -> None:
    """When model.physics is rejected, per-site zero-fraction notices are not reached."""
    doc = _load_sample_dict()
    doc["model"]["physics"] = "invalid"

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    assert _zero_sfr_warnings(report) == []


# --- Independent blind counter-examples (validation-rules.md item 2) ------


def test_blind_ce1_both_inactive_surfaces_scalar_zero_only() -> None:
    """Blind CE 1: both evetr and bsoil with scalar sfr=0 only -> no zero-fraction warnings."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["evetr"] = {"sfr": 0}
    doc["sites"][0]["properties"]["land_cover"]["bsoil"] = {"sfr": 0.0}

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    assert _zero_sfr_warnings(report) == []


def test_blind_ce2_single_extra_param_under_dev_apply() -> None:
    """Blind CE 2: single extra param on bldgs + evetr under dev/apply -> 2 warnings, no patch."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["bsoil"] = {"sfr": 0.0}
    doc["sites"][0]["properties"]["land_cover"]["evetr"]["sfr"] = 0
    doc["sites"][0]["properties"]["land_cover"]["bldgs"] = {
        "sfr": 0,
        "bldgh": 10.0,
    }
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = 0.81

    report = supy.validate_config(
        doc, mode="dev", forcing="off", science_fixes="apply"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    warnings = _zero_sfr_warnings(report)
    assert len(warnings) == 2, warnings
    assert sorted(w.yaml_path for w in warnings) == [
        "sites[0].properties.land_cover.bldgs",
        "sites[0].properties.land_cover.evetr",
    ]
    for warning in warnings:
        _assert_neutral_zero_sfr_warning(warning, report)


def test_blind_ce3_explicit_null_and_omitted_sfr_not_zero() -> None:
    """Blind CE 3: explicit evetr.sfr=null and omitted bsoil.sfr -> no zero-fraction warnings."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["evetr"]["sfr"] = None
    doc["sites"][0]["properties"]["land_cover"]["bsoil"].pop("sfr", None)

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    assert _zero_sfr_warnings(report) == []


def test_blind_ce4_tiny_positive_sfr_not_zero_under_public_off() -> None:
    """Blind CE 4 (verbatim reviewer path): evetr.sfr=1e-12 -> warning only for bsoil."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["evetr"]["sfr"]["value"] = 1.0e-12
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = (
        0.429999999999
    )
    # Preserves the blind reviewer's literal path under properties.initial_states.
    doc["sites"][0]["properties"]["initial_states"] = {
        "evetr": {"soilstore": {"value": 50.0}}
    }

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="off"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    warnings = _zero_sfr_warnings(report)
    assert len(warnings) == 1, warnings
    assert warnings[0].yaml_path == "sites[0].properties.land_cover.bsoil"
    _assert_neutral_zero_sfr_warning(warnings[0], report)


def test_blind_ce4_tiny_positive_sfr_corrected_initial_states_path() -> None:
    """Blind CE 4 (schema-corrected sites[0].initial_states path): warning only for bsoil."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"]["evetr"]["sfr"]["value"] = 1.0e-12
    doc["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = (
        0.429999999999
    )
    doc["sites"][0]["initial_states"]["evetr"]["soilstore"]["value"] = 50.0

    report = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="off"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    warnings = _zero_sfr_warnings(report)
    assert len(warnings) == 1, warnings
    assert warnings[0].yaml_path == "sites[0].properties.land_cover.bsoil"
    _assert_neutral_zero_sfr_warning(warnings[0], report)


def test_blind_ce5_complementary_inactive_surfaces_two_sites() -> None:
    """Blind CE 5: two sites with complementary parameter-free zero surfaces -> 2 site-scoped warnings."""
    doc = _load_sample_dict()
    site0 = copy.deepcopy(doc["sites"][0])
    site1 = copy.deepcopy(doc["sites"][0])
    site0["properties"]["land_cover"]["evetr"] = {"sfr": 0.0}
    site1["properties"]["land_cover"]["bsoil"] = {"sfr": 0.0}
    doc["sites"] = [site0, site1]

    report = supy.validate_config(
        doc, mode="dev", forcing="off", science_fixes="suggest"
    )
    assert _land_cover_eval(report)["status"] == "completed"
    warnings = _zero_sfr_warnings(report)
    assert len(warnings) == 2, warnings
    assert sorted(w.yaml_path for w in warnings) == [
        "sites[0].properties.land_cover.bsoil",
        "sites[1].properties.land_cover.evetr",
    ]
    for warning in warnings:
        _assert_neutral_zero_sfr_warning(warning, report)


def test_blind_ce6_malformed_land_cover_skips_zero_fraction_scan() -> None:
    """Blind CE 6: malformed land_cover mapping stops before zero-fraction scanning."""
    doc = _load_sample_dict()
    doc["sites"][0]["properties"]["land_cover"] = "invalid"

    report = supy.validate_config(
        doc, mode="dev", forcing="off", science_fixes="off"
    )
    assert _zero_sfr_warnings(report) == []
    assert any(
        e.rule_id == "land_cover" and e.severity == "ERROR" for e in report.errors
    ), report.errors
