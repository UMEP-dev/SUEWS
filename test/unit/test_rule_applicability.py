"""Three-valued pre-execution rule applicability over schema read conditions (gh#2666).

Before any rule body runs, the validator decides each rule's applicability in
three values (``"applies"``, ``"does_not_apply"``, ``"unknown"``) from the
schema read conditions of the switches it depends on plus its declared guards.
A malformed or unreadable switch is reported once as a configuration error
naming it as written, and every rule that depends on it is recorded as skipped
(``blocked_by``) rather than reporting a validator fault.
"""

from __future__ import annotations

import copy
from functools import lru_cache
from importlib.resources import files
import json
from pathlib import Path
from typing import Any

import pytest
import yaml

from supy.data_model.core.model import RCMethod
from supy.data_model.core.read_when import IRRIGATION_WEEKDAYS
from supy.data_model.core.type import RefValue
from supy.data_model.validation import validate_config
from supy.data_model.validation.catalogue import rules_core
from supy.data_model.validation.catalogue.rules_core import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.pipeline.science_checks import (
    collect_science_suggestions,
    run_scientific_adjustment_pipeline,
)
from supy.data_model.validation.read_conditions import ALWAYS, compile_activation_graph
from supy.data_model.validation.rules.typed_view import TypedConfigView

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_STEBBS_ENABLED_DEPENDENT_RULES: frozenset[str] = frozenset({
    "experimental_features",
    "physics_params",
    "option_dependencies",
    "archetype_properties",
    "occupants_metabolism",
    "daylight_control",
    "internal_shading",
    "stebbs_props",
    "setpoint",
    "rcmethod",
    "same_albedo",
    "same_emissivity",
    "forcing_height",
    "initial_state_temperatures",
    "rcmethod_capacity_fix",
    "setpoint_cleanup",
    "wwr_wall_window_cleanup",
})

_STEBBS_PLANNER_RULES: frozenset[str] = frozenset({
    "initial_state_temperatures",
    "rcmethod_capacity_fix",
    "setpoint_cleanup",
    "wwr_wall_window_cleanup",
})

# Every canonical switch that gates or feeds rule applicability in the catalogue,
# paired with the rules that must be held back (blocked_by) when that switch is
# invalid in an active context.
_EXPECTED_GATING_SWITCH_DEPENDENTS: dict[str, frozenset[str]] = {
    "model.physics.net_radiation": frozenset({
        "vertical_layer_dimensions",
        "physics_params",
        "option_dependencies",
        "forcing_height",
    }),
    "model.physics.emissions": frozenset({
        "physics_params",
        "option_dependencies",
    }),
    "model.physics.storage_heat": frozenset({
        "vertical_layer_dimensions",
        "physics_params",
        "option_dependencies",
    }),
    "model.physics.ohm_inc_qf": frozenset({
        "physics_params",
        "option_dependencies",
    }),
    "model.physics.ehc_surface_coupling": frozenset(),
    "model.physics.roughness_length_momentum": frozenset({
        "physics_params",
    }),
    "model.physics.roughness_length_heat": frozenset({
        "physics_params",
    }),
    "model.physics.stability": frozenset({
        "physics_params",
        "option_dependencies",
    }),
    "model.physics.soil_moisture": frozenset({
        "physics_params",
        "option_dependencies",
    }),
    "model.physics.water_use": frozenset({
        "physics_params",
        "irrigation",
        "irrigation_weekday_flags",
    }),
    "model.physics.roughness_sublayer": frozenset({
        "physics_params",
        "option_dependencies",
    }),
    "model.physics.frontal_area_index": frozenset({
        "physics_params",
        "morphology",
    }),
    "model.physics.roughness_sublayer_level": frozenset({
        "physics_params",
    }),
    "model.physics.surface_conductance": frozenset({
        "physics_params",
    }),
    "model.physics.snow_use": frozenset({
        "experimental_features",
        "physics_params",
    }),
    "model.physics.laimethod": frozenset({
        "biogenic_co2_inputs_present",
    }),
    "model.physics.stebbs.enabled": _STEBBS_ENABLED_DEPENDENT_RULES,
    "model.physics.stebbs.capacitance": frozenset({
        "physics_params",
        "option_dependencies",
        "rcmethod",
        "rcmethod_capacity_fix",
        "wwr_wall_window_cleanup",
    }),
    "model.physics.stebbs.setpoint": frozenset({
        "physics_params",
        "setpoint",
        "setpoint_cleanup",
    }),
    "model.physics.stebbs.same_albedo_wall": frozenset({
        "same_albedo",
        "wwr_wall_window_cleanup",
    }),
    "model.physics.stebbs.same_albedo_roof": frozenset({
        "same_albedo",
    }),
    "model.physics.stebbs.same_emissivity_wall": frozenset({
        "same_emissivity",
        "wwr_wall_window_cleanup",
    }),
    "model.physics.stebbs.same_emissivity_roof": frozenset({
        "same_emissivity",
    }),
    **{
        f"sites.*.properties.irrigation.daywat.{day}": frozenset({"irrigation"})
        for day in IRRIGATION_WEEKDAYS
    },
}


def _dump_yaml(data, **kwargs):
    return yaml.dump(data, Dumper=getattr(yaml, "CSafeDumper", yaml.SafeDumper), **kwargs)


@lru_cache(maxsize=1)
def _sample_config() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _fresh_sample() -> dict[str, Any]:
    return copy.deepcopy(_sample_config())


def _all_issues(report) -> list[Any]:
    return [issue for phase in report.phases for issue in phase.issues]


def _records_by_id(report) -> dict[str, dict[str, Any]]:
    return {rec["rule_id"]: rec for rec in report.rule_evaluations}


def _mutate_switch(
    cfg: dict[str, Any], switch_pattern: str, invalid_value: Any
) -> str:
    """Place *invalid_value* on *switch_pattern* in an active parent context.

    Returns the exact user-written dotted path expected in diagnostics.
    """
    physics = cfg["model"]["physics"]
    written_path = switch_pattern
    if switch_pattern == "model.physics.snow":
        physics.pop("snow_use", None)
        physics["snow"] = invalid_value
    elif switch_pattern == "model.physics.snow_use":
        physics.pop("snow", None)
        physics["snow_use"] = invalid_value
    elif switch_pattern == "model.physics.laimethod":
        physics.pop("leaf_area_index", None)
        physics["laimethod"] = invalid_value
    elif switch_pattern == "model.physics.water_use":
        physics["water_use"] = invalid_value
        cfg["sites"][0]["properties"]["irrigation"]["daywat"]["monday"] = 1.0
    elif switch_pattern == "model.physics.ohm_inc_qf":
        physics["storage_heat"] = {"value": 1}
        physics["ohm_inc_qf"] = invalid_value
    elif switch_pattern == "model.physics.ehc_surface_coupling":
        physics["storage_heat"] = {"value": 5}
        physics["ehc_surface_coupling"] = invalid_value
    elif switch_pattern == "model.physics.stebbs.enabled":
        physics["stebbs"]["enabled"] = invalid_value
    elif switch_pattern.startswith("model.physics.stebbs."):
        leaf = switch_pattern.removeprefix("model.physics.stebbs.")
        physics["stebbs"]["enabled"] = True
        physics["stebbs"][leaf] = invalid_value
    elif switch_pattern.startswith("model.physics."):
        leaf = switch_pattern.removeprefix("model.physics.")
        physics[leaf] = invalid_value
    elif switch_pattern.startswith("sites.*.properties.irrigation.daywat."):
        day = switch_pattern.removeprefix("sites.*.properties.irrigation.daywat.")
        physics["water_use"] = {"value": 0}
        cfg["sites"][0]["properties"]["irrigation"]["daywat"][day] = invalid_value
        written_path = f"sites[0].properties.irrigation.daywat.{day}"
    else:
        raise AssertionError(f"Unhandled switch pattern: {switch_pattern}")
    return written_path


def test_applicability_decided_before_any_rule_body_runs(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Every rule's applicability is decided before the first rule body runs."""
    events: list[tuple[str, str]] = []
    orig_decide = rules_core.decide_rule_applicability

    def _spy_decide(meta, view, **kwargs):
        events.append(("decide", meta.rule_id))
        return orig_decide(meta, view, **kwargs)

    monkeypatch.setattr(rules_core, "decide_rule_applicability", _spy_decide)

    wrapped_rules = {}
    for rid, fn in RulesRegistry.rules.items():

        def _make_wrapper(rule_id: str, orig_fn):
            def _wrapped(ctx):
                events.append(("run", rule_id))
                return orig_fn(ctx)

            return _wrapped

        wrapped_rules[rid] = _make_wrapper(rid, fn)
    monkeypatch.setattr(RulesRegistry, "rules", wrapped_rules)

    cfg = _fresh_sample()
    cfg["model"]["physics"]["stebbs"]["enabled"] = "maybe"
    ctx = ValidationContext(yaml_data=cfg, start_date="2012-01-01", model_year=2012, profile="dev")
    registry = RulesRegistry(context=ctx)
    _, records = registry.run_validation_with_records(profile="dev")

    decide_indices = [i for i, (kind, _) in enumerate(events) if kind == "decide"]
    run_indices = [i for i, (kind, _) in enumerate(events) if kind == "run"]
    assert decide_indices, "no applicability decisions were recorded"
    assert run_indices, "expected unaffected rules to run"
    assert max(decide_indices) < min(run_indices), (
        "every rule's applicability must be decided before any rule body executes"
    )

    ran_ids = {rid for kind, rid in events if kind == "run"}
    rec_by_id = {rec.rule_id: rec for rec in records}
    # Rules with does_not_apply (irrigation) or unknown (STEBBS-dependent) never ran.
    assert rec_by_id["irrigation"].status == "skipped"
    assert rec_by_id["irrigation"].blocked_by == ()
    assert "irrigation" not in ran_ids
    for rid in ("physics_params", "option_dependencies", "rcmethod", "setpoint", "forcing_height"):
        assert rec_by_id[rid].status == "skipped"
        assert rec_by_id[rid].blocked_by == ("model.physics.stebbs.enabled",)
        assert rid not in ran_ids


def test_declared_read_when_paths_valid_in_activation_graph() -> None:
    """Rules declare valid conditional schema read_when_paths from the activation graph."""
    graph = compile_activation_graph()
    catalogue = RulesRegistry.catalogue()
    declared_paths = [
        (rid, path)
        for rid, meta in catalogue.items()
        for path in meta.read_when_paths
    ]
    assert declared_paths, "expected rules to declare schema read_when_paths"
    for rid, path in declared_paths:
        assert path in graph.nodes, f"rule {rid!r} references unknown schema path {path!r}"
        assert graph.condition(path) != ALWAYS, (
            f"rule {rid!r} declares unconditional path {path!r} in read_when_paths"
        )


def test_gating_switches_table_matches_catalogue() -> None:
    """Our parametrised switch table covers 100% of switches gating rules in the catalogue."""
    from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
        gating_switches_for_catalogue,
    )

    discovered = gating_switches_for_catalogue(RulesRegistry.catalogue())
    assert discovered == frozenset(_EXPECTED_GATING_SWITCH_DEPENDENTS)


def test_stebbs_enabled_maybe_in_dev_mode_verdict_and_single_error() -> None:
    """gh#2666 witness: stebbs.enabled='maybe' in dev mode gives cannot_run, 0 faults, 1 error."""
    cfg = _fresh_sample()
    cfg["model"]["physics"]["stebbs"]["enabled"] = "maybe"

    report = validate_config(cfg, mode="dev")

    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    raw_codes = [issue.raw_code for issue in issues]
    assert not [c for c in raw_codes if c.startswith("VALIDATOR.RULE_FAILED.")]
    assert "MODE.DEV.EXPERIMENTAL_FEATURE" not in raw_codes
    assert not any(
        i.code == "experimental_features"
        and not i.raw_code.startswith("VALIDATOR.RULE_SKIPPED.")
        for i in issues
    )
    assert not [r for r in report.rule_evaluations if r["status"] == "incomplete"]

    invalid_issues = [
        i
        for i in issues
        if i.code == "invalid_field_value"
        and i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    assert len(invalid_issues) == 1
    assert invalid_issues[0].severity == "ERROR"
    assert invalid_issues[0].yaml_path == "model.physics.stebbs.enabled"

    records = _records_by_id(report)
    for rid in _STEBBS_ENABLED_DEPENDENT_RULES:
        assert rid in records, f"missing evaluation record for {rid}"
        assert records[rid]["status"] == "skipped", (rid, records[rid])
        assert "model.physics.stebbs.enabled" in records[rid].get("blocked_by", ()), (
            rid,
            records[rid],
        )
        assert any(
            i.code == rid and i.raw_code == f"VALIDATOR.RULE_SKIPPED.{rid}".upper()
            for i in issues
        )


@pytest.mark.parametrize("pipeline", ["A", "B", "AB", "ABC"])
@pytest.mark.parametrize(
    "switch_pattern",
    ["model.physics.stebbs.enabled", "model.physics.net_radiation"],
)
def test_invalid_switch_reported_once_across_pipelines(
    pipeline: str, switch_pattern: str
) -> None:
    """Every pipeline slice reports an invalid switch once as a blocking error."""
    cfg = _fresh_sample()
    written_path = _mutate_switch(cfg, switch_pattern, "maybe")

    report = validate_config(cfg, mode="dev", pipeline=pipeline, _internal=True)

    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    assert not [i for i in issues if i.raw_code.startswith("VALIDATOR.RULE_FAILED.")]
    invalid_issues = [
        i
        for i in issues
        if i.code == "invalid_field_value"
        and i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    assert len(invalid_issues) == 1, [(i.phase, i.yaml_path) for i in invalid_issues]
    assert invalid_issues[0].severity == "ERROR"
    assert invalid_issues[0].yaml_path == written_path


_ALL_GATING_SWITCH_CASES: tuple[tuple[str, frozenset[str]], ...] = (
    *sorted(_EXPECTED_GATING_SWITCH_DEPENDENTS.items()),
    ("model.physics.snow", _EXPECTED_GATING_SWITCH_DEPENDENTS["model.physics.snow_use"]),
)

_REPRESENTATIVE_INT_SWITCHES: frozenset[str] = frozenset({
    "model.physics.net_radiation",
    "model.physics.snow_use",
    "model.physics.snow",
    "model.physics.stebbs.enabled",
    "model.physics.stebbs.capacitance",
    "sites.*.properties.irrigation.daywat.monday",
})


@pytest.mark.parametrize(
    ("switch_pattern", "expected_dependents", "invalid_value"),
    [
        *(
            (switch_pattern, expected_dependents, "maybe")
            for switch_pattern, expected_dependents in _ALL_GATING_SWITCH_CASES
        ),
        *(
            (switch_pattern, expected_dependents, 999)
            for switch_pattern, expected_dependents in _ALL_GATING_SWITCH_CASES
            if switch_pattern in _REPRESENTATIVE_INT_SWITCHES
        ),
    ],
    ids=[
        *(f"{sw}-maybe" for sw, _ in _ALL_GATING_SWITCH_CASES),
        *(
            f"{sw}-999"
            for sw, _ in _ALL_GATING_SWITCH_CASES
            if sw in _REPRESENTATIVE_INT_SWITCHES
        ),
    ],
)
def test_every_gating_switch_invalid_holds_back_dependent_rules(
    switch_pattern: str,
    expected_dependents: frozenset[str],
    invalid_value: Any,
) -> None:
    """Each switch that gates a rule gives cannot_run, 0 faults, 1 error, and holds back dependents."""
    cfg = _fresh_sample()
    written_path = _mutate_switch(cfg, switch_pattern, invalid_value)

    report = validate_config(cfg, mode="dev")

    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    raw_codes = [issue.raw_code for issue in issues]
    assert not [c for c in raw_codes if c.startswith("VALIDATOR.RULE_FAILED.")], raw_codes
    if "experimental_features" in expected_dependents:
        assert "MODE.DEV.EXPERIMENTAL_FEATURE" not in raw_codes, raw_codes
        assert "MODE.PUBLIC.RESTRICTED_FEATURE" not in raw_codes, raw_codes
    assert not [r for r in report.rule_evaluations if r["status"] == "incomplete"]

    invalid_issues = [
        i
        for i in issues
        if i.raw_code in {"VALIDATOR.INVALID_FIELD_VALUE", "IRRIGATION.DAYWAT_FLAG"}
    ]
    assert len(invalid_issues) == 1, [(i.phase, i.yaml_path) for i in invalid_issues]
    issue = invalid_issues[0]
    assert issue.severity == "ERROR"
    if ".daywat." in switch_pattern and invalid_value == 999:
        assert issue.code == "irrigation_weekday_flags"
        assert issue.raw_code == "IRRIGATION.DAYWAT_FLAG"
        assert f"{written_path.split('.')[-1]}=999.0" in issue.message
    else:
        assert issue.code == "invalid_field_value"
        assert issue.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
        assert issue.yaml_path == written_path

    records = _records_by_id(report)
    for rid in expected_dependents:
        assert rid in records, f"{switch_pattern}: missing evaluation record for {rid}"
        assert records[rid]["status"] == "skipped", (switch_pattern, rid, records[rid])
        assert written_path in records[rid].get("blocked_by", ()), (
            switch_pattern,
            rid,
            records[rid],
        )
        assert any(
            i.code == rid and i.raw_code == f"VALIDATOR.RULE_SKIPPED.{rid}".upper()
            for i in issues
        )


def test_every_gating_switch_out_of_range_integer_blocks_in_catalogue() -> None:
    """Every gating switch rejects out-of-range integer 999 and blocks its dependents."""
    from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
        RuleApplicability,
        decide_catalogue_applicability,
    )

    catalogue_items = list(RulesRegistry.catalogue().items())
    for switch_pattern, expected_dependents in _ALL_GATING_SWITCH_CASES:
        cfg = _fresh_sample()
        written_path = _mutate_switch(cfg, switch_pattern, 999)
        decisions, invalid = decide_catalogue_applicability(catalogue_items, cfg)
        assert list(invalid) == [written_path], (switch_pattern, invalid)
        for rid in expected_dependents:
            assert decisions[rid] == RuleApplicability(
                "unknown", blocked_by=(written_path,)
            ), (switch_pattern, rid, decisions[rid])


def test_decide_rule_and_catalogue_applicability_three_values() -> None:
    """Direct API returns applies, does_not_apply, or unknown with blocked_by."""
    from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
        RuleApplicability,
        decide_catalogue_applicability,
        decide_rule_applicability,
    )

    catalogue = RulesRegistry.catalogue()
    rc_meta = catalogue["rcmethod"]

    cfg_off = _fresh_sample()
    assert (
        decide_rule_applicability(rc_meta, TypedConfigView.from_mapping(cfg_off))
        == RuleApplicability("does_not_apply")
    )

    cfg_on = _fresh_sample()
    cfg_on["model"]["physics"]["stebbs"]["enabled"] = True
    assert (
        decide_rule_applicability(rc_meta, TypedConfigView.from_mapping(cfg_on))
        == RuleApplicability("applies")
    )

    cfg_bad = _fresh_sample()
    cfg_bad["model"]["physics"]["stebbs"]["enabled"] = "maybe"
    decisions, invalid = decide_catalogue_applicability(
        [("rcmethod", rc_meta), ("geographic", catalogue["geographic"])],
        TypedConfigView.from_mapping(cfg_bad),
    )
    assert decisions["rcmethod"] == RuleApplicability(
        "unknown", blocked_by=("model.physics.stebbs.enabled",)
    )
    assert decisions["geographic"] == RuleApplicability("applies")
    assert list(invalid) == ["model.physics.stebbs.enabled"]

    # Kleene three-valued short-circuiting: with every daywat == 0.0, irrigation
    # does not apply even when water_use is invalid; with monday == 1.0 it is unknown.
    irr_meta = catalogue["irrigation"]
    cfg_irr_off = _fresh_sample()
    cfg_irr_off["model"]["physics"]["water_use"] = "maybe"
    assert (
        decide_rule_applicability(irr_meta, TypedConfigView.from_mapping(cfg_irr_off))
        == RuleApplicability("does_not_apply")
    )
    cfg_irr_on = _fresh_sample()
    cfg_irr_on["model"]["physics"]["water_use"] = "maybe"
    cfg_irr_on["sites"][0]["properties"]["irrigation"]["daywat"]["monday"] = 1.0
    assert (
        decide_rule_applicability(irr_meta, TypedConfigView.from_mapping(cfg_irr_on))
        == RuleApplicability("unknown", blocked_by=("model.physics.water_use",))
    )


def test_direct_planner_entry_points_hold_back_on_malformed_switch() -> None:
    """Direct calls to suggest/apply planners never crash on a malformed switch."""
    cfg = _fresh_sample()
    cfg["model"]["physics"]["stebbs"]["enabled"] = "maybe"

    suggest_errors = []
    suggest_records = []
    collect_science_suggestions(
        cfg, "2012-01-01", 2012, errors=suggest_errors, records=suggest_records
    )

    apply_errors = []
    apply_records = []
    run_scientific_adjustment_pipeline(
        cfg, "2012-01-01", 2012, errors=apply_errors, records=apply_records
    )

    for label, err_list, rec_list in (
        ("suggest", suggest_errors, suggest_records),
        ("apply", apply_errors, apply_records),
    ):
        assert not [
            r for r in err_list if str(r.code).startswith("VALIDATOR.RULE_FAILED.")
        ], label
        invalid = [r for r in err_list if r.code == "VALIDATOR.INVALID_FIELD_VALUE"]
        assert len(invalid) == 1, (label, invalid)
        assert invalid[0].path == "model.physics.stebbs.enabled"
        by_id = {rec.rule_id: rec for rec in rec_list}
        assert by_id["disabled_scheme_nullification"].status == "completed"
        for rid in _STEBBS_PLANNER_RULES:
            assert by_id[rid].status == "skipped", (label, rid, by_id[rid])
            assert by_id[rid].blocked_by == ("model.physics.stebbs.enabled",), (
                label,
                rid,
                by_id[rid],
            )


@pytest.mark.parametrize(
    ("pipeline", "switch_pattern", "invalid_value", "expected_blocked"),
    [
        ("A", "model.physics.net_radiation", 999, frozenset({"vertical_layer_dimensions"})),
        ("A", "model.physics.stebbs.enabled", "maybe", frozenset({"experimental_features"})),
        ("A", "model.physics.snow", "maybe", frozenset({"experimental_features"})),
        (
            "AB",
            "model.physics.net_radiation",
            999,
            frozenset({
                "vertical_layer_dimensions",
                "physics_params",
                "option_dependencies",
                "forcing_height",
            }),
        ),
        (
            "AB",
            "model.physics.snow",
            "maybe",
            frozenset({"experimental_features", "physics_params"}),
        ),
        (
            "AB",
            "model.physics.stebbs.capacitance",
            "maybe",
            _EXPECTED_GATING_SWITCH_DEPENDENTS["model.physics.stebbs.capacitance"],
        ),
        (
            "B",
            "model.physics.stebbs.capacitance",
            "maybe",
            _EXPECTED_GATING_SWITCH_DEPENDENTS["model.physics.stebbs.capacitance"],
        ),
        (
            "ABC",
            "model.physics.snow",
            "maybe",
            frozenset({"experimental_features", "physics_params"}),
        ),
        (
            "ABC",
            "model.physics.stebbs.capacitance",
            "maybe",
            _EXPECTED_GATING_SWITCH_DEPENDENTS["model.physics.stebbs.capacitance"],
        ),
        (
            "ABC",
            "model.physics.stebbs.enabled",
            "maybe",
            _STEBBS_ENABLED_DEPENDENT_RULES,
        ),
    ],
)
def test_staged_file_outputs_preserve_single_invalid_switch_error(
    tmp_path: Path,
    pipeline: str,
    switch_pattern: str,
    invalid_value: Any,
    expected_blocked: frozenset[str],
) -> None:
    """File-backed staged runs preserve written switch spellings and emit one error in report and disk files."""
    cfg = _fresh_sample()
    written_path = _mutate_switch(cfg, switch_pattern, invalid_value)
    cfg_path = tmp_path / "case.yml"
    cfg_path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")

    report = validate_config(
        cfg_path,
        pipeline=pipeline,
        mode="dev",
        forcing="off",
        write_outputs=True,
        _internal=True,
    )

    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    assert not [i for i in issues if i.raw_code.startswith("VALIDATOR.RULE_FAILED.")]
    invalid_issues = [
        i
        for i in issues
        if i.code == "invalid_field_value"
        and i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    assert len(invalid_issues) == 1, [(i.phase, i.yaml_path) for i in invalid_issues]
    assert invalid_issues[0].severity == "ERROR"
    assert invalid_issues[0].yaml_path == written_path

    records = _records_by_id(report)
    for rid in expected_blocked:
        assert rid in records, (pipeline, switch_pattern, rid)
        assert records[rid]["status"] == "skipped", (pipeline, switch_pattern, rid, records[rid])
        assert records[rid].get("blocked_by") == [written_path], (
            pipeline,
            switch_pattern,
            rid,
            records[rid],
        )

    json_report = tmp_path / "report_case.json"
    txt_report = tmp_path / "report_case.txt"
    assert json_report.is_file()
    assert txt_report.is_file()

    payload = json.loads(json_report.read_text(encoding="utf-8"))
    assert payload["verdict"] == "cannot_run"
    disk_issues = [
        issue
        for phase in payload["phases"]
        for issue in phase["issues"]
    ]
    assert not [
        i for i in disk_issues if str(i.get("legacy_code", "")).startswith("VALIDATOR.RULE_FAILED.")
    ]
    disk_invalid = [
        i
        for i in disk_issues
        if i["code"] == "invalid_field_value"
        and i.get("legacy_code") == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    assert len(disk_invalid) == 1, disk_invalid
    assert disk_invalid[0]["severity"] == "ERROR"
    assert disk_invalid[0]["yaml_path"] == written_path

    disk_records = {
        rec["rule_id"]: rec
        for phase in payload["phases"]
        for rec in phase.get("extra", {}).get("rule_evaluations", ())
    }
    for rid in expected_blocked:
        assert rid in disk_records, (pipeline, switch_pattern, rid)
        assert disk_records[rid]["status"] == "skipped", (
            pipeline,
            switch_pattern,
            rid,
            disk_records[rid],
        )
        assert disk_records[rid].get("blocked_by") == [written_path], (
            pipeline,
            switch_pattern,
            rid,
            disk_records[rid],
        )

    assert written_path in txt_report.read_text(encoding="utf-8")


@pytest.mark.medium
@pytest.mark.parametrize(
    "capacitance_value",
    [
        pytest.param(RCMethod.PARAMETERISE, id="enum"),
        pytest.param({"value": RCMethod.PARAMETERISE}, id="wrapped_enum"),
        pytest.param(RefValue(value=2), id="ref_value_code"),
        pytest.param(
            RefValue[RCMethod](value=RCMethod.PARAMETERISE),
            id="ref_value_enum",
        ),
    ],
)
def test_enum_and_ref_value_switch_spellings_pass_applicability(
    capacitance_value: Any,
) -> None:
    """Enum and RefValue switch forms stay valid after ValidationContext freezes them."""
    for science_fixes in ("suggest", "apply"):
        cfg = _fresh_sample()
        stebbs = cfg["model"]["physics"]["stebbs"]
        stebbs["enabled"] = True
        stebbs["capacitance"] = capacitance_value

        report = validate_config(cfg, mode="dev", science_fixes=science_fixes)
        assert report.verdict == "config_runnable", (
            science_fixes,
            [(i.code, i.yaml_path, i.message) for i in report.errors],
        )
        issues = _all_issues(report)
        assert not [i for i in issues if i.raw_code.startswith("VALIDATOR.RULE_FAILED.")]
        assert not [
            i
            for i in issues
            if i.code == "invalid_field_value"
            or i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
        ]

    cfg = _fresh_sample()
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["enabled"] = True
    stebbs["capacitance"] = capacitance_value
    ctx = ValidationContext(
        yaml_data=normalise_config(cfg).data,
        start_date="2012-01-01",
        profile="dev",
    )
    results, records = RulesRegistry(context=ctx).run_validation_with_records(
        profile="dev"
    )
    assert not [r for r in results if r.code == "VALIDATOR.INVALID_FIELD_VALUE"]
    rec_by_id = {rec.rule_id: rec for rec in records}
    assert rec_by_id["physics_params"].status == "completed"
    assert rec_by_id["rcmethod"].status == "completed"


@pytest.mark.parametrize(
    "bad_capacitance",
    [
        pytest.param(RefValue(value="maybe"), id="ref_value_bad_name"),
        pytest.param(RefValue(value=99), id="ref_value_bad_code"),
    ],
)
def test_invalid_ref_value_switch_reported_once_and_blocks_dependents(
    bad_capacitance: Any,
) -> None:
    """Malformed RefValue switch wrappers emit one invalid-field error and skip dependents."""
    cfg = _fresh_sample()
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["enabled"] = True
    stebbs["capacitance"] = bad_capacitance

    report = validate_config(cfg, mode="dev", science_fixes="suggest")
    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    assert not [i for i in issues if i.raw_code.startswith("VALIDATOR.RULE_FAILED.")]
    invalid = [
        i
        for i in issues
        if i.code == "invalid_field_value"
        and i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    assert len(invalid) == 1, invalid
    assert invalid[0].yaml_path == "model.physics.stebbs.capacitance"
    records = _records_by_id(report)
    assert records["rcmethod"]["status"] == "skipped"
    assert records["rcmethod"]["blocked_by"] == ["model.physics.stebbs.capacitance"]


def test_policy_rule_applicability_decided_before_policy_body_runs(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """``experimental_features`` does not execute its body when a governing switch is invalid."""
    from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
        engine as validation_engine,
    )

    def _fail_if_called(*args: Any, **kwargs: Any) -> list[Any]:
        raise AssertionError("policy body must not run when applicability is unknown")

    monkeypatch.setattr(validation_engine, "_build_policy_issues", _fail_if_called)

    for mode, continue_on_error in (("dev", True), ("public", False)):
        cfg = _fresh_sample()
        _mutate_switch(cfg, "model.physics.snow_use", 999)
        report = validate_config(
            cfg, mode=mode, continue_on_error=continue_on_error
        )
        assert report.verdict == "cannot_run", (mode, continue_on_error)
        records = _records_by_id(report)
        assert records["experimental_features"]["status"] == "skipped"
        assert records["experimental_features"]["blocked_by"] == [
            "model.physics.snow_use"
        ]


@pytest.mark.parametrize(
    "switch_pattern",
    ["model.physics.snow_use", "model.physics.snow"],
)
@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("continue_on_error", [True, False])
def test_invalid_snow_selector_never_emits_experimental_feature_notices(
    switch_pattern: str,
    mode: str,
    continue_on_error: bool,
) -> None:
    """Out-of-range ``snow_use``/``snow`` integer 999 never emits policy notices in any mode."""
    cfg = _fresh_sample()
    written_path = _mutate_switch(cfg, switch_pattern, 999)

    report = validate_config(
        cfg, mode=mode, continue_on_error=continue_on_error
    )

    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    raw_codes = [issue.raw_code for issue in issues]
    assert "MODE.PUBLIC.RESTRICTED_FEATURE" not in raw_codes, raw_codes
    assert "MODE.DEV.EXPERIMENTAL_FEATURE" not in raw_codes, raw_codes
    assert not [c for c in raw_codes if c.startswith("VALIDATOR.RULE_FAILED.")], raw_codes
    assert not [r for r in report.rule_evaluations if r["status"] == "incomplete"]

    invalid_issues = [
        i
        for i in issues
        if i.code == "invalid_field_value"
        and i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    assert len(invalid_issues) == 1, [(i.phase, i.yaml_path) for i in invalid_issues]
    assert invalid_issues[0].severity == "ERROR"
    assert invalid_issues[0].yaml_path == written_path

    records = _records_by_id(report)
    assert records["experimental_features"]["status"] == "skipped"
    assert records["experimental_features"]["blocked_by"] == [written_path]


def test_invalid_snow_selector_direct_helpers_and_cli_stop_on_error(
    tmp_path: Path,
) -> None:
    """Direct policy helpers and CLI ``--stop-on-error`` ignore invalid snow selectors."""
    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.suews_cli import cli  # ruff: ignore[import-outside-top-level]
    from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
        build_experimental_feature_issues,
        check_public_mode_restrictions,
    )

    for switch_pattern, bad_val in (
        ("model.physics.snow_use", 999),
        ("model.physics.snow", 999),
        ("model.physics.snow_use", {"value": 999}),
        ("model.physics.snow_use", {"value": 1, "extra": 2}),
    ):
        cfg = _fresh_sample()
        _mutate_switch(cfg, switch_pattern, bad_val)
        assert check_public_mode_restrictions(cfg) == [], (switch_pattern, bad_val)
        for mode in ("public", "dev"):
            assert (
                build_experimental_feature_issues(cfg, mode=mode, phase="A") == []
            ), (switch_pattern, bad_val, mode)

    cfg = _fresh_sample()
    _mutate_switch(cfg, "model.physics.snow", 999)
    yaml_path = tmp_path / "bad_snow.yml"
    yaml_path.write_text(
        _dump_yaml(cfg, sort_keys=False), encoding="utf-8"
    )

    result = CliRunner().invoke(
        cli,
        [
            "validate",
            str(yaml_path),
            "--forcing",
            "off",
            "--stop-on-error",
            "--format",
            "json",
        ],
    )
    assert result.exit_code == 1, result.output
    envelope = json.loads(result.output)
    error_codes = [err.get("code") for err in envelope.get("errors", [])]
    error_legacy_codes = [err.get("legacy_code") for err in envelope.get("errors", [])]
    assert "experimental_features_restricted" not in error_codes, envelope
    assert "MODE.PUBLIC.RESTRICTED_FEATURE" not in error_legacy_codes, envelope
    assert any(
        err.get("code") == "invalid_field_value"
        and err.get("legacy_code") == "VALIDATOR.INVALID_FIELD_VALUE"
        and err.get("yaml_path") == "model.physics.snow"
        for err in envelope.get("errors", [])
    ), envelope


@pytest.mark.core
@pytest.mark.slow
def test_planners_without_errors_collector_run_when_enabled_and_block_invalid_switches() -> (
    None
):
    """Enabled-only STEBBS planners run cleanly and ``errors=None`` never leaks ``InvalidFieldValue``."""
    from supy.data_model.validation.pipeline.patches import (  # ruff: ignore[import-outside-top-level]
        plan_model_dependent_nullification_patches,
        plan_rcmethod_patches,
        plan_setpointmethod_patches,
    )

    cfg = _fresh_sample()
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["enabled"] = True
    stebbs["capacitance"] = 0
    stebbs["setpoint"] = 2
    archetype = cfg["sites"][0]["properties"]["building_archetype"]
    archetype["fraction_heat_capacity_roof_external"] = 0.2
    archetype["setpoint_temperature_heating_air"] = 20.0

    rc_plan = plan_rcmethod_patches(cfg)
    assert any(
        p.path.endswith("fraction_heat_capacity_roof_external")
        for p in rc_plan.patches
    )
    sp_plan = plan_setpointmethod_patches(cfg)
    assert any(
        p.path.endswith("setpoint_temperature_heating_air") for p in sp_plan.patches
    )
    null_plan = plan_model_dependent_nullification_patches(cfg)
    assert not any(
        adj.rule_id == "disabled_scheme_nullification"
        and adj.parameter in {"stebbs", "building_archetype"}
        for adj in null_plan.adjustments
    )

    suggest_records = []
    collect_science_suggestions(
        cfg, "2012-01-01", 2012, records=suggest_records
    )
    apply_records = []
    run_scientific_adjustment_pipeline(
        cfg, "2012-01-01", 2012, records=apply_records
    )

    for label, rec_list in (("suggest", suggest_records), ("apply", apply_records)):
        by_id = {rec.rule_id: rec for rec in rec_list}
        for rid in (
            "rcmethod_capacity_fix",
            "disabled_scheme_nullification",
            "setpoint_cleanup",
            "wwr_wall_window_cleanup",
        ):
            assert by_id[rid].status == "completed", (label, rid, by_id[rid])

    for switch_pattern, bad_val in (
        ("model.physics.stebbs.enabled", 999),
        ("model.physics.stebbs.capacitance", 999),
        ("model.physics.stebbs.setpoint", 999),
        ("model.physics.stebbs.same_albedo_wall", "maybe"),
    ):
        bad_cfg = _fresh_sample()
        _mutate_switch(bad_cfg, switch_pattern, bad_val)
        collect_science_suggestions(bad_cfg, "2012-01-01", 2012)
        run_scientific_adjustment_pipeline(bad_cfg, "2012-01-01", 2012)


def test_deprecated_stebbs_same_switches_allow_null_and_block_on_malformed() -> None:
    """Deprecated optional STEBBS ``same_*`` switches accept null and still block dependents on malformed values."""
    same_keys = (
        "same_albedo_wall",
        "same_albedo_roof",
        "same_emissivity_wall",
        "same_emissivity_roof",
    )
    for null_val in (None, {"value": None}):
        cfg = _fresh_sample()
        stebbs = cfg["model"]["physics"]["stebbs"]
        stebbs["enabled"] = True
        for key in same_keys:
            stebbs[key] = null_val
        report = validate_config(cfg, mode="dev")
        assert report.verdict == "config_runnable", (
            null_val,
            [(i.code, i.yaml_path, i.message) for i in report.errors],
        )
        assert not [
            i
            for i in _all_issues(report)
            if i.code == "invalid_field_value"
            or i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
        ]

    for bad_val in ("maybe", 999):
        cfg = _fresh_sample()
        stebbs = cfg["model"]["physics"]["stebbs"]
        stebbs["enabled"] = True
        stebbs["same_albedo_wall"] = bad_val
        report = validate_config(cfg, mode="dev")
        assert report.verdict == "cannot_run", bad_val
        issues = _all_issues(report)
        invalid = [
            i
            for i in issues
            if i.code == "invalid_field_value"
            and i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
        ]
        assert len(invalid) == 1, (bad_val, invalid)
        assert invalid[0].yaml_path == "model.physics.stebbs.same_albedo_wall"
        records = _records_by_id(report)
        assert records["physics_params"]["status"] == "completed", bad_val
        for rid in ("same_albedo", "wwr_wall_window_cleanup"):
            assert records[rid]["status"] == "skipped", (bad_val, rid, records[rid])
            assert records[rid]["blocked_by"] == [
                "model.physics.stebbs.same_albedo_wall"
            ], (bad_val, rid, records[rid])


@pytest.mark.parametrize("pipeline", ["B", None])
@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("leaf", ["capacitance", "setpoint", "same_albedo_wall", "same_albedo_roof", "same_emissivity_wall", "same_emissivity_roof"])
@pytest.mark.parametrize("raw,invalid", [
    (True, True), ({"value": True}, True), ([], True), (float("nan"), True),
    ({"value": "NaN"}, True), ({"value": 1, "extra": 2}, True),
    ({"value": 1, "ref": 5}, True), (None, False), (1, False),
    ("constant", False), (3.25, False),
])
def test_r8_disabled_selector_publication(pipeline, mode, leaf, raw, invalid):
    # Only selector publication is under test. Keep every mode and phase
    # combination without repeatedly constructing unrelated site profiles.
    cfg = {"model": {"physics": {"stebbs": {"enabled": False, leaf: raw}}}}
    physics = cfg["model"]["physics"]
    physics.update(storage_heat=0, ohm_inc_qf=None, ehc_surface_coupling=None)
    kwargs = {"pipeline": pipeline, "_internal": True} if pipeline else {}
    report = validate_config(cfg, mode=mode, **kwargs)
    errors = [
        i.yaml_path
        for i in _all_issues(report)
        if i.code == "invalid_field_value"
        and i.raw_code == "VALIDATOR.INVALID_FIELD_VALUE"
    ]
    if leaf.startswith("same_") and raw in (True, {"value": True}):
        invalid = False
    assert errors == ([f"model.physics.stebbs.{leaf}"] if invalid else [])
