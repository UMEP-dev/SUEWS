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
        physics["storage_heat"] = {"value": "ohm"}
        physics["ohm_inc_qf"] = invalid_value
    elif switch_pattern == "model.physics.ehc_surface_coupling":
        physics["storage_heat"] = {"value": "ehc"}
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
        physics["water_use"] = {"value": "modelled"}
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
    assert rec_by_id["irrigation"].status == "not_applicable"
    assert rec_by_id["irrigation"].reason == "inapplicable_physics"
    assert rec_by_id["irrigation"].blocked_by == ()
    assert "irrigation" not in ran_ids
    for rid in ("physics_params", "option_dependencies", "rcmethod", "setpoint", "forcing_height"):
        assert rec_by_id[rid].status == "blocked"
        assert rec_by_id[rid].reason == "invalid_input"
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
    graph = compile_activation_graph()
    catalogue = RulesRegistry.catalogue()
    read_paths = {
        # ``vertical_layer_dimensions`` starts from the SPARTACUS block itself.
        "sites.*.properties.spartacus",
        *(path for meta in catalogue.values() for path in meta.read_when_paths),
    }
    switches = {path for meta in catalogue.values() for path in meta.switch_paths}
    switches.update(
        source
        for path in read_paths
        for conjunction in graph.condition(path)
        for atom in conjunction
        for source in atom.paths
    )
    discovered = {
        switch
        for switch in switches
        if switch.startswith((
            "model.physics.",
            "sites.*.properties.irrigation.daywat.",
        ))
    }
    assert discovered == set(_EXPECTED_GATING_SWITCH_DEPENDENTS)


def test_stebbs_enabled_maybe_in_dev_mode_verdict_and_single_error() -> None:
    """gh#2666 witness: stebbs.enabled='maybe' in dev mode gives cannot_run, 0 faults, 1 error."""
    cfg = _fresh_sample()
    cfg["model"]["physics"]["stebbs"]["enabled"] = "maybe"

    report = validate_config(cfg, mode="dev")

    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    found = [(issue.code, issue.severity) for issue in issues]
    assert not [c for c, _ in found if c == "validator.rule_failed"]
    assert ("scheme.experimental", "WARNING") not in found
    assert not any(i.rule_id == "experimental_features" for i in issues)
    assert not [r for r in report.rule_evaluations if r["status"] == "incomplete"]

    invalid_issues = [
        i
        for i in issues
        if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
    ]
    assert len(invalid_issues) == 1
    assert invalid_issues[0].severity == "ERROR"
    assert invalid_issues[0].yaml_path == "model.physics.stebbs.enabled"

    records = _records_by_id(report)
    for rid in _STEBBS_ENABLED_DEPENDENT_RULES:
        assert rid in records, f"missing evaluation record for {rid}"
        assert records[rid]["status"] == "blocked", (rid, records[rid])
        assert records[rid]["reason"] == "invalid_input", (rid, records[rid])
        assert "model.physics.stebbs.enabled" in records[rid].get("blocked_by", ()), (
            rid,
            records[rid],
        )
        assert rid in invalid_issues[0].blocked_rules, (rid, invalid_issues[0])


@pytest.mark.parametrize(
    "switch_pattern",
    ["model.physics.stebbs.enabled", "model.physics.net_radiation"],
)
def test_invalid_switch_reported_once(switch_pattern: str) -> None:
    """Unified validation reports an invalid switch once as a blocking error."""
    cfg = _fresh_sample()
    written_path = _mutate_switch(cfg, switch_pattern, "maybe")

    report = validate_config(cfg, mode="dev")

    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    assert not [i for i in issues if i.code == "validator.rule_failed"]
    invalid_issues = [
        i
        for i in issues
        if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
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
    found = [(issue.code, issue.severity) for issue in issues]
    assert not [c for c, _ in found if c == "validator.rule_failed"], found
    if "experimental_features" in expected_dependents:
        assert ("scheme.experimental", "WARNING") not in found, found
        assert ("scheme.experimental", "ERROR") not in found, found
    assert not [r for r in report.rule_evaluations if r["status"] == "incomplete"]

    # Select the rule-runner's invalid-field report (excluding Phase C model-check
    # findings, whose category is now also resolved to VALIDATOR from the catalogue
    # under gh#2875; cross-phase alias dedup for laimethod/snow_use stays in gh#2876).
    invalid_issues = [
        i
        for i in issues
        if (
            i.phase != "C"
            and i.rule_id == "invalid_field_value"
            and i.category == "VALIDATOR"
        )
        or (i.rule_id == "irrigation_weekday_flags" and i.code == "value.not_allowed")
    ]
    assert len(invalid_issues) == 1, [(i.phase, i.yaml_path) for i in invalid_issues]
    issue = invalid_issues[0]
    assert issue.severity == "ERROR"
    if ".daywat." in switch_pattern and invalid_value == 999:
        assert issue.rule_id == "irrigation_weekday_flags"
        assert issue.code == "value.not_allowed"
        assert f"{written_path.split('.')[-1]}=999.0" in issue.message
    else:
        assert issue.rule_id == "invalid_field_value" and issue.category == "VALIDATOR"
        assert issue.yaml_path == written_path

    records = _records_by_id(report)
    for rid in expected_dependents:
        assert rid in records, f"{switch_pattern}: missing evaluation record for {rid}"
        assert records[rid]["status"] == "blocked", (switch_pattern, rid, records[rid])
        assert records[rid]["reason"] == "invalid_input", (
            switch_pattern,
            rid,
            records[rid],
        )
        assert written_path in records[rid].get("blocked_by", ()), (
            switch_pattern,
            rid,
            records[rid],
        )
        assert rid in issue.blocked_rules, (switch_pattern, rid, issue)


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
            r for r in err_list if r.code == "validator.rule_failed"
        ], label
        invalid = [r for r in err_list if (r.rule_id == "invalid_field_value" and r.category == "VALIDATOR")]
        assert len(invalid) == 1, (label, invalid)
        assert invalid[0].path == "model.physics.stebbs.enabled"
        by_id = {rec.rule_id: rec for rec in rec_list}
        assert by_id["disabled_scheme_nullification"].status == "completed"
        for rid in _STEBBS_PLANNER_RULES:
            assert by_id[rid].status == "blocked", (label, rid, by_id[rid])
            assert by_id[rid].reason == "invalid_input", (label, rid, by_id[rid])
            assert by_id[rid].blocked_by == ("model.physics.stebbs.enabled",), (
                label,
                rid,
                by_id[rid],
            )


@pytest.mark.parametrize(
    ("switch_pattern", "invalid_value", "expected_blocked"),
    [
        (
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
            "model.physics.snow",
            "maybe",
            frozenset({"experimental_features", "physics_params"}),
        ),
        (
            "model.physics.stebbs.capacitance",
            "maybe",
            _EXPECTED_GATING_SWITCH_DEPENDENTS["model.physics.stebbs.capacitance"],
        ),
        (
            "model.physics.stebbs.enabled",
            "maybe",
            _STEBBS_ENABLED_DEPENDENT_RULES,
        ),
    ],
)
def test_written_file_outputs_preserve_single_invalid_switch_error(
    tmp_path: Path,
    switch_pattern: str,
    invalid_value: Any,
    expected_blocked: frozenset[str],
) -> None:
    """File-backed runs preserve written switch spellings and emit one error in report and disk files."""
    cfg = _fresh_sample()
    written_path = _mutate_switch(cfg, switch_pattern, invalid_value)
    cfg_path = tmp_path / "case.yml"
    cfg_path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")

    report = validate_config(
        cfg_path,
        mode="dev",
        forcing="off",
        write_outputs=True,
    )

    assert report.verdict == "cannot_run"
    issues = _all_issues(report)
    assert not [i for i in issues if i.code == "validator.rule_failed"]
    invalid_issues = [
        i
        for i in issues
        if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
    ]
    assert len(invalid_issues) == 1, [(i.phase, i.yaml_path) for i in invalid_issues]
    assert invalid_issues[0].severity == "ERROR"
    assert invalid_issues[0].yaml_path == written_path

    records = _records_by_id(report)
    for rid in expected_blocked:
        assert rid in records, (switch_pattern, rid)
        assert records[rid]["status"] == "blocked", (switch_pattern, rid, records[rid])
        assert records[rid]["reason"] == "invalid_input", (switch_pattern, rid, records[rid])
        assert records[rid].get("blocked_by") == [written_path], (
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
    disk_issues = payload["findings"]
    assert not [i for i in disk_issues if i.get("verdict") == "incomplete"]
    assert not [
        rec
        for rec in payload.get("rule_evaluations", ())
        if rec.get("status") == "incomplete"
    ]
    disk_invalid = [
        i
        for i in disk_issues
        if i["rule_id"] == "invalid_field_value"
    ]
    assert len(disk_invalid) == 1, disk_invalid
    assert disk_invalid[0]["severity"] == "ERROR"
    assert disk_invalid[0]["yaml_path"] == written_path

    disk_records = {
        rec["rule_id"]: rec
        for rec in payload.get("rule_evaluations", ())
    }
    for rid in expected_blocked:
        assert rid in disk_records, (switch_pattern, rid)
        assert disk_records[rid]["status"] == "blocked", (
            switch_pattern,
            rid,
            disk_records[rid],
        )
        assert disk_records[rid]["reason"] == "invalid_input", (
            switch_pattern,
            rid,
            disk_records[rid],
        )
        assert disk_records[rid].get("blocked_by") == [written_path], (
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
        pytest.param(RefValue(value="parameterise"), id="ref_value_name"),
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
        assert not [i for i in issues if i.code == "validator.rule_failed"]
        assert not [
            i
            for i in issues
            if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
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
    assert not [r for r in results if (r.rule_id == "invalid_field_value" and r.category == "VALIDATOR")]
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
    assert not [i for i in issues if i.code == "validator.rule_failed"]
    invalid = [
        i
        for i in issues
        if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
    ]
    assert len(invalid) == 1, invalid
    assert invalid[0].yaml_path == "model.physics.stebbs.capacitance"
    records = _records_by_id(report)
    assert records["rcmethod"]["status"] == "blocked"
    assert records["rcmethod"]["reason"] == "invalid_input"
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
        assert records["experimental_features"]["status"] == "blocked"
        assert records["experimental_features"]["reason"] == "invalid_input"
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
    found = [(issue.code, issue.severity) for issue in issues]
    assert ("scheme.experimental", "ERROR") not in found, found
    assert ("scheme.experimental", "WARNING") not in found, found
    assert not [c for c, _ in found if c == "validator.rule_failed"], found
    assert not [r for r in report.rule_evaluations if r["status"] == "incomplete"]

    invalid_issues = [
        i
        for i in issues
        if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
    ]
    assert len(invalid_issues) == 1, [(i.phase, i.yaml_path) for i in invalid_issues]
    assert invalid_issues[0].severity == "ERROR"
    assert invalid_issues[0].yaml_path == written_path

    records = _records_by_id(report)
    assert records["experimental_features"]["status"] == "blocked"
    assert records["experimental_features"]["reason"] == "invalid_input"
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
    error_codes = [err.get("issue_code") for err in envelope.get("errors", [])]
    assert "scheme.experimental" not in error_codes, envelope
    assert "experimental_features" not in [
        err.get("rule_id") for err in envelope.get("errors", [])
    ], envelope
    assert any(
        err.get("rule_id") == "invalid_field_value"
        and err.get("yaml_path") == "model.physics.snow"
        for err in envelope.get("errors", [])
    ), envelope


# gh#2993: ``experimental_features`` applies when any one of its switches is
# on, so one valid switch known to be on decides that it applies even when the
# other switch is invalid. Examples 1-3 and 5-7 come from the rule sections on
# #2993; the E-numbered ones are the independent reviewer's counter-examples.
# Each case: (id, edits to model.physics, mode, record status, blocked_by,
# restriction messages this rule reports, invalid-switch paths reported).
_STEBBS_MSG = "STEBBS is enabled"
_SNOW_MSG = "Snow calculations are enabled"
_SNOW = "model.physics.snow"
_STEBBS = "model.physics.stebbs.enabled"


def _physics_edit(**changes: Any):
    """Return an edit of a configuration's ``model.physics``.

    ``stebbs_enabled``/``stebbs_capacitance`` set STEBBS sub-keys, ``_drop``
    removes keys, and ``_two_sites`` appends a copy of the first site.
    """

    def _edit(cfg: dict[str, Any]) -> None:
        if changes.get("_two_sites"):
            cfg["sites"].append(copy.deepcopy(cfg["sites"][0]))
        physics = cfg["model"]["physics"]
        for key in changes.get("_drop", ()):
            if key == "stebbs.enabled":
                physics["stebbs"].pop("enabled", None)
            else:
                physics.pop(key, None)
        for key, value in changes.items():
            if key in {"_drop", "_two_sites"}:
                continue
            if key == "stebbs_enabled":
                physics["stebbs"]["enabled"] = value
            elif key == "stebbs_capacitance":
                physics["stebbs"]["capacitance"] = value
            else:
                physics[key] = value

    return _edit


_ANY_SWITCH_ON_CASES: tuple[tuple[Any, ...], ...] = (
    # Rule-section examples.
    ("ex1", _physics_edit(stebbs_enabled=True, snow=999), "public", "completed", (), (_STEBBS_MSG,), (_SNOW,)),
    ("ex1-dev", _physics_edit(stebbs_enabled=True, snow=999), "dev", "completed", (), (_STEBBS_MSG,), (_SNOW,)),
    ("ex2", _physics_edit(stebbs_enabled="maybe", snow="enabled"), "public", "completed", (), (_SNOW_MSG,), (_STEBBS,)),
    ("ex3", _physics_edit(stebbs_enabled=None, snow="enabled"), "public", "completed", (), (_SNOW_MSG,), (_STEBBS,)),
    ("ex5", _physics_edit(stebbs_enabled=False, snow=999), "public", "blocked", (_SNOW,), (), (_SNOW,)),
    ("ex6", _physics_edit(stebbs_enabled="maybe"), "public", "blocked", (_STEBBS,), (), (_STEBBS,)),
    ("ex7", _physics_edit(stebbs_enabled="maybe", snow=999), "public", "blocked", (_STEBBS, _SNOW), (), (_STEBBS, _SNOW)),
    # Independent counter-examples.
    ("E8", _physics_edit(stebbs_enabled={"value": True}, snow=999), "public", "completed", (), (_STEBBS_MSG,), (_SNOW,)),
    ("E9", _physics_edit(stebbs_enabled={"value": "maybe"}, snow={"value": 999}), "public", "blocked", (_STEBBS, _SNOW), (), (_STEBBS, _SNOW)),
    ("E10", _physics_edit(_drop=("snow",), snow_use=999, stebbs_enabled=True), "public", "completed", (), (_STEBBS_MSG,), ("model.physics.snow_use",)),
    ("E11", _physics_edit(stebbs=1, snow=999), "public", "completed", (), (_STEBBS_MSG,), (_SNOW,)),
    ("E12", _physics_edit(stebbs_enabled=True, snow="enabled"), "public", "completed", (), (_STEBBS_MSG, _SNOW_MSG), ()),
    ("E13", _physics_edit(stebbs_enabled=True, snow="enabled"), "dev", "completed", (), (_STEBBS_MSG, _SNOW_MSG), ()),
    ("E15", _physics_edit(stebbs_enabled=False, snow=999), "dev", "blocked", (_SNOW,), (), (_SNOW,)),
    ("E16", _physics_edit(stebbs_enabled=[True], snow="enabled"), "public", "completed", (), (_SNOW_MSG,), (_STEBBS,)),
    ("E17", _physics_edit(stebbs_enabled=True, snow=-1), "public", "completed", (), (_STEBBS_MSG,), (_SNOW,)),
    ("E18", _physics_edit(stebbs_enabled=False, snow={"mode": "enabled"}), "public", "blocked", (_SNOW,), (), (_SNOW,)),
    ("E19", _physics_edit(stebbs_enabled=True, stebbs_capacitance=999), "public", "completed", (), (_STEBBS_MSG,), ("model.physics.stebbs.capacitance",)),
    ("E20", _physics_edit(stebbs_enabled=False, snow=None), "public", "completed", (), (), ()),
    ("E21", _physics_edit(_drop=("snow",), stebbs_enabled=False), "public", "completed", (), (), ()),
    ("E21b", _physics_edit(_drop=("stebbs.enabled",), snow="enabled"), "public", "completed", (), (_SNOW_MSG,), ()),
    ("E22", _physics_edit(_drop=("stebbs",), snow=999), "public", "blocked", (_SNOW,), (), (_SNOW,)),
    ("E23", _physics_edit(stebbs_enabled="true", snow="enabled"), "public", "completed", (), (_STEBBS_MSG, _SNOW_MSG), ()),
    ("E25", _physics_edit(_two_sites=True, stebbs_enabled=True, snow=999), "public", "completed", (), (_STEBBS_MSG,), (_SNOW,)),
    # Snow under both spellings with different values: the clash is reported on
    # its own and this rule reads the value written under ``snow``.
    ("clash-snow-on-stebbs-invalid", _physics_edit(stebbs_enabled="maybe", snow="enabled", snow_use="disabled"), "public", "completed", (), (_SNOW_MSG,), (_STEBBS,)),
    ("clash-snow-on-stebbs-null", _physics_edit(stebbs_enabled=None, snow="enabled", snow_use="disabled"), "public", "completed", (), (_SNOW_MSG,), (_STEBBS,)),
    ("clash-snow-off-stebbs-invalid", _physics_edit(stebbs_enabled="maybe", snow="disabled", snow_use="enabled"), "public", "blocked", (_STEBBS,), (), (_STEBBS,)),
    ("clash-snow-off-stebbs-on", _physics_edit(stebbs_enabled=True, snow="disabled", snow_use="enabled"), "public", "completed", (), (_STEBBS_MSG,), ()),
)


@pytest.mark.parametrize(
    ("edit", "mode", "status", "blocked_by", "messages", "invalid_paths"),
    [case[1:] for case in _ANY_SWITCH_ON_CASES],
    ids=[case[0] for case in _ANY_SWITCH_ON_CASES],
)
def test_experimental_features_decided_by_a_valid_switch_that_is_on(
    edit: Any,
    mode: str,
    status: str,
    blocked_by: tuple[str, ...],
    messages: tuple[str, ...],
    invalid_paths: tuple[str, ...],
) -> None:
    """An invalid switch does not hide a restriction a valid switch already shows (gh#2993)."""
    cfg = _fresh_sample()
    edit(cfg)
    both_spellings = {"snow", "snow_use"} <= cfg["model"]["physics"].keys()

    report = validate_config(cfg, mode=mode, forcing="off", science_fixes="suggest")

    record = _records_by_id(report)["experimental_features"]
    assert record["status"] == status, record
    assert tuple(record.get("blocked_by") or ()) == blocked_by, record
    assert bool(record.get("blocks")) == (mode == "public" and bool(messages)), record
    own = [i for i in _all_issues(report) if i.rule_id == "experimental_features"]
    assert len(own) == len(messages), [(i.severity, i.message) for i in own]
    for issue, text in zip(own, messages, strict=True):
        assert issue.code == "scheme.experimental"
        assert issue.yaml_path == "model.physics"
        assert text in issue.message
        assert issue.severity == ("ERROR" if mode == "public" else "WARNING")
    # Each invalid switch is still reported exactly once, as a blocking error.
    invalid = sorted(
        i.yaml_path
        for i in _all_issues(report)
        if i.phase != "C"
        and i.rule_id == "invalid_field_value"
        and i.category == "VALIDATOR"
    )
    assert invalid == sorted(invalid_paths), invalid
    # Snow under both spellings is reported exactly once, as a blocking error.
    clashes = [
        (i.code, i.yaml_path, i.severity, i.verdict)
        for i in _all_issues(report)
        if i.rule_id == "spelling_clash"
    ]
    assert clashes == (
        [("field.spelling_clash", "model.physics.snow_use", "ERROR", "needs_input")]
        if both_spellings
        else []
    ), clashes


# E24 (gh#2993, gh#2874): on the full command with ``--stop-on-error`` the
# stop follows the ``experimental_features`` rule, with no separate start-up
# gate. Each case: (id, edit, mode, errors expected as (rule_id, code, YAML
# path), the rule's own findings among the warnings as (code, YAML path),
# the scheme its finding names, whether the run stops before writing
# anything, the rule's evaluation status).
_E24_CLI_CASES: tuple[tuple[Any, ...], ...] = (
    (
        "stebbs-on-snow-invalid",
        _physics_edit(stebbs_enabled=True, snow=999),
        "public",
        (
            ("experimental_features", "scheme.experimental", "model.physics"),
            ("invalid_field_value", "scheme.unknown_name", _SNOW),
        ),
        (),
        _STEBBS_MSG,
        True,
        "completed",
    ),
    # Rule example 1 in dev mode: the rule's finding is a warning and does
    # not stop the run; the invalid snow value is still an error (exit 1),
    # but an invalid value does not stop the run before the document
    # exists, so the outputs are written, as for ``stebbs-off-snow-invalid``.
    (
        "dev-stebbs-on-snow-invalid",
        _physics_edit(stebbs_enabled=True, snow=999),
        "dev",
        (("invalid_field_value", "scheme.unknown_name", _SNOW),),
        (("scheme.experimental", "model.physics"),),
        _STEBBS_MSG,
        False,
        "completed",
    ),
    (
        "snow-on-stebbs-invalid",
        _physics_edit(stebbs_enabled="maybe", snow="enabled"),
        "public",
        (
            ("experimental_features", "scheme.experimental", "model.physics"),
            ("invalid_field_value", "value.wrong_type", _STEBBS),
        ),
        (),
        _SNOW_MSG,
        True,
        "completed",
    ),
    # Rule example 3: ``null`` on ``stebbs.enabled`` is an invalid switch,
    # so it does not hide snow, which is validly on.
    (
        "snow-on-stebbs-null",
        _physics_edit(stebbs_enabled=None, snow="enabled"),
        "public",
        (
            ("experimental_features", "scheme.experimental", "model.physics"),
            ("invalid_field_value", "field.missing", _STEBBS),
        ),
        (),
        _SNOW_MSG,
        True,
        "completed",
    ),
    # A missing ``stebbs.enabled`` or ``stebbs`` block takes the default,
    # off and valid, so snow alone is reported and nothing else is.
    (
        "snow-on-stebbs-enabled-absent",
        _physics_edit(snow="enabled", _drop=("stebbs.enabled",)),
        "public",
        (("experimental_features", "scheme.experimental", "model.physics"),),
        (),
        _SNOW_MSG,
        True,
        "completed",
    ),
    (
        "snow-on-stebbs-block-absent",
        _physics_edit(snow="enabled", _drop=("stebbs",)),
        "public",
        (("experimental_features", "scheme.experimental", "model.physics"),),
        (),
        _SNOW_MSG,
        True,
        "completed",
    ),
    # Rule example 4: STEBBS on with snow valid and disabled.
    (
        "stebbs-on-alone",
        _physics_edit(stebbs_enabled=True),
        "public",
        (("experimental_features", "scheme.experimental", "model.physics"),),
        (),
        _STEBBS_MSG,
        True,
        "completed",
    ),
    # No valid switch is on, so the rule is blocked by the invalid one
    # (``_any_valid_switch_on``) and does not stop the run: the invalid
    # switch is reported and the outputs are written.
    (
        "stebbs-off-snow-invalid",
        _physics_edit(stebbs_enabled=False, snow=999),
        "public",
        (("invalid_field_value", "scheme.unknown_name", _SNOW),),
        (),
        None,
        False,
        "blocked",
    ),
)


@pytest.mark.parametrize("out_format", ["json", "table"])
@pytest.mark.parametrize(
    ("edit", "mode", "expected", "policy_warnings", "scheme", "stops", "status"),
    [case[1:] for case in _E24_CLI_CASES],
    ids=[case[0] for case in _E24_CLI_CASES],
)
def test_full_command_stop_on_error_follows_the_experimental_features_rule(
    tmp_path: Path,
    edit: Any,
    mode: str,
    expected: tuple,
    policy_warnings: tuple,
    scheme: str | None,
    stops: bool,
    status: str,
    out_format: str,
) -> None:
    """The full command stops on a restriction only as the rule decides it (E24)."""
    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.suews_cli import cli  # ruff: ignore[import-outside-top-level]

    cfg = _fresh_sample()
    edit(cfg)
    yaml_path = tmp_path / "config.yml"
    yaml_path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        cli,
        [
            "validate",
            "--forcing",
            "off",
            "--mode",
            mode,
            "--stop-on-error",
            "--format",
            out_format,
            str(yaml_path),
        ],
    )

    assert result.exit_code == 1, result.output
    written = sorted(
        p.name for p in tmp_path.iterdir() if p.name.startswith(("report_", "updated_"))
    )
    assert written == (
        [] if stops else ["report_config.json", "report_config.txt", "updated_config.yml"]
    ), written
    if out_format == "table":
        for _rule_id, code, path in expected:
            assert f"{code} {path}:" in result.output, result.output
        if policy_warnings:
            # The table lists errors only; the rule's warning is not one.
            assert "scheme.experimental" not in result.output, result.output
        assert ("Report:" in result.output) is not stops, result.output
        return
    envelope = json.loads(result.output)
    errors = [
        (err["rule_id"], err["issue_code"], err["yaml_path"])
        for err in envelope["errors"]
    ]
    assert errors == list(expected), envelope["errors"]
    rule_warnings = [
        warn
        for warn in envelope["warnings"]
        if warn["rule_id"] == "experimental_features"
    ]
    assert [
        (warn["issue_code"], warn["yaml_path"]) for warn in rule_warnings
    ] == list(policy_warnings), envelope["warnings"]
    # One finding, naming only the scheme that is validly on.
    rule_findings = [
        *(e for e in envelope["errors"] if e["rule_id"] == "experimental_features"),
        *rule_warnings,
    ]
    assert [f["message"].startswith(scheme) for f in rule_findings] == (
        [] if scheme is None else [True]
    ), rule_findings
    data = envelope["data"]
    if stops:
        assert data["report_file"] is None and data["updated_yaml"] is None, data
    else:
        assert data["report_file"] == str(tmp_path / "report_config.txt"), data
        assert data["updated_yaml"] == str(tmp_path / "updated_config.yml"), data
    record = {
        rec["rule_id"]: rec for rec in data["validation_report"]["rule_evaluations"]
    }["experimental_features"]
    assert record["status"] == status, record


def test_experimental_features_any_switch_table_matches_rule_body() -> None:
    """The applicability table's idea of "on" agrees with the rule body for each spelling."""
    from supy.data_model.validation import (  # ruff: ignore[import-outside-top-level]
        check_public_mode_restrictions,
    )
    from supy.data_model.validation.applicability import (  # ruff: ignore[import-outside-top-level]
        _ANY_SWITCH_ON_RULES,  # ruff: ignore[import-private-name]
        _source_view_value,  # ruff: ignore[import-private-name]
        inspect_switches,
    )

    for rule_id, on_tests in _ANY_SWITCH_ON_RULES.items():
        switch_paths = rules_core.STATIC_RULE_CATALOGUE[rule_id].switch_paths
        assert set(on_tests) <= set(switch_paths), (rule_id, set(on_tests))

    stebbs_spellings = (
        (True, True), ({"value": True}, True), ("true", True), (1, True),
        (False, False), ({"value": False}, False), ("false", False), (0, False),
    )
    for raw, on in stebbs_spellings:
        cfg = _fresh_sample()
        cfg["model"]["physics"]["stebbs"]["enabled"] = raw
        inspection = inspect_switches(cfg)
        table_on = _ANY_SWITCH_ON_RULES["experimental_features"][_STEBBS](
            _source_view_value(inspection.src_view, _STEBBS)
        )
        body_on = any("STEBBS" in m for m in check_public_mode_restrictions(cfg))
        assert table_on == body_on == on, (raw, table_on, body_on)

    snow_spellings = (
        ("snow", "enabled", True), ("snow", {"value": 1}, True), ("snow", 1, True),
        ("snow", True, True), ("snow_use", 1, True), ("snow", "disabled", False),
        ("snow", 0, False), ("snow_use", {"value": 0}, False),
    )
    for key, raw, on in snow_spellings:
        cfg = _fresh_sample()
        cfg["model"]["physics"].pop("snow", None)
        cfg["model"]["physics"][key] = raw
        inspection = inspect_switches(cfg)
        table_on = _ANY_SWITCH_ON_RULES["experimental_features"]["model.physics.snow_use"](
            _source_view_value(inspection.src_view, "model.physics.snow_use")
        )
        body_on = any("Snow" in m for m in check_public_mode_restrictions(cfg))
        assert table_on == body_on == on, (key, raw, table_on, body_on)


def test_experimental_features_any_switch_on_decision_direct() -> None:
    """``decide_rule_applicability`` decides "applies" from one valid switch that is on."""
    from supy.data_model.validation.applicability import (  # ruff: ignore[import-outside-top-level]
        decide_rule_applicability,
    )

    meta = rules_core.STATIC_RULE_CATALOGUE["experimental_features"]
    cfg = _fresh_sample()
    cfg["model"]["physics"]["snow"] = 999
    cfg["model"]["physics"]["stebbs"]["enabled"] = True
    invalid: dict[str, Any] = {}
    decision = decide_rule_applicability(meta, cfg, invalid_out=invalid)
    assert decision.value == "applies"
    assert decision.blocked_by == ()
    # The invalid switch is still handed on to be reported.
    assert "model.physics.snow" in invalid

    cfg["model"]["physics"]["stebbs"]["enabled"] = False
    decision = decide_rule_applicability(meta, cfg)
    assert decision.value == "unknown"
    assert decision.blocked_by == ("model.physics.snow",)


def test_invalid_snow_with_stebbs_on_dry_run_reports_both(
    tmp_path: Path,
) -> None:
    """gh#2993 reproducer: the dry run reports the STEBBS restriction beside the invalid snow value."""
    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.suews_cli import cli  # ruff: ignore[import-outside-top-level]

    cfg = _fresh_sample()
    cfg["model"]["physics"]["snow"] = 999
    cfg["model"]["physics"]["stebbs"]["enabled"] = True
    yaml_path = tmp_path / "mixed.yml"
    yaml_path.write_text(_dump_yaml(cfg, sort_keys=False), encoding="utf-8")

    result = CliRunner().invoke(
        cli,
        [
            "validate",
            "--dry-run",
            "--mode",
            "public",
            "--forcing",
            "off",
            "--format",
            "json",
            str(yaml_path),
        ],
    )
    assert result.exit_code == 1, result.output
    errors = json.loads(result.output).get("errors", [])
    rules = [err.get("rule_id") for err in errors]
    assert "experimental_features" in rules, errors
    assert "invalid_field_value" in rules, errors
    snow_errors = [e for e in errors if "model.physics.snow" in str(e.get("message"))]
    assert snow_errors, errors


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
    stebbs["capacitance"] = "default"
    stebbs["setpoint"] = "scheduled"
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
            if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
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
            if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
        ]
        assert len(invalid) == 1, (bad_val, invalid)
        assert invalid[0].yaml_path == "model.physics.stebbs.same_albedo_wall"
        records = _records_by_id(report)
        assert records["physics_params"]["status"] == "completed", bad_val
        for rid in ("same_albedo", "wwr_wall_window_cleanup"):
            assert records[rid]["status"] == "blocked", (bad_val, rid, records[rid])
            assert records[rid]["reason"] == "invalid_input", (bad_val, rid, records[rid])
            assert records[rid]["blocked_by"] == [
                "model.physics.stebbs.same_albedo_wall"
            ], (bad_val, rid, records[rid])


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("leaf", ["capacitance", "setpoint", "same_albedo_wall", "same_albedo_roof", "same_emissivity_wall", "same_emissivity_roof"])
@pytest.mark.parametrize("raw,invalid", [
    (True, True), ({"value": True}, True), ([], True), (float("nan"), True),
    ({"value": "NaN"}, True), ({"value": 1, "extra": 2}, True),
    ({"value": 1, "ref": 5}, True), (None, False), (1, True),
    ("constant", False), (3.25, False),
])
def test_r8_disabled_selector_publication(mode, leaf, raw, invalid):
    # Only selector publication is under test. Keep every mode
    # combination without repeatedly constructing unrelated site profiles.
    cfg = {"model": {"physics": {"stebbs": {"enabled": False, leaf: raw}}}}
    physics = cfg["model"]["physics"]
    physics.update(storage_heat="observed", ohm_inc_qf=None, ehc_surface_coupling=None)
    report = validate_config(cfg, mode=mode)
    errors = [
        i.yaml_path
        for i in _all_issues(report)
        if i.rule_id == "invalid_field_value" and i.category == "VALIDATOR"
    ]
    inner = raw.get("value") if isinstance(raw, dict) else raw
    if leaf.startswith("same_") and inner is True:
        invalid = False  # the option's own on state, not a code
    assert errors == ([f"model.physics.stebbs.{leaf}"] if invalid else [])
