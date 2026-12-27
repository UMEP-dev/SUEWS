"""A mistake that several checks notice is listed once, and two mistakes stay two.

Validation asks its checks in stages, and most mistakes are noticed by more than one of
them: by a rule, by the data model, by the contract with the engine.
``merge_phase_findings`` joins what they say. The rule table
(``test_validator_rule_catalogue.py``) checks that no two rules list an error at the same
place, and names the five cases in which they still do. It cannot show which finding
stays, nor what it keeps of the others, so this file joins made-up findings.
"""

from __future__ import annotations

from typing import Any

from edited_sample import sample_with
import pytest

from supy import SUEWSSimulation
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import readiness, validate_config
from supy.data_model.validation.catalogue.rules_core import RuleEvaluationRecord
from supy.data_model.validation.pipeline.report_schema import (
    Issue,
    PhaseReport,
    ValidationReport,
    merge_phase_findings,
    populate_blocked_rules,
    rewrite_written_paths,
)
from supy.data_model.validation.problem_codes import (
    LAYER_LENGTH,
    LAYER_LIMIT,
    RULE_FAILED,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

E, W = "ERROR", "WARNING"
FIELD = "sites[0].properties.snow"
NO_FIELD = {"yaml_path": None}
MISSING, MODEL = "schema_completeness", "pydantic_model"
LAYERS, CLASH = "vertical_layer_dimensions", "spelling_clash"


def _finding(
    rule: str, severity: str, text: str, more: dict[str, Any] | None = None
) -> Issue:
    """Return a finding; unless *more* says otherwise, all name the same problem."""
    details = {"code": "value.not_finite", "yaml_path": FIELD, **(more or {})}
    return Issue("C", severity, message=text, rule_id=rule, **details)


def _stages(said: list[list[tuple]]) -> list[PhaseReport]:
    return [
        PhaseReport(name, [_finding(*finding) for finding in findings])
        for name, findings in zip("ABC", said, strict=False)
    ]


# What the checks say, stage by stage, and what is left of it: the rule, the severity,
# the text and the other rules that said the same.
JOINS = {
    "of two rules the first one stays": (
        [[("a", E, "x"), ("b", E, "y")]],
        [[("a", E, "x", ("b",))]],
    ),
    "a weaker finding changes nothing": (
        [[("a", E, "x")], [("b", W, "y")]],
        [[("a", E, "x", ("b",))], []],
    ),
    "a stricter finding takes the place": (
        [[("a", W, "x")], [("b", E, "y")], [("c", E, "z")]],
        [[], [("b", E, "y", ("a", "c"))], []],
    ),
    "of one rule the first finding stays and gets stricter": (
        [[("a", W, "x")], [("a", E, "y")]],
        [[("a", E, "x", ())], []],
    ),
    "the check for missing fields makes way for a rule": (
        [[(MISSING, E, "x")], [("a", E, "y")]],
        [[], [("a", E, "y", (MISSING,))]],
    ),
    "the check for missing fields stays before the data model": (
        [[(MISSING, E, "x")], [(MODEL, E, "y")]],
        [[(MISSING, E, "x", (MODEL,))], []],
    ),
    "the check for missing fields stays before a weaker finding": (
        [[(MISSING, E, "x")], [("a", W, "y")]],
        [[(MISSING, E, "x", ("a",))], []],
    ),
    "two findings of one rule stay two": (
        [[("b", E, "x"), ("a", W, "y"), ("a", W, "z")]],
        [[("a", E, "y", ("b",)), ("a", E, "z", ("b",))]],
    ),
    "two findings of one rule stay two if they come first": (
        [[("a", W, "y"), ("a", W, "z"), ("b", E, "x")]],
        [[("a", E, "y", ("b",)), ("a", E, "z", ("b",))]],
    ),
    "two findings of one rule stay two if they come later and are stricter": (
        [[("b", W, "x")], [("a", E, "y"), ("a", E, "z")]],
        [[], [("a", E, "y", ("b",)), ("a", E, "z", ("b",))]],
    ),
    "two findings after the check for missing fields stay two": (
        [[(MISSING, E, "x")], [("a", E, "y"), ("a", E, "z")]],
        [[], [("a", E, "y", (MISSING,)), ("a", E, "z", (MISSING,))]],
    ),
    "of two rules with two findings each the first pair stays": (
        [[("a", E, "x"), ("a", E, "y"), ("b", E, "x"), ("b", E, "y")]],
        [[("a", E, "x", ("b",)), ("a", E, "y", ("b",))]],
    ),
    "two findings of the data model make way for a rule": (
        [[("a", W, "x"), (MODEL, E, "y"), (MODEL, E, "z")]],
        [[("a", E, "x", (MODEL,))]],
    ),
    "the same text of one rule is one finding": (
        [[("a", W, "x"), ("a", E, "x")]],
        [[("a", E, "x", ())]],
    ),
    "another problem of the field stays": (
        [[("a", E, "x"), ("b", E, "y", {"code": "value.out_of_range"})]],
        [[("a", E, "x", ()), ("b", E, "y", ())]],
    ),
    "the same problem of another field stays": (
        [[("a", E, "x"), ("b", E, "y", {"yaml_path": "sites[1].properties.snow"})]],
        [[("a", E, "x", ()), ("b", E, "y", ())]],
    ),
    "the place may be written in two ways": (
        [
            [("a", E, "x", {"yaml_path": "model.control.items[2].name"})],
            [("b", E, "y", {"yaml_path": "model.control.items.2.name"})],
        ],
        [[("a", E, "x", ("b",))], []],
    ),
    "without a field only the same text is one finding": (
        [
            [("a", E, "x", NO_FIELD), ("a", E, "y", NO_FIELD), ("a", E, "x", NO_FIELD)],
            [("a", E, "x", NO_FIELD), ("b", E, "x", NO_FIELD)],
        ],
        [
            [("a", E, "x", ()), ("a", E, "y", ())],
            [("a", E, "x", ()), ("b", E, "x", ())],
        ],
    ),
    "without a field another site or place is another finding": (
        [
            [
                ("a", E, "x", NO_FIELD | {"site_index": 0}),
                ("a", E, "x", NO_FIELD | {"site_index": 1}),
                ("a", E, "x", NO_FIELD | {"site_gridid": [1, 2]}),
                ("a", E, "x", NO_FIELD | {"site_gridid": [1, 3]}),
                ("a", E, "x", {"yaml_path": "start,end"}),
                ("a", E, "x", {"yaml_path": "start,stop"}),
            ]
        ],
        [[("a", E, "x", ())] * 6],
    ),
    "of the second look at the layers only their number is joined": (
        [
            [(LAYERS, E, "x")],
            [
                (LAYERS, E, "y", {"_layer_check": LAYER_LENGTH}),
                (LAYERS, E, "z", {"_layer_check": LAYER_LIMIT}),
                ("b", E, "w"),
            ],
        ],
        [[(LAYERS, E, "x", ("b",))], [(LAYERS, E, "z", ())]],
    ),
    "the second look at the layers without another rule for the field": (
        [[(LAYERS, E, "x")], [(LAYERS, E, "y", {"_layer_check": LAYER_LENGTH})]],
        [[(LAYERS, E, "x", ())], []],
    ),
}


@pytest.mark.parametrize(("said", "left"), JOINS.values(), ids=JOINS)
def test_findings_about_the_same_problem_are_joined(said: list, left: list) -> None:
    """The strictest finding stays and names the other rules."""
    stages = _stages(said)
    for _ in range(2):  # Joining a second time changes nothing.
        merge_phase_findings(stages)
        assert [
            [(i.rule_id, i.severity, i.message, i.also_reported_by) for i in s.issues]
            for s in stages
        ] == left


SWITCH = "model.physics.snow"
SUGGESTS = {
    "suggested_value": 0.0,
    "source": "climate",
    "changes": ({"path": SWITCH, "value": 0.0},),
}
SUGGESTS_MORE = {
    "suggested_value": 1.0,
    "source": "default",
    "changes": ({"path": SWITCH, "value": 1.0},),
}


@pytest.mark.parametrize(
    ("first", "second", "kept"),
    [
        ({}, SUGGESTS, SUGGESTS),
        (SUGGESTS_MORE, SUGGESTS, SUGGESTS_MORE),
        # A change that can be made is worth more than a value that is only named.
        ({"suggested_value": 1.0}, SUGGESTS, SUGGESTS),
        ({}, {"suggested_value": 0.0}, {"suggested_value": 0.0}),
        ({"suggested_value": 1.0}, {"suggested_value": 0.0}, {"suggested_value": 1.0}),
        ({}, {"site_index": 0, "site_gridid": 7}, {"site_index": 0, "site_gridid": 7}),
        (
            {"site_index": 1, "site_gridid": 8},
            {"site_index": 0, "site_gridid": 7},
            {"site_index": 1, "site_gridid": 8},
        ),
        ({}, {"verdict": "notice"}, {"verdict": None}),
        ({}, {"verdict": "incomplete"}, {"verdict": "incomplete"}),
        (
            {"verdict": "notice"},
            {"severity": E},
            {"severity": E, "verdict": "needs_input"},
        ),
        (
            {"verdict": "incomplete"},
            {"verdict": "needs_input"},
            {"verdict": "incomplete"},
        ),
        ({}, {"_envelope_error": "B"}, {"_envelope_error": "B"}),
        ({"_envelope_error": "A"}, {"_envelope_error": "B"}, {"_envelope_error": "A"}),
        (
            {"_envelope_error": "A"},
            {"_envelope_error": "B", "severity": E},
            {"_envelope_error": "B"},
        ),
        (
            {"_covered_switches": ("ohm", "snow")},
            {"_covered_switches": ("snow", "stebbs")},
            {"_covered_switches": ("ohm", "snow", "stebbs")},
        ),
        (
            {},
            {"_drift_hint": "The file is old."},
            {"_drift_hint": "The file is old.", "message": "x\nThe file is old."},
        ),
        ({"_drift_hint": "A"}, {"_drift_hint": "B"}, {"message": "x\nA"}),
        ({"_drift_hint": "x"}, {}, {"message": "x"}),
    ],
)
def test_a_joined_finding_keeps_what_both_know(
    first: dict[str, Any], second: dict[str, Any], kept: dict[str, Any]
) -> None:
    """The one that stays takes over what it lacks, and what is stricter."""
    said = [{"yaml_path": SWITCH, "severity": W, **known} for known in (first, second)]
    stages = _stages([[("a", known.pop("severity"), "x", known)] for known in said])
    merge_phase_findings(stages)
    (finding,) = stages[0].issues
    assert {name: getattr(finding, name) for name in kept} == kept


def _record(rule: str, count: int, *, blocks: bool = False, **more: Any) -> dict:
    """Return what a rule's record says of its findings."""
    return {
        "rule_id": rule,
        "status": "completed",
        "issue_count": count,
        "blocks": blocks,
        "verdict": "needs_input" if blocks else "notice",
        **more,
    }


def test_the_records_of_the_rules_follow_the_findings() -> None:
    """A rule counts what is listed under its name and blocks if one of that does."""
    # Only the last of three stages holds the record of the data model.
    first, _, last = _stages([
        [("a", W, "x"), ("a", W, "y")],
        [],
        [
            ("b", E, "z"),
            ("b", E, "w"),
            ("unrecorded", E, "z"),
            ("unrecorded", E, "w"),
            (MODEL, E, "z"),
            (MODEL, W, "z", NO_FIELD),
        ],
    ])
    first.extra["rule_evaluations"] = [_record("a", 2), _record("other", 1)]
    last.extra["rule_evaluations"] = [
        _record("b", 2, blocks=True),
        _record("other", 5),
        _record(MODEL, 4, blocks=True),
    ]
    merge_phase_findings([first, last])
    assert first.rule_evaluations == [_record("a", 2, blocks=True), _record("other", 1)]
    assert last.rule_evaluations == [
        _record("b", 0, blocks=True),
        _record("other", 5),
        # The data model's record also counts the findings of rules without a record.
        _record(MODEL, 1, blocks=True),
    ]
    assert last.blocking_findings == []


@pytest.mark.parametrize(
    ("edits", "expected"),
    [
        ({"land_cover.bldgs.bldgh": ...}, {"surface_inputs_present": 1}),
        ({"land_cover.bldgs.bldgh": None}, {"surface_inputs_present": 1}),
        (
            {
                "land_cover.bldgs.bldgh": ...,
                "land_cover.paved.soil_depth": None,
                "conductance": ...,
            },
            {"surface_inputs_present": 2, "conductance_parameters_present": 1},
        ),
        (
            {
                "land_cover.bldgs.bldgh": ...,
                "land_cover.paved.ohm_coef.summer_dry.a1": ...,
            },
            {"surface_inputs_present": 1, "ohm_coefficients_present": 1},
        ),
        ({"irrigation.daywat.monday": None}, {"active_scheme_nulls": 1}),
    ],
)
def test_the_rule_counts_its_findings_even_when_the_model_reports_them(
    edits: dict[str, Any], expected: dict[str, int]
) -> None:
    """A rule can see a null in the file and a missing value only on the model."""
    data = sample_with({
        f"sites[0].properties.{key}": value for key, value in edits.items()
    })
    report = validate_config(
        data, mode="public", forcing="off", science_fixes="suggest"
    )
    assert report.verdict == "cannot_run"
    assert sorted(i.rule_id for i in report.errors) == sorted(
        rule for rule, count in expected.items() for _ in range(count)
    )
    records = {rec["rule_id"]: rec for rec in report.rule_evaluations}
    for rule, count in {**expected, MODEL: 0}.items():
        record = records[rule]
        assert record["status"] == "completed"
        assert record["issue_count"] == count
        assert record["blocks"] and record["verdict"] == "needs_input"
    assert report.blocking_findings == []
    assert report.to_dict()["rule_evaluations"] == report.rule_evaluations


def test_the_model_counts_its_own_and_an_error_without_a_record() -> None:
    data = sample_with({
        "model.physics.kdown_split_method": "unspecified",
        "sites[0].name": 5,
    })
    report = validate_config(
        data, mode="public", forcing="off", science_fixes="suggest"
    )
    records = {rec["rule_id"]: rec for rec in report.rule_evaluations}
    assert sorted(i.rule_id for i in report.errors) == ["invalid_field_value", MODEL]
    assert "invalid_field_value" not in records
    assert records[MODEL]["issue_count"] == 2


def test_a_model_error_cannot_make_a_skipped_check_run() -> None:
    path = (
        "sites[0].properties.building_archetype."
        "profile_setpoint_temperature_heating_air"
    )
    report = validate_config(
        sample_with({f"{path}.working_day": ...}),
        mode="public",
        forcing="off",
        science_fixes="suggest",
    )
    records = {rec["rule_id"]: rec for rec in report.rule_evaluations}
    rule = "stebbs_ten_minute_profiles_complete"
    assert [i.yaml_path for i in report.errors] == [f"{path}.working_day"]
    assert records[rule]["status"] == "not_applicable"
    assert records[rule]["issue_count"] == 0 and not records[rule]["blocks"]
    assert records[MODEL]["issue_count"] == 1 and records[MODEL]["blocks"]


@pytest.mark.parametrize("status", ["blocked", "incomplete"])
def test_counting_an_error_preserves_the_reason_a_check_stopped(status: str) -> None:
    """A model finding can belong to a rule that did not finish every check."""
    first, _, last = _stages([[], [], [("a", E, "y", NO_FIELD)]])
    if status == "blocked":
        record = _record(
            "a", 0, status=status, reason="invalid_input", blocked_by=[FIELD]
        )
    else:
        record = _record(
            "a", 0, status=status, error="check failed", verdict="incomplete", blocks=True
        )
    first.extra["rule_evaluations"] = [record]
    last.extra["rule_evaluations"] = [_record(MODEL, 1, blocks=True)]
    report = ValidationReport([first, last])

    expected = "incomplete" if status == "incomplete" else "needs_input"
    assert report.rule_evaluations == [
        {**record, "issue_count": 1, "blocks": True, "verdict": expected},
        _record(MODEL, 0, blocks=True),
    ]
    assert first.rule_evaluations == [record]


def test_a_model_error_does_not_turn_the_rules_earlier_warning_into_an_error() -> None:
    first, _, last = _stages([[("a", W, "x")], [], [("a", E, "y", NO_FIELD)]])
    first.extra["rule_evaluations"] = [_record("a", 1)]
    last.extra["rule_evaluations"] = [_record(MODEL, 1, blocks=True)]
    report = ValidationReport([first, last])

    assert report.rule_evaluations == [
        _record("a", 2, blocks=True),
        _record(MODEL, 0, blocks=True),
    ]
    assert first.rule_evaluations == [_record("a", 1)]
    assert report.partition_findings() == (last.issues, first.issues)
    assert report.blocking_findings == []


def test_the_finding_about_a_wrong_value_names_the_rules_that_wait() -> None:
    """So does one that took its place; another error of the field does not."""
    took_over = {"also_reported_by": ("invalid_field_value",)}
    stage = PhaseReport("A", [_finding("a", E, "x", took_over), _finding("b", E, "y")])
    stage.extra["rule_evaluations"] = [
        {"rule_id": "waits", "status": "blocked", "blocked_by": [FIELD]}
    ]
    populate_blocked_rules([stage])
    assert [i.blocked_rules for i in stage.issues] == [("waits",), ()]


BLOCKS, OF_B = {"blocks": True}, {"also_reported_by": ("a",)}


@pytest.mark.parametrize(
    ("said", "record", "errors", "warnings"),
    [
        ([("a", W, "x"), ("b", E, "y")], {}, ["y"], ["x"]),
        # A finding can say itself that it blocks,
        ([("b", W, "x", {"verdict": "needs_input"})], {}, ["x"], []),
        ([("b", W, "x", {"verdict": "incomplete"})], {}, ["x"], []),
        ([("b", W, "x", {"code": RULE_FAILED})], {}, ["x"], []),
        # or the record of its rule does,
        ([("a", W, "x"), ("b", W, "y")], BLOCKS, ["x"], ["y"]),
        ([("a", W, "x")], {"verdict": "needs_input"}, ["x"], []),
        ([("a", W, "x")], {"status": "incomplete"}, ["x"], []),
        ([("a", W, "x")], BLOCKS | {"status": "skipped"}, [], ["x"]),
        # unless an error stands for the rule already.
        ([("a", W, "x"), ("a", E, "y")], BLOCKS, ["y"], ["x"]),
        ([("a", W, "x"), ("b", E, "y", OF_B)], BLOCKS, ["y"], ["x"]),
        # A notice blocks only if the rule has no warning.
        ([("a", "INFO", "x"), ("a", W, "y")], BLOCKS, ["y"], []),
        ([("a", "INFO", "x"), ("a", "PASS", "y")], BLOCKS, ["x"], []),
    ],
)
def test_what_blocks_counts_as_an_error(
    said: list, record: dict[str, Any], errors: list[str], warnings: list[str]
) -> None:
    (stage,) = _stages([said])
    stage.extra["rule_evaluations"] = [_record("a", 1) | record]
    assert [[i.message for i in part] for part in stage.partition_findings()] == [
        errors,
        warnings,
    ]


def test_what_a_simulation_finds_is_joined_to_the_validation() -> None:
    """Its findings, and the records of its checks, come on top of the earlier ones."""
    other = {"code": "value.out_of_range"}
    stages = _stages([[("a", W, "x"), ("a", E, "x", other)]])
    stages[0].extra["rule_evaluations"] = [
        _record("a", 2, blocks=True),
        {"rule_id": "run_period", "status": "skipped"},
    ]
    for found in (
        [
            _finding("run_period", E, "is known already", other),
            _finding("run_period", W, "stays a warning", NO_FIELD),
        ],
        [_finding("backend", E, "takes the place of the warning")],
        [_finding("restart", E, "is known as well", other)],
    ):
        record = RuleEvaluationRecord(
            rule_id=found[0].rule_id,
            status="completed",
            verdict="needs_input",
            blocks=True,
            issue_count=len(found),
        )
        stages = readiness._merge_runtime_phase_records(stages, found, [record])

    assert [
        [(i.rule_id, i.message, i.also_reported_by) for i in stage.issues]
        for stage in stages
    ] == [
        [("a", "x", ("restart", "run_period"))],
        [
            ("run_period", "stays a warning", ()),
            ("backend", "takes the place of the warning", ("a",)),
        ],
    ]
    assert [stage.rule_evaluations for stage in stages] == [
        [_record("a", 1, blocks=True)],
        [
            RuleEvaluationRecord(**record).to_dict()
            for record in (
                _record("run_period", 1, blocks=True),
                _record("backend", 1, blocks=True),
                _record("restart", 0, blocks=True),
            )
        ],
    ]
    # Its error is listed elsewhere, so its warning does not have to stand for it.
    assert stages[1].blocking_findings == []


def test_mistakes_side_by_side_stay_apart() -> None:
    """Four mistakes in one profile are four findings, each at its own place."""
    profile = "sites[0].properties.building_archetype.profile_setpoint_temperature_heating_air"
    steps: dict[str, Any] = {str(step): 20.0 for step in range(1, 144)}  # Not 144.
    config = sample_with({
        "model.physics.stebbs": {"enabled": True, "setpoint": "scheduled"},
        profile: {"working_day": steps | {"1": "NaN", "2": "hot"}, "holiday": 123},
    })
    report = validate_config(config, mode="public")
    assert sorted(
        (i.yaml_path.removeprefix(profile), i.severity, i.code)
        for i in report.issues
        if profile in (i.yaml_path or "")
    ) == [
        (".holiday", E, "value.wrong_type"),
        (".working_day", E, "profile.incomplete"),
        (".working_day.1", E, "profile.incomplete"),
        (".working_day.2", E, "profile.incomplete"),
    ]


def test_a_simulation_lists_a_mistake_once() -> None:
    """The checks before a run find the mistakes of a live configuration too."""
    paved = "sites[0].properties.land_cover.paved"
    config = SUEWSConfig.from_dict(sample_with({f"{paved}.storage_drain_params": ...}))
    simulation = SUEWSSimulation(config)
    block = simulation.config.sites[0].properties.land_cover.paved
    block.ohm_threshold_summer_winter = None
    report = simulation.check_readiness()
    assert sorted((i.yaml_path, i.rule_id) for i in report.errors) == [
        (f"{paved}.ohm_threshold_summer_winter", "active_scheme_nulls"),
        (f"{paved}.storage_drain_params", "drainage_blocks_present"),
    ]


def test_what_loading_finds_carries_the_name_of_the_rule() -> None:
    """Loading checks some values of a rule itself; another name would be one more rule."""
    site = "sites[0].properties"
    wrong = {
        f"{site}.n_buildings": -1,
        f"{site}.snow.snow_profile_24hr.working_day.1": float("nan"),
    }
    report = validate_config(sample_with(wrong))
    irrigated = {f"{site}.irrigation.daywat.monday": 1.0}
    simulation = SUEWSSimulation(SUEWSConfig.from_dict(sample_with(irrigated)))
    simulation.config.sites[0].properties.irrigation.faut.value = 1.5
    errors = [*report.errors, *simulation.check_readiness().errors]
    assert sorted((i.rule_id, i.also_reported_by) for i in errors) == [
        ("hourly_profile_complete", ()),
        # The field itself does not take the value either.
        ("irrigation_engine_inputs_present", (MODEL,)),
        ("site_scheme_scalars_present", ()),
    ]


# How the user wrote some fields of the configuration.
WRITTEN = {
    "model.physics.netradiationmethod": "model.physics.net_radiation",
    "sites[1].properties": "sites[1].place",
    "sites[1].properties.lat": "sites[1].place.latitude",
}


@pytest.mark.parametrize(
    ("path", "shown"),
    [
        ("model.physics.netradiationmethod", "model.physics.net_radiation"),
        ("model.physics.netradiationmethod.value", "model.physics.net_radiation.value"),
        ("model.physics.netradiationmethods", "model.physics.netradiationmethods"),
        ("sites[1].properties.lat.value", "sites[1].place.latitude.value"),
        ("sites[1].properties.alt", "sites[1].place.alt"),
        ("sites[0].properties.lat", "sites[0].properties.lat"),
    ],
)
def test_a_finding_names_the_field_as_the_user_wrote_it(path: str, shown: str) -> None:
    """So does the record of a rule that waits for the field."""
    stage = PhaseReport(
        "C", [_finding(rule, E, "x", {"yaml_path": path}) for rule in ("a", CLASH)]
    )
    stage.extra["rule_evaluations"] = [{"rule_id": "b", "blocked_by": [path]}]
    rewrite_written_paths([stage], WRITTEN)
    assert [i.yaml_path for i in stage.issues] == [shown, path]
    assert stage.rule_evaluations == [{"rule_id": "b", "blocked_by": [shown]}]
