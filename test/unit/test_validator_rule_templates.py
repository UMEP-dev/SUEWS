"""Rule templates: what each form accepts, and what a definition derives (gh#3060).

The converted rules keep the tests they had. These tests cover the templates
themselves, on small definitions made up for the purpose, and check that the
catalogue takes a converted rule's fields, codes and text from its definition.
"""

from __future__ import annotations

import math

import pytest

from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.catalogue.rules_core import (
    Reading,
    ValidationContext,
)
from supy.data_model.validation.rules.definitions import (
    INTERNAL_SHADING,
    LAND_COVER_SUM,
    ROUGHNESS_LENGTH_ORDER,
    TRAFFIC_RATE_BASIS,
    VEGETATION_LAI_MAX_POSITIVE,
)
from supy.data_model.validation.rules.templates import (
    Above,
    AddsUpTo,
    Among,
    Definition,
    Finding,
    InOrder,
    OneOf,
    Present,
    Within,
    judge,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

CONVERTED = (
    VEGETATION_LAI_MAX_POSITIVE,
    ROUGHNESS_LENGTH_ORDER,
    LAND_COVER_SUM,
    TRAFFIC_RATE_BASIS,
    INTERNAL_SHADING,
)


def _rule(*clauses, **options) -> Definition:
    names = {name for clause in clauses for name in clause.fields}
    options.setdefault("fields", {name: f"stebbs.{name}" for name in sorted(names)})
    return Definition(rule_id="probe", category="SITE", clauses=clauses, **options)


def _codes(rule: Definition, values, **options) -> list[str]:
    return [finding.code for finding in judge(rule, values, **options)]


@pytest.mark.parametrize(
    "value,code",
    [
        (None, None),
        (0.0, None),
        (1, None),
        (-0.1, "value.out_of_range"),
        (1.1, "value.out_of_range"),
        (math.nan, "value.not_finite"),
        (True, "value.wrong_type"),
        ("0.5", "value.wrong_type"),
    ],
)
def test_within_leaves_null_and_refuses_what_is_not_a_number_inside(value, code):
    rule = _rule(
        Within(field="x", at_least=0.0, at_most=1.0, finding=Finding(message="{got}"))
    )
    assert _codes(rule, {"x": value}) == ([] if code is None else [code])


def test_within_open_limit_refuses_the_limit_itself():
    rule = _rule(Within(field="x", above=0.0, finding=Finding(message="{got}")))
    assert [_codes(rule, {"x": x}) for x in (0.0, 1e-9)] == [["value.out_of_range"], []]


@pytest.mark.parametrize(
    "low,high,refused",
    [(1, 2, False), (2, 2, True), (3, 2, True), (None, 2, False), (3, "2", False)],
)
def test_in_order_compares_only_two_finite_numbers(low, high, refused):
    rule = _rule(
        InOrder(
            field="x",
            below="y",
            finding=Finding(code="value.wrong_order", message="{x} {y}"),
        )
    )
    assert bool(judge(rule, {"x": low, "y": high})) is refused


def test_one_of_refuses_everything_but_null_and_the_allowed_numbers():
    rule = _rule(
        OneOf(
            field="x",
            allowed={1: "one", 2: "two"},
            finding=Finding(code="value.not_allowed", message="{value}"),
        )
    )
    accepted = [judge(rule, {"x": value}) for value in (None, 1, 2.0)]
    assert accepted == [[], [], []]
    refused = (0, 1.5, math.nan, 10**400, "1", True, [])
    assert all(judge(rule, {"x": value}) for value in refused)


def test_present_counts_a_default_as_absent_only_when_told_what_was_supplied():
    rule = _rule(Present(field="x", finding=Finding(message="{field}")))
    assert judge(rule, {"x": 1}) == []
    assert judge(rule, {"x": 1}, supplied={"x"}) == []
    assert [f.message for f in judge(rule, {"x": 1}, supplied=())] == ["x"]
    assert [f.message for f in judge(rule, {})] == ["x"]


@pytest.mark.parametrize(
    "condition,holds,fails",
    [
        (Above("mode", 0.0), (1, 0.1), (0, -1, None, math.nan, "1", True)),
        (Among("mode", (1, 2)), (1, 2.0), (0, 3, None, "1", True, [])),
    ],
)
def test_a_condition_that_is_not_met_switches_the_template_off(condition, holds, fails):
    rule = _rule(Present(field="x", when=condition, finding=Finding(message="m")))
    assert all(judge(rule, {"mode": mode}) for mode in holds)
    assert not any(judge(rule, {"mode": mode}) for mode in fails)


def test_adds_up_to_bands_and_first_unusable_part():
    def say(code=""):
        return Finding(code=code, message="{part}")

    clause = AddsUpTo(
        field="f",
        part="part",
        parts=("a", "b"),
        total=1.0,
        exact_within=1e-6,
        near_within=1e-4,
        not_a_number=say(),
        outside=say(),
        all_zero=Finding(code="land_cover.all_fractions_zero", message="zero"),
        near=say("land_cover.fraction_drift"),
        off=say("land_cover.fraction_sum"),
    )
    rule = _rule(clause, fields={"f": "{part}.f"}, each={"part": ("a", "b")})

    def report(a, b):
        return [(f.code, f.path) for f in judge(rule, {"a": a, "b": b})]

    assert report(0.4, 0.6) == []
    assert report(0.4, 0.6 + 1e-7) == []
    assert report(0.4, 0.6 + 5e-5) == [("land_cover.fraction_drift", "b.f")]
    assert report(0.4, 0.5) == [("land_cover.fraction_sum", "b.f")]
    assert report(0.0, 0.0) == [("land_cover.all_fractions_zero", "")]
    assert report(1.5, "x") == [("value.out_of_range", "a.f")]
    assert report("x", 1.5) == [("value.wrong_type", "a.f")]


def test_a_definition_must_name_the_fields_its_templates_read():
    clause = Within(field="x", above=0.0, finding=Finding(message="m"))
    for fields in ({}, {"x": "x", "unused": "unused"}):
        with pytest.raises(ValueError, match="name different fields"):
            _rule(clause, fields=fields)


def test_statement_says_what_the_templates_require():
    needs = Among("mode", (1, 2))
    rule = _rule(
        Present(field="x", when=needs, finding=Finding(message="m")),
        Within(
            field="x",
            at_least=0.0,
            unit="W m-2",
            when=needs,
            finding=Finding(message="m"),
        ),
        fields={"mode": "stebbs.mode", "x": "stebbs.x"},
        remark="Null is left alone.",
    )
    assert rule.statement() == (
        "When ``mode`` is 1 or 2, ``x`` must be set, finite and at least 0 W m-2. "
        "Null is left alone."
    )


@pytest.mark.parametrize("definition", CONVERTED, ids=lambda rule: rule.rule_id)
def test_the_catalogue_takes_fields_codes_and_text_from_the_definition(definition):
    entry = RulesRegistry.catalogue()[definition.rule_id]
    assert entry.reads == definition.reads()
    assert entry.codes == definition.codes()
    assert entry.description == definition.statement()
    assert entry.when_description == definition.when_description


def test_reads_name_each_field_once_for_each_surface():
    land = "sites.*.properties.land_cover"
    assert VEGETATION_LAI_MAX_POSITIVE.reads() == (
        "sites.*.name",
        "sites.*.gridiv",
        *(
            f"{land}.{surface}.{field}"
            for surface in ("evetr", "dectr", "grass")
            for field in ("sfr", "lai.lai_max")
        ),
    )


@pytest.mark.parametrize(
    ("excess", "codes"),
    [
        (9e-7, []),
        (2e-6, ["land_cover.fraction_drift"]),
        (9.9e-5, ["land_cover.fraction_drift"]),
        (1.1e-4, ["land_cover.fraction_sum"]),
    ],
)
def test_the_land_cover_sum_passes_warns_and_fails_at_its_two_limits(excess, codes):
    fractions = {"paved": 0.4, "bldgs": 0.3, "grass": 0.3 + excess}
    assert _codes(LAND_COVER_SUM, fractions) == codes


def test_the_lai_max_finding_is_worded_from_the_definition():
    (finding,) = judge(
        VEGETATION_LAI_MAX_POSITIVE,
        {"sfr": 0.25, "lai_max": -1.0},
        site="sites[0] 'A'",
        surface="grass",
    )
    assert finding == Finding(
        code="value.out_of_range",
        path="grass.lai.lai_max",
        message=(
            "sites[0] 'A', properties.land_cover.grass.lai.lai_max must be positive "
            "(> 0) when grass.sfr=0.25 > 0 (got -1); supply a positive lai_max (in "
            "m2 m-2) or set grass.sfr to 0 if this vegetation type is absent"
        ),
        note=(
            "Maximum LAI must be positive (> 0) on active grass surface "
            "(sfr=0.25, got lai_max=-1)"
        ),
        fix=(
            "Supply a positive lai_max (in m2 m-2), or set grass.sfr to 0 if this "
            "vegetation type is absent"
        ),
    )


def test_a_reader_must_bind_exactly_the_names_of_the_definition(monkeypatch):
    # A misspelt name would otherwise read as null and switch the rule off.
    monkeypatch.setattr(RulesRegistry, "add_rule", lambda *_, **__: lambda rule: rule)

    @RulesRegistry.add_definition(ROUGHNESS_LENGTH_ORDER)
    def read(_context):
        yield Reading(site_index=0, site_gridid=1, values={"z0m_in": 2.0, "zdm": 1.0})

    with pytest.raises(ValueError, match="zdm_in"):
        read(None)


def test_a_shading_input_under_its_old_name_is_still_reported_as_missing():
    context = ValidationContext({
        "model": {"physics": {"stebbs": {"enabled": True}}},
        "sites": [
            {
                "properties": {
                    "stebbs": {"internal_shading": 1, "ReductionFactorShading": 3}
                }
            }
        ],
    })
    results = RulesRegistry().rules["internal_shading"](context)
    assert [(result.code, result.path) for result in results] == [
        ("field.needed_by_scheme", "stebbs.reduction_factor_shading"),
        ("value.out_of_range", "stebbs.reduction_factor_shading"),
    ]
