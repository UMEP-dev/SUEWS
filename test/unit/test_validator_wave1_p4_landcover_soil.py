"""Land-cover and soil-observation catalogue rules and their model adapters (#2622).

Each rule reads the pre-load document view and shares a pure kernel with the
matching ``SUEWSConfig`` method. These tests pin three things:

1. the kernels' behaviour on plain values;
2. that a YAML the rule reports is refused by ``SUEWSConfig`` with the same
   text, so the report's duplicate-finding filter can match the two; and
3. that each rule reports, applies quietly, and (when guarded) skips through
   the public ``supy.validate_config`` entry point.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from functools import lru_cache
from importlib.resources import files
from typing import Any
import warnings

from pydantic import ValidationError
import pytest
import yaml

import supy
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.site import DectrProperties, GrassProperties, LandCover
from supy.data_model.validation.pipeline.patches import (
    plan_land_cover_fraction_patches,
)
from supy.data_model.validation.rules import land_cover_kernels
from supy.data_model.validation.rules.hard_invariants import (
    check_land_cover_fraction_sum,
)
from supy.data_model.validation.rules.land_cover_kernels import (
    SHARED_SOIL_OBSERVATION_MESSAGE,
    SoilObservationSite,
    SoilObservationSurface,
    check_active_veg_lai_max,
    check_deciduous_porosity_range,
    check_drainage_coefficients,
    check_initial_soilstore_against_capacity,
    check_lai_ranges,
    check_soil_observation,
    check_surface_water_distribution,
    check_vegetation_albedo_range,
    check_water_distribution_values,
    check_zero_soil_depth,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

Mutation = Callable[[dict[str, Any]], None]
NON_WATER = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
VEGETATED = ("evetr", "dectr", "grass")
P4_RULES = (
    "vegetation_albedo_range",
    "deciduous_porosity_range",
    "water_distribution_routing",
    "soil_depth_capacity",
    "vegetation_lai_max_positive",
    "drainage_coefficients",
    "land_cover_parameters_present",
    "soil_observation_consistency",
)


# ---------------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------------


@lru_cache(maxsize=1)
def _sample_template() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _sample() -> dict[str, Any]:
    return copy.deepcopy(_sample_template())


def _land_cover(data: dict[str, Any]) -> dict[str, Any]:
    return data["sites"][0]["properties"]["land_cover"]


def _validate(data: dict[str, Any]):
    return supy.validate_config(data, mode="dev", science_fixes="suggest")


def _evaluation(report, rule_id: str) -> dict[str, Any]:
    records = [r for r in report.rule_evaluations if r["rule_id"] == rule_id]
    assert len(records) == 1, records
    return records[0]


def _messages(report, rule_id: str) -> list[str]:
    return [
        i.message
        for i in report.issues
        if i.rule_id == rule_id and i.severity != "PASS"
    ]


def _model_refusal(data: dict[str, Any]) -> str:
    """Return the text ``SUEWSConfig`` refuses *data* with (construction or handoff)."""
    with pytest.raises((ValueError, ValidationError)) as caught:
        SUEWSConfig.from_dict(copy.deepcopy(data)).validate_for_engine()
    return str(caught.value)


def _shift_sfr(target: str, sources: tuple[str, ...]) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        land_cover = _land_cover(data)
        moved = 0.0
        for surf in sources:
            moved += float(land_cover[surf]["sfr"]["value"])
            land_cover[surf]["sfr"]["value"] = 0.0
        land_cover[target]["sfr"]["value"] = round(
            float(land_cover[target]["sfr"]["value"]) + moved, 6
        )

    return _mutate


def _observed(layer_depth: float) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        data["model"]["physics"]["soil_moisture"] = "observed"
        data["sites"][0]["properties"]["soil_observation"] = {
            "layer_depth": layer_depth
        }
        for surf in NON_WATER:
            _land_cover(data)[surf]["soil_field_capacity"] = {"value": 0.6}

    return _mutate


def _set_lc(path: tuple[str, ...], value: Any) -> Mutation:
    def _mutate(data: dict[str, Any]) -> None:
        node = _land_cover(data)
        for key in path[:-1]:
            node = node[key]
        node[path[-1]] = value

    return _mutate


def _alb_min_above_max(data: dict[str, Any]) -> None:
    _set_lc(("dectr", "alb_min"), {"value": 0.3})(data)
    _set_lc(("dectr", "alb_max"), {"value": 0.1})(data)


# Mutations each rule reports on (ERROR rules are also refused by the model).
REPORTING: dict[str, Mutation] = {
    "vegetation_albedo_range": _alb_min_above_max,
    "deciduous_porosity_range": _set_lc(
        ("dectr", "porosity_max_deciduous"), {"value": 0.1}
    ),
    "water_distribution_routing": _set_lc(
        ("paved", "waterdist", "to_grass"), {"value": 0.5}
    ),
    "soil_depth_capacity": _set_lc(("paved", "soil_depth"), {"value": 0.0}),
    "vegetation_lai_max_positive": _set_lc(("dectr", "lai", "lai_max"), {"value": 0.0}),
    "drainage_coefficients": _set_lc(
        ("dectr", "storage_drain_params", "drain_coef_1"), {"value": None}
    ),
    "land_cover_parameters_present": _set_lc(
        ("dectr", "lai", "base_temperature"), {"value": 400.0}
    ),
    "soil_observation_consistency": _observed(0.5),
}

QUIET: dict[str, Mutation | None] = dict.fromkeys(P4_RULES) | {
    "soil_observation_consistency": _observed(0.35)
}

NOT_APPLICABLE: dict[str, Mutation | None] = {
    "soil_depth_capacity": _shift_sfr("water", NON_WATER),
    "vegetation_lai_max_positive": _shift_sfr("paved", VEGETATED),
    "drainage_coefficients": _shift_sfr("water", NON_WATER),
    "land_cover_parameters_present": _shift_sfr("paved", VEGETATED),
    "soil_observation_consistency": None,
}

# ERROR rules whose finding the model also raises before a run.
MODEL_PARITY = (
    "vegetation_albedo_range",
    "deciduous_porosity_range",
    "water_distribution_routing",
    "soil_depth_capacity",
    "vegetation_lai_max_positive",
    "drainage_coefficients",
    "soil_observation_consistency",
)


def _apply(mutation: Mutation | None) -> dict[str, Any]:
    data = _sample()
    if mutation is not None:
        mutation(data)
    return data


# ---------------------------------------------------------------------------
# Pure kernels
# ---------------------------------------------------------------------------


def test_albedo_kernel_orders_and_relaxes_initial_bound() -> None:
    """``alb_min > alb_max`` stops early; a relaxed ``alb_id`` is a warning text."""
    violations, relaxed = check_vegetation_albedo_range(
        site_name="s",
        surface="dectr",
        description="deciduous trees",
        alb_min=0.3,
        alb_max=0.1,
        alb_id=0.5,
        strict_initial_state_bounds=True,
    )
    assert [v.code for v in violations] == ["value.wrong_order"]
    assert violations[0].message == (
        "s deciduous trees: alb_min (0.3) must be less than or equal to alb_max (0.1)"
    )
    assert relaxed == []

    violations, relaxed = check_vegetation_albedo_range(
        site_name="s",
        surface="dectr",
        description="deciduous trees",
        alb_min=0.1,
        alb_max=0.2,
        alb_id=0.5,
        strict_initial_state_bounds=False,
    )
    assert violations == []
    assert len(relaxed) == 1 and "alb_id (0.5)" in relaxed[0]


@pytest.mark.parametrize(
    ("values", "refused"),
    [
        ({}, []),
        ({"alb_min": 1.2}, ["dectr.alb_min"]),
        ({"alb_max": -0.1}, ["dectr.alb_max"]),
        ({"alb_id": 1.5}, ["initial_states.dectr.alb_id"]),
        ({"alb_id": float("nan")}, ["initial_states.dectr.alb_id"]),
    ],
)
def test_albedo_kernel_without_area_only_asks_for_an_albedo(values, refused):
    """Order and start value do not matter; each value must still be an albedo."""
    given = {"alb_min": 0.3, "alb_max": 0.1, "alb_id": 0.5, **values}
    violations, relaxed = check_vegetation_albedo_range(
        site_name="s",
        surface="dectr",
        description="deciduous trees",
        has_area=False,
        **given,
    )
    assert [v.parameter for v in violations] == refused
    assert relaxed == []


def test_porosity_kernel_bounds_and_order() -> None:
    """Porosity outside [0, 1] and ``pormin >= pormax`` are both refused."""
    codes = [
        v.code
        for v in check_deciduous_porosity_range(site_name="s", pormin=1.2, pormax=0.9)
    ]
    assert codes == [
        "value.out_of_range",
        "value.wrong_order",
    ]
    assert check_deciduous_porosity_range(site_name="s", pormin=0.1, pormax=0.9) == []


def test_water_distribution_kernels() -> None:
    """Sums, disallowed destinations, water-surface and missing-block findings."""
    zeros = dict.fromkeys(
        ("to_bldgs", "to_dectr", "to_evetr", "to_bsoil", "to_water"), 0.0
    )
    ok = {**zeros, "to_grass": 0.02, "to_runoff": 0.98}
    assert check_water_distribution_values("paved", ok, require_complete=True) is None
    bad_sum = check_water_distribution_values(
        "paved", {**ok, "to_grass": 0.5}, require_complete=True
    )
    assert bad_sum is not None and "sum" in bad_sum
    with_self = {**ok, "to_paved": 0.0}
    assert (
        check_water_distribution_values("paved", with_self, require_complete=True)
        is not None
    )
    assert (
        check_water_distribution_values(
            "paved", with_self, require_complete=True, accept_zero_disallowed=True
        )
        is None
    )
    missing = check_water_distribution_values(
        "paved", {"to_grass": 0.02, "to_runoff": 0.98}, require_complete=True
    )
    assert missing is not None and missing.startswith("Missing required field")
    assert (
        check_surface_water_distribution("water", {}, active=True)
        == "Water surface should not have water distribution"
    )
    assert (
        check_surface_water_distribution("grass", None, active=True)
        == "Water distribution required for grass"
    )
    assert check_surface_water_distribution("grass", None, active=False) is None


def test_active_surface_kernels_gate_on_fraction() -> None:
    """Soil-depth and LAI-max checks only fire on active surfaces."""
    kwargs = {"site_label": "s", "site_index": 0, "surface": "paved"}
    assert check_zero_soil_depth(**kwargs, sfr=0.0, capacity=150.0, depth=0.0) is None
    issue = check_zero_soil_depth(**kwargs, sfr=0.4, capacity=150.0, depth=0.0)
    assert issue is not None and issue["param"] == "soil_depth"
    assert "paved" in issue["message"] and "(150)" in issue["message"]
    assert check_zero_soil_depth(**kwargs, sfr=0.4, capacity=0.0, depth=0.0) is None

    veg = {"site_label": "s", "site_index": 0, "surface": "dectr"}
    assert check_active_veg_lai_max(**veg, sfr=0.0, lai_max=0.0) is None
    issue = check_active_veg_lai_max(**veg, sfr=0.1, lai_max=0.0)
    assert issue is not None and issue["param"] == "lai_max"
    assert check_active_veg_lai_max(**veg, sfr=0.1, lai_max=5.5) is None


def test_drainage_kernel_execution_only_missing_block() -> None:
    """A missing block is refused only at execution; null coefficients always."""
    base = {"site_index": 0, "surface": "dectr", "sfr": 0.1}
    assert (
        check_drainage_coefficients(
            **base,
            params_absent=True,
            drain_eq=None,
            drain_coef_1=None,
            drain_coef_2=None,
        )
        == []
    )
    assert (
        check_drainage_coefficients(
            **base,
            params_absent=True,
            drain_eq=None,
            drain_coef_1=None,
            drain_coef_2=None,
            for_execution=True,
        )
        != []
    )
    issues = check_drainage_coefficients(
        **base,
        params_absent=False,
        drain_eq=2,
        drain_coef_1=None,
        drain_coef_2=1.71,
    )
    assert [i["param"] for i in issues] == ["drain_coef_1"]
    assert (
        check_drainage_coefficients(
            **{**base, "sfr": 0.0},
            params_absent=False,
            drain_eq=2,
            drain_coef_1=None,
            drain_coef_2=1.71,
        )
        == []
    )


def test_lai_range_kernel() -> None:
    """``lai_min > lai_max`` and ``base_temperature > gdd_full`` are reported."""
    messages = check_lai_ranges(
        site_name="s",
        surface="dectr",
        lai_min=6.0,
        lai_max=5.5,
        base_temperature=400.0,
        gdd_full=300.0,
    )
    assert len(messages) == 2
    assert (
        check_lai_ranges(
            site_name="s",
            surface="dectr",
            lai_min=1.0,
            lai_max=5.5,
            base_temperature=6.5,
            gdd_full=300.0,
        )
        == []
    )


def test_soilstore_kernel_dry_start_and_zero_capacity() -> None:
    """Dry start and zero-capacity storage are warnings; inactive surfaces are quiet."""
    kw = {"path": "initial_states.paved.soilstore", "surface": "paved"}
    dry = check_initial_soilstore_against_capacity(
        **kw, sfr=0.4, capacity=150.0, store=1.0
    )
    assert len(dry) == 1 and "starts dry" in dry[0]
    zero = check_initial_soilstore_against_capacity(
        **kw, sfr=0.4, capacity=0.0, store=5.0
    )
    assert len(zero) == 1 and "zero capacity" in zero[0]
    assert (
        check_initial_soilstore_against_capacity(
            **kw, sfr=0.0, capacity=150.0, store=1.0
        )
        == []
    )


def _obs_surface(depth: float = 350.0, fc: float = 0.6) -> SoilObservationSurface:
    return SoilObservationSurface(
        name="paved",
        sfr=1.0,
        soil_depth=depth,
        soil_store_capacity=150.0,
        soil_field_capacity=fc,
    )


def test_soil_observation_kernel_site_and_shared_findings() -> None:
    """Per-site findings come first; the cross-site finding needs all sites valid."""
    good = SoilObservationSite(
        present=True, layer_depth=0.35, surfaces=(_obs_surface(),)
    )
    assert check_soil_observation([good]) == []

    missing = SoilObservationSite(present=False, surfaces=(_obs_surface(),))
    findings = check_soil_observation([missing, good])
    assert [idx for idx, _ in findings] == [0]

    deep = SoilObservationSite(
        present=True, layer_depth=0.5, surfaces=(_obs_surface(depth=500.0),)
    )
    assert check_soil_observation([good, deep]) == [
        (None, SHARED_SOIL_OBSERVATION_MESSAGE)
    ]


# ---------------------------------------------------------------------------
# Model adapters raise the rule's text
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("rule_id", MODEL_PARITY)
def test_model_adapter_raises_rule_message(rule_id: str) -> None:
    """``SUEWSConfig`` refuses the reporting YAML with the rule's own message."""
    data = _apply(REPORTING[rule_id])
    messages = _messages(_validate(copy.deepcopy(data)), rule_id)
    assert messages, f"{rule_id} reported nothing"
    refusal = _model_refusal(data)
    assert all(message in refusal for message in messages), (messages, refusal)


@pytest.mark.parametrize("rule_id", MODEL_PARITY)
def test_report_does_not_repeat_rule_finding_as_engine_contract(rule_id: str) -> None:
    """The engine-contract pass drops a finding the rule already reported.

    Only the ``pydantic_model`` record may still repeat it; that
    duplicate goes when the model stops re-checking catalogue rules (#2681).
    """
    report = _validate(_apply(REPORTING[rule_id]))
    messages = _messages(report, rule_id)
    assert messages
    repeats = [
        issue
        for issue in report.issues
        if issue.rule_id not in {rule_id, "pydantic_model"}
        and any(message in (issue.message or "") for message in messages)
    ]
    assert repeats == [], repeats


def test_model_soilstore_warning_matches_kernel() -> None:
    """``warn_initial_soilstore_against_capacity`` warns with the kernel text."""
    data = _sample()
    data["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": 1.0}
    capacity = float(_land_cover(data)["paved"]["soil_store_capacity"]["value"])
    sfr = float(_land_cover(data)["paved"]["sfr"]["value"])
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        SUEWSConfig.from_dict(data)
    expected = check_initial_soilstore_against_capacity(
        path="initial_states.paved.soilstore",
        surface="paved",
        sfr=sfr,
        capacity=capacity,
        store=1.0,
    )
    assert len(expected) == 1
    texts = [str(w.message) for w in caught]
    assert any(expected[0] in text for text in texts), texts


# ---------------------------------------------------------------------------
# Rule applicability through the public entry point
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("rule_id", P4_RULES)
def test_rule_reports(rule_id: str) -> None:
    """Each rule records a completed evaluation with at least one finding."""
    report = _validate(_apply(REPORTING[rule_id]))
    record = _evaluation(report, rule_id)
    assert record["status"] == "completed"
    assert _messages(report, rule_id)


@pytest.mark.parametrize("rule_id", P4_RULES)
def test_rule_applies_quietly(rule_id: str) -> None:
    """Each rule applies to a clean configuration without reporting."""
    report = _validate(_apply(QUIET[rule_id]))
    record = _evaluation(report, rule_id)
    assert record["status"] == "completed"
    assert record["issue_count"] == 0
    assert _messages(report, rule_id) == []


@pytest.mark.parametrize("rule_id", sorted(NOT_APPLICABLE))
def test_guarded_rule_skips_when_not_applicable(rule_id: str) -> None:
    """Guarded rules skip, unblocked and silent, when their guard is false."""
    report = _validate(_apply(NOT_APPLICABLE[rule_id]))
    record = _evaluation(report, rule_id)
    assert record["status"] == "not_applicable"
    assert record["reason"] == "inapplicable_physics"
    assert not record.get("blocked_by")
    assert _messages(report, rule_id) == []


@pytest.mark.parametrize("wrapped", [True, False])
def test_document_quoted_routing(wrapped):
    data = _sample()
    block = _land_cover(data)["paved"]["waterdist"]
    value = str(block["to_grass"]["value"])
    block["to_grass"] = {"value": value} if wrapped else value
    assert not _messages(_validate(data), "water_distribution_routing")


@pytest.mark.parametrize("block", [{}, {"to_grass": 0.1}])
def test_document_default_active_routing(block):
    data = _sample()
    paved = _land_cover(data)["paved"]
    del paved["sfr"]
    paved["waterdist"] = block
    assert _messages(_validate(data), "water_distribution_routing")


@pytest.mark.parametrize("off,on", [(0, 1), ("false", "true")])
def test_document_albedo_bounds(off, on):
    data = _sample()
    data["sites"][0]["initial_states"]["dectr"]["alb_id"] = {"value": 0.9}
    for flag, severity in [(off, "WARNING"), (on, "ERROR")]:
        data["strict_initial_state_bounds"] = flag
        hits = [
            i.severity
            for i in _validate(data).issues
            if i.rule_id == "vegetation_albedo_range"
        ]
        assert hits == [severity]


@pytest.mark.parametrize("state", ["omitted", "null", "default"])
@pytest.mark.parametrize(
    "rule,key,default,other,value",
    [
        ("vegetation_albedo_range", "alb_min", 0.2, "alb_max", 0.1),
        ("vegetation_albedo_range", "alb_max", 0.3, "alb_min", 0.4),
        (
            "deciduous_porosity_range",
            "porosity_min_deciduous",
            0.2,
            "porosity_max_deciduous",
            0.15,
        ),
        (
            "deciduous_porosity_range",
            "porosity_max_deciduous",
            0.6,
            "porosity_min_deciduous",
            0.7,
        ),
    ],
)
def test_a_range_with_a_left_out_end_uses_its_default(
    state, rule, key, default, other, value
):
    data = _sample()
    props = _land_cover(data)["dectr"]
    props[other] = value
    props.pop(key, None)
    if state != "omitted":
        props[key] = None if state == "null" else default
    report = _validate(data)
    messages = _messages(report, rule)
    refusal = _model_refusal(data)
    if state == "null":
        assert key in refusal
        assert messages == []
        record = _evaluation(report, rule)
        assert record["status"] == "blocked"
        assert record["reason"] == "invalid_input"
        assert any(key in p for p in record.get("blocked_by", ()))
    else:
        assert messages and messages[0] in refusal


def _default_surface(data: dict[str, Any], surface: str, state: str) -> None:
    """Replace *surface* by a model-default one, keeping the fractions summing to 1."""
    land_cover = _land_cover(data)
    donor = max(
        (name for name in (*NON_WATER, "water") if name != surface),
        key=lambda name: float(land_cover[name]["sfr"]["value"]),
    )
    moved = float(land_cover[surface]["sfr"]["value"]) - 1.0 / 7.0
    land_cover[donor]["sfr"]["value"] = float(land_cover[donor]["sfr"]["value"]) + moved
    if state == "omitted":
        del land_cover[surface]
    else:
        land_cover[surface] = {} if state == "empty" else None


@pytest.mark.parametrize("state", ["empty", "omitted", "null"])
def test_default_grass_has_albedo_bounds(state: str) -> None:
    """A default grass surface carries the [0.2, 0.3] albedo bounds."""
    data = _sample()
    _default_surface(data, "grass", state)
    data["sites"][0]["initial_states"]["grass"]["alb_id"] = {"value": 0.9}
    messages = _messages(_validate(copy.deepcopy(data)), "vegetation_albedo_range")
    refusal = _model_refusal(data)
    if state == "null":
        assert not messages and "grass" in refusal
        return
    # The model refuses the default grass first for its missing LAI and soil
    # inputs, so compare with the kernel run on the model's own default surface.
    grass = GrassProperties()
    violations, _ = check_vegetation_albedo_range(
        site_name="KCL",
        surface="grass",
        description="grass",
        alb_min=getattr(grass.alb_min, "value", grass.alb_min),
        alb_max=getattr(grass.alb_max, "value", grass.alb_max),
        alb_id=0.9,
        strict_initial_state_bounds=True,
    )
    assert "land_cover.grass" in refusal
    assert messages == [v.message for v in violations]
    assert "[0.2, 0.3]" in messages[0]


@pytest.mark.parametrize("state", ["empty", "omitted", "null"])
def test_observed_soil_covers_default_surfaces(state: str) -> None:
    """Observed soil moisture covers default-active surfaces (no soil depth)."""
    data = _apply(_observed(0.35))
    _default_surface(data, "bsoil", state)
    messages = _messages(_validate(copy.deepcopy(data)), "soil_observation_consistency")
    refusal = _model_refusal(data)
    if state == "null":
        assert not messages and "bsoil" in refusal
    else:
        assert messages and "bsoil" in messages[0]
        assert messages[0] in refusal


def test_left_out_lai_min_takes_its_default() -> None:
    """An omitted lai_min takes the schema default 0.1 against a smaller lai_max."""
    data = _sample()
    lai = _land_cover(data)["grass"]["lai"]
    lai.pop("lai_min")
    lai["lai_max"] = {"value": 0.05}
    messages = _messages(
        _validate(copy.deepcopy(data)), "land_cover_parameters_present"
    )
    assert len(messages) == 1 and "lai_min" in messages[0]
    cfg = SUEWSConfig.from_dict(copy.deepcopy(data))
    assert "LAI range validation" in cfg._validation_summary["issue_types"]
    assert messages[0] in cfg._validation_summary["detailed_messages"]


_DEFAULT_SFR = 1.0 / 7.0


def _default_evetr(data: dict[str, Any], state: str, *, scale: bool) -> None:
    """Make ``evetr`` a model-default fraction (1/7), optionally rebalancing the rest."""
    land_cover = _land_cover(data)
    others = [k for k in (*NON_WATER, "water") if k != "evetr"]
    assert sum(float(land_cover[k]["sfr"]["value"]) for k in others) == pytest.approx(
        1.0
    )
    if scale:
        for name in others:
            land_cover[name]["sfr"]["value"] = float(
                land_cover[name]["sfr"]["value"]
            ) * (1.0 - _DEFAULT_SFR)
    if state == "omitted":
        del land_cover["evetr"]
    elif state == "empty":
        land_cover["evetr"] = {}
    else:
        del land_cover["evetr"]["sfr"]


def _model_sum_band(data: dict[str, Any]) -> str:
    """Band of the model's own fraction total for the built ``LandCover``.

    The full config refuses a default vegetated surface for its missing LAI
    and soil inputs, so the land-cover block is built on its own and judged
    with the reader ``validate_land_cover_fractions`` uses.
    """
    land_cover = LandCover.model_validate(copy.deepcopy(_land_cover(data)))
    fractions = SUEWSConfig._extract_land_cover_fractions(land_cover)
    return check_land_cover_fraction_sum(fractions).band


def _sum_errors(data: dict[str, Any]) -> list[str]:
    report = _validate(copy.deepcopy(data))
    return [
        i.rule_id
        for i in report.errors
        if i.rule_id == "land_cover" and "Surface fractions sum to" in i.message
    ]


@pytest.mark.parametrize("state", ["omitted", "empty", "sfr_omitted"])
def test_default_fraction_balances_total(state: str) -> None:
    """Six explicit fractions of 6/7 plus a defaulted seventh sum to 1.0."""
    data = _sample()
    _default_evetr(data, state, scale=True)
    assert _sum_errors(data) == []
    assert _model_sum_band(data) == "pass"


@pytest.mark.parametrize("state", ["omitted", "empty", "sfr_omitted"])
def test_default_fraction_counts_towards_excess(state: str) -> None:
    """Explicit fractions summing to 1.0 plus a defaulted seventh exceed 1.0."""
    data = _sample()
    _default_evetr(data, state, scale=False)
    assert _sum_errors(data) == ["land_cover"]
    assert _model_sum_band(data) == "error"


@pytest.mark.parametrize("target", ["evetr_null", "sfr_null"])
def test_explicit_null_fraction_contributes_nothing(target: str) -> None:
    """``evetr: null`` and ``evetr.sfr: null`` add no default to the total."""
    data = _sample()
    _default_evetr(data, "empty", scale=True)
    land_cover = _land_cover(data)
    land_cover["evetr"] = None if target == "evetr_null" else {"sfr": None}
    assert _sum_errors(data) == ["land_cover"]


def test_fraction_fix_sees_default_surface() -> None:
    """Small drift with a defaulted surface is planned against the model total."""
    data = _sample()
    _default_evetr(data, "omitted", scale=True)
    _land_cover(data)["paved"]["sfr"]["value"] -= 5e-5
    plan = plan_land_cover_fraction_patches(data)
    (patch,) = plan.patches
    assert patch.path == "sites[0].properties.land_cover.paved.sfr"
    assert patch.new_value == pytest.approx(
        float(_land_cover(data)["paved"]["sfr"]["value"]) + 5e-5
    )


@pytest.mark.parametrize(
    "value,valid", [(0.05, False), (0.1, True), (0.9, True), (0.95, False)]
)
def test_porosity_bounds_of_field_and_rule_agree(value, valid):

    for key in ("porosity_min_deciduous", "porosity_max_deciduous"):
        metadata = DectrProperties.model_fields[key].metadata
        assert [m.ge for m in metadata if hasattr(m, "ge")] == [
            land_cover_kernels.DECIDUOUS_POROSITY_MIN
        ]
        assert [m.le for m in metadata if hasattr(m, "le")] == [
            land_cover_kernels.DECIDUOUS_POROSITY_MAX
        ]
    errors = check_deciduous_porosity_range(
        site_name="site", pormin=min(value, 0.2), pormax=max(value, 0.6)
    )
    assert bool(errors) is not valid


def test_soil_capacity_that_overflows_is_refused():
    sites = [
        SoilObservationSite(
            present=True,
            layer_depth=1e-300,
            surfaces=(
                SoilObservationSurface(
                    name="paved",
                    sfr=1,
                    soil_depth=1e-297,
                    soil_store_capacity=1e308,
                    soil_field_capacity=10**400,
                ),
            ),
        ),
        SoilObservationSite(present=False),
    ]
    issues = check_soil_observation(sites)
    assert [idx for idx, _ in issues] == [0, 1]
    assert "soil_field_capacity" in issues[0][1]
