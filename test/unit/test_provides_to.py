"""The declarations of what the fields provide to, on a small model of a farm."""

from __future__ import annotations

from dataclasses import replace
from typing import Any

from pydantic import BaseModel, ConfigDict, Field
import pytest

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.model import ModelPhysics, StebbsPhysics
from supy.data_model.core.provides_to import (
    NONE,
    Process,
    Timing,
    demanded_for,
    goes_into,
    nothing,
    only,
    replacing,
)
from supy.data_model.core.read_when import gt, is_in, read_when
from supy.data_model.core.site import LandCover, SnowParams
from supy.data_model.core.surface import NonVegetatedSurfaceProperties
from supy.data_model.doc_utils import ModelDocExtractor
from supy.data_model.validation.provisions import (
    compile_provisions,
    derived_condition,
)
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

FROST = is_in("frost", True)
PLANTED = read_when(gt(".share", 0.0))
PROCESSES = {
    process.name: process
    for process in (
        Process(
            "growth", "Growing", ("farm:grow",), (), outputs=("output.Farm.Yield",)
        ),
        Process(
            "growth.night",
            "Growing",
            ("farm:grow",),
            (goes_into("growth", "water", outputs=NONE),),
        ),
        Process(
            "frost",
            "Freezing",
            ("farm:freeze",),
            (goes_into("growth", "water", outputs=NONE),),
            read_when(FROST),
        ),
        Process("reading", "Reading", ("farm:read",), ()),
    )
}


def _provisions(*, field=None, others=None, whole=None, holder=None, top=None):
    """Compile a farm whose plots declare *field* for ``depth``."""

    def extra(value):
        return None if value is None else dict(value)

    class Plot(BaseModel):
        model_config = ConfigDict(json_schema_extra=extra(whole))
        share: float = Field(default=0.0, ge=0, le=1)
        depth: float = Field(default=1.0, json_schema_extra=extra(field))
        colour: float = Field(default=1.0, json_schema_extra=extra(others))

    class Farm(BaseModel):
        model_config = ConfigDict(json_schema_extra=extra(top))
        frost: bool = False
        plots: list[Plot] = Field(default=[], json_schema_extra=extra(holder))
        pond: Plot = Field(default_factory=Plot)

    return compile_provisions(compile_activation_graph.__wrapped__(Farm), PROCESSES)


def _says(*entries: Any) -> dict:
    return {"provides_to": list(entries)}


def _instead(target, old):
    return replacing([goes_into(target)], goes_into(old))


def _targets(provisions, path):
    return {e.target for e in provisions.by_source.get(path, ()) if e.kind != "choice"}


def test_an_edge_is_found_from_both_ends_with_its_condition():
    found = _provisions(field=_says(goes_into("frost", when=PLANTED)))
    (edge,) = found.by_source["plots.*.depth"]
    assert (edge.target, edge.kind) == ("frost", "value")
    assert edge in found.by_target["frost"]
    ((frost, share),) = edge.condition
    assert (frost.paths, share.paths) == (("frost",), ("plots.*.share",))
    kinds = {e.source: e.kind for e in found.by_target["frost"]}
    assert kinds["plots.*.share"] == kinds["frost"] == "choice"
    assert {e.target for e in found.by_source["frost"] if e.kind == "feeds"} == {
        "growth"
    }


def test_a_field_is_read_wherever_one_of_its_entries_applies():
    found = _provisions(
        field=_says(goes_into("frost"), demanded_for("reading", PLANTED))
    )
    ways = derived_condition(found.by_source["pond.depth"], "pond.depth")
    assert {way[0].paths for way in ways} == {("frost",), ("pond.share",)}


def test_a_condition_on_the_field_itself_does_not_narrow_its_own_reading():
    found = _provisions(
        field=_says(goes_into("growth", when=read_when(gt(".depth", 1.0))))
    )
    assert derived_condition(found.by_source["pond.depth"], "pond.depth") == ((),)


@pytest.mark.parametrize(
    ("declared", "target"),
    [
        ({}, "growth"),
        ({"holder": _says(*_instead("frost", "growth"))}, "frost"),
        (
            {
                "holder": _says(*_instead("frost", "growth")),
                "whole": _says(
                    *replacing(
                        [goes_into("reading")], goes_into("frost"), goes_into("growth")
                    )
                ),
            },
            "reading",
        ),
        (
            {
                "whole": _says(*_instead("reading", "growth")),
                "field": _says(*_instead("growth.night", "reading")),
            },
            "growth.night",
        ),
        (
            {
                "field": _says(*_instead("growth.night", "growth")),
                "holder": {
                    "provides_to_fields": {"depth": _instead("frost", "growth.night")}
                },
            },
            "frost",
        ),
    ],
)
def test_the_nearest_declaration_holds_alone(declared, target):
    found = _provisions(top=_says(goes_into("growth")), **declared)
    assert _targets(found, "plots.*.depth") == {target}


def test_a_plain_name_is_not_handed_down():
    found = _provisions(
        holder=_says(*replacing(["reading"], goes_into("growth"))),
        top=_says(goes_into("growth")),
    )
    assert _targets(found, "plots") == {"reading"}
    assert _targets(found, "plots.*.depth") == {"growth"}


def test_a_field_that_nothing_takes_gives_its_reason():
    found = _provisions(
        field=_says(goes_into("growth")), others=_says(*nothing("only a note"))
    )
    assert found.unused == {
        "plots.*.colour": "only a note",
        "pond.colour": "only a note",
    }
    assert "pond.colour" not in found.by_source


@pytest.mark.parametrize(
    ("declared", "message"),
    [
        ({"field": _says(goes_into("harvest"))}, "no process 'harvest'"),
        ({"field": _says("harvest")}, "no process 'harvest'"),
        ({"field": _says(goes_into("pond@mean"))}, "names its own inputs"),
        ({"field": {"provides_to": "growth"}}, "needs a list"),
        ({"field": _says()}, "needs a list"),
        ({"field": _says({"process": "growth"})}, "malformed entry"),
        ({"field": _says({"process": "growth", "kind": "choice"})}, "malformed entry"),
        ({"field": _says(goes_into("growth"), goes_into("growth", PLANTED))}, "twice"),
        (
            {"field": _says(*nothing("why"), goes_into("growth"))},
            "beside other entries",
        ),
        ({"field": _says(*nothing(" "))}, "needs its reason"),
        (
            {"field": _says(goes_into("frost", read_when(is_in("frost", False))))},
            "can never hold",
        ),
        (
            {"field": _says(goes_into("growth")), "whole": _says(goes_into("growth"))},
            "says already",
        ),
        (
            {"whole": _says(goes_into("growth")), "top": _says(goes_into("growth"))},
            "says already",
        ),
        (
            {
                "field": _says(*nothing("why")),
                "holder": {"provides_to_fields": {"depth": nothing("why")}},
            },
            "says already",
        ),
        (
            {"holder": {"provides_to_fields": {"height": nothing("why")}}},
            "no such field",
        ),
        ({"field": {"provides_to_fields": {}}}, "needs a field holding a model"),
        ({"field": _says(goes_into("growth") | {"directly": True})}, "malformed entry"),
    ],
)
def test_a_wrong_declaration_is_refused(declared, message):
    with pytest.raises(ReadConditionError, match=message):
        _provisions(**declared)


def test_a_class_cannot_lose_a_declaration_by_redefining_the_field():
    class Plot(BaseModel):
        depth: float = Field(default=1.0, json_schema_extra=_says(goes_into("growth")))

    class Terrace(Plot):
        depth: float = 2.0

    class Farm(BaseModel):
        frost: bool = False
        terrace: Terrace

    with pytest.raises(ReadConditionError, match="redefined without"):
        compile_provisions(compile_activation_graph.__wrapped__(Farm), PROCESSES)


# --- the model itself ---------------------------------------------------------


@pytest.fixture
def with_declaration(monkeypatch):
    """Return a function that compiles SUEWS with one other declaration of a field."""

    def compile_with(cls, name, entries, key="provides_to"):
        extra = cls.model_fields[name].json_schema_extra
        monkeypatch.setitem(extra, key, entries)
        return compile_activation_graph.__wrapped__().provisions

    return compile_with


def test_the_input_of_a_declared_calculation_is_not_declared_again(with_declaration):
    with pytest.raises(ReadConditionError, match="names its own inputs"):
        with_declaration(
            NonVegetatedSurfaceProperties, "alb", [goes_into("@highest_albedo")]
        )


def test_a_condition_cannot_ask_a_list_the_field_is_not_in(with_declaration):
    layer = read_when(gt("sites.*.initial_states.roofs.*.state", 0.0))
    with pytest.raises(ReadConditionError, match="list index the field does not share"):
        with_declaration(SnowParams, "tau_cold_snow", [goes_into("snow", layer)])


def test_the_same_process_may_also_take_the_value_itself(with_declaration):
    provisions = with_declaration(
        NonVegetatedSurfaceProperties,
        "alb",
        [goes_into("net_radiation.spartacus")],
    )
    path = "sites.*.properties.land_cover.paved.alb"
    assert "net_radiation.spartacus" in _targets(provisions, path)


def test_a_field_that_something_takes_is_not_used_by_nothing(with_declaration):
    with pytest.raises(ReadConditionError, match="declared as used by nothing"):
        with_declaration(NonVegetatedSurfaceProperties, "alb", nothing("no reason"))


def test_the_results_of_the_calculations_are_in_the_same_graph():
    graph = compile_activation_graph()
    start = "sites[0].initial_states.dectr.alb_id@start"
    assert "vegetation_state" in {edge.target for edge in graph.provides_to(start)}
    fallback = "sites.*.initial_states.dectr.alb_id@fallback"
    sources = {edge.source for edge in graph.comes_from(fallback)}
    assert "sites.*.properties.land_cover.dectr.alb_min" in sources
    with pytest.raises(KeyError):
        graph.provides_to("sites[0].properties.land_cover.dectr.height")


def test_the_checks_of_a_field_come_from_the_rules():
    graph = compile_activation_graph()
    assert "snow_parameter_order" in graph.checks_of(
        "sites[0].properties.snow.snow_albedo_min"
    )


# --- what is printed ----------------------------------------------------------


def _printed(document, key):
    """Yield every value of *key* in the nested *document*."""
    if isinstance(document, dict):
        for name, value in document.items():
            if name == key and not isinstance(value, dict):
                yield value
            yield from _printed(value, key)
    elif isinstance(document, list):
        for value in document:
            yield from _printed(value, key)


def test_the_documentation_and_the_schema_print_the_names_alone():
    fields = ModelPhysics.model_json_schema()["properties"]
    assert fields["ohm_inc_qf"]["provides_to"] == ["storage_heat"]
    assert fields["emissions"]["provides_to"] == ["ohm_inc_qf", "energy_balance"]
    assert fields["stability"]["provides_to"] == [
        "roughness_length_momentum",
        "roughness_length_heat",
        "roughness_sublayer",
    ]
    assert fields["stebbs"]["provides_to"] == ["stebbs.capacitance"]
    enabled = StebbsPhysics.model_json_schema()["properties"]["enabled"]
    assert enabled["provides_to"] == ["stebbs.capacitance"]
    schema = SUEWSConfig.model_json_schema()
    pages = ModelDocExtractor().extract_all_models()
    for document in (schema, pages):
        printed = list(_printed(document, "provides_to"))
        assert len(printed) > 5
        assert all(isinstance(name, str) for names in printed for name in names)
        assert "provides_to_fields" not in repr(document)
    assert (
        "snowpack_limit"
        in LandCover.model_fields["water"].json_schema_extra["provides_to_fields"]
    )


def test_printed_value_and_demand_share_a_receiver():
    printed = goes_into("growth", outputs=only("Farm.Y*"))
    assert printed["outputs"] == ["Farm.Y*"]
    demand = demanded_for("growth")
    path = "pond.depth"
    before = _provisions(field=_says(demand)).by_source[path]
    after = _provisions(field=_says(printed, demand)).by_source[path]
    assert derived_condition(before, path) == derived_condition(after, path)
    assert {e.kind: e.outputs for e in after} == {
        "demand": (),
        "value": ("output.Farm.Yield",),
    }
    (empty,) = _provisions(field=_says(goes_into("growth", outputs=NONE))).by_source[
        path
    ]
    assert empty.narrowed and not empty.outputs
    with pytest.raises(ReadConditionError, match="growth owns no output matching"):
        _provisions(field=_says(goes_into("growth", outputs=only("Farm.Unknown"))))


def test_misplaced_link_and_time(monkeypatch):
    link = goes_into("", "water", outputs=NONE)
    with pytest.raises(ValueError, match=r"under.*timing="):
        link.under(Timing())
    with pytest.raises(ValueError, match=r"under.*once"):
        link.under().under()
    with pytest.raises(ValueError, match=r"unknown phase.*setup.*after the passes"):
        goes_into("growth", "water", outputs=NONE, at="yesterday")
    monkeypatch.setitem(
        PROCESSES, "growth", replace(PROCESSES["growth"], feeds=(link,))
    )
    with pytest.raises(ReadConditionError, match=r"no receiver.*into"):
        _provisions()
