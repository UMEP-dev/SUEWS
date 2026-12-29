"""Declared uses of values, compiled into the activation graph (gh#3510).

The models here are made up: a site with two kinds of plants, of which one may
be absent, a height that is measured or derived, and an albedo that is filled
in where it is left out and taken from the saved state where a run continues.
No class of ``SUEWSConfig`` declares a use yet, so the last tests hold what the
real graph has to keep to once one does.
"""

from __future__ import annotations

from enum import Enum
import itertools
from pathlib import Path
import sys
from types import ModuleType
from typing import Any, ClassVar

from pydantic import BaseModel, Field, PrivateAttr
import pytest

from supy.data_model.core.read_when import gt, is_in, never, read_when
from supy.data_model.core.type import RefValue
from supy.data_model.core.value_use import Each, ValueUse
from supy.data_model.validation.read_conditions import (
    NEVER,
    ReadConditionError,
    compile_activation_graph,
)
from supy.data_model.validation.value_uses import Outcome, RunValues

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_RULES = "supy.data_model.validation.rules"
_KERNELS = ModuleType(f"{_RULES}.made_up")
_KERNELS.mean = lambda areas, heights: (
    sum(areas[n] * h for n, h in heights.items()) / sum(areas.values())
)
_KERNELS.margin = lambda mean, start: mean + start
_KERNELS.above_ten = lambda height: height if height > 10.0 else None
_KERNELS.twice = lambda height: 2.0 * height
_KERNELS.no_number = lambda height: float("nan")
_KERNELS.code = lambda method: method
_KERNELS.of_three = lambda **_: 1.0


@pytest.fixture(autouse=True)
def _made_up_kernels(monkeypatch):
    monkeypatch.setitem(sys.modules, _KERNELS.__name__, _KERNELS)


class Method(Enum):
    """How the height is known. The codes and names are those of a real option."""

    fixed = 1
    variable = 2


class Physics(BaseModel):
    roughness_length_momentum: Method = Method.fixed
    detailed: bool = False


class Model(BaseModel):
    physics: Physics = Field(default_factory=Physics)


METHOD = "model.physics.roughness_length_momentum"
DETAILED = "model.physics.detailed"
TREES, GRASS = "sites.*.trees", "sites.*.grass"


class Plant(BaseModel):
    area: float = 0.5
    height: float | None = Field(
        default=None, json_schema_extra={"read_when": read_when(gt(".area", 0.0))}
    )
    unused: float = Field(default=1.0, json_schema_extra={"read_when": never()})
    note: str = ""

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse("@height", {"height": ".height"}),
        ValueUse("@tall", {"height": "@height"}, by="made_up:above_ten"),
    )


class Start(BaseModel):
    alb_id: RefValue[float] | float | None = None
    _derived_alb_id: tuple[float, bool] | None = PrivateAttr(default=None)

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            ".alb_id@fallback",
            {"height": "sites.*.{name}.height"},
            by="made_up:twice",
        ),
        ValueUse(
            ".alb_id@configured",
            {"given": ".alb_id", "fallback": ".alb_id@fallback"},
            select="given",
        ),
        ValueUse(
            ".alb_id@start",
            {"saved": ".alb_id@saved", "fresh": ".alb_id@configured"},
            select="continued",
        ),
    )


class States(BaseModel):
    evetr: Start = Field(default_factory=Start)


class Site(BaseModel):
    gridiv: int = 1
    trees: Plant = Field(default_factory=lambda: Plant(area=0.25))
    grass: Plant = Field(default_factory=Plant)
    evetr: Plant = Field(default_factory=Plant)
    initial_states: States = Field(default_factory=States)

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@mean",
            {
                "areas": Each(".{each}.area", ("trees", "grass")),
                "heights": Each(".{each}@height", ("trees", "grass")),
            },
            by="made_up:mean",
            when=read_when(is_in(METHOD, "variable")),
        ),
        ValueUse(
            "@margin",
            {"mean": "@mean", "start": ".initial_states.evetr.alb_id@start"},
            by="made_up:margin",
        ),
    )


class Root(BaseModel):
    model: Model = Field(default_factory=Model)
    sites: list[Site] = Field(default_factory=lambda: [Site()])


def _graph(root=Root):
    return compile_activation_graph.__wrapped__(root)


GRAPH = _graph()


def _document(*, method: Any = 2, state=None, **plants):
    site = {
        "trees": {"area": 0.25, "height": 12.0},
        "grass": {"area": 0.75, "height": 4.0},
        "evetr": {"area": 1.0, "height": 3.0},
        "initial_states": {"evetr": state or {}},
    }
    for name, changed in plants.items():
        site[name] |= changed
    return {
        "model": {"physics": {"roughness_length_momentum": method}},
        "sites": [site],
    }


def _outcome(document, address, saved=None):
    return RunValues(document, saved, graph=GRAPH).outcome(f"sites[0]{address}")


# --- the declarations --------------------------------------------------------


def test_the_graph_holds_the_uses_at_every_place_of_the_class():
    plants = {
        f"sites.*.{p}@{r}"
        for p in ("trees", "grass", "evetr")
        for r in ("height", "tall")
    }
    start = {
        f"sites.*.initial_states.evetr.alb_id@{r}"
        for r in ("fallback", "configured", "start")
    }
    assert set(GRAPH.uses) == plants | start | {"sites.*@mean", "sites.*@margin"}


def test_a_use_takes_place_only_where_its_inputs_exist():
    """The conditions of the inputs are added; those of a group stay with the member."""
    assert GRAPH.uses[f"{TREES}@tall"].condition == GRAPH.condition(f"{TREES}.height")
    mean = GRAPH.uses["sites.*@mean"]
    assert GRAPH.uses["sites.*@margin"].condition == mean.condition
    assert {atom.paths for way in mean.condition for atom in way} == {(METHOD,)}
    of = {r.address: r.condition for r in mean.reads if r.argument == "heights"}
    assert of[f"{TREES}@height"] == GRAPH.condition(f"{TREES}.height")


def _with(*uses, base=Site):
    """Return a graph in which the class of a site declares *uses* as well."""

    class Changed(base):
        value_uses: ClassVar[tuple[ValueUse, ...]] = uses

    class ChangedRoot(BaseModel):
        model: Model = Field(default_factory=Model)
        sites: list[Changed] = []

    return _graph(ChangedRoot)


@pytest.mark.parametrize(
    ("use", "message"),
    [
        (ValueUse("@x", {"height": ".trees.heigth"}), "there is no"),
        (ValueUse("@x", {"height": ".trees@heigth"}), "there is no"),
        (ValueUse("@x", {"height": "sites.*.{nmae}.height"}), "there is no"),
        (ValueUse(".gone@x", {"height": ".trees.height"}), "there is no"),
        (ValueUse("x", {"height": ".trees.height"}), "cannot name a result"),
        (ValueUse("@saved", {"height": ".trees.height"}), "cannot name a result"),
        (ValueUse("@x", {"height": ".trees.note"}), "holds no single value"),
        (ValueUse("@x", {"height": ".trees"}), "holds no single value"),
        (ValueUse("@x", {"height": "@x"}), "cycle"),
        (
            ValueUse("@x", {"start": ".initial_states.evetr.alb_id"}),
            "as written, but it has a fallback",
        ),
        (
            ValueUse("@x", {"start": ".initial_states.evetr.alb_id@saved"}),
            "cannot be",
        ),
        (
            ValueUse("@x", {"a": ".trees.height", "b": ".grass.height"}),
            "passes on one input only",
        ),
        (ValueUse("@x", {"a": Each(".{each}.area", ("trees",))}), "one input only"),
        (
            ValueUse("@x", {"height": ".trees.height"}, by="made_up:none"),
            "there is no calculation",
        ),
        (
            ValueUse("@x", {"depth": ".trees.height"}, by="made_up:twice"),
            "missing a required argument|unexpected keyword",
        ),
        (
            ValueUse("@x", {"given": ".trees.height"}, select="given"),
            "selects between two inputs",
        ),
        (
            ValueUse(
                "@x",
                {"given": ".trees@height", "fallback": "@mean"},
                select="given",
            ),
            "cannot be",
        ),
        (
            ValueUse(
                "@x",
                {"saved": ".trees.height@saved", "fresh": ".trees.height"},
                select="continued",
            ),
            "there is no",
        ),
        (
            ValueUse("@x", {"height": ".trees.height"}, when=read_when(gt(".no", 0.0))),
            "the schema does not have",
        ),
    ],
)
def test_a_wrong_declaration_is_refused(use, message):
    graph = _with(use)
    with pytest.raises(ReadConditionError, match=message):
        _ = graph.uses


def test_a_result_declared_twice_is_refused():
    graph = _with(*[ValueUse("@x", {"height": ".trees.height"})] * 2)
    with pytest.raises(ReadConditionError, match="declared twice"):
        _ = graph.uses


@pytest.mark.parametrize(
    "use",
    [
        ValueUse("@x", {"height": "sites.*.trees.height"}),
        ValueUse("@x", {"d": DETAILED}, when=read_when(gt("sites.*.gridiv", 0.0))),
    ],
)
def test_an_index_that_the_use_does_not_have_is_refused(use):
    class Changed(Root):
        value_uses: ClassVar[tuple[ValueUse, ...]] = (use,)

    with pytest.raises(ReadConditionError, match="an index more"):
        _ = _graph(Changed).uses


def test_a_subclass_may_replace_an_inherited_use():
    graph = _with(ValueUse("@mean", {"height": ".trees.height"}))
    assert [r.address for r in graph.uses["sites.*@mean"].reads] == [f"{TREES}.height"]
    assert "sites.*@margin" in graph.uses


# --- what a use gives --------------------------------------------------------


def test_each_use_reads_its_own_inputs_only():
    document = _document()
    assert _outcome(document, "@mean") == Outcome(
        "value",
        6.0,
        read=(
            "sites[0].trees.area",
            "sites[0].grass.area",
            "sites[0].trees@height",
            "sites[0].grass@height",
        ),
    )
    assert _outcome(document, ".trees@tall") == Outcome(
        "value", 12.0, read=("sites[0].trees@height",)
    )


def test_changing_one_use_leaves_the_others_alone():
    changed = _with(
        ValueUse(
            "@mean",
            {
                "areas": Each(".{each}.area", ("trees",)),
                "heights": Each(".{each}@height", ("trees",)),
            },
            by="made_up:mean",
        )
    )
    differ = {a for a in GRAPH.uses if GRAPH.uses[a].reads != changed.uses[a].reads}
    assert differ == {"sites.*@mean"}


def test_value_off_and_blocked_are_told_apart():
    assert _outcome(_document(), "@mean").state == "value"
    # Switched off by the option: nothing is read, however wrong it is.
    off = _outcome(_document(method=1, trees={"height": "tall"}), "@mean")
    assert off == Outcome("off")
    # An input is missing, or cannot be read.
    for height in (None, "tall", {"value": None}, float("nan"), [1.0], {"ref": {}}):
        found = _outcome(_document(trees={"height": height}), "@mean")
        assert (found.state, found.blocked_by) == (
            "blocked",
            ("sites[0].trees.height",),
        )
    # The option itself cannot be read.
    found = _outcome(_document(method="no such"), "@mean")
    assert found == Outcome("blocked", blocked_by=(METHOD,))


def test_a_member_that_is_not_there_is_left_out():
    document = _document(trees={"area": 0.0, "height": None})
    found = _outcome(document, "@mean")
    assert (found.state, found.value) == ("value", 4.0)
    assert "sites[0].trees@height" not in found.read
    assert _outcome(document, ".trees@height").state == "off"
    # Whether it is there is unknown.
    found = _outcome(_document(trees={"area": "bad"}), "@mean")
    assert found.blocked_by == ("sites[0].trees.area",)


def test_a_calculation_without_a_result_is_off_and_one_without_a_number_blocked():
    assert _outcome(_document(), ".grass@tall").state == "off"
    graph = _with(ValueUse("@x", {"height": ".trees.height"}, by="made_up:no_number"))
    found = RunValues(_document(), graph=graph).outcome("sites[0]@x")
    assert (found.state, found.blocked_by) == ("blocked", ("sites[0]@x",))


_INPUTS = {
    "value": ".evetr@height",
    "off": ".trees@tall",
    "blocked": ".grass@height",
}


@pytest.mark.parametrize("order", list(itertools.permutations(_INPUTS)))
def test_the_order_of_the_inputs_does_not_matter(order):
    """One that does not exist settles it, also where another is blocked."""
    document = _document(trees={"height": 5.0}, grass={"height": None})

    def outcome(names):
        reads = {name: _INPUTS[name] for name in names}
        graph = _with(ValueUse("@x", reads, by="made_up:of_three"))
        return RunValues(document, graph=graph).outcome("sites[0]@x")

    assert outcome(order).state == "off"
    without = outcome([name for name in order if name != "off"])
    assert (without.state, without.blocked_by) == (
        "blocked",
        ("sites[0].grass.height",),
    )


# --- a value given, filled in or saved ----------------------------------------

ALBEDO = ".initial_states.evetr.alb_id"


@pytest.mark.parametrize("state", [{}, {"alb_id": None}, {"alb_id": {"value": None}}])
def test_a_field_left_empty_takes_its_fallback(state):
    found = _outcome(_document(state=state), f"{ALBEDO}@configured")
    assert (found.value, found.passed) == (6.0, f"sites[0]{ALBEDO}@fallback")


@pytest.mark.parametrize("given", [0.2, "0.2", {"value": 0.2, "ref": None}])
def test_a_field_given_is_taken_whatever_the_fallback_needs(given):
    document = _document(state={"alb_id": given}, evetr={"height": None})
    found = _outcome(document, f"{ALBEDO}@start")
    assert (found.value, found.passed) == (0.2, f"sites[0]{ALBEDO}@configured")


def test_a_wrong_value_does_not_select_the_fallback():
    found = _outcome(_document(state={"alb_id": "bad"}), f"{ALBEDO}@configured")
    assert (found.state, found.blocked_by) == ("blocked", (f"sites[0]{ALBEDO}",))


def test_a_continued_run_starts_from_the_saved_value_alone():
    document = _document(state={"alb_id": 0.2})
    saved = {1: {"evetr": {"alb_id": 0.4}}}
    found = _outcome(document, f"{ALBEDO}@start", saved)
    assert found == Outcome(
        "value",
        0.4,
        read=(f"sites[0]{ALBEDO}@saved",),
        passed=f"sites[0]{ALBEDO}@saved",
    )
    for held in ({}, {2: saved[1]}, {1: {}}, {1: {"evetr": {"alb_id": None}}}):
        found = _outcome(document, f"{ALBEDO}@start", held)
        assert found.blocked_by == (f"sites[0]{ALBEDO}@saved",)


# --- a loaded model and a document -------------------------------------------


def test_a_loaded_model_gives_what_its_document_gives():
    for method, area in itertools.product((1, 2), (0.0, 0.25)):
        document = _document(method=method, trees={"area": area})
        loaded = RunValues(Root.model_validate(document), graph=GRAPH)
        written = RunValues(document, graph=GRAPH)
        for pattern in GRAPH.uses:
            address = pattern.replace("*", "0")
            assert loaded.outcome(address) == written.outcome(address), address


def test_what_is_left_out_has_the_default_of_the_block_around_it():
    """``trees`` is a quarter of the site by default, other plants half of it."""
    for config in ({}, {"sites": [{}]}, {"sites": [{"grass": {}}]}, Root()):
        values = RunValues(config, graph=GRAPH)
        assert values.outcome("sites[0].trees.area").value == pytest.approx(0.25)
        assert values.outcome("sites[0].grass.area").value == pytest.approx(0.5)
        assert values.outcome(METHOD).value == Method.fixed.value


@pytest.mark.parametrize("block", [None, 3.0, [1.0], {"value": {"area": 0.5}}])
def test_a_block_written_as_something_else_blocks(block):
    document = _document()
    document["sites"][0]["trees"] = block
    found = _outcome(document, "@mean")
    assert (found.state, found.blocked_by) == ("blocked", ("sites[0].trees.area",))


def test_what_loading_filled_in_counts_as_the_fallback():
    config = Root.model_validate(_document())
    start = config.sites[0].initial_states.evetr
    start.alb_id, start._derived_alb_id = 0.3, (0.3, False)
    found = _outcome(config, f"{ALBEDO}@configured")
    assert (found.value, found.passed) == (0.3, f"sites[0]{ALBEDO}@fallback")


@pytest.mark.parametrize(
    ("written", "value"),
    [(2, 2), ("variable", 2), ({"value": 2}, 2), (Method.variable, 2), (True, None)],
)
def test_an_option_reaches_a_calculation_as_its_code(written, value):
    graph = _with(ValueUse("@x", {"method": METHOD}, by="made_up:code"))
    found = RunValues(_document(method=written), graph=graph).outcome("sites[0]@x")
    assert found.value == value


# --- the graph of the real configuration --------------------------------------


def _names_nothing(pointer: str) -> bool:
    path, _, name = pointer.partition(":")
    source = Path(__file__).parents[2] / path
    return not (
        name and source.is_file() and name in source.read_text(encoding="utf-8")
    )


def test_every_pointer_to_the_source_names_something_there():
    source = "src/suews/src/suews_phys_resist.f95"
    assert not _names_nothing(f"{source}:SUEWS_cal_RoughnessParameters")
    for wrong in (source, f"{source}:no_such_name", "src/no_such.f95:x"):
        assert _names_nothing(wrong)
    uses = compile_activation_graph().uses.values()
    assert [
        use.declared.at
        for use in uses
        if use.declared.at and _names_nothing(use.declared.at)
    ] == []


def test_every_field_of_the_real_schema_can_be_looked_up():
    """The defaults of blocks left out are found, whatever the class of the block."""
    graph = compile_activation_graph()
    assert graph.root is not None and NEVER not in {
        u.condition for u in graph.uses.values()
    }
    values = RunValues({"sites": [{}]})
    fraction = values.outcome("sites[0].properties.land_cover.paved.sfr")
    assert fraction.value == pytest.approx(1.0 / 7.0)
    for path in graph.nodes:
        if "*" not in path.removeprefix("sites.*"):
            values._entry(path.replace("*", "0").split("."))
