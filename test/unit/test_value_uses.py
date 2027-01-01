"""Declared uses of values, compiled into the activation graph (gh#3510).

The models here are made up: a site with two kinds of plants, of which one may
be absent, a height that is measured or derived, and an albedo that is filled
in where it is left out and taken from the saved state where a run continues.
The last tests hold what the graph of the real configuration has to keep to.
"""

from __future__ import annotations

from dataclasses import replace
from enum import Enum
import itertools
import math
from pathlib import Path
import sys
from types import ModuleType
from typing import Any, ClassVar

from edited_sample import sample_with
from pydantic import BaseModel, Field, PrivateAttr
import pytest

from supy.data_model.core.read_when import gt, is_in, never, read_when
from supy.data_model.core.type import RefValue
from supy.data_model.core.value_use import TIME, Each, ValueUse
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    compile_activation_graph,
)
from supy.data_model.validation.saved_state import saved_facts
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
_KERNELS.logarithm = lambda height: math.log(height) + 1.0
_KERNELS.code = lambda method: method
_KERNELS.top = lambda layers: layers[-1] if layers else None
_KERNELS.of_all = lambda **_: 1.0
_KERNELS.largest = lambda heights: max(heights.values(), default=None)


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
    layers: list[float] = Field(default_factory=lambda: [1.0, 2.0])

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
            {"value": ".alb_id@configured"},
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
    files = saved_facts(saved, None)
    return RunValues(document, files=files, graph=GRAPH).outcome(f"sites[0]{address}")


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
        (ValueUse("@written", {"height": ".trees.height"}), "cannot name a result"),
        (
            ValueUse("@saved.file.name", {"height": ".trees.height"}),
            "cannot name a result",
        ),
        (ValueUse("@x", {"height": ".trees.note"}), "holds no single value"),
        (ValueUse("@x", {"height": ".trees"}), "holds no single value"),
        (ValueUse("@x", {"height": ".trees.layers"}), "holds no single value"),
        (ValueUse("@x", {"height": "@x"}), "cycle"),
        (
            ValueUse("@x", {"start": ".initial_states.evetr.alb_id"}),
            "as written, but it has a fallback",
        ),
        (
            ValueUse("@x", {"start": ".initial_states.evetr.alb_id@saved"}),
            "there is no",
        ),
        (
            ValueUse(
                "@x",
                {
                    "given": ".trees.height",
                    "fallback": ".initial_states.evetr.alb_id",
                },
                select="given",
            ),
            "as written, but it has a fallback",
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
        (ValueUse("@x", {}, select="no such"), "selects between two inputs"),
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
                {"saved": ".trees.height", "fresh": ".grass.height"},
                select="continued",
            ),
            "selects between two inputs",
        ),
        # A saved value is that of one site, and the file that of all.
        (
            ValueUse("@x", {"height": "@saved.snowalb"}, by="made_up:twice"),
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


@pytest.mark.parametrize(
    "when",
    [
        read_when(gt(".initial_states.evetr.alb_id", 0.0)),
        read_when([is_in(METHOD, "fixed"), gt(".initial_states.evetr.alb_id", 0.0)]),
    ],
)
def test_a_condition_on_a_field_with_a_fallback_is_refused(when):
    member = Each(".{each}.area", ("trees",), when=when)
    for use in (
        ValueUse("@x", {"height": ".trees.height"}, when=when),
        ValueUse("@x", {"heights": member}, by="made_up:largest"),
    ):
        with pytest.raises(ReadConditionError, match="but it has a fallback"):
            _ = _with(use).uses


def test_an_input_whose_condition_has_a_fallback_is_refused():
    class Guessed(Plant):
        value_uses: ClassVar[tuple[ValueUse, ...]] = (
            ValueUse("@best", {"given": ".guess", "fallback": ".area"}, select="given"),
            ValueUse("@x", {"depends": ".depends"}),
        )
        guess: float | None = None
        depends: float = Field(
            default=1.0, json_schema_extra={"read_when": read_when(gt(".guess", 0.0))}
        )

    class GuessedSite(Site):
        trees: Guessed = Field(default_factory=Guessed)

    with pytest.raises(ReadConditionError, match="but it has a fallback"):
        _ = _with(base=GuessedSite).uses


def test_uses_that_are_no_class_variable_are_refused():
    class Slipped(Plant):
        value_uses: tuple[Any, ...] = (ValueUse("@x", {"height": ".nope"}),)

    class SlippedSite(Site):
        trees: Slipped = Field(default_factory=Slipped)

    with pytest.raises(ReadConditionError, match="no ClassVar"):
        _ = _with(base=SlippedSite).uses


def test_a_result_declared_twice_is_refused():
    use = ValueUse("@x", {"height": ".trees.height"})
    with pytest.raises(ReadConditionError, match="declared twice"):
        _ = _with(use, use).uses
    # Once by the site, once by the plant that it holds.
    with pytest.raises(ReadConditionError, match="two classes give"):
        _ = _with(replace(use, gives=".trees@height")).uses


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


def _result(reads, document, **options):
    """Return what a calculation on the whole configuration gets for *reads*."""
    got = []
    _KERNELS.kept = lambda **values: got.append(values) or 1.0

    class Together(Root):
        value_uses: ClassVar[tuple[ValueUse, ...]] = (
            ValueUse("@x", reads, by="made_up:kept", **options),
        )

    outcome = RunValues(document, graph=_graph(Together), strict=True).outcome("@x")
    return outcome, got[0] if got else None


def test_a_use_of_the_whole_configuration_gets_a_value_of_every_site():
    reads = {
        "heights": "sites.*.trees@height",
        "areas": Each("sites.*.{each}.area", ("trees", "grass")),
        "numbers": "sites.*.gridiv",
    }
    document = _document()
    document["sites"].append({"gridiv": 7, "trees": {"area": 0.0}})
    outcome, got = _result(reads, document)
    assert got == {
        "heights": (12.0, None),  # Trees without an area have no height.
        "areas": {"trees": (0.25, 0.0), "grass": (0.75, 0.5)},
        "numbers": (1.0, 7.0),
    }
    assert outcome.state == "value"
    assert "sites[0].trees@height" in outcome.read
    document["sites"][1]["trees"] = {"area": 0.5}
    outcome, got = _result(reads, document)
    assert (outcome.blocked_by, got) == (("sites[1].trees.height",), None)


def test_a_calculation_gets_texts_and_blocks_in_a_plain_form():
    reads = {
        "note": "sites.*.trees.note@written",
        "read": "sites.*.trees.note",
        "layers": "sites.*.trees.layers@written",
        "trees": "sites.*.trees@written",
        "states": "sites.*.initial_states@written",
    }
    document = _document(trees={"note": "oak", "layers": [1, "x"], "unused": None})
    document["sites"].append({"initial_states": {}})
    _, got = _result(reads, document)
    assert got == {
        "note": ("oak", None),
        "read": ("oak", ""),  # The default, where the run reads the field.
        "layers": ((1, "x"), None),
        "trees": (("area", "height", "note", "layers"), None),
        "states": (("evetr",), ()),  # There, but empty.
    }


def test_the_saved_state_holds_nothing_for_the_layers_of_a_roof():
    fact = "sites.*@saved.roofs.0.snowfrac"

    class Layer(BaseModel):
        snowfrac: float = 0.0
        value_uses: ClassVar[tuple[ValueUse, ...]] = (
            ValueUse("@start", {"height": fact}, by="made_up:twice"),
        )

    class WithRoofs(States):
        roofs: list[Layer] = []

    class RoofSite(Site):
        initial_states: WithRoofs = Field(default_factory=WithRoofs)

    with pytest.raises(ReadConditionError, match=r"there is no .*roofs"):
        _ = _with(base=RoofSite).uses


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
    assert (found.state, found.blocked_by) == ("blocked", (METHOD,))


def test_each_site_has_its_own_inputs_and_saved_state():
    document = _document()
    second = _document(trees={"height": 20.0}, state={"alb_id": 0.2})["sites"][0]
    document["sites"].append(second | {"gridiv": 7})
    fresh = RunValues(document, graph=GRAPH)
    assert [fresh.outcome(f"sites[{i}]@mean").value for i in (0, 1)] == [6.0, 8.0]
    assert fresh.outcome("sites[1]@margin").value == pytest.approx(8.2)
    assert all(a.startswith("sites[1].") for a in fresh.outcome("sites[1]@mean").read)
    saved = {n: {"evetr": {"alb_id": alb}} for n, alb in ((1, 0.3), (7, 0.4))}
    files = saved_facts(saved, None)
    values = RunValues(document, files=files, graph=GRAPH)
    starts = [values.outcome(f"sites[{i}]{ALBEDO}@start").value for i in (0, 1)]
    assert starts == [0.3, 0.4]
    # A grid that is no whole number is not the grid before it.
    second["gridiv"] = document["sites"][1]["gridiv"] = 7.5
    values = RunValues(document, files=files, graph=GRAPH)
    assert values.outcome(f"sites[1]{ALBEDO}@start").state == "blocked"


def test_a_member_whose_condition_is_false_is_left_out():
    over_ten = read_when(gt(".{each}.height", 10.0))
    heights = Each(".{each}.height", ("trees", "grass", "evetr"), when=over_ten)
    graph = _with(ValueUse("@x", {"heights": heights}, by="made_up:largest"))

    def outcome(**plants):
        return RunValues(_document(**plants), graph=graph).outcome("sites[0]@x")

    assert outcome() == Outcome("value", 12.0, read=("sites[0].trees.height",))
    assert outcome(grass={"height": 30.0}).value == pytest.approx(30.0)
    assert outcome(grass={"height": "bad"}).blocked_by == ("sites[0].grass.height",)
    # Whether the option is right does not matter for a member that is not there.
    unread = Each(".{each}.unused", ("trees",), when=read_when(gt(".trees.area", 0.0)))
    graph = _with(ValueUse("@x", {"heights": unread}, by="made_up:largest"))
    assert outcome(trees={"area": "bad"}).state == "off"
    graph = _with(ValueUse("@x", {"heights": heights}, by="made_up:largest"))
    # With no member left the calculation gets an empty mapping.
    assert outcome(trees={"height": 1.0}).state == "off"


def test_a_member_without_a_result_is_left_out():
    """Because its calculation gives none, or because its selection finds nothing."""

    class Measured(Plant):
        value_uses: ClassVar[tuple[ValueUse, ...]] = (
            ValueUse(
                "@best", {"given": ".guess", "fallback": "@height"}, select="given"
            ),
        )
        guess: float | None = None

    class MeasuredSite(Site):
        trees: Measured = Field(default_factory=Measured)
        grass: Measured = Field(default_factory=Measured)

    def of(result):
        heights = Each(f".{{each}}@{result}", ("trees", "grass"))
        use = ValueUse("@x", {"heights": heights}, by="made_up:largest")
        return _with(use, base=MeasuredSite)

    values = RunValues(_document(), graph=of("tall"))
    assert values.outcome("sites[0]@x").read == ("sites[0].trees@tall",)
    document = _document(trees={"area": 0.0})
    found = RunValues(document, graph=of("best")).outcome("sites[0]@x")
    assert (found.value, found.read) == (4.0, ("sites[0].grass@best",))
    # A value that is given counts where the other input does not exist or is unknown.
    for area in (0.0, "bad"):
        document = _document(trees={"area": area, "guess": 9.0})
        found = RunValues(document, graph=of("best")).outcome("sites[0].trees@best")
        assert found.value == pytest.approx(9.0)


def test_a_text_has_no_value_to_use():
    assert _outcome(_document(), ".trees.note").state == "blocked"


@pytest.mark.parametrize(
    ("layers", "expected"),
    [
        ([1.0, 3], ("value", 3.0)),
        ({"value": [4.0]}, ("value", 4.0)),
        ([], ("off", None)),
        ([1.0, None], ("blocked", None)),
        ([1.0, True], ("blocked", None)),
        (["high"], ("blocked", None)),
        (5.0, ("blocked", None)),
        (None, ("blocked", None)),
    ],
)
def test_a_list_of_numbers_reaches_a_calculation_as_a_whole(layers, expected):
    graph = _with(ValueUse("@x", {"layers": ".trees.layers"}, by="made_up:top"))
    document = _document(trees={"layers": layers})
    found = RunValues(document, graph=graph).outcome("sites[0]@x")
    assert (found.state, found.value) == expected
    if found.state == "blocked":
        assert found.blocked_by == ("sites[0].trees.layers",)


def test_a_field_that_the_run_does_not_read_is_off():
    document = _document(trees={"area": 0.0})
    assert _outcome(document, ".trees.height") == Outcome("off")
    assert _outcome(document, ".trees.unused") == Outcome("off")
    assert _outcome(_document(trees={"area": "bad"}), ".trees.height").blocked_by == (
        "sites[0].trees.area",
    )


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
    # One that cannot be worked out is stopped by itself, too.
    graph = _with(ValueUse("@x", {"height": ".trees.height"}, by="made_up:logarithm"))
    found = RunValues(_document(trees={"height": -3.0}), graph=graph)
    assert found.outcome("sites[0]@x").blocked_by == ("sites[0]@x",)
    # Also where the result would be no number, such as a time.
    inputs = {"height": ".trees.height"}
    graph = _with(ValueUse("@x", inputs, by="made_up:logarithm", unit=TIME))
    found = RunValues(_document(trees={"height": -3.0}), graph=graph)
    assert found.outcome("sites[0]@x").blocked_by == ("sites[0]@x",)
    found = _outcome(_document(trees={"area": 0.0}, grass={"area": 0.0}), "@mean")
    assert (found.state, found.blocked_by) == ("blocked", ("sites[0]@mean",))


_INPUTS = {
    "value": METHOD,
    "off": ".trees@tall",
    "blocked": ".grass@height",
    "unknown": ".evetr.height",
}


@pytest.mark.parametrize("order", list(itertools.permutations(_INPUTS)))
def test_the_order_of_the_inputs_does_not_matter(order):
    """One that does not exist settles it, also where another is blocked."""
    document = _document(trees={"height": 5.0}, grass={"height": None})
    document["sites"][0]["evetr"]["area"] = "bad"  # Whether it is read is unknown.

    def outcome(names):
        reads = {name: _INPUTS[name] for name in names}
        graph = _with(ValueUse("@x", reads, by="made_up:of_all"))
        return RunValues(document, graph=graph).outcome("sites[0]@x")

    where = {"blocked": "sites[0].grass.height", "unknown": "sites[0].evetr.area"}
    assert outcome(order).state == "off"
    without = outcome([name for name in order if name != "off"])
    assert (without.state, without.blocked_by) == (
        "blocked",
        tuple(where[name] for name in order if name in where),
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


@pytest.mark.parametrize("block", [None, 3.0, [1.0], "x", {"value": {}}])
def test_a_wrong_value_or_block_does_not_select_the_fallback(block):
    wrong = [_document(state={"alb_id": "bad"}), _document(), _document()]
    wrong[1]["sites"][0]["initial_states"]["evetr"] = block
    wrong[2]["sites"][0]["initial_states"] = block
    for document in wrong:
        found = _outcome(document, f"{ALBEDO}@configured")
        assert (found.state, found.blocked_by) == ("blocked", (f"sites[0]{ALBEDO}",))


@pytest.mark.parametrize("wrong", [{"ref": {}}, {}, [0.2], {"other": 0.2}])
def test_a_value_written_in_a_wrong_form_does_not_select_the_fallback(wrong):
    found = _outcome(_document(state={"alb_id": wrong}), f"{ALBEDO}@configured")
    assert (found.state, found.blocked_by) == ("blocked", (f"sites[0]{ALBEDO}",))


def test_a_field_that_is_not_read_has_no_fallback_either():
    class Guessed(Plant):
        value_uses: ClassVar[tuple[ValueUse, ...]] = (
            ValueUse("@best", {"given": ".guess", "fallback": ".area"}, select="given"),
        )
        guess: float | None = Field(
            default=None,
            json_schema_extra={"read_when": read_when(is_in(METHOD, "variable"))},
        )

    class GuessedSite(Site):
        trees: Guessed = Field(default_factory=Guessed)

    graph = _with(base=GuessedSite)
    read = RunValues(_document(method=2), graph=graph).outcome("sites[0].trees@best")
    assert read.value == pytest.approx(0.25)
    unread = RunValues(_document(method=1), graph=graph)
    assert unread.outcome("sites[0].trees@best") == Outcome("off")


def test_only_the_values_that_cannot_be_read_leave_a_condition_open():
    both = read_when(gt([".trees.area", ".grass.area"], 0.5))
    graph = _with(ValueUse("@x", {"area": ".evetr.area"}, when=both))
    document = _document(grass={"area": "bad"})
    found = RunValues(document, graph=graph).outcome("sites[0]@x")
    assert found.blocked_by == ("sites[0].grass.area",)


def test_sites_that_are_no_list_block():
    document = _document()
    document["sites"] = {"a": document["sites"][0]}
    assert _outcome(document, "@mean").state == "blocked"


def test_a_continued_run_starts_from_the_saved_value_alone():
    document = _document(state={"alb_id": 0.2})
    saved = {1: {"evetr": {"alb_id": 0.4}}}
    # Whoever reads the field gets it: it is not for each use to ask for it.
    assert _outcome(document, ALBEDO, saved) == Outcome("value", 0.4)
    place = f"sites[0]{ALBEDO}"
    configured = f"{place}@configured"
    for result, source in (("configured", place), ("start", configured)):
        found = _outcome(document, f"{ALBEDO}@{result}", saved)
        assert found == Outcome("value", 0.4, read=(source,), passed=source)
    for held in ({}, {2: saved[1]}, {1: {}}, {1: {"evetr": {"alb_id": None}}}):
        found = _outcome(document, f"{ALBEDO}@start", held)
        assert found.blocked_by == (place,)
    document["sites"][0]["gridiv"] = "bad"
    found = _outcome(document, f"{ALBEDO}@start", saved)
    assert found.blocked_by == ("sites[0].gridiv",)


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
    # Changed in place since, which the model does not notice.
    start.alb_id = RefValue(0.3)
    start.alb_id.value = 0.5
    found = _outcome(config, f"{ALBEDO}@configured")
    assert (found.value, found.passed) == (0.5, f"sites[0]{ALBEDO}")


@pytest.mark.parametrize(
    ("written", "value"),
    [
        (2, 2),
        ("variable", 2),
        ({"value": 2}, 2),
        (Method.variable, 2),
        (True, None),
        (9, None),
    ],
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
    values = RunValues({"sites": [{}]})
    land = "sites[0].properties.land_cover"
    threshold = values.outcome(f"{land}.dectr.wet_threshold")
    assert threshold.value == pytest.approx(0.5)
    # A field that the user has to give has no default to be found.
    for left_out in ("paved.sfr", "dectr.porosity_min_deciduous"):
        path = f"{land}.{left_out}"
        assert values.outcome(path).blocked_by == (path,)
    for path in graph.nodes:
        if "*" not in path.removeprefix("sites.*"):
            values._entry(path.replace("*", "0").split("."))


@pytest.mark.parametrize(
    ("path", "written", "value"),
    [("sites[0].properties.z", -3.0, -3.0), (METHOD, ..., 2)],
)
def test_only_strict_values_leave_out_what_a_file_has_to_give_otherwise(
    path, written, value
):
    config = sample_with({path: written})
    found = RunValues(config).outcome(path)
    assert (found.state, found.value) == ("value", value)
    assert RunValues(config, strict=True).outcome(path) == Outcome(
        "blocked", blocked_by=(path,)
    )


def test_strict_values_hold_a_list_to_the_number_of_layers():
    layers = "sites[0].properties.vertical_layers"
    height, plants = f"{layers}.height", f"{layers}.veg_frac"
    edits = {
        "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
        f"{layers}.nlayer": 2,
        height: [0, 10, 20],
        plants: [0.02, 0, 0],
    }
    config = normalise_config(sample_with(edits)).data
    assert RunValues(config).outcome(plants).value == (0.02, 0, 0)
    strict = RunValues(config, strict=True)
    assert strict.outcome(height).value == (0, 10, 20)
    assert strict.outcome(plants).blocked_by == (plants,)


@pytest.mark.parametrize(
    ("trees", "found"),
    [
        (0.0, Outcome("off")),
        (0.02, "sites[0].properties.vertical_layers.veg_frac"),
        (None, "sites[0].properties.land_cover.dectr.sfr"),
    ],
)
def test_a_value_left_out_is_missing_only_where_the_run_needs_it(trees, found):
    path = "sites[0].properties.vertical_layers.veg_frac"
    edits = {
        "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
        "sites[0].properties.land_cover.evetr.sfr": 0.0,
        "sites[0].properties.land_cover.dectr.sfr": trees,
        path: None,
    }
    if isinstance(found, str):
        found = Outcome("blocked", blocked_by=(found,))
    config = normalise_config(sample_with(edits)).data
    assert RunValues(config, strict=True).outcome(path) == found


def test_what_is_written_at_a_place_can_be_asked_for():
    cover, z = "sites[0].properties.land_cover", "sites[0].properties.z"
    values = RunValues(sample_with({cover: None, z: {"value": "high"}}))
    assert values.written(z) == (None, "high")
    assert values.written(cover) == (None, None)
    assert values.written(f"{cover}.bldgs.sfr") == (cover, None)
