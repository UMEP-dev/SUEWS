"""The exact comparison of two read conditions.

The rows compare it with a search over every configuration that can tell two
conditions apart. All limits are quarters and all options are listed, so the
multiples of 1/16 from 0 to 1 reach each case that the tests distinguish.
"""

from __future__ import annotations

import itertools
import math
import random

import pytest

from supy.data_model.validation.condition_logic import (
    Values,
    allowed_values,
    compare_conditions,
    difference,
)
from supy.data_model.validation.read_conditions import (
    ALWAYS,
    NEVER,
    Atom,
    compile_activation_graph,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

OPTION = "scheme"
OPTIONS = frozenset({1, 2, 3})
NUMBERS = ("paved", "grass")
QUARTERS = (0.0, 0.25, 0.5, 0.75, 1.0)
STEPS = tuple(step / 16 for step in range(17))


def _allowed(path, atom):
    if path == OPTION:
        return Values(OPTIONS)
    return Values(low=0.0, high=1.0)


def _option(op, *codes):
    return Atom((OPTION,), op, frozenset(codes), OPTIONS)


def _number(op, limit, *paths):
    return Atom(paths, op, limit)


def _holds(condition, values):
    def test(atom):
        found = (
            values[atom.paths[0]] if atom.domain else sum(values[p] for p in atom.paths)
        )
        return {
            "in": lambda: found in atom.operand,
            "not_in": lambda: found not in atom.operand,
            "gt": lambda: found > atom.operand,
            "lt": lambda: found < atom.operand,
        }[atom.op]()

    return any(all(map(test, way)) for way in condition)


def _by_search(first, second):
    """Return whether each condition holds somewhere without the other."""
    alone = [False, False]
    for code, *numbers in itertools.product(OPTIONS, STEPS, STEPS):
        values = {OPTION: code, **dict(zip(NUMBERS, numbers, strict=True))}
        one, two = _holds(first, values), _holds(second, values)
        alone[0] |= one and not two
        alone[1] |= two and not one
    return alone


def _random_condition(pick):
    def atom():
        if pick.random() < 0.4:
            codes = pick.sample(sorted(OPTIONS), pick.randint(1, 2))
            return _option(pick.choice(("in", "not_in")), *codes)
        paths = pick.choice((NUMBERS[:1], NUMBERS[1:], NUMBERS))
        return _number(pick.choice(("gt", "lt")), pick.choice(QUARTERS), *paths)

    return tuple(
        tuple(atom() for _ in range(pick.randint(1, 3)))
        for _ in range(pick.randint(1, 3))
    )


@pytest.mark.parametrize("seed", range(8))
def test_the_comparison_agrees_with_a_search_over_all_cases(seed):
    pick = random.Random(seed)
    seen = set()
    for _ in range(40):
        first, second = _random_condition(pick), _random_condition(pick)
        found = compare_conditions(first, second, _allowed)
        alone = _by_search(first, second)
        assert [found.first_only is not None, found.second_only is not None] == alone, (
            first,
            second,
        )
        for example, one, two in (
            (found.first_only, first, second),
            (found.second_only, second, first),
        ):
            if example is not None:
                values = {OPTION: 1, **dict.fromkeys(NUMBERS, 0.0), **example}
                assert _holds(one, values) and not _holds(two, values), example
        seen.add(found.relation)
    assert len(seen) > 2, "the random conditions are too much alike to test anything"


PRESENT = _number("gt", 0.0, "paved")


@pytest.mark.parametrize(
    ("first", "second", "relation"),
    [
        (ALWAYS, ALWAYS, "equal"),
        (NEVER, NEVER, "equal"),
        (NEVER, ALWAYS, "narrower"),
        (ALWAYS, ((PRESENT,),), "wider"),
        # Every option listed is no restriction at all.
        (((_option("in", 1, 2, 3),),), ALWAYS, "equal"),
        # Two ways that together leave nothing out.
        (((_option("in", 1),), (_option("in", 2, 3),)), ALWAYS, "equal"),
        # One area alone is part of either area.
        (
            ((PRESENT,),),
            ((PRESENT,), (_number("gt", 0.0, "grass"),)),
            "narrower",
        ),
        # Two areas are above zero together only if one of them is.
        (
            ((_number("gt", 0.0, "paved", "grass"),),),
            ((PRESENT,), (_number("gt", 0.0, "grass"),)),
            "equal",
        ),
        (((_option("in", 1),),), ((_option("in", 2),),), "other"),
    ],
)
def test_the_relation_has_the_right_name(first, second, relation):
    assert compare_conditions(first, second, _allowed).relation == relation


def test_a_limit_of_one_step_in_the_last_digit_is_a_difference():
    above = math.nextafter(0.5, 1.0)
    first, second = (
        ((_number("gt", 0.5, "paved"),),),
        ((_number("gt", above, "paved"),),),
    )
    assert compare_conditions(first, second, _allowed).relation == "wider"
    assert difference(first, second, _allowed) == {"paved": above}


def test_the_values_of_the_schema_leave_out_what_nobody_can_write():
    graph = compile_activation_graph()
    (way,) = graph.condition("model.physics.ehc_surface_coupling")
    (atom,) = way
    codes = allowed_values(graph, "model.physics.storage_heat", atom).listed
    assert codes and codes < atom.domain
    share = Atom(("sites.*.properties.land_cover.paved.sfr",), "gt", 0.0)
    area = allowed_values(graph, share.paths[0], share)
    assert (area.low, area.high) == (0.0, 1.0)
