"""The functions behind every suggested change: read an entry, write it, compare two values.

All rules that suggest a change share these functions, so a row in the rule
table cannot show how they treat an unusual entry or value. The tables below do.
"""

from __future__ import annotations

from copy import deepcopy
import datetime
from decimal import Decimal
from enum import StrEnum
from fractions import Fraction
import math
import re
from types import MappingProxyType
from zoneinfo import ZoneInfo

import numpy as np
import pytest

from supy.data_model.validation.pipeline.document import (
    ConfigPatch,
    apply_patches_in_place,
    format_path_tokens,
    is_ref_only,
    is_ref_wrapper,
    nullify_tree_in_place,
    parse_path_tokens,
    read_scalar,
    site_gridid_map,
    unwrap_entry,
)
from supy.data_model.validation.pipeline.patch_normaliser import (
    collect_nullifiable_values,
    detect_patch_conflicts,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_REF = {"desc": "survey"}
_DAY = datetime.date(2020, 1, 1)


# ---------------------------------------------------------------------------
# Entries and paths
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "entry,wrapped,ref_only,unwrapped,scalar",
    [
        (0.25, False, False, 0.25, 0.25),
        ({"value": 0.4, "ref": _REF}, True, False, 0.4, 0.4),
        (MappingProxyType({"value": 0.4, "ref": _REF}), True, False, 0.4, 0.4),
        ({"ref": _REF}, False, True, "default", "default"),
        ({}, False, False, "default", "default"),
        # A section is not a wrapper, not even one with a field named "value".
        ({"lat": 1}, False, False, {"lat": 1}, "default"),
        (
            {"value": 1, "units": "K"},
            False,
            False,
            {"value": 1, "units": "K"},
            "default",
        ),
    ],
)
def test_forms_of_an_entry(entry, wrapped, ref_only, unwrapped, scalar):
    assert is_ref_wrapper(entry) is wrapped
    assert is_ref_only(entry) is ref_only
    assert unwrap_entry(entry, "default") == unwrapped
    assert read_scalar({"key": entry}, "key", "default") == scalar


@pytest.mark.parametrize(
    "data,ids",
    [
        ({"sites": [{"gridiv": 42}, {"gridiv": {"value": 7}}]}, {0: 42, 1: 7}),
        ({"sites": ({"gridiv": 42},)}, {0: 42}),
        # A site without a usable grid id is known by its position.
        ({"sites": [{}, {"gridiv": None}, "not a site"]}, {0: 0, 1: 1, 2: 2}),
        ({"sites": "not a list"}, {}),
        ("not a mapping", {}),
    ],
)
def test_grid_ids_of_the_sites(data, ids):
    assert site_gridid_map(data) == ids


def test_path_tokens():
    for path, tokens in (
        ("sites[0].properties.lat", ["sites", 0, "properties", "lat"]),
        ("a[1][2]", ["a", 1, 2]),
    ):
        assert parse_path_tokens(path) == tokens
        assert format_path_tokens(tokens) == path
    for path in ("", "a..b", "a[0", "a[-1]", "[0].a", None):
        with pytest.raises(ValueError, match="Malformed YAML path"):
            parse_path_tokens(path)


# ---------------------------------------------------------------------------
# Writes
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "target,patch,expected",
    [
        # "set" keeps the form of an entry that exists, and wraps a new one.
        ({"a": 1}, ("a", "set", 2), {"a": 2}),
        (
            {"a": {"value": 1, "ref": _REF}},
            ("a", "set", 2),
            {"a": {"value": 2, "ref": _REF}},
        ),
        (
            {"a": MappingProxyType({"value": 1, "ref": _REF})},
            ("a", "set", 2),
            {"a": {"value": 2, "ref": _REF}},
        ),
        ({"a": {"ref": _REF}}, ("a", "set", 2), {"a": {"value": 2, "ref": _REF}}),
        ({"a": {"ref": _REF}}, ("a", "set", None), {"a": {"ref": _REF}}),
        ({}, ("a", "set", 2), {"a": {"value": 2}}),
        ({"a": None}, ("a.b.c", "set", 2), {"a": {"b": {"c": {"value": 2}}}}),
        ({"a": [{}]}, ("a[0].b.c", "set", 2), {"a": [{"b": {"c": {"value": 2}}}]}),
        ({"a": 1}, ("a", "set", {1, 2}), {"a": {1, 2}}),
        # YAML reads an anchor on a date as one object in two places.
        (
            {"a": 1, "b": _DAY, "c": _DAY},
            ("a", "set", 2),
            {"a": 2, "b": _DAY, "c": _DAY},
        ),
        ({"a": [1, {"value": 2}]}, ("a[1]", "set", 3), {"a": [1, {"value": 3}]}),
        # "delete" accepts a key that is already gone.
        ({"a": {"b": 1, "c": 2}}, ("a.b", "delete"), {"a": {"c": 2}}),
        ({"a": {}}, ("a.b", "delete"), {"a": {}}),
        # A tuple becomes a list only when something inside it is written.
        ({"a": ({"b": 1},)}, ("a[0]", "nullify_tree"), {"a": [{"b": None}]}),
        ({"a": ({},)}, ("a[0]", "nullify_tree"), {"a": ({},)}),
        ({"a": ({"b": 1},)}, ("a[0].c", "delete"), {"a": ({"b": 1},)}),
    ],
)
def test_applied_patch(target, patch, expected):
    assert apply_patches_in_place(target, [ConfigPatch(*patch)]) == expected


@pytest.mark.parametrize(
    "tree,cleared,old_values",
    [
        (3, None, {"t": 3}),
        (None, None, {}),
        ([1, None, {"x": 2}], [None, None, {"x": None}], {"t[0]": 1, "t[2].x": 2}),
        # Keys to skip are those of the tree itself, not of a mapping below it.
        (
            {"keep": 1, "x": {"keep": 2}},
            {"keep": 1, "x": {"keep": None}},
            {"t.x.keep": 2},
        ),
        # References stay, and an entry that holds nothing else is left alone.
        (
            {"x": {"value": 1, "ref": _REF}, "y": {"ref": {"ID": 1}}, "ref": {"ID": 2}},
            {
                "x": {"value": None, "ref": _REF},
                "y": {"ref": {"ID": 1}},
                "ref": {"ID": 2},
            },
            {"t.x": 1},
        ),
        # A list of values keeps its length, wrapped or not, as a tuple does.
        (
            {"value": [1, 2], "ref": _REF},
            {"value": [None, None], "ref": _REF},
            {"t": [1, 2]},
        ),
        ({"value": (1, 2)}, {"value": [None, None]}, {"t": [1, 2]}),
        ((1, 2), [None, None], {"t[0]": 1, "t[1]": 2}),
        (
            {"value": [{"value": 1, "ref": _REF}, {"ref": {"ID": 1}}]},
            {"value": [{"value": None, "ref": _REF}, {"ref": {"ID": 1}}]},
            {"t.value[0]": 1},
        ),
        # Keys a path cannot spell are still told apart and cleared.
        (
            {1: 1, "1": 2, "b.c": 3, "x[0]": 4},
            {1: None, "1": None, "b.c": None, "x[0]": None},
            {"t[1]": 1, "t.1": 2, "t['b.c']": 3, "t['x[0]']": 4},
        ),
    ],
)
def test_cleared_tree(tree, cleared, old_values):
    skip = ("keep",)
    listed = collect_nullifiable_values(tree, prefix="t", skip_keys=frozenset(skip))
    assert listed == old_values
    target = {"t": tree}
    apply_patches_in_place(target, [ConfigPatch("t", "nullify_tree", skip_keys=skip)])
    assert target == {"t": cleared}


def test_cleared_root():
    """A planner clears one value on its own, which may itself be wrapped."""
    wrapped = {"value": [1, 2], "ref": _REF}
    assert nullify_tree_in_place(wrapped) == [""]
    assert wrapped == {"value": [None, None], "ref": _REF}


@pytest.mark.parametrize(
    "target,patch,message",
    [
        ({"a": [1]}, ("a[1]", "set", 2), "Failed to apply 'set' patch at path 'a[1]'"),
        ({}, ("a.b[0]", "set", 2), "Failed to apply 'set' patch at path 'a.b[0]'"),
        ({"a": 1}, ("a.b", "set", 2), "Failed to apply 'set' patch at path 'a.b'"),
        ({}, ("a.b", "delete"), "'delete' patch at path 'a.b': parent container"),
        ({"a": [1]}, ("a[0]", "delete"), "path 'a[0]': target must be a mapping key"),
        ({}, ("a", "nullify_tree"), "Failed to apply 'nullify_tree' patch at path 'a'"),
        ({"a": [1]}, ("a[1]", "nullify_tree"), "'nullify_tree' patch at path 'a[1]'"),
        ({"a": 1}, ("a.b", "nullify_tree"), "'nullify_tree' patch at path 'a.b'"),
        ({"a": 1}, ("a", "bogus"), "Unsupported patch action 'bogus' at path 'a'"),
        ({"a": 1}, ("a..b", "set", 2), "Malformed YAML path: 'a..b'"),
    ],
)
def test_refused_patch_leaves_the_target_as_it_was(target, patch, message):
    before = deepcopy(target)
    batch = [ConfigPatch("new", "set", 1), ConfigPatch(*patch)]
    with pytest.raises(ValueError, match=re.escape(message)):
        apply_patches_in_place(target, batch)
    assert target == before


# ---------------------------------------------------------------------------
# Values: what a patch copies, and when two patches ask for the same
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    "make,change",
    [
        (lambda: [1, [2]], lambda value: value[1].append(3)),
        (lambda: {"x": [1]}, lambda value: value["x"].append(2)),
        (lambda: ([1],), lambda value: value[0].append(2)),
        (lambda: {1}, lambda value: value.add(2)),
        (lambda: slice([1], None), lambda value: value.start.append(2)),
        (lambda: bytearray(b"a"), lambda value: value.extend(b"b")),
        (lambda: np.array([1.0, 2.0]), lambda value: value.fill(3.0)),
        (
            lambda: np.array([None, [1]], dtype=object),
            lambda value: value[1].append(2),
        ),
        (
            lambda: np.array([(1, [2.0, 3.0])], dtype=[("n", "i4"), ("x", "f8", (2,))]),
            lambda value: value["x"].fill(4.0),
        ),
        # Python calls a fraction immutable, but its parts can be assigned.
        (lambda: Fraction(1, 3), lambda value: setattr(value, "_numerator", 2)),
        (
            lambda: {(Fraction(1, 3), slice(Fraction(1, 3), None)): 1},
            lambda value: setattr(next(iter(value))[0], "_numerator", 2),
        ),
    ],
)
def test_patch_keeps_its_own_copy(make, change):
    value = make()
    patch = ConfigPatch("a", "set", value)
    change(value)
    assert detect_patch_conflicts([patch, ConfigPatch("a", "set", make())]) == []


def test_patch_keeps_its_own_copy_of_the_old_value():
    old = [1]
    patch = ConfigPatch("a", "nullify_tree", old_value=old)
    old.append(2)
    assert patch.old_value == [1]


@pytest.mark.parametrize("target", [{"a": [0]}, {"a": {"value": [0]}}, {}])
def test_applied_value_is_not_the_patch_value(target):
    patch = ConfigPatch("a", "set", [1, 2])
    apply_patches_in_place(target, [patch])
    unwrap_entry(target["a"]).append(3)
    assert patch.new_value == [1, 2]


def test_patches_are_applied_in_order():
    target = {"a": [0]}
    patches = [ConfigPatch("a", "set", [1, 2]), ConfigPatch("a", "nullify_tree")]
    assert apply_patches_in_place(target, patches) == {"a": [None, None]}


def test_values_that_cannot_be_copied_faithfully():
    class ByIdentity:
        pass

    class IdentityTuple(tuple):
        __eq__ = object.__eq__
        __hash__ = object.__hash__

    with pytest.raises(TypeError, match="NumPy subclass"):
        ConfigPatch("a", "set", np.ma.array([1.0, 2.0], mask=[False, True]))
    for key in (ByIdentity(), IdentityTuple((1, 2))):
        with pytest.raises(ValueError, match="identity-based mapping key"):
            ConfigPatch("a", "set", {key: 1})
    key = object()
    assert ConfigPatch("a", "set", {key: 1}).new_value == {key: 1}


class _Letter(StrEnum):
    A = "a"


class _Label(str):
    __hash__ = str.__hash__


def _label(tag):
    text = _Label("same")
    text.tag = tag
    return text


def _in_unit(unit):
    return np.array([1], dtype=np.dtype("i4", metadata={"unit": unit}))


def _record(x, unit="m"):
    field = np.dtype("f8", metadata={"unit": unit})
    return np.array([(1, x)], dtype=[("n", "i4"), ("x", field)])


def _hour(name):
    zone = datetime.timezone(datetime.timedelta(hours=1), name)
    return datetime.datetime(2024, 1, 1, tzinfo=zone)


_NAN, _OTHER_NAN = float("nan"), float("nan")
_CLOCK_CHANGE = datetime.datetime(2024, 10, 27, 1, 30, tzinfo=ZoneInfo("Europe/London"))


@pytest.mark.parametrize(
    "left,right",
    [
        (_NAN, _OTHER_NAN),
        (complex(math.nan, 1), complex(math.nan, 1)),
        (Decimal("0.1"), Decimal("0.1")),
        (Decimal("sNaN"), Decimal("sNaN")),
        (np.datetime64("2020-01-01"), np.datetime64("2020-01-01")),
        (np.datetime64("NaT", "s"), np.datetime64("NaT", "s")),
        ({"b": 1, "a": [2]}, {"a": [2], "b": 1}),
        ({_NAN: 1}, {_OTHER_NAN: 1}),
        ({slice(_NAN, 1): 1}, {slice(_OTHER_NAN, 1): 1}),
        (slice(np.array([1, 2]), None), slice(np.array([1, 2]), None)),
        (np.array([1.0, _NAN]), np.array([1.0, _NAN])),
        (np.array([complex(math.nan, 1)]), np.array([complex(math.nan, 1)])),
        (np.array([[1], None], dtype=object), np.array([[1], None], dtype=object)),
        (_record(_NAN), _record(_NAN)),
        (_record(1.0)[0], _record(1.0)[0]),
        (_label("a"), _label("a")),
    ],
)
def test_patches_with_the_same_value_agree(left, right):
    pair = [ConfigPatch("a", "set", left), ConfigPatch("a", "set", right)]
    assert detect_patch_conflicts(pair) == []


@pytest.mark.parametrize(
    "left,right",
    [
        # Plain differences.
        (_NAN, 1.0),
        ([1, 2], [1, 3]),
        ([1], [1, 2]),
        ({1}, {1, 2}),
        ({"a": 1}, ["a"]),
        (datetime.datetime(2024, 1, 1), datetime.datetime(2024, 1, 2)),
        # Values that Python calls equal, but that differ in type or in sign.
        (1, 1.0),
        (1, True),
        ("a", _Letter.A),
        (b"a", bytearray(b"a")),
        ([1], (1,)),
        ({1}, {True}),
        ({1: 0}, {True: 0}),
        (0.0, -0.0),
        (complex(0.0, 0.0), complex(-0.0, 0.0)),
        (Decimal(0), Decimal("-0")),
        ({0.0}, {-0.0}),
        ({0.0: 1}, {-0.0: 1}),
        (slice(0.0, 1), slice(-0.0, 1)),
        (np.array([0.0]), np.array([-0.0])),
        (np.array([1]), [1]),
        # Values that only a careless comparison of NaN calls equal.
        (Decimal("NaN"), Decimal("sNaN")),
        (np.array([complex(math.nan, 1)]), np.array([complex(math.nan, 2)])),
        ({_NAN: 9, _OTHER_NAN: 2}, {_NAN: 1, _OTHER_NAN: 2}),
        # Arrays and times whose numbers agree, but not what they stand for.
        (np.array([1, 2]), np.array([[1, 2]])),
        (_in_unit("m"), _in_unit("K")),
        (_record(1.0), _record(1.0, unit="K")),
        (np.datetime64("2020-01-01", "D"), np.datetime64("2020-01-01", "s")),
        (np.timedelta64(1000, "ms"), np.timedelta64(1, "s")),
        (_CLOCK_CHANGE, _CLOCK_CHANGE.replace(fold=1)),
        (_hour("A"), _hour("B")),
        ({_hour("A"): 1}, {_hour("B"): 1}),
        # Values that differ below the surface.
        (slice(np.array([1, 2]), None), slice(np.array([1, 3]), None)),
        (np.array([1.0, _NAN]), np.array([2.0, _NAN])),
        (_record(1.0)[0], _record(2.0)[0]),
        (_label("a"), _label("b")),
    ],
)
def test_patches_with_different_values_conflict(left, right):
    pair = [ConfigPatch("a", "set", left), ConfigPatch("a", "set", right)]
    for patches in (pair, pair[::-1]):
        (conflict,) = detect_patch_conflicts(patches)
        assert conflict.reason.startswith("conflicting values")


# ---------------------------------------------------------------------------
# Two patches whose paths overlap
# ---------------------------------------------------------------------------


def _set(path, value):
    return ConfigPatch(path, "set", value)


def _clear_x(*skip):
    return ConfigPatch("x", "nullify_tree", skip_keys=skip)


@pytest.mark.parametrize(
    "target,first,second,expected",
    [
        # The same entry: the same change twice, or two different ones.
        ({"x": 1}, _set("x", 2), _set("x", 2), {"x": 2}),
        ({"x": 1}, ConfigPatch("x", "delete"), ConfigPatch("x", "delete"), {}),
        ({"x": 1}, ConfigPatch("x", "delete"), _set("x", 2), "incompatible actions"),
        (
            {"x": {"a": 1, "b": 2}},
            _clear_x("a"),
            _clear_x("a"),
            {"x": {"a": 1, "b": None}},
        ),
        ({"x": {"a": 1, "b": 2}}, _clear_x("a"), _clear_x("b"), "skip_keys"),
        # An entry and one below it.
        (
            {"x": {"a": 1}, "xy": 2},
            _clear_x(),
            _set("xy", 3),
            {"x": {"a": None}, "xy": 3},
        ),
        ({"x": {"a": 1}}, _set("x", 3), _set("x.a", 2), "ancestor 'set'"),
        ({"x": {"a": 1}}, ConfigPatch("x", "delete"), _set("x.a", 2), "'delete'"),
        ({"x": {"a": 1}}, _clear_x(), _set("x.a", 2), "ancestor nullify_tree"),
        ({"x": {"a": 1}}, _clear_x(), _set("x.a", None), {"x": {"a": None}}),
        ({"x": {"a": 1}}, _clear_x("a"), _set("x.a", 2), {"x": {"a": 2}}),
        # Clearing goes into a wrapped value, so skipping "value" protects it
        # only in a section that has a field of that name.
        (
            {"x": {"value": 1, "b": 2}},
            _clear_x("value"),
            _set("x.value", 9),
            {"x": {"value": 9, "b": None}},
        ),
        ({"x": {"value": 1}}, _clear_x("value"), _set("x.value", 9), "nullify_tree"),
        ({"x": {}}, _clear_x("value"), _set("x.value", 9), "nullify_tree"),
        ({"x": {"ref": _REF}}, _clear_x("value"), _set("x.value", 9), "nullify_tree"),
        (
            {"x": {"value": {"a": 1}}},
            _clear_x("value"),
            _set("x.value.a", 9),
            "nullify_tree",
        ),
        # Clearing leaves references alone at any depth.
        (
            {"x": {"value": 1, "ref": {"desc": "old"}}},
            _clear_x(),
            _set("x.ref.desc", "new"),
            {"x": {"value": None, "ref": {"desc": "new"}}},
        ),
        (
            {"x": {"a": [{"value": 1, "ref": {"desc": "old"}}]}},
            _clear_x(),
            _set("x.a[0].ref.desc", "new"),
            {"x": {"a": [{"value": None, "ref": {"desc": "new"}}]}},
        ),
        (
            {"x": {"value": 1, "ref": _REF}},
            _clear_x(),
            ConfigPatch("x.ref", "delete"),
            {"x": {"value": None}},
        ),
        # A bare value has no reference to leave alone.
        ({"x": 5}, _clear_x(), _set("x.ref.desc", "new"), "nullify_tree"),
        ({"x": [5]}, _clear_x(), _set("x[0].ref.desc", "new"), "nullify_tree"),
        ({"x": [5]}, _clear_x(), _set("x[1].ref.desc", "new"), "nullify_tree"),
        ({"x": {"a": 5}}, _clear_x(), _set("x.a.b.ref", "new"), "nullify_tree"),
    ],
)
def test_two_patches_in_one_batch(target, first, second, expected):
    """Patches that do not conflict give one result, whichever comes first."""
    for patches in ([first, second], [second, first]):
        conflicts = detect_patch_conflicts(patches, target=target)
        if isinstance(expected, str):
            (conflict,) = conflicts
            assert expected in conflict.reason
            assert (conflict.patch_a, conflict.patch_b) == tuple(patches)
        else:
            assert conflicts == []
            assert apply_patches_in_place(deepcopy(target), patches) == expected


def test_conflicts_when_only_the_patches_are_known():
    """Without the configuration, "value" may be the value of a wrapper."""
    clear = _clear_x("a", "value")
    for path, count in (("x.a", 0), ("x.b", 1), ("x.value", 1), ("x.b.ref.desc", 0)):
        assert len(detect_patch_conflicts([clear, _set(path, 9)])) == count, path
