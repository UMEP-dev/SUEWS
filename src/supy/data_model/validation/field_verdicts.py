"""Judge every field of a configuration by what the field itself says.

A field declares its type and limits, ``read_when`` and ``required_when``. That
is enough to say, for any field and without a check of its own, whether a value
has to be given here and whether the one given can be used:

- ``missing``: the run needs a value and gets none. A field that is left out
  takes the default of the model; one that is set to null has no value.
- ``refused``: the model does not take the value (type, limits, checks on the
  block), or the run would read a number that is not finite.
- ``held``: there is no value, and whether the run needs one depends on a value
  that cannot be used. Where that value is missing, only its own verdict is given.

A block that holds nothing is one gap, not one for every field in it: the
verdict names the outermost such block and lists the fields that the run needs.

Relations between fields are judged by ``expectations``. A list of numbers is one
value. Of a daily profile only an entry that is not a finite number is refused here;
how many entries it needs is a relation. The fields that describe the file and not
the run, its name, description and version, are not judged.

A run that continues from a saved state starts from the values in it, so one that is
not a number is refused as well. Such a verdict names the saved value in ``source``.
"""

from __future__ import annotations

from collections.abc import Iterable, Iterator, Mapping
from dataclasses import dataclass
from functools import cache, lru_cache
import math
import re
from typing import TYPE_CHECKING, Any, Literal

from pydantic import BaseModel

from ..core.model import REQUIRED_PHYSICS_OPTIONS
from ..core.physics_stebbs import REQUIRED_STEBBS_SWITCHES
from ..core.type import RefValue
from ..core.value_use import SAVED
from .expectations import (
    _holds_no_number,
    _is_empty,
    _needed as _when_needed,
    held_by_model,
    is_list,
)
from .read_conditions import _parse_path, _sources_of, holds_model_list
from .source_values import REFUSED, _default, _read_alone
from .value_uses import _OMITTED, _at, _label, takes_wrapper

if TYPE_CHECKING:
    from .expectations import _UsableValues
    from .read_conditions import FieldNode

__all__ = ["FieldVerdict", "judge_fields"]


@dataclass(frozen=True)
class FieldVerdict:
    """A field or block that is not in order at one place of a configuration.

    ``fields`` lists what the run needs from a missing block, and ``held_by``
    the values that leave open whether it needs a missing field. ``source`` is the
    saved value that is meant, if it is not the one in the configuration.
    """

    path: str
    pattern: str
    state: Literal["missing", "refused", "held"]
    fields: tuple[str, ...] = ()
    held_by: tuple[str, ...] = ()
    source: str | None = None


@cache
def _takes_null(owner: type[BaseModel], name: str) -> bool:
    return _read_alone(owner, name, None) is not REFUSED


#: The choice of a scheme has to be made in the file, not by a default.
_WRITTEN = frozenset({
    *(f"model.physics.{option}" for option in REQUIRED_PHYSICS_OPTIONS),
    *(f"model.physics.stebbs.{option}" for option in REQUIRED_STEBBS_SWITCHES),
})


_DESCRIBES_THE_FILE = frozenset({"name", "schema_version", "description"})


def _is_finite_number(raw: Any) -> bool:
    """Return whether *raw* is a finite number, or the text of one."""
    if isinstance(raw, int):
        return True  # It may be too large for a float.
    try:
        return isinstance(raw, (float, str)) and math.isfinite(float(raw))
    except ValueError:
        return False


def _inside(entry: Any, path: str) -> Any:
    """Return what *entry* holds at *path*, None where a block on the way is empty."""
    for name in path.split("."):
        entry = getattr(entry, name, None)
    return entry


class _Fields:
    """The verdicts on the fields of one configuration."""

    def __init__(self, values: _UsableValues, only: tuple[str, ...] | None = None):
        self.values, self.nodes = values, values.graph.nodes
        self.found: dict[str, FieldVerdict] = {}
        #: Fields that may be left out together: a relation says when.
        self.related = frozenset(
            field
            for relation in values.graph.expectations.values()
            if relation.declared.op in {"given", "given with"}
            for field in relation.reads
        )
        for pattern in _WRITTEN if only is None else self._chosen_for(only):
            for indices in values.places(pattern):
                if self._to_be_written(self.nodes[pattern], indices):
                    # What depends on the choice is open until it is made.
                    values.refuse(_label(_at(pattern, indices).split(".")))

    def _chosen_for(self, only: tuple[str, ...]) -> frozenset[str]:
        """Return the choices of a scheme that the fields *only* depend on."""
        nodes = [self.nodes[pattern] for pattern in only]
        return _WRITTEN & {
            source
            for node in nodes
            for condition in (node.condition, node.presence_condition)
            for source in _sources_of(condition)
        }

    def _block_fault(self, pattern: str, indices: list[str]) -> str | None:
        """Return the block around *pattern* that is no block, if there is one.

        Empty for one in a form that the model turns into a block, such as the
        degree days as a list: then the model judges it as a whole.
        """
        parts = pattern.split(".")
        for depth in range(1, len(parts)):
            block = ".".join(parts[:depth])
            held = self.values._walk(_at(block, indices).split("."))
            if held is _OMITTED or held is None:
                return None
            if block not in self.nodes:  # an entry of a list, or of a list in it
                kind = (list, tuple) if parts[depth] == "*" else (Mapping, BaseModel)
                if not isinstance(held, kind):
                    return block
                continue
            holder = self.nodes[block]
            is_list = holds_model_list(
                holder.owner.model_fields[holder.name].annotation
            )
            if not isinstance(held, (list, tuple) if is_list else (Mapping, BaseModel)):
                fault = _read_alone(holder.owner, holder.name, held) is REFUSED
                return block if fault else ""
        return None

    def _entry(self, node: FieldNode, indices: list[str]) -> Any:
        """Return what the model holds for the field, before it is judged."""
        entry = self.values._walk(_at(node.path, indices).split("."))
        if entry is not _OMITTED:
            return entry
        block = node.parent
        while block:
            held = self.values._walk(_at(block, indices).split("."))
            holder = self.nodes[block]
            if held is _OMITTED and _default(holder.owner, holder.name) is None:
                return None  # The model leaves the whole block out.
            block = holder.parent
        return self.values._filled_in(_at(node.path, indices).split("."), node)

    def _needed(
        self, node: FieldNode, indices: list[str]
    ) -> tuple[bool | None, tuple[str, ...]]:
        segments = _at(node.path, indices).split(".")
        needed, open_ = self.values._holds(node.presence_condition, segments)
        info = node.owner.model_fields[node.name]
        if (
            needed is not False
            or not info.is_required()
            or _takes_null(node.owner, node.name)
        ):
            return needed, open_
        # The type wants a value; that matters where the run reads it.
        return self.values._holds(node.condition, segments)

    def judge(self, pattern: str, indices: list[str]) -> None:
        """Judge the field, or the list of blocks, at one place."""
        node = self.nodes[pattern]
        path = _label(_at(pattern, indices).split("."))
        if (block := self._block_fault(pattern, indices)) is not None:
            if not block:
                return
            path = _label(_at(block, indices).split("."))
            self.found[path] = FieldVerdict(path, block, "refused")
            return
        entry = self._entry(node, indices)
        if self._default_lacks(pattern, indices):
            # A list left out stands for entries that lack what the run needs.
            self.found[path] = FieldVerdict(path, pattern, "missing")
            return
        if _is_empty(entry) or self._to_be_written(node, indices):
            needed, open_ = self._needed(node, indices)
            if (
                self._worked_out(pattern, indices)
                or pattern in self.related
                or self._replaced(pattern, indices)
            ):
                needed = False
            if needed:
                self.found[path] = FieldVerdict(path, pattern, "missing")
            elif self._null_refused(node, indices):
                self.found[path] = FieldVerdict(path, pattern, "refused")
            elif needed is None:
                self.found[path] = FieldVerdict(path, pattern, "held", held_by=open_)
            return
        segments = _at(pattern, indices).split(".")
        if pattern not in self.values.graph.value_fields:
            # A list of blocks that is no list.
            if (
                _read_alone(node.owner, node.name, entry) is REFUSED
                and self.values._holds(node.condition, segments)[0] is not False
            ):
                self.found[path] = FieldVerdict(path, pattern, "refused")
            return
        raw = entry.value if isinstance(entry, RefValue) else entry
        if takes_wrapper(node.owner, node.name) and isinstance(raw, Mapping):
            raw = raw.get("value", raw)
        if is_list(node.owner, node.name):
            held = held_by_model(node, raw)
            refused = held is REFUSED or _holds_no_number(held)
        else:
            self.values._written(segments, pattern)
            refused = path in self.values.refused
        # A number out of range does no harm where the run does not need it. Text or
        # NaN does wherever it is read: NaN spreads through a mean over all surfaces.
        condition = node.condition
        if _is_finite_number(raw):
            condition = _when_needed(self.values.graph, pattern)
        if refused and self.values._holds(condition, segments)[0] is not False:
            self.found[path] = FieldVerdict(path, pattern, "refused")

    def judge_entries(self, pattern: str, indices: list[str]) -> None:
        """Judge whether the entries of a list of lists are lists themselves."""
        inner = f"{pattern}.*"
        if not any(p.startswith(f"{inner}.*") for p in self.values.graph.value_fields):
            return
        segments = _at(pattern, indices).split(".")
        if self.values._holds(self.nodes[pattern].condition, segments)[0] is False:
            return
        for n, entry in enumerate(self.values._walk(segments)):
            if not isinstance(entry, (list, tuple)):
                path = _label([*segments, str(n)])
                self.found[path] = FieldVerdict(path, inner, "refused")

    def _default_lacks(self, pattern: str, indices: list[str]) -> bool:
        """Return whether the default entries of a list left out lack a value."""
        node = self.nodes[pattern]
        written = self.values._walk(_at(pattern, indices).split("."))
        entries = _default(node.owner, node.name) if written is _OMITTED else None
        if not isinstance(entries, (list, tuple)):
            return False
        inside = f"{pattern}.*."
        for path in self.values.graph.value_fields:
            if not path.startswith(inside) or path in self.related:
                continue
            for n, entry in enumerate(entries):
                here = [*indices, str(n)]
                if (
                    _is_empty(_inside(entry, path[len(inside) :]))
                    and self._needed(self.nodes[path], here)[0]
                    and not self._replaced(path, here)
                ):
                    return True
        return False

    def _worked_out(self, pattern: str, indices: list[str]) -> bool:
        """Return whether the run calculates the field left out.

        Not where the calculation lacks a value that nothing else asks for:
        then nobody would say that the field is missing.
        """
        address = f"{pattern}@configured"
        if address not in self.values.graph.uses:
            return False
        lacks = self.values.outcome(_label(_at(address, indices).split("."))).blocked_by
        return not lacks or not all(map(self._rightly_empty, lacks))

    def _rightly_empty(self, path: str) -> bool:
        """Return whether the field at *path* is left empty, and rightly so."""
        node = self.nodes.get(re.sub(r"\[\d+\]", ".*", path))
        if node is None:
            return False
        indices = re.findall(r"\[(\d+)\]", path)
        return (
            _is_empty(self._entry(node, indices))
            and self._needed(node, indices)[0] is False
            and not self._null_refused(node, indices)
        )

    def _replaced(self, pattern: str, indices: list[str]) -> bool:
        """Return whether the run takes the field from elsewhere, or is meant to."""
        return any(
            self.values.outcome(_label(_at(address, indices).split("."))).state != "off"
            for address, use in self.values.graph.uses.items()
            if pattern in use.replaces
        )

    def _to_be_written(self, node: FieldNode, indices: list[str]) -> bool:
        """Return whether a physics option is left out: its default is not taken."""
        return node.path in _WRITTEN and (
            self.values._walk(_at(node.path, indices).split(".")) is _OMITTED
        )

    def _null_refused(self, node: FieldNode, indices: list[str]) -> bool:
        """Return whether null is written for a value that is read and never null."""
        entry = self.values._walk(_at(node.path, indices).split("."))
        if entry is _OMITTED or (
            node.parent
            and self.values._walk(_at(node.parent, indices).split(".")) is None
        ):
            return False
        segments = _at(node.path, indices).split(".")
        return (
            _read_alone(node.owner, node.name, entry) is REFUSED
            and self.values._holds(node.condition, segments)[0] is not False
        )

    def judge_saved(self) -> None:
        """Judge the values that a continued run takes from the saved state."""
        values = self.values
        gone: set[str] = set()
        for address in values.graph.uses:
            pattern, _, result = address.partition("@")
            if result != "start":
                continue
            node = self.nodes[pattern]
            for indices in values.places(pattern):
                segments = _at(pattern, indices).split(".")
                source = f"{_label(segments)}@{SAVED}"
                if (
                    values.outcome(source).state == "value"
                    or values._holds(node.condition, segments)[0] is False
                ):
                    continue
                if not values.has_saved(indices[0]):
                    gone.add(indices[0])  # Nothing is known of the whole site.
                    continue
                path = _label(segments)
                self.found[source] = FieldVerdict(
                    path, pattern, "refused", source=source
                )
        for site in sorted(gone):
            block = "sites.*.initial_states"
            path = _label(_at(block, [site]).split("."))
            self.found[f"{path}@{SAVED}"] = FieldVerdict(
                path, block, "missing", source=f"{path}@{SAVED}"
            )

    def has_block(self, path: str) -> bool:
        """Return whether the block around the field at *path* is written."""
        held = self.values._walk(_parse_path(path)[0][:-1])
        return held is not None and held is not _OMITTED

    def _outermost(self, verdict: FieldVerdict) -> tuple[str, str]:
        """Return the outermost empty block around a missing field, or the field."""
        indices = re.findall(r"\[(\d+)\]", verdict.path)
        parts = verdict.pattern.split(".")
        for depth in range(1, len(parts)):
            block = ".".join(parts[:depth])
            place = _at(block, indices).split(".")
            if _is_empty(self.values._walk(place)):
                return _label(place), block
        return verdict.path, verdict.pattern

    def gathered(self) -> Iterator[FieldVerdict]:
        """Yield the verdicts, those on the fields of an empty block as one."""
        blocks: dict[str, tuple[str, list[str]]] = {}
        for found in self.found.values():
            if found.state == "missing" and not found.source:
                path, pattern = self._outermost(found)
                blocks.setdefault(path, (pattern, []))[1].append(found.path)

        def within(path: str) -> bool:
            return any(path == b or path.startswith((f"{b}.", f"{b}[")) for b in blocks)

        for found in self.found.values():
            if found.state == "refused" or found.source:
                yield found
            elif found.state == "held" and not (
                within(found.path) or all(map(within, found.held_by))
            ):
                yield found
        for path, (pattern, fields) in blocks.items():
            inside = () if fields == [path] else tuple(fields)
            yield FieldVerdict(path, pattern, "missing", inside)


def judge_fields(
    values: _UsableValues, only: tuple[str, ...] | None = None
) -> tuple[FieldVerdict, ...]:
    """Return a verdict for every field or block that is not in order.

    With *only*, for these fields alone; one without a value counts where the
    block around it is there.
    """
    graph = values.graph
    if only is not None:
        some = _Fields(values, only)
        for pattern in only:
            for indices in values.places(pattern):
                some.judge(pattern, indices)
        return tuple(
            found
            for found in some.found.values()
            if found.state != "missing" or some.has_block(found.path)
        )
    fields = _Fields(values)
    lists = _lists(graph)
    for pattern in (*lists, *graph.value_fields):
        if pattern in _DESCRIBES_THE_FILE:
            continue
        for indices in values.places(pattern):
            if pattern in lists and values._count(_at(pattern, indices)):
                fields.judge_entries(pattern, indices)
                continue  # The blocks in it are judged one by one.
            fields.judge(pattern, indices)
    if values.saved is not None:
        fields.judge_saved()
    return tuple(fields.gathered())


@lru_cache(maxsize=2)
def _lists_of(patterns: tuple[str, ...], nodes: frozenset[str]) -> tuple[str, ...]:
    return tuple(
        dict.fromkeys(
            pattern[:cut]
            for pattern in patterns
            for cut in _cuts(pattern)
            if pattern[:cut] in nodes
        )
    )


def _cuts(pattern: str) -> Iterable[int]:
    start = pattern.find(".*")
    while start != -1:
        yield start
        start = pattern.find(".*", start + 1)


def _lists(graph: Any) -> tuple[str, ...]:
    """Return the lists of blocks, outer ones first."""
    return _lists_of(graph.value_fields, frozenset(graph.nodes))
