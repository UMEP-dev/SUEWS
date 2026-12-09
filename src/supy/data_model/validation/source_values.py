"""Read the values the read conditions depend on as the model reads them.

A read condition (``read_when``, compiled by ``read_conditions``) depends on
a few source fields: the physics switches, ``stebbs.enabled``, the land-cover
fractions, the irrigation days, a surface's soil store. A document may write
a source in any spelling the model accepts (``0`` for ``false``, ``"0.0"``
for ``0.0``, ``{value: ...}``), may omit it, or may write a value the model
refuses. This module gives each source one of three states, decided by the
model itself (gh#2686):

- omitted: the value the model fills in for it (its field default);
- accepted: the value the model holds for what was written;
- refused: :data:`REFUSED`, which a read condition answers as unknown.

A value is judged by the model's own validation of the field that holds it
(its type, bounds and field validators) and then of the field that holds its
block, where checks on the block's values live (for example the irrigation
day flags, refused unless 0 or 1). Nothing here restates a rule of the model;
``test/unit/test_source_values.py`` compares every source and spelling with
the built ``SUEWSConfig`` in a setting where the model reads that source.

A block is judged on its own, outside the configuration it sits in. Where the
model relaxes a block check by context, the reader keeps the strict check:
the irrigation day flags are refused unless 0 or 1 even with water use
observed, where the model holds any number; no read condition reads them
there.

The input is a mapping in the shape the model is built from: canonical field
names, ``model.physics`` flattened to one value per switch.
"""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

from pydantic import BaseModel, ValidationError
from pydantic_core import PydanticUndefined

from ..core.type import RefValue
from .read_conditions import compile_activation_graph

__all__ = ["NLAYER", "REFUSED", "read_source", "source_view"]

NLAYER = "sites.*.properties.vertical_layers.nlayer"
"""The per-site layer count, which bounds the roof and wall lists the model reads."""


class _Refused:
    """A source value the model refuses; a read condition answers it as unknown."""

    def __repr__(self) -> str:
        return "REFUSED"


REFUSED = _Refused()


def _holders(
    pattern: str,
) -> tuple[tuple[type[BaseModel], str], tuple[type[BaseModel], str]]:
    """Return (parent class, field holding the block) and (class, field) for *pattern*.

    Both come from the compiled read conditions, which record each field's
    owner and the field holding its block.
    """
    graph = compile_activation_graph()
    node = graph.nodes[pattern]
    parent = graph.nodes[node.parent]
    return (parent.owner, parent.name), (node.owner, node.name)


def _default(owner: type[BaseModel], name: str) -> Any:
    """Return the value the model fills in for an omitted field, or None."""
    info = owner.model_fields[name]
    if info.default is not PydanticUndefined:
        value = info.default
    elif info.default_factory is not None:
        try:
            value = info.default_factory()
        except TypeError:
            return None
    else:
        return None
    return value.value if isinstance(value, RefValue) else value


def read_source(pattern: str, raw: Any) -> Any:
    """Return the value the model holds for *raw* written at *pattern*, or :data:`REFUSED`.

    *pattern* is a field path with ``*`` for a list position. The value is
    validated as the field's own value, then as part of the block that holds
    it, by the model's classes; a refusal at either gives :data:`REFUSED`.
    """
    (parent, block), (owner, name) = _holders(pattern)
    try:
        held = owner.__pydantic_validator__.validate_assignment(
            owner.model_construct(), name, raw
        )
        parent.__pydantic_validator__.validate_assignment(
            parent.model_construct(), block, held
        )
    except ValidationError:
        return REFUSED
    value = getattr(held, name)
    return value.value if isinstance(value, RefValue) else value


def source_view(mapping: Any, extra: tuple[str, ...] = (NLAYER,)) -> Any:
    """Return *mapping* with every source written as the model reads it.

    Each read-condition source, and each path in *extra*, takes its state:
    the model's default where omitted, the model's value where accepted,
    :data:`REFUSED` where refused. Containers on the way are copied, never
    changed in place; an omitted block is created, as the model builds it
    from its defaults. A block written as something other than a mapping (a
    legacy ``stebbs: {value: 99}`` scalar included) is left as written, so
    the sources under it answer unknown.
    """
    graph = compile_activation_graph()
    view = mapping
    for pattern in sorted(set(graph.sources) | set(extra)):
        (_, _), (owner, name) = _holders(pattern)
        view = _set_state(view, pattern.split("."), pattern, _default(owner, name))
    return view


def _is_block(node: Any) -> bool:
    return isinstance(node, Mapping) and not (
        "value" in node and set(node) <= {"value", "ref"}
    )


def _set_state(node: Any, segments: list[str], pattern: str, default: Any) -> Any:
    head, rest = segments[0], segments[1:]
    if head == "*":
        if not isinstance(node, list):
            return node
        return [_set_state(item, rest, pattern, default) for item in node]
    if not _is_block(node):
        return node
    out = dict(node)
    if rest:
        if head not in out and rest[0] == "*":
            return node  # an omitted list has no positions to fill
        out[head] = _set_state(out.get(head, {}), rest, pattern, default)
        return out
    if head in out:
        out[head] = read_source(pattern, out[head])
    elif default is not None:
        out[head] = default
    return out
