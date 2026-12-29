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
from enum import Enum
from functools import lru_cache
import math
from typing import Annotated, Any

from pydantic import BaseModel, TypeAdapter, ValidationError
from pydantic_core import PydanticUndefined

from ..core.type import _STEBBS_ACTIVE_CONTEXT, RefValue
from .read_conditions import _held_model, compile_activation_graph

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


_CACHEABLE_SCALARS: frozenset[type[Any]] = frozenset({
    type(None),
    bool,
    int,
    float,
    str,
})


def _is_cacheable_scalar(val: Any) -> bool:
    """Return True when *val* is a hashable immutable scalar or Enum safe to memoise."""
    if not (type(val) in _CACHEABLE_SCALARS or isinstance(val, Enum)):
        return False
    return not (isinstance(val, float) and not math.isfinite(val))


def _read_alone(owner: type[BaseModel], name: str, raw: Any) -> Any:
    """Judge a value by the type and limits of its field alone."""
    info = owner.model_fields[name]
    try:
        value = TypeAdapter(Annotated[info.annotation, info]).validate_python(raw)
    except (ValidationError, OverflowError):
        return REFUSED
    return value.value if isinstance(value, RefValue) else value


def _read_source_uncached(pattern: str, raw: Any) -> Any:
    graph = compile_activation_graph()
    node = graph.nodes[pattern]
    if not node.parent or graph.nodes[node.parent].owner is graph.root:
        # Assigning it would build and check the whole configuration.
        return _read_alone(node.owner, node.name, raw)
    (parent, block), (owner, name) = _holders(pattern)
    # The block holds this one value, so its class must not ask for the STEBBS
    # inputs that go with it.
    alone = _STEBBS_ACTIVE_CONTEXT.set(False)
    try:
        held = owner.__pydantic_validator__.validate_assignment(
            owner.model_construct(), name, raw
        )
        placed: Any = held
        for _ in range(_held_model(parent.model_fields[block].annotation)[1]):
            placed = [placed]  # one block of a list, such as a wall
        parent.__pydantic_validator__.validate_assignment(
            parent.model_construct(), block, placed
        )
    except (ValidationError, OverflowError):  # a whole number too large for a float
        return REFUSED
    except AttributeError:
        # A check of the block reads the values beside this one.
        return _read_alone(node.owner, node.name, raw)
    finally:
        _STEBBS_ACTIVE_CONTEXT.reset(alone)
    value = getattr(held, name)
    return value.value if isinstance(value, RefValue) else value


@lru_cache(maxsize=4096)
def _read_source_cached(
    pattern: str,
    kind: int,
    _val_type: type[Any],
    val: Any,
    metadata: tuple[tuple[str, str], ...] | None = None,
) -> Any:
    if kind == 0:
        return _read_source_uncached(pattern, val)
    if kind == 1:
        return _read_source_uncached(pattern, {"value": val})
    return _read_source_uncached(
        pattern, {"value": val, "ref": dict(metadata) if metadata is not None else None}
    )


def read_source(pattern: str, raw: Any) -> Any:
    """Return the value the model holds for *raw* written at *pattern*, or :data:`REFUSED`.

    *pattern* is a field path with ``*`` for a list position. The value is
    validated as the field's own value, then as part of the block that holds
    it, by the model's classes; a refusal at either gives :data:`REFUSED`.
    """
    from .applicability import thaw_for_source_view  # ruff: ignore[import-outside-top-level]
    from .rules.typed_view import validate_ref_tree  # ruff: ignore[import-outside-top-level]

    raw = thaw_for_source_view(raw)
    if isinstance(raw, Mapping) and not validate_ref_tree(raw):
        return REFUSED
    if _is_cacheable_scalar(raw):
        return _read_source_cached(pattern, 0, type(raw), raw)
    if isinstance(raw, Mapping):
        length = len(raw)
        if length == 1 and "value" in raw:
            inner = raw["value"]
            if _is_cacheable_scalar(inner):
                return _read_source_cached(pattern, 1, type(inner), inner)
        elif length == 2 and "value" in raw and "ref" in raw:
            inner, ref = raw["value"], raw["ref"]
            # Cache only immutable string pairs, preserving the whole authored
            # reference and the distinction between an empty and a null ref.
            simple = isinstance(ref, dict) and all(
                type(k) is str and type(v) is str for k, v in ref.items()
            )
            if _is_cacheable_scalar(inner) and (ref is None or simple):
                return _read_source_cached(
                    pattern,
                    2,
                    type(inner),
                    inner,
                    tuple(ref.items()) if ref is not None else None,
                )
    return _read_source_uncached(pattern, raw)


@lru_cache(maxsize=8)
def _compiled_source_specs(
    extra: tuple[str, ...],
) -> tuple[tuple[str, tuple[str, ...], Any], ...]:
    """Precompute sorted ``(pattern, segments, default)`` tuples for :func:`source_view`."""
    graph = compile_activation_graph()
    specs: list[tuple[str, tuple[str, ...], Any]] = []
    for pattern in sorted(set(graph.sources) | set(extra)):
        (_, _), (owner, name) = _holders(pattern)
        specs.append((pattern, tuple(pattern.split(".")), _default(owner, name)))
    return tuple(specs)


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
    view = mapping
    for pattern, segments, default in _compiled_source_specs(tuple(extra)):
        view = _set_state(view, segments, pattern, default)
    return view


def _is_block(node: Any) -> bool:
    return isinstance(node, Mapping) and "value" not in node


def _set_state(
    node: Any, segments: tuple[str, ...] | list[str], pattern: str, default: Any
) -> Any:
    head, rest = segments[0], segments[1:]
    if head == "*":
        if not isinstance(node, (list, tuple)):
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
