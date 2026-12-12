"""Preserve the public PyYAML reader and accelerate generated YAML output."""

from __future__ import annotations

from collections.abc import Iterator, Mapping, Sequence
from copy import deepcopy
from dataclasses import dataclass
from typing import Any

from pydantic import BaseModel
import yaml
from yaml import safe_load as safe_load_yaml

__all__ = ["DuplicateKeyError", "load_user_yaml", "safe_dump_yaml", "safe_load_yaml"]

_SAFE_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


MAX_REPEATED_ENTRIES = 1_000_000
_MAX_DEPTH = 128
_MERGE = "tag:yaml.org,2002:merge"


class GraphError(ValueError):
    """Configuration graph cannot be processed safely."""


class GraphProxy:
    """Marker for snapshots whose state lives outside the proxy."""

    __slots__ = ()


def _sequence(node):
    return isinstance(node, Sequence) and not isinstance(node, (str, bytes, bytearray))


def _container(node):
    return isinstance(
        node, (Mapping, BaseModel, GraphProxy, yaml.MappingNode, yaml.SequenceNode)
    ) or _sequence(node)


def _children(node, captured):
    if isinstance(node, yaml.MappingNode):
        for key, value in node.value:
            yield key
            if key.tag == _MERGE:
                # flatten_mapping removes the pair before visiting its sources.
                # Only this edge is exempt. An ordinary alias to the same
                # sequence must still be checked with all its members.
                if value is node:
                    continue
                if isinstance(value, yaml.SequenceNode) and node in value.value:
                    yield yaml.SequenceNode(
                        value.tag, [item for item in value.value if item is not node]
                    )
                    continue
            yield value
    elif isinstance(node, yaml.SequenceNode):
        yield from node.value
    elif isinstance(node, (BaseModel, GraphProxy)):
        from ..validation.rules.readonly_model import (  # ruff: ignore[import-outside-top-level]
            _PROXY_STATE,
            _iter_snapshot_children,
        )

        if isinstance(node, GraphProxy):
            yield _PROXY_STATE[id(node)][0]
        else:
            yield from _iter_snapshot_children(node, None)
    else:
        entries = node.items() if isinstance(node, Mapping) else enumerate(node)
        edges = [] if captured is not None else None
        if captured is not None:
            captured[id(node)] = edges
        for key, value in entries:
            if edges is not None:
                edges.append((key, value))
            if isinstance(node, Mapping):
                yield key
            yield value


@dataclass
class _Frame:
    node: Any
    children: Iterator
    size: int = 1
    height: int = 1

    def expanded_size(self, sizes, limit):
        """Count the pairs copied by self-merges, excluding sibling sources."""
        if not isinstance(self.node, yaml.MappingNode):
            return self.size
        # A self-merge recursively flattens the remaining merge pairs first.
        # Multiple references in one sequence copy that same remainder.
        merges = []
        explicit = 0
        for key, value in self.node.value:
            if key.tag == _MERGE:
                merges.append(value.value if isinstance(value, yaml.SequenceNode) else [value])
            else:
                explicit += sizes[id(key)][0] + sizes[id(value)][0]
        extra = 0
        for sources in reversed(merges):
            extra += sources.count(self.node) * (explicit + extra)
            if extra > limit:
                break
            explicit += sum(sizes[id(item)][0] for item in sources if item is not self.node)
        return self.size + extra


def check_graph(root, limit=MAX_REPEATED_ENTRIES):
    """Validate without materialising a detached tree."""
    _admit(root, limit, None)


def _admit(root, limit, captured):
    """Bound excess expansion and longest path in one postorder traversal.

    Retain nodes alongside their measurements so lazy inputs cannot recycle
    an identity. Only detachment needs the original edges after admission.
    """
    if not _container(root):
        return
    # Charge the full subtree only on a repeated edge. This sums to
    # expanded - distinct, including aliases within an aliased subtree.
    # Python scalar identity (e.g. interned integers) is not alias evidence.
    repeated = 0
    sizes = {}
    active = {id(root)}
    stack = [_Frame(root, _children(root, captured))]
    while stack:
        frame = stack[-1]
        try:
            child = next(frame.children)
        except StopIteration:
            size, height = frame.expanded_size(sizes, limit), frame.height
            repeated += size - frame.size
            sizes[id(frame.node)] = size, height, frame.node
            active.remove(id(frame.node))
            stack.pop()
        else:
            if id(child) in active:
                raise GraphError("The YAML holds a recursive alias (a container contains itself).")
            if id(child) in sizes:
                size, height, _ = sizes[id(child)]
                repeated += size
            elif _container(child):
                if len(stack) >= _MAX_DEPTH:
                    raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.")
                active.add(id(child))
                stack.append(_Frame(child, _children(child, captured)))
                continue
            else:
                size, height = 1, 0
                if isinstance(child, yaml.ScalarNode):
                    sizes[id(child)] = size, height, child
        if len(stack) + height > _MAX_DEPTH:
            raise GraphError(f"YAML aliases expand to more than {_MAX_DEPTH} levels of nesting depth.")
        if stack:
            stack[-1].height = max(stack[-1].height, height + 1)
            stack[-1].size += size
        if repeated > limit:
            raise GraphError(f"Configuration aliases expand to more than {limit:,} repeated entries.")


def detached_copy(
    root, *, limit=MAX_REPEATED_ENTRIES, copy_leaf=deepcopy, preserve_tuples=False
):
    """Copy only captured edges, independently for every admitted occurrence."""
    captured = {}
    _admit(root, limit, captured)

    def materialise(node):
        # Recursion here is bounded by the iterative admission pass.
        if isinstance(node, Mapping):
            return {key: materialise(value) for key, value in captured[id(node)]}
        if _sequence(node):
            items = [materialise(value) for _, value in captured[id(node)]]
            return tuple(items) if preserve_tuples and isinstance(node, tuple) else items
        return copy_leaf(node)

    return materialise(root)


def checked_yaml_root(loader, limit=MAX_REPEATED_ENTRIES):
    """Guard both style capture and construction, including composer recursion."""
    try:
        root = loader.get_single_node()
    except RecursionError as exc:
        raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.") from exc
    check_graph(root, limit)
    return root


class DuplicateKeyError(yaml.constructor.ConstructorError):
    """Two explicit keys resolve to the same mapping entry."""

    def __init__(self, path, first_mark, duplicate_mark):
        self.path = path
        self.first_mark = first_mark
        self.duplicate_mark = duplicate_mark
        super().__init__(
            f"first occurrence of {path}", first_mark,
            f"duplicate key at {path}", duplicate_mark,
        )


class _UserLoader(yaml.SafeLoader):
    """Remember the written position of each alias used as a mapping key."""

    def __init__(self, stream):
        super().__init__(stream)
        self.alias_marks = {}

    def compose_node(self, parent, index):
        if isinstance(parent, yaml.MappingNode) and index is None and self.check_event(yaml.AliasEvent):
            self.alias_marks[id(parent), len(parent.value)] = self.peek_event().start_mark
        return super().compose_node(parent, index)


def _refuse_duplicate_keys(loader, root):
    """Check authored pairs before merge expansion obscures their origin."""
    visited = set()

    def visit(node, path):
        if id(node) in visited:
            return
        visited.add(id(node))
        if isinstance(node, yaml.SequenceNode):
            for index, item in enumerate(node.value):
                visit(item, f"{path}[{index}]")
        elif isinstance(node, yaml.MappingNode):
            seen = {}
            for index, (key, value) in enumerate(node.value):
                child = f"{path}.{key.value}" if path else str(key.value)
                if isinstance(key, yaml.ScalarNode) and key.tag != "tag:yaml.org,2002:merge":
                    # SafeConstructor retags '=' as a string in flatten_mapping.
                    name = key.value if key.tag == "tag:yaml.org,2002:value" else loader.construct_object(key)
                    mark = loader.alias_marks.get((id(node), index), key.start_mark)
                    if name in seen:
                        raise DuplicateKeyError(child, seen[name], mark)
                    seen[name] = mark
                visit(value, child)

    visit(root, "")


def load_user_yaml(text_or_stream: Any, *, limit=MAX_REPEATED_ENTRIES) -> Any:
    """Read user configuration with unique explicit keys and normal YAML merges."""
    loader = _UserLoader(text_or_stream)
    try:
        root = checked_yaml_root(loader, limit)
        if root is None:
            return None
        _refuse_duplicate_keys(loader, root)
        return loader.construct_document(root)
    finally:
        loader.dispose()


def safe_dump_yaml(data: Any, stream: Any = None, **kwargs: Any) -> str | None:
    """Serialise safe YAML using ``CSafeDumper`` when available.

    Parameters
    ----------
    data : Any
        Safe Python structure to serialise.
    stream : file-like, optional
        Destination stream; returns a YAML string when ``None``.
    **kwargs : Any
        Additional keyword arguments forwarded to :func:`yaml.dump`.

    Returns
    -------
    str or None
        Serialised YAML text when *stream* is ``None``, else ``None``.
    """
    return yaml.dump(data, stream=stream, Dumper=_SAFE_YAML_DUMPER, **kwargs)
