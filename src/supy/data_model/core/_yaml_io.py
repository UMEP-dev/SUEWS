"""Bound YAML input and accelerate generated YAML output."""

from __future__ import annotations

from contextlib import contextmanager
from copy import copy
from io import StringIO
from itertools import chain
from typing import Any, TextIO

import yaml

from ..configuration.frozen_schema import _ALIAS_EXPANSION_LIMIT, _MAX_CONTAINER_DEPTH

__all__ = ["load_validation_yaml", "safe_dump_yaml", "safe_load_yaml"]

_SAFE_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


class YamlUpgradeError(RuntimeError):
    """Raised when a YAML cannot be upgraded (no handler, missing signature, ...)."""


def _tree_size(root: yaml.Node) -> int:
    # A tree cannot repeat or cycle. Visit one level at a time, counting
    # scalar keys too, but only containers contribute to nesting.
    if isinstance(root, yaml.ScalarNode):
        return 1
    level = [root]
    size = 1
    for _ in range(_MAX_CONTAINER_DEPTH):
        children = []
        for node in level:
            if isinstance(node, yaml.MappingNode):
                size += 2 * len(node.value)
                for key, value in node.value:
                    if type(key) is not yaml.ScalarNode:
                        children.append(key)
                    if type(value) is not yaml.ScalarNode:
                        children.append(value)
            else:
                size += len(node.value)
                for item in node.value:
                    if type(item) is not yaml.ScalarNode:
                        children.append(item)
        if not children:
            return size
        level = children
    raise YamlUpgradeError(f"YAML nesting is too deep (limit {_MAX_CONTAINER_DEPTH}).")


def _without_self_merges(node: yaml.MappingNode):
    """Ignore only the mapping itself among its immediate merge sources."""
    for key, value in node.value:
        if key.tag == "tag:yaml.org,2002:merge":
            if value is node:
                continue
            if isinstance(value, yaml.SequenceNode) and node in value.value:
                # The sequence may also be aliased outside this merge. Keep
                # its original edges there, including any genuine cycles.
                sources = copy(value)
                sources.value = [item for item in value.value if item is not node]
                yield key, sources
                continue
        yield key, value


def _expanded_size(
    root: yaml.Node, *, drop_self_merges: bool = True, has_anchors: bool = True
) -> int:
    """Measure every edge before construction, including keys and unflattened merges."""
    if not has_anchors:
        return _tree_size(root)

    def frame(node):
        if isinstance(node, yaml.MappingNode):
            if drop_self_merges:
                node.value = list(_without_self_merges(node))
            children = chain.from_iterable(node.value)
        elif isinstance(node, yaml.SequenceNode):
            children = iter(node.value)
        else:
            return node, iter(()), 1, 0
        return node, children, 1, 1

    measured: dict[yaml.Node, tuple[int, int]] = {}
    active = {root}
    stack = [frame(root)]
    repeats = 0
    while stack:
        node, children, size, height = stack[-1]
        child = next(children, None)
        if child is None:
            measured[node] = size, height
            active.remove(node)
            stack.pop()
            if not stack:
                # Prefer the expansion diagnostic when both limits are exceeded.
                if height > _MAX_CONTAINER_DEPTH:
                    raise YamlUpgradeError(
                        f"YAML nesting is too deep (limit {_MAX_CONTAINER_DEPTH})."
                    )
                return size
            child = node
            node, children, size, height = stack[-1]
        elif child in active:
            raise YamlUpgradeError("The YAML holds a recursive alias.")
        elif child not in measured:
            active.add(child)
            stack.append(frame(child))
            continue
        else:
            # Only a second edge to a completed node repeats its subtree.
            repeats += measured[child][0]
            if repeats > _ALIAS_EXPANSION_LIMIT:
                raise YamlUpgradeError(
                    "The YAML's aliases expand to more than "
                    f"{_ALIAS_EXPANSION_LIMIT:,} repeated entries."
                )

        # An alias contributes the full height even if first seen near the root.
        count, depth = measured[child]
        stack[-1] = node, children, size + count, max(height, 1 + depth)


def _compose_config(text, name):
    if name is not None and isinstance(text, str):
        text = StringIO(text)
        text.name = name
    loader = yaml.SafeLoader(text)
    return loader, loader.get_single_node()


@contextmanager
def _bounded_yaml_nodes(stream, *, drop_self_merges: bool = True):
    """Check the graph before either style inspection or construction."""
    text = stream.read() if hasattr(stream, "read") else stream
    try:
        loader, root = _compose_config(text, getattr(stream, "name", None))
    except RecursionError as exc:
        raise YamlUpgradeError("YAML nesting is too deep or contains a recursive alias.") from exc
    try:
        if root is not None:
            # Composer clears loader.anchors at the document end. An anchor
            # requires a literal '&', and undefined aliases fail composition.
            _expanded_size(
                root, drop_self_merges=drop_self_merges,
                has_anchors=not isinstance(text, str) or "&" in text,
            )
        yield loader, root
    finally:
        loader.dispose()


def load_yaml_bounded(text: str | TextIO, *, drop_self_merges: bool = True) -> object:
    """Read YAML text or a named stream as ``yaml.safe_load`` does, refusing an alias bomb first.

    The document is composed and its expanded size measured on the node
    graph before any Python object is built: more than
    :data:`_ALIAS_EXPANSION_LIMIT` extra entries from aliases or merge keys,
    excessive depth or a recursive alias raises :class:`YamlUpgradeError`.
    Malformed YAML raises ``yaml.YAMLError`` as ``yaml.safe_load`` does.
    Aliases still share one Python object. By default all readers ignore
    direct self-merges, including self entries in a merge sequence, before
    measurement and construction. Indirect merge cycles are rejected.
    """
    with _bounded_yaml_nodes(text, drop_self_merges=drop_self_merges) as (loader, root):
        return None if root is None else loader.construct_document(root)


def safe_load_yaml(stream: Any) -> Any:
    """Read safe YAML after checking alias expansion and nesting."""
    return load_yaml_bounded(stream)


def load_validation_yaml(stream: Any) -> Any:
    """Use the same bounded YAML graph as the configuration loader."""
    return load_yaml_bounded(stream)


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
