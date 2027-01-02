"""Read user YAML with the same result with and without libyaml, and write it."""

from __future__ import annotations

import base64
from collections.abc import Mapping, Sequence, Set
from copy import deepcopy
from dataclasses import dataclass, fields, is_dataclass
from enum import Enum
import operator
import re
import sys
from typing import Any

import numpy as np
from pydantic import BaseModel
import yaml
from yaml import safe_load as safe_load_yaml

__all__ = ["DuplicateKeyError", "load_user_yaml", "safe_dump_yaml", "safe_load_yaml"]

_SAFE_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


MAX_REPEATED_ENTRIES = 1_000_000
_MAX_DEPTH = 128
#: What libyaml accepts or reads otherwise than the scanner of PyYAML: a tab, the '?' of
#: a flow collection, a tag, a byte order mark, a directive (a line that begins with
#: '%'), and a comment that follows '|' or '>' without a space.
_READ_DIFFERENTLY = re.compile(
    r"[\t?!\ufeff]|(?<![^\r\n\x85\u2028\u2029])%|[|>][-+\d]*#"
)
_SCALARS = frozenset((str, bytes, int, float, bool, type(None)))
_MERGE = "tag:yaml.org,2002:merge"
_NULL = "tag:yaml.org,2002:null"
_NULL_VALUES = frozenset(("", "~", "null", "Null", "NULL"))
_TAG = "tag:yaml.org,2002:"


class GraphError(ValueError):
    """Configuration graph cannot be processed safely."""


def _check_integer(value: int, description: str) -> None:
    # 2**(3*d) < 10**d. Only probe decimal conversion near the limit.
    bits = int.bit_length(value)
    if bits < 3 * sys.int_info.str_digits_check_threshold:
        return
    limit = sys.get_int_max_str_digits()
    if not limit or bits < 3 * limit:
        return
    try:
        str(operator.index(value))
    except ValueError as exc:
        raise GraphError(f"Configuration {description} cannot be represented as text.") from exc


def check_renderable_int_values(document: object) -> None:
    """Check detached values before diagnostics or migration can format them.

    Only a direct root signature belongs to the version reader. Containers
    under a signature still need checking, as do nested keys of the same name.
    """
    from ._entry import SIGNATURE_KEYS  # ruff: ignore[import-outside-top-level]

    pending = [document]
    while pending:
        node = pending.pop()
        kind = type(node)
        if isinstance(node, int):
            _check_integer(node, "integer value")
        elif kind is dict:
            if node is document:
                pending.extend(
                    value for key, value in node.items()
                    if not (isinstance(value, int) and key in SIGNATURE_KEYS)
                )
            else:
                pending.extend(node.values())
        elif kind in {list, tuple, set, frozenset}:
            pending.extend(node)
        elif kind is slice:
            pending.extend((node.start, node.stop, node.step))
        elif kind not in _SCALARS and isinstance(node, BaseModel):
            # Standalone Phase C admits a detached live model. Read its
            # stored fields without invoking serialisers or properties.
            pending.append(node.__dict__)
            pending.append(node.__pydantic_extra__)


def _check_mapping_key(key) -> None:
    """Check both field paths and diagnostic labels after admitting the key."""
    if type(key) is int:
        _check_integer(key, "mapping key")
        return
    if type(key) in _SCALARS:
        return
    elif type(key) in {tuple, frozenset}:
        for item in key:
            _check_mapping_key(item)
        return
    elif type(key) is slice:
        for item in (key.start, key.stop, key.step):
            _check_mapping_key(item)
        return
    else:
        _check_key_hooks(key)
    try:
        # Compound keys and ledger paths use repr, field paths use str.
        str(key)
        if type(key).__str__ is not object.__str__:
            repr(key)
    except Exception as exc:
        raise GraphError("Configuration mapping key cannot be represented as text.") from exc


def _check_key_hooks(key) -> None:
    """Refuse custom renderers that could change or fail on a later call."""
    from ..validation.pipeline.document import (  # ruff: ignore[import-outside-top-level]
        _is_copy_on_read_scalar,
        _is_exact_immutable_scalar,
    )

    if _is_exact_immutable_scalar(key) or _is_copy_on_read_scalar(key):
        return
    kind = type(key)
    bases = (object, str, bytes, int, float, complex, Enum)
    if not any(kind.__str__ is base.__str__ for base in bases) or not any(
        kind.__repr__ is base.__repr__ for base in bases
    ):
        raise GraphError("Configuration mapping key has a custom text representation.")


def _plain_mapping_key(key) -> bool:
    """Admit scalar keys inline and leave compound keys to the graph visitor."""
    if type(key) not in _SCALARS:
        return False
    _check_mapping_key(key)
    return True


def is_graph_refusal(exc: BaseException) -> bool:
    """Treat malformed explicit scalars as YAML errors before graph errors."""
    return not isinstance(exc, yaml.YAMLError) and isinstance(exc, GraphError)


def _sequence(node):
    return isinstance(node, memoryview) or (
        isinstance(node, Sequence) and not isinstance(node, (str, bytes, bytearray))
    )


def _check_range(value: range, limit: int) -> int:
    """Count in Python integers before materialisation or alias accounting."""
    step = value.step
    adjustment = step - 1 if step > 0 else step + 1
    count = max(0, (value.stop - value.start + adjustment) // step)
    maximum = max(limit, MAX_REPEATED_ENTRIES)
    if count > maximum:
        raise GraphError(f"Configuration sequence exceeds {maximum:,} entries.")
    return count


def _check_collection_length(value) -> None:
    """Reject overflowing custom lengths before iteration. Charge only captured edges."""
    if type(value) in {list, tuple, dict, set, frozenset, range}:
        return
    if isinstance(value, (Sequence, Mapping, Set)):
        try:
            len(value)
        except OverflowError as exc:
            raise GraphError("Configuration collection length exceeds the platform limit.") from exc


def _check_memoryview(view: memoryview) -> None:
    """Admit the same buffer layouts in raw documents and model snapshots."""
    try:
        if view.ndim == 1 and view.c_contiguous:
            return
    except ValueError as exc:
        raise GraphError("Released memoryview in configuration.") from exc
    raise GraphError("Expected a one-dimensional, contiguous memoryview.")


def _view_items(view):
    """Return the list representation used by raw mappings."""
    _check_memoryview(view)
    try:
        return view.tolist()
    except (ValueError, TypeError, NotImplementedError) as exc:
        raise GraphError("Released or unsupported memoryview in configuration.") from exc


def _container(node):
    return isinstance(
        node, (Mapping, Set, slice, BaseModel, yaml.MappingNode, yaml.SequenceNode)
    ) or _sequence(node)


@dataclass(slots=True)
class _Frame:
    node: Any
    size: int = 1
    height: int = 1

    def self_merge_pairs(self):
        """Each self-containing pair recurses once into the remaining pairs."""
        return sum(
            value is self.node
            or (isinstance(value, yaml.SequenceNode) and self.node in value.value)
            for key, value in self.node.value
            if key.tag == _MERGE
        )

    def expanded_size(self, sizes, limit):
        """Count the pairs copied by self-merges, excluding sibling sources."""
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
    if isinstance(root, yaml.Node):
        _admit(root, limit, None)
    else:
        _capture(root, limit)


def snapshot_model(model):
    """Return a detached copy of a live model after bounding its size and depth.

    The copy stops validation from changing the caller's model. It is a guard
    against our own code, not against objects written to defeat ``deepcopy``.
    """
    check_graph(model)
    try:
        return deepcopy(model)
    except RecursionError as exc:
        raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.") from exc


class Admission:
    """Account for expanded size and longest path as each child is copied."""

    def __init__(self, limit=MAX_REPEATED_ENTRIES):
        self.limit = limit
        self.repeated = 0
        self.frames = []
        self.active = set()
        self.sizes = {}

    def enter(self, node):
        if len(self.frames) >= _MAX_DEPTH:
            raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.")
        self.active.add(id(node))
        self.frames.append(_Frame(node))

    def repeat(self, node):
        if id(node) in self.active:
            raise GraphError("The YAML holds a recursive alias (a container contains itself).")
        if id(node) not in self.sizes:
            return False
        size, height, _ = self.sizes[id(node)]
        self.repeated += size
        self._fold(size, height)
        return True

    def leave(self, node):
        frame = self.frames.pop()
        size, height = frame.size, frame.height
        if isinstance(node, yaml.MappingNode):
            size = frame.expanded_size(self.sizes, self.limit)
            height += frame.self_merge_pairs()
            self.repeated += size - frame.size
        # Retain lazy inputs so their identities cannot be recycled.
        self.sizes[id(node)] = size, height, node
        self.active.remove(id(node))
        self._fold(size, height)

    def leaf(self):
        if self.frames:
            self.frames[-1].size += 1

    def _fold(self, size, height):
        if len(self.frames) + height > _MAX_DEPTH:
            raise GraphError(f"YAML aliases expand to more than {_MAX_DEPTH} levels of nesting depth.")
        if self.repeated > self.limit:
            raise GraphError(
                f"Configuration aliases expand to more than {self.limit:,} repeated entries."
            )
        if self.frames:
            parent = self.frames[-1]
            parent.height = max(parent.height, height + 1)
            parent.size += size


def _visit_yaml_children(node, visit):
    if isinstance(node, yaml.SequenceNode):
        for item in node.value:
            visit(item)
        return
    for key, value in node.value:
        visit(key)
        if key.tag == _MERGE:
            # flatten_mapping removes this edge before recursion.
            if value is node:
                continue
            if isinstance(value, yaml.SequenceNode) and node in value.value:
                visit(yaml.SequenceNode(
                    value.tag, [item for item in value.value if item is not node]
                ))
                continue
        visit(value)


def _document_children(node):
    """Select raw edges before any generic sequence iteration."""
    if isinstance(node, Mapping):
        # A frozen view builds fresh values on each lookup, so the caller
        # retains the first pairs for replay.
        _check_collection_length(node)
        return node.items()
    elif type(node) is slice:
        return enumerate((node.start, node.stop, node.step))
    elif isinstance(node, memoryview):
        return enumerate(_view_items(node))
    elif _sequence(node) or isinstance(node, Set):
        _check_collection_length(node)
        return enumerate(node)
    return None


def _stored_state(node):
    """Return what a model, dataclass or object array holds, or ``None`` for a leaf."""
    if isinstance(node, BaseModel):
        return (node.__dict__, node.__pydantic_extra__, node.__pydantic_private__)
    if is_dataclass(node) and not isinstance(node, type):
        return tuple(getattr(node, item.name, None) for item in fields(node))
    if isinstance(node, np.ndarray) and node.dtype == object:
        return tuple(node.flat)
    return None


def _admit(root, limit, captured):
    """Iterate document edges, and the stored state of embedded models."""
    budget = Admission(limit)

    def visit(node):
        kind = type(node)
        if kind in _SCALARS or kind is object:
            budget.leaf()
            return
        if budget.repeat(node):
            return
        if captured is None and isinstance(node, yaml.ScalarNode):
            budget.leaf()
            budget.sizes[id(node)] = 1, 0, node
            return
        elif captured is None and isinstance(node, (yaml.MappingNode, yaml.SequenceNode)):
            budget.enter(node)
            _visit_yaml_children(node, visit)
            budget.leave(node)
            return
        if isinstance(node, range):
            _check_range(node, budget.limit)
        children = _document_children(node)
        if children is None:
            state = _stored_state(node)
            if state is None:
                budget.leaf()
                return
            budget.enter(node)
            for child in state:
                visit(child)
            budget.leave(node)
            return
        budget.enter(node)
        mapping = isinstance(node, Mapping)
        edges = []
        if captured is not None:
            captured[id(node)] = edges
        for key, value in children:
            if captured is not None:
                edges.append((key, value))
            if mapping:
                if isinstance(key, range):
                    raise GraphError("Unsupported mapping key of type 'range'")
                visit(key)
                _check_mapping_key(key)
            visit(value)
        budget.leave(node)

    try:
        visit(root)
    except RecursionError as exc:
        raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.") from exc
    finally:
        visit = None


def _capture(root, limit):
    captured = {}
    _admit(root, limit, captured)
    return captured


class _GeneralGraph(Exception):
    """An alias or non-builtin needs the full graph visitor."""


def _plain_tree(root):
    """Copy a tree of exact dicts, lists and immutable scalars in one pass.

    No custom accessor is called here. On a shared edge the general visitor
    therefore still sees the first read of every stateful input.
    """
    seen = set()

    def copy_node(node, depth):
        if type(node) in _SCALARS:
            return node
        if type(node) is not dict and type(node) is not list:
            # Python-mode dumps retain enum members. Standard Enum copying
            # returns the member itself, even across multiple occurrences.
            if (
                isinstance(node, Enum)
                and type(node).__deepcopy__ is Enum.__deepcopy__
                and not _container(node)
            ):
                return node
            raise _GeneralGraph
        if depth >= _MAX_DEPTH or id(node) in seen:
            raise _GeneralGraph
        seen.add(id(node))
        if type(node) is dict:
            result = {}
            for key, child in node.items():
                if type(key) is not str and not _plain_mapping_key(key):
                    raise _GeneralGraph
                result[key] = child if type(child) in _SCALARS else copy_node(child, depth + 1)
            return result
        return [copy_node(child, depth + 1) for child in node]

    try:
        return copy_node(root, 0)
    finally:
        # Break the recursive closure promptly on repeated exports.
        copy_node = None


def copy_admitted_data(data):
    """Keep deepcopy semantics for loader bookkeeping after admission."""
    try:
        return _plain_tree(data)
    except _GeneralGraph:
        return deepcopy(data)


def detached_copy(root, *, limit=MAX_REPEATED_ENTRIES, copy_leaf=deepcopy):
    """Copy only captured edges, independently for every admitted occurrence."""
    if copy_leaf is deepcopy:
        try:
            return _plain_tree(root)
        except _GeneralGraph:
            pass
    captured = _capture(root, limit)
    return _materialise(root, captured, copy_leaf)


def _materialise(root, captured, copy_leaf):
    from ..validation.pipeline.document import _copy_mapping_key  # ruff: ignore[import-outside-top-level]

    def detach_key(key):
        if key is None or type(key) in {str, int, float, bool}:
            return key
        if type(key) is tuple and id(key) in captured:
            return tuple(detach_key(item) for _, item in captured[id(key)])
        if type(key) is slice and id(key) in captured:
            return slice(*(detach_key(item) for _, item in captured[id(key)]))
        if isinstance(key, frozenset) and id(key) in captured:
            return frozenset(detach_key(item) for _, item in captured[id(key)])
        if isinstance(key, Mapping) or (_sequence(key) and type(key) is not tuple):
            raise GraphError(f"Unsupported mapping key of type {type(key).__name__!r}")
        try:
            return _copy_mapping_key(key)
        except (TypeError, ValueError) as exc:
            raise GraphError(str(exc)) from exc

    def emit_mapping(pairs, emit):
        out = {}
        for key, value in pairs:
            detached_k = detach_key(key)
            if detached_k in out:
                raise GraphError(f"Duplicate mapping key {detached_k!r}")
            out[detached_k] = emit(value)
        return out

    def materialise(node):
        if type(node) in _SCALARS:
            return node if copy_leaf is deepcopy else copy_leaf(node)
        if isinstance(node, Mapping):
            return emit_mapping(captured[id(node)], materialise)
        if isinstance(node, Set):
            factory = set if isinstance(node, set) else frozenset
            return factory(detach_key(item) for _, item in captured[id(node)])
        if type(node) is slice or _sequence(node):
            items = [materialise(value) for _, value in captured[id(node)]]
            return slice(*items) if type(node) is slice else items
        try:
            return copy_leaf(node)
        except TypeError as exc:
            raise GraphError(
                f"Cannot safely detach object of type {type(node).__name__!r}: {exc}"
            ) from exc

    try:
        return materialise(root)
    finally:
        materialise = detach_key = None


def checked_yaml_root(loader, limit=MAX_REPEATED_ENTRIES):
    """Guard both style capture and construction, including composer recursion."""
    try:
        root = loader.get_single_node()
    except GraphError:
        raise
    except ValueError as exc:
        # The Python scanner calls chr() for an escaped Unicode code point.
        raise yaml.scanner.ScannerError(
            "while scanning a quoted scalar", None, str(exc), getattr(loader, "get_mark", lambda: None)()
        ) from exc
    except RecursionError as exc:
        raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.") from exc
    if getattr(loader, "has_aliases", True):
        check_graph(root, limit)
    return root


class InvalidTagError(yaml.constructor.ConstructorError):
    """An explicit tag cannot construct its authored node."""


def _invalid_tag(node):
    raise InvalidTagError(
        None, None, f"Invalid YAML {node.id} for tag {node.tag}.", node.start_mark
    )


def _check_collection_tag(node, tag):
    expected = yaml.MappingNode if tag in {"map", "set"} else yaml.SequenceNode
    if not isinstance(node, expected):
        if isinstance(node, yaml.ScalarNode):
            raise InvalidScalarError(node.start_mark)
        _invalid_tag(node)
    if tag == "set" and any(
        not isinstance(value, yaml.ScalarNode)
        or value.tag != _NULL or value.value not in _NULL_VALUES
        for _, value in node.value
    ):
        _invalid_tag(node)
    if tag in {"omap", "pairs"}:
        for item in node.value:
            if (
                not isinstance(item, yaml.MappingNode)
                or item.tag != _TAG + "map"
                or len(item.value) != 1
                or item.value[0][0].tag == _MERGE
            ):
                _invalid_tag(node)


def _check_omap_keys(loader, node):
    seen = set()
    for item in node.value:
        name = loader.construct_object(item.value[0][0])
        if name in seen:
            _invalid_tag(node)
        seen.add(name)


def _is_value_key(node):
    """Match the single spelling of the YAML 1.1 default-value key."""
    return (
        node.tag == _TAG + "value"
        and isinstance(node, yaml.ScalarNode)
        and node.value == "="
    )


def _string_value_key(node):
    """SafeLoader accepts a single '=' string as a compound mapping key."""
    if not isinstance(node, yaml.MappingNode) or len(node.value) != 1:
        return False
    key, value = node.value[0]
    return (
        _is_value_key(key)
        and value.tag == _TAG + "str"
        and isinstance(value, yaml.ScalarNode)
    )


def _check_explicit_tag(loader, node, *, mapping_key=False):
    """Reject lossy SafeLoader coercions while the authored nodes are intact."""
    tag = node.tag.removeprefix(_TAG)
    if tag == "value":
        if not mapping_key or not _is_value_key(node):
            _invalid_tag(node)
        return
    if tag in {"omap", "pairs"}:
        # Composition already checked the authored shape. Only an ordered
        # map requires unique constructed keys.
        if tag == "omap":
            _check_omap_keys(loader, node)
        return
    if tag in {"map", "seq", "set"}:
        _check_collection_tag(node, tag)
        return
    if not isinstance(node, yaml.ScalarNode):
        if mapping_key and tag == "str" and _string_value_key(node):
            return
        _invalid_tag(node)
    if tag == "timestamp":
        match = loader.timestamp_regexp.fullmatch(node.value)
        if match and int(match["tz_minute"] or 0) >= 60:
            raise InvalidScalarError(node.start_mark)
    if tag == "null" and node.value not in _NULL_VALUES:
        raise InvalidScalarError(node.start_mark)
    if tag in {"bool", "int", "float", "timestamp"}:
        # Explicit floats can also be written without a decimal point or
        # an exponent sign, including the form emitted by safe_dump.
        if tag == "float" and re.fullmatch(
            r"[-+]?(?:[0-9][0-9_]*(?:\.[0-9_]*)?|\.[0-9][0-9_]*)(?:[eE][-+]?[0-9]+)?",
            node.value,
        ):
            return
        patterns = loader.yaml_implicit_resolvers.get(node.value[:1], ())
        if not any(t == node.tag and rx.fullmatch(node.value) for t, rx in patterns):
            raise InvalidScalarError(node.start_mark)


def _check_merge(key, value):
    """Merge keys bypass construct_object when SafeLoader flattens mappings."""
    if not isinstance(key, yaml.ScalarNode) or key.value != "<<":
        _invalid_tag(key)
    if isinstance(value, yaml.MappingNode) and value.tag == _TAG + "map":
        return
    if not (isinstance(value, yaml.SequenceNode) and value.tag == _TAG + "seq"
            and all(isinstance(item, yaml.MappingNode) and item.tag == _TAG + "map"
                    for item in value.value)):
        _invalid_tag(key)


class InvalidScalarError(InvalidTagError, GraphError):
    """An explicit scalar tag has an invalid value."""

    def __init__(self, mark):
        super().__init__(None, None, "Invalid YAML scalar value for its tag.", mark)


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


class _UserNodes:
    """Remember the written position of each alias used as a mapping key."""

    def __init__(self, stream):
        super().__init__(stream)
        self.alias_marks = {}
        self.has_aliases = False
        self.depth = 0
        self.explicit_nodes = set()

    def checked_root(self, limit=MAX_REPEATED_ENTRIES):
        """Check the graph and explicit keys before any merge flattening."""
        root = checked_yaml_root(self, limit)
        if root is not None:
            _refuse_duplicate_keys(self, root)
        return root

    def construct_object(self, node, deep=False):
        explicit = node in self.explicit_nodes
        try:
            return super().construct_object(node, deep=deep or explicit)
        except (GraphError, InvalidTagError):
            raise
        except (yaml.YAMLError, LookupError, AttributeError, TypeError, ValueError, OverflowError) as exc:
            if not explicit:
                if isinstance(exc, yaml.YAMLError):
                    raise
                raise InvalidTagError(None, None, str(exc), node.start_mark) from exc
            if isinstance(node, yaml.ScalarNode):
                raise InvalidScalarError(node.start_mark) from exc
            raise InvalidTagError(
                None, None, f"Invalid YAML {node.id} for tag {node.tag}.", node.start_mark
            ) from exc

    def compose_node(self, parent, index):
        event = self.peek_event()
        if isinstance(event, yaml.AliasEvent):
            self.has_aliases = True
            if isinstance(parent, yaml.MappingNode) and index is None:
                self.alias_marks[id(parent), len(parent.value)] = event.start_mark
            return super().compose_node(parent, index)
        collection = isinstance(event, (yaml.MappingStartEvent, yaml.SequenceStartEvent))
        # Without aliases the composed tree has exactly the authored depth.
        if collection and self.depth >= _MAX_DEPTH:
            raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.")
        self.depth += collection
        try:
            node = super().compose_node(parent, index)
        finally:
            self.depth -= collection
        # The resolved tag alone cannot distinguish a date from !!timestamp.
        if event.tag is not None and event.tag != "!":
            self.explicit_nodes.add(node)
            # An anchored item can be constructed elsewhere before the first
            # visit to this sequence. Check arity before any merge flattening.
            if node.tag in {_TAG + "omap", _TAG + "pairs"}:
                _check_collection_tag(node, node.tag.removeprefix(_TAG))
        return node


def _construct_binary(loader, node):
    """Allow folded ASCII whitespace without discarding non-alphabet bytes."""
    cleaned = loader.construct_scalar(node).translate(str.maketrans("", "", " \t\r\n"))
    decoded = base64.b64decode(cleaned, validate=True)
    if base64.b64encode(decoded).decode("ascii") != cleaned:
        raise InvalidScalarError(node.start_mark)
    return decoded


class _UserLoader(_UserNodes, yaml.loader.SafeLoader):
    """Read with the scanner of PyYAML, whose errors quote the faulty line."""


_UserLoader.add_constructor("tag:yaml.org,2002:binary", _construct_binary)

_FastUserLoader = None
if yaml.__with_libyaml__:
    _Composer = yaml.composer.Composer

    # ``yaml.SafeLoader`` may be another class: some programs put CSafeLoader there.
    class _LibyamlLoader(yaml.cyaml.CParser, yaml.loader.SafeLoader):
        """Scan with libyaml, and do all else as SafeLoader does."""

        def __init__(self, stream):
            yaml.cyaml.CParser.__init__(self, stream)
            _Composer.__init__(self)
            yaml.constructor.SafeConstructor.__init__(self)
            yaml.resolver.Resolver.__init__(self)

        # CParser would compose the nodes in C and not call ``compose_node``.
        get_single_node = _Composer.get_single_node

    class _FastUserLoader(_UserNodes, _LibyamlLoader):
        """Read what both scanners read alike, several times as fast."""

        # One table, so a value does not depend on the scanner that read it.
        yaml_constructors = _UserLoader.yaml_constructors


def _check_tag_edge(loader, node, mapping_key):
    """Reject a compound string used as a value even after a valid key use."""
    explicit = node in loader.explicit_nodes
    if (
        explicit and not mapping_key and node.tag == _TAG + "str"
        and not isinstance(node, yaml.ScalarNode)
    ):
        _invalid_tag(node)
    return explicit


def _is_sexagesimal_overflow(node: object, exc: yaml.constructor.ConstructorError) -> bool:
    """Detect PyYAML >=6.0.5 sexagesimal place-limit overflow on ``!!int`` scalars."""
    cause = exc.__cause__ if isinstance(exc, InvalidScalarError) else exc
    return (
        isinstance(node, yaml.ScalarNode)
        and node.tag == _TAG + "int"
        and isinstance(cause, yaml.constructor.ConstructorError)
        and cause.context == "while constructing a sexagesimal int"
    )


def _construct_checked(loader, node, description: str):
    """Construct *node*, mapping PyYAML sexagesimal overflow to ``GraphError``."""
    try:
        return loader.construct_object(node)
    except yaml.constructor.ConstructorError as exc:
        if _is_sexagesimal_overflow(node, exc):
            raise GraphError(
                f"Configuration {description} cannot be represented as text."
            ) from exc
        raise


def _refuse_duplicate_keys(loader, root):
    """Check authored pairs before merge expansion obscures their origin."""
    visited = set()

    def visit(node, path, *, mapping_key=False, in_key=False):
        explicit = _check_tag_edge(loader, node, mapping_key)
        if id(node) in visited:
            return
        visited.add(id(node))
        # Compound string keys must report authored duplicates before coercion.
        defer = explicit and (
            node.tag in {_TAG + "omap", _TAG + "pairs"}
            or (mapping_key and node.tag == _TAG + "str")
        )
        if explicit and not defer:
            _check_explicit_tag(loader, node)
        if isinstance(node, yaml.ScalarNode):
            # Style extraction can skip bare values. Check their tags here
            # while the loader can cache the result for document construction.
            _construct_checked(
                loader, node, "mapping key" if in_key else "integer value"
            )
            return
        elif isinstance(node, yaml.SequenceNode):
            for index, item in enumerate(node.value):
                visit(item, f"{path}[{index}]", in_key=in_key)
        elif isinstance(node, yaml.MappingNode):
            seen = {}
            for index, (key, value) in enumerate(node.value):
                child = f"{path}.<<" if path else "<<"
                if key.tag == _MERGE:
                    _check_merge(key, value)
                elif not isinstance(key, yaml.ScalarNode):
                    visit(key, path, mapping_key=True, in_key=True)
                elif key in loader.explicit_nodes:
                    _check_explicit_tag(loader, key, mapping_key=True)
                if key.tag != _MERGE:
                    # SafeConstructor retags '=' as a string in flatten_mapping.
                    name = (
                        key.value
                        if _is_value_key(key)
                        else _construct_checked(loader, key, "mapping key")
                    )
                    try:
                        hash(name)
                    except TypeError as exc:
                        raise yaml.constructor.ConstructorError(
                            "while constructing a mapping", node.start_mark,
                            "found unhashable key", key.start_mark,
                        ) from exc
                    _check_mapping_key(name)
                    label = key.value if isinstance(key, yaml.ScalarNode) else name
                    child = f"{path}.{label}" if path else str(label)
                    mark = loader.alias_marks.get((id(node), index), key.start_mark)
                    if name in seen:
                        raise DuplicateKeyError(child, seen[name], mark)
                    seen[name] = mark
                visit(value, child, in_key=in_key)
        # Collection constructors can flatten merges. Check their authored
        # children first, then exhaust even deferred SafeLoader constructors.
        if explicit:
            if defer:
                _check_explicit_tag(loader, node, mapping_key=mapping_key)
            loader.construct_object(node, deep=True)

    visit(root, "")


class _ReadStream:
    """What a stream holds, to be read again as PyYAML reads it.

    PyYAML reads a stream in pieces. Bytes that cannot be decoded are a fault of the
    piece they are in, and the error gives the line where that piece begins.
    """

    def __init__(self, stream):
        self.name = getattr(stream, "name", "<file>")  # for the errors
        self.fault = None
        self._pieces = []
        try:
            while not self._pieces or self._pieces[-1]:
                self._pieces.append(stream.read(4096))
        except Exception as exc:  # raised again in ``read``, at its place
            self.fault = exc
        self._next = iter(self._pieces)

    def text(self):
        """Return the whole text, or None if there is a fault or a piece is no text."""
        if self.fault or not all(isinstance(piece, str) for piece in self._pieces):
            return None
        return "".join(self._pieces)

    def read(self, _size):
        piece = next(self._next, None)
        if piece is None and self.fault:
            raise self.fault
        return piece


def _load_with(loader_class, source, limit):
    loader = loader_class(source)
    try:
        root = loader.checked_root(limit)
        if root is None:
            return None
        doc = loader.construct_document(root)
        check_renderable_int_values(doc)
        return doc
    except RecursionError as exc:
        raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.") from exc
    finally:
        loader.dispose()


def load_user_yaml(text_or_stream: Any, *, limit=MAX_REPEATED_ENTRIES) -> Any:
    """Read user configuration with unique explicit keys and normal YAML merges.

    libyaml reads the text first. Where the two scanners can differ, and where anything
    is wrong, PyYAML's own scanner reads it again: the result and the words of an error
    are always those of PyYAML.
    """
    source = text = text_or_stream
    if hasattr(source, "read"):
        source = _ReadStream(source)
        text = source.text()
    if (
        _FastUserLoader is not None
        and isinstance(text, str)
        and not _READ_DIFFERENTLY.search(text)
    ):
        try:
            return _load_with(_FastUserLoader, text, limit)
        except Exception:  # read again below, for the error
            pass
    return _load_with(_UserLoader, source, limit)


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
