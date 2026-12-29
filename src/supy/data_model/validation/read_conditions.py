"""Compile the activation graph from the ``read_when`` declarations on the schema.

The declarations live on the data-model classes (``json_schema_extra``; the
format is documented in ``supy.data_model.core.read_when``). This module reads
them, checks them against the schema, and builds the activation graph: its
sources (the switches the declarations name), its gated nodes (every field
position whose read condition is not "always"), and, for a configuration,
whether a field is read (gh#2672).

The graph is a build product of the schema and is never stored. Both the
validation engine's live-model shape check (gh#2687) and the pre-check
(gh#2686) read it directly, and ``test/unit/test_read_conditions.py`` checks
the compiler and the schema declarations against model source.
"""

from __future__ import annotations

from collections.abc import Callable, Collection, Iterable, Iterator, Mapping
from dataclasses import dataclass, field
from enum import Enum
from functools import cache, cached_property, lru_cache
import math
import re
import types
from typing import TYPE_CHECKING, Annotated, Any, Literal, Union, get_args, get_origin

from pydantic import BaseModel

from ..core.physics_families import PHYSICS_PUBLIC_KEY_ALIASES, resolve_scalar_name
from ..core.read_when import (
    AUTHORED_WHEN_KEY,
    READ_WHEN_FIELDS_KEY,
    READ_WHEN_KEY,
    REQUIRED_WHEN_FIELDS_KEY,
    REQUIRED_WHEN_KEY,
)
from ..core.type import RefValue
from .problem_codes import FIELD_MISSING, FIELD_NEEDED_BY_SCHEME

if TYPE_CHECKING:
    from .condition_logic import Comparison
    from .expectations import BoundExpectation
    from .provisions import Edge, Provisions, Route
    from .value_uses import BoundUse

__all__ = [
    "ActivationGraph",
    "Atom",
    "DeclarationSite",
    "ReadConditionError",
    "absent_field_code",
    "absent_fields_code",
    "compile_activation_graph",
    "compile_class",
    "condition_at",
    "with_option",
]

_VALUE_OPS = ("in", "not_in")
_COMPARE_OPS = ("gt", "lt")
#: The list positions at the end of the path of a list item.
_LIST_ITEMS = re.compile(r"(\.\*)+$")
_INDEX = re.compile(r"\[(\d+)\]")


class ReadConditionError(ValueError):
    """A ``read_when`` declaration that the compiler cannot accept."""


@dataclass(frozen=True)
class Atom:
    """One test on one switch value, or on a sum of values.

    ``paths`` holds one path, or several for a sum. ``op`` is ``in``,
    ``not_in``, ``gt`` or ``lt``. ``operand`` is a frozenset of resolved values
    for ``in`` / ``not_in`` and a float for ``gt`` / ``lt``. For a switch,
    ``domain`` holds every value it can take (enum codes, or both booleans)
    and ``boolean`` says which kind it is; a value outside it is treated as
    unreadable.
    """

    paths: tuple[str, ...]
    op: str
    operand: Any
    domain: frozenset | None = None
    boolean: bool = False


def describes_source(path: str) -> bool:
    """Return whether *path* tells where a value comes from (``ref``), not a value."""
    return "ref" in path.split(".")


def _choices(atom: Atom) -> frozenset[Any]:
    """Return the choices of an option with which *atom* holds."""
    if atom.op == "in":
        return atom.operand
    if atom.op == "not_in" and atom.domain is not None:
        return atom.domain - atom.operand
    raise ReadConditionError(f"{atom.paths[0]!r} has no list of choices")


# A condition in disjunctive normal form: any of the conjunctions holds, a
# conjunction holding when all its atoms hold. () is never; ((),) is always.
Conjunction = tuple[Atom, ...]
Condition = tuple[Conjunction, ...]
ALWAYS: Condition = ((),)
NEVER: Condition = ()


def _or(ways: Iterable[tuple]) -> Condition:
    """Join ways, without those that ask for more than another one."""
    distinct = {frozenset(way): way for way in ways}
    return tuple(
        way for tests, way in distinct.items() if not any(o < tests for o in distinct)
    )


def with_option(condition: Condition, path: str, codes: Iterable[int]) -> Condition:
    """Remaining alternatives for a named physics scheme or setting."""
    codes = tuple(codes)
    return _or(
        tuple(a for a in way if a.paths != (path,))
        for way in condition
        if any(all(c in _choices(a) for a in way if a.paths == (path,)) for c in codes)
    )


def condition_at(condition: Condition, view: Any, place: str) -> bool | None:
    """Evaluate a receipt condition at the indices of a concrete field."""
    segments, _ = _parse_path(place)
    return _evaluate(condition, view, list(segments))


def _and(left: Condition, right: Condition) -> Condition:
    """Conjoin two conditions, keeping the result in disjunctive normal form.

    A way that asks for all that another way asks for, and more, adds nothing and
    is left out: a field read with STEBBS, in a block read with STEBBS or with
    EHC, depends on STEBBS alone.
    """
    ways = {}
    for a in left:
        for b in right:
            merged = tuple(dict.fromkeys(a + b))
            if merged not in ways and _can_hold(merged):
                ways[merged] = frozenset(merged)
    # Only shorter ways can subsume a way. Return the original tuples
    # (including distinct orders of the same atoms) in insertion order.
    kept = set()
    for size in sorted({len(atoms) for atoms in ways.values()}):
        group = {
            atoms
            for atoms in ways.values()
            if len(atoms) == size and not any(other < atoms for other in kept)
        }
        kept.update(group)
    return tuple(way for way, atoms in ways.items() if atoms in kept)


def _can_hold(way: Conjunction) -> bool:
    """Return whether every switch has a value that all tests in *way* allow."""
    allowed: dict[tuple[str, ...], frozenset] = {}
    for atom in way:
        if atom.domain is not None:
            values = atom.operand if atom.op == "in" else atom.domain - atom.operand
            allowed[atom.paths] = allowed.get(atom.paths, atom.domain) & values
    return all(allowed.values())


# --- annotations ---------------------------------------------------------


def _arms(annotation: Any) -> list[Any]:
    """Return the non-None arms of *annotation*, with Annotated unwrapped."""
    while get_origin(annotation) is Annotated:
        annotation = get_args(annotation)[0]
    if get_origin(annotation) in {Union, types.UnionType}:
        out: list[Any] = []
        for arg in get_args(annotation):
            if arg is not type(None):
                out.extend(_arms(arg))
        return out
    return [annotation]


def _is_model(arm: Any) -> bool:
    return (
        isinstance(arm, type)
        and issubclass(arm, BaseModel)
        and not issubclass(arm, RefValue)
    )


def _held_model(annotation: Any) -> tuple[type[BaseModel] | None, int]:
    """Return (model class held by a field, how many lists it is held in)."""
    for arm in _arms(annotation):
        if _is_model(arm):
            return arm, 0
        if get_origin(arm) is list:
            held, lists = _held_model(get_args(arm)[0])
            if held is not None:
                return held, lists + 1
    return None, 0


def holds_model_list(annotation: Any) -> bool:
    """Return whether a field so annotated holds a list of models, not one model."""
    return _held_model(annotation)[1] > 0


def _leaf_kind(annotation: Any) -> tuple[str, type[Enum] | None]:
    """Classify a switch annotation as ``enum``, ``bool``, ``number`` or ``other``."""
    arms = _arms(annotation)
    for arm in arms:
        if isinstance(arm, type) and issubclass(arm, Enum):
            return "enum", arm
    if any(arm is bool for arm in arms):
        return "bool", None
    if any(
        arm in {int, float}
        or (
            get_origin(arm) is Literal
            and all(type(value) in {int, float} for value in get_args(arm))
        )
        for arm in arms
    ):
        return "number", None
    return "other", None


# --- parsing a declaration -----------------------------------------------


def _where(owner: type[BaseModel], field_name: str | None) -> str:
    return f"{owner.__name__}.{field_name}" if field_name else owner.__name__


def _parse_atom(raw: Any, where: str) -> tuple[tuple[str, ...], str, Any]:
    if not isinstance(raw, Mapping):
        raise ReadConditionError(
            f"{where}: read_when atom must be a mapping, got {raw!r}"
        )
    ops = [op for op in (*_VALUE_OPS, *_COMPARE_OPS) if op in raw]
    if len(ops) != 1:
        raise ReadConditionError(
            f"{where}: read_when atom needs exactly one of in/not_in/gt/lt, got {raw!r}"
        )
    op = ops[0]
    if "path" in raw and "sum" not in raw:
        paths = (raw["path"],)
    elif "sum" in raw and "path" not in raw and op in _COMPARE_OPS:
        if not isinstance(raw["sum"], list):
            raise ReadConditionError(
                f"{where}: read_when 'sum' must be a list of paths, got {raw['sum']!r}"
            )
        paths = tuple(raw["sum"])
    else:
        raise ReadConditionError(
            f"{where}: read_when atom needs 'path', or 'sum' with gt/lt, got {raw!r}"
        )
    extra = set(raw) - {"path", "sum", op}
    if extra or not paths or not all(isinstance(p, str) and p for p in paths):
        raise ReadConditionError(f"{where}: malformed read_when atom {raw!r}")
    return paths, op, raw[op]


def _parse(raw: Any, where: str) -> tuple[tuple[tuple[str, ...], str, Any], ...]:
    """Parse a stored ``read_when`` value into raw conjunctions (not yet resolved)."""
    if not isinstance(raw, Mapping) or set(raw) != {"any_of"}:
        raise ReadConditionError(
            f"{where}: read_when must be a mapping with the single key 'any_of', got {raw!r}"
        )
    conjunctions = raw["any_of"]
    if not isinstance(conjunctions, list) or not all(
        isinstance(c, list) for c in conjunctions
    ):
        raise ReadConditionError(
            f"{where}: read_when 'any_of' must be a list of lists of atoms"
        )
    return tuple(tuple(_parse_atom(a, where) for a in c) for c in conjunctions)


@dataclass(frozen=True)
class ClassDeclarations:
    """What one data-model class declares, with relative paths still relative.

    A field redefined by a subclass repeats its base class's declarations
    (the compiler refuses one that drops any of them); a class default applies to
    fields declaring nothing.
    """

    default: tuple | None
    fields: dict[str, tuple]
    child_overrides: dict[str, dict[str, tuple]]
    authored: dict[str, tuple]
    required: dict[str, tuple]
    required_children: dict[str, dict[str, tuple]]
    required_default: tuple | None = None


def _extra(info: Any) -> Mapping[str, Any]:
    extra = getattr(info, "json_schema_extra", None)
    return extra if isinstance(extra, Mapping) else {}


def _base_declaration(
    cls: type[BaseModel], name: str, key: str = READ_WHEN_KEY
) -> tuple | None:
    """Return the declaration (*key*) a base class makes for a field *cls* redefines.

    Used only to refuse a redefinition that drops it: the exported JSON Schema
    carries each concrete field's own metadata and no class hierarchy, so a
    condition has to be written on every field that redefines it.
    """
    for base in cls.__mro__[1:]:
        if (
            isinstance(base, type)
            and issubclass(base, BaseModel)
            and base is not BaseModel
            and name in base.model_fields
        ):
            decl = compile_class(base)
            found = {
                AUTHORED_WHEN_KEY: decl.authored,
                READ_WHEN_KEY: decl.fields,
                READ_WHEN_FIELDS_KEY: decl.child_overrides,
                REQUIRED_WHEN_KEY: decl.required,
                REQUIRED_WHEN_FIELDS_KEY: decl.required_children,
            }[key]
            return found.get(name)
    return None


def _child_overrides(
    info: Any, extra: Mapping[str, Any], key: str, where: str
) -> dict[str, tuple] | None:
    """Parse a per-child override (``read_when_fields``)."""
    if key not in extra:
        return None
    held, _ = _held_model(info.annotation)
    per_child = extra[key]
    if held is None or not isinstance(per_child, Mapping):
        raise ReadConditionError(
            f"{where}: {key} needs a field holding a model and a mapping"
        )
    unknown = sorted(set(per_child) - set(held.model_fields))
    if unknown:
        raise ReadConditionError(
            f"{where}: {key} names fields {held.__name__} does not have: {unknown}"
        )
    return {
        child: _parse(cond, f"{where}.{key}.{child}")
        for child, cond in per_child.items()
    }


_DECLARATION_KEYS = (
    AUTHORED_WHEN_KEY,
    READ_WHEN_KEY, READ_WHEN_FIELDS_KEY, REQUIRED_WHEN_KEY, REQUIRED_WHEN_FIELDS_KEY,
)


@cache
def compile_class(cls: type[BaseModel]) -> ClassDeclarations:
    """Parse the declarations one class carries (cached per class)."""
    class_extra = cls.model_config.get("json_schema_extra")
    default = None
    if isinstance(class_extra, Mapping) and READ_WHEN_KEY in class_extra:
        default = _parse(class_extra[READ_WHEN_KEY], _where(cls, None))
    required_default = None
    if isinstance(class_extra, Mapping) and REQUIRED_WHEN_KEY in class_extra:
        required_default = _parse(
            class_extra[REQUIRED_WHEN_KEY], f"{_where(cls, None)}.required_when"
        )
    fields: dict[str, tuple] = {}
    overrides: dict[str, dict[str, tuple]] = {}
    authored: dict[str, tuple] = {}
    required: dict[str, tuple] = {}
    required_children: dict[str, dict[str, tuple]] = {}
    for name, info in cls.model_fields.items():
        extra = _extra(info)
        where = _where(cls, name)
        if AUTHORED_WHEN_KEY in extra:
            authored[name] = _parse(extra[AUTHORED_WHEN_KEY], f"{where}.authored_when")
        if READ_WHEN_KEY in extra:
            fields[name] = _parse(extra[READ_WHEN_KEY], where)
        if REQUIRED_WHEN_KEY in extra:
            required[name] = _parse(extra[REQUIRED_WHEN_KEY], f"{where}.required_when")
        presence = _child_overrides(info, extra, REQUIRED_WHEN_FIELDS_KEY, where)
        if presence is not None:
            required_children[name] = presence
        parsed = _child_overrides(info, extra, READ_WHEN_FIELDS_KEY, where)
        if parsed is not None:
            overrides[name] = parsed
        for key in _DECLARATION_KEYS:
            base = _base_declaration(cls, name, key)
            if base is None:
                continue
            if key not in extra:
                raise ReadConditionError(
                    f"{where}: redefines a field whose base class declares {key}; "
                    "declare it on this field too, so the exported schema carries it"
                )
            if key in {READ_WHEN_FIELDS_KEY, REQUIRED_WHEN_FIELDS_KEY}:
                entries = overrides if key == READ_WHEN_FIELDS_KEY else required_children
                dropped = sorted(set(base) - set(entries.get(name, {})))
                if dropped:
                    raise ReadConditionError(
                        f"{where}: redefines a field whose base class declares {key} "
                        f"for {dropped}; declare those entries on this field too"
                    )
    return ClassDeclarations(
        default,
        fields,
        overrides,
        authored,
        required,
        required_children,
        required_default,
    )


# --- resolving paths and values against the schema -----------------------


def _schema_leaf(root: type[BaseModel], pattern: str) -> Any:
    """Return the field info at *pattern* (``*`` for a list item), or raise KeyError."""
    cls: type[BaseModel] | None = root
    info: Any = None
    segments = pattern.split(".")
    i = 0
    while i < len(segments):
        seg = segments[i]
        if cls is None or seg not in cls.model_fields:
            raise KeyError(pattern)
        info = cls.model_fields[seg]
        held, lists = _held_model(info.annotation)
        for _ in range(lists):
            if i + 1 >= len(segments) or segments[i + 1] != "*":
                raise KeyError(pattern)
            i += 1
        cls = held
        i += 1
    return info


def _resolve_values(
    leaf: str, kind: str, enum_cls: type[Enum] | None, values: Any, where: str
) -> frozenset:
    if not isinstance(values, list) or not values:
        raise ReadConditionError(
            f"{where}: in/not_in needs a non-empty list, got {values!r}"
        )
    out = set()
    for value in values:
        if kind == "enum":
            if not isinstance(value, str):
                raise ReadConditionError(
                    f"{where}: switch '{leaf}' values are written by name, got {value!r}"
                )
            try:
                # A physics option has a code; one that is a text (``utc``) has none.
                code = (
                    value
                    if all(isinstance(option.value, str) for option in enum_cls)
                    else resolve_scalar_name(leaf, value)
                )
            except ValueError as exc:
                raise ReadConditionError(f"{where}: {exc}") from None
            if code not in {m.value for m in enum_cls}:
                raise ReadConditionError(
                    f"{where}: switch '{leaf}' has no value {value!r}"
                )
            out.add(code)
        elif kind == "bool":
            if not isinstance(value, bool):
                raise ReadConditionError(
                    f"{where}: switch '{leaf}' takes true/false, got {value!r}"
                )
            out.add(value)
        else:
            if isinstance(value, bool) or not isinstance(value, (int, float)):
                raise ReadConditionError(
                    f"{where}: '{leaf}' takes numbers, got {value!r}"
                )
            out.add(float(value))
    return frozenset(out)


def _resolve_atom(
    root: type[BaseModel],
    raw: tuple[tuple[str, ...], str, Any],
    owner_pattern: str,
    where: str,
) -> Atom:
    paths, op, operand = raw
    resolved = tuple(
        (f"{owner_pattern}{p}" if owner_pattern else p[1:]) if p.startswith(".") else p
        for p in paths
    )
    kinds = []
    for pattern in resolved:
        try:
            annotation = _schema_leaf(root, pattern).annotation
        except KeyError:
            raise ReadConditionError(
                f"{where}: read_when refers to {pattern!r}, which the schema does not have"
            ) from None
        kinds.append((pattern.rsplit(".", 1)[-1], *_leaf_kind(annotation)))
    if op in _COMPARE_OPS:
        if any(kind != "number" for _, kind, _ in kinds):
            raise ReadConditionError(
                f"{where}: {op} needs numeric fields, got {resolved}"
            )
        if isinstance(operand, bool) or not isinstance(operand, (int, float)):
            raise ReadConditionError(f"{where}: {op} needs a number, got {operand!r}")
        return Atom(resolved, op, float(operand))
    leaf, kind, enum_cls = kinds[0]
    if kind == "other":
        raise ReadConditionError(
            f"{where}: {resolved[0]!r} is not a switch (enum, boolean or number)"
        )
    domain = None
    if kind == "enum":
        domain = frozenset(m.value for m in enum_cls)
    elif kind == "bool":
        domain = frozenset({True, False})
    return Atom(
        resolved,
        op,
        _resolve_values(leaf, kind, enum_cls, operand, where),
        domain,
        kind == "bool",
    )


def _resolve(
    root: type[BaseModel], raw: tuple, owner_pattern: str, where: str
) -> Condition:
    return tuple(
        tuple(_resolve_atom(root, a, owner_pattern, where) for a in conj)
        for conj in raw
    )


# --- the graph -----------------------------------------------------------


@dataclass(frozen=True)
class DeclarationSite:
    """One place a read condition is written in the schema.

    ``field`` is None for a class default (``model_config``); ``child`` is set
    for a per-child override written under ``read_when_fields`` on ``field``.
    ``raw`` is the parsed declaration, paths still as written.
    """

    owner: type[BaseModel]
    field: str | None
    child: str | None
    raw: tuple = field(compare=False, hash=False)

    @property
    def name(self) -> str:
        """Readable name, e.g. ``InitialStates.roofs[temperature]``."""
        base = _where(self.owner, self.field)
        return f"{base}[{self.child}]" if self.child else base


@dataclass(frozen=True)
class FieldNode:
    """One field position in the schema and its effective read condition.

    ``parent`` is the path of the field holding this one ("" at the root),
    ``owner_path`` the pattern relative paths resolve against, ``site`` the
    declaration that supplied this field's own condition (None when it
    declares nothing and its class has no default) and ``override`` the
    per-child override applied at this position, if any.
    """

    path: str
    owner: type[BaseModel]
    name: str
    condition: Condition
    parent: str = ""
    owner_path: str = ""
    site: DeclarationSite | None = None
    override: DeclarationSite | None = None
    presence_condition: Condition = ALWAYS
    authored_condition: Condition = NEVER


@dataclass
class ActivationGraph:
    """Sources, gated nodes and the read condition of every field position."""

    nodes: dict[str, FieldNode]
    sources: frozenset[str] = field(default_factory=frozenset)
    authored_containers: frozenset[str] = field(default_factory=frozenset)
    edges: dict[str, frozenset[str]] = field(default_factory=dict)
    # Every declaration the compiler read, once each, in walk order.
    sites: tuple[DeclarationSite, ...] = ()
    root: type[BaseModel] | None = None

    @cached_property
    def uses(self) -> dict[str, BoundUse]:
        """The declared uses of values, by the address of their result.

        Compiled when first asked for, from ``value_uses`` on the classes that
        the nodes come from (``supy.data_model.core.value_use``).
        """
        from .value_uses import (  # ruff: ignore[import-outside-top-level]
            compile_uses,
        )

        return compile_uses(self)

    def uses_of(self, address: str) -> tuple[str, ...]:
        """Return the uses that take the value at *address*, whatever the options."""
        return tuple(
            use.address
            for use in self.uses.values()
            if any(read.address == address for read in use.reads)
        )

    def used_when(self, address: str) -> Condition:
        """Return the condition under which a declared use takes the value at *address*.

        It covers the declared uses alone. A field may be read elsewhere, so
        this can be narrower than its ``read_when``, never wider.
        """
        ways: list[Conjunction] = []
        for use in self.uses.values():
            for read in use.reads:
                if read.address == address:
                    ways += _and(use.condition, read.condition)
        return tuple(
            w for w in dict.fromkeys(ways) if not any(set(o) < set(w) for o in ways)
        )

    # --- what must hold between the values (``core.expectation``)

    @cached_property
    def expectations(self) -> dict[str, BoundExpectation]:
        """The declared expectations at each place, in the order of judging."""
        from .expectations import (  # ruff: ignore[import-outside-top-level]
            compile_expectations,
        )

        return compile_expectations(self)

    # --- what the fields provide to (``core.provides_to``)
    #
    # Compiled when first asked for, so that a mistake there stops only those
    # who ask. The conditions above do not depend on it.

    @cached_property
    def provisions(self) -> Provisions:
        """Every edge from the fields to the processes and results, and on from there."""
        from .provisions import (  # ruff: ignore[import-outside-top-level]
            compile_provisions,
        )

        return compile_provisions(self)

    def provides_to(self, address: str) -> tuple[Edge, ...]:
        """Return what takes the field, result or process at *address*."""
        return self.provisions.by_source.get(self._known(address), ())

    def output_routes(
        self, address: str, *, max_links: int = 1, max_steps: int = 1
    ) -> Iterator[Route]:
        """Yield direct receipts first, then possible routes within both limits.

        A process start includes its own outputs at step zero.
        A receipt with no direct outputs may still lead to later outputs.
        Timing contains the cumulative step, pass and run-time restriction
        at each transfer. An unnarrowed receipt lists candidate outputs.
        """
        from .provisions import output_routes  # ruff: ignore[import-outside-top-level]

        return output_routes(self, self._known(address), max_links, max_steps)

    def comes_from(self, address: str) -> tuple[Edge, ...]:
        """Return what the process, result or output variable at *address* takes."""
        return self.provisions.by_target.get(self._known(address), ())

    def _known(self, address: str) -> str:
        """Return the pattern of *address*; raise KeyError if the graph has none."""
        path, at, result = address.partition("@")
        address = pattern_of(path) + at + result
        if not (
            address in self.nodes
            or address in self.provisions.by_source
            or address in self.provisions.by_target
        ):
            raise KeyError(address)
        return address

    @cached_property
    def value_fields(self) -> tuple[str, ...]:
        """The positions that hold a value: no block, and not the source of a value."""
        holders = {node.parent for node in self.nodes.values()}
        return tuple(
            path
            for path in self.nodes
            if path not in holders and not describes_source(path)
        )

    @cached_property
    def undeclared(self) -> tuple[str, ...]:
        """The value fields that do not say what takes them."""
        from .provisions import undeclared  # ruff: ignore[import-outside-top-level]

        return undeclared(self, self.provisions)

    def derived_condition(self, path: str) -> Condition:
        """Return when the field at *path* is read, going by what takes it.

        It stands beside :meth:`condition`, the shipped ``read_when``, which stays
        in charge. For a field that does not say what takes it, it means nothing.
        """
        from .provisions import (  # ruff: ignore[import-outside-top-level]
            derived_condition,
        )

        return derived_condition(self.provides_to(path), pattern_of(path))

    def compare_with_derived(self, path: str) -> Comparison:
        """Compare the derived condition (the first) with the shipped one, exactly."""
        from .condition_logic import (  # ruff: ignore[import-outside-top-level]
            allowed_values,
            compare_conditions,
        )

        return compare_conditions(
            self.derived_condition(path),
            self.condition(path),
            lambda source, atom: allowed_values(self, source, atom),
        )

    def checks_of(self, path: str) -> tuple[str, ...]:
        """Return the IDs of the validation rules that judge the field at *path*."""
        from .catalogue import RulesRegistry  # ruff: ignore[import-outside-top-level]

        path = self.nodes[pattern_of(path)].path
        return tuple(
            rule_id
            for rule_id, rule in sorted(RulesRegistry.catalogue().items())
            if path
            in {*rule.judges_alone, *rule.judges_together, *rule.judges_on_load}
        )

    @property
    def gated(self) -> dict[str, Condition]:
        """Positions whose condition is not 'always read'."""
        return {p: n.condition for p, n in self.nodes.items() if n.condition != ALWAYS}

    def condition(self, path: str) -> Condition:
        """Return the condition at a concrete or pattern path."""
        return self.nodes[pattern_of(path)].condition

    def is_read(self, config: Any, path: str) -> bool | None:
        """Return whether the field at concrete *path* is read under *config*.

        *path* may be written as the engine writes it (``sites[0].x``) or with
        dots (``sites.0.x``). The answer is None when a switch it depends on
        cannot be read as a valid value (missing, malformed): what to do then
        is a later step, and this step compares valid configurations only.

        *config* is a ``SUEWSConfig``, or a mapping in the shape the model is
        built from: ``model.physics`` flattened by
        ``physics_families.flatten_physics_in_config`` (one value per switch,
        bare or under ``value``), in current spellings (the validator
        converts an older label at its entry and renames nothing afterwards).
        A mapping that still holds the nested physics families of the public YAML
        (``storage_heat: {ohm: ...}``) has no single value at a declared
        switch path, so a condition that depends on one answers None. A
        mapping also holds values as written, before the model coerces them: a
        boolean switch written as ``1`` (which the model and the bridge accept
        as on) is not a boolean here, so a condition on it answers None.
        """
        return condition_at(self.nodes[pattern_of(path)].condition, config, path)

    def is_authored_required(self, config: Any, path: str) -> bool | None:
        """Return whether the schema requires this field in authored input."""
        return condition_at(self.nodes[pattern_of(path)].authored_condition, config, path)

    def ways(self, path: str, *, apart_from: Collection[str] = ()) -> Condition:
        """Return the ways in which the field at *path* can be needed.

        A field that is needed with one option or with another has two ways.
        Those that a value in *apart_from* has a part in are left out.
        """
        return tuple(
            way
            for way in self.nodes[pattern_of(path)].presence_condition
            if _sources_of((way,)).isdisjoint(apart_from)
        )

    def choices_that_need(self, path: str, option: str) -> frozenset[Any]:
        """Return the choices of *option* by which the field at *path* is needed.

        Each way in which the field can be needed adds the choices that it
        accepts. A way that does not look at the option adds none, so the field
        can still be needed with a choice that is left out. An option that is
        compared with a bound, such as a surface fraction, has no choices and
        raises.
        """
        choices: set[Any] = set()
        for way in self.ways(path):
            tests = [atom for atom in way if atom.paths == (option,)]
            if tests:
                choices |= frozenset.intersection(*map(_choices, tests))
        return frozenset(choices)

    def is_required(
        self, config: Any, path: str, *, apart_from: Collection[str] = ()
    ) -> bool | None:
        """Return whether a missing/null post-model-defaults value must be reported.

        Combines read activation with schema presence requirements. Unknown
        sources give None, never a claim that a value is required.
        *apart_from* is as for :meth:`ways`.
        """
        segments, _ = _parse_path(path)
        return _evaluate(self.ways(path, apart_from=apart_from), config, list(segments))

    def left_open_by(
        self,
        config: Any,
        path: str,
        wrong: Callable[[str], Collection[str]],
        *,
        apart_from: Collection[str] = (),
    ) -> tuple[str, ...]:
        """Return the wrong values that leave open whether *path* is needed.

        *config* is a configuration as for :meth:`is_read`, and *wrong* gives
        the unusable values that a path rests on. Such a value counts as
        unknown. It matters only where it can change the answer: not in a way
        that a usable value rules out, nor where usable values alone ask for
        the field, nor beside a way that is open for part of the same reasons.
        Each way is judged alone. So a wrong value also counts where any usable
        one would lead to the same answer, by different ways or within a sum.
        *apart_from* is as for :meth:`ways`.
        """
        segments = list(_parse_path(path)[0])
        reasons: dict[frozenset[Atom], list[str]] = {}
        for way in self.ways(path, apart_from=apart_from):
            by = {
                atom: [
                    value
                    for source in atom.paths
                    for value in wrong(".".join(_bind(source, segments)))
                ]
                for atom in way
            }
            unknown = frozenset(atom for atom in way if by[atom])
            usable = [
                _atom_holds(atom, config, segments) for atom in way if not by[atom]
            ]
            if False in usable:
                continue
            if unknown:
                reasons[unknown] = [value for atom in way for value in by[atom]]
            elif all(usable):
                return ()
        return tuple(
            dict.fromkeys(
                value
                for reason, values in reasons.items()
                if not any(other < reason for other in reasons)
                for value in values
            )
        )


def pattern_of(path: str) -> str:
    """Return the pattern of a concrete path (list indices become ``*``)."""
    return _parse_path(path)[1]


@lru_cache(maxsize=4096)
def schema_has_path(path: str) -> bool:
    """Return whether *path* names a position in the configuration schema.

    *path* is rooted at the document (``sites[0].properties.lat`` or
    ``sites.*.properties.lat``) and uses field names. A key below a field that
    holds a free-form mapping, and ``value`` or ``ref`` below a
    :class:`RefValue` field, are accepted; any other key the schema does not
    declare is not.
    """
    from ..core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    segments = _parse_path(path)[1].split(".")
    cls: type[BaseModel] | None = SUEWSConfig
    annotation: Any = None
    i = 0
    while i < len(segments):
        seg = segments[i]
        if cls is None:
            arms = _arms(annotation)
            if any(get_origin(arm) is dict or arm is Any for arm in arms):
                return True
            if any(
                isinstance(arm, type) and issubclass(arm, RefValue) for arm in arms
            ):
                return i == len(segments) - 1 and seg in {"value", "ref"}
            return False
        if seg not in cls.model_fields:
            return False
        annotation = cls.model_fields[seg].annotation
        held, lists = _held_model(annotation)
        for _ in range(lists):
            if i + 1 < len(segments) and segments[i + 1] != "*":
                return False
            i += 1
        cls = held
        i += 1
    return True


@lru_cache(maxsize=4096)
def schema_unit(path: str) -> str | None:
    """Return the unit the schema declares for the field at *path*, if it has one.

    *path* is rooted at the document, as for :func:`schema_has_path`. A field
    whose unit depends on another setting (``conditional_unit``) gives ``None``.
    """
    from ..core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

    try:
        return _extra(_schema_leaf(SUEWSConfig, pattern_of(path))).get("unit")
    except KeyError:
        return None


@lru_cache(maxsize=1 << 16)
def _parse_path(path: str) -> tuple[tuple[str, ...], str]:
    """Return the dotted segments of *path* and its pattern (cached, bounded LRU)."""
    concrete = _INDEX.sub(r".\1", path)
    pattern = re.sub(r"(?<=\.)\d+(?=\.|$)", "*", concrete)
    return tuple(concrete.split(".")), pattern


def _positions(
    root: type[BaseModel],
) -> Iterator[tuple[str, type[BaseModel], str, Any, type[BaseModel] | None, int]]:
    """Yield (owner path, owner class, field name, info, held model, lists around it)."""
    stack: list[tuple[str, type[BaseModel], tuple[type, ...]]] = [("", root, (root,))]
    while stack:
        owner_path, cls, lineage = stack.pop()
        for name, info in cls.model_fields.items():
            held, lists = _held_model(info.annotation)
            yield owner_path, cls, name, info, held, lists
            if held is not None and held not in lineage:
                child_path = f"{owner_path}{'.' if owner_path else ''}{name}"
                child_path += ".*" * lists
                stack.append((child_path, held, (*lineage, held)))


def _walk(
    root: type[BaseModel],
) -> tuple[dict[str, FieldNode], tuple[DeclarationSite, ...]]:
    """Compute every field position's effective condition, top down.

    Also returns every declaration site read on the way, once each.
    """
    nodes: dict[str, FieldNode] = {}
    sites: dict[tuple, DeclarationSite] = {}

    def site_of(cls: type[BaseModel], fld: str | None, child: str | None, raw: tuple):
        return sites.setdefault(
            (cls, fld, child), DeclarationSite(cls, fld, child, raw)
        )

    # inherited[owner path] = condition contributed by everything above it;
    # additions[(owner path, child)] = read_when_fields override for that child.
    inherited: dict[str, Condition] = {"": ALWAYS}
    # Owner paths hold inherited requirements; (owner, child) keys hold overrides.
    requirements: dict[str | tuple[str, str], Condition] = {"": ALWAYS}
    additions: dict[tuple[str, str], tuple[Condition, DeclarationSite]] = {}
    for owner_path, cls, name, _info, held, lists in _positions(root):
        decl = compile_class(cls)
        where = _where(cls, name)
        site = None
        if name in decl.fields:
            site = site_of(cls, name, None, decl.fields[name])
        elif decl.default is not None:
            site = site_of(cls, None, None, decl.default)
        own = ALWAYS if site is None else _resolve(root, site.raw, owner_path, where)
        cond = _and(inherited[owner_path], own)
        override = None
        if (owner_path, name) in additions:
            extra, override = additions[owner_path, name]
            cond = _and(cond, extra)
        path = f"{owner_path}{'.' if owner_path else ''}{name}"
        presence = _and(cond, requirements[owner_path])
        required = decl.required.get(name, decl.required_default)
        if required is not None:
            presence = _and(presence, _resolve(
                root, required, owner_path, f"{where}.required_when"
            ))
        presence = _and(presence, requirements.get((owner_path, name), ALWAYS))
        nodes[path] = FieldNode(
            path, cls, name, cond, _LIST_ITEMS.sub("", owner_path), owner_path, site, override, presence,
            _resolve(root, decl.authored[name], owner_path, f"{where}.authored_when")
            if name in decl.authored else NEVER,
        )
        if held is not None:
            child_owner = path + ".*" * lists
            inherited.setdefault(child_owner, cond)
            requirements.setdefault(child_owner, presence)
            for child, raw in decl.required_children.get(name, {}).items():
                requirements[child_owner, child] = _resolve(
                    root, raw, child_owner, f"{where}.required_when_fields.{child}"
                )
            for child, raw in decl.child_overrides.get(name, {}).items():
                additions[child_owner, child] = (
                    _resolve(
                        root, raw, child_owner, f"{where}.read_when_fields.{child}"
                    ),
                    site_of(cls, name, child, raw),
                )
    return nodes, tuple(sites.values())


def _sources_of(condition: Condition) -> set[str]:
    """Return every path a condition reads."""
    return {path for conj in condition for atom in conj for path in atom.paths}


def _check_wildcards(nodes: dict[str, FieldNode]) -> None:
    """Each ``*`` in a source path must stand for an index the node path also has."""
    for node in nodes.values():
        node_segments = node.path.split(".")
        for source in _sources_of(node.condition) | _sources_of(node.presence_condition) | _sources_of(node.authored_condition):
            source_segments = source.split(".")
            for i, seg in enumerate(source_segments):
                if seg == "*" and node_segments[: i + 1] != source_segments[: i + 1]:
                    raise ReadConditionError(
                        f"{_where(node.owner, node.name)}: {source!r} has a "
                        "list index the field does not share"
                    )


def _check_cycles(nodes: dict[str, FieldNode], sources: frozenset[str]) -> None:
    """Refuse a gate that depends, through other gates, on itself."""
    depends: dict[str, set[str]] = {}
    for source in sources:
        node = nodes.get(source)
        if node is not None:
            depends[source] = _sources_of(node.condition) | _sources_of(node.presence_condition) | _sources_of(node.authored_condition)
    state: dict[str, int] = {}

    def visit(path: str, trail: list[str]) -> None:
        if state.get(path) == 2:
            return
        if state.get(path) == 1:
            cycle = " -> ".join([*trail[trail.index(path) :], path])
            node = nodes[path]
            raise ReadConditionError(
                f"{_where(node.owner, node.name)}: read conditions form a cycle: {cycle}"
            )
        state[path] = 1
        for nxt in sorted(depends.get(path, ())):
            visit(nxt, [*trail, path])
        state[path] = 2

    for source in sorted(depends):
        visit(source, [])


@cache
def compile_activation_graph(root: type[BaseModel] | None = None) -> ActivationGraph:
    """Build the activation graph from the data-model classes (cached).

    Raises
    ------
    ReadConditionError
        For a declaration that is malformed, refers to a switch or value the
        schema does not have, or takes part in a cycle among gates. The
        message names the declaring field.
    """
    if root is None:
        from ..core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]

        root = SUEWSConfig
    nodes, sites = _walk(root)
    _check_wildcards(nodes)
    edges: dict[str, set[str]] = {}
    for node in nodes.values():
        for source in _sources_of(node.condition) | _sources_of(node.presence_condition) | _sources_of(node.authored_condition):
            edges.setdefault(source, set()).add(node.path)
    sources = frozenset(edges)
    _check_cycles(nodes, sources)
    authored_containers = {
        ".".join(node.path.split(".")[:depth])
        for node in nodes.values()
        if node.authored_condition != NEVER
        for depth in range(1, len(node.path.split(".")))
    }
    return ActivationGraph(
        nodes=nodes,
        authored_containers=frozenset(authored_containers),
        sources=sources,
        edges={s: frozenset(t) for s, t in edges.items()},
        sites=sites,
        root=root,
    )


# --- absent or null fields ----------------------------------------------

#: Where under a site a path written relative to that site can sit, nearest
#: first (the same places ``public_yaml_path`` roots such a path at).
_SITE_RELATIVE_ROOTS = ("properties.", "properties.land_cover.", "initial_states.", "")
#: Keys below a field that name its value or reference, not another field.
_ENTRY_KEYS = frozenset({"value", "ref"})


@lru_cache(maxsize=4096)
def _node_pattern(path: str) -> str | None:
    """Return the graph position *path* names, or None when it names none.

    *path* is public (``sites[0].properties.lat``), dotted (``sites.0.lat``),
    slash-separated as the engine-contract issues write it
    (``sites[0]/properties/lat``) or written relative to its site (``lat``,
    ``paved.emis``). A trailing ``value`` or ``ref`` key that is not itself a
    field, a trailing list index (an entry is read when its list is), and the
    public spellings of the physics switches
    (``model.physics.leaf_area_index``) name the field they belong to.
    """
    graph = compile_activation_graph()
    segments = list(_parse_path(path.strip().replace("/", "."))[1].split("."))
    if segments[:2] == ["model", "physics"] and len(segments) >= 3:
        segments[2] = PHYSICS_PUBLIC_KEY_ALIASES.get(segments[2], segments[2])
    while True:
        pattern = ".".join(segments)
        if pattern in graph.nodes:
            return pattern
        if segments[0] not in {"sites", "model"}:
            for root in _SITE_RELATIVE_ROOTS:
                candidate = f"sites.*.{root}{pattern}"
                if candidate in graph.nodes:
                    return candidate
        if len(segments) > 1 and segments[-1] in _ENTRY_KEYS:
            segments.pop()
            continue
        if len(segments) > 1 and segments[-1] == "*":
            # An entry of a list (``sites[0]``) is read when its list is.
            segments.pop()
            continue
        return None


def absent_field_code(path: str, *, unresolved: str = FIELD_NEEDED_BY_SCHEME) -> str:
    """Name the problem of a field at *path* that is absent or null (gh#2870).

    The field's read condition decides, not the rule or route that found it:
    ``field.missing`` for a field the model always reads (no ``read_when``
    condition, such as a physics switch or ``lat``), ``field.needed_by_scheme``
    for one it reads only under a selected option or other condition. Every
    producer of either code calls this, so an absent or null field carries the
    same code on every route.

    *path* is public, dotted or relative to its site (see
    :func:`_node_pattern`). A path that names no position in the schema (a
    forcing column, a list of fields) is named *unresolved*:
    ``field.needed_by_scheme`` unless the caller knows better, as the model
    check does when the schema itself reports the field missing.
    """
    pattern = _node_pattern(path) if path else None
    if pattern is None:
        return unresolved
    condition = compile_activation_graph().nodes[pattern].condition
    return FIELD_MISSING if condition == ALWAYS else FIELD_NEEDED_BY_SCHEME


def absent_fields_code(paths: Iterable[str]) -> str:
    """Name the problem of one finding that lists several absent or null fields.

    ``field.needed_by_scheme`` when any of *paths* is read only under a
    selected option or condition, otherwise ``field.missing``
    (:func:`absent_field_code`).
    """
    codes = {absent_field_code(path) for path in paths}
    return FIELD_NEEDED_BY_SCHEME if FIELD_NEEDED_BY_SCHEME in codes else FIELD_MISSING


# --- evaluation ----------------------------------------------------------


def _bind(source: str, node_segments: list[str]) -> list[str]:
    """Replace each ``*`` in *source* by the node's own index at that place."""
    return [
        node_segments[i] if seg == "*" else seg
        for i, seg in enumerate(source.split("."))
    ]


def _lookup(config: Any, segments: list[str]) -> Any:
    value = config
    for seg in segments:
        if value is None:
            return None
        if isinstance(value, RefValue):
            return None
        if isinstance(value, (list, tuple)):
            try:
                value = value[int(seg)]
            except (ValueError, IndexError):
                return None
        elif isinstance(value, Mapping):
            if "value" in value:
                return None
            value = value.get(seg)
        else:
            value = getattr(value, seg, None)
    if isinstance(value, RefValue) and value.ref is None:
        # Most values of a built model; there is nothing in them to classify.
        plain = value.value.value if isinstance(value.value, Enum) else value.value
        if type(plain) in {bool, int, float, str}:
            return plain
    if isinstance(value, RefValue) or (isinstance(value, Mapping) and "value" in value):
        from .rules.typed_view import classify_entry  # ruff: ignore[import-outside-top-level]

        value = classify_entry(value).or_none()
    return value


def _plain(value: Any, leaf: str, domain: frozenset[Any] | None = None) -> Any:
    """Return a comparable value: an enum code, a bool, a float, or None.

    *domain* holds the names of an option that has no codes.
    """
    if isinstance(value, Enum):
        value = value.value
    if domain and isinstance(value, str) and value in domain:
        return value
    if isinstance(value, bool):
        return value
    if isinstance(value, str):
        try:
            return resolve_scalar_name(leaf, value)
        except ValueError:
            return None
    if isinstance(value, (int, float)):
        return value
    return None


def _finite_number(value: Any) -> bool:
    """True for a number that converts to a finite float (not a boolean)."""
    if isinstance(value, bool):
        return False
    try:
        return math.isfinite(value)
    except OverflowError:  # an integer too large for a float
        return False


def _atom_holds(
    atom: Atom,
    config: Any,
    node_segments: list[str],
    look: Callable[[Any, list[str]], Any] = _lookup,
) -> bool | None:
    values = [
        _plain(look(config, _bind(p, node_segments)), p.rsplit(".", 1)[-1], atom.domain)
        for p in atom.paths
    ]
    if any(v is None for v in values):
        return None
    if atom.domain is None and not all(_finite_number(v) for v in values):
        return None  # a boolean, non-finite or unrepresentable number
    if atom.op in {"in", "not_in"}:
        value = values[0]
        # {0, 1} == {False, True} in Python, so the kind is checked apart.
        if atom.domain is not None and (
            isinstance(value, bool) != atom.boolean or value not in atom.domain
        ):
            return None
        return (value in atom.operand) == (atom.op == "in")
    # Add from left to right in the declared order, as the engine does;
    # ``sum`` would compensate rounding and can answer differently at a bound.
    total = float(values[0])
    for value in values[1:]:
        total += float(value)
    return total > atom.operand if atom.op == "gt" else total < atom.operand


def _evaluate(
    condition: Condition,
    config: Any,
    node_segments: list[str],
    look: Callable[[Any, list[str]], Any] = _lookup,
) -> bool | None:
    """Evaluate a condition; None when it depends on a value that cannot be read."""
    unknown = False
    for conj in condition:
        holds: bool | None = True
        for atom in conj:
            result = _atom_holds(atom, config, node_segments, look)
            if result is False:
                holds = False
                break
            if result is None:
                holds = None
        if holds is True:
            return True
        if holds is None:
            unknown = True
    return None if unknown else False
