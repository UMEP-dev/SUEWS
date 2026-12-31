"""Re-run load-time validation on a configuration before it leaves the data model.

Most data-model classes do not validate on assignment, so a loaded
configuration can be changed into a state the loader would refuse. Rather than
repeat each rule as a hand-written re-check at every exit, the configuration's
exits (``SUEWSConfig.validate_for_engine``, and through it ``to_df_state`` and
the engine handoff, and ``to_yaml``) call :func:`revalidate`, which re-runs the
loader's own validation on a snapshot of the live configuration. The snapshot
keeps the record of which fields were given (``model_fields_set``), because
validators read it: a plain ``model_dump`` would turn every default into an
explicit value and change what they check.

Only a whole configuration is checked. A component's own ``to_df_state``
(``Site.to_df_state`` and the like) serialises the component as it stands, as
before: a component does not know which configuration holds it, and many of
the rules that apply to it, and the context it was validated in, belong to
that configuration.

Objects admitted through a named bypass keep their admission level and are
not re-validated: ``model_construct`` (including
``SUEWSConfig.from_dict(..., use_conditional_validation=False)``) is
``unchecked``, and the legacy ``SUEWSConfig.from_df_state`` assembly is
``legacy_df_state``. The hand-written boundary checks still apply to them.

The gate validates; it does not replace the live object. Exporters serialise
the live object as before, once it has passed. What loading fills in on the
live object, ``SUEWSConfig.revalidate`` fills in again before it asks the gate.
Validation and serialisation are not one atomic step, so code that changes a
configuration from another thread while it is exported must hold its own lock.
"""

from collections.abc import Callable, Iterator
from contextlib import contextmanager
from contextvars import ContextVar
import enum
import math
from types import MappingProxyType
from typing import Any
import warnings
import weakref

from pydantic import BaseModel

from ._yaml_io import (
    _MAX_DEPTH,
    _SCALARS,
    MAX_REPEATED_ENTRIES,
    GraphError,
    _plain_mapping_key,
    check_renderable_int_values,
    snapshot_model,
)
from .type import RefValue

ADMISSION_VALIDATED = "validated"
ADMISSION_UNCHECKED = "unchecked"
ADMISSION_LEGACY_DF_STATE = "legacy_df_state"

#: True while a snapshot is being re-validated, so load-time side effects
#: (validation summaries, annotated-YAML generation) stay quiet.
REVALIDATING: ContextVar[bool] = ContextVar("supy_revalidating", default=False)

#: The one object :func:`just_built` exempts, while its block runs.
_JUST_BUILT: ContextVar[BaseModel | None] = ContextVar("supy_just_built", default=None)

_NO_DEFAULT = object()
_FIELD_DEFAULTS: dict[tuple[type, str], Any] = {}
_PASSED: dict[int, tuple[weakref.ref, str]] = {}


def admission(model: BaseModel) -> str:
    """Return how ``model`` was admitted (``validated`` unless a bypass marked it)."""
    private = getattr(model, "__pydantic_private__", None) or {}
    return private.get("_admission", ADMISSION_VALIDATED)


def set_admission(model: BaseModel, level: str) -> None:
    """Record how ``model`` was admitted; the level travels with copies."""
    if getattr(model, "__pydantic_private__", None) is None:
        # Pydantic's own __setattr__ refuses dunder names, so bypass it.
        object.__setattr__(model, "__pydantic_private__", {})  # ruff: ignore[unnecessary-dunder-call]
    model.__pydantic_private__["_admission"] = level


def same_value(left: Any, right: Any) -> bool:  # ruff: ignore[too-many-return-statements]
    """Compare two field values by content and by which fields were given.

    NaN equals NaN and private state is ignored. Two models with equal values
    still differ when different fields were given, because validators read
    that record (a selector set explicitly to its default value is not the
    same input as one left out).
    """
    if isinstance(left, BaseModel) or isinstance(right, BaseModel):
        if type(left) is not type(right):
            return False
        if left.__pydantic_fields_set__ != right.__pydantic_fields_set__:
            return False
        if (left.__pydantic_extra__ or {}) != (right.__pydantic_extra__ or {}):
            return False
        return all(
            same_value(left.__dict__.get(name), right.__dict__.get(name))
            for name in type(left).model_fields
        )
    if isinstance(left, (list, tuple)) and isinstance(right, (list, tuple)):
        return (
            type(left) is type(right)
            and len(left) == len(right)
            and all(same_value(a, b) for a, b in zip(left, right))
        )
    if isinstance(left, dict) and isinstance(right, dict):
        return left.keys() == right.keys() and all(
            same_value(left[key], right[key]) for key in left
        )
    if isinstance(left, float) and isinstance(right, float):
        return left == right or (math.isnan(left) and math.isnan(right))
    try:
        return type(left) is type(right) and bool(left == right)
    except Exception:  # array-like or exotic value: treat as changed
        return False


def _field_default(model_cls: type, name: str, field_info: Any) -> Any:
    key = (model_cls, name)
    if key not in _FIELD_DEFAULTS:
        if field_info.is_required():
            _FIELD_DEFAULTS[key] = _NO_DEFAULT
        else:
            try:
                default = field_info.get_default(
                    call_default_factory=True, validated_data={}
                )
            except TypeError:
                default = field_info.get_default(call_default_factory=True)
            _FIELD_DEFAULTS[key] = default
    return _FIELD_DEFAULTS[key]


def provenance_include(value: Any) -> Any:
    """Build a ``model_dump(include=...)`` tree of what was given or has changed.

    Pydantic records a field as set only on its own model, so a value changed
    inside a default-built sub-model (``land_cover.bldgs.sfr = 0.9`` when
    ``land_cover`` was never given) leaves the parent unset and an
    ``exclude_unset`` dump would drop it. Here an unset field is kept when
    its value differs from its default; untouched defaults stay out. Returns
    ``None`` when there is nothing below ``value`` to select.
    """
    if isinstance(value, BaseModel):
        tree: dict[Any, Any] = {}
        fields_set = value.__pydantic_fields_set__
        for name, field_info in type(value).model_fields.items():
            child = value.__dict__.get(name)
            if name not in fields_set:
                default = _field_default(type(value), name, field_info)
                if default is not _NO_DEFAULT and same_value(child, default):
                    continue
            sub = provenance_include(child)
            tree[name] = True if sub is None else sub
        for name in value.__pydantic_extra__ or {}:
            tree[name] = True
        return tree
    if isinstance(value, (list, tuple)):
        tree = {}
        for index, item in enumerate(value):
            sub = provenance_include(item)
            tree[index] = True if sub is None else sub
        return tree or None
    if isinstance(value, dict):
        tree = {}
        for key, item in value.items():
            sub = provenance_include(item)
            tree[key] = True if sub is None else sub
        return tree or None
    return None


def provenance_dump(model: BaseModel) -> dict[str, Any]:
    """Dump ``model`` as the loader would have received it, keeping what was given.

    Serialiser warnings are not built (``warnings=False``). :func:`revalidate`
    discarded them already, and the loader still refuses an invalid snapshot
    under the gate's own rules; the flag only saves the cost of building
    them. That cost is large on Pydantic 2.12, where a dump with an
    ``include`` tree warns about partly selected ``Reference`` and
    ``RefValue`` fields and spells out each value with a full ``repr``
    (1006 warnings and 0.4 s per dump of the sample configuration).
    """
    include = provenance_include(model) or {}
    return model.model_dump(
        mode="python", round_trip=True, include=include, warnings=False
    )


_PLAIN_TYPES = (str, int, float, bool, type(None))


def _plain_leaf(value: Any) -> str | None:
    """Spell a leaf the way only its content can, or ``None`` if it cannot be trusted.

    Only exact built-in scalars and enum members holding one are spelled; a
    subclass or any other object could spell itself like a valid value and
    hide a change, so it makes the snapshot uncacheable.
    """
    if type(value) in _PLAIN_TYPES:
        return repr(value)
    if isinstance(value, enum.Enum) and type(value.value) in _PLAIN_TYPES:
        kind = type(value)
        return f"<{kind.__module__}.{kind.__qualname__}:{value.value!r}>"
    return None


def fingerprint(value: Any) -> str | None:
    """Spell a snapshot by content, or return ``None`` when it cannot be trusted.

    The cache in :func:`revalidate` compares fingerprints, so a fingerprint
    must change whenever the content does. A snapshot built only of dicts,
    lists, tuples and plain leaves (:func:`_plain_leaf`) is spelled; one that
    holds anything else is validated at every export instead.
    """
    if type(value) in {dict, MappingProxyType}:
        parts = []
        for key, item in value.items():
            spelt_key = repr(key) if type(key) is str else _plain_leaf(key)
            spelt_item = repr(item) if type(item) in _PLAIN_TYPES else fingerprint(item)
            if spelt_key is None or spelt_item is None:
                return None
            parts.append(f"{spelt_key}:{spelt_item}")
        # The document that the rules read is frozen.
        return ("{" if type(value) is dict else "frozen{") + ",".join(parts) + "}"
    if type(value) in {list, tuple}:
        parts = [fingerprint(item) for item in value]
        if any(part is None for part in parts):
            return None
        bracket = "[]" if type(value) is list else "()"
        return bracket[0] + ",".join(parts) + bracket[1]
    return _plain_leaf(value)


def _remember_passed(model: BaseModel, spelt: str) -> None:
    key = id(model)

    def _forget(ref: weakref.ref, key: int = key) -> None:
        entry = _PASSED.get(key)
        if entry is not None and entry[0] is ref:
            _PASSED.pop(key, None)

    _PASSED[key] = (weakref.ref(model, _forget), spelt)


class _NeedsIsolation(Exception):
    """Non-standard state requires the snapshot copier's specialised handlers."""


def _select_model(value, depth, visit, layouts, pending_defaults):
    """Select fields only after their stored values have passed admission."""
    kind = type(value)
    if kind not in layouts:
        if kind.__slots__ != BaseModel.__slots__ or kind.__getattribute__ != object.__getattribute__:
            raise _NeedsIsolation
        layouts[kind] = kind.model_fields
    fields_set = value.__pydantic_fields_set__
    extras = value.__pydantic_extra__
    private = value.__pydantic_private__
    if (
        type(fields_set) is not set
        or (extras is not None and type(extras) is not dict)
        or (private is not None and type(private) is not dict)
    ):
        raise _NeedsIsolation
    visit(fields_set, depth + 1)
    if extras is not None:
        visit(extras, depth + 1)
    if private is not None:
        visit(private, depth + 1)
    selection = visit(value.__dict__, depth + 1)
    if selection is True:
        selection = {}
    fields = layouts[kind]
    if selection.keys() != fields_set or selection.keys() != fields.keys():
        for name in tuple(selection):
            if name not in fields:
                del selection[name]
            elif name not in fields_set and not (extras and name in extras):
                pending_defaults.append((selection, kind, name, value.__dict__[name]))
    if extras:
        selection.update(dict.fromkeys(extras, True))
    return selection


def _admitted_dump(model: BaseModel) -> dict[str, Any]:
    """Check the serialised values from either admission path before fingerprinting."""
    data = _snapshot(model)
    check_renderable_int_values(data)
    return data


def _snapshot(model: BaseModel) -> dict[str, Any]:
    """Build the provenance selection while admitting ordinary model storage.

    A tree needs only an identity set and a depth counter. Shared containers
    need expanded-size accounting, so hand them to the general admission
    copier. Stop before reading any custom iterable, preserving single capture.
    The native serialiser applies field serializers and exclusions after admission.
    """
    from .human_activity import _IntegerDOYValueValidator  # ruff: ignore[import-outside-top-level]
    from .type import _SchemeActiveGuard, _WeakConfigRef  # ruff: ignore[import-outside-top-level]

    seen = set()
    layouts = {}
    pending_defaults = []
    repeated = 0
    opaque = {_SchemeActiveGuard, _WeakConfigRef}
    containers = {dict, list, tuple, set}

    def visit(value, depth):
        nonlocal repeated
        kind = type(value)
        if kind in _SCALARS or (
            kind not in containers and kind not in layouts and isinstance(value, enum.Enum)
        ):
            return True
        if depth >= _MAX_DEPTH:
            raise GraphError(f"Configuration nesting depth exceeds {_MAX_DEPTH}.")
        identity = id(value)
        if identity in seen:
            # Weak owner links are opaque, size-one leaves in the copier.
            if kind not in opaque:
                raise _NeedsIsolation
            repeated += 1
            if repeated > MAX_REPEATED_ENTRIES:
                raise _NeedsIsolation
            return True
        seen.add(identity)
        if kind is dict:
            selection = {}
            for key, child in value.items():
                if type(key) is not str and not _plain_mapping_key(key):
                    raise _NeedsIsolation
                selection[key] = True if type(child) in _SCALARS else visit(child, depth + 1)
            return selection or True
        if kind is list or kind is tuple:
            return {i: visit(child, depth + 1) for i, child in enumerate(value)} or True
        if kind is set:
            for item in value:
                if type(item) not in _SCALARS:
                    raise _NeedsIsolation
        elif isinstance(value, BaseModel):
            return _select_model(value, depth, visit, layouts, pending_defaults)
        elif kind is _IntegerDOYValueValidator:
            visit(value.field_name, depth + 1)
        elif kind not in opaque:
            raise _NeedsIsolation
        return True

    try:
        include = visit(model, 0)
    except _NeedsIsolation:
        return provenance_dump(snapshot_model(model))
    finally:
        visit = None
    # A later sibling can still fail admission. Only now may a factory run
    # or a previously unseen field enter the shared defaults cache.
    for selection, kind, name, child in pending_defaults:
        default = _field_default(kind, name, layouts[kind][name])
        if default is not _NO_DEFAULT and same_value(child, default):
            del selection[name]
    return model.model_dump(
        mode="python", round_trip=True, include=include, warnings=False
    )


def _content(model: BaseModel) -> dict[str, Any]:
    """Return the snapshot of what *model* was given, without load bookkeeping."""
    # Extras with a leading underscore are load bookkeeping (``_yaml_raw``
    # and the like), not configuration; the validator rebuilds them.
    return {
        key: value
        for key, value in _admitted_dump(model).items()
        if not str(key).startswith("_")
    }


def spelling(model: BaseModel) -> str | None:
    """Spell *model* as it stands, or return ``None`` when that cannot be done.

    A dump tells less than the model holds: which fields were given, whether a block is
    a model or a mapping, and the values that loading has worked out.
    """
    try:
        return _spell(model)
    except Exception:  # A model can hold anything until it has been checked.
        return None


def _spell(value: Any) -> str | None:
    kind = type(value)
    if kind in _PLAIN_TYPES:
        return repr(value)
    if isinstance(value, BaseModel):
        held = {**value.__dict__, **(value.__pydantic_extra__ or {})}
        # A leading underscore marks load bookkeeping, as in _content.
        held = {name: item for name, item in held.items() if name[:1] != "_"}
        for name, item in (value.__pydantic_private__ or {}).items():
            if name.startswith("_derived_"):
                held[name] = item
        parts = [f"{name!r}:{_spell_part(item)}" for name, item in held.items()]
        given = sorted(value.model_fields_set)
        if kind.model_config.get("extra") == "allow":  # Then loading leaves notes there.
            given = [name for name in given if name[:1] != "_"]
        # A step of loading can name the kind of number in a RefValue more exactly.
        named = RefValue if issubclass(kind, RefValue) else kind
        return f"{named.__module__}.{named.__qualname__}{given}({','.join(parts)})"
    if kind in {dict, MappingProxyType}:
        parts = [f"{_spell_part(k)}:{_spell_part(item)}" for k, item in value.items()]
        return f"{kind.__name__}{{{','.join(parts)}}}"
    if kind in {list, tuple}:
        return f"{kind.__name__}({','.join(map(_spell_part, value))})"
    return _plain_leaf(value)


def _spell_part(value: Any) -> str:
    """Spell what lies inside a model, or raise if that cannot be done."""
    spelt = _spell(value)
    if spelt is None:
        raise TypeError(type(value))
    return spelt


def should_revalidate(model: BaseModel) -> bool:
    """Apply the same bypasses to live checks and snapshot validation."""
    return (
        not REVALIDATING.get()
        and _JUST_BUILT.get() is not model
        and admission(model) == ADMISSION_VALIDATED
    )


@contextmanager
def just_built(model: BaseModel) -> Iterator[None]:
    """Exempt *model* from re-validation while the block runs.

    For a caller that has just had the loader build *model* from a document
    and has not changed it: re-validating its snapshot would rebuild what
    the loader built a moment ago (gh#2867). Only that one object is exempt,
    and only inside the block; the hand-written boundary checks still run.
    """
    token = _JUST_BUILT.set(model)
    try:
        yield
    finally:
        _JUST_BUILT.reset(token)


def revalidate(model: BaseModel, validate: Callable[[dict[str, Any]], Any]) -> None:
    """Re-run ``validate`` on a provenance-preserving snapshot of ``model``.

    ``validate`` receives the snapshot as plain data and raises if the loader
    would refuse it. Objects admitted through a named bypass are skipped. A
    snapshot identical to the last one that passed for the same object is
    not validated again; the snapshot reads current values, so in-place list
    and dict changes are seen too. Only a snapshot of plain values is
    remembered (:func:`fingerprint`); one holding any other object is
    validated at every export.
    """
    if not should_revalidate(model):
        return
    with warnings.catch_warnings():
        # A plain mapping put in place of a sub-model serialises with a
        # warning; validating the snapshot is what reports it.
        warnings.simplefilter("ignore")
        data = _content(model)
    spelt = fingerprint(data)
    passed = _PASSED.get(id(model))
    if (
        spelt is not None
        and passed is not None
        and passed[0]() is model
        and passed[1] == spelt
    ):
        return
    token = REVALIDATING.set(True)
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            validate(data)
    finally:
        REVALIDATING.reset(token)
    if spelt is None:
        _PASSED.pop(id(model), None)
    else:
        _remember_passed(model, spelt)
