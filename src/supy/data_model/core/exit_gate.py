"""Re-run load-time validation on a configuration before it leaves the data model.

Most data-model classes do not validate on assignment, so a loaded
configuration can be changed into a state the loader would refuse. Rather than
repeat each rule as a hand-written re-check at every exit, the exits call
:func:`revalidate`, which re-runs the loader's own validation on a snapshot of
the live object. The snapshot keeps the record of which fields were given
(``model_fields_set``), because validators read it: a plain ``model_dump``
would turn every default into an explicit value and change what they check.

A component exported on its own (``Site.to_df_state`` and the like) is checked
through the configuration that holds it, so rules owned by the configuration
and the context it gives its components apply exactly as at load. A
component that no live configuration holds is checked on its own.

Objects admitted through a named bypass keep their admission level and are
not re-validated: ``model_construct`` (including
``SUEWSConfig.from_dict(..., use_conditional_validation=False)``) is
``unchecked``, and the legacy ``SUEWSConfig.from_df_state`` assembly is
``legacy_df_state``. The hand-written boundary checks still apply to them.

The gate validates; it does not replace the live object. Exporters serialise
the live object as before, once it has passed.
"""

from collections.abc import Callable, Generator
from contextlib import contextmanager
from contextvars import ContextVar
import functools
import math
from typing import Any
import warnings
import weakref

from pydantic import BaseModel

ADMISSION_VALIDATED = "validated"
ADMISSION_UNCHECKED = "unchecked"
ADMISSION_LEGACY_DF_STATE = "legacy_df_state"

#: True while a whole-object export is running, so nested component exports
#: do not re-validate what the outer export already checked.
EXPORT_ACTIVE: ContextVar[bool] = ContextVar("supy_export_active", default=False)

#: True while a snapshot is being re-validated, so load-time side effects
#: (validation summaries, annotated-YAML generation) stay quiet.
REVALIDATING: ContextVar[bool] = ContextVar("supy_revalidating", default=False)

_NO_DEFAULT = object()
_FIELD_DEFAULTS: dict[tuple[type, str], Any] = {}
_PASSED: dict[int, tuple[weakref.ref, str]] = {}
_ROOTS: dict[int, weakref.ref] = {}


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
    """Dump ``model`` as the loader would have received it, keeping what was given."""
    include = provenance_include(model) or {}
    return model.model_dump(mode="python", round_trip=True, include=include)


def _remember_passed(model: BaseModel, fingerprint: str) -> None:
    key = id(model)

    def _forget(ref: weakref.ref, key: int = key) -> None:
        entry = _PASSED.get(key)
        if entry is not None and entry[0] is ref:
            _PASSED.pop(key, None)

    _PASSED[key] = (weakref.ref(model, _forget), fingerprint)


def register_root(model: BaseModel) -> None:
    """Record a whole configuration so its components can find it at export."""
    key = id(model)
    known = _ROOTS.get(key)
    if known is not None and known() is model:
        return

    def _forget(ref: weakref.ref, key: int = key) -> None:
        if _ROOTS.get(key) is ref:
            _ROOTS.pop(key, None)

    _ROOTS[key] = weakref.ref(model, _forget)


def _holds(container: Any, target: BaseModel) -> bool:
    """Return True if ``target`` is ``container`` or sits anywhere inside it."""
    stack = [container]
    seen: set[int] = set()
    while stack:
        value = stack.pop()
        if value is target:
            return True
        if isinstance(value, BaseModel):
            if id(value) in seen:
                continue
            seen.add(id(value))
            stack.extend(value.__dict__.values())
            stack.extend((value.__pydantic_extra__ or {}).values())
        elif isinstance(value, (list, tuple)):
            stack.extend(value)
        elif isinstance(value, dict):
            stack.extend(value.values())
    return False


def owning_root(model: BaseModel) -> BaseModel | None:
    """Return the most recently registered live configuration holding ``model``."""
    for ref in reversed(list(_ROOTS.values())):
        root = ref()
        if root is not None and root is not model and _holds(root, model):
            return root
    return None


def revalidate(model: BaseModel, validate: Callable[[dict[str, Any]], Any]) -> None:
    """Re-run ``validate`` on a provenance-preserving snapshot of ``model``.

    ``validate`` receives the snapshot as plain data and raises if the loader
    would refuse it. Objects admitted through a named bypass are skipped. A
    snapshot identical to the last one that passed for the same object is
    not validated again; the snapshot reads current values, so in-place list
    and dict changes are seen too.
    """
    if REVALIDATING.get() or admission(model) != ADMISSION_VALIDATED:
        return
    with warnings.catch_warnings():
        # A plain mapping put in place of a sub-model serialises with a
        # warning; validating the snapshot is what reports it.
        warnings.simplefilter("ignore")
        data = provenance_dump(model)
    fingerprint = repr(data)
    passed = _PASSED.get(id(model))
    if passed is not None and passed[0]() is model and passed[1] == fingerprint:
        return
    token = REVALIDATING.set(True)
    try:
        with warnings.catch_warnings():
            warnings.simplefilter("ignore")
            validate(data)
    finally:
        REVALIDATING.reset(token)
    _remember_passed(model, fingerprint)


@contextmanager
def export_in_progress() -> Generator[None, None, None]:
    """Mark a whole-object export so nested component exports skip the gate."""
    token = EXPORT_ACTIVE.set(True)
    try:
        yield
    finally:
        EXPORT_ACTIVE.reset(token)


def gated_export(method: Callable[..., Any]) -> Callable[..., Any]:
    """Wrap a component ``to_df_state`` so a direct call re-validates first.

    The check runs on the live configuration that holds the component, if
    there is one (its own ``revalidate``), so that rules the configuration
    owns, and the context it gives its components at load, apply. Otherwise
    the component is checked on its own.
    """

    @functools.wraps(method)
    def wrapper(self: BaseModel, *args: Any, **kwargs: Any) -> Any:
        if EXPORT_ACTIVE.get():
            return method(self, *args, **kwargs)
        root = owning_root(self)
        if root is not None:
            root.revalidate()
        else:
            revalidate(self, type(self).model_validate)
        with export_in_progress():
            return method(self, *args, **kwargs)

    wrapper.__supy_export_gate__ = True  # type: ignore[attr-defined]
    return wrapper


def whole_export(method: Callable[..., Any]) -> Callable[..., Any]:
    """Mark an export that runs its own gate and covers its components."""

    @functools.wraps(method)
    def wrapper(*args: Any, **kwargs: Any) -> Any:
        with export_in_progress():
            return method(*args, **kwargs)

    wrapper.__supy_export_gate__ = True  # type: ignore[attr-defined]
    return wrapper
