from collections.abc import Generator, Iterable, Mapping, Sequence
from contextlib import contextmanager
from contextvars import ContextVar
from enum import Enum
import math
import types
from typing import (
    Annotated,
    Any,
    Callable,
    ClassVar,
    Generic,
    List,
    Literal,
    Optional,
    TypeVar,
    Union,
    get_args,
    get_origin,
)
import weakref

import numpy as np
import pandas as pd
from pydantic import (
    BaseModel,
    ConfigDict,
    Field,
    PrivateAttr,
    ValidationInfo,
    field_validator,
    model_serializer,
)

from supy.data_model.core.field_names import (
    bridge_columns,
    known_spellings,
    latest_legacy_names,
    spellings_of,
)

_REF_VALUE_UNSET = object()


class SurfaceType(str, Enum):
    PAVED = "paved"
    BLDGS = "bldgs"
    EVETR = "evetr"
    DECTR = "dectr"
    GRASS = "grass"
    BSOIL = "bsoil"
    WATER = "water"


T = TypeVar("T")


class Reference(BaseModel):
    """Evidence supporting parameter choices (literature, data sources, expert knowledge, etc.)."""

    # Unknown keys are refused here as on every configuration node: the
    # loader reads only the current schema. The published JSON schema keeps
    # the block open, as it was.
    model_config = ConfigDict(title="Reference Info", extra="forbid")

    @classmethod
    def __get_pydantic_json_schema__(cls, core_schema, handler):  # ruff: ignore[bad-dunder-method-name]
        """Publish the block open in the JSON schema, as before."""
        json_schema = handler(core_schema)
        target = handler.resolve_ref_schema(json_schema)
        if target.get("additionalProperties") is False:
            del target["additionalProperties"]
        return json_schema

    desc: Optional[str] = Field(
        default=None, description="Description of the reference source"
    )
    ID: Optional[str] = Field(
        default=None, description="Identifier for the reference (e.g., citation key)"
    )
    DOI: Optional[str] = Field(
        default=None, description="Digital Object Identifier for the reference"
    )


class RefValue(BaseModel, Generic[T]):
    """A class that wraps a value with an optional reference.

    This class allows storing a value along with its reference information (e.g. DOI).
    It handles numeric type conversion and implements comparison operators.

    When used in Field definitions for physical quantities, units should be specified.

    **Unit Conventions:**

    - Use SI base units: m, kg, s, K, W, etc.
    - Use ASCII notation for compounds: m^2, kg m^-3, W m^-1 K^-1
    - Use degC for temperatures, K for temperature differences
    - Use "dimensionless" for ratios, fractions, albedos, etc.

    Attributes:
        value (T): The wrapped value of generic type T
        ref (Optional[Reference]): Optional reference information for the value
    """

    value: Optional[T]
    ref: Optional[Reference] = None
    _non_null_field_name: Optional[str] = PrivateAttr(default=None)
    _non_null_expected_kind: str = PrivateAttr(default="value")
    _non_null_guard: Optional[Callable[[], bool]] = PrivateAttr(default=None)
    _reject_bool_field_name: Optional[str] = PrivateAttr(default=None)
    _value_validator: Optional[Callable[[Any], Any]] = PrivateAttr(default=None)

    model_config = ConfigDict(
        # Configure serialization to handle the value field properly
        ser_json_inf_nan="constants",
        # Reject unknown keys as ValidationError so Pydantic's union fall-through
        # can try the other branch instead of bubbling up a TypeError (gh#1303).
        extra="forbid",
        # Validate attribute assignment so `rv.ref = {"DOI": ...}` is coerced
        # into a Reference instead of being stored as a raw dict, which made
        # every later dump emit PydanticSerializationUnexpectedValue (gh#1095).
        validate_assignment=True,
    )

    def __new__(cls, value=_REF_VALUE_UNSET, ref=None, **data):
        """Auto-parametrise the bare generic so ``RefValue(x)`` is ``RefValue[type(x)]``.

        The data model declares fields as ``FlexibleRefValue(T)`` =
        ``Union[RefValue[T], T]``. Pydantic's union serializer only routes a
        value cleanly to the ``RefValue[T]`` branch when the instance carries
        the matching generic parameter; a bare, unparametrised ``RefValue``
        (from ``RefValue(x)``) matches neither branch's schema and triggers a
        ``PydanticSerializationUnexpectedValue`` warning per field on dump --
        hundreds for a config rebuilt from ``df_state`` (gh#1569). Validation
        from YAML already yields ``RefValue[T]``; this makes the dozens of
        direct ``RefValue(value)`` reconstruction sites consistent with it.

        Only the bare base class with a concrete, non-``None`` scalar is
        redirected; already-parametrised subclasses, the keyword-only / unset
        call shape used during validation and ``model_construct``, and ``None``
        values (no inferable type) are left untouched.
        """
        if cls is RefValue:
            concrete = value if value is not _REF_VALUE_UNSET else data.get(
                "value", _REF_VALUE_UNSET
            )
            # Resolve numpy scalars to their Python native, so we parametrise on
            # the Python type (RefValue[float], not RefValue[numpy.float64]) and
            # never ask Pydantic to build a schema for a numpy type it cannot.
            if isinstance(concrete, np.generic):
                concrete = concrete.item()
            # Only parametrise on the plain types FlexibleRefValue actually uses
            # and that Pydantic can build a RefValue[T] schema for. Anything else
            # (None, pandas Timestamps, containers, ...) stays the bare generic.
            if type(concrete) in (bool, int, float, str) or isinstance(
                concrete, Enum
            ):
                cls = RefValue[type(concrete)]
        return super().__new__(cls)

    def __init__(self, value=_REF_VALUE_UNSET, ref=None, **data):
        # Two call shapes are supported:
        # 1. Direct construction: `RefValue(3.0)` or `RefValue(value=3.0, ref=...)`.
        # 2. Pydantic-driven validation: `RefValue(**dict_from_yaml)`, which may
        #    carry profile-shaped keys when a union falls through. In that case
        #    let the base class's validators run so extras become a
        #    ValidationError that the union can catch, rather than a TypeError
        #    that aborts validation.
        if value is _REF_VALUE_UNSET:
            super().__init__(**data)
            return
        data["value"] = value
        data["ref"] = ref
        super().__init__(**data)

    def _bind_non_optional(
        self,
        field_name: str,
        expected_kind: str,
        *,
        guard: Optional[Callable[[], bool]] = None,
    ) -> None:
        """Bind this wrapper to a non-optional field so ``.value = None`` fails when active."""
        self._non_null_field_name = field_name
        self._non_null_expected_kind = expected_kind
        self._non_null_guard = guard

    def _bind_reject_bool(self, field_name: str) -> None:
        """Bind this wrapper so ``.value = True`` / ``np.bool_`` fails before coercion."""
        self._reject_bool_field_name = field_name

    def _bind_value_validator(self, validator: Callable[[Any], Any]) -> None:
        """Bind a scalar validator enforced before assignment to ``.value``."""
        self._value_validator = validator

    def __setattr__(self, name: str, value: Any) -> None:
        if name == "value":
            if value is None:
                field_name = getattr(self, "_non_null_field_name", None)
                if field_name is not None:
                    guard = getattr(self, "_non_null_guard", None)
                    if guard is None or guard():
                        reject_null_value(
                            None,
                            field_name,
                            expected_kind=getattr(
                                self, "_non_null_expected_kind", "value"
                            ),
                        )
            else:
                bool_field = getattr(self, "_reject_bool_field_name", None)
                if bool_field is not None:
                    reject_bool_input(value, bool_field)
                validator = getattr(self, "_value_validator", None)
                if validator is not None:
                    value = validator(value)
        super().__setattr__(name, value)

    @field_validator("value", mode="before")
    @classmethod
    def _convert_numpy_scalar(cls, v):
        """Convert numpy scalar types to Python natives before validation."""
        if isinstance(v, (np.float64, np.float32)):
            return float(v)
        if isinstance(v, (np.int64, np.int32)):
            return int(v)
        if isinstance(v, np.bool_):
            return bool(v)
        if isinstance(v, np.str_):
            return str(v)
        return v

    def model_dump(self, **kwargs):
        """Override model_dump to handle JSON mode properly."""
        if kwargs.get("mode") == "json":
            # In JSON mode, return a simplified representation
            if self.ref:
                return {"value": self.value, "ref": self.ref}
            else:
                # If no reference, just return the value directly
                return self.value
        # For other modes, use default behavior
        return super().model_dump(**kwargs)

    @model_serializer(mode="wrap")
    def _serialize_with_value_key(self, handler, info):
        """Keep ``value: null`` in nested dumps for schema-valid YAML."""
        if info.mode == "json" and self.value is None:
            data = {"value": None}
            if self.ref is not None or not info.exclude_none:
                data["ref"] = self.ref
            return data

        return handler(self)

    @classmethod
    def wrap(cls, value: Union[T, "RefValue[T]"]) -> "RefValue[T]":
        """Auto-wrap simple values in RefValue, return RefValue unchanged"""
        if isinstance(value, cls):
            return value
        return cls(value)

    def __str__(self):
        """String representation showing just the value"""
        return f"{self.value}"

    def __repr__(self):
        """Representation showing just the value"""
        return f"{self.value}"

    def __iter__(self):
        """Allow iteration over lists"""
        return iter(self.value)

    def __eq__(self, other):
        """Equal comparison operator"""
        if isinstance(other, RefValue):
            return self.value == other.value
        return self.value == other

    def __ne__(self, other):
        """Not equal comparison operator"""
        if isinstance(other, RefValue):
            return self.value != other.value
        return self.value != other

    def __ge__(self, other):
        """Greater than or equal comparison operator that allows None."""
        if self.value is None or (isinstance(other, RefValue) and other.value is None):
            return True
        if isinstance(other, RefValue):
            return self.value >= other.value
        return self.value >= other

    def __gt__(self, other):
        """Greater than comparison operator that allows None."""
        if self.value is None or (isinstance(other, RefValue) and other.value is None):
            return True
        if isinstance(other, RefValue):
            return self.value > other.value
        return self.value > other

    def __le__(self, other):
        """Less than or equal comparison operator that allows None."""
        if self.value is None or (isinstance(other, RefValue) and other.value is None):
            return True
        if isinstance(other, RefValue):
            return self.value <= other.value
        return self.value <= other

    def __lt__(self, other):
        """Less than comparison operator that allows None."""
        if self.value is None or (isinstance(other, RefValue) and other.value is None):
            return True
        if isinstance(other, RefValue):
            return self.value < other.value
        return self.value < other


def FlexibleRefValue(type_param):
    """Create a Union type that accepts both RefValue and simple values"""
    return Union[RefValue[type_param], type_param]


def reject_null_value(value, field_name: str, *, expected_kind: str = "number"):
    """Reject ``{value: null}`` on a field that does not accept ``None``.

    ``RefValue.value`` is ``Optional`` so that genuinely optional fields can
    carry ``null``. On a non-optional field a ``null`` would reach the Rust
    bridge as a missing key and be replaced by the bridge's own fallback, so
    it is rejected here instead (gh#2001, gh#2087).

    Parameters
    ----------
    value : RefValue or scalar
        The validated field value.
    field_name : str
        Name used in the error message.
    expected_kind : str, optional
        Noun phrase describing the expected type (``"number"`` or ``"value"``).

    Returns
    -------
    RefValue or scalar
        ``value`` unchanged when it carries a value.

    Raises
    ------
    NullValueError
        If the wrapped value is ``None`` (a ``ValueError`` naming the field).
    """
    inner = value.value if isinstance(value, RefValue) else value
    if inner is None:
        from .field_errors import NullValueError  # ruff: ignore[import-outside-top-level]

        raise NullValueError(
            field_name,
            f"{field_name} needs a {expected_kind}; null is not accepted "
            "(omit the field to use its default)",
        )
    return value


# Names of defaulted non-optional RefValue fields that reject ``{value: null}``,
# populated automatically by ``DataModelBase.__pydantic_init_subclass__`` (and
# ``null_rejecting_validator``) as models are defined. The validation pipeline
# reads it so Phase A never writes a null placeholder over a field whose
# omission already supplies a model default (gh#2001, gh#2087).
NULL_REJECTED_FIELDS: set[str] = set()


def reject_bool_input(value, field_name: str):
    """Reject booleans in a numeric field before Pydantic coerces them.

    In lax mode Pydantic turns ``True``/``False`` into ``1.0``/``0.0`` for a
    ``float`` field, so a check that runs after validation can no longer see
    that the input was a boolean. Used as a ``mode="before"`` validator on
    numeric inputs that have no boolean meaning; accepts a bare scalar, a list,
    a ``{value: ...}`` mapping or a ``RefValue``.

    Raises
    ------
    WrongTypeError
        If the value, or any element of a list value, is a boolean (a
        ``ValueError`` that names the problem ``value.wrong_type``).
    """
    from .field_errors import WrongTypeError  # ruff: ignore[import-outside-top-level]

    inner = value.value if isinstance(value, RefValue) else value
    if isinstance(inner, dict) and "value" in inner:
        inner = inner["value"]
    items = inner if isinstance(inner, (list, tuple)) else [inner]
    for item in items:
        if isinstance(item, (bool, np.bool_)):
            raise WrongTypeError(
                f"{field_name} must be numeric; boolean {item!r} is not accepted"
            )
    return value


def _unwrap_annotated(annotation: Any) -> Any:
    while get_origin(annotation) is Annotated:
        annotation = get_args(annotation)[0]
    return annotation


def _is_numeric_type(tp: Any) -> bool:
    tp = _unwrap_annotated(tp)
    if tp in {int, float}:
        return True
    origin = get_origin(tp)
    if origin in {Union, types.UnionType}:
        return all(_is_numeric_type(arg) for arg in get_args(tp))
    if origin is Literal:
        args = get_args(tp)
        return bool(args) and all(
            isinstance(a, (int, float)) and not isinstance(a, bool) for a in args
        )
    if isinstance(tp, type) and issubclass(tp, Enum):
        return not issubclass(tp, str) and all(
            isinstance(m.value, (int, float)) and not isinstance(m.value, bool)
            for m in tp
        )
    return False


def _classify_non_optional_ref_field(annotation: Any) -> str | None:
    """Return ``'number'`` or ``'value'`` for non-Optional RefValue fields, else ``None``."""
    ann = _unwrap_annotated(annotation)
    origin = get_origin(ann)
    if origin in {Union, types.UnionType}:
        args = tuple(_unwrap_annotated(a) for a in get_args(ann))
    else:
        args = (ann,)
    if type(None) in args:
        return None
    has_ref = False
    non_ref_args = []
    for arg in args:
        arg_origin = get_origin(arg)
        if (
            arg is RefValue
            or arg_origin is RefValue
            or (isinstance(arg, type) and issubclass(arg, RefValue))
        ):
            has_ref = True
        else:
            non_ref_args.append(arg)
    if not has_ref:
        return None
    if non_ref_args and all(_is_numeric_type(a) for a in non_ref_args):
        return "number"
    return "value"


class DataModelBase(BaseModel):
    """Base class for SUEWS configuration models enforcing non-null ``RefValue`` fields.

    ``RefValue.value`` stays ``Optional[T]`` so genuinely ``Optional[FlexibleRefValue(T)]``
    fields can still carry ``{value: null}`` (for inactive physics blocks or
    round-trips). Any field typed as non-optional ``FlexibleRefValue(T)`` rejects
    ``{value: null}`` automatically at validation time, and defaulted ones are
    registered in ``NULL_REJECTED_FIELDS`` so ``suews validate`` Phase A never
    overwrites omitted defaults with null placeholders (gh#2087).
    """

    # Every configuration node refuses keys it does not declare, whichever
    # route builds it (``from_yaml``, ``from_dict`` or ``model_validate``)
    # and whether or not the class has a custom ``__init__`` (which would
    # otherwise drop a call-time ``extra="forbid"``).
    model_config = ConfigDict(extra="forbid")

    # The published JSON schema keeps a block open unless the class declares
    # it closed: that schema hides internal-only fields which configuration
    # files still carry, so closing every block would refuse them there.
    _json_schema_closed: ClassVar[bool] = False

    @classmethod
    def __get_pydantic_json_schema__(cls, core_schema, handler):  # ruff: ignore[bad-dunder-method-name]
        """Keep the block open in the JSON schema unless the class declares it closed."""
        json_schema = handler(core_schema)
        if not cls._json_schema_closed:
            target = handler.resolve_ref_schema(json_schema)
            if target.get("additionalProperties") is False:
                del target["additionalProperties"]
        return json_schema

    _non_optional_ref_fields: ClassVar[dict[str, str]] = {}

    @classmethod
    def __pydantic_init_subclass__(cls, **kwargs: Any) -> None:  # noqa: PLW3201
        """Record non-optional RefValue fields and register defaulted ones."""
        super().__pydantic_init_subclass__(**kwargs)
        non_opt: dict[str, str] = {}
        for field_name, field_info in cls.model_fields.items():
            kind = _classify_non_optional_ref_field(field_info.annotation)
            if kind is None:
                continue
            non_opt[field_name] = kind
            if not field_info.is_required():
                NULL_REJECTED_FIELDS.add(field_name)
        cls._non_optional_ref_fields = non_opt

    @field_validator("*", mode="after")
    @classmethod
    def _reject_null_on_non_optional_ref_field(cls, v: Any, info: ValidationInfo) -> Any:
        if isinstance(v, RefValue):
            field_name = info.field_name
            if field_name is not None and field_name in cls._non_optional_ref_fields:
                expected_kind = cls._non_optional_ref_fields[field_name]
                if v.value is None:
                    return reject_null_value(
                        v,
                        field_name,
                        expected_kind=expected_kind,
                    )
                v._bind_non_optional(field_name, expected_kind)
        return v

    def __setattr__(self, name: str, value: Any) -> None:
        expected_kind = type(self)._non_optional_ref_fields.get(name)
        if expected_kind is not None:
            if value is None:
                reject_null_value(value, name, expected_kind=expected_kind)
            elif isinstance(value, RefValue):
                if value.value is None:
                    reject_null_value(value, name, expected_kind=expected_kind)
                value._bind_non_optional(name, expected_kind)
            elif (
                isinstance(value, dict)
                and "value" in value
                and value["value"] is None
            ):
                reject_null_value(None, name, expected_kind=expected_kind)
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Recursively reject null values on non-optional ``RefValue`` fields.

        Defence in depth at public execution and export boundaries (such as
        ``SUEWSSimulation`` and ``config_to_engine_yaml``) in case a live
        model was mutated via ``object.__setattr__`` or ``model_construct``
        (gh#2087).
        """
        non_opt = type(self)._non_optional_ref_fields
        for field_name in type(self).model_fields:
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            expected_kind = non_opt.get(field_name)
            if expected_kind is not None:
                if val is None or (isinstance(val, RefValue) and val.value is None):
                    reject_null_value(None, field_path, expected_kind=expected_kind)
                elif (
                    isinstance(val, dict)
                    and "value" in val
                    and val["value"] is None
                ):
                    reject_null_value(None, field_path, expected_kind=expected_kind)
            _validate_non_null_ref_container(val, field_path)


def _validate_non_null_ref_container(value: Any, path: str) -> None:
    if isinstance(value, DataModelBase):
        value.validate_non_null_ref_values(path)
    elif isinstance(value, (list, tuple)):
        for idx, item in enumerate(value):
            _validate_non_null_ref_container(item, f"{path}[{idx}]")
    elif isinstance(value, dict):
        for key, item in value.items():
            _validate_non_null_ref_container(item, f"{path}.{key}")


def null_rejecting_validator(field_name: str):
    """Return a validator that rejects ``{value: null}`` on ``field_name``.

    Assign the result in the model body, e.g.
    ``_sdd_id_not_null = null_rejecting_validator("sdd_id")``. The field is
    recorded in ``NULL_REJECTED_FIELDS``.
    """
    NULL_REJECTED_FIELDS.add(field_name)

    def _reject(cls, v):
        return reject_null_value(v, field_name)

    _reject.__name__ = f"_{field_name}_not_null"
    return field_validator(field_name, mode="after")(_reject)


# pandas 2.x sorts unioned columns in DataFrame.combine_first(), while pandas 3.x
# preserves left-then-right column order. Probe the active runtime once so
# combine_df_states() matches DataFrame.combine_first() across both major versions.
_COMBINE_FIRST_COLUMN_SORT: Literal[False] | None = (
    None
    if pd.DataFrame({"z": [1]}).combine_first(pd.DataFrame({"a": [2]})).columns[0]
    == "a"
    else False
)


def combine_df_states(left: pd.DataFrame, right: pd.DataFrame) -> pd.DataFrame:
    """Fill missing state values without aligning every disjoint profile column.

    State components normally share an index and only the grid identifier.
    Keep pandas' null and dtype resolution for shared columns; columns present
    on just one side need no element-wise combination. Unusual axes retain the
    general pandas operation. No input frame is mutated or cached.
    """
    if (
        not left.index.equals(right.index)
        or not left.columns.is_unique
        or not right.columns.is_unique
        or left.empty
        or right.empty
    ):
        return left.combine_first(right)
    sort = _COMBINE_FIRST_COLUMN_SORT
    shared = left.columns.intersection(right.columns, sort=sort)
    left_only = left.columns.difference(right.columns, sort=sort)
    right_only = right.columns.difference(left.columns, sort=sort)
    parts = [left.loc[:, left_only]]
    if len(shared):
        parts.append(left.loc[:, shared].combine_first(right.loc[:, shared]))
    parts.append(right.loc[:, right_only])
    return pd.concat(parts, axis=1).reindex(
        columns=left.columns.union(right.columns, sort=sort)
    )


def merge_df_state_cols(
    target: dict, source: dict, *, fill_na: bool = False
) -> None:
    """Merge single-grid column entries into *target* without intermediate frames.

    With ``fill_na=False`` (default), preserves first-seen values matching
    ``pd.concat(..., axis=1)`` followed by ``~columns.duplicated(keep="first")``.
    With ``fill_na=True``, fills missing or NA values matching
    ``combine_df_states`` on aligned single-row frames.
    """
    if not fill_na:
        for k, v in source.items():
            target.setdefault(k, v)
        return
    for k, v in source.items():
        if k not in target:
            target[k] = v
        else:
            cur = target[k]
            if pd.api.types.is_scalar(cur) and pd.isna(cur):
                target[k] = v


def merge_df_state_col_items(
    items: Iterable[tuple[tuple[str, str], Any]],
) -> dict[tuple[str, str], Any]:
    """Deduplicate ordered ``(col_key, value)`` pairs preserving first occurrence."""
    cols: dict[tuple[str, str], Any] = {}
    for k, v in items:
        cols.setdefault(k, v)
    return cols


def df_from_col_items(
    items: Sequence[tuple[tuple[str, str], Any]],
    index: pd.Index,
    *,
    column_names: Sequence[str | None] | None = ("var", "ind_dim"),
) -> pd.DataFrame:
    """Build a single-row state DataFrame from ordered ``(col_key, value)`` items.

    Preserves exact column order, per-column dtypes, and duplicate-column
    multiplicity matching ``pd.concat(..., axis=1)`` without allocating
    intermediate DataFrames.
    """
    col_keys = [k for k, _ in items]
    col_data = {pos: [v] for pos, (_, v) in enumerate(items)}
    df_state = pd.DataFrame(col_data, index=index)
    df_state.columns = pd.MultiIndex.from_tuples(col_keys, names=column_names)
    return df_state


def df_from_cols(
    cols: dict,
    index: pd.Index,
    *,
    column_names: Sequence[str | None] | None = ("var", "ind_dim"),
) -> pd.DataFrame:
    df_state = pd.DataFrame(cols, index=index)
    df_state.columns = pd.MultiIndex.from_tuples(
        df_state.columns, names=column_names
    )
    return df_state


def init_df_state(grid_id: int) -> pd.DataFrame:
    idx = pd.Index([grid_id], name="grid")
    col = pd.MultiIndex.from_tuples([("gridiv", "0")], names=["var", "ind_dim"])
    df_state = pd.DataFrame(index=idx, columns=col)
    df_state.loc[grid_id, ("gridiv", "0")] = grid_id
    return df_state


def unwrap_df_state_cell(value: Any) -> Any:
    """Unwrap a single-element ``pandas.Series`` returned from a non-unique MultiIndex."""
    if isinstance(value, pd.Series) and len(value) == 1:
        return value.iloc[0]
    return value


# Scheme-gating validation contexts propagated from SUEWSConfig during nested
# construction and df_state reconstruction:
# - None: standalone model construction (no parent model.physics; stay strict).
# - True: owning physical scheme is active (or selector unresolved).
# - False: owning physical scheme is cleanly declared inactive.
_SNOW_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_SNOW_ACTIVE_CONTEXT", default=None
)
_SNOW_PROFILE_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_SNOW_PROFILE_ACTIVE_CONTEXT", default=None
)
_SOIL_OBSERVED_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_SOIL_OBSERVED_CONTEXT", default=None
)
_STEBBS_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_STEBBS_ACTIVE_CONTEXT", default=None
)
_STEBBS_SETPOINT_PROFILE_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_STEBBS_SETPOINT_PROFILE_ACTIVE_CONTEXT", default=None
)
_STEBBS_SHARED_ACTIVE_FIELDS: ContextVar[frozenset[str]] = ContextVar(
    "_STEBBS_SHARED_ACTIVE_FIELDS", default=frozenset()
)
_EHC_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_EHC_ACTIVE_CONTEXT", default=None
)
_EHC_IMPLICIT_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_EHC_IMPLICIT_CONTEXT", default=None
)
_OHM_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_OHM_ACTIVE_CONTEXT", default=None
)
_SPARTACUS_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_SPARTACUS_ACTIVE_CONTEXT", default=None
)
_VERTICAL_LAYERS_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_VERTICAL_LAYERS_ACTIVE_CONTEXT", default=None
)
_EMISSIONS_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_EMISSIONS_ACTIVE_CONTEXT", default=None
)
_ROUGHNESS_IN_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_ROUGHNESS_IN_ACTIVE_CONTEXT", default=None
)
_LAMBDA_C_ACTIVE_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_LAMBDA_C_ACTIVE_CONTEXT", default=None
)
# Names of the site air-temperature fields read under the selected physics.
_SITE_AIR_TEMPERATURES_CONTEXT: ContextVar[frozenset[str] | None] = ContextVar(
    "_SITE_AIR_TEMPERATURES_CONTEXT", default=None
)
_RSL_METHOD_CONTEXT: ContextVar[int | None] = ContextVar(
    "_RSL_METHOD_CONTEXT", default=None
)
# Resolved ``storage_heat`` code while ``SUEWSConfig.to_df_state`` exports the
# sites, so land-cover ``thermal_layers`` know which layers the kernel reads.
# None (standalone export or unresolved selector) keeps the export strict.
_STORAGE_HEAT_CODE_CONTEXT: ContextVar[int | None] = ContextVar(
    "_STORAGE_HEAT_CODE_CONTEXT", default=None
)
_LEAVE_OUT_UNUSABLE_LAYERS: ContextVar[bool] = ContextVar(
    "_LEAVE_OUT_UNUSABLE_LAYERS", default=False
)

_EHC_IMPLICIT_STEBBS_TEMP_FIELDS: frozenset[str] = frozenset(
    {"temperature_air_indoor_initial"}
)
# ``properties`` fields describing the site's outdoor air-temperature climate.
SITE_AIR_TEMPERATURE_FIELDS: tuple[str, ...] = (
    "temperature_air_annual_mean",
    "temperature_air_month_mean_diffmax",
)
_STORAGE_HEAT_NAME_CODES: dict[str, int] = {
    "none": 0,
    "observed": 0,
    "ohm": 1,
    "ohm_without_qf": 1,
    "anohm": 3,
    "s17": 3,
    "estm": 4,
    "o05": 4,
    "ehc": 5,
    "dyohm": 6,
    "l25": 6,
    "stebbs": 7,
    "dyohm_building": 8,
    "dyohm_buildings": 8,
    "dyohm_bldg": 8,
    "dyohm_bldgs": 8,
}


def resolve_physics_option_code(field_name: str, value: Any) -> int | None:
    """Resolve a raw ``model.physics.<field_name>`` selector to its integer code.

    Delegates orthogonal/family/readable-name normalisation to
    ``physics_orthogonal`` and ``physics_families`` so every public YAML
    spelling resolves identically without duplicating code tables. Returns
    ``None`` when *value* is null, boolean, non-integer, or malformed.
    """
    if value is None:
        return None
    from .physics_families import coerce_nested_to_flat
    from .physics_orthogonal import (
        coerce_orthogonal_to_flat,
        fold_storage_heat_ohm_inc_qf,
    )

    candidate: Any = value
    if field_name == "storage_heat" and isinstance(candidate, Mapping):
        try:
            folded = fold_storage_heat_ohm_inc_qf(
                {"storage_heat": dict(candidate)}, "ModelPhysics", legacy_nested=False
            )
            candidate = folded.get("storage_heat", candidate)
        except ValueError:
            return None

    try:
        candidate = coerce_orthogonal_to_flat(field_name, candidate)
        candidate = coerce_nested_to_flat(field_name, candidate)
    except (ValueError, TypeError):
        return None

    raw = _unwrap_selector_raw(candidate)
    if isinstance(raw, bool):
        return None
    if isinstance(raw, (int, float)):
        try:
            fval = float(raw)
        except OverflowError:
            return None
        if math.isfinite(fval) and fval.is_integer():
            return int(fval)
        return None
    if isinstance(raw, str):
        text = raw.strip()
        try:
            fval = float(text)
        except ValueError:
            return None
        if math.isfinite(fval) and fval.is_integer():
            return int(fval)
    return None


def _physics_selector_aliases(canonical: str) -> tuple[str, ...]:
    """Keep the selector reader's historical priority ahead of older ledger names."""
    owner = "ModelPhysics"
    aliases = known_spellings(owner, canonical, own_only=True)[1:]
    schema_names = spellings_of(owner, canonical)
    # Momentum has two reader-only aliases that predate support for its
    # intermediate schema name. Preserve their ledger order after the bridge.
    reader_only = [name for name in aliases if name not in schema_names]
    priority = (
        bridge_columns(owner).get(canonical),
        *reader_only,
        latest_legacy_names(owner).get(canonical),
        *aliases,
    )
    return tuple(name for name in dict.fromkeys(priority) if name in aliases)


def _extract_physics_raw_field(
    physics: Any, canonical: str, aliases: tuple[str, ...] | None = None
) -> tuple[bool, Any]:
    """Read a physics selector from a ``ModelPhysics`` instance or raw mapping."""
    if physics is None:
        return (False, None)
    if isinstance(physics, Mapping):
        extra = _physics_selector_aliases(canonical) if aliases is None else aliases
        for key in (canonical, *extra):
            if key in physics:
                return (True, physics[key])
        return (False, None)
    if hasattr(physics, canonical):
        return (True, getattr(physics, canonical))
    return (False, None)


def resolve_storage_heat_code(physics: Any) -> int | None:
    """Resolve ``model.physics.storage_heat`` to its integer code; ``1`` when omitted."""
    found, raw = _extract_physics_raw_field(physics, "storage_heat")
    if not found:
        return 1
    return resolve_physics_option_code("storage_heat", raw)


def resolve_ehc_coupling_code(physics: Any) -> int | None:
    """Resolve ``model.physics.ehc_surface_coupling`` to 0/1; ``1`` (implicit) when omitted."""
    found, raw = _extract_physics_raw_field(physics, "ehc_surface_coupling", ())
    if not found:
        return 1
    unwrapped = _unwrap_selector_raw(raw)
    if isinstance(unwrapped, bool):
        return int(unwrapped)
    code = resolve_physics_option_code("ehc_surface_coupling", raw)
    return code if code in (0, 1) else None


def resolve_net_radiation_code(physics: Any) -> int | None:
    """Resolve ``model.physics.net_radiation`` to its integer code; ``3`` when omitted."""
    found, raw = _extract_physics_raw_field(physics, "net_radiation")
    if not found:
        return 3
    return resolve_physics_option_code("net_radiation", raw)


def resolve_emissions_code(physics: Any) -> int | None:
    """Resolve ``model.physics.emissions`` to its integer code; ``2`` when omitted."""
    found, raw = _extract_physics_raw_field(physics, "emissions")
    if not found:
        return 2
    return resolve_physics_option_code("emissions", raw)


def resolve_roughness_mom_code(physics: Any) -> int | None:
    """Resolve ``model.physics.roughness_length_momentum`` to its integer code; ``2`` when omitted."""
    found, raw = _extract_physics_raw_field(physics, "roughness_length_momentum")
    if not found:
        return 2
    return resolve_physics_option_code("roughness_length_momentum", raw)


def resolve_rsl_code(physics: Any) -> int | None:
    """Resolve ``model.physics.roughness_sublayer`` to its integer code; ``2`` when omitted."""
    found, raw = _extract_physics_raw_field(physics, "roughness_sublayer")
    if not found:
        return 2
    return resolve_physics_option_code("roughness_sublayer", raw)


def is_ohm_active_for_storage_heat(sh_code: int | None) -> bool:
    """Return True when OHM coefficients are read (all codes except 0=Observed, 5=EHC)."""
    return sh_code is None or sh_code not in (0, 5)


def is_ohm_inc_qf_read(sh_code: int | None) -> bool:
    """Return True when storage heat reads ``ohm_inc_qf`` (1=OHM, 8=DyOHM for buildings).

    DyOHM and STEBBS take the net all-wave radiation of each surface, to which
    the kernel never adds the anthropogenic heat flux.
    """
    return sh_code is None or sh_code in (1, 8)


def is_spartacus_active_for_net_radiation(nrad_code: int | None) -> bool:
    """Return True when SPARTACUS is active (``net_radiation > 1000`` or unresolved)."""
    return nrad_code is None or nrad_code > 1000


def is_vertical_layers_active(sh_code: int | None, nrad_code: int | None) -> bool:
    """Return True when ``vertical_layers`` is consumed (EHC, SPARTACUS, or unresolved)."""
    if sh_code is None or nrad_code is None:
        return True
    return sh_code == 5 or nrad_code > 1000


def is_roughness_in_active(mom_code: int | None, rsl_code: int | None) -> bool:
    """Return True when ``z0m_in``/``zdm_in`` are consumed (``mom == 1`` or ``rsl != 1``)."""
    if mom_code is None or rsl_code is None:
        return True
    return mom_code == 1 or rsl_code != 1


def surface_thermal_layer_contract(
    sh_code: int | None, surface_type: str
) -> tuple[bool, bool]:
    """Return ``(require_all, check_supplied_k_cp)`` for a land-cover surface.

    ``require_all``: every ``thermal_layers`` field is read under *sh_code*
    (EHC, DyOHM, STEBBS outside ``bldgs``, DyOHM-building on ``bldgs``, or an
    unresolved selector). ``check_supplied_k_cp``: the supplied ``k`` and
    ``rho_cp`` are still read (the first-layer diagnostic outside those
    schemes). Both are False where the scheme reads no material layer for
    *surface_type* (STEBBS on ``bldgs``, DyOHM-building outside ``bldgs``).
    """
    if sh_code is None or sh_code in {5, 6}:
        return (True, True)
    # STEBBS (7) reads every layer outside bldgs and none on bldgs;
    # DyOHM-building (8) the reverse.
    is_bldgs = surface_type == "bldgs"
    reads_layers = {7: not is_bldgs, 8: is_bldgs}.get(sh_code)
    if reads_layers is None:
        return (False, True)
    return (True, True) if reads_layers else (False, False)


@contextmanager
def storage_heat_code_context(sh_code: int | None) -> Generator[None, None, None]:
    """Expose the resolved ``storage_heat`` code to land-cover ``thermal_layers``."""
    token = _STORAGE_HEAT_CODE_CONTEXT.set(sh_code)
    try:
        yield
    finally:
        _STORAGE_HEAT_CODE_CONTEXT.reset(token)


@contextmanager
def leave_out_unusable_layers() -> Generator[None, None, None]:
    """Export ``vertical_layers`` no scheme reads and ``df_state`` cannot hold as absent."""
    token = _LEAVE_OUT_UNUSABLE_LAYERS.set(True)
    try:
        yield
    finally:
        _LEAVE_OUT_UNUSABLE_LAYERS.reset(token)


def unusable_layers_left_out() -> bool:
    """Return whether :func:`leave_out_unusable_layers` is in force."""
    return _LEAVE_OUT_UNUSABLE_LAYERS.get()


def is_lambda_c_active(sh_code: int | None) -> bool:
    """Return True when ``lambda_c`` is consumed (``storage_heat in {6, 8}`` or unresolved)."""
    return sh_code is None or sh_code in (6, 8)


def is_anthropogenic_emissions_active(em_code: int | None) -> bool:
    """Return True when the SUEWS anthropogenic heat/CO2 calculation reads its inputs.

    ``SUEWS_cal_AnthropogenicEmission`` evaluates the modelled heat and CO2
    branches for every ``emissions`` code except observed QF (``0``) and
    STEBBS anthropogenic heat (``7``), which takes QF from the STEBBS building
    energy model and returns before reading any ``anthropogenic_emissions``
    input. An unresolved code (``None``) is treated as active.
    """
    return em_code is None or em_code not in {0, 7}


def is_biogenic_co2_active(em_code: int | None) -> bool:
    """Return True when biogenic CO2 is active (codes 11..16, 21..26, 31..36, 41..46)."""
    if em_code is None:
        return True
    return (em_code // 10) in (1, 2, 3, 4) and (em_code % 10) in (1, 2, 3, 4, 5, 6)


def resolve_stebbs_shared_temp_fields(physics: Any) -> frozenset[str]:
    """Return ``properties.stebbs`` temperature fields actively consumed when STEBBS is off.

    Even when STEBBS is disabled, Fortran ``ehc_implicit_boundaries``
    (``storage_heat == 5`` with implicit ``ehc_surface_coupling != 0``) consumes
    ``temperature_air_indoor_initial``.
    """
    if physics is None or not _is_ehc_implicit(physics):
        return frozenset()
    return _EHC_IMPLICIT_STEBBS_TEMP_FIELDS


def _is_ehc_implicit(physics: Any) -> bool:
    """Return True when EHC storage heat runs with implicit surface coupling."""
    return (
        resolve_storage_heat_code(physics) == 5
        and resolve_ehc_coupling_code(physics) != 0
    )


def site_air_temperature_fields_read(
    sh_code: int | None, *, stebbs_on: bool, ehc_implicit: bool
) -> frozenset[str]:
    """Return the :data:`SITE_AIR_TEMPERATURE_FIELDS` these selections read.

    STEBBS and Fortran ``ehc_implicit_boundaries`` (``storage_heat == 5`` with
    implicit ``ehc_surface_coupling != 0``) read both.
    ``suews_update_tsurf_dyohm`` reads ``temperature_air_annual_mean`` as the
    deep soil temperature under every storage-heat method except ordinary OHM
    (1, skipped since gh#2823) and ``dyohm_building`` (8).
    """
    if stebbs_on or (sh_code == 5 and ehc_implicit):
        return frozenset(SITE_AIR_TEMPERATURE_FIELDS)
    if sh_code is not None and sh_code not in {1, 8}:
        return frozenset({"temperature_air_annual_mean"})
    return frozenset()


def resolve_site_air_temperature_fields(physics: Any) -> frozenset[str]:
    """Return the :data:`SITE_AIR_TEMPERATURE_FIELDS` the selected physics reads.

    An unusable STEBBS switch or EHC coupling counts as reading them.
    """
    return site_air_temperature_fields_read(
        resolve_storage_heat_code(physics),
        stebbs_on=resolve_stebbs_method_code(physics) != 0,
        ehc_implicit=resolve_ehc_coupling_code(physics) != 0,
    )


_SNOW_USE_NAME_CODES: dict[str, int] = {
    "disabled": 0,
    "enabled": 1,
}
_SOIL_MOISTURE_NAME_CODES: dict[str, int] = {
    "modelled": 0,
    "modeled": 0,
    "observed": 1,
    "observed_volumetric": 1,
    "observed_gravimetric": 2,
}
_STEBBS_BOOL_TRUE: frozenset[str] = frozenset({"1", "true", "t", "yes", "y", "on"})
_STEBBS_BOOL_FALSE: frozenset[str] = frozenset({"0", "false", "f", "no", "n", "off"})
_STEBBS_METHOD_NAME_CODES: dict[str, int] = {
    "none": 0,
    "default": 1,
    "provided": 2,
}


def _unwrap_selector_raw(value: Any) -> Any:
    """Unwrap RefValue, single-key ``{"value": ...}`` mappings, Enum, and NumPy scalars."""
    seen: set[int] = set()
    while True:
        if id(value) in seen:
            return None
        seen.add(id(value))
        if isinstance(value, RefValue):
            value = value.value
            continue
        if isinstance(value, Mapping) and "value" in value:
            value = value["value"]
            continue
        break
    if isinstance(value, Enum):
        value = value.value
    if isinstance(value, np.generic):
        value = value.item()
    return value


def resolve_snow_use_code(value: Any) -> int | None:
    """Resolve a raw ``snow_use`` selector to 0 or 1; ``None`` if unknown or malformed.

    YAML reads ``snow: on`` as true, which the model takes as enabled.
    """
    raw = _unwrap_selector_raw(value)
    if isinstance(raw, bool):
        return int(raw)
    if isinstance(raw, str):
        text = raw.strip().lower()
        try:
            num = float(text)
        except ValueError:
            return _SNOW_USE_NAME_CODES.get(text.rsplit(".", 1)[-1])
        if math.isfinite(num) and num.is_integer() and int(num) in (0, 1):
            return int(num)
        return None
    if isinstance(raw, (int, float)) and math.isfinite(float(raw)):
        fval = float(raw)
        if fval.is_integer() and int(fval) in (0, 1):
            return int(fval)
    return None


def resolve_soil_moisture_code(value: Any) -> int | None:
    """Resolve a raw ``soil_moisture`` selector to 0, 1 or 2; ``None`` if unknown."""
    raw = _unwrap_selector_raw(value)
    if isinstance(raw, bool):
        return None
    if isinstance(raw, str):
        text = raw.strip().lower()
        try:
            num = float(text)
        except ValueError:
            return _SOIL_MOISTURE_NAME_CODES.get(text.rsplit(".", 1)[-1])
        if math.isfinite(num) and num.is_integer() and int(num) in (0, 1, 2):
            return int(num)
        return None
    if isinstance(raw, (int, float)) and math.isfinite(float(raw)):
        fval = float(raw)
        if fval.is_integer() and int(fval) in (0, 1, 2):
            return int(fval)
    return None


def resolve_stebbs_enabled_bool(value: Any) -> bool | None:
    """Resolve a raw ``stebbs.enabled`` scalar to bool; ``None`` if null or malformed."""
    raw = _unwrap_selector_raw(value)
    if isinstance(raw, bool):
        return raw
    if isinstance(raw, (int, float)) and not isinstance(raw, bool):
        try:
            fval = float(raw)
        except OverflowError:
            return None
        if math.isfinite(fval) and fval.is_integer() and int(fval) in (0, 1):
            return bool(int(fval))
        return None
    if isinstance(raw, str):
        text = raw.strip().lower()
        if text in _STEBBS_BOOL_TRUE:
            return True
        if text in _STEBBS_BOOL_FALSE:
            return False
    return None


def _resolve_legacy_stebbs_scalar(value: Any) -> int | None:
    """Resolve legacy flat ``stebbs`` / ``stebbsmethod`` scalar to 0, 1, or 2."""
    if isinstance(value, Mapping) and not (
        "value" in value and set(value.keys()) <= {"value", "ref"}
    ):
        return None
    raw = _unwrap_selector_raw(value)
    if isinstance(raw, bool):
        return int(raw)
    if isinstance(raw, str):
        text = raw.strip().lower()
        try:
            num = float(text)
        except ValueError:
            return _STEBBS_METHOD_NAME_CODES.get(text.rsplit(".", 1)[-1])
        if math.isfinite(num) and num.is_integer() and int(num) in (0, 1, 2):
            return int(num)
        return None
    if isinstance(raw, (int, float)) and math.isfinite(float(raw)):
        fval = float(raw)
        if fval.is_integer() and int(fval) in (0, 1, 2):
            return int(fval)
    return None


def resolve_stebbs_method_code(physics: Any) -> int | None:
    """Resolve ``model.physics`` (model or raw mapping) to composed ``stebbsmethod`` (0/1/2).

    Returns ``0`` when STEBBS is cleanly disabled (or omitted, since
    ``StebbsPhysics.enabled`` defaults to ``False``), ``1`` or ``2`` when
    enabled, and ``None`` when the STEBBS master switch is missing/null/
    malformed or carries conflicting aliases (staying conservative/strict).
    """
    if physics is None:
        return 0

    if isinstance(physics, Mapping):
        master_keys = [
            key for key in spellings_of("ModelPhysics", "stebbs") if key in physics
        ]
        if len(master_keys) > 1:
            return None
        if not master_keys:
            return 0
        key = master_keys[0]
        entry = physics[key]
        if key != "stebbs":
            return _resolve_legacy_stebbs_scalar(entry)

        if entry is None:
            return None
        if not isinstance(entry, (Mapping, int, float, bool, str, RefValue)) and hasattr(
            entry, "enabled"
        ):
            enabled_bool = resolve_stebbs_enabled_bool(getattr(entry, "enabled", None))
            if enabled_bool is False:
                return 0
            if enabled_bool is None:
                return None
            return 1
        if isinstance(entry, Mapping):
            is_ref_scalar = "value" in entry and set(entry.keys()) <= {"value", "ref"}
            if is_ref_scalar:
                return _resolve_legacy_stebbs_scalar(entry)
            if "value" in entry:
                # Ambiguous hybrid mapping (e.g. legacy value mixed with nested keys).
                return None
            if "enabled" in entry:
                enabled_bool = resolve_stebbs_enabled_bool(entry["enabled"])
                if enabled_bool is False:
                    return 0
                if enabled_bool is None:
                    return None
                return 1
            return 0
        return _resolve_legacy_stebbs_scalar(entry)

    stebbs = getattr(physics, "stebbs", None)
    if stebbs is None:
        return None
    enabled_bool = resolve_stebbs_enabled_bool(getattr(stebbs, "enabled", None))
    if enabled_bool is False:
        return 0
    if enabled_bool is None:
        return None
    return 1


def is_finite_real_number(value: Any) -> bool:
    """Return True iff *value* is a non-bool finite int/float/NumPy real scalar."""
    if isinstance(value, (bool, np.bool_)):
        return False
    if not isinstance(value, (int, float, np.number)):
        return False
    try:
        return math.isfinite(float(value))
    except (TypeError, ValueError, OverflowError):
        return False


def _coerce_inactive_float_scalar(
    inner: Any, *, allow_null: bool, allow_non_finite: bool
) -> tuple[bool, Any]:
    """Coerce a bare scalar inside an inactive float field without enforcing active bounds."""
    if isinstance(inner, np.generic):
        inner = inner.item()
    if inner is None:
        return (True, None) if allow_null else (False, inner)
    if isinstance(inner, bool) or not isinstance(inner, (int, float)):
        return (False, inner)
    try:
        fval = float(inner)
    except OverflowError:
        return (False, inner)
    if not allow_non_finite and not math.isfinite(fval):
        return (False, inner)
    return (True, fval)


def normalise_inactive_float_value(
    raw: Any,
    *,
    allow_null: bool,
    allow_non_finite: bool,
) -> tuple[bool, Any]:
    """Normalise an inactive ``FlexibleRefValue(float)`` input without enforcing active bounds.

    Returns ``(True, normalised_value)`` when *raw* is an acceptable inactive value
    (preserving ``RefValue`` wrappers and optional ``ref`` metadata), or
    ``(False, raw)`` when *raw* should fall through to strict Pydantic validation
    (e.g. booleans, malformed strings, containers, or disallowed ``None`` / non-finite).
    """
    if isinstance(raw, np.generic):
        raw = raw.item()

    if isinstance(raw, RefValue):
        ok, inner = _coerce_inactive_float_scalar(
            raw.value, allow_null=allow_null, allow_non_finite=allow_non_finite
        )
        if not ok:
            return (False, raw)
        rv = (
            RefValue[float].model_construct(value=None, ref=raw.ref)
            if inner is None
            else RefValue[float](value=inner, ref=raw.ref)
        )
        return (True, rv)

    if isinstance(raw, Mapping) and "value" in raw and set(raw.keys()) <= {"value", "ref"}:
        ok, inner = _coerce_inactive_float_scalar(
            raw["value"], allow_null=allow_null, allow_non_finite=allow_non_finite
        )
        ref_raw = raw.get("ref")
        if not ok or (
            ref_raw is not None and not isinstance(ref_raw, (Mapping, Reference))
        ):
            return (False, raw)
        ref_obj = (
            Reference.model_validate(ref_raw, extra="forbid")
            if isinstance(ref_raw, Mapping)
            else ref_raw
        )
        rv = (
            RefValue[float].model_construct(value=None, ref=ref_obj)
            if inner is None
            else RefValue[float](value=inner, ref=ref_obj)
        )
        return (True, rv)

    return _coerce_inactive_float_scalar(
        raw, allow_null=allow_null, allow_non_finite=allow_non_finite
    )


def _coerce_inactive_int_scalar(
    inner: Any, *, allow_null: bool
) -> tuple[bool, Any]:
    """Coerce a bare scalar inside an inactive int field without enforcing active bounds."""
    if isinstance(inner, np.generic):
        inner = inner.item()
    if inner is None:
        return (True, None) if allow_null else (False, inner)
    if isinstance(inner, bool):
        return (False, inner)
    if isinstance(inner, int):
        return (True, inner)
    if isinstance(inner, float):
        if math.isfinite(inner) and inner.is_integer():
            return (True, int(inner))
        return (False, inner)
    return (False, inner)


def normalise_inactive_int_value(
    raw: Any,
    *,
    allow_null: bool = True,
) -> tuple[bool, Any]:
    """Normalise an inactive ``FlexibleRefValue(int)`` input without enforcing active bounds.

    Rejects booleans, non-finite floats, fractional floats, strings, and
    containers so native BR-02 integer type contracts stay enforced.
    """
    if isinstance(raw, np.generic):
        raw = raw.item()

    if isinstance(raw, RefValue):
        ok, inner = _coerce_inactive_int_scalar(raw.value, allow_null=allow_null)
        if not ok:
            return (False, raw)
        rv = (
            RefValue[int].model_construct(value=None, ref=raw.ref)
            if inner is None
            else RefValue[int](value=inner, ref=raw.ref)
        )
        return (True, rv)

    if isinstance(raw, Mapping) and "value" in raw and set(raw.keys()) <= {"value", "ref"}:
        ok, inner = _coerce_inactive_int_scalar(raw["value"], allow_null=allow_null)
        ref_raw = raw.get("ref")
        if not ok or (
            ref_raw is not None and not isinstance(ref_raw, (Mapping, Reference))
        ):
            return (False, raw)
        ref_obj = (
            Reference.model_validate(ref_raw, extra="forbid")
            if isinstance(ref_raw, Mapping)
            else ref_raw
        )
        rv = (
            RefValue[int].model_construct(value=None, ref=ref_obj)
            if inner is None
            else RefValue[int](value=inner, ref=ref_obj)
        )
        return (True, rv)

    return _coerce_inactive_int_scalar(raw, allow_null=allow_null)


def _coerce_inactive_float_list(
    inner: Any, *, allow_null: bool, allow_null_items: bool
) -> tuple[bool, Any]:
    """Coerce a bare list inside an inactive ``FlexibleRefValue(List[float])`` field."""
    if inner is None:
        return (True, None) if allow_null else (False, inner)
    if not isinstance(inner, list):
        return (False, inner)
    out: list[float | None] = []
    for item in inner:
        if isinstance(item, np.generic):
            item = item.item()
        if item is None:
            if not allow_null_items:
                return (False, inner)
            out.append(None)
            continue
        if isinstance(item, bool) or not isinstance(item, (int, float)):
            return (False, inner)
        try:
            fval = float(item)
        except OverflowError:
            return (False, inner)
        if not math.isfinite(fval):
            return (False, inner)
        out.append(fval)
    return (True, out)


def normalise_inactive_float_list_value(
    raw: Any,
    *,
    allow_null: bool = True,
    allow_null_items: bool = True,
) -> tuple[bool, Any]:
    """Normalise an inactive ``FlexibleRefValue(List[float])`` without active length checks."""
    if isinstance(raw, RefValue):
        ok, inner = _coerce_inactive_float_list(
            raw.value, allow_null=allow_null, allow_null_items=allow_null_items
        )
        if not ok:
            return (False, raw)
        if isinstance(inner, list) and not any(x is None for x in inner):
            rv = RefValue[List[float]](value=inner, ref=raw.ref)
        else:
            rv = RefValue[List[float]].model_construct(value=inner, ref=raw.ref)
        return (True, rv)

    if isinstance(raw, Mapping) and "value" in raw and set(raw.keys()) <= {"value", "ref"}:
        ok, inner = _coerce_inactive_float_list(
            raw["value"], allow_null=allow_null, allow_null_items=allow_null_items
        )
        ref_raw = raw.get("ref")
        if not ok or (
            ref_raw is not None and not isinstance(ref_raw, (Mapping, Reference))
        ):
            return (False, raw)
        ref_obj = (
            Reference.model_validate(ref_raw, extra="forbid")
            if isinstance(ref_raw, Mapping)
            else ref_raw
        )
        if isinstance(inner, list) and not any(x is None for x in inner):
            rv = RefValue[List[float]](value=inner, ref=ref_obj)
        else:
            rv = RefValue[List[float]].model_construct(value=inner, ref=ref_obj)
        return (True, rv)

    return _coerce_inactive_float_list(
        raw, allow_null=allow_null, allow_null_items=allow_null_items
    )


def _extract_sfr_map(land_cover: Any) -> dict[str, float] | None:
    """Extract resolved ``sfr`` floats for the seven land-cover surfaces, or ``None`` if unresolved."""
    if land_cover is None:
        return None
    sfr_map: dict[str, float] = {}
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"):
        if isinstance(land_cover, Mapping):
            surf_obj = land_cover.get(surf)
            if surf_obj is None:
                # Omitted surface falls back to Pydantic default sfr = 1/7 (> 0).
                sfr_map[surf] = 1.0 / 7.0
                continue
            raw_sfr = surf_obj.get("sfr", 1.0 / 7.0) if isinstance(surf_obj, Mapping) else getattr(surf_obj, "sfr", 1.0 / 7.0)
        else:
            surf_obj = getattr(land_cover, surf, None)
            if surf_obj is None:
                return None
            raw_sfr = getattr(surf_obj, "sfr", None)
        val = _unwrap_selector_raw(raw_sfr)
        if not is_finite_real_number(val):
            return None
        sfr_map[surf] = float(val)
    return sfr_map


def site_non_water_active(land_cover: Any) -> bool:
    """Return True when any non-water surface has ``sfr > 0`` (or ``sfr`` unresolved)."""
    sfr_map = _extract_sfr_map(land_cover)
    if sfr_map is None:
        return True
    return any(
        sfr_map[s] > 0.0 for s in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
    )


def site_runoff_to_water_active(land_cover: Any) -> bool:
    """Return True when non-water surfaces are active and ``water.sfr > float32(1e-7)``."""
    sfr_map = _extract_sfr_map(land_cover)
    if sfr_map is None:
        return True
    non_water = any(
        sfr_map[s] > 0.0 for s in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
    )
    return non_water and sfr_map["water"] > float(np.float32(1e-7))


def site_any_veg_active(land_cover: Any) -> bool:
    """Return True when any vegetated surface has ``sfr > 0`` (or ``sfr`` unresolved)."""
    sfr_map = _extract_sfr_map(land_cover)
    if sfr_map is None:
        return True
    return any(sfr_map[s] > 0.0 for s in ("evetr", "dectr", "grass"))


# Single-precision literals of the RSL kernel, promoted to double as the kernel
# compares them: the ``flag_RSL`` PAI window under ``RSLMethod == 2``
# (``suews_phys_rslprof.f95``) and the evergreen crown porosity
# (``porosity_evetr`` in ``suews_phys_resist.f95``).
RSL_PAI_LOWER: float = float(np.float32(0.1))
RSL_PAI_UPPER: float = float(np.float32(0.68))
POROSITY_EVETR: float = float(np.float32(0.32))


def site_rsl_may_run(rsl_code: int | None, land_cover: Any) -> bool:
    """Return True when ``RSL_cal_prms`` can execute (exact Fortran/Rust f32 thresholds)."""
    if rsl_code is None:
        return True
    if rsl_code == 1:
        return True
    if rsl_code != 2:
        return False
    sfr_map = _extract_sfr_map(land_cover)
    if sfr_map is None:
        return True
    bldg = sfr_map["bldgs"]
    pai_upper = bldg + sfr_map["evetr"] + sfr_map["dectr"]
    return pai_upper > RSL_PAI_LOWER and bldg < RSL_PAI_UPPER


_NON_FINITE_STRINGS: frozenset[str] = frozenset(
    {"nan", "+nan", "-nan", "inf", "+inf", "-inf", "infinity", "+infinity", "-infinity"}
)


def is_bool_scalar_or_wrapped(val: Any) -> bool:
    """Return True when *val* is a bare, ``RefValue``-wrapped, or mapping-wrapped boolean."""
    inner = (
        val.value
        if isinstance(val, RefValue)
        else (
            val["value"]
            if isinstance(val, Mapping)
            and "value" in val
            and set(val.keys()) <= {"value", "ref"}
            else val
        )
    )
    return isinstance(inner, (bool, np.bool_))


def is_non_finite_value(val: Any) -> bool:
    """Return True when *val* is a non-finite number or a non-finite numeric string."""
    if isinstance(val, str):
        stripped = val.strip()
        if stripped.lower() in _NON_FINITE_STRINGS:
            return True
        if stripped and "_" not in stripped:
            try:
                return not math.isfinite(float(stripped))
            except ValueError:
                return False
            except OverflowError:
                return True
        return False
    if isinstance(val, (int, float, np.number)) and not isinstance(
        val, (bool, np.bool_)
    ):
        try:
            return not math.isfinite(float(val))
        except OverflowError:
            return True
    return False


def _coerce_inactive_stebbs_scalar(
    inner: Any,
    *,
    allow_null: bool,
    allow_string: bool,
    int_preferred: bool,
) -> tuple[bool, Any]:
    """Coerce a bare scalar inside an inactive STEBBS/archetype field."""
    if isinstance(inner, np.generic):
        inner = inner.item()
    if inner is None:
        return (True, None) if allow_null else (False, inner)
    if isinstance(inner, bool):
        return (False, inner)
    if isinstance(inner, Enum):
        inner = inner.value
    if isinstance(inner, str):
        if not allow_string:
            return (False, inner)
        stripped = inner.strip()
        if stripped.lower() in _NON_FINITE_STRINGS:
            return (False, inner)
        if stripped and "_" not in stripped:
            try:
                fval = float(stripped)
            except ValueError:
                return (True, inner)
            if not math.isfinite(fval):
                return (False, inner)
            if (
                int_preferred
                and fval.is_integer()
                and not any(ch in stripped for ch in (".", "e", "E"))
            ):
                return (True, int(fval))
            return (True, fval)
        return (True, inner)
    if isinstance(inner, (int, float)):
        try:
            fval = float(inner)
        except OverflowError:
            return (False, inner)
        if not math.isfinite(fval):
            return (False, inner)
        if int_preferred and fval.is_integer():
            return (True, int(fval))
        return (True, fval)
    return (False, inner)


def normalise_inactive_stebbs_scalar(
    raw: Any,
    *,
    allow_null: bool = True,
    allow_string: bool = True,
    int_preferred: bool = False,
) -> tuple[bool, Any]:
    """Normalise an inactive STEBBS/archetype scalar or switch without active bounds.

    Accepts ``None``, finite numbers, and non-NaN/Inf placeholder strings (bare,
    ``RefValue``-wrapped, or ``{"value": ..., "ref": ...}``). Rejects booleans,
    non-finite numbers (``NaN``/``Inf``), containers, and mappings with extra
    keys so structural defects and native non-finite guards stay enforced.
    """
    if isinstance(raw, np.generic):
        raw = raw.item()

    if isinstance(raw, RefValue):
        ok, inner = _coerce_inactive_stebbs_scalar(
            raw.value,
            allow_null=allow_null,
            allow_string=allow_string,
            int_preferred=int_preferred,
        )
        if not ok:
            return (False, raw)
        rv = (
            RefValue.model_construct(value=None, ref=raw.ref)
            if inner is None
            else RefValue(value=inner, ref=raw.ref)
        )
        return (True, rv)

    if (
        isinstance(raw, Mapping)
        and "value" in raw
        and set(raw.keys()) <= {"value", "ref"}
    ):
        ok, inner = _coerce_inactive_stebbs_scalar(
            raw["value"],
            allow_null=allow_null,
            allow_string=allow_string,
            int_preferred=int_preferred,
        )
        ref_raw = raw.get("ref")
        if not ok or (
            ref_raw is not None and not isinstance(ref_raw, (Mapping, Reference))
        ):
            return (False, raw)
        ref_obj = (
            Reference.model_validate(ref_raw, extra="forbid")
            if isinstance(ref_raw, Mapping)
            else ref_raw
        )
        rv = (
            RefValue.model_construct(value=None, ref=ref_obj)
            if inner is None
            else RefValue(value=inner, ref=ref_obj)
        )
        return (True, rv)

    return _coerce_inactive_stebbs_scalar(
        raw,
        allow_null=allow_null,
        allow_string=allow_string,
        int_preferred=int_preferred,
    )


def serialise_relaxed_ref_float(value: Any, handler: Any) -> Any:
    """Serialise relaxed inactive ``FlexibleRefValue(float)`` values without Pydantic warnings."""
    if value is None:
        return None
    if isinstance(value, RefValue):
        if value.value is None:
            out: dict[str, Any] = {"value": None}
            if value.ref is not None:
                out["ref"] = (
                    value.ref.model_dump(mode="json", exclude_none=True)
                    if hasattr(value.ref, "model_dump")
                    else value.ref
                )
            return out
        return handler(value)
    return handler(value)


def serialise_relaxed_ref_value(
    value: Any,
    handler: Any,
    info: Any = None,
    *,
    expected_scalar_types: tuple[type, ...] = (int, float),
    allowed_literals: tuple[Any, ...] | None = None,
) -> Any:
    """Serialise relaxed inactive ``FlexibleRefValue(T)`` values without Pydantic warnings."""
    if value is None:
        return None

    def _matches_expected(inner: Any) -> bool:
        if inner is None or isinstance(inner, bool):
            return False
        if allowed_literals is not None:
            return inner in allowed_literals
        return isinstance(inner, expected_scalar_types)

    is_json = getattr(info, "mode", "json") == "json"
    exclude_none = bool(getattr(info, "exclude_none", False))
    if isinstance(value, RefValue):
        inner = value.value
        # RefValue(0) auto-parametrises to RefValue[int], which triggers a
        # Pydantic union warning against RefValue[Literal[...]]; emit the
        # equivalent mapping directly whenever allowed_literals is set or the
        # wrapped value is relaxed/non-conforming.
        if allowed_literals is None and _matches_expected(inner):
            return handler(value)
        if is_json:
            out: dict[str, Any] = {"value": inner}
            if value.ref is not None:
                out["ref"] = (
                    value.ref.model_dump(mode="json", exclude_none=exclude_none)
                    if hasattr(value.ref, "model_dump")
                    else value.ref
                )
            elif not exclude_none:
                out["ref"] = None
            return out
        return {
            "value": inner,
            "ref": (
                value.ref.model_dump()
                if hasattr(value.ref, "model_dump")
                else value.ref
            ),
        }

    if _matches_expected(value):
        return handler(value)
    return value


class _WeakConfigRef:
    """Picklable, copy-aware weak reference to an owning ``SUEWSConfig``."""

    __slots__ = ("_ref",)

    def __init__(self, config: Any | None = None) -> None:
        self._ref = weakref.ref(config) if config is not None else None

    def get(self) -> Any | None:
        """Return the owning ``SUEWSConfig`` if still alive, else ``None``."""
        return self._ref() if self._ref is not None else None

    def __getstate__(self) -> None:
        return None

    def __setstate__(self, state: Any) -> None:
        self._ref = None

    def __deepcopy__(self, memo: dict[int, Any]) -> "_WeakConfigRef":
        target = self.get()
        if target is None:
            return _WeakConfigRef(None)
        copied_target = memo.get(id(target))
        if copied_target is not None:
            return _WeakConfigRef(copied_target)
        return _WeakConfigRef(None)


class _SchemeActiveGuard:
    """Picklable, copy-aware callable checking whether a scheme is currently active.

    Attached to ``RefValue._non_null_guard`` on scheme-gated fields so in-place
    ``.value = None`` mutations dynamically consult the owning ``SUEWSConfig``'s
    live physics switch (both active->inactive and inactive->active transitions).
    """

    __slots__ = ("_config_ref", "_fallback_active", "_owner_ref", "_scheme")

    def __init__(
        self,
        scheme: Literal[
            "snow",
            "soil_obs",
            "stebbs",
            "ehc",
            "ehc_facet",
            "ehc_implicit",
            "ohm",
            "spartacus",
            "vertical_layers",
            "emissions",
            "roughness_in",
            "lambda_c",
            "temperature_air_annual_mean",
            "temperature_air_month_mean_diffmax",
            "irrigation_modelled",
            "pipe_capacity",
            "runoff_to_water",
            "rsl_may_run",
        ],
        *,
        active: bool = True,
        config: Any | None = None,
        owner: Any | None = None,
    ) -> None:
        self._scheme = scheme
        self._fallback_active = bool(active)
        self._config_ref = _WeakConfigRef(config)
        self._owner_ref = _WeakConfigRef(owner)

    def __call__(self) -> bool:
        parent_cfg = self._config_ref.get()
        owner = self._owner_ref.get()
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            if self._scheme == "snow":
                raw = getattr(physics, "snow_use", None) if physics is not None else None
                code = resolve_snow_use_code(raw)
                return code is None or code != 0
            if self._scheme == "stebbs":
                code = resolve_stebbs_method_code(physics)
                return code is None or code != 0
            if self._scheme == "soil_obs":
                raw = getattr(physics, "soil_moisture", None) if physics is not None else None
                code = resolve_soil_moisture_code(raw)
                return code is None or code == 1
            if self._scheme == "ehc":
                sh_code = resolve_storage_heat_code(physics)
                return sh_code is None or sh_code == 5
            if self._scheme == "ehc_facet":
                sh_code = resolve_storage_heat_code(physics)
                ehc_on = sh_code is None or sh_code == 5
                return ehc_on and is_spartacus_active_for_net_radiation(
                    resolve_net_radiation_code(physics)
                )
            if self._scheme == "ehc_implicit":
                sh_code = resolve_storage_heat_code(physics)
                if sh_code is not None and sh_code != 5:
                    return False
                coupling = resolve_ehc_coupling_code(physics)
                return coupling is None or coupling != 0
            if self._scheme == "ohm":
                return is_ohm_inc_qf_read(resolve_storage_heat_code(physics))
            if self._scheme == "spartacus":
                return is_spartacus_active_for_net_radiation(
                    resolve_net_radiation_code(physics)
                )
            if self._scheme == "vertical_layers":
                return is_vertical_layers_active(
                    resolve_storage_heat_code(physics),
                    resolve_net_radiation_code(physics),
                )
            if self._scheme == "emissions":
                return is_anthropogenic_emissions_active(
                    resolve_emissions_code(physics)
                )
            if self._scheme == "roughness_in":
                return is_roughness_in_active(
                    resolve_roughness_mom_code(physics),
                    resolve_rsl_code(physics),
                )
            if self._scheme == "lambda_c":
                return is_lambda_c_active(resolve_storage_heat_code(physics))
            if self._scheme in SITE_AIR_TEMPERATURE_FIELDS:
                return self._scheme in resolve_site_air_temperature_fields(physics)
            if self._scheme == "irrigation_modelled":
                from ..validation.rules.hard_invariants import (
                    is_modelled_irrigation_active,
                )

                water_use = (
                    getattr(physics, "water_use", None) if physics is not None else None
                )
                return is_modelled_irrigation_active(water_use, owner)
            if self._scheme == "pipe_capacity":
                lc = getattr(owner, "land_cover", None) if owner is not None else None
                return site_non_water_active(lc)
            if self._scheme == "runoff_to_water":
                lc = getattr(owner, "land_cover", None) if owner is not None else None
                return site_runoff_to_water_active(lc)
            if self._scheme == "rsl_may_run":
                lc = getattr(owner, "land_cover", None) if owner is not None else None
                return site_rsl_may_run(resolve_rsl_code(physics), lc)
        if owner is not None:
            if self._scheme == "stebbs":
                enabled_bool = resolve_stebbs_enabled_bool(
                    getattr(owner, "enabled", None)
                )
                return enabled_bool is not False
            if self._scheme == "ohm":
                return is_ohm_inc_qf_read(resolve_storage_heat_code(owner))
            if self._scheme == "ehc":
                sh_code = resolve_storage_heat_code(owner)
                return sh_code is None or sh_code == 5
            if self._scheme == "ehc_implicit":
                sh_code = resolve_storage_heat_code(owner)
                if sh_code is not None and sh_code != 5:
                    return False
                coupling = resolve_ehc_coupling_code(owner)
                return coupling is None or coupling != 0
            if self._scheme == "pipe_capacity":
                return site_non_water_active(getattr(owner, "land_cover", None))
            if self._scheme == "runoff_to_water":
                return site_runoff_to_water_active(getattr(owner, "land_cover", None))
        return self._fallback_active

    def __getstate__(self) -> tuple[str, bool]:
        return (self._scheme, self._fallback_active)

    def __setstate__(self, state: tuple[str, bool]) -> None:
        self._scheme, self._fallback_active = state
        self._config_ref = _WeakConfigRef(None)
        self._owner_ref = _WeakConfigRef(None)

    def __deepcopy__(self, memo: dict[int, Any]) -> "_SchemeActiveGuard":
        cloned = _SchemeActiveGuard(
            self._scheme,
            active=self._fallback_active,
            config=None,
            owner=None,
        )
        cloned._config_ref = self._config_ref.__deepcopy__(memo)
        cloned._owner_ref = self._owner_ref.__deepcopy__(memo)
        return cloned
