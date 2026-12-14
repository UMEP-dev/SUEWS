"""Typed read-only view over normalised YAML configuration mappings.

Provides a single deeply immutable boundary through which validation rules
inspect raw mappings, :class:`ConfigDocument` instances, or validated
``SUEWSConfig`` models without repeating ad-hoc ``isinstance(..., dict)``,
``MappingProxyType``, or ``RefValue`` boilerplate. All unwrapping delegates to
``pipeline.document`` and ``core.yaml_helpers``, and every exposed container
is frozen via ``deep_freeze``.
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import dataclass
from enum import Enum, auto
import math
from numbers import Integral, Real
from types import MappingProxyType
from typing import TYPE_CHECKING, Any, Literal

from pydantic import BaseModel, TypeAdapter, ValidationError

from ...core.field_names import bridge_columns
from ...core.physics_families import (
    read_physics_key,
    read_renamed_key,
    resolve_scalar_name,
)
from ...core.type import Reference, is_bool_scalar_or_wrapped
from ..core.yaml_helpers import (
    _unwrap_enum_scalar,
    get_stebbs_block,
    get_stebbsmethod_value,
    get_value_safe,
    model_mapping,
    read_section,
)
from ..pipeline.document import (
    ConfigDocument,
    canonical_wrapper,
    deep_freeze,
    is_ref_only,
    read_scalar,
    site_gridid,
    unwrap_entry,
)
from ..pipeline.style_ledger import _forbid_reinit
from ..required_fields import BUILDING_PRESENT_SFR_TOL
from .hard_invariants import SPARTACUS_METHODS
from .land_cover_kernels import NON_WATER_SURFACE_NAMES

if TYPE_CHECKING:
    from .readonly_model import ReadOnlyModelProxy

_EMPTY_MAPPING: Mapping[str, Any] = MappingProxyType({})


def _freeze_mapping(value: Any) -> Mapping[str, Any]:
    """Return a deeply frozen ``MappingProxyType`` for *value*, or an empty mapping."""
    if not isinstance(value, Mapping) or not value:
        return _EMPTY_MAPPING
    return deep_freeze(value)


def model_block(parent, key):
    """Preserve empty default-constructed sections and explicit nulls."""
    return model_mapping(parent.get(key, {}))


def surface_properties(site: SiteView, name: str) -> Mapping[str, Any] | None:
    """Project omitted surfaces as default blocks, preserving malformed ancestors."""
    props = model_block(site.raw, "properties")
    land = model_block(props, "land_cover") if props is not None else None
    return model_block(land, name) if land is not None else None


def as_float(value: Any, *, allow_bool: bool = False) -> float | None:
    """Convert an unwrapped or RefValue-wrapped entry to a finite float, or None."""
    unwrapped = unwrap_entry(value)
    if unwrapped is None or (not allow_bool and isinstance(unwrapped, bool)):
        return None
    try:
        num = float(unwrapped)
    except (TypeError, ValueError, OverflowError):
        return None
    return num if math.isfinite(num) else None


_BOOL = TypeAdapter(bool)
_INT = TypeAdapter(int)
_WEEKDAY = TypeAdapter(float)


def weekday_number(raw: object) -> float | None:
    """Coerce a present weekday with the same grammar as WeeklyProfile."""
    try:
        return _WEEKDAY.validate_python(raw)
    except ValidationError:
        return None


def model_integer(value: Any, *, allow_bool: bool = False) -> int | None:
    """Read a lax integer field, excluding booleans unless the field admits them."""
    raw = unwrap_entry(value)
    if not allow_bool and isinstance(raw, bool):
        return None
    try:
        return _INT.validate_python(raw)
    except ValidationError:
        return None


def lax_integer(value: Any) -> int | None:
    """Read a plain lax ``int`` field (such as ``output.freq``) as Pydantic does.

    Unlike :func:`model_integer`, booleans are kept: a lax ``Optional[int]``
    field reads ``true`` as 1 and ``false`` as 0, so the catalogue must judge
    the same numbers the model check does.
    """
    try:
        return _INT.validate_python(unwrap_entry(value))
    except ValidationError:
        return None


def model_bool(value: Any, *, default: bool) -> bool:
    """Use the model's boolean grammar, leaving malformed inputs to the schema."""
    try:
        return _BOOL.validate_python(unwrap_entry(value))
    except ValidationError:
        return default


ReadState = Literal["missing", "null", "value", "placeholder", "malformed"]


@dataclass(frozen=True, slots=True)
class FieldRead:
    """Keep shape and provenance separate from the coerced scalar."""

    state: ReadState
    value: Any = None
    raw: Any = None

    def for_kernel(self) -> Any:
        """Preserve invalid input for kernels that diagnose malformed values."""
        return self.raw if self.state == "malformed" else self.value

    def or_none(self) -> Any:
        """Return only a usable scalar."""
        return self.value


class Kind(Enum):
    """Scalar coercions used by the Wave 1 model fields."""

    FLOAT = auto()
    FLOAT_NO_BOOL = auto()
    INT = auto()
    INT_NO_BOOL = auto()
    BOOL = auto()


_ABSENT = object()
_FLOAT = TypeAdapter(float)
_ADAPTERS = {
    Kind.FLOAT: _FLOAT,
    Kind.FLOAT_NO_BOOL: _FLOAT,
    Kind.INT: _INT,
    Kind.INT_NO_BOOL: _INT,
    Kind.BOOL: _BOOL,
}
WAVE1_FIELD_KINDS = {
    **dict.fromkeys(
        (
            "drain_coef_1",
            "drain_coef_2",
            "lai_max",
            "lai_min",
            "base_temperature",
            "gdd_full",
            "alb_min",
            "alb_max",
            "alb_id",
            "porosity_min_deciduous",
            "porosity_max_deciduous",
            "soil_depth",
            "soil_store_capacity",
            "soil_field_capacity",
            "layer_depth",
            "layer_top",
            "bulk_density",
            "soil_not_rocks",
            "faibldg",
            "timezone",
            "soilstore",
            "ratio_window_to_wall",
            "alb",
            "emis",
            "reflectivity_wall_external",
            "reflectivity_roof_external",
            "absorptivity_wall_external",
            "absorptivity_roof_external",
            "transmissivity_wall_external",
            "transmissivity_roof_external",
            "emissivity_wall_external",
            "emissivity_roof_external",
            "fraction_heat_capacity_wall_external",
            "fraction_heat_capacity_roof_external",
        ),
        Kind.FLOAT,
    ),
    **dict.fromkeys(
        ("sfr", "lambda_c", "dz", "k", "rho_cp", "setpoint_temperature", "to_*"),
        Kind.FLOAT_NO_BOOL,
    ),
    "drain_eq": Kind.INT,
    "tstep": Kind.INT,
    "freq": Kind.INT,
    "strict_initial_state_bounds": Kind.BOOL,
    "include_provisional": Kind.BOOL,
}


def valid_wrapper_metadata(raw: Mapping) -> bool:
    """Check wrapper keys and reference data independently of the payload."""
    if not raw.keys() <= {"value", "ref"}:
        return False
    if raw.get("ref") is not None:
        try:
            Reference.model_validate(canonical_wrapper(raw["ref"]), extra="forbid")
        except (ValidationError, TypeError, ValueError, OverflowError):
            return False
    return True


def validate_ref_tree(node: Any) -> bool:
    """Validate metadata before family folding or destructive tree traversal."""
    node = canonical_wrapper(node)
    if isinstance(node, Mapping):
        if not valid_wrapper_metadata({"ref": node.get("ref")}):
            return False
        if "value" in node:
            return node.keys() <= {"value", "ref"} and validate_ref_tree(unwrap_entry(node))
        return all(validate_ref_tree(v) for k, v in node.items() if k != "ref")
    if isinstance(node, (list, tuple)):
        return all(validate_ref_tree(v) for v in node)
    return node is None or isinstance(_unwrap_enum_scalar(node), (str, Real))


def classify_entry(entry: Any, *, present: bool = True) -> FieldRead:
    """Classify a scalar slot before any numeric or boolean coercion."""
    from ..applicability import thaw_for_source_view  # ruff: ignore[import-outside-top-level]

    if not present:
        return FieldRead("missing")
    raw = thaw_for_source_view(entry)
    value = raw
    if isinstance(raw, Mapping):
        if not valid_wrapper_metadata(raw):
            return FieldRead("malformed", raw=raw)
        if "value" not in raw:
            return FieldRead("placeholder", raw=raw)
        value = unwrap_entry(raw)
    if value is None:
        return FieldRead("null", raw=raw)
    if (
        isinstance(value, (Mapping, list, tuple, BaseModel))
        or type(value).__name__ == "ReadOnlyModelProxy"
    ):
        return FieldRead("malformed", raw=raw)
    return FieldRead("value", _unwrap_enum_scalar(value), raw)


def read_field(
    container: Mapping | None,
    key: str,
    kind: Kind | None = None,
    *,
    default: Any = _ABSENT,
    renames: bool = True,
) -> FieldRead:
    """Read one field using its model's coercion and explicit boolean policy."""
    if container is None:
        container = {}
    entry = (
        read_renamed_key(container, key, default=default)
        if renames
        else container.get(key, default)
    )
    result = classify_entry(entry, present=entry is not _ABSENT)
    if result.state != "value":
        return result
    if key in {
        "freq",
        "include_provisional",
        "strict_initial_state_bounds",
        "dz",
        "k",
        "rho_cp",
        "setpoint_temperature",
    } and isinstance(result.raw, Mapping):
        return FieldRead("malformed", raw=result.raw)
    kind = kind or WAVE1_FIELD_KINDS[key]
    if kind in {Kind.FLOAT_NO_BOOL, Kind.INT_NO_BOOL} and is_bool_scalar_or_wrapped(
        result.value
    ):
        return FieldRead("malformed", raw=result.raw)
    try:
        value = _ADAPTERS[kind].validate_python(result.value)
    except (ValidationError, TypeError, ValueError, OverflowError):
        return FieldRead("malformed", raw=result.raw)
    if isinstance(value, float) and not math.isfinite(value):
        return FieldRead("malformed", raw=result.raw)
    return FieldRead("value", value, result.raw)


def read_list(container: Mapping, key: str, kind: Kind | None = None) -> FieldRead:
    """Read one wrapped thermal array whose elements must be plain scalars."""
    from ..applicability import thaw_for_source_view  # ruff: ignore[import-outside-top-level]

    if key not in container:
        return FieldRead("missing")
    raw = thaw_for_source_view(container[key])
    values = unwrap_entry(raw, raw)
    if not isinstance(values, list):
        result = classify_entry(raw)
        return FieldRead("malformed", raw=raw) if result.state == "value" else result
    if isinstance(raw, Mapping) and not valid_wrapper_metadata(raw):
        return FieldRead("malformed", raw=raw)
    numbers = []
    for item in values:
        entry = read_field({key: item}, key, kind)
        if isinstance(item, Mapping) or entry.state != "value":
            return FieldRead("malformed", raw=raw)
        numbers.append(entry.value)
    return FieldRead("value", numbers, raw)


# ``sfr`` default of every land-cover surface model (``core/surface.py``).
MODEL_DEFAULT_SFR = 1.0 / 7.0


def model_number(value: Any, *, allow_bool: bool = False) -> Any:
    """Coerce finite numbers and preserve invalid inputs for kernel diagnostics."""
    number = as_float(value, allow_bool=allow_bool)
    return value if number is None else number


def surface_fraction(props: Mapping[str, Any]) -> float | None:
    """Apply the model's equal-area default only to an omitted fraction."""
    return read_field(props, "sfr", default=MODEL_DEFAULT_SFR).or_none()


def model_land_cover_fractions(
    land_cover: Any,
) -> tuple[tuple[str, FieldRead, Mapping[str, Any]], ...] | None:
    """Keep omitted, null and unsafe fractions distinct for checks and corrections."""
    # Patch paths traverse literal containers. Only scalar leaves may be wrapped.
    if model_mapping(land_cover) is None:
        return None
    out = []
    for name in (*NON_WATER_SURFACE_NAMES, "water"):
        props = land_cover.get(name, _EMPTY_MAPPING)
        if model_mapping(props) is None:
            fraction = FieldRead("null" if props is None else "malformed", raw=props)
            props = _EMPTY_MAPPING
        elif "sfr" not in props:
            fraction = FieldRead("value", MODEL_DEFAULT_SFR)
        else:
            fraction = read_field(props, "sfr")
        out.append((name, fraction, props))
    return tuple(out)


def is_absent_doy_mapping(value: Any) -> bool:
    """Return True for empty or ref-only mappings representing a disabled DOY."""
    return isinstance(value, Mapping) and (not value or is_ref_only(value))


def _coerce_numeric_method_code(value: Any) -> int | None:
    if isinstance(value, Integral):
        return int(value)
    if isinstance(value, Real):
        try:
            fval = float(value)
        except (TypeError, ValueError, OverflowError):
            return None
        return int(fval) if math.isfinite(fval) and fval.is_integer() else None
    return None


def _coerce_string_method_code(stripped: str, field_name: str | None) -> int | None:
    if not stripped:
        return None
    if field_name is not None:
        try:
            resolved = resolve_scalar_name(field_name, stripped)
            if isinstance(resolved, Integral) and not isinstance(resolved, bool):
                return int(resolved)
        except (TypeError, ValueError):
            pass
    if field_name == "stebbs" and stripped in {"0", "1", "2"}:
        return int(stripped)
    return None


def method_code(value: Any, field_name: str | None = None) -> int | None:
    """Return an integer method code from raw, RefValue, enum, or readable input."""
    if not validate_ref_tree(value):
        return None
    value = classify_entry(value).or_none()
    if value is None:
        return None
    if isinstance(value, bool):
        return int(value)
    if isinstance(value, str):
        return _coerce_string_method_code(value.strip(), field_name)
    return _coerce_numeric_method_code(value)


def read_selector(physics: Mapping, key: str, default: int | None = None) -> int | None:
    """Apply a default only for omission, validating the authored tree before folding."""
    from ..applicability import thaw_for_source_view  # ruff: ignore[import-outside-top-level]
    from ..source_values import REFUSED, read_source  # ruff: ignore[import-outside-top-level]

    raw = read_renamed_key(physics, key, default=_ABSENT)
    if raw is not _ABSENT and not selector_tree_valid(raw):
        return None
    try:
        value = read_physics_key(physics, key, _ABSENT)
        if value is _ABSENT:
            return default if raw is _ABSENT else None
        code = method_code(value, key)
        if code is None:
            return None
        held = read_source(f"model.physics.{key}", thaw_for_source_view(value))
        return None if held is REFUSED else code
    except (TypeError, ValueError, OverflowError):
        return None


def selector_tree_valid(raw: Any) -> bool:
    """Exclude empty selectors and ref-only placeholders before applying defaults."""
    raw = canonical_wrapper(raw)
    if isinstance(raw, Mapping) and "value" in raw:
        return validate_ref_tree(raw) and classify_entry(raw).state != "malformed"
    return validate_ref_tree(raw) and not (
        isinstance(raw, Mapping) and (not raw or is_ref_only(raw))
    )


@_forbid_reinit
@dataclass(frozen=True, slots=True, weakref_slot=True)
class ControlView:
    """Deeply immutable typed view over ``model.control``."""

    raw: Mapping[str, Any] = _EMPTY_MAPPING
    rejected: bool = False

    def __post_init__(self) -> None:
        """Deep-freeze the backing control mapping."""
        object.__setattr__(self, "raw", _freeze_mapping(self.raw))

    @property
    def start_time(self) -> Any:
        """Unwrapped ``model.control.start_time``, or None."""
        return get_value_safe(self.raw, "start_time")

    @property
    def end_time(self) -> Any:
        """Unwrapped ``model.control.end_time``, or None."""
        return get_value_safe(self.raw, "end_time")

    @property
    def tstep(self) -> float | None:
        """Unwrapped ``model.control.tstep`` as float, or None."""
        return as_float(get_value_safe(self.raw, "tstep"))

    @property
    def forcing_file(self) -> Any:
        """Unwrapped ``model.control.forcing.file`` (or legacy ``forcing_file``)."""
        from ...core.field_names import fold_targets  # ruff: ignore[import-outside-top-level]

        old, (container, leaf) = next(iter(fold_targets("ModelControl").items()))
        forcing = unwrap_entry(self.raw.get(container))
        if isinstance(forcing, Mapping) and leaf in forcing:
            return unwrap_entry(forcing.get(leaf))
        if old in self.raw:
            return unwrap_entry(self.raw.get(old))
        return None


@_forbid_reinit
@dataclass(frozen=True, slots=True, weakref_slot=True)
class PhysicsView:
    """Deeply immutable typed view over ``model.physics``."""

    raw: Mapping[str, Any] = _EMPTY_MAPPING
    rejected: bool = False

    def __post_init__(self) -> None:
        """Deep-freeze the backing physics mapping."""
        object.__setattr__(self, "raw", _freeze_mapping(self.raw))

    @property
    def is_empty(self) -> bool:
        """Whether the physics mapping is empty."""
        return not self.rejected and not self.raw

    @property
    def stebbs_block(self) -> Mapping[str, Any]:
        """Deeply frozen folded ``model.physics.stebbs`` mapping."""
        block = get_stebbs_block(self.raw)
        return _freeze_mapping(block)

    @property
    def stebbs_method(self) -> Any:
        """Composed STEBBS method value (0, 1, 2, or None)."""
        return get_stebbsmethod_value(self.raw)

    @property
    def stebbs_method_int(self) -> int | None:
        """Composed STEBBS method coerced to ``int``, or None."""
        raw_val = self.stebbs_method
        try:
            return int(raw_val)
        except (TypeError, ValueError):
            return None

    @property
    def is_spartacus_enabled(self) -> bool:
        """Whether ``net_radiation`` selects any SPARTACUS scheme."""
        try:
            net_radiation = self.read("net_radiation", 0)
        except (TypeError, ValueError):
            net_radiation = next(
                (
                    self.raw[key]
                    for key in (
                        "net_radiation",
                        bridge_columns("ModelPhysics")["net_radiation"],
                    )
                    if key in self.raw
                ),
                0,
            )
        if isinstance(net_radiation, Mapping):
            unwrapped = unwrap_entry(net_radiation)
            if unwrapped is not net_radiation:
                net_radiation = unwrapped
            elif (
                "spartacus" in net_radiation
                or net_radiation.get("scheme") == "spartacus"
            ):
                return True
        code = method_code(net_radiation, "net_radiation")
        if code is not None:
            return code in SPARTACUS_METHODS
        return False

    def read(self, key: str, default: Any = None) -> Any:
        """Read a flat or nested-family physics option."""
        if self.rejected:
            return None
        entry = read_renamed_key(self.raw, key, default=default)
        if (
            isinstance(entry, Mapping)
            and "value" in entry
            and classify_entry(entry).state != "value"
        ):
            return None
        if entry is not default and not selector_tree_valid(entry):
            return None
        value = read_physics_key(self.raw, key, default)
        if value is default or isinstance(value, Mapping):
            return value
        return classify_entry(value).or_none()

    def code(self, key: str, default: Any = None) -> int | None:
        """Read a physics option resolved to its integer method code."""
        return None if self.rejected else read_selector(self.raw, key, default)

    def stebbs_value(self, key: str, default: Any = None) -> int | None:
        """Resolve a classified STEBBS selector to its integer method code."""
        if self.rejected:
            return None
        value = classify_entry(self.stebbs_block.get(key, default)).or_none()
        return method_code(value, key)


@_forbid_reinit
@dataclass(frozen=True, slots=True, weakref_slot=True)
class SurfaceView:
    """Deeply immutable typed view over one land-cover surface mapping."""

    name: str
    raw: Mapping[str, Any] = _EMPTY_MAPPING

    def __post_init__(self) -> None:
        """Deep-freeze the backing surface mapping."""
        object.__setattr__(self, "raw", _freeze_mapping(self.raw))

    @property
    def sfr(self) -> float | None:
        """Surface fraction as a finite float, or None."""
        return surface_fraction(self.raw)

    @property
    def raw_sfr(self) -> Any:
        """Unwrapped raw ``sfr`` entry before float coercion."""
        return read_scalar(self.raw, "sfr")

    def scalar(self, key: str, default: Any = None) -> Any:
        """Read a rename-aware unwrapped scalar from this surface."""
        return get_value_safe(self.raw, key, default)


@_forbid_reinit
@dataclass(frozen=True, slots=True, weakref_slot=True)
class LandCoverView:
    """Deeply immutable typed view over ``site.properties.land_cover``."""

    raw: Mapping[str, Any] = _EMPTY_MAPPING

    def __post_init__(self) -> None:
        """Deep-freeze the backing land-cover mapping."""
        object.__setattr__(self, "raw", _freeze_mapping(self.raw))

    @property
    def surfaces(self) -> Mapping[str, SurfaceView]:
        """Read-only mapping of surface name to :class:`SurfaceView`."""
        views: dict[str, SurfaceView] = {}
        for name, raw_surface in self.raw.items():
            surface_props = model_mapping(raw_surface)
            if isinstance(surface_props, Mapping):
                views[str(name)] = SurfaceView(name=str(name), raw=surface_props)
        return MappingProxyType(views)

    def surface(self, name: str) -> SurfaceView | None:
        """Return the :class:`SurfaceView` for *name*, or None."""
        raw_surface = model_mapping(self.raw.get(name))
        if not isinstance(raw_surface, Mapping):
            return None
        return SurfaceView(name=name, raw=raw_surface)

    def sfr(self, name: str) -> float | None:
        """Return the numeric surface fraction for *name*, or None."""
        surf = self.surface(name)
        return surf.sfr if surf is not None else None

    def fraction_map(self) -> Mapping[str, Any]:
        """Return a read-only mapping of non-null ``{surface: raw_sfr}`` pairs."""
        out: dict[str, Any] = {}
        for name, raw_surface in self.raw.items():
            surface_props = model_mapping(raw_surface)
            if isinstance(surface_props, Mapping):
                sfr_val = read_scalar(surface_props, "sfr")
                if sfr_val is not None:
                    out[str(name)] = sfr_val
        return MappingProxyType(out)

    def active_surfaces(self, tol: float = 0.0) -> tuple[str, ...]:
        """Return names of surfaces with numeric ``sfr > tol``."""
        active: list[str] = []
        for name, surf in self.surfaces.items():
            if surf.sfr is not None and surf.sfr > tol:
                active.append(name)
        return tuple(active)


@_forbid_reinit
@dataclass(frozen=True, slots=True, weakref_slot=True)
class VerticalLayersView:
    """Deeply immutable typed view over ``site.properties.vertical_layers``."""

    raw: Mapping[str, Any] = _EMPTY_MAPPING

    def __post_init__(self) -> None:
        """Deep-freeze the backing vertical-layers mapping."""
        object.__setattr__(self, "raw", _freeze_mapping(self.raw))

    @property
    def nlayer(self) -> int | None:
        """Finite integral ``nlayer``, or None for missing/non-integral/infinite values."""
        val = read_scalar(self.raw, "nlayer")
        if val is None or isinstance(val, bool):
            return None
        if isinstance(val, Integral):
            return int(val)
        if isinstance(val, Real):
            try:
                fval = float(val)
            except (TypeError, ValueError, OverflowError):
                return None
            return int(fval) if math.isfinite(fval) and fval.is_integer() else None
        if isinstance(val, str):
            text = val.strip()
            if not text:
                return None
            try:
                return int(text)
            except ValueError:
                try:
                    fval = float(text)
                except (ValueError, OverflowError):
                    return None
                return int(fval) if math.isfinite(fval) and fval.is_integer() else None
        return None

    def float_array(self, key: str) -> tuple[float | None, ...]:
        """Return a frozen tuple of finite floats (or None) for array *key*."""
        arr = unwrap_entry(self.raw.get(key))
        if not isinstance(arr, (list, tuple)):
            return ()
        return tuple(as_float(item) for item in arr)

    @property
    def heights(self) -> tuple[float | None, ...]:
        """Frozen tuple of ``vertical_layers.height`` floats."""
        return self.float_array("height")

    @property
    def building_frac(self) -> tuple[float | None, ...]:
        """Frozen tuple of ``vertical_layers.building_frac`` floats."""
        return self.float_array("building_frac")

    @property
    def veg_frac(self) -> tuple[float | None, ...]:
        """Frozen tuple of ``vertical_layers.veg_frac`` floats."""
        return self.float_array("veg_frac")

    @property
    def last_nonzero_height(self) -> float | None:
        """Last non-zero float in ``vertical_layers.height``."""
        last_nz: float | None = None
        for val in self.heights:
            if val is not None and abs(val) > 0.0:
                last_nz = val
        return last_nz


@_forbid_reinit
@dataclass(frozen=True, slots=True, weakref_slot=True)
class SiteView:
    """Deeply immutable typed view over one entry in ``sites``."""

    index: int
    raw: Mapping[str, Any]
    name: str

    def __post_init__(self) -> None:
        """Deep-freeze the backing site mapping."""
        object.__setattr__(self, "raw", _freeze_mapping(self.raw))

    @property
    def gridid(self) -> Any:
        """Unwrapped site GRIDID (handles bare scalars and RefValue mappings)."""
        return site_gridid(self.raw)

    @property
    def model_name(self) -> str:
        """Use the loader's site name for diagnostics before construction."""
        from ...core.site import Site  # ruff: ignore[import-outside-top-level]

        return str(read_scalar(self.raw, "name", Site.model_fields["name"].default))

    @property
    def model_gridiv(self) -> int | None:
        """Resolve omitted and quoted grid IDs as the model does."""
        from ...core.site import Site  # ruff: ignore[import-outside-top-level]

        return model_integer(
            read_scalar(self.raw, "gridiv", Site.model_fields["gridiv"].default)
        )

    @property
    def raw_gridiv(self) -> Any:
        """Raw ``gridiv`` field as stored on the site mapping."""
        return self.raw.get("gridiv")

    @property
    def properties(self) -> Mapping[str, Any]:
        """Deeply frozen site ``properties`` mapping (empty mapping when absent)."""
        return read_section(self.raw, "properties").mapping or _EMPTY_MAPPING

    @property
    def initial_states(self) -> Mapping[str, Any]:
        """Deeply frozen site ``initial_states`` mapping (empty mapping when absent)."""
        return read_section(self.raw, "initial_states").mapping or _EMPTY_MAPPING

    @property
    def land_cover(self) -> Mapping[str, Any]:
        """Deeply frozen site ``properties.land_cover`` mapping."""
        return (
            read_section(self.raw, "properties", "land_cover").mapping or _EMPTY_MAPPING
        )

    @property
    def land_cover_view(self) -> LandCoverView:
        """Typed read-only :class:`LandCoverView` for this site."""
        return LandCoverView(self.land_cover)

    @property
    def building_archetype(self) -> Mapping[str, Any]:
        """Deeply frozen site ``properties.building_archetype`` mapping."""
        return (
            read_section(self.raw, "properties", "building_archetype").mapping
            or _EMPTY_MAPPING
        )

    @property
    def stebbs(self) -> Mapping[str, Any]:
        """Deeply frozen site ``properties.stebbs`` mapping."""
        return read_section(self.raw, "properties", "stebbs").mapping or _EMPTY_MAPPING

    @property
    def vertical_layers(self) -> Mapping[str, Any]:
        """Deeply frozen site ``properties.vertical_layers`` mapping."""
        return (
            read_section(self.raw, "properties", "vertical_layers").mapping
            or _EMPTY_MAPPING
        )

    @property
    def vertical_layers_view(self) -> VerticalLayersView:
        """Typed read-only :class:`VerticalLayersView` for this site."""
        return VerticalLayersView(self.vertical_layers)

    @property
    def irrigation(self) -> Mapping[str, Any]:
        """Deeply frozen site ``properties.irrigation`` mapping."""
        return (
            read_section(self.raw, "properties", "irrigation").mapping or _EMPTY_MAPPING
        )

    @property
    def anthropogenic_emissions(self) -> Mapping[str, Any]:
        """Deeply frozen site ``properties.anthropogenic_emissions`` mapping."""
        return (
            read_section(self.raw, "properties", "anthropogenic_emissions").mapping
            or _EMPTY_MAPPING
        )

    @property
    def lat(self) -> float | None:
        """Site latitude as a finite float, or None."""
        return as_float(self.scalar(self.properties, "lat"))

    @property
    def lng(self) -> float | None:
        """Site longitude as a finite float, or None."""
        return as_float(self.scalar(self.properties, "lng"))

    @property
    def alt(self) -> float | None:
        """Site altitude as a finite float, or None."""
        return as_float(self.scalar(self.properties, "alt"))

    @property
    def timezone(self) -> float | None:
        """Site timezone offset as a finite float, or None."""
        return as_float(self.scalar(self.properties, "timezone"))

    @property
    def z(self) -> float | None:
        """Site forcing measurement height ``z`` as a finite float, or None."""
        return as_float(self.scalar(self.properties, "z"))

    @staticmethod
    def scalar(section: Mapping[str, Any], key: str, default: Any = None) -> Any:
        """Read a rename-aware unwrapped scalar from *section*."""
        return get_value_safe(section, key, default)

    @staticmethod
    def exact_scalar(section: Mapping[str, Any], key: str, default: Any = None) -> Any:
        """Read an exact-key unwrapped scalar from *section*."""
        return read_scalar(section, key, default)

    def model_surface(self, surface_name: str) -> Mapping[str, Any] | None:
        """Return a land-cover surface as the model constructs it.

        An omitted surface (or an omitted or empty ``land_cover``) and an empty
        ``{}`` surface are both built by ``LandCover`` from the surface's field
        defaults, including ``sfr = 1/7``, so both read as ``{}``; explicit
        ``null`` stays ``None``. Read fields with :meth:`surface_field`.
        """
        return read_section(
            self.raw, "properties", "land_cover", surface_name
        ).or_default()

    @staticmethod
    def surface_field(surface_name: str, props: Mapping[str, Any], key: str) -> Any:
        """Read *key* from a surface mapping, falling back to the schema default."""
        from ...core.site import LandCover  # ruff: ignore[import-outside-top-level]

        schema = LandCover.model_fields[surface_name].default_factory
        field = schema.model_fields.get(key)
        default = None if field is None or field.default_factory else field.default
        return get_value_safe(props, key, default)

    def surface_sfr(self, surface_name: str) -> float | None:
        """Return the building/surface fraction for *surface_name* as float."""
        surface = self.model_surface(surface_name)
        return surface_fraction(surface) if surface is not None else None

    def surface_fractions(self) -> list[tuple[str, Any]]:
        """Return ``(surface_type, sfr_value)`` for every non-null land-cover surface."""
        out: list[tuple[str, Any]] = []
        for surface_type, raw_surface in self.land_cover.items():
            surface_props = model_mapping(raw_surface)
            if isinstance(surface_props, Mapping):
                sfr_value = read_scalar(surface_props, "sfr")
                if sfr_value is not None:
                    out.append((surface_type, sfr_value))
        return out

    def has_buildings(self, tol: float = BUILDING_PRESENT_SFR_TOL) -> bool | None:
        """Return True if ``land_cover.bldgs.sfr > tol``."""
        sfr = self.surface_sfr("bldgs")
        return None if sfr is None else sfr > tol

    def first_vertical_value(self, key: str) -> float | None:
        """Return the first element of a vertical-layers array as float."""
        arr = unwrap_entry(self.vertical_layers.get(key))
        if not isinstance(arr, (list, tuple)) or not arr:
            return None
        return as_float(arr[0])

    def last_nonzero_height(self) -> float | None:
        """Return the last non-zero float in ``vertical_layers.height``."""
        return self.vertical_layers_view.last_nonzero_height

    def facet_layer_values(self, layers_key: str, field: str) -> list[Any]:
        """Collect non-None values of *field* from ``vertical_layers.<layers_key>``."""
        layers = self.vertical_layers.get(layers_key, ())
        if model_mapping(layers) is not None:
            layers = (layers,)
        if not isinstance(layers, (list, tuple)):
            return []
        found: list[Any] = []
        for raw_layer in layers:
            layer = model_mapping(raw_layer)
            if isinstance(layer, Mapping):
                val = get_value_safe(layer, field)
                if val is not None:
                    found.append(val)
        return found

    def facet_layer_raw_values(
        self,
        layers_key: str,
        field: str,
        default: Any = None,
        *,
        omitted_layers: int = 0,
    ) -> list[Any] | None:
        """Collect per-layer values of *field* preserving ``None`` entries and indices.

        An omitted ``vertical_layers.<layers_key>`` (or an omitted or ``{}``
        ``vertical_layers`` block) yields *omitted_layers* copies of *default*
        (the model's default layer list); explicit ``null`` for either the
        block or the list gives ``None`` and ``[]`` gives ``[]``. A ``{}``
        layer reads *default*, as the model builds it from the field defaults.
        """
        section = read_section(self.raw, "properties", "vertical_layers")
        if section.rejected_at == ("properties",):
            return None  # An unreadable ancestor cannot establish layer absence.
        vertical_layers = section.or_default()
        if vertical_layers is None:
            return None
        if layers_key not in vertical_layers:
            return [default] * omitted_layers if omitted_layers else None
        layers = vertical_layers.get(layers_key)
        if layers is None:
            return None
        if model_mapping(layers) is not None:
            layers = (layers,)
        if not isinstance(layers, (list, tuple)):
            return None
        out: list[Any] = []
        for raw_layer in layers:
            # ``{}`` builds a layer from its field defaults; ``null`` does not.
            layer = model_mapping(raw_layer)
            if isinstance(layer, Mapping):
                out.append(
                    read_field(layer, field, Kind.FLOAT, default=default).for_kernel()
                )
            else:
                out.append(None)
        return out


_UNSET_CONTROL: Any = object()


@_forbid_reinit
@dataclass(frozen=True, slots=True, weakref_slot=True)
class TypedConfigView:
    """Deeply immutable typed view over a full SUEWS YAML configuration."""

    raw: Mapping[str, Any]
    physics: PhysicsView
    sites: tuple[SiteView, ...]
    site_structure_errors: tuple[tuple[int | None, str, str], ...] = ()
    control: ControlView = _UNSET_CONTROL

    def __post_init__(self) -> None:
        """Deep-freeze the backing root mapping and derive ``control`` if omitted."""
        physics = read_section(self.raw, "model", "physics")
        control = read_section(self.raw, "model", "control")
        object.__setattr__(self, "raw", _freeze_mapping(self.raw))
        if physics.state != "missing":
            object.__setattr__(
                self,
                "physics",
                PhysicsView(
                    physics.mapping if physics.mapping is not None else _EMPTY_MAPPING,
                    physics.rejected,
                ),
            )
        if control.rejected or self.control is _UNSET_CONTROL:
            object.__setattr__(
                self,
                "control",
                ControlView(
                    control.mapping if control.mapping is not None else _EMPTY_MAPPING,
                    control.rejected,
                ),
            )

    @classmethod
    def from_mapping(cls, yaml_data: Any) -> TypedConfigView:
        """Construct a deeply immutable ``TypedConfigView`` from any mapping."""
        root = read_section(yaml_data).mapping
        site_views: list[SiteView] = []
        structure_errors: list[tuple[int | None, str, str]] = []
        if root is not None and "sites" in root:
            sites_raw = root["sites"]
            if model_mapping(sites_raw) is not None:
                for idx, (site_key, site_data) in enumerate(sites_raw.items()):
                    if model_mapping(site_data) is not None:
                        site_views.append(
                            SiteView(index=idx, raw=site_data, name=str(site_key))
                        )
                    else:
                        structure_errors.append((
                            idx,
                            f"sites.{site_key}",
                            f"sites.{site_key} must be a mapping, got {type(site_data).__name__}.",
                        ))
            elif isinstance(sites_raw, (list, tuple)):
                for idx, site_data in enumerate(sites_raw):
                    if model_mapping(site_data) is not None:
                        raw_name = site_data.get("name")
                        name = str(raw_name) if raw_name is not None else "Unknown"
                        site_views.append(SiteView(index=idx, raw=site_data, name=name))
                    else:
                        structure_errors.append((
                            idx,
                            f"sites[{idx}]",
                            f"sites[{idx}] must be a mapping, got {type(site_data).__name__}.",
                        ))
            else:
                structure_errors.append((
                    None,
                    "sites",
                    f"sites must be a list or mapping of site definitions, got {type(sites_raw).__name__}.",
                ))

        return cls(
            raw=yaml_data,
            physics=PhysicsView(),
            sites=tuple(site_views),
            site_structure_errors=tuple(structure_errors),
        )

    @classmethod
    def from_document(cls, document: ConfigDocument) -> TypedConfigView:
        """Construct a deeply immutable ``TypedConfigView`` from a :class:`ConfigDocument`."""
        return cls.from_mapping(document.data)

    @classmethod
    def from_config(cls, config: BaseModel | ReadOnlyModelProxy) -> TypedConfigView:
        """Construct a deeply immutable ``TypedConfigView`` from a ``SUEWSConfig`` or proxy."""
        from .readonly_model import freeze_model  # noqa: PLC0415

        frozen_proxy = freeze_model(config)
        dumped = frozen_proxy.model_dump(mode="json", round_trip=True)
        return cls.from_mapping(dumped)

    @property
    def start_time(self) -> Any:
        """Unwrapped ``model.control.start_time``, or None."""
        return self.control.start_time

    @property
    def end_time(self) -> Any:
        """Unwrapped ``model.control.end_time``, or None."""
        return self.control.end_time

    def any_buildings_present(
        self, tol: float = BUILDING_PRESENT_SFR_TOL
    ) -> bool | None:
        """Return True if any site has ``land_cover.bldgs.sfr > tol``."""
        states = [site.has_buildings(tol=tol) for site in self.sites]
        return True if any(states) else (None if None in states else False)


def stebbs_switch(view: TypedConfigView, key: str) -> int | None:
    """Read an optional nested switch with its omitted model default."""
    return view.physics.stebbs_value(key, 0)
