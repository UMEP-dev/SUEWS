from .field_names import bridge_columns
from collections.abc import Iterable, Iterator, Mapping
from contextlib import contextmanager
from contextvars import ContextVar
from dataclasses import dataclass
import math
from typing import Any, ClassVar, Optional, Union
import warnings

import numpy as np
import pandas as pd
from pydantic import (
    ConfigDict,
    Field,
    PrivateAttr,
    SerializationInfo,
    ValidationInfo,
    field_serializer,
    field_validator,
    model_serializer,
    model_validator,
)
from pydantic_core import PydanticUndefined

from .expectation import Expect
from .read_when import (
    EMISSIONS,
    EMISSIONS_CO2,
    EMISSIONS_DETAILED,
    IRRIGATION_WEEKDAYS,
    OUTPUT_TIMESTAMP,
    STORAGE_HEAT,
    WATER_USE,
    always,
    emissions_heat,
    is_in,
    not_in,
    read_when,
)
from . import links_outputs as o
from .links_forcing import DAYLIGHT_SAVING_PROFILES
from .provides_to import demanded_for, goes_into, only
from .profile import (
    CANONICAL_HOURLY_PROFILE_PATHS,
    CANONICAL_HOUR_KEYS,
    DAY_NIGHT_PROFILE_MAX,
    DAY_NIGHT_PROFILE_MIN,
    DayNightHourlyProfile,
    DayProfile,
    HourlyProfile,
    WeeklyProfile,
    default_day_night_hourly_profile,
    expected_profile,
    extreme_of_profile,
    normalise_hourly_profile_mapping,
    validate_day_night_hourly_profile,
)
from .type import (
    DataModelBase,
    FlexibleRefValue,
    Reference,
    RefValue,
    _EMISSIONS_ACTIVE_CONTEXT,
    _SchemeActiveGuard,
    _WeakConfigRef,
    df_from_cols,
    is_finite_real_number,
    merge_df_state_cols,
    normalise_inactive_float_value,
    is_anthropogenic_emissions_active,
    reject_null_value,
    resolve_emissions_code,
    resolve_storage_heat_code,
    serialise_relaxed_ref_float,
)
from .unit_metadata import (
    ConditionalUnitCase,
    ConditionalUnitSpec,
    conditional_unit_extra,
)
from .value_use import ValueUse


def _is_emissions_inactive_in_df_state(df: pd.DataFrame, grid_id: int) -> bool:
    """Return True when ``df`` sets an ``emissionsmethod`` that skips the anthropogenic calculation.

    Observed QF (``0``) and STEBBS anthropogenic heat (``7``) never read the
    ``anthropogenic_emissions`` heat or CO2 inputs.
    """
    if (bridge_columns("ModelPhysics")["emissions"], "0") not in df.columns:
        return False
    em_val = df.loc[grid_id, (bridge_columns("ModelPhysics")["emissions"], "0")]
    if isinstance(em_val, pd.Series):
        em_val = em_val.iloc[0]
    return (
        isinstance(em_val, (int, float, np.number))
        and not isinstance(em_val, bool)
        and bool(np.isfinite(em_val))
        and float(em_val).is_integer()
        and not is_anthropogenic_emissions_active(int(em_val))
    )


def _coerce_hourly_profile_input(v: object) -> object:
    """Allow passing a plain HourlyProfile instance into a DayNightHourlyProfile field."""
    if isinstance(v, HourlyProfile) and not isinstance(v, DayNightHourlyProfile):
        return {
            "working_day": v.working_day,
            "holiday": v.holiday,
            "ref": v.ref,
        }
    return v


def coerce_integer_doy_scalar(raw: Any, field_name: str) -> int:
    """Validate and coerce a scalar day-of-year value to ``int`` (without range clamping).

    Accepts Python/NumPy integers, exact whole-number finite floats (such as
    ``86.0`` from legacy YAML or ``df_state`` float columns), and canonical
    base-10 integer strings (such as ``"86"``). Rejects booleans, fractional
    floats (such as ``20.5``), non-finite floats (``NaN``/``Inf``), malformed
    strings, and non-numeric objects with an actionable message pointing the
    caller to integer days of year (1..366).
    """
    if isinstance(raw, np.generic):
        raw = raw.item()
    if isinstance(raw, bool):
        raise ValueError(
            f"{field_name} must be an integer day of year (1..366), got boolean "
            f"{raw!r}; specify a whole integer day of year between 1 and 366."
        )
    if isinstance(raw, int):
        return raw
    if isinstance(raw, float):
        if not math.isfinite(raw):
            raise ValueError(
                f"{field_name} must be a finite integer day of year (1..366), "
                f"got {raw!r}; specify a whole integer day of year between 1 and 366."
            )
        if not raw.is_integer():
            raise ValueError(
                f"{field_name} must be an integer day of year (1..366), got "
                f"fractional value {raw!r}; replace decimal day-of-year values "
                "with an integer day of year between 1 and 366."
            )
        return int(raw)
    if isinstance(raw, str):
        stripped = raw.strip()
        if stripped and (
            stripped.isdigit()
            or (stripped.startswith("-") and len(stripped) > 1 and stripped[1:].isdigit())
        ):
            return int(stripped)
        raise ValueError(
            f"{field_name} must be an integer day of year (1..366), got string "
            f"{raw!r}; specify a whole integer day of year between 1 and 366."
        )
    raise ValueError(
        f"{field_name} must be an integer day of year (1..366), got "
        f"{type(raw).__name__}; specify a whole integer day of year between 1 and 366."
    )


def _is_disabled_doy_mapping(value: Any) -> bool:
    """Return True for empty (``{}``) or ref-only (``{"ref": ...}``) DOY mappings."""
    return (
        isinstance(value, Mapping)
        and "value" not in value
        and all(k == "ref" for k in value)
    )


def _validate_integer_doy_input(value: Any, field_name: str) -> Any:
    """Pre-validator for ``Optional[FlexibleRefValue(int)]`` day-of-year fields."""
    if value is None:
        return None
    if isinstance(value, RefValue):
        if value.value is None:
            return RefValue[int](value=None, ref=value.ref)
        coerced = coerce_integer_doy_scalar(value.value, field_name)
        return RefValue[int](value=coerced, ref=value.ref)
    if isinstance(value, Mapping):
        if "value" in value:
            inner = value["value"]
            if inner is None:
                return dict(value)
            coerced = coerce_integer_doy_scalar(inner, field_name)
            return {**value, "value": coerced}
        if _is_disabled_doy_mapping(value):
            if not value:
                return None
            return {"value": None, "ref": value["ref"]}
        return dict(value)
    return coerce_integer_doy_scalar(value, field_name)


@dataclass(frozen=True)
class _IntegerDOYValueValidator:
    """Picklable bound validator enforced on ``RefValue.value`` assignment."""

    field_name: str

    def __call__(self, raw: Any) -> int:
        val = coerce_integer_doy_scalar(raw, self.field_name)
        if not (1 <= val <= 366):
            raise ValueError(
                f"{self.field_name} must be an integer day of year between 1 "
                "and 366 (greater than or equal to 1 and less than or equal to "
                f"366), got {val}."
            )
        return val


def _bind_doy_ref_validator(value: Any, field_name: str) -> Any:
    """Attach strict integer-DOY assignment validation to a ``RefValue`` wrapper."""
    if isinstance(value, RefValue):
        value._bind_value_validator(_IntegerDOYValueValidator(field_name))
    return value


def _validate_and_bind_doy_assignment(value: Any, field_name: str) -> Any:
    """Validate and bind live attribute assignment on an integer-DOY field."""
    if value is None:
        return None
    validator = _IntegerDOYValueValidator(field_name)
    if isinstance(value, RefValue):
        inner = None if value.value is None else validator(value.value)
        bound = RefValue[int](value=inner, ref=value.ref)
        bound._bind_value_validator(validator)
        return bound
    if isinstance(value, Mapping):
        if "value" in value:
            inner = None if value["value"] is None else validator(value["value"])
            bound = RefValue[int](**{**value, "value": inner})
            bound._bind_value_validator(validator)
            return bound
        if _is_disabled_doy_mapping(value):
            if not value:
                return None
            bound = RefValue[int](value=None, ref=value["ref"])
            bound._bind_value_validator(validator)
            return bound
    return validator(value)


def _is_zero_doy_sentinel(val: Any) -> bool:
    """Return True when ``val`` is numeric zero (excluding booleans)."""
    if isinstance(val, np.generic):
        val = val.item()
    return not isinstance(val, bool) and val == 0


# Validation context propagated from SUEWSConfig during nested construction:
# - None: standalone IrrigationParams construction (no parent model.physics).
# - True: inside SUEWSConfig where model.physics.water_use is MODELLED (0) or unresolved.
# - False: inside SUEWSConfig where model.physics.water_use is OBSERVED (1).
_IRRIGATION_MODELLED_CONTEXT: ContextVar[bool | None] = ContextVar(
    "_IRRIGATION_MODELLED_CONTEXT", default=None
)


def _build_inactive_doy_ref(
    inner: Any, ref_obj: Any, field_name: str
) -> RefValue[int]:
    """Build a ``RefValue[int]`` preserving raw inactive DOY data while binding strict validation."""
    if isinstance(inner, np.generic):
        inner = inner.item()
    if inner is None:
        rv = RefValue[int](value=None, ref=ref_obj)
    else:
        try:
            coerced = coerce_integer_doy_scalar(inner, field_name)
        except ValueError:
            rv = RefValue[int].model_construct(value=inner, ref=ref_obj)
        else:
            rv = (
                RefValue[int](value=coerced, ref=ref_obj)
                if 1 <= coerced <= 366
                else RefValue[int].model_construct(value=inner, ref=ref_obj)
            )
    return _bind_doy_ref_validator(rv, field_name)


def _normalise_inactive_irrigation_doy(raw: Any, field_name: str) -> Any:
    """Normalise a valid/disabled DOY when irrigation is inactive; preserve invalid values.

    Every returned ``RefValue`` keeps the strict integer-DOY assignment validator
    bound so subsequent ``.value = ...`` mutations cannot silently coerce
    booleans or out-of-range integers once irrigation becomes active.
    """
    if isinstance(raw, np.generic):
        raw = raw.item()
    if raw is None:
        return None
    if _is_disabled_doy_mapping(raw):
        if not raw:
            return None
        ref_raw = raw["ref"]
        ref_obj = (
            Reference.model_validate(ref_raw) if isinstance(ref_raw, Mapping) else ref_raw
        )
        return _build_inactive_doy_ref(None, ref_obj, field_name)
    if isinstance(raw, RefValue):
        return _build_inactive_doy_ref(raw.value, raw.ref, field_name)
    if isinstance(raw, Mapping) and "value" in raw and set(raw.keys()) <= {"value", "ref"}:
        ref_raw = raw.get("ref")
        ref_obj = (
            Reference.model_validate(ref_raw) if isinstance(ref_raw, Mapping) else ref_raw
        )
        return _build_inactive_doy_ref(raw["value"], ref_obj, field_name)
    try:
        coerced = coerce_integer_doy_scalar(raw, field_name)
        if 1 <= coerced <= 366:
            return coerced
    except ValueError:
        pass
    return raw


def _df_state_doy_scalar(val: Any) -> int | float:
    """Project an irrigation DOY field to a scalar for ``df_state`` export.

    Valid numeric scalars (including inactive float/int placeholders) are
    preserved as-is; ``None``, booleans, non-finite numbers, oversized
    integers that overflow float conversion, strings, and container
    placeholders accepted when modelled irrigation is inactive are
    projected to neutral ``0`` (disabled), matching the Rust bridge.
    """
    raw = val.value if isinstance(val, RefValue) else val
    if isinstance(raw, np.generic):
        raw = raw.item()
    if raw is None or isinstance(raw, bool):
        return 0
    if isinstance(raw, (int, float)):
        try:
            return raw if math.isfinite(float(raw)) else 0
        except OverflowError:
            return 0
    return 0


def _is_null_profile_payload(val: Any) -> bool:
    return val is None or (
        isinstance(val, Mapping)
        and "value" in val
        and val["value"] is None
        and set(val.keys()) <= {"value", "ref"}
    )


def _is_complete_hourly_profile(
    prof: Any, *, day_night_bounds: bool = False
) -> bool:
    """Return True when *prof* has canonical 1..24 finite numeric slots on both days."""
    if not isinstance(prof, HourlyProfile):
        return False
    for day_key in ("working_day", "holiday"):
        day_map = getattr(prof, day_key, None)
        if not isinstance(day_map, Mapping) or len(day_map) != 24:
            return False
        for hour_k in CANONICAL_HOUR_KEYS:
            if hour_k not in day_map:
                return False
            val = day_map[hour_k]
            if not is_finite_real_number(val):
                return False
            if day_night_bounds and not (
                DAY_NIGHT_PROFILE_MIN <= float(val) <= DAY_NIGHT_PROFILE_MAX
            ):
                return False
    return True


def _normalise_inactive_hourly_profile(
    val: Any, *, day_night: bool = False
) -> tuple[bool, Any]:
    """Normalise a null or partial/relaxed HourlyProfile when its owning scheme is inactive."""
    if _is_null_profile_payload(val):
        return (True, None)
    if isinstance(val, HourlyProfile):
        return (True, val)
    if not isinstance(val, Mapping):
        return (False, val)
    if not set(val.keys()) <= {"working_day", "holiday", "ref"}:
        return (False, val)
    ref_raw = val.get("ref")
    if ref_raw is not None and not isinstance(ref_raw, (Mapping, Reference)):
        return (False, val)
    ref_obj = (
        Reference.model_validate(ref_raw, extra="forbid")
        if isinstance(ref_raw, Mapping)
        else ref_raw
    )
    cls_target = DayNightHourlyProfile if day_night else HourlyProfile
    default_inst: HourlyProfile | None = None
    out_days: dict[str, dict[str, float | None] | None] = {}
    for day_key in ("working_day", "holiday"):
        if day_key not in val:
            if default_inst is None:
                default_inst = cls_target()
            out_days[day_key] = getattr(default_inst, day_key)
            continue
        raw_day = val[day_key]
        if raw_day is None:
            out_days[day_key] = None
            continue
        if not isinstance(raw_day, Mapping):
            return (False, val)
        try:
            norm_day = normalise_hourly_profile_mapping(dict(raw_day))
        except ValueError:
            return (False, val)
        coerced_day: dict[str, float | None] = {}
        for k, slot in norm_day.items():
            if slot is None:
                coerced_day[k] = None
            elif is_finite_real_number(slot):
                coerced_day[k] = float(slot)
            else:
                return (False, val)
        out_days[day_key] = coerced_day
    inst = cls_target.model_construct(
        _fields_set={k for k in ("working_day", "holiday", "ref") if k in val},
        working_day=out_days["working_day"],
        holiday=out_days["holiday"],
        ref=ref_obj,
    )
    return (True, inst)


def _unread_default_day(default: HourlyProfile, day_key: str) -> list[float]:
    """Return the 24 values of *default*'s *day_key*, in hour order."""
    day_map = getattr(default, day_key)
    return [float(day_map[str(h)]) for h in range(1, 25)]


_PROFILE_OWNERS = {
    "heat": "AnthropogenicHeat",
    "co2": "CO2Params",
    "irrigation": "IrrigationParams",
    "snow": "SnowParams",
}
# The hourly profiles of a site, with their columns in ``df_state``.
HOURLY_PROFILES = {
    ".".join(path): bridge_columns(_PROFILE_OWNERS[path[-2]]).get(path[-1], path[-1])
    for path in CANONICAL_HOURLY_PROFILE_PATHS
}

_UNREAD_PROFILE_COLUMNS: ContextVar[frozenset[str]] = ContextVar(
    "_UNREAD_PROFILE_COLUMNS", default=frozenset()
)


@contextmanager
def unread_profile_columns(columns: Iterable[str]) -> Iterator[None]:
    """Export the profiles in *columns*, which the run does not use, without refusal.

    ``df_state`` cannot tell a day without values from a null day, nor a
    profile of two null days from a null profile. For a profile that no scheme
    reads they mean the same, so each is written as the null one.
    """
    token = _UNREAD_PROFILE_COLUMNS.set(frozenset(columns))
    try:
        yield
    finally:
        _UNREAD_PROFILE_COLUMNS.reset(token)


def _holds_no_hour(day: Any) -> bool:
    """Return whether *day* is null, empty, or null in each of its 24 hours."""
    if day is None:
        return True
    return isinstance(day, Mapping) and (
        not day or (len(day) == 24 and all(value is None for value in day.values()))
    )


def _hourly_profile_to_df_state_cols(
    profile: HourlyProfile | None,
    grid_id: int,
    param_name: str,
    *,
    unread_default: HourlyProfile | None = None,
) -> dict:
    """Return the ``df_state`` columns of an hourly profile.

    All-NaN columns encode ``profile=None`` and an all-NaN day encodes that
    day as ``None``, so a complete day whose 24 slots are all null is refused,
    and a ``None`` day is written as all-NaN. *unread_default* is given only
    when the selected scheme does not read the profile: a ``None`` day, a day
    without hours, or a day of exactly the 24 hour keys all null, is then
    exported as the matching day of *unread_default*, which no result shows
    (gh#2491, gh#3369).
    An all-null day with missing or extra keys is refused as before (a
    populated day's extra keys are dropped, also as before). Without
    *unread_default* a day without values is refused, unless
    :func:`unread_profile_columns` names the profile.
    """
    cols = {("gridiv", "0"): grid_id}
    if profile is None:
        for day_idx in (0, 1):
            for hour in range(24):
                cols[(param_name, f"({hour}, {day_idx})")] = None
        return cols
    if not isinstance(profile, HourlyProfile):
        raise TypeError(
            f"{param_name} must be an HourlyProfile or None for df_state export, "
            f"got {type(profile).__name__}"
        )
    wd_map = getattr(profile, "working_day", None)
    hol_map = getattr(profile, "holiday", None)
    if unread_default is None and param_name in _UNREAD_PROFILE_COLUMNS.get():
        wd_map = None if _holds_no_hour(wd_map) else wd_map
        hol_map = None if _holds_no_hour(hol_map) else hol_map
        if wd_map is None and hol_map is None:
            return _hourly_profile_to_df_state_cols(None, grid_id, param_name)
    if wd_map is None and hol_map is None and unread_default is None:
        raise ValueError(
            f"Cannot export {param_name} with both working_day=None and holiday=None "
            f"to df_state because all-NaN encodes {param_name}=None; "
            f"use {param_name}=None or export via to_yaml()."
        )
    for day_idx, day_key, day_map in (
        (0, "working_day", wd_map),
        (1, "holiday", hol_map),
    ):
        if not day_map and unread_default is not None:
            day_vals = _unread_default_day(unread_default, day_key)
            for hour, val in enumerate(day_vals):
                cols[(param_name, f"({hour}, {day_idx})")] = val
        elif day_map is None:
            for hour in range(24):
                cols[(param_name, f"({hour}, {day_idx})")] = None
        elif isinstance(day_map, Mapping):
            missing_keys = [str(h) for h in range(1, 25) if str(h) not in day_map]
            if missing_keys:
                raise ValueError(
                    f"Cannot export incomplete {param_name}.{day_key} mapping to df_state "
                    f"(missing {len(missing_keys)} hour key(s)); use {day_key}=None or a "
                    f"complete 24-hour mapping, or export via to_yaml()."
                )
            day_vals = [day_map[str(h)] for h in range(1, 25)]
            if (
                all(v is None for v in day_vals)
                and unread_default is not None
                and len(day_map) == 24
            ):
                day_vals = _unread_default_day(unread_default, day_key)
            elif all(v is None for v in day_vals):
                raise ValueError(
                    f"Cannot export all-null {param_name}.{day_key} mapping to df_state "
                    f"because all-NaN encodes {day_key}=None; use {day_key}=None or "
                    f"export via to_yaml()."
                )
            for hour, val in enumerate(day_vals):
                cols[(param_name, f"({hour}, {day_idx})")] = val
        else:
            raise TypeError(
                f"{param_name}.{day_key} must be a Mapping or None for df_state export, "
                f"got {type(day_map).__name__}"
            )
    return cols


def _hourly_profile_from_df_state_inactive_aware(
    df: pd.DataFrame,
    grid_id: int,
    param_name: str,
    *,
    inactive: bool,
    day_night: bool = False,
) -> Optional[HourlyProfile]:
    if not inactive:
        if day_night:
            return DayNightHourlyProfile.from_df_state(
                df, grid_id, param_name, allow_inactive_sentinels=False
            )
        return HourlyProfile.from_df_state(df, grid_id, param_name)

    from ...util._missing import SUEWS_MISSING  # noqa: PLC0415

    def _clean(raw: Any) -> float | None:
        if raw is None:
            return None
        if isinstance(raw, (int, float, np.number)) and not isinstance(raw, bool):
            fval = float(raw)
            if math.isnan(fval):
                return None
            if not math.isfinite(fval):
                raise ValueError(
                    f"{param_name} contains non-finite value {raw!r} in df_state"
                )
            if day_night and fval == SUEWS_MISSING:
                return None
            return fval
        if pd.isna(raw):
            return None
        fval = float(raw)
        if not math.isfinite(fval):
            raise ValueError(
                f"{param_name} contains non-finite value {raw!r} in df_state"
            )
        if day_night and fval == SUEWS_MISSING:
            return None
        return fval

    wd = {
        str(hour + 1): _clean(df.loc[grid_id, (param_name, f"({hour}, 0)")])
        for hour in range(24)
    }
    hol = {
        str(hour + 1): _clean(df.loc[grid_id, (param_name, f"({hour}, 1)")])
        for hour in range(24)
    }
    wd_all_null = all(v is None for v in wd.values())
    hol_all_null = all(v is None for v in hol.values())
    if wd_all_null and hol_all_null:
        return None
    cls_target = DayNightHourlyProfile if day_night else HourlyProfile
    return cls_target.model_construct(
        working_day=(None if wd_all_null else wd),
        holiday=(None if hol_all_null else hol),
        ref=None,
    )


def _modelled_irrigation_read_when(*, daywat: str = ".daywat") -> dict:
    """Read condition of the irrigation settings: modelled water use, some day on."""
    return read_when(
        *(
            [is_in(WATER_USE, "modelled"), is_in(f"{daywat}.{day}", 1.0)]
            for day in IRRIGATION_WEEKDAYS
        )
    )


def _weekday_fields(*, on: bool = False) -> dict:
    """What each day of a weekly irrigation profile needs: modelled water use.

    With *on*, the day also has to have irrigation in ``daywat``.
    """
    modelled = is_in(WATER_USE, "modelled")
    daywat = "sites.*.properties.irrigation.daywat"
    return {
        day: read_when([modelled, is_in(f"{daywat}.{day}", 1.0)] if on else modelled)
        for day in IRRIGATION_WEEKDAYS
    }


# What takes the values below (``provides_to``). Paths are written in full, since
# a profile hands its declaration down to its days and hours.
_DAYWAT = "sites.*.properties.irrigation.daywat"
_SOME_DAY_ON = read_when(
    *(is_in(f"{_DAYWAT}.{day}", 1.0) for day in IRRIGATION_WEEKDAYS)
)
# The same, with the method that uses the days: for what also runs without it.
_IRRIGATED_DAYS = tuple(
    [is_in(WATER_USE, "modelled"), is_in(f"{_DAYWAT}.{day}", 1.0)]
    for day in IRRIGATION_WEEKDAYS
)


class IrrigationParams(
    DataModelBase
):  # TODO: May need to add RefValue to the profiles here
    """Parameters for irrigation and water use management."""

    model_config = ConfigDict(title="Irrigation")

    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(".internalwateruse_h", ">=", 0.0, check="numbers_not_negative"),
        *(
            Expect(f".daywatper.{day}", ">=", 0.0, check="numbers_not_negative")
            for day in IRRIGATION_WEEKDAYS
        ),
        # A season has a first and a last day.
        Expect(".ie_start", "given with", ".ie_end", check="irrigation"),
    )

    _doy_validation_active: bool = PrivateAttr(default=True)
    _water_use_modelled: bool | None = PrivateAttr(default=None)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_doy_validation_active(self) -> bool:
        """Return True when live ``ie_start``/``ie_end`` mutations enforce strict DOY bounds."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            from ..validation.rules.hard_invariants import (
                is_modelled_irrigation_active,
                resolve_water_use_code,
            )

            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            water_use = getattr(physics, "water_use", None) if physics is not None else None
            code = resolve_water_use_code(water_use)
            if code is not None and code != 0:
                return False
            return is_modelled_irrigation_active(0, self)
        water_use_modelled = getattr(self, "_water_use_modelled", None)
        if water_use_modelled is None:
            return bool(getattr(self, "_doy_validation_active", True))
        if not water_use_modelled:
            return False
        from ..validation.rules.hard_invariants import is_modelled_irrigation_active

        return is_modelled_irrigation_active(0, self)

    def _sync_doy_validation_state(
        self,
        *,
        active: bool,
        water_use_modelled: bool | None = None,
        config: Any | None = None,
    ) -> None:
        """Synchronise irrigation validation state and RefValue guards."""
        if water_use_modelled is not None:
            object.__setattr__(self, "_water_use_modelled", water_use_modelled)
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_doy_validation_active", active)
        for field_name in ("ie_start", "ie_end"):
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                _bind_doy_ref_validator(current, field_name)
        faut_val = getattr(self, "faut", None)
        if isinstance(faut_val, RefValue):
            parent_ref = getattr(self, "_parent_config_ref", None)
            parent_cfg = parent_ref.get() if parent_ref is not None else None
            faut_val._bind_non_optional(
                "faut",
                "number",
                guard=_SchemeActiveGuard(
                    "irrigation_modelled",
                    active=active,
                    config=parent_cfg,
                    owner=self,
                ),
            )

    h_maintain: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Water depth to maintain through irrigation",
        json_schema_extra={
            "unit": "kg m-2",
            "display_name": "Maintain Height",
            "required_when": _modelled_irrigation_read_when(),
            "provides_to": [
                goes_into("water_use.modelled", when=_SOME_DAY_ON, outputs=o.AUTO_WATER)
            ],
        },
    )
    faut: FlexibleRefValue(float) = Field(
        default=0.0,
        description="Fraction of automatic irrigation",
        json_schema_extra={
            "unit": "1",
            "display_name": "Automatic Fraction",
            "read_when": _modelled_irrigation_read_when(),
            "provides_to": [goes_into("water_use.modelled", when=_SOME_DAY_ON)],
        },
        ge=0.0,
        le=1.0,
    )
    ie_start: Optional[FlexibleRefValue(int)] = Field(
        default=None,
        ge=1,
        le=366,
        description="Integer day of year (1-366) when irrigation starts",
        json_schema_extra={
            "unit": "1",
            "display_name": "Irrigation Start Day",
            "read_when": _modelled_irrigation_read_when(),
            "provides_to": [goes_into("water_use.modelled", when=_SOME_DAY_ON)],
        },
    )
    ie_end: Optional[FlexibleRefValue(int)] = Field(
        default=None,
        ge=1,
        le=366,
        description="Integer day of year (1-366) when irrigation ends",
        json_schema_extra={
            "unit": "1",
            "display_name": "Irrigation End Day",
            "read_when": _modelled_irrigation_read_when(),
            "provides_to": [goes_into("water_use.modelled", when=_SOME_DAY_ON)],
        },
    )

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_irrigation_doys(cls, data: Any, handler: Any) -> "IrrigationParams":
        """Skip strict ie_start/ie_end bounds during SUEWSConfig load when irrigation is inactive."""
        if isinstance(data, IrrigationParams):
            return handler(data)
        water_use_ctx = _IRRIGATION_MODELLED_CONTEXT.get()
        if water_use_ctx is None or not isinstance(data, Mapping):
            return handler(data)

        from ..validation.rules.hard_invariants import (
            is_modelled_irrigation_active,
        )

        active = bool(water_use_ctx) and is_modelled_irrigation_active(0, data)
        if active:
            inst = handler(data)
            object.__setattr__(inst, "_water_use_modelled", bool(water_use_ctx))
            object.__setattr__(inst, "_doy_validation_active", True)
            return inst

        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in data.items():
            if key in {"ie_start", "ie_end"} and not (
                isinstance(val, Mapping) and not set(val) <= {"value", "ref"}
            ):
                stashed[key] = _normalise_inactive_irrigation_doy(val, key)
            elif key == "faut":
                ok, normalised = normalise_inactive_float_value(
                    val, allow_null=True, allow_non_finite=False
                )
                if ok:
                    stashed[key] = normalised
                else:
                    stripped[key] = val
            elif key in {"wuprofa_24hr", "wuprofm_24hr"}:
                ok, normalised = _normalise_inactive_hourly_profile(
                    val, day_night=False
                )
                if ok:
                    stashed[key] = normalised
                else:
                    stripped[key] = val
            else:
                stripped[key] = val
        inst = handler(stripped)
        object.__setattr__(inst, "_water_use_modelled", bool(water_use_ctx))
        object.__setattr__(inst, "_doy_validation_active", False)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_doy_validation_state(
            active=False, water_use_modelled=bool(water_use_ctx)
        )
        return inst

    @field_validator("daywat", mode="after")
    @classmethod
    def _validate_daywat_flags(cls, v: WeeklyProfile) -> WeeklyProfile:
        """Refuse non-finite ``daywat`` weekday flags, and other non-0/1 ones on their own (gh#517).

        The kernel stores these flags as reals but treats them as on/off
        switches. Whether a flag other than 0 or 1 is refused depends on the
        water-use method, which belongs to the configuration, so inside a
        configuration that rule is checked once the configuration is built
        (rule ``irrigation_weekday_flags``), from the method it holds.
        Here only a non-finite flag is refused, since no method reads it as a
        placeholder. Built on its own, outside a configuration, the component
        has no water-use method to consult and is checked as if the flags
        were read. ``None`` is accepted here; under modelled water use an
        explicit null flag is refused by the configuration's null check
        (rule ``active_scheme_nulls``), while an
        omitted day takes its default.
        """
        from ..validation.rules.hard_invariants import (
            _IRRIGATION_WEEKDAYS,
            daywat_flag_is_valid,
            daywat_flag_message,
        )

        standalone = _IRRIGATION_MODELLED_CONTEXT.get() is None

        def _refused(value: float) -> bool:
            if not math.isfinite(value):
                return True
            return standalone and not daywat_flag_is_valid(value)

        bad = [
            f"{day}={value!r}"
            for day in _IRRIGATION_WEEKDAYS
            if (value := getattr(v, day, None)) is not None and _refused(value)
        ]
        if not bad:
            return v
        if standalone:
            raise ValueError(daywat_flag_message(bad))
        raise ValueError(
            "irrigation.daywat flags must be finite numbers or null; got "
            f"{', '.join(bad)}."
        )

    @field_validator("ie_start", "ie_end", mode="before")
    @classmethod
    def _validate_irrigation_doy(cls, v: Any, info: ValidationInfo) -> Any:
        return _validate_integer_doy_input(v, info.field_name or "ie_start/ie_end")

    @field_validator("ie_start", "ie_end", mode="after")
    @classmethod
    def _bind_irrigation_doy_ref(cls, v: Any, info: ValidationInfo) -> Any:
        return _bind_doy_ref_validator(v, info.field_name or "ie_start/ie_end")

    @field_serializer("ie_start", "ie_end", mode="wrap")
    def _serialise_irrigation_doy(self, value: Any, handler: Any) -> Any:
        """Serialise inactive non-integer DOY placeholders without Pydantic warnings."""
        if value is None:
            return None
        if isinstance(value, RefValue):
            inner = value.value
            if inner is None or (isinstance(inner, int) and not isinstance(inner, bool)):
                return handler(value)
            out: dict[str, Any] = {"value": inner}
            if value.ref is not None:
                out["ref"] = (
                    value.ref.model_dump(mode="json", exclude_none=True)
                    if hasattr(value.ref, "model_dump")
                    else value.ref
                )
            return out
        if isinstance(value, int) and not isinstance(value, bool):
            return handler(value)
        return value

    @field_serializer("faut", mode="wrap")
    def _serialise_faut(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)

    @field_serializer("wuprofa_24hr", "wuprofm_24hr", mode="wrap")
    def _serialise_irrigation_hourly_profile(self, value: Any, handler: Any) -> Any:
        if value is None:
            return None
        return handler(value)

    @model_serializer(mode="wrap")
    def _serialise_irrigation_model(
        self, handler: Any, info: SerializationInfo
    ) -> Any:
        """Omit unused incomplete/null irrigation profiles from engine exports when inactive."""
        dumped = handler(self)
        if info.round_trip or not isinstance(dumped, dict):
            return dumped
        if self._is_doy_validation_active():
            return dumped
        for p_name in ("wuprofa_24hr", "wuprofm_24hr"):
            if p_name in dumped and not _is_complete_hourly_profile(
                getattr(self, p_name, None)
            ):
                dumped.pop(p_name, None)
        return dumped

    def __setattr__(self, name: str, value: Any) -> None:
        if name in {"ie_start", "ie_end"}:
            if self._is_doy_validation_active():
                value = _validate_and_bind_doy_assignment(value, name)
            else:
                value = _normalise_inactive_irrigation_doy(value, name)
            super().__setattr__(name, value)
            return
        if name == "faut" and not self._is_doy_validation_active():
            ok, normalised = normalise_inactive_float_value(
                value, allow_null=True, allow_non_finite=False
            )
            if ok:
                if isinstance(normalised, RefValue):
                    parent_ref = getattr(self, "_parent_config_ref", None)
                    parent_cfg = parent_ref.get() if parent_ref is not None else None
                    normalised._bind_non_optional(
                        "faut",
                        "number",
                        guard=_SchemeActiveGuard(
                            "irrigation_modelled",
                            active=False,
                            config=parent_cfg,
                            owner=self,
                        ),
                    )
                object.__setattr__(self, "faut", normalised)
                self.model_fields_set.add("faut")
                return
        if (
            name in {"wuprofa_24hr", "wuprofm_24hr"}
            and not self._is_doy_validation_active()
        ):
            ok, normalised = _normalise_inactive_hourly_profile(value, day_night=False)
            if ok:
                object.__setattr__(self, name, normalised)
                self.model_fields_set.add(name)
                return
        super().__setattr__(name, value)
        if name == "faut":
            bound = getattr(self, "faut", None)
            if isinstance(bound, RefValue):
                parent_ref = getattr(self, "_parent_config_ref", None)
                parent_cfg = parent_ref.get() if parent_ref is not None else None
                bound._bind_non_optional(
                    "faut",
                    "number",
                    guard=_SchemeActiveGuard(
                        "irrigation_modelled",
                        active=self._is_doy_validation_active(),
                        config=parent_cfg,
                        owner=self,
                    ),
                )

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null ``faut`` enforcement when modelled irrigation is inactive."""
        if self._is_doy_validation_active():
            super().validate_non_null_ref_values(_path)
            return
        for field_name in type(self).model_fields:
            if field_name == "faut":
                continue
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            if isinstance(val, DataModelBase):
                val.validate_non_null_ref_values(field_path)
    internalwateruse_h: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Internal water use rate",
        json_schema_extra={
            "unit": "mm h-1",
            "display_name": "Internal Water Use Rate",
            # Wherever some water use can follow: observed, or modelled on a day.
            "required_when": read_when(
                is_in(WATER_USE, "observed"),
                *(
                    [is_in(WATER_USE, "modelled"), is_in(f".daywat.{day}", 1.0)]
                    for day in IRRIGATION_WEEKDAYS
                ),
            ),
            "provides_to": [
                goes_into(
                    "water_use",
                    when=read_when(is_in(WATER_USE, "observed"), *_IRRIGATED_DAYS),
                )
            ],
        },
    )
    daywatper: WeeklyProfile = Field(
        default_factory=WeeklyProfile,
        json_schema_extra={
            "unit": "1",
            "display_name": "Weekly Water Use Fraction",
            "required_when_fields": _weekday_fields(on=True),
            "provides_to_fields": {
                day: [
                    goes_into(
                        "water_use.modelled",
                        when=read_when(is_in(f"{_DAYWAT}.{day}", 1.0)),
                    )
                ]
                for day in IRRIGATION_WEEKDAYS
            },
        },
    )
    daywat: WeeklyProfile = Field(
        default_factory=WeeklyProfile,
        json_schema_extra={
            "unit": None,
            "display_name": "Weekly Water Use",
            "required_when_fields": _weekday_fields(),
            "provides_to": [goes_into("water_use.modelled")],
        },
    )
    wuprofa_24hr: HourlyProfile = Field(
        default_factory=HourlyProfile,
        description="24-hour profile of automatic irrigation water use",
        json_schema_extra={
            "unit": "1",
            "display_name": "Water Use Profile Automatic (24hr)",
            "read_when": _modelled_irrigation_read_when(),
            "provides_to": [
                goes_into(
                    "water_use", when=read_when(*_IRRIGATED_DAYS), outputs=o.VEG_WATER
                )
            ],
        },
    )
    wuprofm_24hr: HourlyProfile = Field(
        default_factory=HourlyProfile,
        description="24-hour profile of manual irrigation water use",
        json_schema_extra={
            "unit": "1",
            "display_name": "Water Use Profile Manual (24hr)",
            "read_when": _modelled_irrigation_read_when(),
            "provides_to": [
                goes_into(
                    "water_use", when=read_when(*_IRRIGATED_DAYS), outputs=o.VEG_WATER
                )
            ],
        },
    )

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {
            ("gridiv", "0"): grid_id,
            ("h_maintain", "0"): (
                self.h_maintain.value
                if isinstance(self.h_maintain, RefValue)
                else self.h_maintain
                if self.h_maintain is not None
                else 0.0
            ),
            ("faut", "0"): (
                self.faut.value if isinstance(self.faut, RefValue) else self.faut
            ),
            ("ie_start", "0"): _df_state_doy_scalar(self.ie_start),
            ("ie_end", "0"): _df_state_doy_scalar(self.ie_end),
            ("internalwateruse_h", "0"): (
                self.internalwateruse_h.value
                if isinstance(self.internalwateruse_h, RefValue)
                else self.internalwateruse_h
                if self.internalwateruse_h is not None
                else 0.0
            ),
        }
        merge_df_state_cols(
            cols, self.daywatper._to_df_state_cols(grid_id, "daywatper"), fill_na=True
        )
        merge_df_state_cols(
            cols, self.daywat._to_df_state_cols(grid_id, "daywat"), fill_na=True
        )
        merge_df_state_cols(
            cols,
            _hourly_profile_to_df_state_cols(self.wuprofa_24hr, grid_id, "wuprofa_24hr"),
            fill_na=True,
        )
        merge_df_state_cols(
            cols,
            _hourly_profile_to_df_state_cols(self.wuprofm_24hr, grid_id, "wuprofm_24hr"),
            fill_na=True,
        )
        return dict(sorted(cols.items()))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """
        Convert irrigation parameters to DataFrame state format.

        Args:
            grid_id: Grid ID for the DataFrame index

        Returns:
            pd.DataFrame: DataFrame containing irrigation parameters
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "IrrigationParams":
        """
        Reconstruct IrrigationParams from a DataFrame state format.

        Args:
            df: DataFrame containing irrigation parameters
            grid_id: Grid ID for the DataFrame index

        Returns:
            IrrigationParams: Instance of IrrigationParams
        """
        # Extract scalar attributes
        h_maintain = df.loc[grid_id, ("h_maintain", "0")]
        faut = df.loc[grid_id, ("faut", "0")]
        ie_start_val = df.loc[grid_id, ("ie_start", "0")]
        ie_end_val = df.loc[grid_id, ("ie_end", "0")]
        internalwateruse_h = df.loc[grid_id, ("internalwateruse_h", "0")]

        # Convert to RefValue (treat 0 / 0.0 as None since to_df_state writes None as 0;
        # preserve NaN so active irrigation validation rejects non-finite DOYs loudly).
        h_maintain = RefValue(h_maintain)
        ie_start = (
            None if _is_zero_doy_sentinel(ie_start_val) else RefValue(ie_start_val)
        )
        ie_end = None if _is_zero_doy_sentinel(ie_end_val) else RefValue(ie_end_val)
        internalwateruse_h = RefValue(internalwateruse_h)

        # Extract WeeklyProfile attributes
        daywatper = WeeklyProfile.from_df_state(df, grid_id, "daywatper")
        water_use_ctx = _IRRIGATION_MODELLED_CONTEXT.get()
        # A df_state holds an unset weekday flag as a missing cell: NaN in a
        # float column (a multi-grid frame where another grid has 0), None in
        # an object column, pd.NA in a nullable one. Where modelled water use
        # reads the flags, it becomes NaN, which the 0/1 check refuses, rather
        # than letting a later export drop the day. Otherwise it reads back as
        # unset, as the constructor accepts: observed water use leaves the
        # flags unread, and a component read on its own has no water-use
        # method to say whether they are read.
        daywat = WeeklyProfile.from_df_state(
            df,
            grid_id,
            "daywat",
            missing=float("nan") if water_use_ctx else None,
        )

        from ..validation.rules.hard_invariants import is_modelled_irrigation_active

        irr_inactive = water_use_ctx is not None and not (
            bool(water_use_ctx) and is_modelled_irrigation_active(0, {"daywat": daywat})
        )
        if irr_inactive and (faut is None or pd.isna(faut)):
            faut = None
        else:
            faut = RefValue(faut)

        # Extract HourlyProfile attributes
        wuprofa_24hr = _hourly_profile_from_df_state_inactive_aware(
            df, grid_id, "wuprofa_24hr", inactive=irr_inactive, day_night=False
        )
        wuprofm_24hr = _hourly_profile_from_df_state_inactive_aware(
            df, grid_id, "wuprofm_24hr", inactive=irr_inactive, day_night=False
        )

        # Construct and return the IrrigationParams instance
        return cls(
            h_maintain=h_maintain,
            faut=faut,
            ie_start=ie_start,
            ie_end=ie_end,
            internalwateruse_h=internalwateruse_h,
            daywatper=daywatper,
            daywat=daywat,
            wuprofa_24hr=wuprofa_24hr,
            wuprofm_24hr=wuprofm_24hr,
        )


# What takes the values below (``provides_to``).
_HEAT_MODELLED = read_when(not_in(EMISSIONS, "observed", "stebbs"))
_NOT_DETAILED = read_when(not_in(EMISSIONS, *EMISSIONS_DETAILED))
# The detailed methods put their own total in the place of the profiled one. Then
# only the CO2 of the buildings still takes the profiled heat.
_HEAT_PROFILED = read_when(
    not_in(EMISSIONS, *(m for m in EMISSIONS_DETAILED if m not in EMISSIONS_CO2))
)
# The other methods also split their total into people, buildings and traffic. Apart
# from the CO2, only an output of EHC (``QF_build``) shows that.
_BUILDING_HEAT_WRITTEN = goes_into(
    "anthropogenic_heat",
    outputs=o.QF_BLDG,
    when=read_when([
        not_in(EMISSIONS, "observed", "stebbs", *EMISSIONS_DETAILED),
        is_in(STORAGE_HEAT, "ehc"),
    ]),
)
_PEOPLE = [
    goes_into("anthropogenic_heat.detailed"),
    goes_into("anthropogenic_co2", outputs=o.CARBON),
    _BUILDING_HEAT_WRITTEN,
]
_TRAFFIC = [
    goes_into("anthropogenic_heat.detailed"),
    goes_into(
        "anthropogenic_co2",
        when=read_when(is_in(EMISSIONS, *EMISSIONS_DETAILED)),
        outputs=o.TRAFFIC_CO2,
    ),
]
_DAYLIGHT_SAVING = [
    goes_into("local_time", affects=DAYLIGHT_SAVING_PROFILES),
    goes_into(
        "output_files",
        when=read_when(is_in("model.control.output.timestamp_reference", "daylight")),
    ),
]


class AnthropogenicHeat(
    DataModelBase
):  # TODO: May need to add the RefValue to the profiles here
    """Anthropogenic heat flux parameters and profiles.

    Compatibility defaults (``popdensnighttime=10.0`` ha-1 and
    ``DayProfile(working_day=1.0, holiday=0.0)``) are retained so sparse
    configurations continue to round-trip without schema breaks, but they are
    uncalibrated placeholders rather than recommended site values. When loaded
    via ``SUEWSConfig.from_yaml`` or ``SUEWSConfig.from_dict`` under an active
    modelled emissions method (``model.physics.emissions`` other than ``observed``
    or ``stebbs``), omitting an active parameter emits a ``UserWarning``.
    """

    # The two base temperatures aside: the degree days take those under any method.
    model_config = ConfigDict(
        title="Anthropogenic Heat",
        json_schema_extra={
            "read_when": read_when(not_in(EMISSIONS, "observed", "stebbs"))
        },
    )

    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        extreme_of_profile("ahprof_24hr"),
    )
    expects: ClassVar[tuple[Expect, ...]] = (
        *expected_profile("ahprof_24hr"),
        *(
            Expect(f".{name}.{day}", ">=", 0.0, check="numbers_not_negative")
            for name in ("qf_a", "ah_min", "popdensdaytime")
            for day in ("working_day", "holiday")
        ),
    )

    _emissions_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_emissions_validation_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            em_code = resolve_emissions_code(physics)
            return is_anthropogenic_emissions_active(em_code)
        return bool(getattr(self, "_emissions_validation_active", True))

    def _sync_emissions_validation_state(
        self, *, active: bool, config: Any | None = None
    ) -> None:
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_emissions_validation_active", active)

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_anthropogenic_heat(
        cls, data: Any, handler: Any
    ) -> "AnthropogenicHeat":
        """Relax inactive anthropogenic heat bounds/profiles when ``emissions == 0``."""
        if isinstance(data, AnthropogenicHeat):
            return handler(data)
        em_ctx = _EMISSIONS_ACTIVE_CONTEXT.get()
        if em_ctx is None or not isinstance(data, Mapping):
            return handler(data)
        if em_ctx:
            inst = handler(data)
            inst._sync_emissions_validation_state(active=True)
            return inst

        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in data.items():
            if key == "popdensnighttime":
                ok, normalised = normalise_inactive_float_value(
                    val, allow_null=True, allow_non_finite=False
                )
                if ok:
                    stashed[key] = (
                        normalised.value if isinstance(normalised, RefValue) else normalised
                    )
                    continue
            elif key == "ahprof_24hr":
                ok, normalised = _normalise_inactive_hourly_profile(
                    val, day_night=False
                )
                if ok:
                    stashed[key] = normalised
                    continue
            elif key == "popprof_24hr":
                ok, normalised = _normalise_inactive_hourly_profile(
                    val, day_night=True
                )
                if ok:
                    stashed[key] = normalised
                    continue
            stripped[key] = val

        inst = handler(stripped)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_emissions_validation_state(active=False)
        return inst

    @field_serializer("popdensnighttime", "ahprof_24hr", "popprof_24hr", mode="wrap")
    def _serialise_anthro_heat_gated(self, value: Any, handler: Any) -> Any:
        if value is None:
            return None
        return handler(value)

    @model_serializer(mode="wrap")
    def _serialise_anthro_heat_model(
        self, handler: Any, info: SerializationInfo
    ) -> Any:
        """Omit unused incomplete/out-of-range heat profiles on engine export when emissions=0."""
        dumped = handler(self)
        if info.round_trip or not isinstance(dumped, dict):
            return dumped
        if self._is_emissions_validation_active():
            return dumped
        if "ahprof_24hr" in dumped and not _is_complete_hourly_profile(
            getattr(self, "ahprof_24hr", None), day_night_bounds=False
        ):
            dumped.pop("ahprof_24hr", None)
        if "popprof_24hr" in dumped and not _is_complete_hourly_profile(
            getattr(self, "popprof_24hr", None), day_night_bounds=True
        ):
            dumped.pop("popprof_24hr", None)
        return dumped

    def __setattr__(self, name: str, value: Any) -> None:
        if not self._is_emissions_validation_active():
            if name == "popdensnighttime":
                ok, normalised = normalise_inactive_float_value(
                    value, allow_null=True, allow_non_finite=False
                )
                if ok:
                    raw = normalised.value if isinstance(normalised, RefValue) else normalised
                    object.__setattr__(self, "popdensnighttime", raw)
                    self.model_fields_set.add("popdensnighttime")
                    return
            elif name in ("ahprof_24hr", "popprof_24hr"):
                ok, normalised = _normalise_inactive_hourly_profile(
                    value, day_night=(name == "popprof_24hr")
                )
                if ok:
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
        super().__setattr__(name, value)

    # Sample/range metadata values below are derived from:
    # - test/fixtures/benchmark1/benchmark1.yml (Ward et al. 2016 benchmark setup)
    # - docs/source/inputs/tables/SUEWS_SiteInfo/sample-table/SUEWS_AnthropogenicEmission.txt
    qf0_beu: DayProfile = Field(
        description=(
            "Fraction of the temperature-independent (base) anthropogenic heat flux "
            "that comes from building energy use. Used to separate the building "
            "share of heat and CO2 emissions. Without ``co2.anthropogenic: detailed``, "
            "the rest of the base flux, less human metabolism, is "
            "attributed to traffic."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "1",
            "display_name": "Building Fraction of Base QF",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0) "
                "(not a calibrated site value); calibrate by site."
            ),
            "range_description": "Physical fraction in 0.0-1.0; calibrate by site.",
            # With observed QF it only splits the QF of buildings off for the
            # EHC output group, so it need not be given there.
            "read_when": read_when(
                not_in(EMISSIONS, "observed", "stebbs"),
                [is_in(EMISSIONS, "observed"), is_in(STORAGE_HEAT, "ehc")],
            ),
            "required_when": read_when(not_in(EMISSIONS, "observed", "stebbs")),
            "provides_to": [
                goes_into("anthropogenic_heat.detailed"),
                goes_into("anthropogenic_co2", outputs=o.CARBON),
                # Also with observed heat, which it splits.
                goes_into(
                    "anthropogenic_heat",
                    outputs=o.QF_BLDG,
                    when=read_when([
                        not_in(EMISSIONS, "stebbs", *EMISSIONS_DETAILED),
                        is_in(STORAGE_HEAT, "ehc"),
                    ]),
                ),
                demanded_for("input.configuration", when=_HEAT_MODELLED),
            ],
        },
    )
    qf_a: DayProfile = Field(
        description=(
            "Temperature-independent (base) anthropogenic heat flux per unit "
            "population density, that is per person, with "
            "``heat: J11``."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "W m-2 ha",
            "display_name": "QF Coefficient A",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0) "
                "(not a calibrated site value); calibrate by site."
            ),
            "range_description": "Sample range from benchmark/sample tables: 0.10-0.37 (working day); calibrate by site.",
            "required_when": read_when(is_in(EMISSIONS, *emissions_heat(2, 5))),
            "provides_to": [goes_into("anthropogenic_heat.j11")],
        },
    )
    qf_b: DayProfile = Field(
        description=(
            "Cooling coefficient of ``heat: J11``. "
            "Heat flux per unit population density, that is per person, per kelvin of "
            "the latest saved daily mean cooling departure. Steps below the base count as zero."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "W m-2 K-1 ha",
            "display_name": "QF Coefficient B",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0) "
                "(not a calibrated site value); calibrate by site."
            ),
            "range_description": "Sample range from benchmark/sample tables: 0.0-0.01; calibrate by site.",
            "required_when": read_when(is_in(EMISSIONS, *emissions_heat(2, 5))),
            "provides_to": [goes_into("anthropogenic_heat.j11")],
        },
    )
    qf_c: DayProfile = Field(
        description=(
            "Heating coefficient of ``heat: J11``. "
            "Heat flux per unit population density, that is per person, per kelvin of "
            "the latest saved daily mean heating departure. Steps above the base count as zero."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "W m-2 K-1 ha",
            "display_name": "QF Coefficient C",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0) "
                "(not a calibrated site value); calibrate by site."
            ),
            "range_description": "Sample range from benchmark/sample tables: 0.0037-0.0400 (benchmark1 is ~0.007); calibrate by site.",
            "required_when": read_when(is_in(EMISSIONS, *emissions_heat(2, 5))),
            "provides_to": [goes_into("anthropogenic_heat.j11")],
        },
    )
    baset_cooling: DayProfile = Field(
        description=(
            "Base temperature for cooling degree days. With "
            "``heat: L11_UPDATED`` it is also the critical temperature"
            " above which the cooling term applies, compared with a "
            "running mean of daily mean air temperature over about five days."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "degC",
            "display_name": "Base Temperature Cooling",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0). "
                "Sample benchmark value: 18.2 degC (Ward et al. 2016, central London); calibrate by site."
            ),
            "read_when": always(),
            "provides_to": [
                goes_into(
                    "daily_weather",
                    when=read_when(is_in(EMISSIONS, *emissions_heat(2, 3, 5, 6))),
                    outputs=o.COOLING,
                    affects=("HDD_id(7:8)",),
                ),
                goes_into("anthropogenic_heat.l11_updated"),
                demanded_for("input.configuration"),
            ],
        },
    )
    baset_heating: DayProfile = Field(
        description=(
            "Base temperature for heating degree days. With ``heat: L11`` or "
            "``heat: L11_UPDATED`` it is also the "
            "critical air temperature below which the heating term applies."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "degC",
            "display_name": "Base Temperature Heating",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0). "
                "Sample benchmark value: 18.2 degC (Ward et al. 2016, central London); calibrate by site."
            ),
            "read_when": always(),
            "provides_to": [
                goes_into(
                    "daily_weather",
                    when=_HEAT_MODELLED,
                    outputs=o.HEATING,
                    affects=("HDD_id(7:8)",),
                ),
                goes_into("anthropogenic_heat.l11"),
                goes_into("anthropogenic_heat.l11_updated"),
                demanded_for("input.configuration"),
            ],
        },
    )
    ah_min: DayProfile = Field(
        description=(
            "Temperature-independent (base) anthropogenic heat flux with "
            "``heat: L11`` or ``heat: L11_UPDATED``, as a "
            "daily mean and not a lower bound: at each timestep it is multiplied by "
            "ahprof_24hr normalised to a mean of 1, so the modelled base term is "
            "above this value at some hours and below it at others. With "
            "``co2.anthropogenic: detailed`` the building heat flux is rescaled by "
            "the population profile instead. Not used by "
            "``heat: J11``."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "W m-2",
            "display_name": "Base Anthropogenic Heat",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0). "
                "Sample benchmark value: 15.0 W m^-2 (Ward et al. 2016, central London); calibrate by site."
            ),
            "required_when": read_when(is_in(EMISSIONS, *emissions_heat(1, 3, 4, 6))),
            "provides_to": [
                goes_into("anthropogenic_heat.l11"),
                goes_into("anthropogenic_heat.l11_updated"),
            ],
        },
    )
    ah_slope_cooling: DayProfile = Field(
        description=(
            "Increase in anthropogenic heat flux per degree by which a running mean "
            "of daily mean air temperature (about five days) exceeds baset_cooling. "
            "Used only by ``heat: L11_UPDATED``; scaled by the normalised ahprof_24hr."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Anthropogenic Heat Slope (Cooling)",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0). "
                "Sample benchmark value: 2.7 W m^-2 K^-1 (Ward et al. 2016, central London); calibrate by site."
            ),
            "required_when": read_when(is_in(EMISSIONS, *emissions_heat(3, 6))),
            "provides_to": [goes_into("anthropogenic_heat.l11_updated")],
        },
    )
    ah_slope_heating: DayProfile = Field(
        description=(
            "Increase in anthropogenic heat flux per degree of air temperature below "
            "baset_heating: instantaneous air temperature with "
            "``heat: L11``, a running mean of daily mean air "
            "temperature over about five days with "
            "``heat: L11_UPDATED``. Scaled by the normalised ahprof_24hr."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "W m-2 K-1",
            "display_name": "Anthropogenic Heat Slope (Heating)",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0). "
                "Sample benchmark value: 2.7 W m^-2 K^-1 (Ward et al. 2016, central London); calibrate by site."
            ),
            "required_when": read_when(is_in(EMISSIONS, *emissions_heat(1, 3, 4, 6))),
            "provides_to": [
                goes_into("anthropogenic_heat.l11"),
                goes_into("anthropogenic_heat.l11_updated"),
            ],
        },
    )
    ahprof_24hr: HourlyProfile = Field(
        description="24-hour profile of anthropogenic heat flux",
        default_factory=HourlyProfile,
        json_schema_extra={
            "unit": "1",
            "display_name": "Anthropogenic Heat Profile (24hr)",
            "provides_to": [
                goes_into("anthropogenic_heat.l11", when=_HEAT_PROFILED),
                goes_into("anthropogenic_heat.j11", when=_HEAT_PROFILED),
                goes_into("anthropogenic_heat.l11_updated", when=_HEAT_PROFILED),
                demanded_for("input.configuration", when=_HEAT_MODELLED),
            ],
        },
    )
    popdensdaytime: DayProfile = Field(
        description=(
            "Daytime population density (people per hectare). The DayProfile "
            "default (working_day=1.0, holiday=0.0) is a compatibility "
            "placeholder, not a calibrated site value; specify site-specific "
            "values when modelled anthropogenic emissions are active."
        ),
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "ha-1",
            "display_name": "Daytime Population Density",
            "default_description": (
                "Compatibility placeholder default: DayProfile(working_day=1.0, holiday=0.0). "
                "Sample benchmark value: 204.58 ha^-1 (Ward et al. 2016, central London); calibrate by site."
            ),
            "range_description": (
                "Non-negative (>= 0.0 ha^-1); sample benchmark value is 204.58 ha^-1 "
                "for central London (Ward et al. 2016); calibrate by site."
            ),
            "provides_to": [
                goes_into("anthropogenic_heat.j11", when=_HEAT_PROFILED),
                *_PEOPLE,
                demanded_for("input.configuration", when=_HEAT_MODELLED),
            ],
        },
    )
    popdensnighttime: float = Field(
        default=10.0,
        description=(
            "Nighttime population density (people per hectare). The default "
            "10.0 ha-1 is a compatibility placeholder, not a calibrated site "
            "value; omitting it under active modelled emissions "
            "(any option but ``observed`` or ``stebbs``) substitutes 10.0 ha-1 and can "
            "materially alter simulated QF and metabolic CO2, so specify the "
            "site value explicitly."
        ),
        json_schema_extra={
            "unit": "ha-1",
            "display_name": "Nighttime Population Density",
            "default_description": (
                "Compatibility placeholder default: 10.0 ha^-1 (not a calibrated site value). "
                "Sample benchmark value: 204.58 ha^-1 (Ward et al. 2016, central London); calibrate by site."
            ),
            "range_description": (
                "Non-negative (>= 0.0 ha^-1); sample benchmark value is 204.58 ha^-1 "
                "for central London (Ward et al. 2016); calibrate by site."
            ),
            "provides_to": [
                goes_into("anthropogenic_heat.j11", when=_HEAT_PROFILED),
                *_PEOPLE,
                demanded_for("input.configuration", when=_HEAT_MODELLED),
            ],
        },
        ge=0.0,
    )
    popprof_24hr: DayNightHourlyProfile = Field(
        description=(
            "24-hour population transition profile on the kernel's [1.0, 2.0] scale "
            "(1.0 = night, 2.0 = day, values in between = transition; read raw "
            "without normalisation). Defaults to uniform 1.0 (night level)."
        ),
        default_factory=default_day_night_hourly_profile,
        json_schema_extra={
            "unit": "1",
            "display_name": "Population Profile (24hr)",
            "provides_to": [
                *_PEOPLE,
                demanded_for("input.configuration", when=_HEAT_MODELLED),
            ],
        },
    )

    @field_validator("popprof_24hr", mode="before")
    @classmethod
    def _coerce_popprof_24hr(cls, v: object) -> object:
        return _coerce_hourly_profile_input(v)

    @field_validator("popprof_24hr", mode="after")
    @classmethod
    def _validate_popprof_24hr_scale(
        cls, v: DayNightHourlyProfile
    ) -> DayNightHourlyProfile:
        validated = validate_day_night_hourly_profile(v, "popprof_24hr")
        assert validated is not None
        return validated

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {
            ("gridiv", "0"): grid_id,
            ("popdensnighttime", "0"): self.popdensnighttime,
        }
        day_profiles = {
            "qf0_beu": self.qf0_beu,
            "qf_a": self.qf_a,
            "qf_b": self.qf_b,
            "qf_c": self.qf_c,
            "baset_cooling": self.baset_cooling,
            "baset_heating": self.baset_heating,
            "ah_min": self.ah_min,
            "ah_slope_cooling": self.ah_slope_cooling,
            "ah_slope_heating": self.ah_slope_heating,
            "popdensdaytime": self.popdensdaytime,
        }
        for param_name, profile in day_profiles.items():
            merge_df_state_cols(
                cols, profile._to_df_state_cols(grid_id, param_name), fill_na=True
            )
        hourly_profiles = {
            "ahprof_24hr": self.ahprof_24hr,
            "popprof_24hr": self.popprof_24hr,
        }
        for param_name, profile in hourly_profiles.items():
            merge_df_state_cols(
                cols,
                _hourly_profile_to_df_state_cols(profile, grid_id, param_name),
                fill_na=True,
            )
        return dict(sorted(cols.items()))

    # DayProfile coulmns need to be fixed
    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """
        Convert anthropogenic heat parameters to DataFrame state format.

        Args:
            grid_id (int): Grid ID for the DataFrame index.

        Returns:
            pd.DataFrame: DataFrame containing anthropogenic heat parameters.
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "AnthropogenicHeat":
        """
        Reconstruct AnthropogenicHeat from a DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing anthropogenic heat parameters.
            grid_id (int): Grid ID for the DataFrame index.

        Returns:
            AnthropogenicHeat: Instance of AnthropogenicHeat.
        """

        # Extract DayProfile attributes
        day_profiles = {
            "qf0_beu": DayProfile.from_df_state(df, grid_id, "qf0_beu"),
            "qf_a": DayProfile.from_df_state(df, grid_id, "qf_a"),
            "qf_b": DayProfile.from_df_state(df, grid_id, "qf_b"),
            "qf_c": DayProfile.from_df_state(df, grid_id, "qf_c"),
            "baset_cooling": DayProfile.from_df_state(df, grid_id, "baset_cooling"),
            "baset_heating": DayProfile.from_df_state(df, grid_id, "baset_heating"),
            "ah_min": DayProfile.from_df_state(df, grid_id, "ah_min"),
            "ah_slope_cooling": DayProfile.from_df_state(
                df, grid_id, "ah_slope_cooling"
            ),
            "ah_slope_heating": DayProfile.from_df_state(
                df, grid_id, "ah_slope_heating"
            ),
            "popdensdaytime": DayProfile.from_df_state(df, grid_id, "popdensdaytime"),
        }

        # Extract HourlyProfile attributes
        allow_inactive = (
            _EMISSIONS_ACTIVE_CONTEXT.get() is False
            or _is_emissions_inactive_in_df_state(df, grid_id)
        )
        if allow_inactive:
            hourly_profiles = {
                "ahprof_24hr": _hourly_profile_from_df_state_inactive_aware(
                    df, grid_id, "ahprof_24hr", inactive=True, day_night=False
                ),
                "popprof_24hr": _hourly_profile_from_df_state_inactive_aware(
                    df, grid_id, "popprof_24hr", inactive=True, day_night=True
                ),
            }
        else:
            hourly_profiles = {
                "ahprof_24hr": HourlyProfile.from_df_state(df, grid_id, "ahprof_24hr"),
                "popprof_24hr": DayNightHourlyProfile.from_df_state(
                    df,
                    grid_id,
                    "popprof_24hr",
                    allow_inactive_sentinels=False,
                ),
            }

        # Extract scalar attribute
        popdensnighttime = df.loc[grid_id, ("popdensnighttime", "0")]
        if allow_inactive and (popdensnighttime is None or pd.isna(popdensnighttime)):
            popdensnighttime = None

        # Construct and return AnthropogenicHeat instance
        if allow_inactive and _EMISSIONS_ACTIVE_CONTEXT.get() is None:
            tok = _EMISSIONS_ACTIVE_CONTEXT.set(False)
            try:
                return cls(
                    **day_profiles,
                    **hourly_profiles,
                    popdensnighttime=popdensnighttime,
                )
            finally:
                _EMISSIONS_ACTIVE_CONTEXT.reset(tok)
        return cls(
            **day_profiles,
            **hourly_profiles,
            popdensnighttime=popdensnighttime,
        )


def _human_metabolism_read_when() -> dict:
    """State when ``AnthropogenicEmissions`` uses the heat of human metabolism.

    The detailed methods add it to the anthropogenic heat, and the CO2 methods
    take it off the heat of traffic. Otherwise it only sets the heat of
    buildings, which only the output of the storage heat method ``ehc`` shows.
    The block says that observed heat and STEBBS read none of it.
    """
    return read_when(
        is_in(EMISSIONS, *EMISSIONS_DETAILED, *EMISSIONS_CO2),
        is_in(STORAGE_HEAT, "ehc"),
    )


class CO2Params(DataModelBase):  # TODO: May need to add the RefValue to the profiles here
    """CO2 emission parameters and profiles."""

    model_config = ConfigDict(title="CO2 Emissions")

    expects: ClassVar[tuple[Expect, ...]] = (
        *(
            Expect(f".{name}", ">=", 0.0, check="numbers_not_negative")
            for name in (
                "emission_factor_co2_fuel",
                "emission_factor_energy_vehicle",
                "emission_co2_metabolism_max",
                "emission_co2_metabolism_min",
            )
        ),
        *(
            Expect(f".{name}.{day}", ">=", 0.0, check="numbers_not_negative")
            for name in ("emission_factor_co2_vehicle", "traffic_rate")
            for day in ("working_day", "holiday")
        ),
        Expect(".type_traffic_rate", "one of", (1, 2), check="traffic_rate_basis"),
    )

    _emissions_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _parent_emissions_code(self) -> tuple[bool, int | None]:
        """Return (has a live parent configuration, its resolved emissions code)."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is None:
            return (False, None)
        physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
        return (True, resolve_emissions_code(physics))

    def _is_emissions_validation_active(self) -> bool:
        has_parent, em_code = self._parent_emissions_code()
        if has_parent:
            return is_anthropogenic_emissions_active(em_code)
        return bool(getattr(self, "_emissions_validation_active", True))

    def _sync_emissions_validation_state(
        self, *, active: bool, config: Any | None = None
    ) -> None:
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_emissions_validation_active", active)

    def _is_traffic_profile_unread_while_active(self) -> bool:
        """Return True when emissions are on but the kernel skips the traffic profile.

        ``suews_phys_anthro.f95`` reads ``TraffProf_24hr`` only under the
        detailed QF methods (units digit 4-6), which is also the condition
        under which the field needs a value. Without a parent configuration
        the emissions code is unknown and the profile is treated as read.
        """
        from ..validation.rules.emissions import (  # ruff: ignore[import-outside-top-level]
            detailed_emissions,
        )

        has_parent, em_code = self._parent_emissions_code()
        if not has_parent:
            return False
        if em_code is None or not is_anthropogenic_emissions_active(em_code):
            return False
        return not detailed_emissions(em_code)

    def _is_human_activity_unread_while_active(self) -> bool:
        """Return True when emissions are on but the run skips the human activity profile.

        The same condition as :func:`_human_metabolism_read_when`. Without a
        parent configuration, or with an unknown option, the profile is
        treated as read.
        """
        if not self._is_traffic_profile_unread_while_active():
            return False
        physics = self._parent_config_ref.get().model.physics
        em_code = resolve_emissions_code(physics)
        return em_code < 10 and resolve_storage_heat_code(physics) not in {None, 5}

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_co2_params(cls, data: Any, handler: Any) -> "CO2Params":
        """Relax CO2 fraction bounds and hourly profiles when ``emissions == 0``."""
        if isinstance(data, CO2Params):
            return handler(data)
        em_ctx = _EMISSIONS_ACTIVE_CONTEXT.get()
        if em_ctx is None or not isinstance(data, Mapping):
            return handler(data)
        if em_ctx:
            inst = handler(data)
            inst._sync_emissions_validation_state(active=True)
            return inst

        renamed = dict(data)
        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in renamed.items():
            if key in (
                "fraction_fossil_fuel_heating",
                "fraction_fossil_fuel_non_heating",
            ):
                ok, normalised = normalise_inactive_float_value(
                    val, allow_null=True, allow_non_finite=False
                )
                if ok:
                    stashed[key] = normalised
                    continue
            elif key == "profile_traffic_24hr":
                ok, normalised = _normalise_inactive_hourly_profile(
                    val, day_night=False
                )
                if ok:
                    stashed[key] = normalised
                    continue
            elif key == "profile_human_activity_24hr":
                ok, normalised = _normalise_inactive_hourly_profile(
                    val, day_night=True
                )
                if ok:
                    stashed[key] = normalised
                    continue
            stripped[key] = val

        inst = handler(stripped)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_emissions_validation_state(active=False)
        return inst

    @field_serializer(
        "fraction_fossil_fuel_heating",
        "fraction_fossil_fuel_non_heating",
        mode="wrap",
    )
    def _serialise_co2_fraction(self, value: Any, handler: Any) -> Any:
        return serialise_relaxed_ref_float(value, handler)

    @field_serializer(
        "profile_traffic_24hr", "profile_human_activity_24hr", mode="wrap"
    )
    def _serialise_co2_profile(self, value: Any, handler: Any) -> Any:
        if value is None:
            return None
        return handler(value)

    @model_serializer(mode="wrap")
    def _serialise_co2_model(
        self, handler: Any, info: SerializationInfo
    ) -> Any:
        """Omit unused incomplete/out-of-range CO2 profiles on engine export when emissions=0."""
        dumped = handler(self)
        if info.round_trip or not isinstance(dumped, dict):
            return dumped
        if self._is_emissions_validation_active():
            return dumped
        if "profile_traffic_24hr" in dumped and not _is_complete_hourly_profile(
            getattr(self, "profile_traffic_24hr", None), day_night_bounds=False
        ):
            dumped.pop("profile_traffic_24hr", None)
        if "profile_human_activity_24hr" in dumped and not _is_complete_hourly_profile(
            getattr(self, "profile_human_activity_24hr", None), day_night_bounds=True
        ):
            dumped.pop("profile_human_activity_24hr", None)
        return dumped

    def __setattr__(self, name: str, value: Any) -> None:
        if not self._is_emissions_validation_active():
            if name in (
                "fraction_fossil_fuel_heating",
                "fraction_fossil_fuel_non_heating",
            ):
                ok, normalised = normalise_inactive_float_value(
                    value, allow_null=True, allow_non_finite=False
                )
                if ok:
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
            elif name in ("profile_traffic_24hr", "profile_human_activity_24hr"):
                ok, normalised = _normalise_inactive_hourly_profile(
                    value, day_night=(name == "profile_human_activity_24hr")
                )
                if ok:
                    object.__setattr__(self, name, normalised)
                    self.model_fields_set.add(name)
                    return
        super().__setattr__(name, value)

    # Sample/range metadata values below are derived from:
    # - test/fixtures/benchmark1/benchmark1.yml (Ward et al. 2016 benchmark setup)
    # - docs/source/inputs/tables/SUEWS_SiteInfo/sample-table/SUEWS_AnthropogenicEmission.txt
    emission_co2_point_source: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Whole-grid CO2 point-source emission expressed as carbon mass",
        json_schema_extra={
            "unit": "kg d-1",
            "display_name": "CO2 Point Source",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
            "provides_to": [
                goes_into("anthropogenic_co2", outputs=only("SUEWS.FcPoint"))
            ],
        },
    )
    emission_factor_co2_fuel: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="CO2 emission factor per unit of fuel energy",
        json_schema_extra={
            "unit": "umol J-1",
            "display_name": "Emission Factor (umol CO2/J)",
            "default_description": "Sample benchmark value: 1.159 umol J^-1 (Ward et al. 2016, central London); calibrate by site.",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
            "provides_to": [goes_into("anthropogenic_co2", outputs=o.BUILDING_CO2)],
        },
    )
    emission_factor_energy_vehicle: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Vehicle energy consumption per unit distance",
        json_schema_extra={
            "unit": "J km-1",
            "display_name": "Energy Emission Factor Vehicles",
            "range_description": "Sample range from benchmark/sample tables: 3.97e6-4.11e6 J km^-1; calibrate by site.",
            "required_when": read_when(
                is_in(EMISSIONS, *EMISSIONS_CO2), is_in(EMISSIONS, *EMISSIONS_DETAILED)
            ),
            "provides_to": [
                goes_into("anthropogenic_heat.detailed"),
                # Turns the heat of the traffic back into its distance.
                goes_into(
                    "anthropogenic_co2", when=_NOT_DETAILED, outputs=o.TRAFFIC_CO2
                ),
            ],
        },
    )
    emission_factor_co2_vehicle: Optional[DayProfile] = Field(
        description="Vehicle CO2 emission factor per unit distance",
        default_factory=DayProfile,
        json_schema_extra={
            "unit": "kg km-1",
            "display_name": "Fuel Carbon Emission Factor Vehicles",
            "default_description": "Sample benchmark value: 0.285 kg CO2 km^-1 (Ward et al. 2016, central London); calibrate by site.",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
            "provides_to": [goes_into("anthropogenic_co2", outputs=o.TRAFFIC_CO2)],
        },
    )
    # Field is Optional[DayProfile] but has default_factory=DayProfile,
    # so it will never actually be None unless explicitly set during
    # validation preprocessing.

    fraction_fossil_fuel_heating: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Fraction of heating energy from fossil fuels",
        json_schema_extra={
            "unit": "1",
            "display_name": "Fossil Fuel Fraction Heating",
            "range_description": "Sample range from benchmark/sample tables: 0.05-0.7 (depends on local energy mix).",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
            "provides_to": [goes_into("anthropogenic_co2", outputs=o.BUILDING_CO2)],
        },
        ge=0.0,
        le=1.0,
    )
    fraction_fossil_fuel_non_heating: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Fraction of non-heating energy from fossil fuels",
        json_schema_extra={
            "unit": "1",
            "display_name": "Fossil Fuel Fraction Non-Heating",
            "range_description": "Sample range from benchmark/sample tables: 0.0-0.7 (depends on local energy mix).",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
            "provides_to": [goes_into("anthropogenic_co2", outputs=o.BUILDING_CO2)],
        },
        ge=0.0,
        le=1.0,
    )
    emission_co2_metabolism_max: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Maximum daytime metabolic CO2 emission per capita",
        json_schema_extra={
            "unit": "umol s-1",
            "display_name": "Maximum Metabolic CO2 Flux",
            "default_description": "Sample value from benchmark/sample tables: 280.0 umol cap^-1 s^-1; calibrate by site.",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
            "provides_to": [goes_into("anthropogenic_co2", outputs=o.METABOLISM)],
        },
    )
    emission_heat_metabolism_max: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Maximum daytime metabolic heat emission per capita",
        json_schema_extra={
            "unit": "W",
            "display_name": "Maximum Metabolic Heat Flux",
            "read_when": _human_metabolism_read_when(),
            "default_description": "Sample value from benchmark/sample tables: 175.0 W cap^-1; calibrate by site.",
            "provides_to": [
                goes_into("anthropogenic_heat.detailed"),
                # Taken off the total before the rest is split.
                goes_into("anthropogenic_co2", when=_NOT_DETAILED, outputs=o.CARBON),
                _BUILDING_HEAT_WRITTEN,
            ],
        },
    )
    emission_co2_metabolism_min: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Minimum night-time metabolic CO2 emission per capita",
        json_schema_extra={
            "unit": "umol s-1",
            "display_name": "Minimum Metabolic CO2 Flux",
            "default_description": "Sample value from benchmark/sample tables: 120.0 umol cap^-1 s^-1; calibrate by site.",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_CO2)),
            "provides_to": [goes_into("anthropogenic_co2", outputs=o.METABOLISM)],
        },
    )
    emission_heat_metabolism_min: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Minimum night-time metabolic heat emission per capita",
        json_schema_extra={
            "unit": "W",
            "display_name": "Minimum Metabolic Heat Flux",
            "read_when": _human_metabolism_read_when(),
            "default_description": "Sample value from benchmark/sample tables: 75.0 W cap^-1; calibrate by site.",
            "provides_to": [
                goes_into("anthropogenic_heat.detailed"),
                # Taken off the total before the rest is split.
                goes_into("anthropogenic_co2", when=_NOT_DETAILED, outputs=o.CARBON),
                _BUILDING_HEAT_WRITTEN,
            ],
        },
    )
    traffic_rate: Optional[DayProfile] = Field(
        description="Mean traffic activity; basis selected by type_traffic_rate",
        default_factory=DayProfile,
        json_schema_extra={
            **conditional_unit_extra(
                ConditionalUnitSpec(
                    selector="type_traffic_rate",
                    selector_scope="sibling",
                    selector_model="CO2Params",
                    selector_field="type_traffic_rate",
                    cases={
                        "1": ConditionalUnitCase(
                            label="Per area",
                            kind="cf",
                            unit="km m-2 d-1",
                            formula=(
                                "QF_traff = traffic_rate / 86400 * "
                                "emission_factor_energy_vehicle * profile_traffic; "
                                "Fc_traff = traffic_rate / 86400 * "
                                "emission_factor_co2_vehicle * 1e9 / 44 * "
                                "profile_traffic"
                            ),
                            note=(
                                "Daily vehicle-km per m2 of grid area (counted "
                                "vehicles leave the CF unit string; 86400 s d-1 "
                                "converts per-day activity to per-second fluxes)."
                            ),
                        ),
                        "2": ConditionalUnitCase(
                            label="Per capita",
                            kind="cf",
                            unit="km d-1",
                            formula=(
                                "QF_traff = traffic_rate / 86400 * "
                                "emission_factor_energy_vehicle * profile_traffic * "
                                "(pop_density / 10000); "
                                "Fc_traff = traffic_rate / 86400 * "
                                "emission_factor_co2_vehicle * 1e9 / 44 * "
                                "profile_traffic * (pop_density / 10000)"
                            ),
                            note=(
                                "Daily vehicle-km per person (counted vehicles and "
                                "people leave the CF unit string; pop_density in "
                                "ha-1 is divided by 10000 m2 ha-1 to convert "
                                "per-capita traffic to grid area)."
                            ),
                        ),
                    },
                    activation_note=(
                        "Used only when model.physics.emissions selects a detailed "
                        "anthropogenic branch (co2.anthropogenic: detailed); without "
                        "a biogenic method it still includes traffic heat QF_traff "
                        "while zeroing Fc_anthro in the driver."
                    ),
                    inactive_note=(
                        "Ignored by every other emissions method; "
                        "inside detailed emissions branches, any type_traffic_rate "
                        "other than 1 or 2 (including unset/0) raises Fortran "
                        "ErrorHint(75)."
                    ),
                )
            ),
            "display_name": "Traffic Rate",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_DETAILED)),
            "provides_to": _TRAFFIC,
        },
    )
    # Field is Optional[DayProfile] but has default_factory=DayProfile,
    # so it will never actually be None unless explicitly set during
    # validation preprocessing.

    type_traffic_rate: Optional[FlexibleRefValue(float)] = Field(
        default=None,
        description="Traffic-rate basis: 1 for per area, 2 for per capita",
        json_schema_extra={
            "unit": None,
            "display_name": "Traffic Rate Type",
            "required_when": read_when(is_in(EMISSIONS, *EMISSIONS_DETAILED)),
            "provides_to": _TRAFFIC,
        },
    )
    profile_traffic_24hr: Optional[HourlyProfile] = Field(
        description="24-hour profile of traffic rate",
        default_factory=HourlyProfile,
        json_schema_extra={
            "unit": "1",
            "display_name": "Traffic Profile (24hr)",
            "read_when": read_when(is_in(EMISSIONS, *EMISSIONS_DETAILED)),
            "provides_to": _TRAFFIC,
        },
    )
    # Field is Optional[HourlyProfile] but has default_factory=HourlyProfile,
    # so it will never actually be None unless explicitly set during
    # validation preprocessing.

    profile_human_activity_24hr: Optional[DayNightHourlyProfile] = Field(
        description=(
            "24-hour human activity transition profile on the kernel's [1.0, 2.0] "
            "scale (1.0 = night, 2.0 = day, values in between = transition; read "
            "raw without normalisation). Defaults to uniform 1.0 (night level)."
        ),
        default_factory=default_day_night_hourly_profile,
        json_schema_extra={
            "unit": "1",
            "display_name": "Human Activity Profile (24hr)",
            "read_when": _human_metabolism_read_when(),
            "provides_to": _PEOPLE,
        },
    )
    # Field is Optional[DayNightHourlyProfile] but has a default_factory,
    # so it will never actually be None unless explicitly set during
    # validation preprocessing.

    @field_validator("profile_human_activity_24hr", mode="before")
    @classmethod
    def _coerce_human_activity_profile(cls, v: object) -> object:
        return _coerce_hourly_profile_input(v)

    @field_validator("profile_human_activity_24hr", mode="after")
    @classmethod
    def _validate_human_activity_profile_scale(
        cls, v: Optional[DayNightHourlyProfile]
    ) -> Optional[DayNightHourlyProfile]:
        return validate_day_night_hourly_profile(v, "profile_human_activity_24hr")

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int) -> dict:

        col_by_field = bridge_columns("CO2Params")
        scalar_fields = (
            "emission_co2_point_source",
            "emission_factor_co2_fuel",
            "emission_factor_energy_vehicle",
            "fraction_fossil_fuel_heating",
            "fraction_fossil_fuel_non_heating",
            "emission_co2_metabolism_max",
            "emission_heat_metabolism_max",
            "emission_co2_metabolism_min",
            "emission_heat_metabolism_min",
            "type_traffic_rate",
        )
        cols = {("gridiv", "0"): grid_id}
        for field_name in scalar_fields:
            raw = getattr(self, field_name)
            value = (
                raw.value
                if isinstance(raw, RefValue)
                else raw
                if raw is not None
                else 0.0
            )
            cols[(col_by_field.get(field_name, field_name), "0")] = value

        for field_name in ("emission_factor_co2_vehicle", "traffic_rate"):
            param_name = col_by_field.get(field_name, field_name)
            profile = getattr(self, field_name)
            merge_df_state_cols(
                cols, profile._to_df_state_cols(grid_id, param_name), fill_na=True
            )

        # Under emissions units digit 1-3 the kernel never reads the traffic
        # profile (--science-fixes apply nulls it under emissions 1, 2 and 3);
        # a fully null day is exported as the default profile rather than
        # refused (gh#2491). So is one of an unused human activity profile.
        traffic_default = (
            HourlyProfile() if self._is_traffic_profile_unread_while_active() else None
        )
        human_default = (
            default_day_night_hourly_profile()
            if self._is_human_activity_unread_while_active()
            else None
        )
        traffic_col = col_by_field.get("profile_traffic_24hr", "profile_traffic_24hr")
        human_col = col_by_field.get(
            "profile_human_activity_24hr", "profile_human_activity_24hr"
        )
        merge_df_state_cols(
            cols,
            _hourly_profile_to_df_state_cols(
                self.profile_traffic_24hr,
                grid_id,
                traffic_col,
                unread_default=traffic_default,
            ),
            fill_na=True,
        )
        merge_df_state_cols(
            cols,
            _hourly_profile_to_df_state_cols(
                self.profile_human_activity_24hr or human_default,
                grid_id,
                human_col,
                unread_default=human_default,
            ),
            fill_na=True,
        )

        return dict(sorted(cols.items()))

    # DayProfile coulmns need to be fixed
    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """
        Convert CO2 parameters to DataFrame state format.

        Args:
            grid_id (int): Grid ID for the DataFrame index.

        Returns:
            pd.DataFrame: DataFrame containing CO2 parameters.
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "CO2Params":
        """
        Reconstruct CO2Params from a DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing CO2 parameters.
            grid_id (int): Grid ID for the DataFrame index.

        Returns:
            CO2Params: Instance of CO2Params.
        """

        col_by_field = bridge_columns("CO2Params")
        scalar_fields = (
            "emission_co2_point_source",
            "emission_factor_co2_fuel",
            "emission_factor_energy_vehicle",
            "fraction_fossil_fuel_heating",
            "fraction_fossil_fuel_non_heating",
            "emission_co2_metabolism_max",
            "emission_heat_metabolism_max",
            "emission_co2_metabolism_min",
            "emission_heat_metabolism_min",
            "type_traffic_rate",
        )
        day_fields = ("emission_factor_co2_vehicle", "traffic_rate")
        traffic_col = col_by_field.get("profile_traffic_24hr", "profile_traffic_24hr")
        human_col = col_by_field.get(
            "profile_human_activity_24hr", "profile_human_activity_24hr"
        )

        # Extract scalar attributes
        raw_scalars = {
            field_name: df.loc[grid_id, (col_by_field.get(field_name, field_name), "0")]
            for field_name in scalar_fields
        }
        allow_inactive = (
            _EMISSIONS_ACTIVE_CONTEXT.get() is False
            or _is_emissions_inactive_in_df_state(df, grid_id)
        )
        if allow_inactive:
            all_scalars_null = all(pd.isna(v) for v in raw_scalars.values())
            all_day_null = all(
                pd.isna(df.loc[grid_id, (col_by_field.get(field_name, field_name), f"({day_idx},)")])
                for field_name in day_fields
                for day_idx in (0, 1)
            )
            all_hourly_null = all(
                pd.isna(df.loc[grid_id, (col_name, f"({hour}, {day_idx})")])
                for col_name in (traffic_col, human_col)
                for day_idx in (0, 1)
                for hour in range(24)
            )
            if all_scalars_null and all_day_null and all_hourly_null:
                return None

        # Convert scalar attributes to RefValue
        scalar_params = {key: RefValue(value) for key, value in raw_scalars.items()}

        # Extract DayProfile attributes
        day_profiles = {
            field_name: DayProfile.from_df_state(
                df, grid_id, col_by_field.get(field_name, field_name)
            )
            for field_name in day_fields
        }

        # Extract HourlyProfile attributes
        if allow_inactive:
            hourly_profiles = {
                "profile_traffic_24hr": _hourly_profile_from_df_state_inactive_aware(
                    df, grid_id, traffic_col, inactive=True, day_night=False
                ),
                "profile_human_activity_24hr": _hourly_profile_from_df_state_inactive_aware(
                    df, grid_id, human_col, inactive=True, day_night=True
                ),
            }
        else:
            hourly_profiles = {
                "profile_traffic_24hr": HourlyProfile.from_df_state(
                    df, grid_id, traffic_col
                ),
                "profile_human_activity_24hr": DayNightHourlyProfile.from_df_state(
                    df,
                    grid_id,
                    human_col,
                    allow_inactive_sentinels=False,
                ),
            }

        # Construct and return CO2Params instance
        if allow_inactive and _EMISSIONS_ACTIVE_CONTEXT.get() is None:
            tok = _EMISSIONS_ACTIVE_CONTEXT.set(False)
            try:
                return cls(
                    **scalar_params,
                    **day_profiles,
                    **hourly_profiles,
                )
            finally:
                _EMISSIONS_ACTIVE_CONTEXT.reset(tok)
        return cls(
            **scalar_params,
            **day_profiles,
            **hourly_profiles,
        )


class AnthropogenicEmissions(DataModelBase):
    model_config = ConfigDict(title="Anthropogenic Emissions")

    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(".startdls", "given with", ".enddls", check="geographic"),
        # Without these days there is no daylight saving time to write.
        *(
            Expect(
                f".{day}",
                "given",
                when=read_when(is_in(OUTPUT_TIMESTAMP, "daylight")),
                check="output_daylight_timezone",
            )
            for day in ("startdls", "enddls")
        ),
        *(
            Expect(
                f".{day}dls",
                "=",
                f"@daylight_saving.{day}",
                warns=True,
                check="dls_schedule_mismatch",
            )
            for day in ("start", "end")
        ),
    )
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@daylight_saving.{each}",
            {
                "lat": "sites.*.properties.lat",
                "lng": "sites.*.properties.lng",
                "start_time": "model.control.start_time",
                "startdls": ".startdls",
                "enddls": ".enddls",
            },
            by="control_kernels:daylight_saving_day",
            each=("start", "end"),
            fixed={"day": "{each}"},
            optional=("start_time",),
            given=("startdls", "enddls"),
            at="src/supy/data_model/validation/core/yaml_helpers.py:resolve_dst_schedule",
        ),
    )

    _emissions_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_emissions_validation_active(self) -> bool:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            physics = getattr(getattr(parent_cfg, "model", None), "physics", None)
            em_code = resolve_emissions_code(physics)
            return is_anthropogenic_emissions_active(em_code)
        return bool(getattr(self, "_emissions_validation_active", True))

    def _sync_emissions_validation_state(
        self, *, active: bool, config: Any | None = None
    ) -> None:
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_emissions_validation_active", active)
        heat = getattr(self, "heat", None)
        if isinstance(heat, AnthropogenicHeat):
            heat._sync_emissions_validation_state(active=active, config=config)
        co2 = getattr(self, "co2", None)
        if isinstance(co2, CO2Params):
            co2._sync_emissions_validation_state(active=active, config=config)

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_anthropogenic_emissions(
        cls, data: Any, handler: Any
    ) -> "AnthropogenicEmissions":
        """Permit ``co2: null`` when ``emissions == 0`` inside SUEWSConfig."""
        if isinstance(data, AnthropogenicEmissions):
            return handler(data)
        em_ctx = _EMISSIONS_ACTIVE_CONTEXT.get()
        if em_ctx is False and isinstance(data, Mapping) and "co2" in data and data["co2"] is None:
            stripped = {k: v for k, v in data.items() if k != "co2"}
            inst = handler(stripped)
            object.__setattr__(inst, "co2", None)
            inst.model_fields_set.add("co2")
            inst._sync_emissions_validation_state(active=False)
            return inst
        inst = handler(data)
        if em_ctx is not None:
            inst._sync_emissions_validation_state(active=bool(em_ctx))
        return inst

    @field_serializer("co2", mode="wrap")
    def _serialise_co2_block(self, value: Any, handler: Any) -> Any:
        if value is None:
            return None
        return handler(value)

    startdls: Optional[FlexibleRefValue(int)] = Field(
        default=None,
        ge=1,
        le=366,
        description="Start of daylight savings time in integer day of year (1-366)",
        json_schema_extra={
            "unit": "1",
            "display_name": "Daylight Saving Start",
            "provides_to": _DAYLIGHT_SAVING,
        },
    )
    enddls: Optional[FlexibleRefValue(int)] = Field(
        default=None,
        ge=1,
        le=366,
        description="End of daylight savings time in integer day of year (1-366)",
        json_schema_extra={
            "unit": "1",
            "display_name": "Daylight Saving End",
            "provides_to": _DAYLIGHT_SAVING,
        },
    )

    @field_validator("startdls", "enddls", mode="before")
    @classmethod
    def _validate_dls_doy(cls, v: Any, info: ValidationInfo) -> Any:
        return _validate_integer_doy_input(v, info.field_name or "startdls/enddls")

    @field_validator("startdls", "enddls", mode="after")
    @classmethod
    def _bind_dls_doy_ref(cls, v: Any, info: ValidationInfo) -> Any:
        return _bind_doy_ref_validator(v, info.field_name or "startdls/enddls")

    def __setattr__(self, name: str, value: Any) -> None:
        if name in {"startdls", "enddls"}:
            value = _validate_and_bind_doy_assignment(value, name)
            super().__setattr__(name, value)
            return
        if name == "co2" and value is None and not self._is_emissions_validation_active():
            object.__setattr__(self, "co2", None)
            self.model_fields_set.add("co2")
            return
        em_token = None
        if name in ("heat", "co2"):
            em_token = _EMISSIONS_ACTIVE_CONTEXT.set(
                self._is_emissions_validation_active()
            )
        try:
            super().__setattr__(name, value)
        finally:
            if em_token is not None:
                _EMISSIONS_ACTIVE_CONTEXT.reset(em_token)
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if name in ("heat", "co2"):
            assigned = getattr(self, name, None)
            if assigned is not None and hasattr(
                assigned, "_sync_emissions_validation_state"
            ):
                assigned._sync_emissions_validation_state(
                    active=self._is_emissions_validation_active(),
                    config=parent_cfg,
                )
    heat: AnthropogenicHeat = Field(
        description="Anthropogenic heat emission parameters",
        default_factory=AnthropogenicHeat,
        json_schema_extra={"display_name": "Heat"},
    )
    co2: CO2Params = Field(
        description="CO2 emission parameters",
        default_factory=CO2Params,
        json_schema_extra={
            "display_name": "CO2",
            "read_when": read_when(not_in(EMISSIONS, "observed", "stebbs")),
        },
    )

    ref: Optional[Reference] = None

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {
            ("gridiv", "0"): grid_id,
            ("startdls", "0"): (
                self.startdls.value
                if isinstance(self.startdls, RefValue)
                and self.startdls.value is not None
                else self.startdls
                if self.startdls is not None
                and not isinstance(self.startdls, RefValue)
                else 0
            ),
            ("enddls", "0"): (
                self.enddls.value
                if isinstance(self.enddls, RefValue)
                and self.enddls.value is not None
                else self.enddls
                if self.enddls is not None
                and not isinstance(self.enddls, RefValue)
                else 0
            ),
        }
        merge_df_state_cols(cols, self.heat._to_df_state_cols(grid_id))
        if self.co2 is not None:
            merge_df_state_cols(cols, self.co2._to_df_state_cols(grid_id))
        else:

            co2_cols = bridge_columns("CO2Params")
            null_co2: dict[tuple[str, str], object] = {("gridiv", "0"): grid_id}
            for scalar_field in (
                "emission_co2_point_source",
                "emission_factor_co2_fuel",
                "emission_factor_energy_vehicle",
                "fraction_fossil_fuel_heating",
                "fraction_fossil_fuel_non_heating",
                "emission_co2_metabolism_max",
                "emission_heat_metabolism_max",
                "emission_co2_metabolism_min",
                "emission_heat_metabolism_min",
                "type_traffic_rate",
            ):
                null_co2[(co2_cols.get(scalar_field, scalar_field), "0")] = None
            for day_field in ("emission_factor_co2_vehicle", "traffic_rate"):
                day_col = co2_cols.get(day_field, day_field)
                null_co2[(day_col, "(0,)")] = None
                null_co2[(day_col, "(1,)")] = None
            for hour_field in ("profile_traffic_24hr", "profile_human_activity_24hr"):
                hour_col = co2_cols.get(hour_field, hour_field)
                for day_idx in (0, 1):
                    for hour in range(24):
                        null_co2[(hour_col, f"({hour}, {day_idx})")] = None
            merge_df_state_cols(cols, null_co2)
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """
        Convert anthropogenic emissions parameters to DataFrame state format.

        Args:
            grid_id (int): Grid ID for the DataFrame index.

        Returns:
            pd.DataFrame: DataFrame containing anthropogenic emissions parameters.
        """
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "AnthropogenicEmissions":
        """
        Reconstruct AnthropogenicEmissions from a DataFrame state format.

        Args:
            df (pd.DataFrame): DataFrame containing anthropogenic emissions parameters.
            grid_id (int): Grid ID for the DataFrame index.

        Returns:
            AnthropogenicEmissions: Instance of AnthropogenicEmissions.
        """
        # Treat 0 / 0.0 as None (since to_df_state writes None as 0)
        startdls_val = df.loc[grid_id, ("startdls", "0")]
        enddls_val = df.loc[grid_id, ("enddls", "0")]

        startdls = (
            None if _is_zero_doy_sentinel(startdls_val) else RefValue(startdls_val)
        )
        enddls = None if _is_zero_doy_sentinel(enddls_val) else RefValue(enddls_val)

        if _EMISSIONS_ACTIVE_CONTEXT.get() is None and _is_emissions_inactive_in_df_state(
            df, grid_id
        ):
            tok = _EMISSIONS_ACTIVE_CONTEXT.set(False)
            try:
                heat = AnthropogenicHeat.from_df_state(df, grid_id)
                co2 = CO2Params.from_df_state(df, grid_id)
                return cls(startdls=startdls, enddls=enddls, heat=heat, co2=co2)
            finally:
                _EMISSIONS_ACTIVE_CONTEXT.reset(tok)

        # Reconstruct heat parameters
        heat = AnthropogenicHeat.from_df_state(df, grid_id)

        # Reconstruct CO2 parameters
        co2 = CO2Params.from_df_state(df, grid_id)

        return cls(startdls=startdls, enddls=enddls, heat=heat, co2=co2)
