"""STEBBS."""

from collections.abc import Mapping
from enum import Enum
import math
from typing import Any, ClassVar, Literal, Optional
import warnings

import numpy as np
from pydantic import (
    ConfigDict,
    Field,
    PrivateAttr,
    SerializationInfo,
    field_serializer,
    field_validator,
    model_validator,
)

from ..._env import _user_warning_stacklevel
from . import links_outputs, links_stebbs
from .physics_families import (
    STEBBS_PHYSICS_ENUM_FIELDS,
    coerce_nested_to_flat,
    fold_stebbs_public_key_aliases,
    refuse_unknown_code,
)
from .physics_shared import _enum_description
from .provides_to import Process, goes_into, nothing, owns, starts
from .read_when import STEBBS_ENABLED, always, is_in, never, read_when
from .type import (
    _STEBBS_ACTIVE_CONTEXT,
    DataModelBase,
    FlexibleRefValue,
    Reference,
    RefValue,
    _SchemeActiveGuard,
    _WeakConfigRef,
    is_bool_scalar_or_wrapped,
    normalise_inactive_stebbs_scalar,
    reject_null_value,
    resolve_stebbs_enabled_bool,
    resolve_stebbs_method_code,
    serialise_relaxed_ref_value,
)


class StebbsMethod(Enum):
    """
    Surface Temperature Energy Balance Based Scheme (STEBBS) for facet temperatures.

    0: NONE - STEBBS calculations disabled
    1: DEFAULT - STEBBS enabled with default parameters
    2: PROVIDED - STEBBS enabled with user-specified parameters

    Retained for the integer DataFrame-column semantics (the ``stebbsmethod``
    column the Fortran bridge reads). On the YAML / data-model surface STEBBS
    activation is a single boolean ``stebbs.enabled`` (``False -> 0``,
    ``True -> 1`` on ``to_df_state``; both legacy ``stebbsmethod`` codes ``1``
    and ``2`` map to ``enabled=True`` on ``from_df_state``, gh#2694).
    """

    NONE = 0
    DEFAULT = 1
    PROVIDED = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@starts(DEFAULT=[], PROVIDED=[], PARAMETERISE=[])
class RCMethod(Enum):
    """
    Method to determine the two weighting factors (wall_outer_heat_capacity_fraction and roof_outer_heat_capacity_fraction) splitting heat capacity of building envelope into two nodes in STEBBS.

    Exposed on the YAML / data-model surface as ``stebbs.capacitance`` (the
    field formerly named ``outer_cap_fraction``). The ``rcmethod``
    DataFrame column the Fortran bridge reads is unchanged.

    0: DEFAULT - Default value of 0.5 is used
    1: PROVIDED - Use user defined value (wall_outer_heat_capacity_fraction and roof_outer_heat_capacity_fraction) between 0 and 1
    2: PARAMETERISE - Use building material thermal property to parameterise the weighting factor
    """

    DEFAULT = 0
    PROVIDED = 1
    PARAMETERISE = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@starts(CONSTANT=[], DEPENDENT=[], SCHEDULED=[])
class SetpointMethod(Enum):
    """
    Method to determine the approach of space heating/cooling setpoints in STEBBS.

    0: Constant - Use the user-provided heating_setpoint_temperature and cooling_setpoint_temperature throughout the day.
    1: Dependent - Use the user-provided setpoints; but it depends on occupants activity status and use unrealistic switch-off setpoints when occupant is inactive.
    2: Scheduled - Use the user-provided heating_setpoint_temperature_profile and cooling_setpoint_temperature_profile.
    """

    CONSTANT = 0
    DEPENDENT = 1
    SCHEDULED = 2

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@starts(DISABLED=[], ENABLED=[])
class SameAlbedoWall(Enum):
    """
    Controls assumption of same albedoes for walls.

    0: OFF
    1: ON
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@starts(DISABLED=[], ENABLED=[])
class SameAlbedoRoof(Enum):
    """
    Controls assumption of same albedoes for roofs.

    0: OFF
    1: ON
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@starts(DISABLED=[], ENABLED=[])
class SameEmissivityWall(Enum):
    """
    Controls assumption of same emissivities for walls.

    0: OFF
    1: ON
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


@starts(DISABLED=[], ENABLED=[])
class SameEmissivityRoof(Enum):
    """
    Controls assumption of same emissivities for roofs.

    0: OFF
    1: ON
    """

    DISABLED = 0
    ENABLED = 1

    def __int__(self):
        return self.value

    def __repr__(self):
        return str(self.value)


DEPRECATED_STEBBS_SWITCHES: tuple[str, ...] = (
    "same_albedo_wall",
    "same_albedo_roof",
    "same_emissivity_wall",
    "same_emissivity_roof",
)


InactiveSwitch = Literal["selector", "placeholder", "boolean", "invalid"]


def classify_inactive_stebbs_switch(
    field_name: str, raw: Any
) -> tuple[InactiveSwitch, Any]:
    """Distinguish disabled selector codes from permissible inactive scalars."""
    if field_name not in DEPRECATED_STEBBS_SWITCHES and is_bool_scalar_or_wrapped(raw):
        return "boolean", raw
    if StebbsPhysics._is_valid_subordinate_switch_input(field_name, raw):
        return "selector", raw
    ok, normalised = normalise_inactive_stebbs_scalar(
        raw, allow_null=True, allow_string=True, int_preferred=True
    )
    return ("placeholder", normalised) if ok else ("invalid", raw)


@owns(
    Process(
        "stebbs",
        "Building energy, indoor temperatures and services (STEBBS)",
        at=(
            "src/suews/src/suews_phys_stebbs.f95:stebbsonlinecouple",
            "src/suews/src/suews_phys_stebbs.f95:suewsstebbscouple",
            "src/suews/src/suews_phys_stebbs.f95:tstep",
            "src/suews/src/suews_phys_stebbs.f95:gen_building",
            "src/suews/src/suews_phys_stebbs.f95:calculate_x1",
            "src/suews/src/suews_phys_stebbs.f95:windowInsolation",
            "src/suews/src/suews_phys_stebbs.f95:wallInsolation",
            "src/suews/src/suews_phys_stebbs.f95:lwoutdoorRadiativeHeatTransfer",
            "src/suews/src/suews_phys_stebbs.f95:find_layer",
            "src/suews/src/suews_phys_stebbs.f95:wallConduction",
            "src/suews/src/suews_phys_stebbs.f95:windowConduction",
            "src/suews/src/suews_phys_stebbs.f95:ext_conv_coeff",
            "src/suews/src/suews_phys_stebbs.f95:int_conv_coeff",
            "src/suews/src/suews_phys_stebbs.f95:indoorConvectionHeatTransfer",
            "src/suews/src/suews_phys_stebbs.f95:internalOccupancyGains",
            "src/suews/src/suews_phys_stebbs.f95:heating",
            "src/suews/src/suews_phys_stebbs.f95:cooling",
            "src/suews/src/suews_phys_stebbs.f95:additionalSystemHeatingEnergy",
            "src/suews/src/suews_phys_stebbs.f95:additionalSystemCoolingEnergy",
            "src/suews/src/suews_phys_stebbs.f95:ventilationHeatTransfer",
            "src/suews/src/suews_phys_stebbs.f95:waterUseEnergyLossToDrains",
            "src/suews/src/suews_phys_stebbs.f95:cal_mainsWaterTemperature",
            "src/suews/src/suews_phys_stebbs.f95:timeStepCalculation",
            "src/suews_bridge/src/yaml_config.rs:apply_state_overrides",
        ),
        feeds=links_stebbs.STEBBS_LINKS,
        outputs=links_outputs.STEBBS_OUTPUTS,
    ),
)
@starts(enabled=["stebbs"])
class StebbsPhysics(DataModelBase):
    """
    STEBBS (Surface Temperature Energy Balance Based Scheme) physics switches.

    Groups the STEBBS-scoped method switches that previously sat flat on
    ``model.physics``. The master on/off toggle ``enabled`` (bool) maps to
    the legacy ``stebbsmethod`` integer column (``0`` when disabled, ``1``
    when enabled on ``ModelPhysics.to_df_state``; both legacy codes ``1`` and
    ``2`` map to ``enabled=True`` on ``from_df_state``, gh#2694). The
    DataFrame / Fortran column names are unchanged.

    The four optional ``same_*`` switches are deprecated. Explicitly enabling
    one emits ``FutureWarning`` and retains the vertical-layer consistency
    check until removal via ``yaml_upgrade`` at the next formal release.
    Omission, null and disabled values do not emit this warning.
    """

    # Every STEBBS switch is read only when STEBBS is enabled, except the
    # toggle itself and the four "same" switches, which declare their own.
    model_config = ConfigDict(
        title="STEBBS Physics Methods",
        json_schema_extra={"read_when": read_when(is_in(STEBBS_ENABLED, True))},
    )

    enabled: FlexibleRefValue(bool) = Field(
        default=False,
        description=(
            "Master on/off switch for STEBBS. When false, STEBBS calculations "
            "are disabled."
        ),
        json_schema_extra={
            "unit": None,
            "read_when": always(),
            "provides_to": [
                "stebbs",
                # Whose indoor temperature lies behind the envelope.
                goes_into("storage_heat.ehc.implicit"),
            ],
            "note": "Enables the STEBBS branch; capacitance/RC options are only meaningful when STEBBS is enabled.",
        },
    )
    capacitance: FlexibleRefValue(RCMethod) = Field(
        default=RCMethod.DEFAULT,
        description=_enum_description(RCMethod),
        json_schema_extra={
            "authored_when": read_when(is_in(STEBBS_ENABLED, True)),
            "unit": None,
            "provides_to": [goes_into("stebbs", outputs=links_outputs.SOLVER)],
            "note": "Only meaningful when STEBBS is enabled; controls building-envelope heat-capacity splitting.",
        },
    )
    setpoint: FlexibleRefValue(SetpointMethod) = Field(
        default=SetpointMethod.CONSTANT,
        description=_enum_description(SetpointMethod),
        json_schema_extra={
            "authored_when": read_when(is_in(STEBBS_ENABLED, True)),
            "unit": None,
            "provides_to": [goes_into("stebbs", outputs=links_outputs.SOLVER)],
        },
    )
    same_albedo_wall: Optional[FlexibleRefValue(SameAlbedoWall)] = Field(
        default=SameAlbedoWall.DISABLED,
        description=(
            "Deprecated optional switch; the model does not read it. "
            "Enabling it warns and retains the vertical-layer consistency check "
            "until removal via yaml_upgrade at the next formal release. "
            "Omitted, null and disabled values do not warn. "
            + _enum_description(SameAlbedoWall)
        ),
        # Not read: the model has no consumer for it.
        json_schema_extra={
            "unit": None,
            "read_when": never(),
            "provides_to": nothing("only a check of the configuration looks at it"),
        },
    )
    same_albedo_roof: Optional[FlexibleRefValue(SameAlbedoRoof)] = Field(
        default=SameAlbedoRoof.DISABLED,
        description=(
            "Deprecated optional switch; the model does not read it. "
            "Enabling it warns and retains the vertical-layer consistency check "
            "until removal via yaml_upgrade at the next formal release. "
            "Omitted, null and disabled values do not warn. "
            + _enum_description(SameAlbedoRoof)
        ),
        # Not read: the model has no consumer for it.
        json_schema_extra={
            "unit": None,
            "read_when": never(),
            "provides_to": nothing("only a check of the configuration looks at it"),
        },
    )
    same_emissivity_wall: Optional[FlexibleRefValue(SameEmissivityWall)] = Field(
        default=SameEmissivityWall.DISABLED,
        description=(
            "Deprecated optional switch; the model does not read it. "
            "Enabling it warns and retains the vertical-layer consistency check "
            "until removal via yaml_upgrade at the next formal release. "
            "Omitted, null and disabled values do not warn. "
            + _enum_description(SameEmissivityWall)
        ),
        # Not read: the model has no consumer for it.
        json_schema_extra={
            "unit": None,
            "read_when": never(),
            "provides_to": nothing("only a check of the configuration looks at it"),
        },
    )
    same_emissivity_roof: Optional[FlexibleRefValue(SameEmissivityRoof)] = Field(
        default=SameEmissivityRoof.DISABLED,
        description=(
            "Deprecated optional switch; the model does not read it. "
            "Enabling it warns and retains the vertical-layer consistency check "
            "until removal via yaml_upgrade at the next formal release. "
            "Omitted, null and disabled values do not warn. "
            + _enum_description(SameEmissivityRoof)
        ),
        # Not read: the model has no consumer for it.
        json_schema_extra={
            "unit": None,
            "read_when": never(),
            "provides_to": nothing("only a check of the configuration looks at it"),
        },
    )

    ref: Optional[Reference] = None

    _STEBBS_SUBORDINATE_SWITCH_ENUMS: ClassVar[dict[str, type[Enum]]] = {
        "capacitance": RCMethod,
        "setpoint": SetpointMethod,
        "same_albedo_wall": SameAlbedoWall,
        "same_albedo_roof": SameAlbedoRoof,
        "same_emissivity_wall": SameEmissivityWall,
        "same_emissivity_roof": SameEmissivityRoof,
    }
    _stebbs_validation_active: bool = PrivateAttr(default=True)
    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)

    def _is_stebbs_validation_active(self) -> bool:
        """Return True when STEBBS subordinate switch checks apply."""
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if parent_cfg is not None:
            model = getattr(parent_cfg, "model", None)
            physics = getattr(model, "physics", None) if model is not None else None
            code = resolve_stebbs_method_code(physics)
            return code is None or code != 0
        enabled_bool = resolve_stebbs_enabled_bool(getattr(self, "enabled", None))
        return enabled_bool is not False

    def _make_stebbs_guard(self) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        return _SchemeActiveGuard(
            "stebbs",
            active=bool(getattr(self, "_stebbs_validation_active", True)),
            config=parent_cfg,
            owner=(self if parent_cfg is None else None),
        )

    def _sync_stebbs_validation_state(
        self,
        *,
        active: bool,
        config: Any | None = None,
    ) -> None:
        """Synchronise cached STEBBS activation state, owner weakref, and RefValue guards."""
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        object.__setattr__(self, "_stebbs_validation_active", active)
        guard = self._make_stebbs_guard()
        for field_name in type(self)._STEBBS_SUBORDINATE_SWITCH_ENUMS:
            current = getattr(self, field_name, None)
            if (
                isinstance(current, RefValue)
                and field_name not in DEPRECATED_STEBBS_SWITCHES
            ):
                expected_kind = type(self)._non_optional_ref_fields.get(
                    field_name, "value"
                )
                current._bind_non_optional(field_name, expected_kind, guard=guard)

    def __deepcopy__(self, memo: dict[int, Any] | None = None) -> "StebbsPhysics":
        """Rebind standalone subordinate guards to the cloned ``StebbsPhysics`` owner."""
        cloned = super().__deepcopy__(memo)
        parent_ref = getattr(cloned, "_parent_config_ref", None)
        if parent_ref is None or parent_ref.get() is None:
            enabled_bool = resolve_stebbs_enabled_bool(getattr(cloned, "enabled", None))
            cloned._sync_stebbs_validation_state(active=(enabled_bool is not False))
        return cloned

    @classmethod
    def _is_valid_subordinate_switch_input(cls, field_name: str, raw: Any) -> bool:
        enum_cls = cls._STEBBS_SUBORDINATE_SWITCH_ENUMS[field_name]
        if isinstance(raw, Mapping):
            if "value" not in raw or not (set(raw.keys()) <= {"value", "ref"}):
                return False
            ref_raw = raw.get("ref")
            if ref_raw is not None and not isinstance(ref_raw, (Mapping, Reference)):
                return False
        try:
            coerced = coerce_nested_to_flat(field_name, raw)
        except ValueError:
            return False
        inner = (
            coerced.value
            if isinstance(coerced, RefValue)
            else (
                coerced["value"]
                if isinstance(coerced, Mapping) and "value" in coerced
                else coerced
            )
        )
        if isinstance(inner, np.generic):
            inner = inner.item()
        if isinstance(inner, enum_cls):
            return True
        if isinstance(inner, bool):
            return field_name in DEPRECATED_STEBBS_SWITCHES
        if isinstance(inner, (int, float)):
            try:
                fval = float(inner)
            except OverflowError:
                return False
            if math.isfinite(fval) and fval.is_integer():
                return int(fval) in {m.value for m in enum_cls}
        return False

    @model_validator(mode="wrap")
    @classmethod
    def _contextualise_stebbs_physics(cls, data: Any, handler: Any) -> "StebbsPhysics":
        """Resolve ``enabled`` before validating subordinate STEBBS switches."""
        if isinstance(data, StebbsPhysics):
            return handler(data)
        if not isinstance(data, Mapping):
            return handler(data)

        values = fold_stebbs_public_key_aliases(dict(data), cls.__name__)
        if "enabled" in values:
            enabled_bool = resolve_stebbs_enabled_bool(values["enabled"])
            inactive = enabled_bool is False
        else:
            inactive = _STEBBS_ACTIVE_CONTEXT.get() is False

        if not inactive:
            inst = handler(values)
            inst._sync_stebbs_validation_state(active=True)
            return inst

        stashed: dict[str, Any] = {}
        stripped: dict[str, Any] = {}
        for key, val in values.items():
            if key in cls._STEBBS_SUBORDINATE_SWITCH_ENUMS:
                state, normalised = classify_inactive_stebbs_switch(key, val)
                if state == "boolean":
                    raise ValueError(
                        f"{cls.__name__}.{key} cannot be a boolean, got {val!r}"
                    )
                if state == "placeholder":
                    stashed[key] = normalised
                    continue
            stripped[key] = val

        inst = handler(stripped)
        for field_name, norm_val in stashed.items():
            object.__setattr__(inst, field_name, norm_val)
            inst.model_fields_set.add(field_name)
        inst._sync_stebbs_validation_state(active=False)
        return inst

    @model_validator(mode="before")
    @classmethod
    def _coerce_public_key_aliases(cls, values):
        if isinstance(values, dict):
            return fold_stebbs_public_key_aliases(values, cls.__name__)
        return values

    @field_validator("enabled", mode="before")
    @classmethod
    def _require_master_switch_values(cls, value):
        if value is None:
            raise ValueError("STEBBS enabled switch cannot be null")
        if isinstance(value, RefValue) and value.value is None:
            raise ValueError("STEBBS enabled switch cannot be null")
        if isinstance(value, dict) and "value" in value and value["value"] is None:
            raise ValueError("STEBBS enabled switch cannot be null")
        return value

    @field_validator(*STEBBS_PHYSICS_ENUM_FIELDS, mode="before")
    @classmethod
    def _coerce_readable_stebbs_physics(cls, value, info):
        # Accept readable method tokens under the nested STEBBS surface while
        # keeping the canonical stored shape as the existing enum code.
        value = coerce_nested_to_flat(info.field_name, value)
        refuse_unknown_code(info.field_name, value)
        return value

    @field_validator(*DEPRECATED_STEBBS_SWITCHES, mode="after")
    @classmethod
    def _warn_deprecated_same_switch(cls, value, info):
        """Warn on enabled compatibility switches until the next formal release."""
        inner = value.value if isinstance(value, RefValue) else value
        if isinstance(inner, Enum):
            inner = inner.value
        if inner == 1:
            warnings.warn(
                f"model.physics.stebbs.{info.field_name} is deprecated and will "
                "be removed via yaml_upgrade at the next formal release. "
                "Omit this optional switch; the model does not read it. "
                "While enabled, its vertical-layer consistency check remains enforced.",
                FutureWarning,
                stacklevel=_user_warning_stacklevel(),
            )
        return value

    @field_serializer(
        "capacitance",
        "setpoint",
        "same_albedo_wall",
        "same_albedo_roof",
        "same_emissivity_wall",
        "same_emissivity_roof",
        mode="wrap",
    )
    def _serialise_stebbs_subordinate_switch(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        enum_cls = type(self)._STEBBS_SUBORDINATE_SWITCH_ENUMS[info.field_name]
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=(enum_cls,)
        )

    def __setattr__(self, name: str, value: Any) -> None:
        if name in type(self)._STEBBS_SUBORDINATE_SWITCH_ENUMS:
            if name not in DEPRECATED_STEBBS_SWITCHES and is_bool_scalar_or_wrapped(
                value
            ):
                raise ValueError(
                    f"{type(self).__name__}.{name} cannot be a boolean, got {value!r}"
                )
            if not self._is_stebbs_validation_active():
                if not type(self)._is_valid_subordinate_switch_input(name, value):
                    ok, normalised = normalise_inactive_stebbs_scalar(
                        value,
                        allow_null=True,
                        allow_string=True,
                        int_preferred=True,
                    )
                    if ok:
                        if (
                            isinstance(normalised, RefValue)
                            and name not in DEPRECATED_STEBBS_SWITCHES
                        ):
                            expected_kind = type(self)._non_optional_ref_fields.get(
                                name, "value"
                            )
                            normalised._bind_non_optional(
                                name, expected_kind, guard=self._make_stebbs_guard()
                            )
                        object.__setattr__(self, name, normalised)
                        self.model_fields_set.add(name)
                        return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue) and name not in DEPRECATED_STEBBS_SWITCHES:
                expected_kind = type(self)._non_optional_ref_fields.get(name, "value")
                bound._bind_non_optional(
                    name, expected_kind, guard=self._make_stebbs_guard()
                )
            return
        if name == "enabled":
            tok = _STEBBS_ACTIVE_CONTEXT.set(True)
            try:
                validated_master = type(self).model_validate({name: value})
            finally:
                _STEBBS_ACTIVE_CONTEXT.reset(tok)
            coerced = getattr(validated_master, name)
            super().__setattr__(name, coerced)
            enabled_bool = resolve_stebbs_enabled_bool(getattr(self, "enabled", None))
            self._sync_stebbs_validation_state(active=(enabled_bool is not False))
            return
        super().__setattr__(name, value)

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Enforce master switches unconditionally; skip subordinate switches while STEBBS is disabled."""
        if self._is_stebbs_validation_active():
            super().validate_non_null_ref_values(_path)
            return
        non_opt = type(self)._non_optional_ref_fields
        for field_name in ("enabled",):
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            expected_kind = non_opt.get(field_name, "value")
            if val is None or (isinstance(val, RefValue) and val.value is None):
                reject_null_value(None, field_path, expected_kind=expected_kind)
            elif isinstance(val, dict) and "value" in val and val["value"] is None:
                reject_null_value(None, field_path, expected_kind=expected_kind)


REQUIRED_STEBBS_SWITCHES: tuple[str, ...] = (
    "capacitance",
    "setpoint",
)
