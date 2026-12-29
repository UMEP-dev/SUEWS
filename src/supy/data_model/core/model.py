from collections.abc import Mapping
from contextvars import ContextVar
from enum import Enum, StrEnum
import inspect as inspect
import math
import numbers
from typing import Any, ClassVar, List, Literal as Literal, Optional, Union
import warnings

import numpy as np
import pandas as pd
from pydantic import (
    ConfigDict,
    Field,
    PrivateAttr,
    SerializationInfo,
    field_serializer,
    field_validator,
    model_serializer,
    model_validator,
)
import yaml

from ..._env import _user_warning_stacklevel
from ...constants import SEC_PER_DAY
from ..output.contract import PROVISIONAL_OUTPUT_GROUPS
from . import (
    links_forcing,
    links_outputs,
)
from .expectation import Expect
from .field_names import bridge_columns, folded_bridge_columns
from .physics_emissions import (
    EMISSIONS_PROCESSES,
    EmissionsMethod,
)
from .physics_families import (
    MODEL_PHYSICS_ENUM_FIELDS,
    STEBBS_PHYSICS_ENUM_FIELDS as STEBBS_PHYSICS_ENUM_FIELDS,
    coerce_nested_to_flat,
    fold_physics_spellings,
    fold_stebbs_public_key_aliases as fold_stebbs_public_key_aliases,
    refuse_unknown_code,
)
from .physics_net_radiation import (
    _SPARTACUS,
    RADIATION_PROCESSES,
    KdownSplitMethod,
    NetRadiationMethod,
)
from .physics_orthogonal import coerce_orthogonal_to_flat
from .physics_shared import _enum_description
from .physics_snow import SnowUse
from .physics_stebbs import (
    DEPRECATED_STEBBS_SWITCHES,
    REQUIRED_STEBBS_SWITCHES as REQUIRED_STEBBS_SWITCHES,
    InactiveSwitch as InactiveSwitch,
    RCMethod,
    SameAlbedoRoof,
    SameAlbedoWall,
    SameEmissivityRoof,
    SameEmissivityWall,
    SetpointMethod,
    StebbsMethod,
    StebbsPhysics,
    classify_inactive_stebbs_switch as classify_inactive_stebbs_switch,
)
from .physics_storage_heat import (
    _DEMANDED_WITH_IMPLICIT_EHC,
    _OHM_WITH_QF_OPTION,
    OHM_INC_QF_STORAGE_HEAT,
    STORAGE_PROCESSES,
    EHCStabilityControl,
    EHCSurfaceCoupling,
    OhmIncQf,
    StorageHeatMethod,
    _implicit_ehc_read_when,
)
from .physics_turbulence import (
    ENERGY_BALANCE_PROCESSES,
    TURBULENCE_PROCESSES,
    FAIMethod,
    HeatRoughnessMethod,
    MomentumRoughnessMethod,
    RSLLevel,
    RSLMethod,
    StabilityMethod,
)
from .physics_vegetation import VEGETATION_PROCESSES, GSModel, LAIMethod
from .physics_water import _OPEN_WATER, WATER_PROCESSES, SMDMethod, WaterUseMethod
from .provides_to import (
    Process,
    always_runs,
    demanded_for,
    goes_into,
    nothing,
    only,
    starts,
)
from .read_when import (
    any_surface_present,
    EHC_SURFACE_COUPLING,
    EMISSIONS,
    NET_RADIATION,
    OHM_INC_QF,
    ROUGHNESS_SUBLAYER,
    SNOW_USE,
    SPARTACUS_NET_RADIATION,
    STABILITY,
    STEBBS_ENABLED as STEBBS_ENABLED,
    STORAGE_HEAT,
    always,
    gt,
    is_in,
    land_cover_sfr,
    never,
    not_in,
    read_when,
)
from .type import (
    _EHC_ACTIVE_CONTEXT,
    _EHC_IMPLICIT_CONTEXT,
    _OHM_ACTIVE_CONTEXT,
    _STEBBS_ACTIVE_CONTEXT,
    DataModelBase,
    FlexibleRefValue,
    Reference,
    RefValue,
    _SchemeActiveGuard,
    _WeakConfigRef,
    df_from_col_items,
    df_from_cols,
    is_bool_scalar_or_wrapped,
    is_ohm_inc_qf_read,
    merge_df_state_col_items,
    normalise_inactive_stebbs_scalar,
    reject_bool_input,
    reject_null_value,
    resolve_ehc_coupling_code,
    resolve_stebbs_enabled_bool as resolve_stebbs_enabled_bool,
    resolve_stebbs_method_code,
    resolve_storage_heat_code,
    serialise_relaxed_ref_value,
)
from .value_use import ValueUse


def yaml_equivalent_of_default(dumper, data):
    """Convert enum values to YAML scalar integers.

    This function is used as a YAML representer for enum classes. It converts the enum value
    to a string and represents it as a YAML integer scalar.

    Args:
        dumper: The YAML dumper instance
        data: The enum value to be converted

    Returns:
        A YAML scalar node containing the integer value of the enum
    """
    return dumper.represent_scalar("tag:yaml.org,2002:int", str(data.value))


# Register YAML representers for all enums
for enum_class in [
    NetRadiationMethod,
    KdownSplitMethod,
    EmissionsMethod,
    StorageHeatMethod,
    MomentumRoughnessMethod,
    HeatRoughnessMethod,
    StabilityMethod,
    SMDMethod,
    WaterUseMethod,
    LAIMethod,
    RSLMethod,
    FAIMethod,
    RSLLevel,
    GSModel,
    StebbsMethod,
    RCMethod,
    SetpointMethod,
    SnowUse,
    OhmIncQf,
    EHCSurfaceCoupling,
    EHCStabilityControl,
    SameAlbedoWall,
    SameAlbedoRoof,
    SameEmissivityWall,
    SameEmissivityRoof,
]:
    yaml.add_representer(enum_class, yaml_equivalent_of_default)


# Required physics switches under ``model.physics`` and nested
# ``model.physics.stebbs`` that users must declare explicitly (Pydantic backs
# them with enum defaults, so validators check raw presence explicitly;
# ``stebbs.enabled`` defaults safely to False when omitted).
REQUIRED_PHYSICS_OPTIONS: tuple[str, ...] = (
    "net_radiation",
    "emissions",
    "storage_heat",
    "ohm_inc_qf",
    "roughness_length_momentum",
    "roughness_length_heat",
    "stability",
    "soil_moisture",
    "water_use",
    "roughness_sublayer",
    "frontal_area_index",
    "roughness_sublayer_level",
    "surface_conductance",
    "snow_use",
)

_MODEL_PHYSICS_INACTIVE_STASH: ContextVar[dict[str, Any] | None] = ContextVar(
    "_MODEL_PHYSICS_INACTIVE_STASH", default=None
)


@always_runs(
    Process(
        "input.configuration",
        "Reading and checking the configuration, sites and starting values",
        at=(
            "src/supy/data_model/core/config.py:SUEWSConfig",
            "src/suews_bridge/src/yaml_config.rs:apply_config_overrides",
            "src/suews_bridge/src/yaml_config.rs:apply_site_overrides",
            "src/suews_bridge/src/yaml_config.rs:apply_state_overrides",
        ),
        feeds=links_forcing.INPUT_CONFIGURATION_LINKS,
        outputs=links_outputs.INPUT_CONFIGURATION_OUTPUTS,
    ),
    Process(
        "input.forcing",
        "Reading the forcing and calculating the state of the air",
        at=(
            "src/supy/_load.py:load_SUEWS_Forcing_met_df_yaml",
            "src/suews_bridge/src/yaml_config.rs:read_forcing_timestamp_reference",
            "src/suews/src/suews_phys_atmmoiststab.f95:SUEWS_update_atmState",
        ),
        feeds=links_forcing.INPUT_FORCING_LINKS,
        outputs=links_outputs.INPUT_FORCING_OUTPUTS,
    ),
    Process(
        "output_files",
        "Output files and diagnostic messages",
        at=(
            "src/supy/_save.py:save_df_output",
            "src/supy/_save.py:relabel_output_timestamps",
            "src/suews/src/suews_ctrl_driver.f95:SUEWS_cal_Main",
        ),
        feeds=links_forcing.OUTPUT_FILES_LINKS,
    ),
    Process(
        "local_time",
        "Run period, time step, local time and type of day",
        at=(
            "src/suews/src/suews_util_time.f95:SUEWS_cal_DLS",
            "src/suews/src/suews_util_time.f95:SUEWS_cal_local_standard_timer",
            "src/supy/suews_sim.py:SUEWSSimulation",
            "src/suews_bridge/src/yaml_config.rs:read_run_config",
        ),
        feeds=links_forcing.LOCAL_TIME_LINKS,
        outputs=links_outputs.LOCAL_TIME_OUTPUTS,
    ),
    *RADIATION_PROCESSES,
    *STORAGE_PROCESSES,
    *ENERGY_BALANCE_PROCESSES,
    *EMISSIONS_PROCESSES,
    Process(
        "daily_weather",
        "Degree days, mean temperatures and rain of each day",
        at=(
            "src/suews/src/suews_phys_dailystate.f95:update_HDD",
            "src/suews/src/suews_phys_dailystate.f95:update_DailyState_Day",
        ),
        feeds=links_forcing.DAILY_WEATHER_LINKS,
        outputs=links_outputs.DAILY_WEATHER_OUTPUTS,
    ),
    *WATER_PROCESSES,
    *VEGETATION_PROCESSES,
    *TURBULENCE_PROCESSES,
)
@starts(control_ehc_initial_profile=[])
class ModelPhysics(DataModelBase):
    """
    Model physics configuration options.
    """

    model_config = ConfigDict(title="Physics Methods", validate_assignment=True)

    expects: ClassVar[tuple[Expect, ...]] = (
        # The roughness sublayer profile exists for two stability functions.
        Expect(
            STABILITY,
            "one of",
            ("CN98", "BH71"),
            when=read_when(is_in(ROUGHNESS_SUBLAYER, "HF08", "variable")),
            check="option_dependencies",
        ),
        # STEBBS calculates roofs and walls apart: only SPARTACUS does that too.
        *(
            Expect(
                option,
                "one of",
                choices,
                when=read_when(
                    is_in(STORAGE_HEAT, "stebbs"), is_in(EMISSIONS, "stebbs")
                ),
                check="option_dependencies",
            )
            for option, choices in (
                (NET_RADIATION, SPARTACUS_NET_RADIATION),
                (STEBBS_ENABLED, (True,)),
            )
        ),
        Expect(
            STORAGE_HEAT,
            "one of",
            ("stebbs",),
            when=read_when(is_in(EMISSIONS, "stebbs")),
            check="option_dependencies",
        ),
        # An observed storage heat flux says nothing about roofs and walls.
        Expect(
            STORAGE_HEAT,
            "one of",
            ("ohm", "ehc", "dyohm", "stebbs", "dyohm_building"),
            when=read_when(is_in(NET_RADIATION, *SPARTACUS_NET_RADIATION)),
            check="option_dependencies",
        ),
        # Most published coefficients were fitted to the net radiation alone.
        Expect(
            OHM_INC_QF,
            "one of",
            ("exclude",),
            when=read_when(is_in(STORAGE_HEAT, "ohm", "dyohm_building")),
            warns=True,
            check="option_dependencies",
        ),
    )

    _EHC_IMPLICIT_FIELDS: ClassVar[tuple[str, ...]] = (
        "control_ehc_stability",
        "control_ehc_initial_profile",
        "resistance_ehc_indoor_roof",
        "resistance_ehc_indoor_wall",
    )
    _EHC_ALL_FIELDS: ClassVar[tuple[str, ...]] = (
        "ehc_surface_coupling",
        *_EHC_IMPLICIT_FIELDS,
    )
    _SCHEME_GATED_PHYSICS_FIELDS: ClassVar[tuple[str, ...]] = (
        "ohm_inc_qf",
        *_EHC_ALL_FIELDS,
    )

    _parent_config_ref: _WeakConfigRef | None = PrivateAttr(default=None)
    _ohm_validation_active: bool = PrivateAttr(default=True)
    _ehc_validation_active: bool = PrivateAttr(default=True)
    _ehc_implicit_validation_active: bool = PrivateAttr(default=True)

    def _is_ohm_validation_active(self) -> bool:
        """Return True when ``ohm_inc_qf`` is strictly validated."""
        return is_ohm_inc_qf_read(resolve_storage_heat_code(self))

    def _is_ehc_validation_active(self) -> bool:
        """Return True when ``ehc_surface_coupling`` is strictly validated."""
        sh_code = resolve_storage_heat_code(self)
        return sh_code is None or sh_code == 5

    def _is_ehc_implicit_validation_active(self) -> bool:
        """Return True when implicit-EHC-only controls/resistances are strictly validated."""
        sh_code = resolve_storage_heat_code(self)
        if sh_code is not None and sh_code != 5:
            return False
        coupling = resolve_ehc_coupling_code(self)
        return coupling is None or coupling != 0

    def _is_physics_field_active(self, field_name: str) -> bool:
        if field_name == "ohm_inc_qf":
            return self._is_ohm_validation_active()
        if field_name == "ehc_surface_coupling":
            return self._is_ehc_validation_active()
        if field_name in type(self)._EHC_IMPLICIT_FIELDS:
            return self._is_ehc_implicit_validation_active()
        return True

    def _make_physics_field_guard(self, field_name: str) -> _SchemeActiveGuard:
        parent_ref = getattr(self, "_parent_config_ref", None)
        parent_cfg = parent_ref.get() if parent_ref is not None else None
        if field_name == "ohm_inc_qf":
            return _SchemeActiveGuard(
                "ohm",
                active=self._is_ohm_validation_active(),
                config=parent_cfg,
                owner=self,
            )
        if field_name == "ehc_surface_coupling":
            return _SchemeActiveGuard(
                "ehc",
                active=self._is_ehc_validation_active(),
                config=parent_cfg,
                owner=self,
            )
        return _SchemeActiveGuard(
            "ehc_implicit",
            active=self._is_ehc_implicit_validation_active(),
            config=parent_cfg,
            owner=self,
        )

    def _sync_physics_validation_state(
        self,
        *,
        ohm_active: bool | None = None,
        ehc_active: bool | None = None,
        ehc_implicit_active: bool | None = None,
        config: Any | None = None,
    ) -> None:
        """Synchronise cached OHM/EHC activation state, owner weakref, and RefValue guards."""
        if config is not None:
            object.__setattr__(self, "_parent_config_ref", _WeakConfigRef(config))
        if ohm_active is not None:
            object.__setattr__(self, "_ohm_validation_active", ohm_active)
        if ehc_active is not None:
            object.__setattr__(self, "_ehc_validation_active", ehc_active)
        if ehc_implicit_active is not None:
            object.__setattr__(
                self, "_ehc_implicit_validation_active", ehc_implicit_active
            )
        for field_name in type(self)._SCHEME_GATED_PHYSICS_FIELDS:
            current = getattr(self, field_name, None)
            if isinstance(current, RefValue):
                expected_kind = type(self)._non_optional_ref_fields.get(
                    field_name, "value"
                )
                current._bind_non_optional(
                    field_name,
                    expected_kind,
                    guard=self._make_physics_field_guard(field_name),
                )

    @classmethod
    def _is_valid_active_physics_field(cls, field_name: str, value: Any) -> bool:
        """Return True iff *value* satisfies strict active validation for *field_name*."""
        if value is None:
            return False
        if isinstance(value, RefValue) and value.value is None:
            return False
        if (
            isinstance(value, Mapping)
            and "value" in value
            and value["value"] is None
        ):
            return False
        # Detach RefValue wrappers before probing standalone validation so
        # inherited RefValue binding never strips the live wrapper's scheme guard.
        probe_value = (
            {"value": value.value, "ref": value.ref}
            if isinstance(value, RefValue)
            else value
        )
        tok_ohm = _OHM_ACTIVE_CONTEXT.set(None)
        tok_ehc = _EHC_ACTIVE_CONTEXT.set(None)
        tok_imp = _EHC_IMPLICIT_CONTEXT.set(None)
        try:
            cls.model_validate({field_name: probe_value})
            return True
        except ValueError:
            return False
        finally:
            _EHC_IMPLICIT_CONTEXT.reset(tok_imp)
            _EHC_ACTIVE_CONTEXT.reset(tok_ehc)
            _OHM_ACTIVE_CONTEXT.reset(tok_ohm)

    @classmethod
    def _normalise_inactive_physics_field(
        cls, field_name: str, value: Any
    ) -> tuple[bool, Any]:
        """Normalise an inactive OHM/EHC physics field without enforcing active bounds."""
        if field_name == "control_ehc_initial_profile":
            # Boolean values are natively valid for this control flag.
            if isinstance(value, bool):
                return (True, value)
            if isinstance(value, RefValue) and isinstance(value.value, bool):
                return (True, RefValue[bool](value=value.value, ref=value.ref))
            if (
                isinstance(value, Mapping)
                and "value" in value
                and set(value.keys()) <= {"value", "ref"}
                and isinstance(value["value"], bool)
            ):
                ref_raw = value.get("ref")
                if ref_raw is not None and not isinstance(
                    ref_raw, (Mapping, Reference)
                ):
                    return (False, value)
                ref_obj = (
                    Reference.model_validate(ref_raw, extra="forbid")
                    if isinstance(ref_raw, Mapping)
                    else ref_raw
                )
                return (True, RefValue[bool](value=value["value"], ref=ref_obj))
            return normalise_inactive_stebbs_scalar(
                value, allow_null=True, allow_string=True, int_preferred=False
            )
        if is_bool_scalar_or_wrapped(value):
            raise ValueError(
                f"model.physics.{field_name} cannot be a boolean, got {value!r}"
            )
        return normalise_inactive_stebbs_scalar(
            value,
            allow_null=True,
            allow_string=True,
            int_preferred=(
                field_name
                in ("ohm_inc_qf", "ehc_surface_coupling", "control_ehc_stability")
            ),
        )

    @model_validator(mode="before")
    @classmethod
    def _rename_physics_fields(cls, values):
        _MODEL_PHYSICS_INACTIVE_STASH.set(None)
        if isinstance(values, dict):
            # One sequence, shared with the validator's entry scan (gh#2671).
            values = fold_physics_spellings(values, cls.__name__)

            # Relax inactive OHM/EHC fields inside SUEWSConfig.
            ohm_ctx = _OHM_ACTIVE_CONTEXT.get()
            ehc_ctx = _EHC_ACTIVE_CONTEXT.get()
            ehc_imp_ctx = _EHC_IMPLICIT_CONTEXT.get()
            if ohm_ctx is False or ehc_ctx is False or ehc_imp_ctx is False:
                inactive_fields: set[str] = set()
                if ohm_ctx is False:
                    inactive_fields.add("ohm_inc_qf")
                if ehc_ctx is False:
                    inactive_fields.update(cls._EHC_ALL_FIELDS)
                elif ehc_imp_ctx is False:
                    inactive_fields.update(cls._EHC_IMPLICIT_FIELDS)
                stashed: dict[str, Any] = {}
                stripped: dict[str, Any] = {}
                for key, val in values.items():
                    if key in inactive_fields:
                        if cls._is_valid_active_physics_field(key, val):
                            stripped[key] = val
                            continue
                        ok, normalised = cls._normalise_inactive_physics_field(key, val)
                        if ok:
                            stashed[key] = normalised
                            continue
                    stripped[key] = val
                if stashed:
                    _MODEL_PHYSICS_INACTIVE_STASH.set(stashed)
                    values = stripped
        return values

    @model_validator(mode="after")
    def _restore_inactive_scheme_switches(self) -> "ModelPhysics":
        """Restore stashed inactive OHM/EHC values and sync live activation flags."""
        stashed = _MODEL_PHYSICS_INACTIVE_STASH.get()
        if stashed:
            _MODEL_PHYSICS_INACTIVE_STASH.set(None)
            for field_name, norm_val in stashed.items():
                object.__setattr__(self, field_name, norm_val)
                self.model_fields_set.add(field_name)
        ohm_ctx = _OHM_ACTIVE_CONTEXT.get()
        ehc_ctx = _EHC_ACTIVE_CONTEXT.get()
        ehc_imp_ctx = _EHC_IMPLICIT_CONTEXT.get()
        if ohm_ctx is not None or ehc_ctx is not None or ehc_imp_ctx is not None:
            self._sync_physics_validation_state(
                ohm_active=(True if ohm_ctx is None else bool(ohm_ctx)),
                ehc_active=(True if ehc_ctx is None else bool(ehc_ctx)),
                ehc_implicit_active=(
                    True if ehc_imp_ctx is None else bool(ehc_imp_ctx)
                ),
            )
        return self

    @field_validator(*MODEL_PHYSICS_ENUM_FIELDS, mode="before")
    @classmethod
    def _coerce_nested_physics(cls, value, info):
        # Widens accepted input before FlexibleRefValue resolves:
        # orthogonal physics tokens, family tags, and human-readable names
        # collapse to the flat `{value: N}` canonical shape.
        value = coerce_orthogonal_to_flat(info.field_name, value)
        value = coerce_nested_to_flat(info.field_name, value)
        refuse_unknown_code(info.field_name, value)
        return value

    @field_validator("storage_heat", mode="after")
    @classmethod
    def _reject_estm(cls, value):
        # gh#1785: ESTM reads a 13-column surface-temperature input
        # (Ts5mindata_ir, the legacy _ESTM_Ts_data.txt) that the YAML surface
        # never carried, so the kernel read past a zero-length array and took
        # the Python process down with a segfault. Refuse the option here, on
        # validated construction and direct field assignment, where it can be
        # reported; model_construct and model_copy(update=...) bypass validators
        # by design.
        inner = value.value if isinstance(value, RefValue) else value
        if getattr(inner, "value", inner) == StorageHeatMethod.ESTM.value:
            raise ValueError(
                "storage_heat=4 (ESTM) is not available: its surface-temperature "
                "input (Ts5mindata_ir) has no YAML or forcing path. Use ehc "
                "or dyohm instead."
            )
        return value

    @field_validator("storage_heat", mode="after")
    @classmethod
    def _reject_anohm(cls, value):
        """Refuse the retired AnOHM storage-heat method (gh#2907).

        What the rule says: storage-heat method 3 (AnOHM) has been retired,
        so a configuration that selects it is refused, and the message names
        the methods to use instead. When it applies: always.

        The code stays a recognised option value (as ESTM's 4 does) so that
        an old configuration gets this message rather than an unknown-value
        error; the kernel no longer has an AnOHM branch and stops with error
        106 if a caller bypasses validation. Not catalogued: like
        ``_reject_estm`` it is a field validator, so it fires on validated
        construction and direct assignment, before any catalogue rule runs.
        """
        inner = value.value if isinstance(value, RefValue) else value
        if getattr(inner, "value", inner) == StorageHeatMethod.ANOHM.value:
            raise ValueError(
                "storage_heat=3 (AnOHM) has been retired and is no longer "
                "available (gh#2907). Use ohm, ehc or dyohm instead."
            )
        return value

    @field_validator("stability", mode="after")
    @classmethod
    def _reject_reserved_stability(cls, value):
        # gh#1783: codes 0 and 1 are reserved placeholders with no stability
        # function behind them, so the kernel's psi/phi functions return an
        # undefined result and the roughness-sublayer profile yields NaN
        # near-surface diagnostics without any warning. Refuse them on
        # validated construction and direct field assignment, as for ESTM.
        inner = value.value if isinstance(value, RefValue) else value
        code = getattr(inner, "value", inner)
        if code in {StabilityMethod.NOT_USED.value, StabilityMethod.NOT_USED2.value}:
            raise ValueError(
                f"stability={code} is a reserved code with no stability-function "
                "implementation. Use CN98 (Campbell & Norman, recommended), "
                "hoegstrom or BH71 (Businger-Hoegstrom)."
            )
        return value

    @field_validator("roughness_length_momentum", mode="after")
    @classmethod
    def _reject_unsupported_momentum_roughness(cls, value):
        # gh#2105: code 5 (ALTERNATIVE) has no formulation in
        # SUEWS_cal_RoughnessParameters, leaving z0m_zh and zdm_zh unassigned
        # in the kernel. Refuse it on validated construction and direct field
        # assignment, as for ESTM and reserved stability codes.
        inner = value.value if isinstance(value, RefValue) else value
        code = getattr(inner, "value", inner)
        if code == MomentumRoughnessMethod.ALTERNATIVE.value:
            raise ValueError(
                "roughness_length_momentum=5 (ALTERNATIVE) is not available: "
                "no momentum roughness-length formulation is implemented for it. "
                "Use fixed, variable (Grimmond & Oke 1999), macdonald "
                "(MacDonald et al. 1998) or lambdap_dependent (Grimmond & Oke "
                "1999)."
            )
        return value

    net_radiation: FlexibleRefValue(NetRadiationMethod) = Field(
        default=NetRadiationMethod.LDOWN_AIR,
        description=_enum_description(NetRadiationMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["snow_use"],
            "provides_to": ["storage_heat", goes_into("net_radiation")],
            "note": "The ``spartacus`` options activate SPARTACUS-Surface and provide facet radiation required by ``storage_heat: stebbs``; ``storage_heat: ehc`` uses it to resolve roof and wall facets and otherwise lumps all land covers into one plan-area slab.",
        },
    )
    kdown_split_method: FlexibleRefValue(KdownSplitMethod) = Field(
        default=KdownSplitMethod.PEREZ,
        description=_enum_description(KdownSplitMethod),
        json_schema_extra={
            "unit": None,
            "depends_on": ["net_radiation"],
            "provides_to": [
                goes_into("net_radiation.spartacus", outputs=links_outputs.SW_DIRECT),
                demanded_for("input.configuration"),
            ],
            "note": "Use kdown_split_method.constant.sw_dn_direct_frac when selecting the constant split.",
        },
    )
    sw_dn_direct_frac: FlexibleRefValue(float) = Field(
        default=0.5,
        description=(
            "Direct-horizontal fraction of global shortwave radiation used by "
            "the constant direct/diffuse split."
        ),
        ge=0.0,
        le=1.0,
        json_schema_extra={
            "unit": "1",
            "depends_on": ["kdown_split_method"],
            "display_name": "Sw Dn Direct Frac",
            "internal_only": True,
            # The other methods never fall back on it, though the bridge asks for
            # it under all but Reindl.
            "provides_to": [
                goes_into(
                    "net_radiation.spartacus",
                    when=read_when(is_in(".kdown_split_method", "constant")),
                    outputs=links_outputs.SW_DIRECT,
                ),
                demanded_for(
                    "input.configuration",
                    when=read_when([
                        _SPARTACUS,
                        not_in(".kdown_split_method", "reindl"),
                    ]),
                ),
            ],
        },
    )
    emissions: FlexibleRefValue(EmissionsMethod) = Field(
        default=EmissionsMethod.J11,
        description=_enum_description(EmissionsMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [
                goes_into("storage_heat.ohm", when=_OHM_WITH_QF_OPTION),
                "energy_balance",
                goes_into("anthropogenic_heat"),
            ],
            "note": "Determines anthropogenic heat flux (QF) used by the energy balance and OHM QF-inclusion switch.",
        },
    )
    storage_heat: FlexibleRefValue(StorageHeatMethod) = Field(
        default=StorageHeatMethod.OHM_WITHOUT_QF,
        description=_enum_description(StorageHeatMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "depends_on": ["net_radiation", "ohm_inc_qf", "snow_use", "stebbs"],
            # Beside the scheme itself: which surface temperature radiates, and how
            # open water evaporates and the resistance settles with implicit EHC.
            "provides_to": [
                "energy_balance",
                goes_into("net_radiation"),
                goes_into("evaporation", when=read_when([*_OPEN_WATER])),
                goes_into("stability"),
            ],
            "note": (
                "``ehc`` uses all five material layers for its conducting roof, "
                "wall, and solid non-building land-cover facets. ``dyohm`` "
                "uses only the outermost material layer of each SUEWS land-cover "
                "surface, including land_cover.bldgs for buildings. "
                "``stebbs`` uses STEBBS for building storage heat and temperatures, "
                "does not use land_cover.bldgs material layers, and applies DyOHM "
                "to non-building surfaces; it requires SPARTACUS-Surface net "
                "radiation (``spartacus``). ``dyohm_building`` applies DyOHM only to "
                "the building surface; ``ohm_inc_qf`` acts on the other surfaces."
            ),
        },
    )
    ohm_inc_qf: FlexibleRefValue(OhmIncQf) = Field(
        default=OhmIncQf.EXCLUDE,
        description=_enum_description(OhmIncQf),
        json_schema_extra={
            "authored_when": read_when(is_in(STORAGE_HEAT, *OHM_INC_QF_STORAGE_HEAT)),
            "unit": None,
            "read_when": read_when(is_in(STORAGE_HEAT, *OHM_INC_QF_STORAGE_HEAT)),
            "depends_on": ["emissions"],
            "provides_to": [
                goes_into("storage_heat", when=_OHM_WITH_QF_OPTION),
                goes_into("storage_heat.ohm", when=_OHM_WITH_QF_OPTION),
            ],
            "note": "Controls whether QF from emissions is added to Q* in OHM-based storage heat calculations.",
        },
    )
    ehc_surface_coupling: FlexibleRefValue(EHCSurfaceCoupling) = Field(
        default=EHCSurfaceCoupling.IMPLICIT,
        description=_enum_description(EHCSurfaceCoupling),
        json_schema_extra={
            "unit": None,
            "read_when": read_when(is_in(STORAGE_HEAT, "ehc")),
            "provides_to": [
                goes_into("storage_heat.ehc"),
                goes_into(
                    "evaporation",
                    when=read_when([is_in(STORAGE_HEAT, "ehc"), *_OPEN_WATER]),
                ),
                goes_into(
                    "stability",
                    when=read_when(is_in(STORAGE_HEAT, "ehc")),
                ),
            ],
            "note": "Only used with ``storage_heat: ehc``. ``implicit`` is the default; "
            "select ``explicit`` to retain the legacy surface coupling and boundary treatment.",
        },
    )
    control_ehc_stability: FlexibleRefValue(EHCStabilityControl) = Field(
        default=EHCStabilityControl.OFF,
        description=_enum_description(EHCStabilityControl),
        json_schema_extra={
            "unit": None,
            "read_when": _implicit_ehc_read_when(),
            "provides_to": [goes_into("storage_heat.ehc.implicit")],
            "note": "Implicit EHC only. A repaired solution must pass an undamped verification pass. "
            "The heat ledger, stability functions and convergence tolerances are unchanged.",
        },
    )
    control_ehc_initial_profile: FlexibleRefValue(bool) = Field(
        default=True,
        description=(
            "Initialise implicit EHC roof and wall layer temperatures at cell centres "
            "on a steady conduction profile between the first-step outdoor air and "
            "indoor temperatures, linear in cumulative material resistance including "
            "the indoor surface resistance. Only at a fresh configuration start; "
            "saved model states are preserved. Ignored by explicit coupling and "
            "by the shared plan-area slab, which has no separate envelope columns."
        ),
        json_schema_extra={
            "unit": None,
            "read_when": _implicit_ehc_read_when(),
            "provides_to": [
                goes_into("storage_heat.ehc.implicit", when=read_when(_SPARTACUS)),
                _DEMANDED_WITH_IMPLICIT_EHC,
            ],
        },
    )
    resistance_ehc_indoor_roof: FlexibleRefValue(float) = Field(
        default=0.10,
        ge=0.0,
        description=(
            "Indoor surface resistance for implicit EHC roofs and the building "
            "branch of the shared plan-area slab. Added in series to the innermost "
            "half-cell resistance. ISO 6946:2017 Table 7, upward heat flow: "
            "0.10 m2 K W-1 (h_in = 10 W m-2 K-1). Zero recovers the bare "
            "Dirichlet boundary; explicit coupling ignores this value."
        ),
        json_schema_extra={
            "unit": "m2 K W-1",
            "read_when": _implicit_ehc_read_when(),
            "provides_to": [
                # The roof layers, or the building part of the shared slab.
                goes_into(
                    "storage_heat.ehc.implicit",
                    when=read_when(_SPARTACUS, gt(land_cover_sfr("bldgs"), 0.0)),
                ),
                _DEMANDED_WITH_IMPLICIT_EHC,
            ],
        },
    )
    resistance_ehc_indoor_wall: FlexibleRefValue(float) = Field(
        default=0.13,
        ge=0.0,
        description=(
            "Indoor surface resistance for implicit EHC walls, in series with the "
            "innermost half-cell resistance. ISO 6946:2017 Table 7, horizontal "
            "heat flow: 0.13 m2 K W-1 (h_in = 1/0.13, approximately "
            "7.7 W m-2 K-1). Zero recovers the bare Dirichlet boundary; "
            "explicit coupling ignores this value."
        ),
        json_schema_extra={
            "unit": "m2 K W-1",
            "read_when": _implicit_ehc_read_when(),
            "provides_to": [
                goes_into("storage_heat.ehc.implicit", when=read_when(_SPARTACUS)),
                _DEMANDED_WITH_IMPLICIT_EHC,
            ],
        },
    )

    @field_validator(
        "resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall", mode="before"
    )
    @classmethod
    def _reject_bool_ehc_resistance(cls, value, info):
        """Refuse booleans, which Pydantic would coerce to float resistances."""
        return reject_bool_input(value, f"model.physics.{info.field_name}")

    @field_validator("resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall")
    @classmethod
    def _finite_ehc_resistance(cls, value):
        inner = value.value if isinstance(value, RefValue) else value
        if not np.isfinite(inner):
            raise ValueError("EHC indoor surface resistance must be finite")
        return value

    @field_serializer(
        "ohm_inc_qf",
        "ehc_surface_coupling",
        "control_ehc_stability",
        "control_ehc_initial_profile",
        "resistance_ehc_indoor_roof",
        "resistance_ehc_indoor_wall",
        mode="wrap",
    )
    def _serialise_scheme_gated_physics_field(
        self, value: Any, handler: Any, info: SerializationInfo
    ) -> Any:
        field_name = info.field_name
        if field_name == "control_ehc_initial_profile":
            if isinstance(value, bool) or (
                isinstance(value, RefValue) and isinstance(value.value, bool)
            ):
                return handler(value)
            return serialise_relaxed_ref_value(
                value, handler, info, expected_scalar_types=(bool,)
            )
        expected_map: dict[str, tuple[type, ...]] = {
            "ohm_inc_qf": (OhmIncQf,),
            "ehc_surface_coupling": (EHCSurfaceCoupling,),
            "control_ehc_stability": (EHCStabilityControl,),
            "resistance_ehc_indoor_roof": (int, float),
            "resistance_ehc_indoor_wall": (int, float),
        }
        return serialise_relaxed_ref_value(
            value, handler, info, expected_scalar_types=expected_map[field_name]
        )

    @model_serializer(mode="wrap")
    def _serialise_model_physics(
        self, handler: Any, info: SerializationInfo
    ) -> Any:
        """Omit inactive relaxed/null OHM and EHC fields on engine export (``round_trip=False``)."""
        dumped = handler(self)
        if info.round_trip or not isinstance(dumped, dict):
            return dumped
        for field_name in type(self)._SCHEME_GATED_PHYSICS_FIELDS:
            if field_name not in dumped or self._is_physics_field_active(field_name):
                continue
            raw = getattr(self, field_name, None)
            if not type(self)._is_valid_active_physics_field(field_name, raw):
                dumped.pop(field_name, None)
        return dumped

    def _refresh_physics_validation_state(self) -> None:
        """Recompute cached OHM/EHC activation flags from current selector fields."""
        sh_code = resolve_storage_heat_code(self)
        coupling = resolve_ehc_coupling_code(self)
        self._sync_physics_validation_state(
            ohm_active=is_ohm_inc_qf_read(sh_code),
            ehc_active=(sh_code is None or sh_code == 5),
            ehc_implicit_active=(
                (sh_code is None or sh_code == 5)
                and (coupling is None or coupling != 0)
            ),
        )

    def __setattr__(self, name: str, value: Any) -> None:
        if name in type(self)._SCHEME_GATED_PHYSICS_FIELDS:
            if not self._is_physics_field_active(name):
                if not type(self)._is_valid_active_physics_field(name, value):
                    ok, normalised = type(self)._normalise_inactive_physics_field(
                        name, value
                    )
                    if ok:
                        if isinstance(normalised, RefValue):
                            expected_kind = type(self)._non_optional_ref_fields.get(
                                name, "value"
                            )
                            normalised._bind_non_optional(
                                name,
                                expected_kind,
                                guard=self._make_physics_field_guard(name),
                            )
                        object.__setattr__(self, name, normalised)
                        self.model_fields_set.add(name)
                        if name == "ehc_surface_coupling":
                            self._refresh_physics_validation_state()
                        return
            super().__setattr__(name, value)
            bound = getattr(self, name, None)
            if isinstance(bound, RefValue):
                expected_kind = type(self)._non_optional_ref_fields.get(name, "value")
                bound._bind_non_optional(
                    name, expected_kind, guard=self._make_physics_field_guard(name)
                )
            if name == "ehc_surface_coupling":
                self._refresh_physics_validation_state()
            return
        super().__setattr__(name, value)
        if name == "storage_heat":
            self._refresh_physics_validation_state()

    def validate_non_null_ref_values(self, _path: str = "") -> None:
        """Skip non-null RefValue enforcement on inactive OHM/EHC physics fields."""
        non_opt = type(self)._non_optional_ref_fields
        for field_name in type(self).model_fields:
            val = getattr(self, field_name, None)
            field_path = f"{_path}.{field_name}" if _path else field_name
            if (
                field_name in type(self)._SCHEME_GATED_PHYSICS_FIELDS
                and not self._is_physics_field_active(field_name)
            ):
                continue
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
            if isinstance(val, DataModelBase):
                val.validate_non_null_ref_values(field_path)
    roughness_length_momentum: FlexibleRefValue(MomentumRoughnessMethod) = Field(
        default=MomentumRoughnessMethod.VARIABLE,
        description=_enum_description(MomentumRoughnessMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [
                "roughness_length_heat",
                "stability",
                goes_into("roughness", outputs=links_outputs.ROUGHNESS),
            ],
            "note": "Calculates momentum roughness length (z0m), which feeds heat roughness length and stability corrections.",
        },
    )
    roughness_length_heat: FlexibleRefValue(HeatRoughnessMethod) = Field(
        default=HeatRoughnessMethod.KAWAI,
        description=_enum_description(HeatRoughnessMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["roughness_length_momentum"],
            "provides_to": ["stability", goes_into("roughness_length_heat")],
            "note": "Calculates heat roughness length (z0h) from z0m for stability corrections.",
        },
    )
    stability: FlexibleRefValue(StabilityMethod) = Field(
        default=StabilityMethod.CAMPBELL_NORMAN,
        description=_enum_description(StabilityMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [
                "roughness_sublayer",
                goes_into("stability"),
            ],
            "note": "Provides stability correction functions used by roughness-length and roughness_sublayer calculations.",
        },
    )
    soil_moisture: FlexibleRefValue(SMDMethod) = Field(
        default=SMDMethod.MODELLED,
        description=_enum_description(SMDMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [
                goes_into("soil_moisture", outputs=links_outputs.SOIL_EXCHANGE),
                goes_into("surface_conductance"),
            ],
        },
    )
    water_use: FlexibleRefValue(WaterUseMethod) = Field(
        default=WaterUseMethod.MODELLED,
        description=_enum_description(WaterUseMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [goes_into("water_use")],
        },
    )
    laimethod: FlexibleRefValue(LAIMethod) = Field(
        default=LAIMethod.MODELLED,
        description=_enum_description(LAIMethod),
        json_schema_extra={
            "unit": None,
            "provides_to": [goes_into("leaf_area")],
            "note": "Select observed to prescribe LAI from the lai column of the meteorological forcing.",
        },
    )
    # Emitted under the fused key the Rust bridge reads
    # (``model.physics.evapmethod``) so the bridge needs no fallback of its
    # own (gh#1991). The option left the user surface in v2023; the field is
    # internal and keeps the value every run has used since.
    evapmethod: FlexibleRefValue(int) = Field(
        default=2,
        description=(
            "Evaporation scheme for wet surfaces: 1 = Rutter, 2 = Shuttleworth "
            "(1978). Fixed at 2 for normal use; not a user option since v2023."
        ),
        ge=1,
        le=2,
        json_schema_extra={
            "unit": None,
            "internal_only": True,
            "provides_to": [
                goes_into("evaporation"),
                # The open water surface evaporates as its temperature is solved.
                goes_into(
                    "storage_heat.ehc.implicit",
                    when=read_when([_SPARTACUS, *_OPEN_WATER]),
                ),
            ],
        },
    )
    roughness_sublayer: FlexibleRefValue(RSLMethod) = Field(
        default=RSLMethod.VARIABLE,
        description=_enum_description(RSLMethod),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["stability"],
            "provides_to": [
                "roughness_sublayer_level",
                goes_into("roughness_sublayer"),
            ],
            "note": "Determines how near-surface values (2m temp, 10m wind) are calculated from forcing data",
        },
    )
    frontal_area_index: FlexibleRefValue(FAIMethod) = Field(
        default=FAIMethod.OBSERVED,
        description=_enum_description(FAIMethod),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [
                goes_into(
                    "roughness",
                    when=any_surface_present("bldgs", "evetr", "dectr"),
                    outputs=links_outputs.FRONTAL_AREA,
                ),
                demanded_for("input.configuration"),
            ],
        },
    )
    roughness_sublayer_level: FlexibleRefValue(RSLLevel) = Field(
        default=RSLLevel.NONE,
        description=_enum_description(RSLLevel),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["roughness_sublayer"],
            "provides_to": [
                "surface_conductance",
                goes_into("roughness_sublayer_level"),
            ],
            "note": "Selects the air temperature (forcing, diagnosed T2, or level-10 profile temperature) passed to the daily state, anthropogenic heat, surface conductance and biogenic CO2 calculations",
        },
    )
    surface_conductance: FlexibleRefValue(GSModel) = Field(
        default=GSModel.WARD,
        description=_enum_description(GSModel),
        json_schema_extra={"authored_when": always(),
            "unit": None,
            "depends_on": ["roughness_sublayer_level"],
            "provides_to": [goes_into("surface_conductance")],
            "note": "Stomatal conductance model influenced by roughness_sublayer_level adjustments",
        },
    )
    snow_use: FlexibleRefValue(SnowUse) = Field(
        default=SnowUse.DISABLED,
        description=_enum_description(SnowUse),
        json_schema_extra={
            "authored_when": always(),
            "unit": None,
            "provides_to": [
                "net_radiation",
                "storage_heat",
                "roughness_sublayer_level",
                goes_into("lumps"),
                goes_into("surface_water"),
                goes_into("stability"),
                # Text files leave the snow results out without snow.
                goes_into("output_files"),
            ],
            "note": "Controls snow processes that affect radiation dispatch, storage heat, and near-surface conductance adjustments.",
        },
    )
    stebbs: StebbsPhysics = Field(
        default_factory=StebbsPhysics,
        description=(
            "STEBBS physics switches: master toggle (enabled + parameters), "
            "capacitance method, setpoint method, and the "
            "same-albedo / same-emissivity wall/roof switches."
        ),
        json_schema_extra={
            "depends_on": ["storage_heat"],
            "provides_to": ["stebbs"],
            "note": "With ``storage_heat: stebbs``, this block enables and parameterises the STEBBS contribution to storage heat.",
        },
    )

    ref: Optional[Reference] = None

    # We then need to set to 0 (or None) all the CO2-related parameters or rules
    # in the code and return them accordingly in the yml file.

    # (Python field name, DataFrame column name for Fortran bridge)
    # DataFrame columns keep the legacy fused spellings -- derived from
    # ``field_names.bridge_columns("ModelPhysics")`` so no rename table is copied here.
    _DF_STATE_FIELDS: ClassVar[tuple[str, ...]] = (
        "net_radiation",
        "kdown_split_method",
        "emissions",
        "storage_heat",
        "ohm_inc_qf",
        "ehc_surface_coupling",
        "control_ehc_stability",
        "control_ehc_initial_profile",
        "roughness_length_momentum",
        "roughness_length_heat",
        "stability",
        "soil_moisture",
        "water_use",
        "laimethod",
        "roughness_sublayer",
        "frontal_area_index",
        "roughness_sublayer_level",
        "surface_conductance",
        "snow_use",
    )
    _STEBBS_DF_STATE_FIELDS: ClassVar[tuple[str, ...]] = (
        "capacitance",
        "setpoint",
        "same_albedo_wall",
        "same_albedo_roof",
        "same_emissivity_wall",
        "same_emissivity_roof",
    )

    @classmethod
    def _field_col_pairs(cls) -> tuple[tuple[str, str], ...]:

        col_by_field = bridge_columns("ModelPhysics")
        return tuple((f, col_by_field.get(f, f)) for f in cls._DF_STATE_FIELDS)

    @classmethod
    def _stebbs_field_col_pairs(cls) -> tuple[tuple[str, str], ...]:

        col_by_field = folded_bridge_columns("ModelPhysics", "stebbs")
        return tuple((f, col_by_field.get(f, f)) for f in cls._STEBBS_DF_STATE_FIELDS)

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        for field_name, col_name in self._field_col_pairs():
            value = getattr(self, field_name)
            val = value.value if isinstance(value, RefValue) else value
            if (
                field_name in type(self)._SCHEME_GATED_PHYSICS_FIELDS
                and not self._is_physics_field_active(field_name)
            ):
                if (
                    val is None
                    or isinstance(val, str)
                    or (isinstance(val, float) and not val.is_integer())
                ):
                    cols[(col_name, "0")] = val
                else:
                    cols[(col_name, "0")] = int(val)
            else:
                cols[(col_name, "0")] = int(val)

        for field_name in ("resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall"):
            value = getattr(self, field_name)
            val = value.value if isinstance(value, RefValue) else value
            if not self._is_ehc_implicit_validation_active() and (
                val is None or isinstance(val, str)
            ):
                cols[(field_name, "0")] = val
            else:
                cols[(field_name, "0")] = float(val)

        direct_fraction = self.sw_dn_direct_frac
        direct_fraction = (
            direct_fraction.value
            if isinstance(direct_fraction, RefValue)
            else direct_fraction
        )
        cols[("sw_dn_direct_frac", "0")] = float(direct_fraction)

        stebbs_col = bridge_columns("ModelPhysics")["stebbs"]
        stebbs = self.stebbs
        stebbs_code = resolve_stebbs_method_code(self)
        if stebbs_code is None:
            raise ValueError(
                "Invalid STEBBS master switch (model.physics.stebbs.enabled)"
            )
        stebbs_enabled = stebbs_code != 0
        cols[(stebbs_col, "0")] = stebbs_code

        if stebbs_enabled:
            tok = _STEBBS_ACTIVE_CONTEXT.set(True)
            try:
                stebbs_payload = {}
                for field_name in StebbsPhysics.model_fields:
                    raw = getattr(stebbs, field_name)
                    if isinstance(raw, RefValue):
                        entry: dict[str, Any] = {"value": raw.value}
                        if raw.ref is not None:
                            entry["ref"] = raw.ref
                        stebbs_payload[field_name] = entry
                    else:
                        stebbs_payload[field_name] = raw
                validated_stebbs = StebbsPhysics.model_validate(stebbs_payload)
            except ValueError as exc:
                raise ValueError(f"Invalid active model.physics.stebbs: {exc}") from exc
            finally:
                _STEBBS_ACTIVE_CONTEXT.reset(tok)
            for member_name, col_name in self._stebbs_field_col_pairs():
                value = getattr(validated_stebbs, member_name)
                val = value.value if isinstance(value, RefValue) else value
                if val is None and member_name in DEPRECATED_STEBBS_SWITCHES:
                    cols[(col_name, "0")] = None
                else:
                    cols[(col_name, "0")] = int(val)
        else:
            for member_name, col_name in self._stebbs_field_col_pairs():
                value = getattr(stebbs, member_name)
                val = value.value if isinstance(value, RefValue) else value
                if (
                    val is None
                    or isinstance(val, str)
                    or (isinstance(val, float) and not val.is_integer())
                ):
                    cols[(col_name, "0")] = val
                else:
                    cols[(col_name, "0")] = int(val)

        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert model physics properties to DataFrame state format."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "ModelPhysics":
        """
        Reconstruct ModelPhysics from a DataFrame state format.

        Args:
            df: DataFrame containing model physics properties
            grid_id: Grid ID for the DataFrame index

        Returns:
            ModelPhysics: Instance of ModelPhysics
        """
        properties: dict = {}

        # (DataFrame column name, canonical field name) pairs derived from the
        # ledger bridge column view. The DataFrame keeps the legacy fused column
        # spellings for the Fortran bridge; the constructor is fed canonical
        # field names.

        col_by_field = bridge_columns("ModelPhysics")
        required_fields = (
            "net_radiation",
            "emissions",
            "storage_heat",
            "ohm_inc_qf",
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "water_use",
            "roughness_sublayer",
            "frontal_area_index",
            "roughness_sublayer_level",
            "surface_conductance",
            "snow_use",
        )
        required_attrs = [(col_by_field.get(f, f), f) for f in required_fields]

        # New options: optional in legacy DataFrames, default if missing.
        # Keyed by (column name, field name) as above.
        optional_new_attrs_with_defaults = {
            ("laimethod", "laimethod"): LAIMethod.MODELLED,
            ("kdown_split_method", "kdown_split_method"): KdownSplitMethod.PEREZ,
            ("ehc_surface_coupling", "ehc_surface_coupling"): EHCSurfaceCoupling.IMPLICIT,
            ("control_ehc_stability", "control_ehc_stability"): EHCStabilityControl.OFF,
            ("control_ehc_initial_profile", "control_ehc_initial_profile"): True,
        }
        optional_float_attrs_with_defaults = {
            "sw_dn_direct_frac": (("sw_dn_direct_frac",), 0.5),
            "resistance_ehc_indoor_roof": (("resistance_ehc_indoor_roof",), 0.10),
            "resistance_ehc_indoor_wall": (("resistance_ehc_indoor_wall",), 0.13),
        }

        def _coerce_df_inactive_scalar(raw: Any, *, is_float: bool = False) -> Any:
            if isinstance(raw, np.generic):
                raw = raw.item()
            if raw is None or (
                isinstance(raw, numbers.Real)
                and not isinstance(raw, bool)
                and math.isnan(float(raw))
            ):
                return None
            if pd.isna(raw):
                return None
            if isinstance(raw, str):
                return RefValue(raw)
            if is_float:
                return RefValue(float(raw))
            if (
                isinstance(raw, numbers.Real)
                and not isinstance(raw, bool)
                and math.isfinite(float(raw))
                and float(raw).is_integer()
            ):
                return RefValue(int(raw))
            return RefValue(raw)

        # Read storage_heat first so inactive OHM/EHC columns reconstruct cleanly.
        sh_col = col_by_field.get("storage_heat", "storage_heat")
        try:
            sh_val = int(df.loc[grid_id, (sh_col, "0")])
        except KeyError:
            raise ValueError(f"Missing attribute '{sh_col}' in the DataFrame")
        ohm_active_df = is_ohm_inc_qf_read(sh_val)
        ehc_active_df = sh_val == 5

        ehc_coupling_raw = (
            df.loc[grid_id, ("ehc_surface_coupling", "0")]
            if ("ehc_surface_coupling", "0") in df.columns
            else int(EHCSurfaceCoupling.IMPLICIT)
        )
        ehc_coupling_code = (
            resolve_ehc_coupling_code({"ehc_surface_coupling": ehc_coupling_raw})
            if ehc_active_df
            else None
        )
        ehc_implicit_df = ehc_active_df and (
            ehc_coupling_code is None or ehc_coupling_code != 0
        )

        for col_name, field_name in required_attrs:
            try:
                raw_val = df.loc[grid_id, (col_name, "0")]
            except KeyError:
                raise ValueError(f"Missing attribute '{col_name}' in the DataFrame")
            if field_name == "ohm_inc_qf" and not ohm_active_df:
                properties[field_name] = _coerce_df_inactive_scalar(raw_val)
            else:
                properties[field_name] = RefValue(int(raw_val))

        # Optional new attributes
        for (
            col_name,
            field_name,
        ), default_enum in optional_new_attrs_with_defaults.items():
            try:
                value = df.loc[grid_id, (col_name, "0")]
            except KeyError:
                properties[field_name] = RefValue(int(default_enum))
                continue
            is_inactive_ehc = (
                field_name == "ehc_surface_coupling" and not ehc_active_df
            ) or (
                field_name
                in ("control_ehc_stability", "control_ehc_initial_profile")
                and not ehc_implicit_df
            )
            if is_inactive_ehc:
                properties[field_name] = _coerce_df_inactive_scalar(value)
            else:
                properties[field_name] = RefValue(int(value))

        for field_name, (
            col_names,
            default_value,
        ) in optional_float_attrs_with_defaults.items():
            for col_name in col_names:
                col = (col_name, "0")
                if col in df.columns:
                    raw_val = df.loc[grid_id, col]
                    if (
                        field_name
                        in ("resistance_ehc_indoor_roof", "resistance_ehc_indoor_wall")
                        and not ehc_implicit_df
                    ):
                        properties[field_name] = _coerce_df_inactive_scalar(
                            raw_val, is_float=True
                        )
                    else:
                        properties[field_name] = RefValue(float(raw_val))
                    break
            else:
                properties[field_name] = RefValue(default_value)

        # gh#1456 / gh#1500: reconstruct the nested StebbsPhysics from the
        # unchanged fused columns. A DataFrame predating STEBBS lacks the
        # `stebbsmethod` column entirely (the premise of legacy-table
        # conversion), so default it to 0 (STEBBS disabled) -- consistent with
        # `dict_RunControl_default` and the other newer STEBBS columns below --
        # rather than aborting. A present-but-invalid value is still rejected.
        def _parse_strict_df_int(raw: Any, label: str) -> int:
            if isinstance(raw, np.generic):
                raw = raw.item()
            if raw is None or isinstance(raw, bool):
                raise ValueError(f"Invalid {label} value {raw!r}; expected an integer")
            if isinstance(raw, int):
                return raw
            if isinstance(raw, float):
                if math.isfinite(raw) and raw.is_integer():
                    return int(raw)
                raise ValueError(f"Invalid {label} value {raw!r}; expected an integer")
            if isinstance(raw, str):
                text = raw.strip()
                try:
                    return int(text)
                except ValueError as exc:
                    raise ValueError(
                        f"Invalid {label} value {raw!r}; expected an integer"
                    ) from exc
            raise ValueError(f"Invalid {label} value {raw!r}; expected an integer")

        stebbs_col = col_by_field["stebbs"]
        try:
            raw_stebbsmethod = df.loc[grid_id, (stebbs_col, "0")]
        except KeyError:
            stebbsmethod = int(StebbsMethod.NONE)
        else:
            stebbsmethod = _parse_strict_df_int(raw_stebbsmethod, stebbs_col)
        if stebbsmethod not in (0, 1, 2):
            raise ValueError(
                f"Invalid {stebbs_col} value {stebbsmethod}; expected 0, 1, or 2"
            )
        # Both legacy stebbsmethod codes 1 and 2 enable STEBBS (gh#2694).
        stebbs_props: dict = {
            "enabled": RefValue(stebbsmethod != 0),
        }
        stebbs_cols = folded_bridge_columns("ModelPhysics", "stebbs")
        stebbs_col_defaults = {
            member_name: (stebbs_cols.get(member_name, member_name), default_enum)
            for member_name, default_enum in (
                ("capacitance", RCMethod.DEFAULT),
                ("setpoint", SetpointMethod.CONSTANT),
                ("same_albedo_wall", SameAlbedoWall.DISABLED),
                ("same_albedo_roof", SameAlbedoRoof.DISABLED),
                ("same_emissivity_wall", SameEmissivityWall.DISABLED),
                ("same_emissivity_roof", SameEmissivityRoof.DISABLED),
            )
        }
        for member_name, (col_name, default_enum) in stebbs_col_defaults.items():
            try:
                value = df.loc[grid_id, (col_name, "0")]
            except KeyError:
                stebbs_props[member_name] = RefValue(int(default_enum))
                continue
            is_null_df_val = (
                value is None
                or (
                    isinstance(value, numbers.Real)
                    and not isinstance(value, bool)
                    and math.isnan(float(value))
                )
                or bool(pd.isna(value))
            )
            if stebbsmethod == 0:
                if is_null_df_val:
                    stebbs_props[member_name] = None
                elif isinstance(value, str):
                    stebbs_props[member_name] = RefValue(value)
                elif (
                    isinstance(value, numbers.Real)
                    and not isinstance(value, bool)
                    and math.isfinite(float(value))
                    and float(value).is_integer()
                ):
                    stebbs_props[member_name] = RefValue(int(value))
                else:
                    stebbs_props[member_name] = RefValue(value)
            elif member_name in DEPRECATED_STEBBS_SWITCHES and is_null_df_val:
                stebbs_props[member_name] = None
            else:
                stebbs_props[member_name] = RefValue(
                    _parse_strict_df_int(value, f"stebbs.{member_name}")
                )
        properties["stebbs"] = StebbsPhysics(**stebbs_props)

        tok_ohm = _OHM_ACTIVE_CONTEXT.set(ohm_active_df)
        tok_ehc = _EHC_ACTIVE_CONTEXT.set(ehc_active_df)
        tok_imp = _EHC_IMPLICIT_CONTEXT.set(ehc_implicit_df)
        try:
            return cls(**properties)
        finally:
            _EHC_IMPLICIT_CONTEXT.reset(tok_imp)
            _EHC_ACTIVE_CONTEXT.reset(tok_ehc)
            _OHM_ACTIVE_CONTEXT.reset(tok_ohm)


class OutputFormat(Enum):
    """
    Output file format options.

    TXT: Traditional text files (one per year/grid/group)
    PARQUET: Single Parquet file containing all output data (efficient columnar format);
        with ``stream_chunk``, a folder holding one Parquet file per chunk
    """

    TXT = "txt"
    PARQUET = "parquet"

    def __str__(self):
        return self.value


class OutputTimestampReference(StrEnum):
    """Supported saved-output timestamp references.

    ``follow`` keeps the forcing clock. ``utc`` and
    ``local_standard_time`` select those fixed clocks explicitly.
    ``daylight`` adds the configured daylight-saving offset to local
    standard time inside the DLS window.
    """

    FOLLOW = "follow"
    UTC = "utc"
    LOCAL_STANDARD_TIME = "local_standard_time"
    DAYLIGHT = "daylight"


class OutputControl(DataModelBase):
    """Configuration block for model output files.

    Renamed from ``OutputConfig`` and lifted out of the legacy
    ``Union[str, OutputConfig]`` ``output_file`` field so the
    ``model.control`` surface is uniform with the new ``forcing:`` sub-object.
    The legacy string form (silently ignored since 2025.10.15) is dropped.
    """

    # The conditions cannot name an option in text, so they do not say that
    # Parquet saved after the run ignores the choice of groups.
    model_config = ConfigDict(
        title="Output Control",
        json_schema_extra={"provides_to": [goes_into("output_files")]},
    )

    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(".freq", ">", 0, check="output_frequency_timestep"),
        Expect(
            ".freq",
            "multiple of",
            "model.control.tstep",
            check="output_frequency_timestep",
        ),
        Expect(
            "@chunk_day",
            "multiple of",
            ".freq",
            names=".freq",
            check="output_stream_chunk",
        ),
        Expect(
            "@chunk_clock",
            "=",
            "model.control.forcing.timestamp_reference",
            names=".timestamp_reference",
            check="output_stream_chunk",
        ),
        Expect(
            "@provisional_groups",
            "=",
            0,
            names=".groups",
            warns=True,
            check="output_provisional_groups",
        ),
    )
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            "@chunk_day",
            {"days": ".stream_chunk"},
            by="control_kernels:chunk_day",
            optional=("days",),
            at="src/supy/data_model/core/model.py:check_stream_chunk",
        ),
        ValueUse(
            "@chunk_clock",
            {
                "days": ".stream_chunk",
                "output": ".timestamp_reference",
                "forcing": "model.control.forcing.timestamp_reference",
            },
            by="control_kernels:chunk_clock",
            optional=("days",),
            at="src/supy/data_model/core/model.py:check_stream_chunk",
        ),
        ValueUse(
            "@provisional_groups",
            {"groups": ".groups", "allowed": ".include_provisional"},
            by="control_kernels:provisional_groups",
            optional=("groups",),
            at="src/supy/_save.py:check_provisional_groups",
        ),
    )

    format: OutputFormat = Field(
        default=OutputFormat.TXT,
        description="Output file format. Options: 'txt' for traditional text files (one per year/grid/group), 'parquet' for single Parquet file containing all data (with 'stream_chunk', a folder holding one Parquet file per chunk)",
    )
    freq: Optional[int] = Field(
        default=None,
        description="Output frequency in seconds. Must be a multiple of the model timestep (tstep). If not specified, defaults to 3600 (hourly)",
        json_schema_extra={"required_when": never()},
    )
    groups: Optional[List[str]] = Field(
        default=None,
        description="List of output groups to save (applies to txt format, and to parquet format when 'stream_chunk' is set; Parquet saved after an unstreamed run holds every group). Available groups: 'SUEWS', 'DailyState', 'snow', 'ESTM', 'RSL', 'BL', 'debug'. Provisional groups ('BEERS', 'EHC', 'NHood', 'SPARTACUS', 'STEBBS') are saved only with 'include_provisional' set. If not specified, defaults to ['SUEWS', 'DailyState']",
        json_schema_extra={"required_when": never()},
    )
    include_provisional: bool = Field(
        default=False,
        description="Allow 'groups' to save provisional output groups ('BEERS', 'EHC', 'NHood', 'SPARTACUS', 'STEBBS'), whose variables may still change between releases. Saving them emits a warning; without this setting, naming one in 'groups' stops the save with an error.",
    )
    dir: Optional[str] = Field(
        default=None,
        description="Output directory where result files will be saved. If not specified, defaults to the current working directory.",
        json_schema_extra={"required_when": never()},
    )
    timestamp_reference: OutputTimestampReference = Field(
        default=OutputTimestampReference.FOLLOW,
        description=(
            "Timestamp reference for saved output. 'follow' keeps the forcing "
            "timestamp reference, 'utc' and 'local_standard_time' select those "
            "fixed clocks explicitly, and 'daylight' adds the configured "
            "daylight-saving offset to local standard time inside the DLS window."
        ),
    )
    stream_chunk: Optional[int] = Field(
        default=None,
        description=(
            "Stream the output to disk during the run in chunks of this many "
            "days (1 to 366), so memory no longer grows with run length. The "
            "run goes through each calendar year in consecutive chunks; each "
            "chunk's output is written to disk and then dropped from memory, "
            "keeping only the groups listed in 'groups'. Text files are "
            "written, or extended, exactly as a run followed by save would "
            "write them. Parquet output becomes a folder at the output file's "
            "path holding one file per chunk, read back together with "
            "pandas.read_parquet(folder): only the groups listed in 'groups' "
            "(unlike Parquet output saved after an unstreamed run, which holds "
            "every group), resampled with the same right-labelled rule across "
            "every group (DailyState included), at full float64 precision; "
            "prefer it for "
            "streamed runs that will be read back for analysis. 30 (about a "
            "month) or 366 (a calendar year) are "
            "good choices. Limitations: peak memory is still about one chunk "
            "of the model's full output (all groups); values read back from "
            "text files carry four decimal places; groups not listed in "
            "'groups' are not kept at all. The checkpoint file is replaced "
            "at the end of every calendar year, so a run that stops part-way "
            "continues from the start of the year it stopped in and writes "
            "that year's output again. The output returned to Python holds no "
            "rows: read the written files. Needs an output frequency that "
            "divides one day (86400 s) and output timestamps on the forcing "
            "clock ('timestamp_reference' of 'follow' or the forcing's own "
            "reference). Unset (the default) keeps the whole output in memory "
            "until it is saved."
        ),
        json_schema_extra={"unit": "d", "required_when": never()},
    )

    @property
    def path(self):
        """Deprecated alias for ``OutputControl.dir``.

        External Python consumers (UMEP postprocessor, etc.) that still
        read ``config.model.control.output_file.path`` keep working through the
        migration window. Scheduled for removal in 2026.6.
        """
        import warnings

        warnings.warn(
            "`OutputControl.path` is deprecated; use `OutputControl.dir` "
            "instead. Scheduled for removal in 2026.6.",
            DeprecationWarning,
            stacklevel=2,
        )
        return self.dir

    @field_validator("groups")
    def validate_groups(cls, v):
        if v is not None:
            valid_groups = {"SUEWS", "DailyState", "snow", "ESTM", "RSL", "BL", "debug"}
            invalid = set(v) - valid_groups - PROVISIONAL_OUTPUT_GROUPS
            if invalid:
                raise ValueError(
                    f"Invalid output groups: {invalid}. Valid groups are: {valid_groups}"
                )
        return v

    @field_validator("stream_chunk", mode="before")
    @classmethod
    def _reject_bool_stream_chunk(cls, v):
        """Reject true/false, which Python would otherwise read as 1 or 0."""
        if isinstance(v, bool):
            raise ValueError(
                "output.stream_chunk is a number of days from 1 to 366, not "
                f"{str(v).lower()}."
            )
        return v

    @field_validator("stream_chunk")
    @classmethod
    def _check_stream_chunk_range(cls, v):
        """Keep the chunk length between one day and one calendar year."""
        if v is not None and not 1 <= v <= 366:
            raise ValueError(
                "output.stream_chunk is a number of days from 1 to 366; got "
                f"{v}. (output.freq is in seconds, output.stream_chunk in days.)"
            )
        return v

    @model_validator(mode="after")
    def _check_stream_chunk(self):
        """Reject output settings that streaming in chunks cannot reproduce."""
        if self.stream_chunk is not None:
            check_stream_chunk(self.freq, str(self.timestamp_reference))
        return self

    @model_validator(mode="after")
    def _warn_provisional_groups(self):
        """Warn early when 'groups' names a provisional group without opt-in."""
        # Validation imports the model switch definitions during initialisation.
        from ..validation.rules.advisory import (  # ruff: ignore[import-outside-top-level]
            check_output_provisional_groups,
        )

        message = check_output_provisional_groups(self.groups, self.include_provisional)
        if message:
            warnings.warn(message, UserWarning, stacklevel=_user_warning_stacklevel())
        return self


def check_stream_chunk(
    freq_s: int | None,
    timestamp_reference: str,
    forcing_timestamp_reference: str | None = None,
) -> None:
    """Reject output settings that ``output.stream_chunk`` cannot reproduce.

    The files must be what saving the whole run writes (text: one file per
    grid, group and year that each chunk extends; Parquet: a folder with one
    file per chunk): an output frequency dividing one day
    keeps every resampling bin inside one chunk, and saved timestamps on the
    forcing clock keep every row in the chunk that computed it (a
    relabelling to another clock moves rows across chunk boundaries). With
    *forcing_timestamp_reference* unknown, only the daylight relabelling,
    which never follows the forcing, is rejected on the clock.

    Shared by the YAML validators and :meth:`SUEWSSimulation.run`, which
    checks again in case the config was changed by attribute assignment.
    """
    if freq_s is not None and (freq_s <= 0 or SEC_PER_DAY % freq_s != 0):
        raise ValueError(
            "output.stream_chunk needs an output frequency that divides "
            f"one day (86400 s); output.freq is {freq_s} s."
        )
    allowed = {str(OutputTimestampReference.FOLLOW)}
    if forcing_timestamp_reference is None:
        allowed |= {
            str(OutputTimestampReference.UTC),
            str(OutputTimestampReference.LOCAL_STANDARD_TIME),
        }
        clock = "the forcing clock"
    else:
        allowed.add(forcing_timestamp_reference)
        clock = f"the forcing clock ({forcing_timestamp_reference!r})"
    if timestamp_reference not in allowed:
        raise ValueError(
            f"output.stream_chunk keeps output timestamps on {clock}; "
            f"output.timestamp_reference={timestamp_reference!r} is not "
            "supported."
        )


class ForcingTimestampReference(StrEnum):
    """Supported forcing timestamp references."""

    LOCAL_STANDARD_TIME = "local_standard_time"
    UTC = "utc"


class ForcingControl(DataModelBase):
    """Configuration block for meteorological forcing input.

    Groups forcing-related fields, such as sub-hourly disaggregation and
    resampling policy, under a stable home rather than accreting flat
    ``forcing_*`` siblings under :class:`ModelControl`.
    """

    model_config = ConfigDict(title="Forcing Control")

    expects: ClassVar[tuple[Expect, ...]] = (
        Expect(
            ".file@like_sample",
            "=",
            0,
            when=read_when(is_in(NET_RADIATION, "ldown_observed")),
            warns=True,
            check="net_radiation_observed_ldown_sample_forcing",
        ),
    )
    value_uses: ClassVar[tuple[ValueUse, ...]] = (
        ValueUse(
            ".file@like_sample",
            {"file": ".file"},
            by="control_kernels:sample_files",
            optional=("file",),
            at="src/supy/suews_sim.py:update_forcing",
        ),
    )

    file: Optional[Union[FlexibleRefValue(str), FlexibleRefValue(List[str])]] = Field(
        default="forcing.txt",
        description=(
            "Path(s) to meteorological forcing data file(s). This can be "
            "either: (1) A single file path as a string (e.g., 'forcing.txt'), "
            "or (2) A list of file paths (e.g., ['forcing_2020.txt', "
            "'forcing_2021.txt']). When multiple files are provided, they "
            "are concatenated in chronological order. Set it explicitly to "
            "a bare ``null`` when forcing is supplied at runtime through "
            "``SUEWSSimulation.update_forcing()`` instead of from a file: "
            "the validator then skips the forcing-file checks and warns "
            "that forcing must be supplied before ``run()``. Omitting the "
            "key is not the same as ``null`` and is still reported as an "
            "error. For details, see :ref:`met_forcing`."
        ),
        json_schema_extra={
            "required_when": never(),
            "provides_to": [goes_into("input.forcing")],
        },
    )

    @field_validator("file", mode="before")
    @classmethod
    def _collapse_null_ref_value(cls, value):
        """Treat a RefValue whose value is null as a bare null (gh#1722).

        ``update_config`` patches wrap scalars as ``{"value": ...}``, so a
        ``None`` patch would otherwise arrive as ``RefValue(value=None)`` and
        stop meaning "forcing supplied at runtime".
        """
        if isinstance(value, RefValue):
            return None if value.value is None else value
        if isinstance(value, dict) and "value" in value and value["value"] is None:
            return None
        return value

    timestamp_reference: FlexibleRefValue(ForcingTimestampReference) = Field(
        default=ForcingTimestampReference.LOCAL_STANDARD_TIME,
        description=(
            "Clock used by the forcing timestamps. "
            "'local_standard_time' preserves the historical fixed-offset, "
            "interval-end convention. With 'utc', forcing timestamps, output "
            "timestamps and daily state boundaries remain in UTC, while solar "
            "calculations and local diurnal profiles use the site's derived "
            "fixed-offset standard time. Daylight-saving civil time is not "
            "supported."
        ),
        json_schema_extra={
            "provides_to": [
                goes_into("local_time"),
                # Where the files are written on another clock.
                goes_into("output_files"),
            ]
        },
    )


class ModelControl(DataModelBase):
    model_config = ConfigDict(title="Model Control", validate_assignment=True)

    tstep: FlexibleRefValue(int) = Field(
        default=300,
        description="Time step in seconds for model calculations",
        gt=0,
        json_schema_extra={
            # The forcing files are brought to the time step as they are read.
            "provides_to": [
                goes_into("local_time"),
                goes_into("input.forcing"),
                goes_into(
                    "energy_balance",
                    when=read_when([
                        is_in(STORAGE_HEAT, "ehc"),
                        is_in(EHC_SURFACE_COUPLING, "explicit"),
                    ]),
                ),
                goes_into("evaporation"),
                goes_into("daily_weather"),
                goes_into("surface_temperature"),
                goes_into("storage_heat.ehc"),
                goes_into("sun_position"),
                goes_into("snow"),
                goes_into("storage_heat.ohm"),
                goes_into("storage_heat.ohm.dynamic"),
                goes_into("stebbs"),
                goes_into(
                    "soil_moisture",
                    when=read_when(is_in(SNOW_USE, "disabled")),
                    outputs=links_outputs.SOIL_EXCHANGE,
                ),
            ]
        },
    )
    forcing: ForcingControl = Field(
        default_factory=ForcingControl,
        description="Meteorological forcing configuration (file path(s) and related options).",
    )
    kdownzen: Optional[FlexibleRefValue(int)] = Field(
        default=None,
        description="Use zenithal correction for downward shortwave radiation",
        json_schema_extra={
            "internal_only": True,
            "read_when": never(),
            "provides_to": nothing("only the older table input took it"),
        },
    )
    output: OutputControl = Field(
        default_factory=OutputControl,
        description=(
            "Output configuration: file format ('txt' or 'parquet'), "
            "frequency (seconds, must be a multiple of tstep), groups "
            "(txt only) and the output directory ('dir'). For detailed "
            "information about output variables and file structure, see "
            ":ref:`output_files`."
        ),
    )
    # daylightsaving_method: int
    diagnose: FlexibleRefValue(int) = Field(
        default=0,
        description="Level of diagnostic output (0=none, 1=basic, 2=detailed)",
        json_schema_extra={
            "internal_only": True,
            "provides_to": [goes_into("output_files")],
        },
    )
    # Run-only debugging switches the Rust bridge reads from
    # ``model.control`` (gh#1991). They are emitted so the bridge never has
    # to supply a value of its own; the defaults are what the kernel has
    # always received. Integers rather than booleans because the bridge
    # reads both keys as integers.
    diag_qs: FlexibleRefValue(int) = Field(
        default=0,
        description=(
            "Debugging switch for diagnostic printing in the storage heat "
            "(QS) module: 0 = off, 1 = on. Not used by the current kernel."
        ),
        ge=0,
        le=1,
        json_schema_extra={
            "internal_only": True,
            # One message of OHM with fixed coefficients prints on it.
            "provides_to": [
                goes_into("output_files", when=read_when(is_in(STORAGE_HEAT, "ohm"))),
                demanded_for("input.configuration"),
            ],
        },
    )
    flag_test: FlexibleRefValue(int) = Field(
        default=0,
        description=(
            "Debugging switch that enables kernel test code paths: 0 = off "
            "(normal runs), 1 = on. For developers only."
        ),
        ge=0,
        le=1,
        json_schema_extra={
            "internal_only": True,
            "provides_to": [
                goes_into("output_files"),
                goes_into("input.configuration", outputs=only("debug.flag_test")),
            ],
        },
    )
    start_time: Optional[str] = Field(
        default=None,
        description=(
            "Start of the model run: a date (YYYY-MM-DD) or a timestamp "
            "(YYYY-MM-DD HH:MM). A forcing row stamped t covers (t - dt, t], "
            "and a run always covers a left-open, right-closed period. A date "
            "D1 starts it at D1 00:00, so the first row is D1 00:00 + dt; a "
            "timestamp t1 names a row and includes it, so the period starts "
            "at t1 - dt. See :ref:`timestamp_convention`. The forcing must "
            "cover the requested period. If None use forcing data bounds."
        ),
        json_schema_extra={
            "required_when": never(),
            "provides_to": [goes_into("local_time")],
        },
    )
    end_time: Optional[str] = Field(
        default=None,
        description=(
            "End of the model run: a date (YYYY-MM-DD) or a timestamp "
            "(YYYY-MM-DD HH:MM). A date D2 runs the whole day "
            "(D2 00:00, D2+1 00:00], up to and including the row stamped "
            "D2+1 00:00; a timestamp t2 names a row and includes it. Date "
            "bounds give the period (D1 00:00, D2+1 00:00] and timestamp "
            "bounds give (t1 - dt, t2]. See :ref:`timestamp_convention`. The "
            "forcing must cover the requested period. If None use forcing "
            "data bounds."
        ),
        json_schema_extra={
            "required_when": never(),
            "provides_to": [goes_into("local_time")],
        },
    )

    ref: Optional[Reference] = None

    @model_validator(mode="after")
    def _check_stream_chunk_clock(self):
        """Keep the output of ``output.stream_chunk`` on the forcing clock.

        Relabelling the saved timestamps to another clock moves rows across
        chunk boundaries, so the files would differ from those of a run
        saved whole.
        """
        output = self.output
        if output.stream_chunk is not None:
            source = getattr(
                self.forcing.timestamp_reference,
                "value",
                self.forcing.timestamp_reference,
            )
            check_stream_chunk(
                output.freq,
                str(output.timestamp_reference),
                str(source),
            )
        return self

    @property
    def forcing_file(self):
        """Backward-compatible alias for ``model.control.forcing.file``."""
        return self.forcing.file

    @forcing_file.setter
    def forcing_file(self, value):
        self.forcing.file = ForcingControl(file=value).file

    @property
    def output_file(self):
        """Deprecated alias for ``model.control.output``.

        External Python consumers (UMEP postprocessor, etc.) that still
        read ``config.model.control.output_file`` keep working through the
        migration window. Scheduled for removal in 2026.6.
        """
        import warnings

        warnings.warn(
            "`model.control.output_file` is deprecated; read "
            "`model.control.output` instead. Scheduled for removal in 2026.6.",
            DeprecationWarning,
            stacklevel=2,
        )
        return self.output

    @output_file.setter
    def output_file(self, value):
        import warnings

        warnings.warn(
            "`model.control.output_file` is deprecated; set "
            "`model.control.output` instead. Scheduled for removal in 2026.6.",
            DeprecationWarning,
            stacklevel=2,
        )
        if isinstance(value, OutputControl):
            self.output = value
        elif isinstance(value, dict):
            self.output = OutputControl(**value)
        else:
            raise TypeError(
                "`output_file` must be an OutputControl instance or a dict; "
                f"got {type(value).__name__}."
            )

    @field_validator("tstep", "diagnose", mode="after")
    def validate_int_float(cls, v):
        if isinstance(v, (np.float64, np.float32)):
            return float(v)
        elif isinstance(v, (np.int64, np.int32)):
            return int(v)
        return v

    def _to_df_state_cols(self, grid_id: int) -> dict:
        cols = {("gridiv", "0"): grid_id}
        for attr in ("tstep", "diagnose"):
            value = getattr(self, attr)
            val = value.value if isinstance(value, RefValue) else value
            cols[(attr, "0")] = val
        return cols

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert model control properties to DataFrame state format."""
        return df_from_cols(
            self._to_df_state_cols(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "ModelControl":
        """Reconstruct model control properties from DataFrame state format."""
        instance = cls()
        for attr in ["tstep", "diagnose"]:
            value = df.loc[grid_id, (attr, "0")]
            setattr(
                instance,
                attr,
                int(value) if isinstance(value, (np.int64, np.int32)) else value,
            )
        return instance


class Model(DataModelBase):
    model_config = ConfigDict(title="Model Configuration", validate_assignment=True)

    control: ModelControl = Field(
        default_factory=ModelControl,
        description="Model control parameters including timestep, output options, etc.",
    )
    physics: ModelPhysics = Field(
        default_factory=ModelPhysics,
        description="Model physics parameters including surface properties, coefficients, etc.",
        # Keep the published name on ModelPhysics.stability.
        json_schema_extra={
            "provides_to_fields": {
                "stability": [
                    goes_into(
                        "roughness_sublayer", outputs=links_outputs.CANOPY_PROFILE
                    ),
                    goes_into("stability"),
                ]
            }
        },
    )

    def _to_df_state_items(self, grid_id: int) -> list[tuple[tuple[str, str], object]]:
        items: list[tuple[tuple[str, str], object]] = [(("gridiv", "0"), grid_id)]
        items.extend(self.control._to_df_state_cols(grid_id).items())
        items.extend(self.physics._to_df_state_cols(grid_id).items())
        return items

    def _to_df_state_cols(self, grid_id: int) -> dict:
        return merge_df_state_col_items(self._to_df_state_items(grid_id))

    def to_df_state(self, grid_id: int) -> pd.DataFrame:
        """Convert model to DataFrame state format"""
        return df_from_col_items(
            self._to_df_state_items(grid_id), index=pd.Index([grid_id], name="grid")
        )

    @classmethod
    def from_df_state(cls, df: pd.DataFrame, grid_id: int) -> "Model":
        """Reconstruct Model from DataFrame state format."""
        # Extract control and physics parameters
        control = ModelControl.from_df_state(df, grid_id)
        physics = ModelPhysics.from_df_state(df, grid_id)

        # Create an instance using the extracted parameters
        return cls(control=control, physics=physics)
