from collections.abc import Mapping
from contextlib import suppress
from dataclasses import replace
from typing import List

from supy.data_model.core.field_names import latest_legacy_names, spellings_of

from ...core.model import (
    REQUIRED_PHYSICS_OPTIONS,
    REQUIRED_STEBBS_SWITCHES,
    ModelPhysics,
)
from ...core.physics_families import PHYSICS_PUBLIC_KEY_ALIASES
from ...core.state import InitialStateDectr
from ...core.type import (
    POROSITY_EVETR,
    RSL_PAI_LOWER,
    RSL_PAI_UPPER,
    is_bool_scalar_or_wrapped,
    is_non_finite_value,
    is_ohm_inc_qf_read,
)
from ..applicability import (
    canonical_switch_path,
    display_switch_path,
    flatten_valid_selectors,
    thaw_for_source_view,
)
from ..core.yaml_helpers import (
    get_value_safe,
    read_section,
    read_stebbs_master,
)
from ..pipeline.document import unwrap_entry
from ..problem_codes import CHECK_PASSED
from ..read_conditions import absent_field_code, compile_activation_graph
from ..required_fields import DYOHM_BUILDING_LAYERS_REQUIRED
from ..rules.advisory import (
    check_building_fai_geometry_advisory,
    check_same_surface_unchecked_advisory,
)
from ..rules.hard_invariants import (
    CRITICAL_PHYSICS_MISSING,
    ROUGHNESS_ELEMENT_FIELDS,
    SPARTACUS_METHODS,
    InvariantViolation,
    check_dyohm_lambda_c_positive,
    check_dyohm_layers,
    check_dyohm_ratio,
    check_dyohm_storage_net_radiation,
    check_physics_scheme_fields,
    check_roughness_element_morphology,
    check_spartacus_storage_heat,
    check_stebbs_qf_coupling,
    format_site_label,
)
from ..rules.site_kernels import scalar_value_code
from ..rules.typed_view import (
    Kind,
    TypedConfigView,
    as_float as _as_float,
    method_code as _method_code,
    read_field,
    read_list,
    storage_method,
    stebbs_switch as _switch,
    surface_fraction,
    surface_properties,
)
from ..source_values import source_view
from .field_paths import field_paths, property_paths
from .rules_core import (
    RulesRegistry,
    ValidationResult,
)
from .waiting import null_thermal_layers, per_site, the_value, what_decides


def _stebbs_enabled_flag(physics: Mapping) -> bool:
    """Return True when STEBBS is enabled, without reading ``parameter_source``."""
    return read_stebbs_master(physics).code in (1, 2)


def validate_spartacus_dependencies(
    bldgs_present: bool, netradiationmethod, storageheatmethod
) -> list[ValidationResult]:
    """Validate the storage heat method chosen alongside SPARTACUS (gh#1834).

    Delegates the decision to
    ``validation.rules.hard_invariants.check_spartacus_storage_heat`` so
    loading and the report share one authoritative rule.
    """
    net_code = _method_code(netradiationmethod, "net_radiation")
    storage_code = _method_code(storageheatmethod, "storage_heat")

    if net_code not in SPARTACUS_METHODS or storage_code is None:
        return []

    violations = check_spartacus_storage_heat(
        net_code,
        storage_code,
        bldgs_present=bldgs_present,
    )
    if violations:
        return [ValidationResult.from_violation(v) for v in violations]

    return [
        ValidationResult(
            status="PASS",
            category="MODEL_OPTIONS",
            code=CHECK_PASSED,
            parameter="netradiationmethod-storageheatmethod-bldgs",
            message="SPARTACUS storage heat method compatibility validated",
        )
    ]


@RulesRegistry.add_rule(
    "physics_params",
    title="Required physics options",
    category="PHYSICS",
    blocking_class="invariant",
    judges_alone=field_paths(
        "model.physics",
        "model.physics.stebbs.{capacitance,enabled,setpoint}",
        "model.physics.{emissions,frontal_area_index,net_radiation,ohm_inc_qf,"
        "roughness_length_heat,roughness_length_momentum,roughness_sublayer,"
        "roughness_sublayer_level,snow_use,soil_moisture,stability,storage_heat,"
        "surface_conductance,water_use}",
    ),
    waits_for=(),
    switch_paths=(
        *(f"model.physics.{opt}" for opt in REQUIRED_PHYSICS_OPTIONS),
        "model.physics.stebbs.enabled",
        *(f"model.physics.stebbs.{opt}" for opt in REQUIRED_STEBBS_SWITCHES),
    ),
    when_description="always",
    level="config_runnable",
    codes=("field.missing", "field.needed_by_scheme", "value.wrong_type"),
    own_codes={
        "scheme.section_empty": (
            "Physics configuration section is empty or missing required scheme "
            "selectors."
        ),
    },
)
def validate_physics_parameters(context) -> List[ValidationResult]:
    """Validate that the required physics options are present and set.

    Checks the ``model.physics`` section for every required physics option
    and reports each one that is missing or null.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    - A missing or empty ``model.physics`` section is reported as a warning
      and the remaining checks are skipped.
    - Each required option that is missing or null is an error.
    - When ``storage_heat`` is left out, only ``storage_heat`` is reported as
      missing. Whether ``ohm_inc_qf`` has to be written is asked once the
      storage heat scheme is chosen.
    - A pass result is returned when every required option is set.
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    if view.physics.rejected:
        return []
    physics = view.physics.raw

    results = []
    if view.physics.is_empty:
        results.append(
            ValidationResult(
                status="WARNING",
                category="PHYSICS",
                code="scheme.section_empty",
                parameter="model.physics",
                message="Physics section is empty - skipping physics parameter validation",
            )
        )
        return results

    from ..pipeline.consistency_checks import critical_physics_findings  # ruff: ignore[import-outside-top-level]

    findings = critical_physics_findings({"model": {"physics": physics}})
    public = {field: name for name, field in PHYSICS_PUBLIC_KEY_ALIASES.items()}
    spelt = {key: f"'{public.get(key, key)}'" for _, key, _ in findings}
    # Preserve the catalogue's ordering (missing before present but unusable).
    missing_params = [
        (path, key) for path, key, kind in findings if kind == CRITICAL_PHYSICS_MISSING
    ]
    if missing_params:
        for path, key in missing_params:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="PHYSICS",
                    code=absent_field_code(path),
                    parameter=path,
                    message=f"Physics parameter {spelt[key]} is required but missing or null. This parameter controls critical model behaviour and must be specified for the simulation to run properly.",
                    suggested_value=f"Set {spelt[key]} to an appropriate value. Consult the SUEWS documentation for parameter descriptions and typical values: https://docs.suews.io/latest/",
                )
            )

    for path, key, kind in findings:
        if kind != CRITICAL_PHYSICS_MISSING:
            problem = "is malformed" if kind == "malformed" else "has null value"
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="PHYSICS",
                    code="value.wrong_type"
                    if kind == "malformed"
                    else absent_field_code(path),
                    parameter=path,
                    message=f"Physics parameter {spelt[key]} {problem}. This parameter controls critical model behaviour and must be set for proper simulation.",
                    suggested_value=f"Set {spelt[key]} to an appropriate non-null value. Check documentation for parameter details: https://docs.suews.io/stable",
                )
            )

    if not findings:
        results.append(
            ValidationResult(
                status="PASS",
                category="PHYSICS",
                code=CHECK_PASSED,
                parameter="model.physics",
                message="All required physics parameters present and non-empty",
            )
        )

    return results


def validate_rslmethod_dependency(rslmethod, stabilitymethod):
    """
    Validate the dependency between `rslmethod` and `stabilitymethod` parameters.

    Parameters
    ----------
    rslmethod : int or None
        The roughness sublayer method identifier. Can be None or an integer.
    stabilitymethod : int or None
        The atmospheric stability method identifier. Can be None or an integer.

    Returns
    -------
    ValidationResult
        The result of the validation, indicating whether the parameter constraints are satisfied or an error with a suggested fix.

    Notes
    -----
    - `stabilitymethod` 2 has no `phi` functions, which the roughness sublayer
      profile needs, so it runs only with MOST (`rslmethod` 0). It is refused
      with `rslmethod` 2 whatever the canopy, because the plan area index can
      change during a run.
    - If `rslmethod` is 2, `stabilitymethod` must be 3 or 4. A missing or
      unreadable value is an error of its own that other checks report.
    - If `stabilitymethod` is 1, `rslmethod` must be provided (not None).
    """
    if (rslmethod == 1 and stabilitymethod == 2) or (
        rslmethod == 2 and stabilitymethod not in {None, 3, 4}
    ):
        return ValidationResult(
            status="ERROR",
            category="MODEL_OPTIONS",
            code="scheme.incompatible",
            parameter="rslmethod-stabilitymethod",
            path="model.physics.stability",
            message=(
                f"stability ({stabilitymethod}) cannot be used with "
                f"roughness_sublayer ({rslmethod}): the roughness sublayer "
                "profile needs stability CN98 or BH71. Choose one of them, or "
                "roughness_sublayer: most."
            ),
        )

    elif stabilitymethod == 1 and rslmethod is None:
        return ValidationResult(
            status="ERROR",
            category="MODEL_OPTIONS",
            code=absent_field_code("model.physics.roughness_sublayer"),
            parameter="stabilitymethod-rslmethod",
            path="model.physics.roughness_sublayer",
            message="If stabilitymethod == 1, rslmethod parameter is required for atmospheric stability calculations",
            suggested_value="Set rslmethod to appropriate value",
        )

    return ValidationResult(
        status="PASS",
        category="MODEL_OPTIONS",
        code=CHECK_PASSED,
        parameter="rslmethod-stabilitymethod",
        message="rslmethod-stabilitymethod constraints satisfied",
    )


def validate_storageheatmethod_dependencies(
    storageheatmethod,
    ohmincqf,
    netradiationmethod=None,
    stebbsmethod=None,
):
    """
    Validate the dependency between StorageHeatMethod and OhmIncQf model options.

    Parameters
    ----------
    storageheatmethod : int
        The value of the StorageHeatMethod parameter.
    ohmincqf : int
        The value of the OhmIncQf parameter.
    netradiationmethod : int, optional
        The value of the NetRadiationMethod parameter.
    stebbsmethod : int, optional
        The composed STEBBS method value.

    Returns
    -------
    list of ValidationResult
        Validation results for the storage heat dependency checks.

    Notes
    -----
    - If StorageHeatMethod is 1 or 8, OhmIncQf 1 is a warning: the OHM
      coefficients must have been fitted to Q*+QF. The other methods do not
      read it. A missing or null OhmIncQf is not judged here.
    - StorageHeatMethod == 5 (EHC) runs with any NetRadiationMethod; only
      SPARTACUS codes resolve roof and wall facets.
    - If StorageHeatMethod == 7, NetRadiationMethod must be a SPARTACUS code
      and STEBBS must be active.
    """
    storageheatmethod = _method_code(storageheatmethod, "storage_heat")
    ohmincqf = _method_code(ohmincqf, "ohm_inc_qf")
    netradiationmethod = _method_code(netradiationmethod, "net_radiation")
    stebbsmethod = _method_code(stebbsmethod, "stebbs")

    results: List[ValidationResult] = []

    if not is_ohm_inc_qf_read(storageheatmethod):
        # #2363, #3054: only OHM (1) and DyOHM for buildings (8) read
        # ohm_inc_qf; the others skip its compatibility checks.
        results.append(
            ValidationResult(
                status="PASS",
                category="MODEL_OPTIONS",
                code=CHECK_PASSED,
                parameter="storageheatmethod-ohmincqf",
                message=(
                    f"StorageHeatMethod={storageheatmethod} does not read it; "
                    "OhmIncQf check skipped"
                ),
            )
        )
    elif ohmincqf is None:
        # gh#3197: there is no value to compare. Other rules report a missing,
        # null or unreadable one.
        results.append(
            ValidationResult(
                status="PASS",
                category="MODEL_OPTIONS",
                code=CHECK_PASSED,
                parameter="storageheatmethod-ohmincqf",
                message="ohm_inc_qf has no value; its compatibility check is skipped",
            )
        )
    elif storageheatmethod == 1 and ohmincqf == 1:
        results.append(
            ValidationResult(
                status="WARNING",
                category="MODEL_OPTIONS",
                code="scheme.coefficients_mismatch",
                parameter="storageheatmethod-ohmincqf",
                path="model.physics.ohm_inc_qf",
                message=(
                    "storage_heat is ohm and ohm_inc_qf is include, so OHM is "
                    "driven by Q*+QF. Its coefficients must have been fitted to "
                    "Q*+QF. Those in common use were mostly fitted to Q* alone; "
                    "with them the storage heat flux is too high where QF is "
                    "large, so use storage_heat: {ohm: {include_qf: false}} "
                    "unless yours were fitted to Q*+QF."
                ),
                suggested_value=(
                    "Use storage_heat: {ohm: {include_qf: false}} unless the "
                    "coefficients were fitted to Q*+QF."
                ),
            )
        )
    elif storageheatmethod == 8 and ohmincqf == 1:
        results.append(
            ValidationResult(
                status="WARNING",
                category="MODEL_OPTIONS",
                code="scheme.coefficients_mismatch",
                parameter="storageheatmethod-ohmincqf",
                path="model.physics.ohm_inc_qf",
                message=(
                    "storage_heat is dyohm_building and ohm_inc_qf is include, "
                    "so OHM is driven by Q*+QF for every surface except "
                    "buildings, whose DyOHM does not use QF. The OHM "
                    "coefficients must have been fitted to Q*+QF. Those in "
                    "common use were mostly fitted to Q* alone; with them the "
                    "storage heat flux is too high where QF is large, so use "
                    "ohm_inc_qf: exclude unless yours were fitted to Q*+QF."
                ),
                suggested_value=(
                    "Use ohm_inc_qf: exclude unless the coefficients were "
                    "fitted to Q*+QF."
                ),
            )
        )
    else:
        results.append(
            ValidationResult(
                status="PASS",
                category="MODEL_OPTIONS",
                code=CHECK_PASSED,
                parameter="storageheatmethod-ohmincqf",
                message="StorageHeatMethod-OhmIncQf compatibility validated",
            )
        )

    if storageheatmethod == 5:
        # EHC runs with either radiation scheme (gh#1574): SPARTACUS supplies
        # roof/wall facet radiation; otherwise all land covers are lumped
        # into one plan-area slab from their own thermal layers.
        if netradiationmethod is not None and netradiationmethod > 1000:
            message = "StorageHeatMethod EHC-SPARTACUS compatibility validated"
        else:
            message = (
                "StorageHeatMethod=5 (EHC) with a non-SPARTACUS "
                "NetRadiationMethod: all land covers, buildings included, "
                "are lumped into one plan-area slab using each land "
                "cover's thermal_layers; roof and wall layers are unused. "
                "Roof and wall facets are resolved only with SPARTACUS "
                "(NetRadiationMethod > 1000)."
            )
        results.append(
            ValidationResult(
                status="PASS",
                category="MODEL_OPTIONS",
                code=CHECK_PASSED,
                parameter="storageheatmethod-netradiationmethod",
                message=message,
            )
        )

    if storageheatmethod == 7:
        if check_dyohm_storage_net_radiation(
            storageheatmethod, netradiationmethod, site_name="model.physics"
        ):
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="MODEL_OPTIONS",
                    code="scheme.incompatible",
                    parameter="storageheatmethod-netradiationmethod",
                    path="model.physics.net_radiation",
                    message=(
                        "storage_heat: stebbs uses separate STEBBS roof and wall "
                        "temperatures and therefore requires a SPARTACUS-Surface "
                        "net_radiation option."
                    ),
                    suggested_value=(
                        "Set net_radiation to a SPARTACUS method, such as "
                        "net_radiation: {spartacus: {ldown: air}}."
                    ),
                )
            )
        else:
            results.append(
                ValidationResult(
                    status="PASS",
                    category="MODEL_OPTIONS",
                    code=CHECK_PASSED,
                    parameter="storageheatmethod-netradiationmethod",
                    message=(
                        "StorageHeatMethod STEBBS-SPARTACUS compatibility validated"
                    ),
                )
            )

        if stebbsmethod not in {1, 2}:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="MODEL_OPTIONS",
                    code="scheme.incompatible",
                    parameter="storageheatmethod-stebbsmethod",
                    path="model.physics.stebbs.enabled",
                    message=(
                        "model.physics.storage_heat: stebbs uses STEBBS storage heat and "
                        "requires STEBBS to be enabled."
                    ),
                    suggested_value="Set model.physics.stebbs.enabled=true.",
                )
            )
        else:
            results.append(
                ValidationResult(
                    status="PASS",
                    category="MODEL_OPTIONS",
                    code=CHECK_PASSED,
                    parameter="storageheatmethod-stebbsmethod",
                    message="StorageHeatMethod-STEBBS compatibility validated",
                )
            )

    return results


def validate_stebbs_qf_dependency(
    emissionsmethod, storageheatmethod, stebbsmethod, netradiationmethod
) -> list[ValidationResult]:
    """Validate the options STEBBS anthropogenic heat (``emissions == 7``) needs.

    Delegates the decision to
    ``validation.rules.hard_invariants.check_stebbs_qf_coupling`` so
    loading and the report share one authoritative rule (gh#2373).
    """
    emissions_code = _method_code(emissionsmethod, "emissions")
    if emissions_code != 7:
        return []
    violations = check_stebbs_qf_coupling(
        emissions_code,
        _method_code(storageheatmethod, "storage_heat"),
        _method_code(stebbsmethod, "stebbs"),
        _method_code(netradiationmethod, "net_radiation"),
    )
    if violations:
        return [ValidationResult.from_violation(v) for v in violations]
    return [
        ValidationResult(
            status="PASS",
            category="MODEL_OPTIONS",
            code=CHECK_PASSED,
            parameter="emissions-stebbs",
            message="STEBBS anthropogenic heat coupling validated",
        )
    ]


def validate_rcmethod_stebbs_dependency(rcmethod, stebbsmethod):
    """Validate that non-default RC/capacitance choices are used with STEBBS.

    Per #2363, subordinate STEBBS switches (including ``capacitance``) are
    ignored when STEBBS is disabled (``stebbsmethod == 0``).
    """
    rcmethod = _method_code(rcmethod, "capacitance")
    stebbsmethod = _method_code(stebbsmethod, "stebbs")

    if rcmethod in (None, 0) or stebbsmethod == 0:
        return []
    if stebbsmethod not in {1, 2}:
        return [
            ValidationResult(
                status="ERROR",
                category="MODEL_OPTIONS",
                code="scheme.incompatible",
                parameter="rcmethod-stebbsmethod",
                path="model.physics.stebbs.capacitance",
                message=(
                    "Non-default stebbs.capacitance (rcmethod) is only "
                    "meaningful when STEBBS is enabled."
                ),
                suggested_value="Set model.physics.stebbs.enabled=true, or use stebbs.capacitance=default.",
            )
        ]
    return [
        ValidationResult(
            status="PASS",
            category="MODEL_OPTIONS",
            code=CHECK_PASSED,
            parameter="rcmethod-stebbsmethod",
            message="RC/capacitance-STEBBS compatibility validated",
        )
    ]


def _locate_displaced_ohm_finding(results, written_paths):
    """Point a compatibility finding at a switch moved from a discarded selector."""
    switch = "model.physics.ohm_inc_qf"
    written = display_switch_path(switch, written_paths or {})
    if canonical_switch_path(written) != switch:
        for finding in results:
            if (
                finding.status != "PASS"
                and finding.parameter == "storageheatmethod-ohmincqf"
            ):
                finding.path = written


@RulesRegistry.add_rule(
    "option_dependencies",
    title="Compatible physics options",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=property_paths("land_cover.bldgs.sfr"),
    judges_together=field_paths(
        "model.physics.stebbs.{capacitance,enabled}",
        "model.physics.{emissions,net_radiation,ohm_inc_qf,roughness_sublayer,"
        "stability,storage_heat}",
    ),
    waits_for=(),
    depends_on=("physics_params",),
    switch_paths=(
        "model.physics.roughness_sublayer",
        "model.physics.stability",
        "model.physics.storage_heat",
        "model.physics.ohm_inc_qf",
        "model.physics.soil_moisture",
        "model.physics.net_radiation",
        "model.physics.stebbs.enabled",
        "model.physics.stebbs.capacitance",
        "model.physics.emissions",
    ),
    when_description="always",
    level="config_runnable",
    codes=("field.missing", "field.needed_by_scheme", "scheme.incompatible"),
    own_codes={
        "scheme.coefficients_mismatch": (
            "Selected option needs coefficients fitted for it, and the usual ones may "
            "not be."
        ),
    },
)
def validate_model_option_dependencies(context) -> List[ValidationResult]:
    """Validate the consistency of interdependent physics options.

    Checks combinations of physics options that cannot be used together, or
    that need supporting inputs.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    - ``stability: hoegstrom`` cannot be combined with a roughness-sublayer
      profile (``roughness_sublayer`` ``HF08`` or ``variable``); use ``CN98`` or
      ``BH71``, or ``MOST``.
    - When ``storage_heat`` is ``ohm`` or ``dyohm_building`` and
      ``ohm_inc_qf`` is ``include``, the OHM coefficients must have been
      fitted to Q*+QF. This is a warning, because the validator cannot tell
      how they were fitted. Under ``dyohm_building``, QF is used for every
      surface except buildings, once the DyOHM coefficients of the buildings
      have been calculated for the first time (after the first day).
    - Where ``ohm_inc_qf`` is left out or null, it is reported as missing, not
      as a clash.
    - The soil-moisture method must be consistent with the soil
      observation inputs it needs.
    - SPARTACUS radiation cannot be combined with observed storage heat
      and, where buildings are present, needs a facet-resolved storage-heat
      method (EHC or STEBBS).
    - STEBBS anthropogenic heat (``emissions: stebbs``) needs STEBBS storage
      heat, an enabled STEBBS model and SPARTACUS radiation.
    """

    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    physics = view.physics
    if physics.rejected:
        return []

    results = []
    rslmethod = physics.code("roughness_sublayer")
    stabilitymethod = physics.code("stability")
    storageheatmethod = physics.read("storage_heat")
    ohmincqf = physics.read("ohm_inc_qf")
    netradiationmethod = physics.read("net_radiation")
    stebbsmethod = physics.stebbs_method
    rcmethod = _switch(view, "capacitance") if stebbsmethod else None
    emissionsmethod = physics.code("emissions", 2)

    # RSL method and stability method dependencies
    result = validate_rslmethod_dependency(
        rslmethod=rslmethod, stabilitymethod=stabilitymethod
    )
    if result is not None:
        results.append(result)

    # Storage heat method and OhmIncQf compatibility check
    storage_results = validate_storageheatmethod_dependencies(
        storageheatmethod=storageheatmethod,
        ohmincqf=ohmincqf,
        netradiationmethod=netradiationmethod,
        stebbsmethod=stebbsmethod,
    )
    _locate_displaced_ohm_finding(
        storage_results, getattr(context, "written_switch_paths", None)
    )
    results.extend(storage_results)

    # RC/capacitance method and STEBBS compatibility check
    results.extend(
        validate_rcmethod_stebbs_dependency(
            rcmethod=rcmethod,
            stebbsmethod=stebbsmethod,
        )
    )

    # soil_observation_consistency owns the observed-soil block.

    # SPARTACUS and storage heat method dependency (gh#1834)
    buildings = view.any_buildings_present()
    if buildings is not None:
        results.extend(
            validate_spartacus_dependencies(
                bldgs_present=buildings,
                netradiationmethod=netradiationmethod,
                storageheatmethod=storageheatmethod,
            )
        )

    # STEBBS anthropogenic heat coupling (gh#2373)
    results.extend(
        validate_stebbs_qf_dependency(
            emissionsmethod=emissionsmethod,
            storageheatmethod=storageheatmethod,
            stebbsmethod=stebbsmethod,
            netradiationmethod=netradiationmethod,
        )
    )

    return results


def _site_results(violations, site) -> list[ValidationResult]:
    """Convert kernel violations for one site into catalogue results."""
    return [
        ValidationResult.from_violation(
            replace(v, site_index=site.index, site_gridid=site.model_gridiv)
        )
        for v in violations
    ]


#: The building value that the variable RSL method needs.
_RSL_INPUTS = property_paths("land_cover.bldgs.faibldg")
#: ``surface_inputs_present`` reports what this option needs.
_FRONTAL_AREA_INDEX = ("model.physics.frontal_area_index",)


def _when_rsl_chosen(view: TypedConfigView) -> bool:
    """Guard: ``roughness_sublayer`` is given, as its default asks for nothing.

    An unusable option under an old name of the field leaves the default.
    """
    option, physics = "roughness_sublayer", view.physics
    return option in physics.raw or physics.code(option) is not None


@RulesRegistry.add_rule(
    "rsl_building_frontal_area",
    title="Building frontal area for RSL",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.roughness_sublayer"),
        *property_paths("land_cover.bldgs.sfr"),
    ),
    needs=_RSL_INPUTS,
    waits_for=what_decides(
        _RSL_INPUTS, apart_from=_FRONTAL_AREA_INDEX, looks_at=the_value
    ),
    depends_on=("physics_params",),
    when=_when_rsl_chosen,
    when_description="roughness_sublayer is variable",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def validate_rsl_building_frontal_area(context) -> list[ValidationResult]:
    """Require the building frontal area index under the variable RSL method.

    The variable roughness-sublayer method (``roughness_sublayer: variable``)
    reads the building frontal area index of every site with buildings, so each
    site whose ``land_cover.bldgs.sfr`` is above 0 must set ``faibldg``.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per missing field (empty when nothing is reported).
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    if context.model is not None and "roughness_sublayer" not in getattr(
        context.model.model.physics, "model_fields_set", ()
    ):
        return []  # the default of the model, which its user did not choose
    results: list[ValidationResult] = []
    for site in view.sites:
        path = f"sites[{site.index}].properties.land_cover.bldgs.faibldg"
        # Omitted and ``{}`` bldgs are model-default surfaces (sfr = 1/7).
        bldgs = site.model_surface("bldgs")
        if bldgs is None or not context.needs(path, apart_from=_FRONTAL_AREA_INDEX):
            continue
        faibldg = read_field(
            bldgs, "faibldg", default=site.surface_field("bldgs", {}, "faibldg")
        )
        if faibldg.for_kernel() is not None:
            continue
        violation = InvariantViolation(
            code=absent_field_code("properties.land_cover.bldgs.faibldg"),
            category="PHYSICS",
            parameter=path,
            message=(
                f"{site.model_name}: for rsl_method=2 and "
                f"bldgs.sfr={surface_fraction(bldgs)}, bldgs.faibldg must be set"
            ),
            suggested_value=(
                "Set land_cover.bldgs.faibldg, or choose another "
                "model.physics.roughness_sublayer method"
            ),
        )
        results.extend(_site_results([violation], site))
    return results


def _dyohm_parts(_site, _view):
    """Name each building input, so a wrong one does not hold back the others."""
    paths = {
        name: f"land_cover.bldgs.thermal_layers.{name}"
        for name in DYOHM_BUILDING_LAYERS_REQUIRED
    }
    for name, path in {**paths, "ratio": "lambda_c"}.items():
        yield name, ("model.physics.storage_heat", *property_paths(path))


def _reports_layers(site, path):
    """Return whether *path* is a list of building layers, or a null block of them."""
    if (
        len(path) in {5, 6}
        and path[:4] == ("properties", "land_cover", "bldgs", "thermal_layers")
        and path[4] in DYOHM_BUILDING_LAYERS_REQUIRED
    ):
        bldgs = surface_properties(site, "bldgs")
        layers = (
            None if bldgs is None else read_section(bldgs, "thermal_layers").mapping
        )
        return isinstance(layers, Mapping) and isinstance(
            layers.get(path[4]), (list, tuple)
        )
    return null_thermal_layers(site, path)


@RulesRegistry.add_rule(
    "dyohm_storage_inputs",
    title="DyOHM building inputs",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.storage_heat"),
    # The layers of the building go with its area ratio; those that EHC reads are
    # judged by ehc_facet_inputs_present.
    needs=property_paths("lambda_c"),
    judges_alone=property_paths("land_cover.bldgs.thermal_layers.{dz,k,rho_cp}"),
    waits_for=per_site(_dyohm_parts),
    reports_itself=_reports_layers,
    depends_on=("physics_params",),
    when_description="storage_heat set to building DyOHM (dyohm or dyohm_building)",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def validate_dyohm_storage_inputs(context) -> list[ValidationResult]:
    """Require the building inputs of building DyOHM storage heat.

    Building DyOHM (the ``storage_heat`` options ``dyohm`` and
    ``dyohm_building``) computes its coefficients from the building thermal
    layers and the building surface-to-plan-area ratio, so every site needs a
    ``land_cover.bldgs`` block whose ``thermal_layers`` ``dz``, ``k`` and
    ``rho_cp`` are non-empty lists of finite numbers, and a
    ``properties.lambda_c`` above 0.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per missing or invalid input (empty when nothing is
        reported).

    Notes
    -----
    - The STEBBS storage-heat method (``stebbs``) reads none of these inputs; its
      SPARTACUS-Surface requirement is checked by ``option_dependencies``.
    - An omitted ``lambda_c`` takes the schema default of 0, which building
      DyOHM refuses.
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    storage_code = storage_method(view.physics.raw)
    results: list[ValidationResult] = []
    for site in view.sites:
        site_name = site.model_name
        if read_section(site.raw, "properties").rejected or not context.needs(
            f"sites[{site.index}].properties.lambda_c"
        ):
            continue
        violations = []
        readable = tuple(
            arr
            for arr in DYOHM_BUILDING_LAYERS_REQUIRED
            if (site.index, arr) not in context.blocked_instances
        )
        if readable:
            building = read_section(site.raw, "properties", "land_cover", "bldgs")
            bldgs = building.or_default()
            thermal = read_section(bldgs, "thermal_layers")
            thermal_layers = thermal.mapping
            layers = {}
            if isinstance(thermal_layers, Mapping):
                for arr in readable:
                    layers[arr] = read_list(thermal_layers, arr).for_kernel()
            violations = check_dyohm_layers(
                storage_code,
                required_arrays=readable,
                bldgs_present=None
                if building.rejected or thermal.state == "malformed"
                else True,
                thermal_layers=layers or None,
                site_name=site_name,
                site_index=site.index,
            )
        if (site.index, "ratio") not in context.blocked_instances:
            from ...core.site import SiteProperties  # ruff: ignore[import-outside-top-level]

            lambda_c = read_field(
                site.properties,
                "lambda_c",
                default=SiteProperties.model_fields["lambda_c"].default,
            ).for_kernel()
            violations += check_dyohm_ratio(
                storage_code, lambda_c, site_name, site.index
            )
            violations += check_dyohm_lambda_c_positive(
                storage_code,
                lambda_c,
                site_label=format_site_label(
                    site.index,
                    site_name,
                    site.model_gridiv,
                ),
                site_index=site.index,
            )
        results.extend(_site_results(violations, site))
    return results


_SCHEME_FIELD_PATHS = tuple(
    f"model.physics.{name}" for name in ModelPhysics._SCHEME_GATED_PHYSICS_FIELDS
)


# The gated fields and ``storage_heat``, which decides whether they are read.
_SCHEME_INPUT_SPELLINGS = tuple(
    spelling
    for name in ("storage_heat", *ModelPhysics._SCHEME_GATED_PHYSICS_FIELDS)
    for spelling in spellings_of("ModelPhysics", name)
)


def _scheme_inputs(view):
    if view.physics.rejected:
        return {}, dict.fromkeys(_SCHEME_FIELD_PATHS, False)
    raw = view.physics.raw
    physics_doc = {
        "model": {
            "physics": {
                key: thaw_for_source_view(raw[key])
                for key in _SCHEME_INPUT_SPELLINGS
                if key in raw
            }
        }
    }
    with suppress(TypeError, ValueError):
        flatten_valid_selectors(physics_doc)
    flat_physics = physics_doc["model"]["physics"]
    if not isinstance(flat_physics, Mapping):
        flat_physics = {}
    graph = compile_activation_graph()
    src_view = source_view(physics_doc)
    return flat_physics, {
        path: graph.is_read(src_view, path) is True for path in _SCHEME_FIELD_PATHS
    }


def _when_scheme_fields(view):
    fields, active = _scheme_inputs(view)
    return any(active.values()) or any(
        is_non_finite_value(unwrap_entry(fields.get(name)))
        for name in ModelPhysics._SCHEME_GATED_PHYSICS_FIELDS
    )


@RulesRegistry.add_rule(
    "physics_scheme_fields_present",
    title="Physics scheme fields set",
    category="PHYSICS",
    blocking_class="invariant",
    reads=("model.physics.storage_heat",),
    judges_alone=_SCHEME_FIELD_PATHS,
    waits_for=(),
    depends_on=("physics_params",),
    when=_when_scheme_fields,
    switch_paths=(
        "model.physics.storage_heat",
        "model.physics.ehc_surface_coupling",
    ),
    when_description="an OHM or EHC field is read or non-finite",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "field.unknown",
        "scheme.unknown_name",
        "value.invalid",
        "value.not_allowed",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def validate_physics_scheme_fields_present(context) -> list[ValidationResult]:
    """Refuse null or non-finite scheme-gated physics fields.

    ``ohm_inc_qf`` (read by ``ohm`` and ``dyohm_building`` storage heat), ``ehc_surface_coupling`` and
    the implicit EHC controls and indoor resistances (read by EHC storage
    heat) cannot be null while their scheme reads them; when their scheme
    does not read them they must still not be NaN or infinite.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per refused field (empty when nothing is reported).

    Notes
    -----
    - An omitted field takes its schema default and is not checked.
    - A null ``ohm_inc_qf`` is reported by ``physics_params``, which owns the
      required physics switches, so this rule does not repeat it.
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    flat_physics, reads = _scheme_inputs(view)
    values: dict[str, object] = {}
    active: dict[str, bool] = {}
    for name, path in zip(
        ModelPhysics._SCHEME_GATED_PHYSICS_FIELDS, _SCHEME_FIELD_PATHS, strict=True
    ):
        if name not in flat_physics:
            continue
        is_active = reads[path]
        inner = unwrap_entry(flat_physics[name])
        if inner is None and is_active and name in REQUIRED_PHYSICS_OPTIONS:
            continue
        values[name] = inner
        active[name] = is_active
    return [
        ValidationResult.from_violation(v)
        for v in check_physics_scheme_fields(values, active)
    ]


def check_rcmethod2_facet(
    required_params, building_archetype, site_idx, site_gridid, facet
):
    """Validate required facet material parameters when ``capacitance == 2``."""
    from ...core.site import ArchetypeProperties  # ruff: ignore[import-outside-top-level]

    provided_facet = []
    results = []
    for param in required_params:
        value = read_field(
            building_archetype,
            param,
            Kind.FLOAT,
            default=ArchetypeProperties.model_fields[param].default,
        ).or_none()
        if value in (None, ""):
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="MODEL_OPTIONS",
                    code=absent_field_code(f"building_archetype.{param}"),
                    parameter=f"building_archetype.{param}",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=f"{param} must be provided and non-null when rcmethod == 2.",
                    suggested_value=f"Set {param} to a valid numeric value.",
                )
            )
        else:
            provided_facet.append(f"{param}={value}")
    if provided_facet:
        results.append(
            ValidationResult(
                status="WARNING",
                category="MODEL_OPTIONS",
                code="stebbs.facet_parameters_used",
                parameter=f"building_archetype.{facet.lower()}_external_parameters",
                path=f"building_archetype.{required_params[0]}",
                site_index=site_idx,
                site_gridid=site_gridid,
                message=f"The following {facet.lower()} material parameters will be used for parameterisation: {', '.join(provided_facet)}. Please check that these values are valid for your building material.",
                suggested_value=f"Review {facet.lower()} material properties for accuracy.",
            )
        )

    return results


def check_outercapfrac_facet(building_archetype, facet, site_idx, site_gridid):
    """Validate outer heat-capacity fraction for a facet when ``capacitance == 1``."""
    key = f"fraction_heat_capacity_{facet}_external"
    from ...core.site import ArchetypeProperties  # ruff: ignore[import-outside-top-level]

    entry = read_field(
        building_archetype, key, default=ArchetypeProperties.model_fields[key].default
    )
    facet_frac = entry.or_none()

    if facet_frac is None:
        # A value the reader refuses (NaN, text) is named as such, not as
        # absent (gh#2870).
        code = scalar_value_code(entry.raw, f"building_archetype.{key}")
        message = f"{key} must be non-null when rcmethod == 1."
        suggestion = f"Set {key} to a value between 0 and 1 (exclusive)."
    elif not (0 < facet_frac < 1):
        code = "value.out_of_range"
        message = (
            f"{key} value {facet_frac} is out of valid range (0, 1) when rcmethod == 1."
        )
        suggestion = f"Set {key} to a value strictly between 0 and 1."
    else:
        return None
    return ValidationResult(
        status="ERROR",
        category="MODEL_OPTIONS",
        parameter=f"building_archetype.{key}",
        site_index=site_idx,
        site_gridid=site_gridid,
        message=message,
        suggested_value=suggestion,
        code=code,
    )


@RulesRegistry.add_rule(
    "rcmethod",
    title="Material inputs for heat capacity",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths("sites.*.gridiv", "model.physics.stebbs.{capacitance,enabled}"),
    judges_alone=property_paths(
        "building_archetype.{conductivity_roof_outer,conductivity_wall_outer,"
        "density_roof_outer,density_wall_outer,fraction_heat_capacity_roof_external,"
        "fraction_heat_capacity_wall_external,specific_heat_capacity_roof_outer,"
        "specific_heat_capacity_wall_outer,thickness_roof_outer,thickness_wall_outer}",
    ),
    waits_for=field_paths("model.physics.stebbs.{enabled,capacitance}"),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
    switch_paths=("model.physics.stebbs.capacitance",),
    when_description="STEBBS enabled",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
    own_codes={
        "stebbs.facet_parameters_used": (
            "STEBBS is active alongside supplied facet material parameters that should "
            "be reviewed."
        ),
    },
)
def validate_model_option_rcmethod(context) -> List[ValidationResult]:
    """Validate building-material inputs for the STEBBS capacitance option.

    Applies when STEBBS is enabled. With ``capacitance: provided``, the outer
    heat-capacity fraction of the roof and of the wall must be provided and
    lie strictly between 0 and 1. With ``capacitance: parameterise``, the outer
    layer thickness, conductivity, density and specific heat capacity of the
    roof and wall must be provided and non-null, and the values that will be
    used are listed for review.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).
    """
    view = context.view
    if not _stebbs_enabled_flag(view.physics.raw):
        return []
    results = []
    for site in view.sites:
        building_archetype = read_section(
            site.raw, "properties", "building_archetype"
        ).or_default()
        if building_archetype is None:
            continue

        def needed(name, index=site.index):
            return context.needs(f"sites[{index}].properties.building_archetype.{name}")

        for facet in ("roof", "wall"):
            if needed(f"fraction_heat_capacity_{facet}_external"):
                result = check_outercapfrac_facet(
                    building_archetype=building_archetype,
                    facet=facet,
                    site_idx=site.index,
                    site_gridid=site.gridid,
                )
                if result is not None:
                    results.append(result)
            outer = [
                name
                for quantity in (
                    "thickness",
                    "conductivity",
                    "density",
                    "specific_heat_capacity",
                )
                if needed(name := f"{quantity}_{facet}_outer")
            ]
            if outer:
                results.extend(
                    check_rcmethod2_facet(
                        required_params=outer,
                        building_archetype=building_archetype,
                        site_idx=site.index,
                        site_gridid=site.gridid,
                        facet=facet,
                    )
                )

    return results


def validate_model_option_same_albedo_facet(site_data, facet, *, site_view=None):
    """Generate the advisory warning when ``same_albedo_<facet> == 0``."""
    if site_view is None:
        site_view = TypedConfigView.from_mapping({"sites": [site_data]}).sites[0]
    facet_lower = facet.lower()
    layers_label = f"{facet_lower}s"
    facetrefl_key = f"reflectivity_{facet_lower}_external"
    finding = check_same_surface_unchecked_advisory(
        site_view.name,
        param_name=f"same_albedo_{facet_lower}",
        layers_label=layers_label,
        property_name="albedo",
        archetype_label=facetrefl_key,
        layer_values=site_view.facet_layer_values(layers_label, "alb"),
        archetype_value=site_view.scalar(site_view.building_archetype, facetrefl_key),
        site_index=site_view.index,
        site_gridid=site_view.gridid,
    )
    return ValidationResult.from_advisory(finding)


@RulesRegistry.add_rule(
    "same_albedo",
    title="Facet albedos not checked",
    category="MODEL_OPTIONS",
    blocking_class="advisory",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.stebbs.enabled"),
        *property_paths(
            "building_archetype.{reflectivity_roof_external,"
            "reflectivity_wall_external}",
            "vertical_layers.roofs.*.alb",
            "vertical_layers.walls.*.alb",
        ),
    ),
    judges_alone=field_paths(
        "model.physics.stebbs.{same_albedo_roof,same_albedo_wall}",
    ),
    waits_for=("model.physics.stebbs.enabled",),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
    switch_paths=(
        "model.physics.stebbs.same_albedo_wall",
        "model.physics.stebbs.same_albedo_roof",
    ),
    when_description="STEBBS enabled",
    level="config_runnable",
    codes=("building.same_value_unchecked",),
)
def validate_model_option_same_albedo(context) -> List[ValidationResult]:
    """Advise when facet albedos are not checked against the archetype.

    Applies when STEBBS is enabled. When ``same_albedo_wall`` (or
    ``same_albedo_roof``) is ``disabled``, each site receives an advisory listing the
    vertical-layer wall (or roof) albedos and the archetype's external
    reflectivity, because their consistency is then not checked.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    if not _stebbs_enabled_flag(view.physics.raw):
        return []
    results = []
    same_albedo_roof = _switch(view, "same_albedo_roof")
    same_albedo_wall = _switch(view, "same_albedo_wall")

    if same_albedo_wall == 0:
        for site in view.sites:
            results.append(
                validate_model_option_same_albedo_facet(
                    site.raw, "Wall", site_view=site
                )
            )
    if same_albedo_roof == 0:
        for site in view.sites:
            results.append(
                validate_model_option_same_albedo_facet(
                    site.raw, "Roof", site_view=site
                )
            )

    return results


@RulesRegistry.add_rule(
    "same_emissivity",
    title="Facet emissivities not checked",
    category="MODEL_OPTIONS",
    blocking_class="advisory",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.stebbs.enabled"),
        *property_paths(
            "building_archetype.{emissivity_roof_external,emissivity_wall_external}",
            "vertical_layers.roofs.*.emis",
            "vertical_layers.walls.*.emis",
        ),
    ),
    judges_alone=field_paths(
        "model.physics.stebbs.{same_emissivity_roof,same_emissivity_wall}",
    ),
    waits_for=("model.physics.stebbs.enabled",),
    depends_on=("option_dependencies",),
    read_when_paths=("sites.*.properties.building_archetype.archetype_height",),
    switch_paths=(
        "model.physics.stebbs.same_emissivity_wall",
        "model.physics.stebbs.same_emissivity_roof",
    ),
    when_description="STEBBS enabled",
    level="config_runnable",
    codes=("building.same_value_unchecked",),
)
def validate_model_option_same_emissivity(context) -> List[ValidationResult]:
    """Advise when facet emissivities are not checked against the archetype.

    Applies when STEBBS is enabled. When ``same_emissivity_wall`` (or
    ``same_emissivity_roof``) is ``disabled``, each site receives an advisory listing
    the vertical-layer wall (or roof) emissivities and the archetype's
    external emissivity, because their consistency is then not checked.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    if not _stebbs_enabled_flag(view.physics.raw):
        return []
    results = []
    same_emissivity_roof = _switch(view, "same_emissivity_roof")
    same_emissivity_wall = _switch(view, "same_emissivity_wall")

    for switch_val, param_name, layers_label, arch_key, arch_label in (
        (
            same_emissivity_wall,
            "same_emissivity_wall",
            "walls",
            "emissivity_wall_external",
            latest_legacy_names("ArchetypeProperties")["emissivity_wall_external"],
        ),
        (
            same_emissivity_roof,
            "same_emissivity_roof",
            "roofs",
            "emissivity_roof_external",
            latest_legacy_names("ArchetypeProperties")["emissivity_roof_external"],
        ),
    ):
        if switch_val != 0:
            continue
        for site in view.sites:
            finding = check_same_surface_unchecked_advisory(
                site.name,
                param_name=param_name,
                layers_label=layers_label,
                property_name="emissivity",
                archetype_label=arch_label,
                layer_values=site.facet_layer_values(layers_label, "emis"),
                archetype_value=site.scalar(site.building_archetype, arch_key),
                site_index=site.index,
                site_gridid=site.gridid,
            )
            results.append(ValidationResult.from_advisory(finding))

    return results


_RSL_ZH_MIN = 2.0  # Minimum effective RSL canopy height [m] (suews_phys_rslprof.f95)


def initial_dectr_porosity(site) -> float:
    """Return the deciduous porosity a run starts with.

    An omitted ``porosity_id`` takes the state schema default, as a constructed
    model does.
    """
    init_dectr = unwrap_entry(site.initial_states.get("dectr"))
    porosity = (
        _as_float(get_value_safe(init_dectr, "porosity_id"))
        if isinstance(init_dectr, Mapping)
        else None
    )
    if porosity is None:
        porosity = InitialStateDectr.model_fields["porosity_id"].default
    return porosity


def porosity_note(context, site, porosity: float) -> str:
    """Say which porosity of the deciduous trees a finding is about.

    Nothing is said about the initial one, unless a saved state holds it.
    """
    if porosity != initial_dectr_porosity(site):
        return f" once the porosity of the deciduous trees reaches {porosity:.2g}"
    if context.judges_saved(site) and (site.surface_sfr("dectr") or 0.0) > 0.0:
        return (
            " with the porosity of the deciduous trees in the saved state, "
            f"{porosity:.4g}"
        )
    return ""


def seasonal_dectr_porosities(site) -> tuple[float, ...]:
    """Return the lowest and highest porosity deciduous trees can reach in a run.

    Mirrors ``update_Veg``, which keeps the porosity between
    ``porosity_min_deciduous`` and ``porosity_max_deciduous``, and within 0.1
    to 0.9. It moves the porosity only where ``lai_max`` is above ``lai_min``;
    otherwise the initial porosity, kept within the limits, is the only one.
    Empty without deciduous trees or without usable limits.
    """
    from ...core.site import LAIParams  # ruff: ignore[import-outside-top-level]

    dectr = site.model_surface("dectr")
    if not isinstance(dectr, Mapping) or not (site.surface_sfr("dectr") or 0.0) > 0.0:
        return ()
    lowest, highest = (
        _as_float(site.surface_field("dectr", dectr, key))
        for key in ("porosity_min_deciduous", "porosity_max_deciduous")
    )
    if lowest is None or highest is None or lowest > highest:
        return ()
    lowest, highest = max(lowest, 0.1), min(highest, 0.9)
    lai = read_section(dectr, "lai").mapping or {}
    lai_min, lai_max = (
        read_field(lai, key, default=LAIParams.model_fields[key].default).or_none()
        for key in ("lai_min", "lai_max")
    )
    if lai_min is not None and lai_max is not None and lai_max <= lai_min:
        kept = min(max(initial_dectr_porosity(site), lowest), highest)
        return kept, kept
    return lowest, highest


def _rsl_plan_areas(site, porosity_dectr: float) -> tuple[float, float, float]:
    """Return the building, evergreen and deciduous shares of the RSL plan area.

    Mirrors ``suews_phys_resist.f95``: tree fractions are weighted by one minus
    their porosity. A fraction with no usable value counts as zero.
    """
    return (
        max(site.surface_sfr("bldgs") or 0.0, 0.0),
        max(site.surface_sfr("evetr") or 0.0, 0.0) * (1.0 - POROSITY_EVETR),
        max(site.surface_sfr("dectr") or 0.0, 0.0) * (1.0 - porosity_dectr),
    )


def _morphology_number(value: object) -> float | None:
    """Leave boolean heights and frontal area indices to the model's type check."""
    return None if is_bool_scalar_or_wrapped(value) else _as_float(value)


def _effective_rsl_canopy_height(
    site, rslmethod_val: int | None, porosity_dectr: float
) -> float | None:
    """Return effective RSL canopy height ``zH_RSL`` when the RSL branch is active.

    Mirrors ``suews_phys_resist.f95`` (PAI and porosity-weighted ``Zh``) and
    ``suews_phys_rslprof.f95`` (``flag_RSL`` and ``zH_RSL = max(Zh, ZH_MIN)``).
    Returns ``None`` when MOST is selected, RSL activation conditions are not
    met, or a contributing surface has no height. Under forced RSL
    (``rslmethod_val == 1``) the kernel applies the ``ZH_MIN`` floor even with
    no buildings or trees (``PAI == 0``), so the floor is returned then too.
    """
    if rslmethod_val not in (1, 2):
        return None

    bldgs = site.model_surface("bldgs")
    evetr = site.model_surface("evetr")
    dectr = site.model_surface("dectr")

    bldgh = (
        _morphology_number(bldgs.get("bldgh")) if isinstance(bldgs, Mapping) else None
    )
    evetrh = (
        _morphology_number(get_value_safe(evetr, "height_evergreen_tree"))
        if isinstance(evetr, Mapping)
        else None
    )
    dectrh = (
        _morphology_number(get_value_safe(dectr, "height_deciduous_tree"))
        if isinstance(dectr, Mapping)
        else None
    )

    w_bldg, w_evetr, w_dectr = _rsl_plan_areas(site, porosity_dectr)
    pai = min(max(w_bldg + w_evetr + w_dectr, 0.0), 1.0)
    if pai <= 0.0:
        return _RSL_ZH_MIN if rslmethod_val == 1 else None

    # Require finite heights for every contributing roughness surface.
    if (
        (w_bldg > 0.0 and bldgh is None)
        or (w_evetr > 0.0 and evetrh is None)
        or (w_dectr > 0.0 and dectrh is None)
    ):
        return None

    zh = (
        (bldgh or 0.0) * w_bldg + (evetrh or 0.0) * w_evetr + (dectrh or 0.0) * w_dectr
    ) / pai
    if rslmethod_val == 2 and not (
        RSL_PAI_LOWER < pai < RSL_PAI_UPPER and zh > _RSL_ZH_MIN
    ):
        return None
    return max(zh, _RSL_ZH_MIN)


@RulesRegistry.add_rule(
    "forced_rsl_canopy",
    title="Canopy for the forced RSL profile",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    reads=field_paths("sites.*.{name,gridiv}"),
    judges_together=(
        "model.physics.roughness_sublayer",
        "sites.*.initial_states.dectr.porosity_id",
        *property_paths("land_cover.{bldgs,evetr,dectr}.sfr"),
    ),
    switch_paths=("model.physics.roughness_sublayer",),
    when=lambda view: view.physics.code("roughness_sublayer", 2) == 1,
    when_description="roughness_sublayer is HF08 (the forced RSL profile)",
    level="config_runnable",
    codes=("scheme.incompatible",),
)
def validate_forced_rsl_canopy(context) -> List[ValidationResult]:
    """Refuse the forced RSL profile on a site with no buildings or trees.

    The canopy drag length of the RSL profile divides by the plan area index of
    buildings and trees, so it has no value where that index is zero.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    - The plan area index adds ``bldgs.sfr`` and the tree fractions weighted by
      one minus their porosity.
    - A fraction that is null or not a number is left to the land-cover checks.
    """
    results: List[ValidationResult] = []
    for site in context.view.sites:
        fractions = [site.surface_sfr(name) for name in ("bldgs", "evetr", "dectr")]
        plan_areas = _rsl_plan_areas(site, initial_dectr_porosity(site))
        if None in fractions or sum(plan_areas) > 0.0:
            continue
        results.append(
            ValidationResult(
                status="ERROR",
                category="MODEL_OPTIONS",
                code="scheme.incompatible",
                parameter="roughness_sublayer",
                path="model.physics.roughness_sublayer",
                site_index=site.index,
                site_gridid=site.gridid,
                message=(
                    f"Site '{site.name}': roughness_sublayer (1) forces the RSL "
                    "profile, but the site has no buildings or trees (plan area "
                    "index 0). Use roughness_sublayer: variable or most."
                ),
            )
        )
    return results


def _highest_rsl_canopy(
    site, rslmethod_val: int | None
) -> tuple[float | None, float | None]:
    """Return the highest ``zH_RSL`` of a run and the deciduous porosity giving it.

    The canopy height rises or falls steadily with the porosity while the RSL
    branch is active. It is therefore highest at the start, at a limit of the
    porosity, or just inside the plan area index at which the branch switches.
    """
    initial = initial_dectr_porosity(site)
    porosities = [initial, *seasonal_dectr_porosities(site)]
    if len(porosities) > 1:
        lowest, highest = porosities[1:]
        w_bldg, w_evetr, _ = _rsl_plan_areas(site, initial)
        sfr_dectr = site.surface_sfr("dectr")
        for bound in (RSL_PAI_LOWER, RSL_PAI_UPPER):
            switch = 1.0 - (bound - w_bldg - w_evetr) / sfr_dectr
            porosities += [
                porosity
                for porosity in (switch - 1e-6, switch + 1e-6)
                if lowest <= porosity <= highest
            ]
    return max(
        (
            (height, porosity)
            for porosity in porosities
            if (height := _effective_rsl_canopy_height(site, rslmethod_val, porosity))
            is not None
        ),
        key=lambda pair: pair[0],
        default=(None, None),
    )


@RulesRegistry.add_rule(
    "forcing_height",
    title="Forcing measurement height",
    category="FORCING",
    blocking_class="invariant",
    reads=field_paths(
        "sites.*.{name,gridiv}",
        "model.physics.stebbs.enabled",
        "model.physics.{net_radiation,roughness_sublayer}",
    ),
    judges_alone=property_paths("z", "land_cover.bldgs.{bldgh,sfr}"),
    judges_together=(
        *field_paths("sites.*.initial_states.dectr.porosity_id"),
        *property_paths(
            "building_archetype.archetype_height",
            "land_cover.bldgs.bldgh",
            "land_cover.dectr.lai.{lai_max,lai_min}",
            "land_cover.dectr.{height_deciduous_tree,porosity_max_deciduous,"
            "porosity_min_deciduous}",
            "land_cover.evetr.height_evergreen_tree",
            "land_cover.{bldgs,evetr,dectr}.sfr",
            "vertical_layers.height",
            "z",
        ),
    ),
    waits_for=("model.physics.net_radiation",),
    depends_on=("land_cover",),
    switch_paths=(
        "model.physics.net_radiation",
        "model.physics.stebbs.enabled",
    ),
    when_description="sites with buildings (bldgs.sfr > 0) or with the RSL branch active",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "forcing.height_below_canopy",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
    own_codes={
        "forcing.height_unchecked": (
            "Forcing measurement height could not be checked against canopy height "
            "from the supplied inputs."
        ),
        "forcing.height_unusual": (
            "Forcing measurement height is outside the typical range for the "
            "configured canopy."
        ),
    },
)
def validate_forcing_height_vs_buildings(context) -> List[ValidationResult]:
    """Validate the forcing height against building and effective RSL canopy height.

    For each site with buildings, the forcing height ``z`` must be a finite
    number strictly above the mean building height ``bldgh`` (``z <= 0`` or
    ``z <= bldgh`` is an error). When the roughness sublayer (RSL) branch is
    active (``roughness_sublayer`` is ``HF08``, or ``variable`` selects it), ``z`` must
    also strictly exceed the porosity-weighted effective canopy height
    ``zH_RSL`` combining buildings and trees (matching kernel error 119).
    The canopy height changes with the leaves of deciduous trees, so it is the
    highest over the porosity they can reach during a run, whatever the season
    of the run. Other porosities than the initial one count only where the
    porosity can change, that is, where ``lai_max`` is greater than ``lai_min``.
    Recommended bounds lie between a lower and an upper multiple of ``bldgh``:
    the lower multiple is 2 when the building fraction ``sfr`` is below 0.35
    and 1.5 otherwise, and the upper multiple is 5. Values above the canopy
    floor but outside this envelope, as well as the same bounds applied to the
    maximum building height (the largest of ``bldgh``, the STEBBS
    ``archetype_height`` and the SPARTACUS top-layer height, where those
    schemes are active), give warnings.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    - Sites without buildings (``bldgs.sfr <= 0``) get no building-height
      checks, because there is no building height to scale ``z`` against.
      When the RSL branch is active they must still satisfy ``z > zH_RSL``;
      under forced RSL (``roughness_sublayer: HF08``) ``zH_RSL`` is at least
      2 m even with no buildings or trees.
    - Sites with no ``z`` are skipped; a missing ``bldgh`` or building
      ``sfr`` is reported as a warning.
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results: List[ValidationResult] = []

    stebbsmethod_val = view.physics.stebbs_method_int
    netradiationmethod_val = view.physics.code("net_radiation", 0)
    rslmethod_val = view.physics.code("roughness_sublayer", 2)

    for site in view.sites:
        site_idx = site.index
        site_gridid = site.gridid
        site_name = site.name

        raw_z = unwrap_entry(site.properties.get("z"))
        if raw_z is None:
            continue
        z = _as_float(raw_z)
        if z is None:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="FORCING",
                    code=scalar_value_code(raw_z, "z"),
                    parameter="properties.z",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Site '{site_name}': forcing height z={raw_z!r} must be a finite number."
                    ),
                    suggested_value="Provide a finite positive forcing height z (in metres).",
                )
            )
            continue

        zh_rsl, porosity_zh = _highest_rsl_canopy(site, rslmethod_val)
        zh_season = (
            "" if porosity_zh is None else porosity_note(context, site, porosity_zh)
        )

        bldgs = site.model_surface("bldgs")
        raw_height = bldgs.get("bldgh") if isinstance(bldgs, Mapping) else None
        bldgh = _morphology_number(raw_height)
        sfr = site.surface_sfr("bldgs")

        # A site without buildings (bldgs.sfr == 0) has no building height to
        # scale z against, though an active RSL branch still requires z > zH_RSL
        # (from trees, or the 2 m floor under forced RSL).
        if sfr is not None and sfr <= 0.0:
            if zh_rsl is not None and z <= zh_rsl:
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="FORCING",
                        code="forcing.height_below_canopy",
                        parameter="properties.z",
                        site_index=site_idx,
                        site_gridid=site_gridid,
                        message=(
                            f"Site '{site_name}': forcing height z={z} must exceed "
                            f"effective RSL canopy height zH_RSL={zh_rsl:.2f}{zh_season}."
                        ),
                        suggested_value=(
                            f"Increase z above effective RSL canopy height {zh_rsl:.2f} m."
                        ),
                    )
                )
            continue

        stebbs_height = None
        if stebbsmethod_val in (1, 2):
            stebbs_height = _as_float(site.building_archetype.get("archetype_height"))

        spartacus_top = None
        if netradiationmethod_val in SPARTACUS_METHODS:
            spartacus_top = site.last_nonzero_height()

        # --- Check for missing bldgh or sfr ---
        if bldgh is None or sfr is None:
            missing = []
            # A supplied boolean already has a type error. It is not missing.
            if bldgh is None and not is_bool_scalar_or_wrapped(raw_height):
                missing.append("land_cover.bldgs.bldgh")
            if sfr is None:
                missing.append("land_cover.bldgs.sfr")
            if not missing:
                continue
            results.append(
                ValidationResult(
                    status="WARNING",
                    category="FORCING",
                    code="forcing.height_unchecked",
                    parameter="properties.land_cover.bldgs",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Site '{site_name}': cannot validate forcing height z={z} against building height and sfr because {', '.join(missing)} is missing."
                    ),
                    suggested_value="Provide both land_cover.bldgs.bldgh and land_cover.bldgs.sfr to enable this check.",
                )
            )
            continue

        # --- Determine max building height ---
        # bldgh is guaranteed non-None here (checked above), so candidates is never empty
        candidates = [h for h in [bldgh, stebbs_height, spartacus_top] if h is not None]
        h_max = max(candidates)
        h_mean = bldgh  # mean building height is always bldgh

        # --- Determine allowed z range based on sfr ---
        if sfr < 0.35:
            min_factor = 2.0
        else:
            min_factor = 1.5
        max_factor = 5.0

        min_z_mean = min_factor * h_mean
        max_z_mean = max_factor * h_mean
        min_z_max = min_factor * h_max
        max_z_max = max_factor * h_max

        # --- Check z against building/RSL canopy height (ERROR) and recommended envelope (WARNING) ---
        if z <= 0.0 or z <= h_mean:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="FORCING",
                    code="forcing.height_below_canopy",
                    parameter="properties.z",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Site '{site_name}': forcing height z={z} must be greater than "
                        f"mean building height (bldgh={h_mean})."
                    ),
                    suggested_value=(
                        f"Increase z above mean building height {h_mean} "
                        f"(recommended >= {min_z_mean} for sfr={sfr})."
                    ),
                )
            )
        elif zh_rsl is not None and z <= zh_rsl:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="FORCING",
                    code="forcing.height_below_canopy",
                    parameter="properties.z",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Site '{site_name}': forcing height z={z} must exceed "
                        f"effective RSL canopy height zH_RSL={zh_rsl:.2f}{zh_season}."
                    ),
                    suggested_value=(
                        f"Increase z above effective RSL canopy height {zh_rsl:.2f} m."
                    ),
                )
            )
        elif z < min_z_mean:
            results.append(
                ValidationResult(
                    status="WARNING",
                    category="FORCING",
                    code="forcing.height_unusual",
                    parameter="properties.z",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Site '{site_name}': forcing height z={z} is below the recommended minimum ({min_factor}* mean building height = {min_z_mean}) for sfr={sfr}."
                    ),
                    suggested_value=f"Increase z to >= {min_z_mean} (mean building height={h_mean}, sfr={sfr})",
                )
            )
        elif z > max_z_mean:
            results.append(
                ValidationResult(
                    status="WARNING",
                    category="FORCING",
                    code="forcing.height_unusual",
                    parameter="properties.z",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Site '{site_name}': forcing height z={z} is above the recommended maximum ({max_factor}* mean building height = {max_z_mean})."
                    ),
                    suggested_value=f"Reduce z to <= {max_z_mean} (mean building height={h_mean}).",
                )
            )

        # --- Check z against the same range for a taller building (WARNING) ---
        if h_max == h_mean:
            continue
        if z < min_z_max:
            results.append(
                ValidationResult(
                    status="WARNING",
                    category="FORCING",
                    code="forcing.height_unusual",
                    parameter="properties.z",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Site '{site_name}': forcing height z={z} is below the recommended minimum ({min_factor}* max building height = {min_z_max}) for sfr={sfr}."
                    ),
                    suggested_value=f"Increase z to >= {min_z_max} (max building height={h_max}, sfr={sfr}).",
                )
            )
        elif z > max_z_max:
            results.append(
                ValidationResult(
                    status="WARNING",
                    category="FORCING",
                    code="forcing.height_unusual",
                    parameter="properties.z",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Site '{site_name}': forcing height z={z} is above the recommended maximum ({max_factor}* max building height = {max_z_max})."
                    ),
                    suggested_value=f"Reduce z to <= {max_z_max} (max building height={h_max}).",
                )
            )

    return results


@RulesRegistry.add_rule(
    "morphology",
    title="Building and tree morphology",
    category="LAND_COVER",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.frontal_area_index"),
        *property_paths("land_cover.{evetr,dectr}.sfr"),
    ),
    judges_alone=property_paths(
        "land_cover.bldgs.{bldgh,faibldg}",
        "land_cover.dectr.{fai_deciduous_tree,height_deciduous_tree}",
        "land_cover.evetr.{fai_evergreen_tree,height_evergreen_tree}",
    ),
    judges_together=property_paths(
        "land_cover.bldgs.{bldgh,faibldg,sfr}",
        "{n_buildings,surfacearea}",
    ),
    waits_for=(
        "model.physics.frontal_area_index",
        *property_paths("land_cover.{bldgs,evetr,dectr}.sfr"),
    ),
    depends_on=("land_cover",),
    switch_paths=("model.physics.frontal_area_index",),
    when_description="sites with buildings or trees (sfr > 0)",
    level="config_runnable",
    codes=(
        "land_cover.frontal_area",
        "value.out_of_range",
    ),
)
def validate_roughness_element_morphology(context) -> list[ValidationResult]:
    """Check plan fraction, height and frontal area index of buildings and trees.

    For buildings (``bldgs``), evergreen trees (``evetr``) and deciduous
    trees (``dectr``) with ``sfr > 0``, a height of zero is an error, and so
    is a frontal area index of zero when the model reads the supplied value
    (``frontal_area_index: observed``). Under that option, a building
    frontal area index far from the value the building geometry implies is a
    warning: the estimate is ``bldgh * sqrt(n_buildings * bldgs.sfr /
    surfacearea)`` for ``n_buildings`` square buildings, and the warning
    fires outside a factor 1.5 of it, or below the single-building value
    when ``n_buildings`` is 1. The rule reports the estimate and changes no
    value.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per finding (empty when nothing is reported).

    Notes
    -----
    - Missing heights and frontal area indices on active surfaces are
      reported by the ``land_cover`` rule, not here.
    - Surfaces with ``sfr`` of zero are not checked: the model ignores
      their height and frontal area index, and the ``land_cover`` rule
      already notes that their parameters are unused.
    - Tree frontal area indices get no geometry warning here. The
      ``macdonald_tree_frontal_area`` rule compares them with the crowns that
      their cover allows, for the one roughness method that reads them.
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results: list[ValidationResult] = []
    fai_is_read = view.physics.code("frontal_area_index", 0) == 0

    for site in view.sites:
        site_name = site.name
        bldgs_contradicted = False
        for surface, height_field, fai_field, label in ROUGHNESS_ELEMENT_FIELDS:
            surface_props = unwrap_entry(site.land_cover.get(surface))
            if not isinstance(surface_props, Mapping):
                continue
            violations = check_roughness_element_morphology(
                surface,
                sfr=_as_float(surface_props.get("sfr")),
                height=_morphology_number(get_value_safe(surface_props, height_field)),
                fai=_morphology_number(get_value_safe(surface_props, fai_field)),
                fai_is_read=fai_is_read,
                height_field=height_field,
                fai_field=fai_field,
                label=label,
                site_name=site_name,
            )
            results.extend(
                ValidationResult.from_violation(
                    replace(v, site_index=site.index, site_gridid=site.gridid)
                )
                for v in violations
            )
            bldgs_contradicted |= surface == "bldgs" and bool(violations)

        # The geometry estimate is meaningless once bldgh or faibldg is zero.
        if not fai_is_read or bldgs_contradicted:
            continue
        bldgs = site.model_surface("bldgs")
        if not isinstance(bldgs, Mapping):
            continue
        results.extend(
            ValidationResult.from_advisory(finding)
            for finding in check_building_fai_geometry_advisory(
                fai=_morphology_number(get_value_safe(bldgs, "faibldg")),
                height=_morphology_number(get_value_safe(bldgs, "bldgh")),
                sfr=_as_float(bldgs.get("sfr")),
                surface_area=_as_float(site.scalar(site.properties, "surfacearea")),
                n_buildings=_as_float(site.scalar(site.properties, "n_buildings")),
                site_name=site_name,
                site_index=site.index,
                site_gridid=site.gridid,
            )
        )

    return results
