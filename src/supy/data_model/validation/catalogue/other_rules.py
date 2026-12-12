from .rules_core import (
    RulesRegistry,
    ValidationContext,
    ValidationResult,
)
from ..applicability import extract_source_slice, thaw_for_source_view
from ..pipeline.document import is_ref_only, is_ref_wrapper, read_scalar, unwrap_entry
from ..read_conditions import compile_activation_graph
from ..source_values import source_view
from ...core.model import check_stream_chunk
from ...core.physics_families import flatten_physics_in_config
from ...core.state import SOILSTORE_DRY_START_MM, SurfaceInitialState
from ...core.type import (
    is_biogenic_co2_active,
    is_ohm_active_for_storage_heat,
    is_spartacus_active_for_net_radiation,
    resolve_emissions_code,
    resolve_snow_use_code,
    resolve_rsl_code,
    resolve_soil_moisture_code,
    resolve_storage_heat_code,
)
from ..core.yaml_helpers import (
    read_section,
    _unwrap_enum_scalar,
    DLSCheck,
    DSTSchedule,
    get_value_safe,
    resolve_dst_schedule,
)
from ..required_fields import (
    DRAINAGE_REQUIRED_EQUATIONS,
    DYOHM_BUILDING_METHODS,
)
from ..rules.advisory import (
    check_irrigation_season_advisory,
    check_observed_ldown_sample_forcing,
    check_output_provisional_groups,
    check_spartacus_lowest_layer_advisories,
)
from ..rules.hard_invariants import (
    LAND_COVER_SUM_AUTO_FIX_TOL,
    SPARTACUS_METHODS,
    OutputSiteClock,
    check_output_daylight_timezone,
    check_output_frequency_timestep,
    check_dls_doy_pair,
    check_irrigation_doy_pair,
    check_land_cover_fraction_sum,
    coerce_land_cover_fraction,
    is_modelled_irrigation_active,
)
from ..rules.land_cover_kernels import WATER_DISTRIBUTION_FIELDS
from ..rules.typed_view import (
    model_mapping,
    TypedConfigView,
    classify_entry,
    valid_wrapper_metadata,
    read_field,
    model_land_cover_fractions,
    is_absent_doy_mapping as _is_absent_doy_mapping,
)
from collections.abc import Mapping, Sequence
from typing import List, Optional, Union


# Alias retained for callers importing SFR_FRACTION_TOL from validation.catalogue.
SFR_FRACTION_TOL = LAND_COVER_SUM_AUTO_FIX_TOL


def _is_spartacus_enabled(yaml_data: Mapping) -> bool:
    return TypedConfigView.from_mapping(yaml_data).physics.is_spartacus_enabled


_OHM_SURFACE_FIELDS: frozenset[str] = frozenset({
    "ohm_coef",
    "ohm_threshsw",
    "ohm_threshwd",
    "ohm_threshold_summer_winter",
    "ohm_threshold_wet_dry",
})
_SNOW_SURFACE_FIELDS: frozenset[str] = frozenset({
    "snowpacklimit",
    "snowpack_limit",
})
_SOIL_OBS_SURFACE_FIELDS: frozenset[str] = frozenset({
    "soil_field_capacity",
})
_THERMAL_STORAGE_METHODS: frozenset[int] = frozenset({5, 6, 7, 8})
_BIOGENIC_CO2_LEAF_FIELDS: frozenset[str] = frozenset({
    "alpha_bioco2",
    "alpha_bio_co2",
    "alpha_enh_bioco2",
    "beta_bioco2",
    "beta_bio_co2",
    "beta_enh_bioco2",
    "min_res_bioco2",
    "theta_bioco2",
    "theta_bio_co2",
    "resp_a",
    "resp_b",
})
_BIOGENIC_SURFACE_TYPES: frozenset[str] = frozenset({"dectr", "evetr", "grass"})


def _surface_thermal_layer_contract(
    sh_code: int | None, surface_type: str
) -> tuple[bool, bool]:
    """Mirror ``SUEWSConfig._surface_thermal_layer_contract(sh_code, surface_type)``.

    Returns ``(require_all, check_supplied_k_cp)``:
    - ``(True, True)``: ``dz``, ``k``, and ``rho_cp`` are all required (EHC=5,
      DyOHM=6, method 7 non-bldgs, method 8 bldgs, or unresolved).
    - ``(False, False)``: ``thermal_layers`` is unused (method 7 bldgs,
      method 8 non-bldgs).
    - ``(False, True)``: ``dz`` is unused and ``k``/``rho_cp`` are optional
      when absent/null, but explicitly supplied ``k``/``rho_cp`` arrays are
      still consumed by diagnostic ``suews_update_tsurf_dyohm`` and validated.
    """
    if (
        sh_code is None
        or sh_code in (5, 6)
        or (sh_code == 7 and surface_type != "bldgs")
        or (sh_code == 8 and surface_type == "bldgs")
    ):
        return (True, True)
    if (sh_code == 7 and surface_type == "bldgs") or (
        sh_code == 8 and surface_type != "bldgs"
    ):
        return (False, False)
    return (False, True)


def _safe_resolve_selector(resolver, value, *, default=None):
    """Invoke a physics selector resolver safely, treating malformed/overflowing scalars as unknown."""
    try:
        return resolver(value)
    except (OverflowError, TypeError, ValueError):
        return default


def _safe_physics_value(physics: Mapping, key: str):
    """Read a physics selector, treating an invalid value as unknown.

    The land-cover rule reads selectors only to narrow which surface fields
    are required, so an invalid selector (reported by the rules that judge
    it) must not stop the fraction and parameter checks.
    """
    return _safe_resolve_selector(lambda p: get_value_safe(p, key), physics)


def _inactive_surface_skip_keys(
    physics: Mapping | None, surface_type: str
) -> frozenset[str]:
    """Return surface-level keys whose owning physical scheme is inactive (#2363)."""
    skip: set[str] = set()
    if surface_type == "water":
        skip.add("waterdist")
    if not isinstance(physics, Mapping) or not physics:
        return frozenset(skip)

    sh_code = _safe_resolve_selector(resolve_storage_heat_code, physics)
    if not is_ohm_active_for_storage_heat(sh_code):
        skip.update(_OHM_SURFACE_FIELDS)
    require_all_thermal, check_supplied_k_cp = _surface_thermal_layer_contract(
        sh_code, surface_type
    )
    if not require_all_thermal and not check_supplied_k_cp:
        skip.add("thermal_layers")

    snow_raw = _safe_physics_value(physics, "snow_use")
    if snow_raw is not None:
        snow_code = _safe_resolve_selector(resolve_snow_use_code, snow_raw)
        if snow_code == 0:
            skip.update(_SNOW_SURFACE_FIELDS)
    elif "snow_use" not in physics and "snowuse" not in physics:
        # Default snow_use is 0 (disabled).
        skip.update(_SNOW_SURFACE_FIELDS)

    smd_raw = _safe_physics_value(physics, "soil_moisture")
    if smd_raw is not None:
        smd_code = _safe_resolve_selector(resolve_soil_moisture_code, smd_raw)
        if smd_code is not None and smd_code != 1:
            skip.update(_SOIL_OBS_SURFACE_FIELDS)
    elif "soil_moisture" not in physics and "smdmethod" not in physics:
        skip.update(_SOIL_OBS_SURFACE_FIELDS)

    em_code = _safe_resolve_selector(resolve_emissions_code, physics)
    if surface_type in _BIOGENIC_SURFACE_TYPES and not is_biogenic_co2_active(em_code):
        skip.update(_BIOGENIC_CO2_LEAF_FIELDS)

    return frozenset(skip)


SPECIALISED_NULL_OWNERS = {
    "dyohm_storage_inputs": frozenset({"thermal_layers", "thermal_layers.dz", "thermal_layers.k", "thermal_layers.rho_cp"}),
    "rsl_building_frontal_area": frozenset({"faibldg"}),
    "drainage_coefficients": frozenset({"storage_drain_params.drain_coef_1", "storage_drain_params.drain_coef_2"}),
    "soil_observation_consistency": frozenset({"soil_depth", "soil_store_capacity", "soil_field_capacity"}),
}


def _specialised_null_paths(physics, surface, props):
    """Paths checked by an active specialist on this positive-area surface."""
    paths = {f"waterdist.{key}" for key in WATER_DISTRIBUTION_FIELDS}
    if surface == "bldgs":
        if _safe_resolve_selector(resolve_storage_heat_code, physics) in DYOHM_BUILDING_METHODS:
            paths.update(SPECIALISED_NULL_OWNERS["dyohm_storage_inputs"])
        if ("roughness_sublayer" in physics or "rslmethod" in physics) and _safe_resolve_selector(resolve_rsl_code, physics) == 2:
            paths.update(SPECIALISED_NULL_OWNERS["rsl_building_frontal_area"])
    if surface != "water":
        drain = model_mapping(props.get("storage_drain_params"))
        if isinstance(drain, Mapping) and read_field(drain, "drain_eq").or_none() in DRAINAGE_REQUIRED_EQUATIONS:
            paths.update(SPECIALISED_NULL_OWNERS["drainage_coefficients"])
        if _safe_resolve_selector(resolve_soil_moisture_code, _safe_physics_value(physics, "soil_moisture")) == 1:
            paths.update(SPECIALISED_NULL_OWNERS["soil_observation_consistency"])
    return paths


def _rejected_surface_child(key, value):
    if key == "ref":
        return True
    if key in {"lai", "lai_power", "waterdist", "thermal_layers", "storage_drain_params",
               "ohm_coef", "summer_dry", "summer_wet", "winter_dry", "winter_wet"}:
        return read_section(value).rejected
    return isinstance(value, Mapping) and "value" in value and not is_ref_wrapper(value)


def _check_surface_parameters(
    surface_props: dict,
    surface_type: str,
    *,
    physics: Mapping | None = None,
) -> List[str]:
    """Check for missing or empty parameters in a surface configuration mapping.

    When *physics* is provided, fields owned by inactive physical schemes
    (OHM under observed/EHC storage heat, ``thermal_layers`` outside
    EHC/DyOHM, ``snowpacklimit`` when snow is off, ``soil_field_capacity``
    when soil moisture is modelled, and biogenic CO2 when CO2 is disabled)
    are skipped per #2363.
    """
    missing_params = []
    skip_keys = _inactive_surface_skip_keys(physics, surface_type)
    owned = _specialised_null_paths(physics or {}, surface_type, surface_props)
    require_all_thermal = True
    check_supplied_k_cp = True
    if isinstance(physics, Mapping) and physics:
        require_all_thermal, check_supplied_k_cp = _surface_thermal_layer_contract(
            _safe_resolve_selector(resolve_storage_heat_code, physics), surface_type
        )

    def _check_recursively(props: Mapping, path: str = ""):
        for key, value in props.items():
            if key == "sfr" or key in skip_keys or _rejected_surface_child(key, value):
                continue

            current_path = f"{path}.{key}" if path else key

            if current_path in owned:
                continue
            if not require_all_thermal and check_supplied_k_cp:
                if not path and key == "thermal_layers" and (
                    value is None
                    or (
                        isinstance(value, Mapping)
                        and is_ref_wrapper(value)
                        and unwrap_entry(value) is None
                    )
                ):
                    continue
                if path == "thermal_layers":
                    if key == "dz":
                        continue
                    if key in ("k", "rho_cp"):
                        param_val = (
                            unwrap_entry(value)
                            if isinstance(value, Mapping) and is_ref_wrapper(value)
                            else value
                        )
                        if param_val is None:
                            continue
                        if param_val == "" or (
                            isinstance(param_val, (list, tuple))
                            and (
                                len(param_val) == 0
                                or any(v in (None, "") for v in param_val)
                            )
                        ):
                            missing_params.append(current_path)
                        continue

            if isinstance(value, Mapping):
                if is_ref_wrapper(value):
                    param_value = unwrap_entry(value)
                    if param_value in (None, "") or (
                        isinstance(param_value, (list, tuple))
                        and any(v in (None, "") for v in param_value)
                    ):
                        missing_params.append(current_path)
                else:
                    _check_recursively(value, current_path)
            elif value in (None, "") or (
                # ValidationContext freezes lists into tuples.
                isinstance(value, (list, tuple))
                and any(v in (None, "") for v in value)
            ):
                missing_params.append(current_path)

    _check_recursively(surface_props)
    return missing_params



@RulesRegistry.add_rule(
    "land_cover",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    physics=False,
    destructive=False,
    reads=(
        "model.physics",
        "sites.*.properties.land_cover",
        "sites.*.properties.vertical_layers",
        "sites.*.initial_states",
    ),
    depends_on=("physics_params",),
    when_description="always",
    level="config_runnable",
)
def validate_land_cover_consistency(context) -> List[ValidationResult]:
    """Validate land-cover fractions and the parameters of active surfaces.

    For each site, the surface fractions (``sfr``) of the seven land-cover
    types must sum to 1.0 within tolerance, and every surface with a
    nonzero fraction must carry the parameters SUEWS needs to model it.
    Biogenic CO2 parameters are required only when the emissions method
    enables biogenic CO2.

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
    - Fractions are read as the model builds them: an omitted surface, an
      empty ``{}`` surface or a surface without ``sfr`` contributes the
      model default 1/7, while an explicit ``null`` surface or ``sfr: null``
      contributes nothing.
    - A fraction sum within 1e-6 of 1.0 passes; a deviation up to 1e-4 is
      a non-blocking warning that ``--science-fixes apply`` can normalise;
      a larger deviation, or all fractions zero or missing, is an error.
    - A required parameter missing from a surface with ``sfr > 0`` is an
      error.
    - Parameters under a surface with ``sfr == 0`` are not validated; a
      warning notes that they are present but unused.
    - On an active non-water surface, an initial ``soilstore`` from zero to
      ``soil_store_capacity`` is valid. A supplied value below 10 mm on a
      positive capacity is kept and reported as a dry start (warning). When
      the capacity is below 10 mm, zero included, a null value or one above
      the capacity (including the 150 mm default of an omitted value) is an
      error that needs user input.
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []
    spartacus_enabled = view.physics.is_spartacus_enabled

    for site in view.sites:
        site_idx = site.index
        props = read_section(site.raw, "properties").or_default()
        if props is None:
            continue
        land_cover = props.get("land_cover")
        site_gridid = site.gridid
        fractions = model_land_cover_fractions(land_cover)

        if fractions is None:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="LAND_COVER",
                    parameter="land_cover",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        "land_cover must be an unwrapped mapping"
                        if isinstance(land_cover, Mapping) and "value" in land_cover
                        else "Missing land_cover block"
                    ),
                    suggested_value="Add land_cover configuration with surface fractions",
                )
            )
            continue

        # Fractions and surface mappings as the model builds them; each
        # surface's mapping is recorded in ``model_props`` as it is read.
        model_props = {}
        surface_types = []
        has_invalid_sfr = False
        for surf_name, raw_sfr, model_props[surf_name] in fractions:
            if read_section(land_cover, surf_name).state == "malformed":
                has_invalid_sfr = True
                continue
            if raw_sfr.state == "null":
                continue
            num_sfr = raw_sfr.or_none()
            if num_sfr is None:
                has_invalid_sfr = True
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="LAND_COVER",
                        parameter=f"{surf_name}.sfr",
                        site_index=site_idx,
                        site_gridid=site_gridid,
                        message=(
                            f"Supply a value for '{surf_name}.sfr'"
                            if raw_sfr.state == "placeholder"
                            else f"Surface fraction '{surf_name}.sfr' ({raw_sfr.raw!r}) is not a finite number"
                        ),
                        verdict="needs_input",
                        suggested_value="Set surface fraction to a finite number between 0.0 and 1.0",
                    )
                )
            else:
                surface_types.append((surf_name, num_sfr))

        if not has_invalid_sfr:
            sum_check = check_land_cover_fraction_sum(dict(surface_types))
            if sum_check.band == "auto_fix" and sum_check.violation is not None:
                effective_fixes = str(
                    getattr(context, "effective_fixes", "suggest") or "suggest"
                ).lower()
                if effective_fixes == "apply":
                    results.append(
                        ValidationResult(
                            status="INFO",
                            category="LAND_COVER",
                            parameter=sum_check.violation.parameter,
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=(
                                f"Surface fractions sum to {sum_check.total:.6f}; "
                                f"small drift within "
                                f"{LAND_COVER_SUM_AUTO_FIX_TOL:.1e} will be "
                                f"auto-normalised on {sum_check.max_surface}.sfr"
                            ),
                            code=sum_check.violation.code,
                            verdict="auto_fix",
                        )
                    )
                else:
                    results.append(
                        ValidationResult(
                            status=sum_check.severity,
                            category=sum_check.violation.category,
                            parameter=sum_check.violation.parameter,
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=sum_check.violation.message,
                            suggested_value=sum_check.violation.suggested_value,
                            code=sum_check.violation.code,
                            verdict="auto_fix",
                        )
                    )
            elif sum_check.band == "error" and sum_check.violation is not None:
                results.append(
                    ValidationResult(
                        status=sum_check.severity,
                        category=sum_check.violation.category,
                        parameter=sum_check.violation.parameter,
                        site_index=site_idx,
                        site_gridid=site_gridid,
                        message=sum_check.violation.message,
                        suggested_value=sum_check.violation.suggested_value,
                        code=sum_check.violation.code,
                    )
                )

        if spartacus_enabled:
            results.extend(
                ValidationResult.from_advisory(f)
                for f in check_spartacus_lowest_layer_advisories(
                    site, sfr_tol=SFR_FRACTION_TOL, spartacus_active=spartacus_enabled
                )
            )

        if view.physics.rejected:
            continue
        physics_raw = thaw_for_source_view(view.physics.raw)
        em_code = _safe_resolve_selector(resolve_emissions_code, physics_raw)
        biogenic_disabled = not is_biogenic_co2_active(em_code)

        for surface_type, sfr_value in surface_types:
            if sfr_value > 0:
                surface_props = model_props[surface_type]
                missing_params = _check_surface_parameters(
                    surface_props, surface_type, physics=physics_raw
                )

                if biogenic_disabled and surface_type in _BIOGENIC_SURFACE_TYPES:
                    missing_params = [
                        p
                        for p in missing_params
                        if p.split(".")[-1] not in _BIOGENIC_CO2_LEAF_FIELDS
                    ]

                for param_name in missing_params:
                    readable_message = (
                        f"Surface '{surface_type}' is active (sfr > 0) but parameter '{param_name}' "
                        f"is missing or null. Active surfaces require all their parameters to be "
                        f"properly configured for accurate simulation results."
                    )

                    actionable_suggestion = (
                        f"Set parameter '{param_name}' to an appropriate non-null value. "
                        f"Refer to SUEWS documentation for typical values for '{surface_type}' surfaces."
                    )

                    results.append(
                        ValidationResult(
                            status="ERROR",
                            category="LAND_COVER",
                            parameter=f"{surface_type}.{param_name}",
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=readable_message,
                            suggested_value=actionable_suggestion,
                        )
                    )

                if surface_type != "water":
                    results.extend(
                        _check_initial_soilstore(
                            site, surface_type, surface_props, site_idx, site_gridid
                        )
                    )

        zero_sfr_surfaces = [surf for surf, sfr in surface_types if sfr == 0]
        if zero_sfr_surfaces:
            for surf_type in zero_sfr_surfaces:
                param_list = []
                surf_props = model_props[surf_type]

                def collect_param_names(d: Mapping, prefix: str = ""):
                    for k, v in d.items():
                        if k == "sfr" or _rejected_surface_child(k, v):
                            continue
                        current_path = f"{prefix}.{k}" if prefix else k
                        if isinstance(v, Mapping) and not is_ref_wrapper(v) and not is_ref_only(v):
                            collect_param_names(v, current_path)
                        else:
                            param_list.append(current_path)

                if isinstance(surf_props, Mapping):
                    collect_param_names(surf_props)

                if param_list:
                    message = f"Parameters under sites.properties.land_cover.{surf_type} are not checked because '{surf_type}' surface fraction is 0."
                    param_names = ", ".join(map(str, param_list))
                    suggested_fix = f"Either set {surf_type} surface fraction > 0 to activate validation, or remove unused parameters: {param_names}"

                    results.append(
                        ValidationResult(
                            status="WARNING",
                            category="LAND_COVER",
                            parameter=f"land_cover.{surf_type}",
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=message,
                            suggested_value=suggested_fix,
                        )
                    )

    if not any(r.status == "ERROR" for r in results):
        results.append(
            ValidationResult(
                status="PASS",
                category="LAND_COVER",
                parameter="land_cover_validation",
                message="Land cover fractions and parameters validated successfully",
            )
        )

    return results


def _has_valid_coordinates(lat: object, lng: object) -> bool:
    """Return True when both coordinates are finite real numbers in valid ranges."""
    return (
        not isinstance(lat, bool)
        and isinstance(lat, (int, float))
        and -90 <= lat <= 90
        and not isinstance(lng, bool)
        and isinstance(lng, (int, float))
        and -180 <= lng <= 180
    )


def _half_configured_dls_result(
    *,
    site_idx: int,
    site_gridid: object,
    startdls: object,
    enddls: object,
    lat: object,
    lng: object,
    dls_year: Optional[int],
    dls_violations: Sequence[object],
    effective_fixes: str,
) -> ValidationResult:
    """Build the Phase B finding when only one of ``startdls`` / ``enddls`` is set."""
    present_key = "startdls" if startdls is not None else "enddls"
    missing_key = "enddls" if startdls is not None else "startdls"

    if not dls_violations and dls_year is not None and _has_valid_coordinates(lat, lng):
        try:
            schedule = resolve_dst_schedule(
                DLSCheck(lat=float(lat), lng=float(lng), year=dls_year)
            )
        except Exception:
            schedule = DSTSchedule(scan_complete=False)
        if schedule.has_multiple_periods:
            return ValidationResult(
                status="ERROR",
                category="GEOGRAPHY",
                parameter="anthropogenic_emissions.startdls,enddls",
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"Only {present_key} is set while {missing_key} is missing or null, "
                    f"and {schedule.describe_multiple_periods(dls_year)} which cannot be "
                    "represented by a single startdls/enddls pair - provide an explicit "
                    f"startdls/enddls pair, or remove {present_key} / set both to null "
                    "to disable daylight saving"
                ),
                suggested_value=(
                    "Provide an explicit startdls/enddls pair for the period of interest, "
                    f"or remove {present_key} / set both to null to disable daylight saving"
                ),
            )

        if schedule.has_non_hourly_dst:
            return ValidationResult(
                status="ERROR",
                category="GEOGRAPHY",
                parameter="anthropogenic_emissions.startdls,enddls",
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"Only {present_key} is set while {missing_key} is missing or null, "
                    f"and {schedule.describe_non_hourly_dst(dls_year)} which cannot be "
                    "represented by SUEWS's +1 h daylight saving shift - provide an "
                    f"explicit startdls/enddls pair, or remove {present_key} / set both "
                    "to null to disable daylight saving"
                ),
                suggested_value=(
                    "Provide an explicit startdls/enddls pair, or remove "
                    f"{present_key} / set both to null to disable daylight saving"
                ),
            )

        computed_val = schedule.end if missing_key == "enddls" else schedule.start
        if computed_val is not None:
            if effective_fixes == "apply":
                return ValidationResult(
                    status="INFO",
                    category="GEOGRAPHY",
                    parameter="anthropogenic_emissions.startdls,enddls",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Only {present_key} is set (missing {missing_key}); "
                        f"{missing_key}={computed_val} will be calculated from "
                        "site coordinates"
                    ),
                    suggested_value=computed_val,
                )
            return ValidationResult(
                status="ERROR",
                category="GEOGRAPHY",
                parameter="anthropogenic_emissions.startdls,enddls",
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"Only {present_key} is set while {missing_key} is missing or null "
                    "- provide both integer days of year (1-366), or set both to null "
                    "/ omit both to disable daylight saving"
                ),
                suggested_value=computed_val,
            )

        if schedule.has_no_dst:
            return ValidationResult(
                status="ERROR",
                category="GEOGRAPHY",
                parameter="anthropogenic_emissions.startdls,enddls",
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"Only {present_key} is set while {missing_key} is missing or null, "
                    f"and coordinates ({lat:.2f}, {lng:.2f}) have no daylight saving "
                    f"transition - remove {present_key} or set both to null to disable "
                    "daylight saving"
                ),
                suggested_value=(
                    f"Remove {present_key} (or set it to null) because this site has "
                    "no daylight saving transition"
                ),
            )

    return ValidationResult(
        status="ERROR",
        category="GEOGRAPHY",
        parameter="anthropogenic_emissions.startdls,enddls",
        site_index=site_idx,
        site_gridid=site_gridid,
        message=(
            f"Only {present_key} is set while {missing_key} is missing or null and "
            "daylight saving lookup is unavailable for this site - provide both "
            f"integer days of year (1-366), restore timezone lookup support, or "
            f"remove {present_key} / set both to null to disable daylight saving"
        ),
        suggested_value=(
            f"Set both startdls and enddls (1-366), restore timezone lookup "
            f"support, or remove {present_key} / set both to null to disable "
            "daylight saving"
        ),
    )


@RulesRegistry.add_rule(
    "geographic",
    category="GEOGRAPHY",
    blocking_class="invariant",
    fix="none",
    reads=(
        "model.control.start_time",
        "sites.*.properties.lat",
        "sites.*.properties.lng",
        "sites.*.properties.timezone",
        "sites.*.properties.anthropogenic_emissions",
    ),
    when_description="always",
    level="config_runnable",
)
def validate_geographic_parameters(context) -> List[ValidationResult]:
    """Validate site coordinates and related location parameters.

    For each site, latitude ``lat`` and longitude ``lng`` must be present,
    numeric and within range. A missing ``timezone`` is a warning, because
    it can be derived from the coordinates. The daylight-saving days
    ``startdls`` and ``enddls`` under ``anthropogenic_emissions`` are
    checked as a pair when given; a half-specified pair, or a location
    whose daylight-saving schedule has more than one period in the year,
    is reported.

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
    - ``lat`` must lie between -90 and 90 degrees.
    - ``lng`` must lie between -180 and 180 degrees.
    - A pass result is added for a site with no geographic errors.
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []
    effective_fixes = str(getattr(context, "effective_fixes", "suggest") or "suggest").lower()

    # Prefer the run year resolved on context (which already falls back to the
    # forcing when start_time is unset); fall back to raw start_time for direct
    # unit callers that omit model_year on context.
    dls_year = getattr(context, "model_year", None)
    if dls_year is None and view.start_time is not None:
        try:
            dls_year = int(str(view.start_time)[:4])
        except (TypeError, ValueError):
            dls_year = None

    for site in view.sites:
        site_idx = site.index
        props = site.properties
        site_gridid = site.gridid

        lat = site.scalar(props, "lat")

        if lat is None:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    parameter="lat",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message="Latitude is missing or null",
                    suggested_value="Set latitude value between -90 and 90 degrees",
                )
            )
        elif not isinstance(lat, (int, float)):
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    parameter="lat",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message="Latitude must be a numeric value",
                    suggested_value="Set latitude as a number between -90 and 90 degrees",
                )
            )
        elif not (-90 <= lat <= 90):
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    parameter="lat",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=f"Latitude {lat} is outside valid range [-90, 90]",
                    suggested_value="Set latitude between -90 and 90 degrees",
                )
            )

        lng = site.scalar(props, "lng")

        if lng is None:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    parameter="lng",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message="Longitude is missing or null",
                    suggested_value="Set longitude value between -180 and 180 degrees",
                )
            )
        elif not isinstance(lng, (int, float)):
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    parameter="lng",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message="Longitude must be a numeric value",
                    suggested_value="Set longitude as a number between -180 and 180 degrees",
                )
            )
        elif not (-180 <= lng <= 180):
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    parameter="lng",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=f"Longitude {lng} is outside valid range [-180, 180]",
                    suggested_value="Set longitude between -180 and 180 degrees",
                )
            )

        timezone = site.scalar(props, "timezone")

        if timezone is None:
            results.append(
                ValidationResult(
                    status="WARNING",
                    category="GEOGRAPHY",
                    parameter="timezone",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message="Timezone parameter is missing - will be calculated automatically from latitude and longitude (see updated parameters)",
                    suggested_value="Timezone will be set based on your coordinates. You can also manually set the timezone value if you prefer a specific UTC offset",
                )
            )

        anthro_emissions = site.anthropogenic_emissions
        if anthro_emissions:
            startdls = site.scalar(anthro_emissions, "startdls")
            enddls = site.scalar(anthro_emissions, "enddls")
            if _is_absent_doy_mapping(startdls):
                startdls = None
            if _is_absent_doy_mapping(enddls):
                enddls = None

            dls_violations, half_configured, _, _ = check_dls_doy_pair(
                startdls,
                enddls,
                model_year=dls_year,
                site_index=site_idx,
                site_gridid=site_gridid,
            )
            results.extend(ValidationResult.from_violation(v) for v in dls_violations)

            if half_configured:
                results.append(
                    _half_configured_dls_result(
                        site_idx=site_idx,
                        site_gridid=site_gridid,
                        startdls=startdls,
                        enddls=enddls,
                        lat=lat,
                        lng=lng,
                        dls_year=dls_year,
                        dls_violations=dls_violations,
                        effective_fixes=effective_fixes,
                    )
                )
            elif (
                not dls_violations
                and startdls is not None
                and enddls is not None
                and dls_year is not None
                and _has_valid_coordinates(lat, lng)
            ):
                try:
                    schedule = resolve_dst_schedule(
                        DLSCheck(lat=float(lat), lng=float(lng), year=dls_year)
                    )
                except Exception:
                    schedule = DSTSchedule(scan_complete=False)
                if schedule.has_multiple_periods:
                    results.append(
                        ValidationResult(
                            status="WARNING",
                            category="GEOGRAPHY",
                            parameter="anthropogenic_emissions.startdls,enddls",
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=(
                                "Unsupported multi-period daylight saving schedule: "
                                f"{schedule.describe_multiple_periods(dls_year)}, "
                                "which cannot be represented by a single startdls/enddls "
                                "pair - preserving existing startdls/enddls bounds "
                                "without automatic DST adjustment"
                            ),
                            suggested_value=(
                                "Keep your explicit startdls/enddls pair for the period "
                                "of interest, or set both to null to disable daylight saving"
                            ),
                        )
                    )
                elif schedule.has_non_hourly_dst:
                    results.append(
                        ValidationResult(
                            status="WARNING",
                            category="GEOGRAPHY",
                            parameter="anthropogenic_emissions.startdls,enddls",
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=(
                                "Unsupported non-hourly daylight saving schedule: "
                                f"{schedule.describe_non_hourly_dst(dls_year)}, which "
                                "cannot be represented by SUEWS's +1 h daylight saving "
                                "shift - preserving existing startdls/enddls bounds "
                                "without automatic DST adjustment"
                            ),
                            suggested_value=(
                                "Keep your explicit startdls/enddls pair, or set both "
                                "to null to disable daylight saving"
                            ),
                        )
                    )
                elif not schedule.scan_complete:
                    results.append(
                        ValidationResult(
                            status="INFO",
                            category="GEOGRAPHY",
                            parameter="anthropogenic_emissions.startdls,enddls",
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=(
                                "Daylight saving schedule lookup is unavailable for this "
                                "site - preserving configured startdls/enddls bounds"
                            ),
                        )
                    )

    error_count = sum(1 for r in results if r.status == "ERROR")
    if error_count == 0:
        results.append(
            ValidationResult(
                status="PASS",
                category="GEOGRAPHY",
                parameter="geographic_coordinates",
                message="Geographic coordinates validated successfully",
            )
        )

    return results


def validate_irrigation_doy(
    ie_start: Optional[Union[int, float]],
    ie_end: Optional[Union[int, float]],
    lat: float,
    model_year: int | None,
    site_name: str,
) -> List[ValidationResult]:
    """Validate irrigation DOY parameters using the shared kernel and seasonal advisories."""
    norm_start = None if _is_absent_doy_mapping(ie_start) else ie_start
    norm_end = None if _is_absent_doy_mapping(ie_end) else ie_end

    violations, ie_start_int, ie_end_int = check_irrigation_doy_pair(
        norm_start,
        norm_end,
        model_year=model_year,
        site_name=site_name,
    )
    if violations:
        return [ValidationResult.from_violation(v) for v in violations]

    if ie_start_int is None or ie_end_int is None:
        return []

    findings = check_irrigation_season_advisory(
        ie_start_int, ie_end_int, lat, site_name, model_year=model_year
    )
    return [ValidationResult.from_advisory(f) for f in findings]


@RulesRegistry.add_rule(
    "irrigation",
    category="IRRIGATION",
    blocking_class="invariant",
    fix="none",
    reads=("model.physics.water_use", "sites.*.properties.irrigation", "sites.*.properties.lat"),
    depends_on=("geographic",),
    read_when_paths=("sites.*.properties.irrigation.ie_start",),
    when_description="active modelled irrigation (water_use == 0 and any daywat == 1)",
    level="config_runnable",
)
def validate_irrigation_parameters(context) -> List[ValidationResult]:
    """Validate the irrigation window for sites with modelled irrigation.

    Applies only where irrigation is modelled (``water_use`` is 0 and
    irrigation is enabled on at least one day of the week through
    ``daywat``). The start and end days of the irrigation season,
    ``ie_start`` and ``ie_end``, are either both null (no irrigation
    window) or both integer days of the year: 1 to 365 in a non-leap
    model year, otherwise 1 to 366. Setting only one of them is an error.
    Outside the tropics, an advisory is added when a window falls outside
    the local warm season.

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
    if view.physics.rejected:
        return []
    model_year = context.model_year
    physics_raw = view.physics.raw
    if "water_use" in physics_raw or "waterusemethod" in physics_raw:
        water_use = view.physics.read("water_use")
    else:
        water_use = view.physics.read("water_use", 0)

    sites_is_mapping = isinstance(context.yaml_data.get("sites"), Mapping)
    graph = compile_activation_graph()
    src_view = None
    if not sites_is_mapping:
        working_doc = extract_source_slice(context.yaml_data)
        try:
            flatten_physics_in_config(working_doc)
        except (TypeError, ValueError):
            pass
        src_view = source_view(working_doc)

    results = []
    for site in view.sites:
        if sites_is_mapping:
            if not is_modelled_irrigation_active(water_use, site.irrigation):
                continue
        elif (
            graph.is_read(src_view, f"sites[{site.index}].properties.irrigation.ie_start")
            is not True
        ):
            continue
        site_name = site.name if site.raw.get("name") is not None or sites_is_mapping else f"site_{site.index}"
        lat = site.scalar(site.properties, "lat", 0.0)
        ie_start = site.scalar(site.irrigation, "ie_start")
        ie_end = site.scalar(site.irrigation, "ie_end")
        results.extend(
            validate_irrigation_doy(ie_start, ie_end, lat, model_year, site_name)
        )

    return results


@RulesRegistry.add_rule(
    "veg_albedo",
    category="SEASONAL",
    blocking_class="advisory",
    fix="none",
    reads=("sites.*.properties.land_cover", "sites.*.initial_states"),
    depends_on=("land_cover",),
    when_description="active vegetated surfaces (sfr > 0)",
    level="config_runnable",
)
def check_missing_vegetation_albedo(context) -> List[ValidationResult]:
    """Report vegetated surfaces whose initial albedo is unset.

    For each active evergreen-tree, deciduous-tree or grass surface
    (``sfr > 0``) whose initial-state ``alb_id`` is null, an informational
    notice states that the albedo will be derived from the leaf area index
    state when the configuration is loaded.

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
    results = []

    surface_labels = {
        "evetr": "evergreen trees",
        "dectr": "deciduous trees",
        "grass": "grass",
    }

    for site in view.sites:
        land_cover = site.land_cover
        initial_states = site.initial_states
        site_gridid = site.gridid

        for surf_key, surf_label in surface_labels.items():
            surf_props = land_cover.get(surf_key, {})
            surf_state = initial_states.get(surf_key, {})
            if not isinstance(surf_props, Mapping) or not surf_props:
                continue
            if not isinstance(surf_state, Mapping) or not surf_state:
                continue

            sfr_val = coerce_land_cover_fraction(site.exact_scalar(surf_props, "sfr"))
            if sfr_val is None or sfr_val <= 0:
                continue

            alb_val = site.exact_scalar(surf_state, "alb_id")
            if alb_val is not None:
                continue

            results.append(
                ValidationResult(
                    status="INFO",
                    category="SEASONAL",
                    parameter=f"{surf_key}.alb_id",
                    site_index=site.index,
                    site_gridid=site_gridid,
                    message=(
                        f"alb_id is null for {surf_label} (sfr={sfr_val}). "
                        "It will be auto-calculated from LAI state during "
                        "SUEWSConfig construction"
                    ),
                )
            )

    return results


#: Initial ``soilstore`` a non-water surface takes when the YAML omits it.
SOILSTORE_OMITTED_DEFAULT_MM = float(
    SurfaceInitialState.model_fields["soilstore"].default
)


def _check_initial_soilstore(
    site, surface_type: str, surface_props: Mapping, site_idx: int, site_gridid
) -> list[ValidationResult]:
    """Check one active non-water surface's initial ``soilstore`` against capacity.

    Any initial ``soilstore`` from zero to ``soil_store_capacity`` is valid
    (gh#2697). Below 10 mm on a positive capacity, an explicit value is kept
    and reported as a dry start (``WARNING``). When the capacity is below
    10 mm (zero included), a null value or one above the capacity, including
    the 150 mm default of an omitted value, cannot be repaired automatically
    and is reported as ``needs_input``; capacities of at least 10 mm are left
    to the ``soilstore_initialisation`` planner. The omitted default is
    evaluated so YAML and materialised model inputs agree.
    """
    cap_entry = (
        surface_props.get("soil_store_capacity")
        if "soil_store_capacity" in surface_props
        else surface_props.get("soilstorecap")
    )
    cap_val = read_field({"soil_store_capacity": cap_entry}, "soil_store_capacity").or_none()
    if cap_val is None or cap_val < 0.0:
        return []
    surf_state = read_section(site.raw, "initial_states", surface_type).or_default()
    if surf_state is None:
        return []
    if "soilstore" in surf_state:
        state_key = "soilstore"
        cur_entry = surf_state.get(state_key)
        omitted = False
    elif "soilstore_id" in surf_state:
        state_key = "soilstore_id"
        cur_entry = surf_state.get(state_key)
        omitted = False
    else:
        state_key = "soilstore"
        cur_entry = SOILSTORE_OMITTED_DEFAULT_MM
        omitted = True
    current = read_field({"soilstore": cur_entry}, "soilstore")
    if current.state in {"placeholder", "malformed"}:
        return []
    cur_val = current.or_none()
    parameter = f"initial_states.{surface_type}.{state_key}"

    if cap_val < SOILSTORE_DRY_START_MM and (
        current.state == "null" or (cur_val is not None and cur_val > cap_val)
    ):
        provenance_note = (
            f" (omitted {state_key} defaults to {SOILSTORE_OMITTED_DEFAULT_MM:g} mm)"
            if omitted
            else ""
        )
        current_label = "null" if current.state == "null" else f"{cur_val:g} mm"
        return [
            ValidationResult(
                status="ERROR",
                category="INITIAL_STATES",
                parameter=parameter,
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"Surface '{surface_type}' has initial {state_key} "
                    f"{current_label}{provenance_note} outside [0, {cap_val:g}] mm "
                    f"set by soil_store_capacity={cap_val:g} mm; cannot "
                    f"automatically initialise or clamp {state_key} without "
                    "user input."
                ),
                suggested_value=(
                    f"Set {state_key} to a value from 0 to {cap_val:g} mm "
                    "(0 when no soil store is modelled), or set "
                    "soil_store_capacity to cover it."
                ),
                verdict="needs_input",
            )
        ]

    if (
        not omitted
        and cur_val is not None
        and cap_val > 0.0
        and 0.0 <= cur_val < SOILSTORE_DRY_START_MM
        and cur_val <= cap_val
    ):
        return [
            ValidationResult(
                status="WARNING",
                category="INITIAL_STATES",
                parameter=parameter,
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"Surface '{surface_type}' starts with {state_key}="
                    f"{cur_val:g} mm, below {SOILSTORE_DRY_START_MM:g} mm, so "
                    f"its soil starts dry (soil_store_capacity={cap_val:g} mm). "
                    "The supplied value is kept."
                ),
                suggested_value=(
                    "No change needed if a dry start is intended; otherwise "
                    f"raise {state_key} towards soil_store_capacity."
                ),
            )
        ]
    return []


def _output(view: TypedConfigView) -> Mapping | None:
    return read_section(view.raw, "model", "control", "output").mapping


def _output_clock(output: Mapping | None) -> str | None:
    """Output accepts a plain clock enum, without a reference wrapper."""
    if output is None:
        return None
    reference = _unwrap_enum_scalar(output.get("timestamp_reference", "follow"))
    return str(reference) if isinstance(reference, str) else None


def _forcing_clock(view: TypedConfigView):
    forcing = read_section(view.raw, "model", "control", "forcing").or_default()
    if forcing is None:
        return None
    source = classify_entry(forcing.get("timestamp_reference", "local_standard_time")).or_none()
    return str(source) if isinstance(source, str) else None


def _control_result(status: str, path: str, message: str) -> ValidationResult:
    return ValidationResult(
        status,
        "MODEL_CONTROL",
        path.removeprefix("model.control."),
        path=path,
        message=message,
    )


@RulesRegistry.add_rule(
    "output_stream_chunk",
    category="MODEL_CONTROL",
    blocking_class="invariant",
    reads=(
        "model.control.output.stream_chunk",
        "model.control.output.freq",
        "model.control.output.timestamp_reference",
        "model.control.forcing.timestamp_reference",
    ),
    when=lambda view: (out := _output(view)) is not None and out.get("stream_chunk") is not None,
    when_description="output.stream_chunk is set",
)
def validate_output_stream_chunk(context: ValidationContext) -> list[ValidationResult]:
    """Check the output interval and both clocks in model validation order."""
    output = _output(context.view)
    if output is None:
        return []
    freq = read_field(output, "freq").or_none()
    reference = _output_clock(output)
    try:
        check_stream_chunk(freq, reference if reference is not None else "follow")
        source = _forcing_clock(context.view)
        if isinstance(reference, str) and isinstance(source, str):
            check_stream_chunk(freq, reference, source)
    except ValueError as exc:
        return [_control_result("ERROR", "model.control.output.stream_chunk", str(exc))]
    return []


@RulesRegistry.add_rule(
    "output_provisional_groups",
    category="MODEL_CONTROL",
    blocking_class="advisory",
    reads=("model.control.output.groups", "model.control.output.include_provisional"),
)
def validate_output_provisional_groups(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Warn when provisional output groups are requested without opt-in."""
    output = _output(context.view)
    if output is None:
        return []
    groups = thaw_for_source_view(output.get("groups"))
    if not isinstance(groups, (list, tuple)) or not all(
        isinstance(g, str) for g in groups
    ):
        return []
    include = read_field(output, "include_provisional", default=False).or_none()
    if include is None:
        return []
    message = check_output_provisional_groups(groups, include)
    return (
        [_control_result("WARNING", "model.control.output.groups", message)]
        if message
        else []
    )


@RulesRegistry.add_rule(
    "output_frequency_timestep",
    category="MODEL_CONTROL",
    blocking_class="invariant",
    reads=("model.control.output.freq", "model.control.tstep"),
)
def validate_output_frequency(context: ValidationContext) -> list[ValidationResult]:
    """Check output frequency against the model timestep."""
    # OutputControl.freq is a lax Optional[int]: true -> 1, false -> 0.
    output = _output(context.view)
    if output is None:
        return []
    freq = read_field(output, "freq").or_none()
    tstep = read_field(context.view.control.raw, "tstep", default=300).or_none()
    if tstep is None:
        return []
    try:
        check_output_frequency_timestep(freq, tstep)
    except ValueError as exc:
        return [_control_result("ERROR", "model.control.output.freq", str(exc))]
    return []


def _uses_local_clock(view: TypedConfigView) -> bool:
    return _output_clock(_output(view)) in {"local_standard_time", "daylight"}


@RulesRegistry.add_rule(
    "output_daylight_timezone",
    category="MODEL_CONTROL",
    blocking_class="invariant",
    reads=(
        "model.control.output.timestamp_reference",
        "sites.*.name",
        "sites.*.properties.timezone",
        "sites.*.properties.anthropogenic_emissions.startdls",
        "sites.*.properties.anthropogenic_emissions.enddls",
    ),
    when=_uses_local_clock,
    when_description="output.timestamp_reference is local_standard_time or daylight",
)
def validate_output_daylight(context: ValidationContext) -> list[ValidationResult]:
    """Report zero offsets and missing daylight-saving dates together."""
    clocks = []
    for site in context.view.sites:
        props = read_section(site.raw, "properties").or_default()
        anthro = read_section(props, "anthropogenic_emissions").or_default()
        if anthro is None:
            continue
        clocks.append(
            OutputSiteClock(
                site.model_name,
                read_field(props, "timezone", default=0).or_none(),
                read_scalar(anthro, "startdls"),
                read_scalar(anthro, "enddls"),
            )
        )
    notices, error = check_output_daylight_timezone(
        _output_clock(_output(context.view)), clocks
    )
    path = "model.control.output.timestamp_reference"
    results = [_control_result("WARNING", path, notice) for notice in notices]
    if error:
        results.append(_control_result("ERROR", path, error))
    return results


@RulesRegistry.add_rule(
    "net_radiation_observed_ldown_sample_forcing",
    category="MODEL_CONTROL",
    blocking_class="advisory",
    reads=("model.physics.net_radiation", "model.control.forcing.file"),
    switch_paths=("model.physics.net_radiation",),
    when=lambda view: view.physics.code("net_radiation") == 1,
    when_description="net_radiation uses observed Ldown (1)",
)
def validate_observed_ldown(context: ValidationContext) -> list[ValidationResult]:
    """Check the forcing filename for observed longwave radiation."""
    forcing = read_section(context.view.raw, "model", "control", "forcing").or_default()
    if forcing is None:
        return []
    filename = thaw_for_source_view(forcing.get("file", "forcing.txt"))
    if is_ref_wrapper(filename):
        if not valid_wrapper_metadata(filename):
            return []
        filename = unwrap_entry(filename)
    if isinstance(filename, (tuple, list)):
        filename = [_unwrap_enum_scalar(item) for item in filename]
    else:
        filename = classify_entry(filename).or_none()
        if not isinstance(filename, str):
            return []
    message = check_observed_ldown_sample_forcing(
        context.view.physics.code("net_radiation"), filename
    )
    return (
        [_control_result("WARNING", "model.control.forcing.file", message)]
        if message
        else []
    )
