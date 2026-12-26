from collections.abc import Mapping, Sequence
from typing import List, Optional, Union

from ...core.field_names import spellings_of
from ...core.model import check_stream_chunk
from ...core.state import SOILSTORE_DRY_START_MM, SurfaceInitialState
from ...core.type import (
    is_biogenic_co2_active,
    is_ohm_active_for_storage_heat,
    resolve_snow_use_code,
)
from ..applicability import (
    decide_rule_applicability,
    extract_source_slice,
    flatten_valid_selectors,
    inspect_switches,
    thaw_for_source_view,
)
from ..core.yaml_helpers import (
    DLSCheck,
    DSTSchedule,
    _unwrap_enum_scalar,
    read_section,
    resolve_dst_schedule,
)
from ..pipeline.document import (
    ConfigPatch,
    is_ref_only,
    is_ref_wrapper,
    read_scalar,
    unwrap_entry,
)
from ..pipeline.patches import (
    DAYLIGHT_SAVING_SOURCE,
    LAND_COVER_SOURCE,
    SOILSTORE_SOURCE,
    land_cover_drift_patch,
)
from ..read_conditions import absent_field_code, compile_activation_graph
from ..required_fields import (
    BUILDING_REQUIRED,
    BUILDING_REQUIRED_PROVIDED_FAI,
    DECIDUOUS_REQUIRED,
    DECIDUOUS_REQUIRED_PROVIDED_FAI,
    DRAINAGE_REQUIRED_EQUATIONS,
    DYOHM_BUILDING_METHODS,
    EVERGREEN_REQUIRED,
    EVERGREEN_REQUIRED_PROVIDED_FAI,
    LAI_CALCULATED_ONLY_REQUIRED,
    LAI_POWER_REQUIRED,
    LAI_REQUIRED,
    OHM_COEF_SEASONS,
    OHM_COEF_TERMS,
    SOIL_REQUIRED,
    WATER_DISTRIBUTION_REQUIRED,
)
from ..rules.advisory import (
    check_irrigation_season_advisory,
    check_observed_ldown_sample_forcing,
    check_output_provisional_groups,
    check_spartacus_lowest_layer_advisories,
)
from ..rules.facet_water_kernels import layers_carry_building_water
from ..rules.hard_invariants import (
    LAND_COVER_SUM_AUTO_FIX_TOL,
    OutputSiteClock,
    check_dls_doy_pair,
    check_irrigation_doy_pair,
    check_land_cover_fraction_sum,
    _IRRIGATION_WEEKDAYS,
    check_output_daylight_timezone,
    check_output_frequency_timestep,
    daywat_flag_message,
    initial_soilstore_condition,
    is_modelled_irrigation_active,
    resolve_water_use_code,
)
from ..rules.site_kernels import (
    daywat_flags_read,
    find_invalid_daywat_flags,
    scalar_value_code,
)
from ..rules.typed_view import (
    Kind,
    TypedConfigView,
    as_float as _as_float,
    classify_entry,
    model_number,
    weekday_number,
    is_absent_doy_mapping as _is_absent_doy_mapping,
    model_land_cover_fractions,
    read_field,
    read_selector,
    surface_fraction,
    valid_wrapper_metadata,
    validate_ref_tree,
)
from ..source_values import source_view
from ..problem_codes import CHECK_PASSED
from .field_paths import field_paths, property_paths
from .land_cover_rules import drain_equation, routing_block
from .rules_core import (
    RulesRegistry,
    ValidationContext,
    ValidationResult,
)
from pydantic import TypeAdapter, ValidationError

# Alias retained for callers importing SFR_FRACTION_TOL from validation.catalogue.
SFR_FRACTION_TOL = LAND_COVER_SUM_AUTO_FIX_TOL


_OHM_SURFACE_FIELDS: frozenset[str] = frozenset({
    "ohm_coef",
    *spellings_of("SurfaceProperties", "ohm_threshold_summer_winter"),
    *spellings_of("SurfaceProperties", "ohm_threshold_wet_dry"),
})
_SNOW_SURFACE_FIELDS: frozenset[str] = frozenset({
    *spellings_of("SurfaceProperties", "snowpack_limit"),
})
_SOIL_OBS_SURFACE_FIELDS: frozenset[str] = frozenset({
    "soil_field_capacity",
})
_THERMAL_STORAGE_METHODS: frozenset[int] = frozenset({5, 6, 7, 8})
_BIOGENIC_CO2_LEAF_FIELDS: frozenset[str] = frozenset({
    *spellings_of("VegetatedSurfaceProperties", "alpha_bio_co2"),
    "alpha_enh_bioco2",
    *spellings_of("VegetatedSurfaceProperties", "beta_bio_co2"),
    "beta_enh_bioco2",
    "min_res_bioco2",
    *spellings_of("VegetatedSurfaceProperties", "theta_bio_co2"),
    "resp_a",
    "resp_b",
})
_BIOGENIC_SURFACE_TYPES: frozenset[str] = frozenset({"dectr", "evetr", "grass"})
#: Paths whose absence another rule judges, by what the chosen schemes read:
#: ``surface_inputs_present``, ``ohm_coefficients_present``,
#: ``storage_capacity_present``, ``biogenic_co2_inputs_present`` and
#: ``active_scheme_nulls``. Such a null is no finding of ``land_cover``, nor is one
#: of ``store_min``, which loading and the structure check name. A block
#: ``lai_power`` that is null itself stays with ``land_cover``.
_ABSENCE_JUDGED_ELSEWHERE: frozenset[str] = frozenset({
    *_OHM_SURFACE_FIELDS,
    *(f"ohm_coef.{season}" for season in OHM_COEF_SEASONS),
    *(f"ohm_coef.{s}.{term}" for s in OHM_COEF_SEASONS for term in OHM_COEF_TERMS),
    *_BIOGENIC_CO2_LEAF_FIELDS,
    *SOIL_REQUIRED,
    *BUILDING_REQUIRED,
    *BUILDING_REQUIRED_PROVIDED_FAI,
    *EVERGREEN_REQUIRED,
    *EVERGREEN_REQUIRED_PROVIDED_FAI,
    *DECIDUOUS_REQUIRED,
    *DECIDUOUS_REQUIRED_PROVIDED_FAI,
    "lai",
    *(f"lai.{field}" for field in (*LAI_REQUIRED, *LAI_CALCULATED_ONLY_REQUIRED)),
    *(f"lai.lai_power.{field}" for field in LAI_POWER_REQUIRED),
    *(f"storage_drain_params.{f}" for f in ("store_cap", "store_max", "store_min")),
})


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


def _inactive_surface_skip_keys(
    physics: Mapping | None, surface_type: str
) -> frozenset[str]:
    """Return surface-level keys whose owning physical scheme is inactive (#2363)."""
    skip: set[str] = set()
    if surface_type == "water":
        skip.add("waterdist")
    if physics is None:
        return frozenset(skip)

    sh_code = read_selector(physics, "storage_heat", 1)
    if not is_ohm_active_for_storage_heat(sh_code):
        skip.update(_OHM_SURFACE_FIELDS)
    require_all_thermal, check_supplied_k_cp = _surface_thermal_layer_contract(
        sh_code, surface_type
    )
    if not require_all_thermal and not check_supplied_k_cp:
        skip.add("thermal_layers")

    if read_selector(physics, "snow_use", 0) == 0:
        skip.update(_SNOW_SURFACE_FIELDS)
    if read_selector(physics, "soil_moisture", 0) not in (None, 1):
        skip.update(_SOIL_OBS_SURFACE_FIELDS)

    em_code = read_selector(physics, "emissions", 2)
    if surface_type in _BIOGENIC_SURFACE_TYPES and not is_biogenic_co2_active(em_code):
        skip.update(_BIOGENIC_CO2_LEAF_FIELDS)
    if (
        surface_type in _BIOGENIC_SURFACE_TYPES
        and read_selector(physics, "laimethod", 1) == 0
    ):
        skip.add("lai_power")

    return frozenset(skip)


def _surface_owners(physics, surface, props, soil_included):
    """Separate active specialist paths from coefficients with unknown activation."""
    owned, unknown = set(), set()
    if physics is None:
        return owned, unknown
    _, routing_owned = routing_block(props, surface)
    if routing_owned:
        owned.add("waterdist")
    if surface != "water":
        owned.update(
            f"waterdist.{k}" for k in WATER_DISTRIBUTION_REQUIRED.get(surface, ())
        )
        equation = drain_equation(props.get("storage_drain_params"))
        if equation is not None:
            owned.add("storage_drain_params.drain_eq")
            coefficients = (
                "storage_drain_params.drain_coef_1",
                "storage_drain_params.drain_coef_2",
            )
            if equation.value in DRAINAGE_REQUIRED_EQUATIONS:
                owned.update(coefficients)
            elif equation.value is None:
                unknown.update(coefficients)
        if soil_included and read_selector(physics, "soil_moisture") == 1:
            owned.update(("soil_depth", "soil_store_capacity", "soil_field_capacity"))
        snow_use = read_selector(physics, "snow_use", 0)
        if snow_use == 1:
            owned.update(_SNOW_SURFACE_FIELDS)
        elif snow_use is None:
            unknown.update(_SNOW_SURFACE_FIELDS)
    if (
        surface in _BIOGENIC_SURFACE_TYPES
        and read_selector(physics, "laimethod", 1) is None
    ):
        unknown.update((
            "lai.lai_power",
            "lai.lai_power.growth_gdd",
            "lai.lai_power.growth_lai",
            "lai.lai_power.senescence_lai",
            "lai.lai_power.senescence_sdd",
        ))
    if surface == "bldgs":
        if (
            read_selector(physics, "storage_heat") in DYOHM_BUILDING_METHODS
            and read_section(props, "thermal_layers").state != "malformed"
        ):
            owned.update((
                "thermal_layers",
                "thermal_layers.dz",
                "thermal_layers.k",
                "thermal_layers.rho_cp",
            ))
        if read_selector(physics, "roughness_sublayer") == 2 and classify_entry(
            props.get("faibldg")
        ).state in {"null", "placeholder"}:
            owned.add("faibldg")
    return owned, unknown


_SURFACE_BLOCKS = frozenset({
    "lai",
    "lai_power",
    "waterdist",
    "thermal_layers",
    "storage_drain_params",
    "ohm_coef",
    "summer_dry",
    "summer_wet",
    "winter_dry",
    "winter_wet",
})


def _rejected_surface_child(key, value):
    if key in _SURFACE_BLOCKS:
        return read_section(value).rejected
    return key == "ref" or (
        isinstance(value, Mapping)
        and "value" in value
        and not valid_wrapper_metadata(value)
    )


def _empty_leaf(value):
    if not validate_ref_tree(value):
        return True
    if isinstance(value, Mapping) and not is_ref_wrapper(value):
        return classify_entry(value).state == "placeholder"
    value = unwrap_entry(value)
    if isinstance(value, (tuple, list)):
        return not value or any(_empty_leaf(item) for item in value)
    return value is None or value == ""


def scan_surface(surface_props, surface_type, *, physics=None, soil_included=True):
    """Collect incomplete paths in traversal order, grouped by diagnostic owner."""
    reported, deferred, unreadable = [], [], []
    skip = _inactive_surface_skip_keys(physics, surface_type)
    owned, unknown = _surface_owners(
        physics, surface_type, surface_props, soil_included
    )
    optional = physics is not None and _surface_thermal_layer_contract(
        read_selector(physics, "storage_heat", 1), surface_type
    ) == (False, True)

    def visit(props, prefix=""):
        for key, value in props.items():
            if (
                prefix == "waterdist"
                and key not in WATER_DISTRIBUTION_REQUIRED.get(surface_type, ())
                and classify_entry(value).state == "null"
            ):
                continue
            if key in skip or key in ("sfr", "ref"):
                continue
            if (
                prefix == ""
                and classify_entry(value).state == "null"
                and (
                    key == "soil_density"
                    or (
                        surface_type == "water"
                        and key
                        in {
                            "soil_depth",
                            "soil_store_capacity",
                            "saturated_hydraulic_conductivity",
                            "soil_field_capacity",
                        }
                    )
                )
            ):
                continue
            path = f"{prefix}.{key}" if prefix else key
            if optional and (
                path == "thermal_layers.dz"
                or (
                    path
                    in {"thermal_layers", "thermal_layers.k", "thermal_layers.rho_cp"}
                    and classify_entry(value).state == "null"
                )
            ):
                continue
            if key in _SURFACE_BLOCKS and read_section(value).rejected:
                missing = True
            elif (
                isinstance(value, Mapping)
                and "value" not in value
                and not is_ref_only(value)
                and (value or key in _SURFACE_BLOCKS)
            ):
                if not valid_wrapper_metadata({"ref": value.get("ref")}):
                    reported.append(path)
                visit(value, path)
                continue
            else:
                missing = _empty_leaf(value) or (
                    key == "faibldg" and read_field(props, key).state == "malformed"
                )
            if missing:
                elsewhere = path in _ABSENCE_JUDGED_ELSEWHERE or (
                    # The run reads no drainage value of water.
                    surface_type == "water" and path.startswith("storage_drain_params")
                )
                bucket = (
                    deferred
                    if path in owned
                    or (
                        elsewhere
                        and classify_entry(value).state in {"null", "placeholder"}
                    )
                    else unreadable
                    if path in unknown
                    else reported
                )
                bucket.append(path)

    visit(surface_props)
    return reported, deferred, unreadable


def _surface_parameter_code(surface_props, surface_type, param_name):
    """Name the problem of a surface parameter :func:`scan_surface` reported.

    An empty leaf (null, empty or a placeholder) is named by its read
    condition. ``faibldg`` is also reported when its reader refuses the value
    (NaN or text); that value is named by :func:`scalar_value_code`, as the
    model route names it (gh#2870).
    """
    path = f"{surface_type}.{param_name}"
    if param_name == "faibldg":
        entry = read_field(surface_props, param_name)
        if entry.state == "malformed":
            return scalar_value_code(entry.raw, path)
    return absent_field_code(path)


def _check_surface_parameters(surface_props, surface_type, *, physics=None):
    """Return only missing parameters for which the aggregate owns the error."""
    return scan_surface(surface_props, surface_type, physics=physics)[0]


def _specialist_errors(context, view):
    """Track exact specialist findings, respecting each rule's activation."""
    rules = (
        "soil_depth_capacity",
        "morphology",
        "forcing_height",
        "water_distribution_routing",
        "drainage_coefficients",
        "vegetation_albedo_range",
        "deciduous_porosity_range",
        "vegetation_lai_max_positive",
        "dyohm_storage_inputs",
        "rsl_building_frontal_area",
        "soil_observation_consistency",
    )
    inspection = inspect_switches(view.raw)
    return {
        (row.site_index, row.parameter)
        for rule in rules
        if decide_rule_applicability(
            RulesRegistry.get_metadata(rule), view, inspection=inspection
        ).value
        == "applies"
        for row in RulesRegistry.rules[rule](context)
        if row.status == "ERROR"
    }


@RulesRegistry.add_rule(
    "land_cover",
    title="Land cover fractions and parameters",
    category="LAND_COVER",
    blocking_class="invariant",
    fix="none",
    physics=False,
    destructive=False,
    reads=(
        *field_paths(
            "sites.*.gridiv",
            "model.physics.{emissions,laimethod,net_radiation,roughness_sublayer,"
            "snow_use,soil_moisture,storage_heat}",
            "sites.*.initial_states.{evetr,dectr,grass,bsoil}.snowfrac",
        ),
        *property_paths(
            "land_cover.<land>.storage_drain_params.drain_eq",
            "land_cover.<surface>.waterdist.{to_<surface>,to_runoff,to_soilstore}",
            "land_cover.<land>.snowpack_limit",
            "land_cover.<surface>.{soil_density,soil_field_capacity}",
            # Not judged for water: null passes, and only an empty text, which
            # the type check refuses as well, is reported as missing.
            "land_cover.water.{saturated_hydraulic_conductivity,soil_depth,"
            "soil_store_capacity}",
            "soil_observation",
        ),
    ),
    judges_alone=property_paths(
        "land_cover.<surface>.ohm_coef.{summer_dry,summer_wet,winter_dry,"
        "winter_wet}.{a1,a2,a3}",
        "land_cover",
        "land_cover.<surface>.{ohm_coef,storage_drain_params,thermal_layers}",
        "land_cover.<vegetated>.lai",
        "land_cover.<vegetated>.lai.lai_power",
        "land_cover.<surface>.ohm_coef.{summer_dry,summer_wet,winter_dry,winter_wet}",
        "land_cover.<surface>.storage_drain_params.{drain_coef_1,drain_coef_2}",
        "land_cover.water.storage_drain_params.drain_eq",
        "land_cover.<surface>.storage_drain_params.{store_cap,store_max,store_min}",
        "land_cover.<surface>.thermal_layers.{dz,k,rho_cp}",
        "land_cover.<surface>.{emis,irrigation_fraction,ohm_threshold_summer_winter,"
        "ohm_threshold_wet_dry,sfr,state_limit,wet_threshold}",
        "land_cover.<land>.{saturated_hydraulic_conductivity,soil_depth,"
        "soil_store_capacity}",
        "land_cover.water.snowpack_limit",
        "land_cover.<vegetated>.lai.lai_power.{growth_gdd,growth_lai,senescence_lai,"
        "senescence_sdd}",
        "land_cover.<vegetated>.lai.{base_temperature,base_temperature_senescence,"
        "gdd_base,gdd_full,lai_max,lai_min,lai_type,sdd_base,sdd_full}",
        "land_cover.<vegetated>.{alb_max,alb_min,alpha_bio_co2,alpha_enh_bioco2,"
        "beta_bio_co2,beta_enh_bioco2,ie_a,ie_m,max_conductance,min_res_bioco2,resp_a,"
        "resp_b,theta_bio_co2}",
        "land_cover.bldgs.{bldgh,faibldg}",
        "land_cover.dectr.{capacity_max_deciduous,capacity_min_deciduous,"
        "fai_deciduous_tree,height_deciduous_tree,porosity_max_deciduous,"
        "porosity_min_deciduous}",
        "land_cover.evetr.{fai_evergreen_tree,height_evergreen_tree}",
        "land_cover.water.flowchange",
        "land_cover.{paved,bldgs,bsoil,water}.alb",
    ),
    judges_together=(
        *field_paths("sites.*.initial_states.<land>.soilstore"),
        *property_paths(
            "land_cover.<surface>.sfr",
            "land_cover.<land>.soil_store_capacity",
            "vertical_layers.{building_frac,veg_frac}",
        ),
    ),
    waits_for=(),
    depends_on=("physics_params",),
    when_description=(
        "always (per-site surface scanning runs when land_cover is valid "
        "and model.physics is resolved)"
    ),
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "land_cover.all_fractions_zero",
        "land_cover.fraction_drift",
        "land_cover.fraction_sum",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
    own_codes={
        "initial_state.soil_dry_start": (
            "Initial soil water store starts unusually dry relative to soil store "
            "capacity."
        ),
        "land_cover.surface_inactive": (
            "Surface has zero fraction while carrying parameters beyond sfr."
        ),
        "spartacus.lowest_layer_mismatch": (
            "Lowest SPARTACUS vertical layer fraction does not match the surface plan "
            "fraction."
        ),
    },
)
def validate_land_cover_consistency(context) -> List[ValidationResult]:
    """Validate land-cover fractions and the parameters of active surfaces.

    For each site, the surface fractions (``sfr``) of the seven land-cover
    types must sum to 1.0 within tolerance, and a surface with a nonzero
    fraction must not set to null a parameter that has a default. A parameter
    without a default has a rule of its own, which knows what the chosen
    schemes read: ``surface_inputs_present``, ``ohm_coefficients_present``,
    ``storage_capacity_present``, ``drainage_coefficients`` and
    ``biogenic_co2_inputs_present``.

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
    - A null or empty parameter of a surface with ``sfr > 0`` is an error,
      unless no scheme reads it or another rule judges it.
    - When a surface has ``sfr == 0`` and carries parameters beyond ``sfr``,
      a non-blocking warning (no ``suggested_value``) notes that
      active-surface completeness checks skip it while active schemes may
      still validate or read parameters under it; it never recommends
      raising ``sfr`` or removing parameters.
    - On an active non-water surface, an initial ``soilstore`` from zero to
      ``soil_store_capacity`` is valid. A supplied value below 10 mm on a
      positive capacity is kept and reported as a dry start (warning). When
      the capacity is below 10 mm, zero included, a null value or one above
      the capacity (including the 150 mm default of an omitted value) is an
      error that needs user input. A store from a saved state is an error
      only above the capacity, and only where the model does not move the
      excess to runoff, as described below.
    - The soil store capacity of a surface with cover must not be negative.
      This applies to the paved, building, evergreen, deciduous, grass and
      bare soil surfaces, not to water, whose soil store is not used.
    - With snow on, the soil store that a paved or building surface starts
      with must not exceed the capacity of that surface. The same holds for
      an evergreen-tree, deciduous-tree, grass or bare soil surface that
      starts with ``snowfrac`` 1, whether or not it has a snowpack.
      ``--science-fixes apply`` lowers the store to a capacity of at least
      10 mm.
    - When a run continues from a saved state, a paved or building surface with
      a ``soil_store_capacity`` of 0 must not have soil water in the saved
      state, with snow on or off. This does not hold for a building whose
      soil water the model keeps on its roofs and walls (storage heat ``ehc``
      with SPARTACUS radiation and snow off).
    - With snow off, a paved or building surface must not start with more soil
      water than it can hold, unless another soil surface with cover can
      exchange water with it. That is any other surface apart from water with
      cover and a ``soil_store_capacity`` above zero. A building whose soil
      water the model keeps on its roofs and walls is not judged and does not
      count as another surface.
    - With SPARTACUS on, the building and the tree cover are compared with the
      lowest entry of ``building_frac`` and ``veg_frac`` in
      ``vertical_layers``; a difference is a non-blocking warning. A
      ``veg_frac`` that is left out is compared with the tree cover at its
      default of zeros, as if it were written out (#3081).
    """
    view = getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )
    results = []
    spartacus_enabled = view.physics.is_spartacus_enabled
    snow_use = resolve_snow_use_code(view.physics.read("snow_use", 0))
    snow_on = snow_use == 1
    water_on_layers = layers_carry_building_water(
        view.physics.code("storage_heat", 1),
        view.physics.code("net_radiation", 3),
        snow_use,
    )
    complete = not view.physics.rejected
    specialist_errors = _specialist_errors(context, view) if complete else set()

    for site in view.sites:
        site_idx = site.index
        props = read_section(site.raw, "properties").or_default()
        if props is None:
            complete = False
            continue
        section = read_section(props, "land_cover")
        land_cover = section.or_default()
        site_gridid = site.gridid
        fractions = model_land_cover_fractions(land_cover)

        if fractions is None:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="LAND_COVER",
                    code=(
                        "value.wrong_type"
                        if section.state == "malformed"
                        else absent_field_code("land_cover")
                    ),
                    parameter="land_cover",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        "land_cover must be an unwrapped mapping"
                        if section.state == "malformed"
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
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="LAND_COVER",
                        code="value.wrong_type",
                        parameter=surf_name,
                        site_index=site_idx,
                        site_gridid=site_gridid,
                        message=f"{surf_name} must be an unwrapped mapping",
                        verdict="needs_input",
                    )
                )
                continue
            if raw_sfr.state == "null":
                complete = False
                continue
            num_sfr = raw_sfr.or_none()
            if num_sfr is None:
                has_invalid_sfr = True
                results.append(
                    ValidationResult(
                        status="ERROR",
                        category="LAND_COVER",
                        code=(
                            absent_field_code(f"{surf_name}.sfr")
                            if raw_sfr.state == "placeholder"
                            else scalar_value_code(
                                raw_sfr.raw, f"{surf_name}.sfr"
                            )
                        ),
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
                            path=sum_check.violation.path,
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
                    drift_patch = land_cover_drift_patch(site_idx, fractions, sum_check)
                    results.append(
                        ValidationResult(
                            status=sum_check.severity,
                            category=sum_check.violation.category,
                            parameter=sum_check.violation.parameter,
                            path=sum_check.violation.path,
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=sum_check.violation.message,
                            suggested_value=sum_check.violation.suggested_value,
                            code=sum_check.violation.code,
                            verdict="auto_fix",
                            source=LAND_COVER_SOURCE,
                            patches=(drift_patch,) if drift_patch else (),
                        )
                    )
            elif sum_check.band == "error" and sum_check.violation is not None:
                results.append(
                    ValidationResult(
                        status=sum_check.severity,
                        category=sum_check.violation.category,
                        parameter=sum_check.violation.parameter,
                        path=sum_check.violation.path,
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
                    site,
                    sfr_tol=SFR_FRACTION_TOL,
                    spartacus_active=spartacus_enabled,
                    user_set_paths=getattr(context, "user_set_paths", None),
                )
            )

        if view.physics.rejected:
            continue
        exchanging = {
            name
            for name, sfr in surface_types
            if sfr > 0
            and name != "water"
            and not (name == "bldgs" and water_on_layers)
            and (
                (capacity := _soil_store_capacity(model_props[name])) is None
                or capacity > 0.0
            )
        }
        for surface_type, sfr_value in surface_types:
            if sfr_value > 0:
                surface_props = model_props[surface_type]
                missing_params, deferred, unreadable = scan_surface(
                    surface_props,
                    surface_type,
                    physics=view.physics.raw,
                    soil_included=read_section(props, "soil_observation").state
                    != "malformed",
                )
                if missing_params or deferred or unreadable:
                    complete = False

                for param_name in missing_params:
                    if (site_idx, f"{surface_type}.{param_name}") in specialist_errors:
                        continue
                    readable_message = (
                        f"Surface '{surface_type}' is active (sfr > 0) but parameter '{param_name}' "
                        f"is missing, null or malformed. Active surfaces require all their parameters to be "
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
                            code=_surface_parameter_code(
                                surface_props, surface_type, param_name
                            ),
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
                            site,
                            surface_type,
                            surface_props,
                            site_idx,
                            site_gridid,
                            sfr_value,
                            snow_on=snow_on,
                            fixes_applied=context.fixes_starting_values,
                            saved=context.judges_saved(site),
                            water_on_layers=water_on_layers
                            and surface_type == "bldgs",
                            exchanges=bool(exchanging - {surface_type}),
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
                        if (
                            isinstance(v, Mapping)
                            and not is_ref_wrapper(v)
                            and not is_ref_only(v)
                        ):
                            collect_param_names(v, current_path)
                        else:
                            param_list.append(current_path)

                if isinstance(surf_props, Mapping):
                    collect_param_names(surf_props)

                if param_list:
                    message = (
                        f"Surface '{surf_type}' at "
                        f"sites[{site_idx}].properties.land_cover.{surf_type} has "
                        "surface fraction 0; active-surface completeness checks "
                        "skip it, though active schemes may still validate or read "
                        "parameters under it."
                    )

                    results.append(
                        ValidationResult(
                            status="WARNING",
                            category="LAND_COVER",
                            code="land_cover.surface_inactive",
                            parameter=f"land_cover.{surf_type}",
                            site_index=site_idx,
                            site_gridid=site_gridid,
                            message=message,
                            suggested_value=None,
                        )
                    )

    if (
        complete
        and not any(r.status == "ERROR" for r in results)
        and not specialist_errors
    ):
        results.append(
            ValidationResult(
                status="PASS",
                category="LAND_COVER",
                code=CHECK_PASSED,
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
    missing_is_written: bool,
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
                code="geography.dls_incomplete",
                parameter="anthropogenic_emissions.startdls,enddls",
                path="anthropogenic_emissions",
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
                code="geography.dls_incomplete",
                parameter="anthropogenic_emissions.startdls,enddls",
                path="anthropogenic_emissions",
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
                    code="geography.dls_incomplete",
                    parameter="anthropogenic_emissions.startdls,enddls",
                    path="anthropogenic_emissions",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=(
                        f"Only {present_key} is set (missing {missing_key}); "
                        f"{missing_key}={computed_val} will be calculated from "
                        "site coordinates"
                    ),
                )
            return ValidationResult(
                status="ERROR",
                category="GEOGRAPHY",
                code="geography.dls_incomplete",
                parameter="anthropogenic_emissions.startdls,enddls",
                path="anthropogenic_emissions",
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"Only {present_key} is set while {missing_key} is missing or null "
                    "- provide both integer days of year (1-366), or set both to null "
                    "/ omit both to disable daylight saving"
                ),
                suggested_value=computed_val,
                source=DAYLIGHT_SAVING_SOURCE,
                patches=(
                    ConfigPatch(
                        path=(
                            f"sites[{site_idx}].properties"
                            f".anthropogenic_emissions.{missing_key}"
                        ),
                        action="set",
                        new_value=computed_val,
                        had_original=missing_is_written,
                    ),
                ),
            )

        if schedule.has_no_dst:
            return ValidationResult(
                status="ERROR",
                category="GEOGRAPHY",
                code="geography.dls_incomplete",
                parameter="anthropogenic_emissions.startdls,enddls",
                path="anthropogenic_emissions",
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
        code="geography.dls_incomplete",
        parameter="anthropogenic_emissions.startdls,enddls",
        path="anthropogenic_emissions",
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
    title="Site location",
    category="GEOGRAPHY",
    blocking_class="invariant",
    fix="none",
    reads=("sites.*.gridiv",),
    judges_alone=property_paths(
        "{lat,lng,timezone}",
        "anthropogenic_emissions.{enddls,startdls}",
    ),
    judges_together=(
        *field_paths("model.control.start_time"),
        *property_paths("{lat,lng}", "anthropogenic_emissions.{enddls,startdls}"),
    ),
    waits_for=("model.control.start_time",),
    when_description="always",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
    own_codes={
        "geography.dls_incomplete": (
            "Daylight saving configuration specifies only one of startdls and enddls."
        ),
        "geography.dls_lookup_unavailable": (
            "Daylight saving schedule lookup could not run for the site coordinates."
        ),
        "geography.dls_unsupported_schedule": (
            "Site timezone observes a daylight saving schedule not representable by a "
            "single startdls/enddls pair."
        ),
    },
)
def validate_geographic_parameters(context) -> List[ValidationResult]:
    """Validate site coordinates and related location parameters.

    For each site, latitude ``lat``, longitude ``lng`` and fixed UTC offset
    ``timezone`` must be present, numeric and within range; missing or null
    ``timezone`` is a blocking error, while ``dls_timezone_fix`` proposes the
    coordinate-derived UTC offset when an explicit ``timezone`` differs from
    the site's location. The daylight-saving days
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
    effective_fixes = str(
        getattr(context, "effective_fixes", "suggest") or "suggest"
    ).lower()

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
        props = read_section(site.raw, "properties").or_default()
        if props is None:
            continue
        site_gridid = site.gridid

        lat = model_number(site.scalar(props, "lat"), allow_bool=True)

        if lat is None:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    code=scalar_value_code(lat, "lat"),
                    parameter="lat",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message="Required field 'lat' is missing or null",
                    suggested_value="Set latitude value between -90 and 90 degrees",
                )
            )
        elif not isinstance(lat, (int, float)):
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    code=scalar_value_code(lat, "lat"),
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
                    code=scalar_value_code(lat, "lat"),
                    parameter="lat",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message=f"Latitude {lat} is outside valid range [-90, 90]",
                    suggested_value="Set latitude between -90 and 90 degrees",
                )
            )

        lng = model_number(site.scalar(props, "lng"), allow_bool=True)

        if lng is None:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    code=scalar_value_code(lng, "lng"),
                    parameter="lng",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message="Required field 'lng' is missing or null",
                    suggested_value="Set longitude value between -180 and 180 degrees",
                )
            )
        elif not isinstance(lng, (int, float)):
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="GEOGRAPHY",
                    code=scalar_value_code(lng, "lng"),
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
                    code=scalar_value_code(lng, "lng"),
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
                    status="ERROR",
                    category="GEOGRAPHY",
                    code=absent_field_code("timezone"),
                    parameter="timezone",
                    site_index=site_idx,
                    site_gridid=site_gridid,
                    message="Required field 'timezone' is missing or null",
                    suggested_value=(
                        "Set the fixed standard-time UTC offset in hours "
                        "(for example, 0 for UTC or 1 for CET)"
                    ),
                )
            )

        anthro_emissions = read_section(props, "anthropogenic_emissions").mapping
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
                        missing_is_written=(
                            "startdls" in anthro_emissions
                            and "enddls" in anthro_emissions
                        ),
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
                            code="geography.dls_unsupported_schedule",
                            parameter="anthropogenic_emissions.startdls,enddls",
                            path="anthropogenic_emissions",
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
                            code="geography.dls_unsupported_schedule",
                            parameter="anthropogenic_emissions.startdls,enddls",
                            path="anthropogenic_emissions",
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
                            code="geography.dls_lookup_unavailable",
                            parameter="anthropogenic_emissions.startdls,enddls",
                            path="anthropogenic_emissions",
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
                code=CHECK_PASSED,
                parameter="geographic_coordinates",
                message="Geographic coordinates validated successfully",
            )
        )

    return results


def _daywat_mapping(site) -> Mapping | None:
    """Return a site's ``irrigation.daywat`` mapping, or ``None`` if null or unusable."""
    props = site.raw.get("properties")
    irrigation = props.get("irrigation", {}) if isinstance(props, Mapping) else None
    if is_ref_wrapper(irrigation):
        irrigation = unwrap_entry(irrigation)
    daywat = irrigation.get("daywat", {}) if isinstance(irrigation, Mapping) else None
    if is_ref_wrapper(daywat):
        daywat = unwrap_entry(daywat)
    return daywat if isinstance(daywat, Mapping) else None


def _daywat_flag_results(site) -> list[ValidationResult]:
    """Refuse ``daywat`` flags other than 0 or 1 for one site (shared kernel)."""
    daywat = _daywat_mapping(site)
    if daywat is None:
        return []
    bad = {
        day: refusal
        for day in _IRRIGATION_WEEKDAYS
        for refusal in find_invalid_daywat_flags([
            (day, weekday_number(daywat.get(day)))
        ])
    }
    if not bad:
        return []
    message = daywat_flag_message(list(bad.values()))
    return [
        ValidationResult(
            status="ERROR",
            category="IRRIGATION",
            parameter="irrigation.daywat",
            site_index=site.index,
            site_gridid=site.model_gridiv,
            message=f"sites[{site.index}] ({site.model_name}): {message}",
            suggested_value=(
                "Set each weekday flag to 0 or 1, and give the fraction of "
                "properties irrigating in irrigation.daywatper"
            ),
            code="value.not_allowed",
            covered_switches=tuple(
                f"sites[{site.index}].properties.irrigation.daywat.{day}" for day in bad
            ),
            verdict="needs_input",
        )
    ]


def validate_irrigation_doy(
    ie_start: Optional[Union[int, float]],
    ie_end: Optional[Union[int, float]],
    lat: float | None,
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
    if lat is None or not -90 <= lat <= 90:
        return []

    findings = check_irrigation_season_advisory(
        ie_start_int, ie_end_int, lat, site_name, model_year=model_year
    )
    return [ValidationResult.from_advisory(f) for f in findings]


@RulesRegistry.add_rule(
    "irrigation_weekday_flags",
    title="Water use weekdays",
    category="IRRIGATION",
    blocking_class="invariant",
    fix="none",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.water_use"),
    judges_alone=property_paths("irrigation.daywat.<weekday>"),
    waits_for=("model.physics.water_use",),
    switch_paths=("model.physics.water_use",),
    when=lambda view: daywat_flags_read(
        resolve_water_use_code(view.physics.read("water_use", 0))
    ),
    when_description="modelled water use (water_use: modelled)",
    level="config_runnable",
    codes=("value.not_allowed",),
)
def validate_irrigation_weekday_flags(context) -> list[ValidationResult]:
    """Check every supplied weekday flag when water use is modelled.

    The engine reads each flag as an on/off switch. Each must be 0 or 1,
    even when no other weekday enables irrigation.
    """
    return [
        issue for site in context.view.sites for issue in _daywat_flag_results(site)
    ]


@RulesRegistry.add_rule(
    "irrigation",
    title="Irrigation season window",
    category="IRRIGATION",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.water_use"),
        *property_paths("irrigation.daywat.<weekday>"),
    ),
    judges_alone=property_paths("irrigation.{ie_end,ie_start}"),
    judges_together=(
        *field_paths("model.control.start_time"),
        *property_paths("irrigation.{ie_end,ie_start}", "lat"),
    ),
    waits_for=(
        *field_paths("model.physics.water_use", "model.control.start_time"),
        *property_paths("irrigation.daywat.<weekday>"),
    ),
    depends_on=("geographic",),
    read_when_paths=("sites.*.properties.irrigation.ie_start",),
    when_description="active modelled irrigation (water_use: modelled and any daywat == 1)",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
    own_codes={
        "irrigation.season_unusual": (
            "Irrigation start or end day of year is unusual for the site hemisphere."
        ),
        "irrigation.window_incomplete": (
            "Irrigation window specifies only one of ie_start and ie_end."
        ),
    },
)
def validate_irrigation_parameters(context) -> List[ValidationResult]:
    """Validate the irrigation window for sites with modelled irrigation.

    Applies only where irrigation is modelled (``water_use: modelled`` and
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
    if any(key in physics_raw for key in spellings_of("ModelPhysics", "water_use")):
        water_use = view.physics.read("water_use")
    else:
        water_use = view.physics.read("water_use", 0)

    sites_is_mapping = isinstance(context.yaml_data.get("sites"), Mapping)
    graph = compile_activation_graph()
    src_view = None
    if not sites_is_mapping:
        working_doc = extract_source_slice(context.yaml_data)
        try:
            flatten_valid_selectors(working_doc)
        except (TypeError, ValueError):
            pass
        src_view = source_view(working_doc)

    results = []
    for site in view.sites:
        props = read_section(site.raw, "properties").or_default()
        irrigation = read_section(props, "irrigation").or_default()
        if irrigation is None:
            continue
        if sites_is_mapping:
            if not is_modelled_irrigation_active(water_use, irrigation):
                continue
        elif (
            graph.is_read(
                src_view, f"sites[{site.index}].properties.irrigation.ie_start"
            )
            is not True
        ):
            continue
        site_name = (
            site.name
            if site.raw.get("name") is not None or sites_is_mapping
            else f"site_{site.index}"
        )
        lat = _as_float(site.scalar(props, "lat"), allow_bool=True)
        ie_start = site.scalar(irrigation, "ie_start")
        ie_end = site.scalar(irrigation, "ie_end")
        for result in validate_irrigation_doy(
            ie_start, ie_end, lat, model_year, site_name
        ):
            # The shared kernel names the site only in its labels; the
            # finding's path is placed under this site (gh#2871).
            if result.site_index is None:
                result.site_index = site.index
            results.append(result)

    return results


@RulesRegistry.add_rule(
    "veg_albedo",
    title="Initial vegetation albedo set",
    category="SEASONAL",
    blocking_class="advisory",
    fix="none",
    reads=(
        *field_paths("sites.*.gridiv"),
        *property_paths("land_cover.<vegetated>.sfr"),
    ),
    judges_alone=field_paths("sites.*.initial_states.<vegetated>.alb_id"),
    waits_for=field_paths(
        "sites.*.properties.land_cover.<vegetated>.sfr",
        "sites.*.initial_states.<vegetated>.alb_id",
    ),
    depends_on=("land_cover",),
    when_description="active vegetated surfaces (sfr > 0)",
    level="config_runnable",
    own_codes={
        "initial_state.computed_at_run": (
            "Initial state value is computed at run time and need not be supplied "
            "manually."
        ),
    },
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
        land_cover = read_section(site.raw, "properties", "land_cover").or_default()
        initial_states = read_section(site.raw, "initial_states").mapping
        if land_cover is None or initial_states is None:
            continue
        site_gridid = site.gridid

        for surf_key, surf_label in surface_labels.items():
            surf_props = site.model_surface(surf_key)
            surf_state = read_section(initial_states, surf_key).mapping
            if surf_props is None or surf_state is None:
                continue

            sfr_val = surface_fraction(surf_props)
            if sfr_val is None or sfr_val <= 0:
                continue

            alb_val = site.exact_scalar(surf_state, "alb_id")
            if alb_val is not None:
                continue

            results.append(
                ValidationResult(
                    status="INFO",
                    category="SEASONAL",
                    code="initial_state.computed_at_run",
                    parameter=f"{surf_key}.alb_id",
                    path=f"initial_states.{surf_key}.alb_id",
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


#: Surfaces that keep an initial ``soilstore`` above the capacity with snow on,
#: whatever their snow cover, and without snow where no other surface can exchange
#: soil water with them.
#: The vegetated and bare soil surfaces keep it only where they start fully snow
#: covered.
_KEEPS_EXCESS_SOILSTORE = frozenset({"paved", "bldgs"})


def _starts_fully_snow_covered(surf_state: Mapping) -> bool:
    """Return whether a surface starts with a snow cover over all of it.

    A snowpack need not be there yet: water on the surface freezes in the first
    step and forms one. An omitted field takes the model default. A null or
    unreadable one is left to its own checks and does not count as full cover.
    """
    snowfrac = read_field(
        surf_state,
        "snowfrac",
        Kind.FLOAT,
        default=SurfaceInitialState.model_fields["snowfrac"].default,
    ).or_none()
    return snowfrac is not None and snowfrac >= 1.0


def _soil_store_capacity(surface_props: Mapping) -> float | None:
    """Return a surface's ``soil_store_capacity``, or None where it has no number."""
    entry = next(
        (
            surface_props[key]
            for key in spellings_of("SurfaceProperties", "soil_store_capacity")
            if key in surface_props
        ),
        None,
    )
    return read_field({"soil_store_capacity": entry}, "soil_store_capacity").or_none()


def _check_initial_soilstore(
    site,
    surface_type: str,
    surface_props: Mapping,
    site_idx: int,
    site_gridid,
    sfr: float,
    *,
    snow_on: bool,
    fixes_applied: bool,
    saved: bool,
    water_on_layers: bool,
    exchanges: bool,
) -> list[ValidationResult]:
    """Check one active non-water surface's initial ``soilstore`` against capacity.

    A negative ``soil_store_capacity`` is an error on the capacity itself.

    Any initial ``soilstore`` from zero to ``soil_store_capacity`` is valid
    (gh#2697). Below 10 mm on a positive capacity, an explicit value is kept
    and reported as a dry start (``WARNING``). When the capacity is below
    10 mm (zero included), a null value or one above the capacity, including
    the 150 mm default of an omitted value, cannot be repaired automatically
    and is reported as ``needs_input``; capacities of at least 10 mm are left
    to the ``soilstore_initialisation`` planner. With *snow_on*, a store above
    the capacity stops the run on paved and building surfaces, and on the other
    surfaces that start fully snow covered. Without snow it does so on a paved or
    building surface that no other surface *exchanges* soil water with. There it
    is an error too, unless *fixes_applied* lets the planner lower it. The omitted
    default is evaluated so YAML and materialised model inputs agree.

    A *saved* store is no value to initialise or repair, so it is an error only
    where it stops the run, as above, and on a paved or building surface whose
    capacity is 0. With *water_on_layers* the model takes the store and the
    capacity of the building from its roofs and walls, so its own capacity decides
    nothing there.
    """
    cap_val = _soil_store_capacity(surface_props)
    if cap_val is None:
        return []
    results = []
    if cap_val < 0.0:
        results.append(
            ValidationResult(
                status="ERROR",
                category="LAND_COVER",
                code="value.out_of_range",
                parameter=f"land_cover.{surface_type}.soil_store_capacity",
                path=(
                    f"sites[{site_idx}].properties.land_cover.{surface_type}"
                    ".soil_store_capacity"
                ),
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"Surface '{surface_type}' has soil_store_capacity="
                    f"{cap_val:g} mm; the smallest value is 0 mm (no soil store)."
                ),
                verdict="needs_input",
            )
        )
    surf_state = read_section(site.raw, "initial_states", surface_type).or_default()
    if surf_state is None:
        return results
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
        return results
    cur_val = current.or_none()
    parameter = f"initial_states.{surface_type}.{state_key}"

    condition = initial_soilstore_condition(
        sfr=sfr, capacity=cap_val, store=cur_val, dry_start_mm=SOILSTORE_DRY_START_MM
    )
    provenance_note = (
        f" (omitted {state_key} defaults to {SOILSTORE_OMITTED_DEFAULT_MM:g} mm)"
        if omitted
        else ""
    )
    if condition in {"needs_input", "zero_capacity"} and not saved:
        current_label = "null" if current.state == "null" else f"{cur_val:g} mm"
        return [
            *results,
            ValidationResult(
                status="ERROR",
                category="INITIAL_STATES",
                code=(
                    absent_field_code(parameter)
                    if current.state == "null"
                    else "value.out_of_range"
                ),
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

    always_kept = surface_type in _KEEPS_EXCESS_SOILSTORE
    kept = (
        always_kept or _starts_fully_snow_covered(surf_state)
        if snow_on
        else always_kept
        and not water_on_layers
        and (not exchanges or (saved and cap_val == 0.0))
    )
    if kept and cur_val is not None and cur_val > cap_val:
        # ``soilstore_initialisation`` lowers the store on request. An error
        # here would keep it from running, so it is only announced then.
        planned = cap_val >= SOILSTORE_DRY_START_MM
        will_be_lowered = planned and fixes_applied
        excess = (
            f"Surface '{surface_type}' has initial {state_key} "
            f"{cur_val:g} mm{provenance_note} above soil_store_capacity="
            f"{cap_val:g} mm."
        )
        where_kept = (
            "Where the surface has no soil store"
            if not snow_on and cap_val == 0.0
            else "Where no other surface can exchange soil water with it"
            if not snow_on
            else "With snow on"
            if always_kept
            else "Where the surface starts fully covered by snow (snowfrac 1)"
        )
        return [
            *results,
            ValidationResult(
                status="INFO" if will_be_lowered else "ERROR",
                category="INITIAL_STATES",
                code="value.out_of_range",
                parameter=parameter,
                site_index=site_idx,
                site_gridid=site_gridid,
                message=(
                    f"{excess} It will be lowered to the capacity."
                    if will_be_lowered
                    else f"{excess} {where_kept}, the model does not move the "
                    "excess on this surface to runoff, and the run can stop."
                ),
                suggested_value=(
                    None
                    if will_be_lowered
                    else cap_val
                    if planned
                    else "Correct soil_store_capacity first."
                ),
                source=SOILSTORE_SOURCE,
                patches=(
                    (
                        ConfigPatch(
                            path=f"sites[{site_idx}].{parameter}",
                            action="set",
                            new_value=cap_val,
                            old_value=None if omitted else cur_val,
                            had_original=not omitted,
                        ),
                    )
                    if planned and not fixes_applied
                    else ()
                ),
                verdict="suggest" if planned else "needs_input",
            ),
        ]

    if not omitted and condition == "dry":
        return [
            *results,
            ValidationResult(
                status="WARNING",
                category="INITIAL_STATES",
                code="initial_state.soil_dry_start",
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
    return results


def _output(view: TypedConfigView) -> Mapping | None:
    return read_section(view.raw, "model", "control", "output").mapping


def _output_clock(output: Mapping | None) -> str | None:
    """Output accepts a plain clock enum, without a reference wrapper."""
    if output is None:
        return None
    reference = _unwrap_enum_scalar(output.get("timestamp_reference", "follow"))
    from ...core.model import OutputTimestampReference  # ruff: ignore[import-outside-top-level]

    return (
        str(reference)
        if isinstance(reference, str) and reference in set(OutputTimestampReference)
        else None
    )


def _forcing_clock(view: TypedConfigView):
    forcing = read_section(view.raw, "model", "control", "forcing").or_default()
    if forcing is None:
        return None
    source = classify_entry(
        forcing.get("timestamp_reference", "local_standard_time")
    ).or_none()
    from ...core.model import ForcingTimestampReference  # ruff: ignore[import-outside-top-level]

    return (
        str(source)
        if isinstance(source, str) and source in set(ForcingTimestampReference)
        else None
    )


def _control_result(
    status: str, path: str, message: str, *, code: str
) -> ValidationResult:
    return ValidationResult(
        status,
        "MODEL_CONTROL",
        path.removeprefix("model.control."),
        path=path,
        message=message,
        code=code,
    )


@RulesRegistry.add_rule(
    "output_stream_chunk",
    title="Output interval and clocks",
    category="MODEL_CONTROL",
    blocking_class="invariant",
    judges_together=(
        "model.control.output.stream_chunk",
        "model.control.output.freq",
        "model.control.output.timestamp_reference",
        "model.control.forcing.timestamp_reference",
    ),
    when=lambda view: (
        (out := _output(view)) is not None and out.get("stream_chunk") is not None
    ),
    when_description="output.stream_chunk is set",
    own_codes={
        "output.stream_chunk": (
            "Streaming output chunk configuration is invalid or incompatible with "
            "other output settings."
        ),
    },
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
        return [_control_result(
                "ERROR",
                "model.control.output.stream_chunk",
                str(exc),
                code="output.stream_chunk",
            )]
    return []


@RulesRegistry.add_rule(
    "output_provisional_groups",
    title="Provisional output groups",
    category="MODEL_CONTROL",
    blocking_class="advisory",
    judges_together=field_paths("model.control.output.{groups,include_provisional}"),
    own_codes={
        "output.provisional_groups": (
            "Output configuration selects provisional variable groups without "
            "explicitly enabling include_provisional."
        ),
    },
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
        [
            _control_result(
                "WARNING",
                "model.control.output.groups",
                message,
                code="output.provisional_groups",
            )
        ]
        if message
        else []
    )


def _frequency_parts(_view):
    """Judge the frequency by itself, and against the timestep."""
    yield (0, "freq"), ("model.control.output.freq",)
    yield (0, "divisibility"), field_paths("model.control.{tstep,output.freq}")


@RulesRegistry.add_rule(
    "output_frequency_timestep",
    title="Output frequency and timestep",
    category="MODEL_CONTROL",
    blocking_class="invariant",
    judges_together=("model.control.output.freq", "model.control.tstep"),
    waits_for=_frequency_parts,
    own_codes={
        "output.frequency_timestep": (
            "Output frequency is not a positive integer multiple of the model timestep."
        ),
    },
)
def validate_output_frequency(context: ValidationContext) -> list[ValidationResult]:
    """Check output frequency against the model timestep."""
    # OutputControl.freq is a lax Optional[int]: true -> 1, false -> 0.
    output = _output(context.view)
    if output is None:
        return []
    freq = read_field(output, "freq").or_none()
    tstep = read_field(context.view.control.raw, "tstep", default=300).or_none()
    try:
        check_output_frequency_timestep(freq, tstep)
    except ValueError as exc:
        return [_control_result(
                "ERROR",
                "model.control.output.freq",
                str(exc),
                code="output.frequency_timestep",
            )]
    return []


def _uses_local_clock(view: TypedConfigView) -> bool:
    return _output_clock(_output(view)) in {"local_standard_time", "daylight"}


@RulesRegistry.add_rule(
    "output_daylight_timezone",
    title="Output time zone and daylight saving",
    category="MODEL_CONTROL",
    blocking_class="invariant",
    reads=("sites.*.name",),
    judges_together=(
        *field_paths("model.control.output.timestamp_reference"),
        *property_paths("timezone", "anthropogenic_emissions.{startdls,enddls}"),
    ),
    when=_uses_local_clock,
    when_description="output.timestamp_reference is local_standard_time or daylight",
    own_codes={
        "output.timestamp_reference": (
            "Output timestamp reference conflicts with the site timezone or daylight "
            "saving configuration."
        ),
    },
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
                read_field(props, "timezone").or_none(),
                read_scalar(anthro, "startdls"),
                read_scalar(anthro, "enddls"),
            )
        )
    notices, error = check_output_daylight_timezone(
        _output_clock(_output(context.view)), clocks
    )
    path = "model.control.output.timestamp_reference"
    code = "output.timestamp_reference"
    results = [
        _control_result("WARNING", path, notice, code=code) for notice in notices
    ]
    if error:
        results.append(_control_result("ERROR", path, error, code=code))
    return results


@RulesRegistry.add_rule(
    "net_radiation_observed_ldown_sample_forcing",
    title="Observed longwave radiation forcing",
    category="MODEL_CONTROL",
    blocking_class="advisory",
    reads=("model.physics.net_radiation",),
    judges_alone=("model.control.forcing.file",),
    waits_for=("model.physics.net_radiation",),
    switch_paths=("model.physics.net_radiation",),
    when=lambda view: view.physics.code("net_radiation") == 1,
    when_description="net_radiation is {narp: {ldown: observed}}",
    own_codes={
        "forcing.sample_lacks_ldown": (
            "Observed incoming longwave radiation is selected with the bundled sample "
            "forcing file, which lacks Ldown."
        ),
    },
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
        [
            _control_result(
                "WARNING",
                "model.control.forcing.file",
                message,
                code="forcing.sample_lacks_ldown",
            )
        ]
        if message
        else []
    )
