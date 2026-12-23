"""Document adapters for emissions and hourly profile checks."""

from collections.abc import Mapping
from contextlib import suppress

from ...core.field_names import spellings_of
from ...core.model import LAIMethod
from ...core.profile import (
    CANONICAL_HOUR_KEYS,
    DAY_NIGHT_HOURLY_PROFILE_NAMES,
    DAY_NIGHT_PROFILE_DEFAULT,
)
from ...core.type import (
    is_anthropogenic_emissions_active,
    resolve_emissions_code,
    resolve_snow_use_code,
)
from ..pipeline.document import unwrap_entry
from ..read_conditions import absent_field_code
from ..required_fields import BIOGENIC_CO2_REQUIRED, LAI_POWER_REQUIRED
from ..rules.emissions import (
    CO2_FIELDS,
    DAYS,
    FRACTIONS,
    PROFILES,
    biogenic_family,
    check_hourly_profile,
    detailed_emissions,
    emission_error_code,
    emission_errors,
    missing_co2_parameters,
    profile_finiteness,
    traffic_basis_error,
    vegetated_issues,
)
from ..rules.hard_invariants import is_modelled_irrigation_active
from ..rules.land_cover_kernels import NON_WATER_SURFACE_NAMES
from ..rules.typed_view import model_block, model_number, surface_fraction
from .field_paths import field_paths, property_paths
from .rules_core import RulesRegistry, ValidationResult

_SWITCH = "model.physics.emissions"


def _section(parent, path):
    """Materialise omitted blocks as default records, preserving explicit nulls."""
    for key in path.split("."):
        if not isinstance(parent, Mapping):
            return None
        parent = parent.get(key, {})
    return parent if isinstance(parent, Mapping) else None


def _result(site, path, message, code, *, warning=False):
    return ValidationResult(
        status="WARNING" if warning else "ERROR",
        category="EMISSIONS",
        parameter=path,
        path=f"sites[{site.index}].properties.{path}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=message,
        code=code,
        verdict=None if warning else "needs_input",
    )


def _profile(raw, path):
    if raw is None:
        return None
    if not isinstance(raw, Mapping):
        return raw
    # HourlyProfile supplies both days only when called with no arguments.
    if not raw:
        value = (
            DAY_NIGHT_PROFILE_DEFAULT
            if path in DAY_NIGHT_HOURLY_PROFILE_NAMES
            else 1 / 24
        )
        return {day: dict.fromkeys(CANONICAL_HOUR_KEYS, value) for day in DAYS}
    days = {}
    for day in DAYS:
        slots = raw.get(day)
        if isinstance(slots, Mapping):
            slots = {
                key: model_number(val) if isinstance(val, str) else val
                for key, val in slots.items()
            }
        days[day] = slots
    return days


def _fraction(site, name):
    surface = _section(site.properties, f"land_cover.{name}")
    return surface_fraction(surface) if surface is not None else None


def _profiles(view, site, *, emissions_only=False, blocked=()):
    method = resolve_emissions_code(view.physics.raw)
    for owner, fields in PROFILES.items():
        if (site.index, owner) in blocked:
            continue
        if emissions_only and not owner.startswith("anthropogenic_emissions."):
            continue
        block = _section(site.properties, owner)
        if block is None:
            continue
        if owner == "snow":
            try:
                raw_snow = view.physics.read("snow_use", 0)
            except (TypeError, ValueError):
                raw_snow = None
            snow_code = resolve_snow_use_code(raw_snow)
            active = snow_code not in {None, 0} and any(
                (sfr := _fraction(site, name)) is not None and 0 < sfr <= 1.0
                for name in NON_WATER_SURFACE_NAMES
            )
        elif owner == "irrigation":
            try:
                raw_water = view.physics.read("water_use", 0)
            except (TypeError, ValueError):
                raw_water = None
            active = is_modelled_irrigation_active(raw_water, block)
        else:
            active = is_anthropogenic_emissions_active(method)
        for field in fields:
            path = f"{owner}.{field}"
            raw = model_block(block, field) if owner == "snow" else block.get(field, {})
            # Omitted and {} both construct complete, finite profiles.
            # snow_block_present owns the absent profile and its severity.
            if owner == "snow" and raw is None:
                continue
            if not active and not raw:
                continue
            yield path, _profile(raw, path), active


def _hourly_errors(view, site, path, days, active):
    """Return ``(code, message)`` pairs for one hourly profile."""
    errors, _ = check_hourly_profile(
        site.model_name,
        path,
        days,
        active=active,
        em_code=resolve_emissions_code(view.physics.raw),
    )
    if not path.startswith("anthropogenic_emissions."):
        errors.extend(
            ("value.not_finite", message)
            for message in profile_finiteness(days, f"{site.model_name}: {path}")
        )
    return errors


def _when_hourly(view):
    return any(
        active or _hourly_errors(view, site, path, days, active)
        for site in view.sites
        for path, days, active in _profiles(view, site)
    )


@RulesRegistry.add_rule(
    "hourly_profile_complete",
    category="EMISSIONS",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{emissions,snow_use,water_use}",
        ),
        *property_paths("irrigation.daywat.<weekday>", "land_cover.<land>.sfr"),
    ),
    judges_alone=property_paths(
        "anthropogenic_emissions.co2.{profile_human_activity_24hr,"
        "profile_traffic_24hr}",
        "anthropogenic_emissions.heat.{ahprof_24hr,popprof_24hr}",
        "irrigation.{wuprofa_24hr,wuprofm_24hr}",
        "anthropogenic_emissions.co2.profile_human_activity_24hr.<day>",
        "anthropogenic_emissions.co2.profile_traffic_24hr.<day>",
        "anthropogenic_emissions.heat.ahprof_24hr.<day>",
        "anthropogenic_emissions.heat.popprof_24hr.<day>",
        "irrigation.wuprofa_24hr.<day>",
        "irrigation.wuprofm_24hr.<day>",
        "snow.snow_profile_24hr.<day>",
    ),
    switch_paths=(_SWITCH, "model.physics.snow_use", "model.physics.water_use"),
    when=_when_hourly,
    when_description="An hourly profile is active or a supplied inactive profile is malformed.",
    codes=(
        "field.needed_by_scheme",
        "profile.bad_keys",
        "profile.incomplete",
        "value.not_finite",
    ),
)
def validate_hourly_profile_complete(context):
    """Check hourly coverage, slot values and day/night bounds for the four owners.

    Omitted profile blocks and empty mappings (``{}``) default to complete
    profiles. For anthropogenic emissions and irrigation, an active 24-hour
    profile block set explicitly to null reports its read-condition absent-field
    code (``field.needed_by_scheme``) rather than ``profile.incomplete``; a
    non-mapping profile value, missing day mapping, or incomplete or malformed
    profile stays ``profile.incomplete`` (or ``profile.bad_keys``). For
    ``snow.snow_profile_24hr``, ``snow_block_present`` owns absent or
    non-mapping profile diagnostics and this rule validates only supplied
    mapping profiles.
    """
    return [
        _result(site, path, error, code)
        for site in context.view.sites
        for path, days, active in _profiles(
            context.view, site, blocked=context.blocked_instances
        )
        for code, error in _hourly_errors(context.view, site, path, days, active)
    ]


def _emissions_active(view):
    return is_anthropogenic_emissions_active(resolve_emissions_code(view.physics.raw))


def _emission_errors(view, site):
    block = _section(site.properties, "anthropogenic_emissions")
    if block is None:
        return
    heat = _section(block, "heat")
    co2 = _section(block, "co2")
    if heat is not None and "popdensnighttime" in heat:
        heat = {
            "popdensnighttime": model_number(
                unwrap_entry(heat["popdensnighttime"]), allow_bool=True
            )
        }
    if co2 is not None:
        co2 = {
            key: model_number(unwrap_entry(co2.get(key)), allow_bool=True)
            for key in FRACTIONS
        }
    for key, message in emission_errors(
        site.model_name, heat, co2, active=_emissions_active(view)
    ).items():
        yield (
            f"anthropogenic_emissions.{key}",
            message,
            emission_error_code(key, heat, co2),
        )
    for path, days, _ in _profiles(view, site, emissions_only=True):
        for message in profile_finiteness(days, f"{site.model_name}: {path}"):
            yield path, message, "value.not_finite"


def _when_emissions(view):
    return _emissions_active(view) or any(
        any(_emission_errors(view, site)) for site in view.sites
    )


@RulesRegistry.add_rule(
    "anthropogenic_emission_inputs_present",
    category="EMISSIONS",
    blocking_class="invariant",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.emissions"),
    judges_alone=property_paths(
        "anthropogenic_emissions.co2",
        "anthropogenic_emissions.co2.{profile_human_activity_24hr,"
        "profile_traffic_24hr}.<day>",
        "anthropogenic_emissions.co2.{fraction_fossil_fuel_heating,"
        "fraction_fossil_fuel_non_heating}",
        "anthropogenic_emissions.heat.{ahprof_24hr,popprof_24hr}.<day>",
        "anthropogenic_emissions.heat.popdensnighttime",
    ),
    switch_paths=(_SWITCH,),
    when=_when_emissions,
    when_description="Anthropogenic emissions are active or a supplied input is non-finite.",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def validate_anthropogenic_emission_inputs(context):
    """Check population, fossil fuel fractions and emissions profile finiteness."""
    return [
        _result(site, path, error, code)
        for site in context.view.sites
        for path, error, code in _emission_errors(context.view, site)
    ]


_TRAFFIC_BASIS = "anthropogenic_emissions.co2.type_traffic_rate"


def _detailed_emissions(view):
    return detailed_emissions(resolve_emissions_code(view.physics.raw))


@RulesRegistry.add_rule(
    "traffic_rate_basis",
    category="EMISSIONS",
    blocking_class="invariant",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.emissions"),
    judges_alone=property_paths("anthropogenic_emissions.co2.type_traffic_rate"),
    switch_paths=(_SWITCH,),
    when=_detailed_emissions,
    when_description="emissions has co2.anthropogenic set to detailed",
    codes=("value.not_allowed",),
)
def validate_traffic_rate_basis(context):
    """Require a traffic-rate basis of 1 (per area) or 2 (per capita).

    The detailed emissions methods read
    ``anthropogenic_emissions.co2.type_traffic_rate`` and stop the run for any
    other number, infinity and NaN included, quoted or not. A missing or null
    value is left to ``active_scheme_nulls``, and other text to its field check.
    """
    results = []
    for site in context.view.sites:
        co2 = _section(site.properties, "anthropogenic_emissions.co2")
        if co2 is None:
            continue
        basis = model_number(
            unwrap_entry(co2.get("type_traffic_rate")), allow_bool=True
        )
        if isinstance(basis, str):
            # Only NaN and infinity are still text here; the model reads neither.
            with suppress(ValueError):
                basis = float(basis)
        message = traffic_basis_error(site.model_name, basis)
        if message is not None:
            results.append(
                _result(site, _TRAFFIC_BASIS, message, "value.not_allowed")
            )
    return results


@RulesRegistry.add_rule(
    "co2_parameters_present",
    category="EMISSIONS",
    blocking_class="advisory",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.emissions"),
    judges_alone=property_paths(
        "anthropogenic_emissions.co2.{emission_factor_co2_fuel,"
        "fraction_fossil_fuel_heating,fraction_fossil_fuel_non_heating}",
    ),
    switch_paths=(_SWITCH,),
    when=_emissions_active,
    when_description="Anthropogenic emissions are active.",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def validate_co2_parameters(context):
    """Warn about missing CO2 fuel factors and fossil fuel fractions."""
    results = []
    for site in context.view.sites:
        co2 = _section(site.properties, "anthropogenic_emissions.co2")
        if co2 is None:
            continue
        values = {key: unwrap_entry(co2.get(key)) for key in CO2_FIELDS}
        for key, message in missing_co2_parameters(site.model_name, values).items():
            results.append(
                _result(
                    site,
                    f"anthropogenic_emissions.co2.{key}",
                    message,
                    absent_field_code(f"anthropogenic_emissions.co2.{key}"),
                    warning=True,
                )
            )
    return results


def _vegetation(site):
    return {
        name: sfr
        for name in ("dectr", "evetr", "grass")
        if (sfr := _fraction(site, name)) is not None and sfr > 0
    }


def modelled_lai(view) -> bool:
    """Default only an omitted selector. Unresolved inputs cannot require powers."""
    physics = view.physics
    if not any(key in physics.raw for key in spellings_of("ModelPhysics", "laimethod")):
        return True
    try:
        return physics.code("laimethod") == LAIMethod.MODELLED.value
    except ValueError:
        return False


def _when_vegetated(view):
    return (
        biogenic_family(resolve_emissions_code(view.physics.raw)) is not None
        or modelled_lai(view)
    ) and any(_vegetation(site) for site in view.sites)


@RulesRegistry.add_rule(
    "biogenic_co2_inputs_present",
    category="EMISSIONS",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.{emissions,laimethod}"),
        *property_paths("land_cover.<vegetated>.sfr"),
    ),
    judges_alone=property_paths(
        "land_cover.<vegetated>.lai.lai_power.{growth_gdd,growth_lai,senescence_lai,"
        "senescence_sdd}",
        "land_cover.<vegetated>.{alpha_bio_co2,beta_bio_co2,resp_a,resp_b,"
        "theta_bio_co2}",
    ),
    switch_paths=(_SWITCH, "model.physics.laimethod"),
    when=_when_vegetated,
    when_description="Vegetation is present and biogenic CO2 or modelled LAI reads its parameters.",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def validate_biogenic_co2_inputs(context):
    """Check photosynthesis, respiration and LAI powers above their area thresholds."""
    view = context.view
    method = resolve_emissions_code(view.physics.raw)
    require_lai_power = modelled_lai(view)
    results = []
    for site in view.sites:
        active = _vegetation(site)
        for name, sfr in active.items():
            surface = site.land_cover.get(name, {})
            values = {
                key: unwrap_entry(surface.get(key)) for key in BIOGENIC_CO2_REQUIRED
            }
            values["sfr"] = sfr
            lai = _section(surface, "lai")
            if lai is not None:
                power = _section(lai, "lai_power") or {}
                values["lai"] = {
                    "lai_power": {
                        key: unwrap_entry(power.get(key)) for key in LAI_POWER_REQUIRED
                    }
                }
            for issue in vegetated_issues(
                site.index,
                site.model_name,
                name,
                values,
                biogenic_family=biogenic_family(method),
                emissions_method=method,
                require_lai_power=require_lai_power,
                veg_sfr_total=sum(active.values()),
            ):
                path = issue["path"].split("/properties/")[1].replace("/", ".")
                results.append(
                    _result(
                        site,
                        f"{path}.{issue['param']}",
                        issue["error_text"],
                        issue["code"],
                    )
                )
    return results
