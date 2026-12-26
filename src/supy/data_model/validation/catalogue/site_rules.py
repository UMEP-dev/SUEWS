"""Catalogue rules for site scalars, daylight saving, irrigation and conductance.

Each rule reads the current-schema document and calls the kernel in
``validation.rules.site_kernels`` that the matching ``SUEWSConfig`` validator
also calls, so both report the same finding with the same text (gh#2622).
Omitted blocks take their model defaults; an explicit ``null`` stays null,
site scalars without a default (``lat``, ``lng``, ``alt``, ``timezone``,
``surfacearea``, ``z``, ``z0m_in``, ``zdm_in``, ``pipecapacity``,
``runofftowater``) stay null when omitted, and an explicit empty mapping
``{}`` is a block built from its defaults.
"""

from collections.abc import Mapping
from functools import cache
import math
from typing import Any

from pydantic import TypeAdapter, ValidationError

from ...core.field_names import spellings_of
from ...core.model import HeatRoughnessMethod
from ...core.type import (
    POROSITY_EVETR,
    SITE_AIR_TEMPERATURE_FIELDS,
    is_roughness_in_active,
    resolve_roughness_mom_code,
    resolve_rsl_code,
)
from ..core.yaml_helpers import (
    DLSCheck,
    DSTSchedule,
    read_section,
    resolve_dst_schedule,
)
from ..pipeline.document import is_ref_only, is_ref_wrapper, unwrap_entry
from ..read_conditions import absent_field_code
from ..required_fields import (
    LAND_COVER_SURFACES,
)
from ..rules.advisory import estimate_building_fai
from ..rules.hard_invariants import (
    ROUGHNESS_ELEMENT_FIELDS,
    check_dls_doy_pair,
)
from ..rules.site_kernels import (
    CROWN_FRONTAL_RATIO,
    FIELD_MISSING,
    FIELD_NO_VALUE,
    SMALLEST_ROUGHNESS_LENGTH,
    TREE_FRONTAL_AREA_FACTOR,
    check_dls_schedule_mismatch,
    check_forcing_height_gap,
    check_irrigation_faut,
    check_roughness_length_order,
    check_site_required_fields,
    check_site_scheme_scalars,
    computed_roughness_heights,
    forcing_height_margin,
    scalar_value_code,
    site_missing_properties_message,
    site_scheme_scalar_code,
)
from ..rules.typed_view import SiteView, TypedConfigView, as_float
from .field_paths import field_paths, property_paths
from .physics_rules import (
    initial_dectr_porosity,
    porosity_note,
    seasonal_dectr_porosities,
)
from .rules_core import RulesRegistry, ValidationContext, ValidationResult
from .waiting import what_decides

_FLOAT = TypeAdapter(float)
_INT = TypeAdapter(int)
_ABSENT = object()

#: Fields ``geographic`` already reports when null, so the required-field
#: rule does not report them a second time.
_GEOGRAPHIC_FIELDS = frozenset({"lat", "lng", "timezone"})
#: Scheme-gated scalars the required-field rule reports when null.
_REQUIRED_FIELD_SCALARS = frozenset({
    "z0m_in",
    "zdm_in",
    "pipecapacity",
    "runofftowater",
})


def _view(context: ValidationContext) -> TypedConfigView:
    return getattr(context, "view", None) or TypedConfigView.from_mapping(
        context.yaml_data
    )


def _of_site(site: SiteView, name: str) -> str:
    """Return the path of the field *name* of *site*."""
    return f"sites[{site.index}].properties.{name}"


def _roughness_inputs_read(view: TypedConfigView) -> bool:
    physics = view.physics.raw
    return is_roughness_in_active(
        resolve_roughness_mom_code(physics), resolve_rsl_code(physics)
    )


def _properties(site: SiteView) -> Mapping[str, Any] | None:
    """Return the site's ``properties``; ``None`` only for an explicit null."""
    if "properties" in site.raw and site.raw["properties"] is None:
        return None
    return site.properties


def _block(props: Mapping[str, Any], key: str) -> Mapping[str, Any] | None:
    """Return a sub-block: ``{}`` when omitted (model defaults), else ``None`` when unusable."""
    if key not in props:
        return {}
    raw = props[key]
    inner = unwrap_entry(raw) if is_ref_wrapper(raw) else raw
    return inner if isinstance(inner, Mapping) else None


@cache
def _default(owner: str, name: str) -> Any:
    """Return the unwrapped model default of *owner*'s field *name*."""
    from ...core.human_activity import (  # ruff: ignore[import-outside-top-level]
        IrrigationParams,
    )
    from ...core.site import (  # ruff: ignore[import-outside-top-level]
        Conductance,
        SiteProperties,
    )

    model = {
        "site": SiteProperties,
        "irrigation": IrrigationParams,
        "conductance": Conductance,
    }[owner]
    value = model.model_fields[name].get_default(call_default_factory=True)
    # A ``RefValue`` default carries ``value`` and ``ref``; unwrap it.
    if hasattr(value, "ref") and hasattr(value, "value"):
        value = value.value
    return value


def _field_state(props: Mapping[str, Any], name: str) -> str | None:
    """Classify a site field as the model sees it after loading."""
    if name not in props:
        return FIELD_MISSING if _default("site", name) is None else None
    raw = props[name]
    if raw is None:
        return FIELD_MISSING
    # Sub-models also carry a ref, but their other fields take defaults.
    if name in _REQUIRED_FIELD_SCALARS | {"alt", "surfacearea", "z"} and (
        (is_ref_wrapper(raw) and unwrap_entry(raw) is None) or is_ref_only(raw)
    ):
        return FIELD_NO_VALUE
    return None


#: Marker for a value the model field's own type check refuses.
_UNCOERCIBLE = object()

#: Site scalars whose model field refuses a boolean before coercing it.
_NO_BOOL_SCALARS = frozenset({"lambda_c", *SITE_AIR_TEMPERATURE_FIELDS})


def _model_float(raw: Any) -> Any:
    """Coerce as a float model field does, keeping NaN and infinity."""
    value = unwrap_entry(raw)
    if value is None:
        return None
    try:
        return _FLOAT.validate_python(value)
    except ValidationError:
        return _UNCOERCIBLE


def _model_int(raw: Any) -> Any:
    """Coerce as an integer model field does (lax: ``True`` is 1)."""
    value = unwrap_entry(raw)
    if value is None:
        return None
    try:
        return _INT.validate_python(value)
    except ValidationError:
        return _UNCOERCIBLE


def _field_value(block: Mapping[str, Any], owner: str, name: str, *, integer=False):
    """Return a field's model value: its default when omitted, else coerced.

    A value the field's type refuses (a placeholder string, ``2.5`` for an
    integer) comes back as ``_UNCOERCIBLE``: the field check reports it,
    or keeps it as an inactive placeholder, so rules do not.
    """
    if name not in block:
        return _default(owner, name)
    if name in _NO_BOOL_SCALARS and isinstance(unwrap_entry(block[name]), bool):
        return _UNCOERCIBLE  # SiteProperties rejects booleans before coercion.
    return _model_int(block[name]) if integer else _model_float(block[name])


def _error(site: SiteView, parameter: str, code: str, message: str) -> ValidationResult:
    return ValidationResult(
        status="ERROR",
        category="SITE",
        parameter=parameter,
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=message,
        code=code,
        verdict="needs_input",
    )


def _warning(
    site: SiteView,
    category: str,
    parameter: str,
    code: str,
    message: str,
    *,
    status: str = "WARNING",
) -> ValidationResult:
    return ValidationResult(
        status=status,
        category=category,
        parameter=parameter,
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=message,
        code=code,
        verdict="notice",
    )


# ---------------------------------------------------------------------------
# P3a: site required fields and roughness ordering
# ---------------------------------------------------------------------------

#: What ``site_required_scheme_fields`` asks for, in the order of its findings.
_REQUIRED_FIELDS = (
    "alt",
    "surfacearea",
    "z",
    "lumps",
    "conductance",
    "irrigation",
    "anthropogenic_emissions",
    "land_cover",
    "z0m_in",
    "zdm_in",
    "pipecapacity",
    "runofftowater",
)


@RulesRegistry.add_rule(
    "site_required_scheme_fields",
    title="Site fields needed by schemes",
    category="SITE",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{roughness_length_momentum,roughness_sublayer}",
        ),
        *property_paths("land_cover.<surface>.sfr"),
    ),
    needs=property_paths(*_REQUIRED_FIELDS),
    judges_alone=("sites.*.properties",),
    judges_on_load=property_paths("{lat,lng,timezone}"),
    when_description="always; scheme blocks only where their scheme reads them",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
    ),
)
def validate_site_required_scheme_fields(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Refuse site fields and blocks that are null where the model needs them.

    Every site needs ``alt``, ``surfacearea``, ``z``, ``lumps``,
    ``conductance``, ``irrigation``, ``anthropogenic_emissions`` and
    ``land_cover``. ``z0m_in`` and ``zdm_in`` are needed where they are read
    (fixed momentum roughness, or a roughness sublayer method other than HF08),
    ``pipecapacity`` when a non-water surface
    is present and ``runofftowater`` when such surfaces drain to open water.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per null field (empty when nothing is reported).

    Notes
    -----
    - Omitted site blocks (``lumps``, ``conductance``, ``irrigation``,
      ``anthropogenic_emissions``, ``land_cover``) take their model defaults
      and are not reported; ``{}`` is a block built from its defaults.
    - Site scalars without defaults (``alt``, ``surfacearea``, ``z``, and
      when active ``z0m_in``, ``zdm_in``, ``pipecapacity``, ``runofftowater``)
      are reported when omitted or null.
    - ``lat``, ``lng`` and ``timezone`` are reported by ``geographic``.
    """
    results: list[ValidationResult] = []
    for site in _view(context).sites:
        props = _properties(site)
        if props is None:
            results.append(
                _error(
                    site,
                    "properties",
                    absent_field_code("properties"),
                    site_missing_properties_message(site.index, site.model_name),
                )
            )
            continue
        if read_section(site.raw, "properties").state == "malformed":
            continue  # the model check reports the block
        for name in _REQUIRED_FIELDS:
            state = _field_state(props, name)
            if state is None or not context.needs(_of_site(site, name)):
                continue
            (message,) = check_site_required_fields(
                {name: state}, (name,), site.model_name
            )
            results.append(_error(site, name, absent_field_code(name), message))
    return results


@RulesRegistry.add_rule(
    "roughness_length_order",
    title="Roughness length below displacement height",
    category="SITE",
    blocking_class="invariant",
    fix="none",
    reads=field_paths(
        "model.physics.{roughness_length_momentum,roughness_sublayer}",
        "sites.*.{name,gridiv}",
    ),
    judges_together=property_paths("{z0m_in,zdm_in}"),
    read_when_paths=("sites.*.properties.z0m_in",),
    switch_paths=(
        "model.physics.roughness_length_momentum",
        "model.physics.roughness_sublayer",
    ),
    when_description="z0m_in and zdm_in are read (fixed momentum roughness or RSL other than HF08)",
    level="config_runnable",
    codes=("value.wrong_order",),
)
def validate_roughness_length_order(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Refuse a roughness length ``z0m_in`` not below the displacement ``zdm_in``.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per site where ``z0m_in >= zdm_in``.

    Notes
    -----
    Missing or null ``z0m_in`` / ``zdm_in`` values are reported by
    ``site_required_scheme_fields``; values that are not finite numbers are
    left to their fields.
    """
    view = _view(context)
    if not _roughness_inputs_read(view):
        return []
    results: list[ValidationResult] = []
    for site in view.sites:
        props = _properties(site)
        if props is None:
            continue
        z0m = _field_value(props, "site", "z0m_in")
        zdm = _field_value(props, "site", "zdm_in")
        if z0m is _UNCOERCIBLE or zdm is _UNCOERCIBLE:
            continue
        finding = check_roughness_length_order(z0m, zdm, site.model_name)
        if finding is not None:
            results.append(_error(site, "z0m_in", "value.wrong_order", finding))
    return results


def _fixed_roughness(view: TypedConfigView) -> bool:
    return resolve_roughness_mom_code(view.physics.raw) == 1


@RulesRegistry.add_rule(
    "forcing_height_above_roughness",
    title="Forcing height above roughness",
    category="SITE",
    blocking_class="invariant",
    fix="none",
    reads=field_paths(
        "model.physics.roughness_length_momentum",
        "sites.*.{name,gridiv}",
    ),
    judges_together=property_paths("{z,z0m_in,zdm_in}"),
    switch_paths=("model.physics.roughness_length_momentum",),
    when=_fixed_roughness,
    when_description="roughness_length_momentum is fixed",
    level="config_runnable",
    codes=("value.wrong_order",),
)
def validate_forcing_height_above_roughness(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Keep ``z`` above ``zdm_in`` by more than the roughness length ``z0m_in``.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per site where ``z - zdm_in`` is too small.

    Notes
    -----
    - The margin is the kernel's: ``z - zdm_in`` must exceed ``z0m_in`` times
      ``exp(0.001)``.
    - Roughness methods that compute the two heights have a check of their
      own, ``forcing_height_above_computed_roughness``.
    - A missing, null or non-numeric ``z``, ``zdm_in`` or ``z0m_in`` is left to
      its own checks.
    """
    results: list[ValidationResult] = []
    for site in _view(context).sites:
        props = _properties(site)
        if props is None or not all(key in props for key in ("z", "zdm_in", "z0m_in")):
            continue
        z, zdm, z0m = (
            _field_value(props, "site", key) for key in ("z", "zdm_in", "z0m_in")
        )
        finding = check_forcing_height_gap(z, zdm, z0m, site.model_name)
        if finding is not None:
            results.append(_error(site, "z", "value.wrong_order", finding))
    return results


def _computed_roughness(
    site: SiteView, method: int, fai_modelled: bool, porosity_dectr: float
) -> tuple[float, float] | None:
    """Return the heights the model computes; ``None`` when an input has no value."""
    fractions = {name: site.surface_sfr(name) for name in LAND_COVER_SURFACES}
    if any(value is None for value in fractions.values()):
        return None
    # Only the MacDonald method (3) reads the frontal areas.
    fai_modelled = fai_modelled and method == 3
    fai_observed = method == 3 and not fai_modelled
    inputs: dict[str, tuple[float, float]] = {}
    for name, height_field, fai_field, _ in ROUGHNESS_ELEMENT_FIELDS:
        if fractions[name] <= 0.0:
            inputs[name] = (0.0, 0.0)
            continue
        surface = site.model_surface(name) or {}
        height = as_float(site.surface_field(name, surface, height_field))
        fai = (
            as_float(site.surface_field(name, surface, fai_field))
            if fai_observed
            else 0.0
        )
        if height is None or fai is None:
            return None
        inputs[name] = (height, fai)
    heights = {name: height for name, (height, _) in inputs.items()}
    if fai_modelled:
        area = as_float(site.scalar(site.properties, "surfacearea"))
        if area is None or area <= 0.0:
            return None
        frontal = {
            "bldgs": estimate_building_fai(heights["bldgs"], fractions["bldgs"], area),
            "evetr": CROWN_FRONTAL_RATIO * fractions["evetr"],
            "dectr": CROWN_FRONTAL_RATIO * fractions["dectr"],
        }
    else:
        frontal = {name: fai for name, (_, fai) in inputs.items()}
    solidity = {
        "bldgs": 1.0,
        "evetr": 1.0 - POROSITY_EVETR,
        "dectr": 1.0 - porosity_dectr,
    }
    return computed_roughness_heights(method, fractions, heights, frontal, solidity)


def _check_computed_roughness(
    context: ValidationContext,
    site: SiteView,
    z: float,
    method: int,
    fai_modelled: bool,
) -> ValidationResult | None:
    """Compare ``z`` with the highest limit over the porosity the trees can reach.

    The limit can peak inside that range, because low deciduous trees in leaf add
    plan area but lower the mean height (#3077, #3089, #3090).
    """
    initial = initial_dectr_porosity(site)

    def needed(porosity: float) -> tuple[float, float, float, float] | None:
        heights = _computed_roughness(site, method, fai_modelled, porosity)
        if heights is None:
            return None
        return heights[0] + forcing_height_margin(heights[1]), porosity, *heights

    candidates = [needed(initial)]
    if reachable := seasonal_dectr_porosities(site):
        lowest, highest = reachable
        # Search the whole range, then twice more around the highest limit found.
        for _ in range(3):
            step = (highest - lowest) / 80
            found = [needed(lowest + step * index) for index in range(80)]
            found = [item for item in (*found, needed(highest)) if item is not None]
            if not found:
                break
            candidates.append(max(found, key=lambda item: item[0]))
            peak = candidates[-1][1]
            lowest, highest = max(peak - step, lowest), min(peak + step, highest)
    candidates = [item for item in candidates if item is not None]
    if not candidates:
        return None
    limit, porosity, zdm, z0m = max(candidates, key=lambda item: item[0])
    if z > limit:
        return None
    return _error(
        site,
        "z",
        "forcing.height_below_canopy",
        f"{site.model_name}: forcing height z ({z:g}) must lie above the displacement "
        f"height ({zdm:.4g} m) by more than the roughness length ({z0m:.4g} m), which "
        f"the model computes from the buildings and trees of the site"
        f"{porosity_note(context, site, porosity)}; z must "
        f"exceed {math.ceil(limit * 100.0) / 100.0:g}",
    )


def _roughness_is_computed(view: TypedConfigView) -> bool:
    return resolve_roughness_mom_code(view.physics.raw) in {2, 3, 4}


@RulesRegistry.add_rule(
    "forcing_height_above_computed_roughness",
    title="Forcing height above computed roughness",
    category="SITE",
    blocking_class="invariant",
    fix="none",
    reads=field_paths(
        "sites.*.{name,gridiv}",
        "model.physics.{frontal_area_index,roughness_length_momentum}",
    ),
    judges_together=(
        *field_paths("sites.*.initial_states.dectr.porosity_id"),
        *property_paths(
            "land_cover.<surface>.sfr",
            "land_cover.bldgs.{bldgh,faibldg}",
            "land_cover.dectr.lai.{lai_max,lai_min}",
            "land_cover.dectr.{fai_deciduous_tree,height_deciduous_tree,"
            "porosity_max_deciduous,porosity_min_deciduous}",
            "land_cover.evetr.{fai_evergreen_tree,height_evergreen_tree}",
            "{surfacearea,z}",
        ),
    ),
    depends_on=("land_cover",),
    switch_paths=("model.physics.roughness_length_momentum",),
    when=_roughness_is_computed,
    when_description=(
        "roughness_length_momentum is variable, macdonald or lambdap_dependent"
    ),
    level="config_runnable",
    codes=("forcing.height_below_canopy",),
)
def validate_forcing_height_above_computed_roughness(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Keep ``z`` above the computed displacement height by more than the roughness length.

    The model computes the two heights from the land cover, the heights and
    frontal areas of buildings and trees, and the porosity of the trees. The
    porosity of deciduous trees changes with their leaves, so ``z`` must be high
    enough for every porosity they can reach during a run, whatever the season
    of the run. Other porosities than the initial one count only where the
    porosity can change, that is, where ``lai_max`` is greater than ``lai_min``.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        At most one result per site.

    Notes
    -----
    - The margin is the kernel's: ``z`` minus the displacement height must
      exceed the roughness length times ``exp(0.001)``.
    - A missing, null or non-numeric input is left to its own checks.
    - Where ``lai_max`` is not greater than ``lai_min``, the run still keeps the
      initial porosity within its two limits, so an initial porosity outside
      them is judged both as given and as kept.
    """
    view = _view(context)
    method = resolve_roughness_mom_code(view.physics.raw)
    fai_modelled = view.physics.code("frontal_area_index", 0) == 1
    results: list[ValidationResult] = []
    for site in view.sites:
        props = _properties(site)
        z = as_float(_field_value(props, "site", "z")) if props else None
        if z is None:
            continue
        finding = _check_computed_roughness(context, site, z, method, fai_modelled)
        if finding is not None:
            results.append(finding)
    return results


@RulesRegistry.add_rule(
    "macdonald_roughness_length",
    title="Roughness length of the MacDonald method",
    category="MODEL_OPTIONS",
    blocking_class="invariant",
    fix="none",
    reads=field_paths("sites.*.{name,gridiv}", "model.physics.frontal_area_index"),
    judges_together=(
        "model.physics.roughness_length_momentum",
        "sites.*.initial_states.dectr.porosity_id",
        *property_paths(
            "land_cover.<surface>.sfr",
            "land_cover.bldgs.{bldgh,faibldg}",
            "land_cover.dectr.lai.{lai_max,lai_min}",
            "land_cover.dectr.{fai_deciduous_tree,height_deciduous_tree,"
            "porosity_max_deciduous,porosity_min_deciduous}",
            "land_cover.evetr.{fai_evergreen_tree,height_evergreen_tree}",
            "surfacearea",
        ),
    ),
    depends_on=("land_cover",),
    switch_paths=("model.physics.roughness_length_momentum",),
    when=lambda view: resolve_roughness_mom_code(view.physics.raw) == 3,
    when_description="roughness_length_momentum is macdonald",
    level="config_runnable",
    codes=("scheme.incompatible",),
)
def validate_macdonald_roughness_length(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Refuse the MacDonald method where it gives a roughness length of zero.

    The method lowers the roughness length towards zero as the plan area of
    buildings and trees, less the porosity of the trees, nears the whole site,
    or as the frontal area index nears zero. Paved, grass, bare
    soil and water surfaces add their own roughness; without them nothing is
    left, and the wind profile has no value.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        At most one result per site.

    Notes
    -----
    - The porosity of deciduous trees changes with their leaves. The roughness
      length is judged at the porosity they start with and at both limits they
      can reach.
    - A missing, null or non-numeric input is left to its own checks.
    """
    view = _view(context)
    fai_modelled = view.physics.code("frontal_area_index", 0) == 1
    results: list[ValidationResult] = []
    for site in view.sites:
        porosities = (initial_dectr_porosity(site), *seasonal_dectr_porosities(site))
        computed = [
            _computed_roughness(site, 3, fai_modelled, porosity)
            for porosity in porosities
        ]
        if not any(
            heights is not None and heights[1] < SMALLEST_ROUGHNESS_LENGTH
            for heights in computed
        ):
            continue
        results.append(
            ValidationResult(
                status="ERROR",
                category="MODEL_OPTIONS",
                code="scheme.incompatible",
                parameter="roughness_length_momentum",
                path="model.physics.roughness_length_momentum",
                site_index=site.index,
                site_gridid=site.model_gridiv,
                message=(
                    f"{site.model_name}: roughness_length_momentum: macdonald gives "
                    "a roughness length of zero for the buildings and trees of this "
                    f"site (land_cover.bldgs.sfr {site.surface_sfr('bldgs'):.10g}). "
                    "Use roughness_length_momentum: variable or fixed."
                ),
            )
        )
    return results


@RulesRegistry.add_rule(
    "macdonald_tree_frontal_area",
    title="Tree frontal area for the MacDonald method",
    category="LAND_COVER",
    blocking_class="advisory",
    fix="none",
    reads=field_paths(
        "sites.*.{name,gridiv}",
        "model.physics.{frontal_area_index,roughness_length_momentum}",
    ),
    judges_together=property_paths(
        "land_cover.{evetr,dectr}.sfr",
        "land_cover.evetr.fai_evergreen_tree",
        "land_cover.dectr.fai_deciduous_tree",
    ),
    depends_on=("land_cover",),
    switch_paths=(
        "model.physics.roughness_length_momentum",
        "model.physics.frontal_area_index",
    ),
    when=lambda view: (
        resolve_roughness_mom_code(view.physics.raw) == 3
        and view.physics.code("frontal_area_index", 0) == 0
    ),
    when_description=(
        "roughness_length_momentum is macdonald and frontal_area_index is observed"
    ),
    level="config_runnable",
    codes=("land_cover.frontal_area",),
)
def validate_macdonald_tree_frontal_area(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Warn where the frontal area index of trees is too large for their cover.

    The MacDonald method takes its roughness length from the frontal area
    index. A value that stays the same while the trees become few makes a site
    with hardly any trees as rough as a wood. The warning fires above three
    times the index that ``frontal_area_index: modelled`` gives solid crowns,
    1.655 times the fraction of the trees.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        At most one warning per site for each of the two tree types.

    Notes
    -----
    - Trees with a fraction of zero are not checked: the model does not read
      their frontal area index.
    - A missing, null or non-numeric input is left to its own checks.
    """
    results: list[ValidationResult] = []
    for site in _view(context).sites:
        for name, _, fai_field, label in ROUGHNESS_ELEMENT_FIELDS:
            if name == "bldgs":
                continue
            fraction = site.surface_sfr(name)
            surface = site.model_surface(name) or {}
            given = as_float(site.surface_field(name, surface, fai_field))
            if fraction is None or fraction <= 0.0 or given is None:
                continue
            estimate = CROWN_FRONTAL_RATIO * fraction
            if given <= TREE_FRONTAL_AREA_FACTOR * estimate:
                continue
            results.append(
                _warning(
                    site,
                    "LAND_COVER",
                    f"land_cover.{name}.{fai_field}",
                    "land_cover.frontal_area",
                    f"{site.model_name}: {fai_field} ({given:g}) is more than "
                    f"{TREE_FRONTAL_AREA_FACTOR:g} times what crowns of usual shape "
                    f"have on a land cover fraction of {fraction:g} (about "
                    f"{estimate:.2g}). roughness_length_momentum: macdonald takes "
                    f"its roughness length from this value. Give the frontal area "
                    f"of the {label} divided by the area of the whole site, or use "
                    "frontal_area_index: modelled.",
                )
            )
    return results


# ``roughness_length_heat`` codes the heat roughness rule tells apart.
_VG00_CODE = HeatRoughnessMethod.VOOGT_GRIMMOND.value
_K09_CODE = HeatRoughnessMethod.KAWAI.value


@RulesRegistry.add_rule(
    "heat_roughness_without_buildings",
    title="Heat roughness option without buildings",
    category="MODEL_OPTIONS",
    blocking_class="advisory",
    fix="none",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *property_paths("land_cover.bldgs.sfr"),
    ),
    judges_together=(
        *field_paths("model.physics.roughness_length_heat"),
        *property_paths("land_cover.bldgs.sfr"),
    ),
    depends_on=("land_cover",),
    switch_paths=("model.physics.roughness_length_heat",),
    when=lambda view: (
        view.physics.code("roughness_length_heat", _K09_CODE) == _VG00_CODE
    ),
    when_description="roughness_length_heat is VG00",
    level="config_runnable",
    own_codes={
        "scheme.unsuited_site": (
            "Selected option was derived for a kind of site that this one is not."
        ),
    },
)
def validate_heat_roughness_without_buildings(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Warn where ``VG00`` heat roughness is used on a site without buildings.

    ``roughness_length_heat: VG00`` was derived over a built-up area (Voogt and
    Grimmond, 2000), so a site without buildings that uses it gets a warning.
    On smooth open ground it gives so small a heat roughness length that the
    surface can hardly lose heat to the air and becomes far too hot.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        At most one warning per site.

    Notes
    -----
    - Any building fraction above zero is accepted: the paper gives no lower
      limit. Trees do not count as buildings.
    - An omitted ``bldgs`` or ``bldgs.sfr`` takes the model default, which is
      above zero. A null, negative or non-numeric fraction is left to its own
      checks.
    """
    return [
        _warning(
            site,
            "MODEL_OPTIONS",
            "model.physics.roughness_length_heat",
            "scheme.unsuited_site",
            f"{site.model_name}: roughness_length_heat: VG00 was derived over a "
            "built-up area, and this site has no buildings "
            "(land_cover.bldgs.sfr is 0). On smooth open ground it makes the "
            "surface far too hot. For open ground, consider "
            "roughness_length_heat: B82, which takes a tenth of the momentum "
            "roughness length.",
        )
        for site in _view(context).sites
        if site.surface_sfr("bldgs") == 0
    ]


#: Scalars whose range the rule below checks, where the run needs them.
_SCHEME_SCALARS = (
    "h_std",
    "n_buildings",
    "temperature_air_annual_mean",
    "temperature_air_month_mean_diffmax",
    *sorted(_REQUIRED_FIELD_SCALARS),
)


@RulesRegistry.add_rule(
    "site_scheme_scalars_present",
    title="Usable scheme site values",
    category="SITE",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.stebbs.enabled",
            "model.physics.{ehc_surface_coupling,roughness_length_momentum,"
            "roughness_sublayer,storage_heat}",
        ),
        *property_paths("land_cover.<surface>.sfr"),
    ),
    judges_alone=property_paths("lambda_c", *_SCHEME_SCALARS),
    waits_for=what_decides(
        property_paths(*_SCHEME_SCALARS),
        usable=property_paths("lambda_c", *_SCHEME_SCALARS),
    ),
    when_description="always; range checks only where the scheme reads the scalar",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def validate_site_scheme_scalars_present(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Refuse scheme-gated site scalars the engine cannot use.

    ``z0m_in`` and ``zdm_in`` (read with fixed momentum roughness or a
    roughness sublayer method other than HF08), ``lambda_c`` (DyOHM storage
    heat), ``pipecapacity`` and ``runofftowater`` (non-water surfaces and their
    drainage to open water), ``n_buildings`` and ``h_std`` (where the
    roughness sublayer can run), ``temperature_air_annual_mean`` (STEBBS, or
    any storage heat method other than OHM and building-only DyOHM) and
    ``temperature_air_month_mean_diffmax`` (STEBBS or implicit EHC) must be
    finite numbers within range where they are read, and must not be NaN or
    infinite anywhere.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per refused scalar (empty when nothing is reported).

    Notes
    -----
    - ``lambda_c``, ``n_buildings``, ``h_std`` and the two air temperatures
      take their model defaults when omitted.
    - For ``storage_heat`` ``dyohm`` and ``dyohm_building``,
      ``dyohm_storage_inputs`` checks ``lambda_c`` and requires a strictly
      positive value.
    - Missing or null ``z0m_in``, ``zdm_in``, ``pipecapacity`` or
      ``runofftowater`` values are reported by ``site_required_scheme_fields``.
    """
    results: list[ValidationResult] = []
    for site in _view(context).sites:
        props = _properties(site)
        if props is None:
            continue
        needed = {
            name: context.needs(_of_site(site, name))
            for name in ("lambda_c", *_SCHEME_SCALARS)
        }
        values: dict[str, Any] = {}
        for name, is_needed in needed.items():
            if context.is_refused(_of_site(site, name)):
                continue
            if name == "lambda_c" and is_needed:
                continue  # Left to ``dyohm_storage_inputs``.
            value = (
                unwrap_entry(props.get(name))
                if site.live
                else _field_value(props, "site", name, integer=name == "n_buildings")
            )
            if value is _UNCOERCIBLE or (
                value is None and name in _REQUIRED_FIELD_SCALARS
            ):
                continue
            values[name] = value
        for name, value in values.items():
            for message in check_site_scheme_scalars(
                {name: value}, needed, site.model_name
            ):
                results.append(
                    _error(site, name, site_scheme_scalar_code(name, value), message)
                )
    return results


# ---------------------------------------------------------------------------
# P3a: daylight saving comparison
# ---------------------------------------------------------------------------


def _start_year(view: TypedConfigView) -> int | None:
    """Read the model year as an integer, or none."""
    if view.start_time is None:
        return None
    try:
        return int(str(view.start_time)[:4])
    except (TypeError, ValueError):
        return None


def _dls_pair(site: SiteView) -> tuple[Any, Any]:
    anthro = site.anthropogenic_emissions
    start = unwrap_entry(anthro.get("startdls")) if anthro else None
    end = unwrap_entry(anthro.get("enddls")) if anthro else None
    return start, end


def _when_dls_comparable(view: TypedConfigView) -> bool:
    """Guard: a start year is set and a site configures both DST days."""
    if _start_year(view) is None:
        return False
    return any(
        start is not None and end is not None
        for start, end in (_dls_pair(site) for site in view.sites)
    )


def _has_valid_coordinates(lat: float | None, lng: float | None) -> bool:
    return (
        lat is not None
        and lng is not None
        and math.isfinite(lat)
        and math.isfinite(lng)
        and -90 <= lat <= 90
        and -180 <= lng <= 180
    )


@RulesRegistry.add_rule(
    "dls_schedule_mismatch",
    title="Daylight saving dates",
    category="GEOGRAPHY",
    blocking_class="advisory",
    fix="none",
    reads=field_paths("sites.*.{name,gridiv}"),
    judges_together=(
        *field_paths("model.control.start_time"),
        *property_paths("{lat,lng}", "anthropogenic_emissions.{startdls,enddls}"),
    ),
    depends_on=("geographic",),
    when=_when_dls_comparable,
    when_description="start date set and a site gives both startdls and enddls",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
    own_codes={
        "geography.dls_schedule_mismatch": (
            "Configured daylight saving dates do not match the expected schedule for "
            "the site location and year."
        ),
    },
)
def validate_dls_schedule_mismatch(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Note when configured DST days differ from the site's computed schedule.

    The schedule is computed from the site coordinates for the year of
    ``model.control.start_time``. Sites whose pair is invalid or half set, or
    whose schedule has several periods or a shift other than one hour, are
    reported by ``geographic`` and not compared here.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One INFO note per differing ``startdls`` or ``enddls``, matching
        the model's information-level message.
    """
    view = _view(context)
    year = _start_year(view)
    if year is None:
        return []
    results: list[ValidationResult] = []
    for site in view.sites:
        start, end = _dls_pair(site)
        if start is None or end is None:
            continue
        violations, half, start_int, end_int = check_dls_doy_pair(
            start, end, model_year=year
        )
        if violations or half or start_int is None or end_int is None:
            continue
        lat = as_float(
            site.properties.get("lat", _default("site", "lat")), allow_bool=True
        )
        lng = as_float(
            site.properties.get("lng", _default("site", "lng")), allow_bool=True
        )
        if not _has_valid_coordinates(lat, lng):
            continue
        try:
            schedule = resolve_dst_schedule(DLSCheck(lat=lat, lng=lng, year=year))
        except Exception:
            schedule = DSTSchedule(scan_complete=False)
        if schedule.has_multiple_periods or schedule.has_non_hourly_dst:
            continue
        for name, message in check_dls_schedule_mismatch(
            start_int,
            end_int,
            calculated_start=schedule.start,
            calculated_end=schedule.end,
            lat=lat,
            lng=lng,
            site_name=site.model_name,
        ):
            results.append(
                _warning(
                    site,
                    "GEOGRAPHY",
                    f"anthropogenic_emissions.{name}",
                    "geography.dls_schedule_mismatch",
                    message,
                    status="INFO",
                )
            )
    return results


# ---------------------------------------------------------------------------
# P3b: irrigation engine inputs and conductance
# ---------------------------------------------------------------------------


def _irrigation_fraction_is_null(surface: Mapping[str, Any]) -> bool:
    for key in spellings_of(None, "irrigation_fraction"):
        if key in surface:
            return unwrap_entry(surface[key]) is None
    return False


def _null_fraction_surfaces(props: Mapping[str, Any]) -> list[str]:
    land_cover = _block(props, "land_cover")
    if not land_cover:
        return []
    found: list[str] = []
    for name in ("evetr", "dectr", "grass"):
        surface = land_cover.get(name, _ABSENT)
        if surface is _ABSENT or surface is None:
            continue
        surface = unwrap_entry(surface)
        if isinstance(surface, Mapping) and _irrigation_fraction_is_null(surface):
            found.append(name)
    return found


#: The irrigation fields that must hold a value, and what reads them.
_IRRIGATION_READERS = {
    "h_maintain": "modelled irrigation is active",
    "internalwateruse_h": "water use is modelled with irrigation or observed",
}
_IRRIGATION_INPUTS = property_paths(
    "irrigation.{faut,h_maintain,internalwateruse_h}",
    "land_cover.<vegetated>.irrigation_fraction",
)


def _reports_irrigation(site: SiteView, path: str) -> bool:
    """Return whether the rule reports *path* if the run needs it.

    Of an ``irrigation_fraction`` it only reports a null.
    """
    if not path.endswith(".irrigation_fraction"):
        return True
    return path.split(".")[-2] in _null_fraction_surfaces(site.properties)


def _missing_irrigation_input(site: SiteView, field: str, reader: str):
    return ValidationResult(
        status="ERROR",
        category="IRRIGATION",
        parameter=field,
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=(
            f"sites[{site.index}] ({site.model_name}): {field} (None) must be a "
            f"finite number when {reader}"
        ),
        code=absent_field_code(field),
        verdict="needs_input",
    )


@RulesRegistry.add_rule(
    "irrigation_engine_inputs_present",
    title="Usable irrigation inputs",
    category="IRRIGATION",
    blocking_class="invariant",
    fix="none",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.water_use"),
        *property_paths("irrigation.daywat.<weekday>", "land_cover.<vegetated>.sfr"),
    ),
    judges_alone=_IRRIGATION_INPUTS,
    waits_for=what_decides(
        _IRRIGATION_INPUTS, reported=_reports_irrigation, usable=_IRRIGATION_INPUTS
    ),
    depends_on=("irrigation",),
    when_description="always; each input only where water use reads it",
    level="config_runnable",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
    ),
)
def validate_irrigation_engine_inputs_present(
    context: ValidationContext,
) -> list[ValidationResult]:
    """Refuse irrigation inputs the engine reads that are null or unusable.

    Under modelled irrigation (``water_use`` modelled and a ``daywat`` flag
    of 1) ``h_maintain`` is needed and ``faut`` must be a finite number in
    [0, 1]; under modelled irrigation or observed water use
    ``internalwateruse_h`` is needed; whenever water use is modelled the
    ``irrigation_fraction`` of vegetation that has an area must not be null (no
    other surface is irrigated). Wherever it is not read, ``faut`` must still
    not be NaN or infinite.

    Parameters
    ----------
    context : ValidationContext
        Immutable validation context; rules read the configuration through
        ``context.view``.

    Returns
    -------
    list of ValidationResult
        One result per refused input (empty when nothing is reported).

    Notes
    -----
    An omitted field takes its model default (``h_maintain`` and
    ``internalwateruse_h`` have none); an inactive placeholder such as
    ``"TBD"`` is not reported.
    """
    results: list[ValidationResult] = []
    for site in _view(context).sites:
        props = _properties(site)
        if props is None:
            continue
        # Another check reports a block that is null or of a wrong type.
        irrigation = _block(props, "irrigation")
        missing = {
            f"irrigation.{name}": reader
            for name, reader in _IRRIGATION_READERS.items()
            if irrigation is not None
            and _field_value(irrigation, "irrigation", name) is None
        }
        for surface in _null_fraction_surfaces(props):
            missing[f"land_cover.{surface}.irrigation_fraction"] = (
                "water use is modelled (omit the field to use its default)"
            )
        for field, reader in missing.items():
            path = _of_site(site, field)
            if context.is_refused(path):
                continue
            if context.needs(path):
                results.append(_missing_irrigation_input(site, field, reader))
        if irrigation is None or context.is_refused(_of_site(site, "irrigation.faut")):
            continue
        faut = _field_value(irrigation, "irrigation", "faut")
        if faut is _UNCOERCIBLE:
            continue
        finding = check_irrigation_faut(
            faut,
            active=context.needs(_of_site(site, "irrigation.faut")),
            site_name=site.model_name,
        )
        if finding is not None:
            results.append(
                ValidationResult(
                    status="ERROR",
                    category="IRRIGATION",
                    parameter="irrigation.faut",
                    site_index=site.index,
                    site_gridid=site.model_gridiv,
                    message=finding,
                    code=scalar_value_code(faut, "irrigation.faut"),
                    verdict="needs_input",
                )
            )
    return results
