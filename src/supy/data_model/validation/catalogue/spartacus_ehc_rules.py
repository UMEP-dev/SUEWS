"""Document adapters for SPARTACUS geometry and EHC material layers."""

import re

from ..problem_codes import LAYER_INPUT, LAYER_LENGTH
from ..rules import spartacus_ehc_kernels as checks
from ..rules.typed_view import TypedConfigView, model_bool
from .field_paths import field_paths, property_paths
from .rules_core import STATIC_RULE_CATALOGUE, RulesRegistry, ValidationResult

_NET = "model.physics.net_radiation"
_STORAGE = "model.physics.storage_heat"


def _inputs(site, *, states=False):
    """Adapt one site; ``states`` adds its ``initial_states`` block."""
    initial = None
    if states and site.raw.get("initial_states", {}) is not None:
        initial = site.initial_states
    return checks.LayerSite(
        site.index,
        site.model_name,
        site.properties,
        initial,
        strict=False,
    )


def _result(site, finding, category, *, layer_check=None):
    return ValidationResult(
        status="ERROR",
        category=category,
        parameter=finding.path,
        path=f"sites[{site.index}].{finding.path}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=finding.message,
        code=finding.code,
        verdict="needs_input",
        _layer_check=layer_check,
    )


def _spartacus(view: TypedConfigView) -> bool:
    return view.physics.is_spartacus_enabled


def _direct_albedo_on(view):
    return _spartacus(view) and any(
        checks.direct_albedo_on(_inputs(site)) for site in view.sites
    )


def _check_parameters(view):
    return _spartacus(view) or any(
        checks.spartacus_inputs(_inputs(site), active=False) for site in view.sites
    )


@RulesRegistry.add_rule(
    "vertical_layer_dimensions",
    metadata=STATIC_RULE_CATALOGUE["vertical_layer_dimensions"],
)
def validate_dimensions(context):
    """Check active vertical arrays and facet properties without repairing input."""
    view = context.view
    sp = _spartacus(view)
    ehc = view.physics.code("storage_heat", 1) == 5
    results = []
    for site in view.sites:
        inputs = _inputs(site, states=True)
        findings = checks.layer_inputs(inputs, active=sp or ehc, spartacus=sp)
        if (sp or ehc) and checks.valid_count(inputs.count):
            findings.extend(checks.dimensions(inputs, spartacus=sp))
        results.extend(
            _result(
                site,
                f,
                "STRUCTURE",
                layer_check=LAYER_LENGTH if f.length_mismatch else LAYER_INPUT,
            )
            for f in findings
        )
    return results


@RulesRegistry.add_rule(
    "spartacus_inputs_present",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.net_radiation"),
        *property_paths(
            "land_cover.{evetr,dectr}.sfr",
            "spartacus.{air_ext_lw,air_ext_sw,air_ssa_lw,air_ssa_sw,"
            "ground_albedo_dir_mult_fact,n_stream_lw_forest,n_stream_lw_urban,"
            "n_stream_sw_forest,n_stream_sw_urban,n_vegetation_region_forest,"
            "n_vegetation_region_urban,use_sw_direct_albedo,"
            "veg_contact_fraction_const,veg_fsd_const,veg_ssa_lw,veg_ssa_sw}",
        ),
    ),
    switch_paths=(_NET,),
    when=_check_parameters,
    when_description="SPARTACUS active or non-finite SPARTACUS input",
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
def validate_spartacus_inputs(context):
    """Require finite SPARTACUS inputs and valid stream and vegetation counts."""
    view = context.view
    return [
        _result(site, finding, "PHYSICS")
        for site in view.sites
        for finding in checks.spartacus_inputs(_inputs(site), active=_spartacus(view))
    ]


@RulesRegistry.add_rule(
    "spartacus_geometry",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.net_radiation",
            "model.physics.stebbs.enabled",
        ),
        *property_paths(
            "building_archetype.archetype_height",
            "land_cover.bldgs.bldgh",
            "land_cover.dectr.height_deciduous_tree",
            "land_cover.evetr.height_evergreen_tree",
            "vertical_layers.{building_frac,height,nlayer,veg_frac,veg_scale}",
        ),
    ),
    switch_paths=(_NET,),
    when=_spartacus,
    when_description="SPARTACUS active",
    codes=(
        "spartacus.fraction_sum",
        "spartacus.ground_veg_missing",
        "spartacus.height_exceeds_domain",
        "spartacus.veg_above_canopy",
    ),
)
def validate_geometry(context):
    """Check the radiation domain, combined occupancy and vegetation canopy."""
    view = context.view
    results = []
    if _spartacus(view):
        enabled = model_bool(
            view.physics.stebbs_block.get("enabled"),
            default=view.physics.stebbs_method_int in {1, 2},
        )
        for site in view.sites:
            inputs = _inputs(site)
            findings = checks.building_height(inputs, stebbs=enabled)
            findings.extend(checks.fractions(inputs))
            findings.extend(checks.canopy(inputs))
            results.extend(_result(site, f, "PHYSICS") for f in findings)
    return results


@RulesRegistry.add_rule(
    "spartacus_direct_albedo",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.net_radiation",
            "sites.*.initial_states.grass.{alb_id,lai_id}",
        ),
        *property_paths(
            "land_cover.grass.lai.{lai_max,lai_min}",
            "land_cover.grass.{alb_max,alb_min}",
            "land_cover.{paved,bsoil,water}.alb",
            "land_cover.{paved,grass,bsoil,water}.sfr",
            "spartacus.{ground_albedo_dir_mult_fact,use_sw_direct_albedo}",
            "vertical_layers.building_frac",
            "vertical_layers.roofs.*.{alb,roof_albedo_dir_mult_fact}",
        ),
    ),
    switch_paths=(_NET,),
    when=_direct_albedo_on,
    when_description="SPARTACUS active with use_sw_direct_albedo on",
    codes=("value.out_of_range",),
)
def validate_direct_albedo(context):
    """Keep each albedo times its direct-albedo multiplier between 0 and 1.

    With ``spartacus.use_sw_direct_albedo`` on, SPARTACUS multiplies the
    albedo of every ground surface present (all but buildings and trees) by
    ``ground_albedo_dir_mult_fact``, and the albedo of every layer with an
    exposed roof by that roof's ``roof_albedo_dir_mult_fact``.

    Notes
    -----
    The check uses the albedos a run starts with. For grass that is
    ``initial_states.grass.alb_id``, or the value the model derives from the
    initial LAI when it is omitted. Snow and seasonal changes can still raise a
    product above 1 during a run.
    """
    view = context.view
    return [
        _result(site, finding, "PHYSICS")
        for site in view.sites
        for finding in checks.direct_albedo(_inputs(site, states=True))
    ]


def _thermal_findings(view, site):
    inputs = _inputs(site, states=True)
    sh = view.physics.code("storage_heat", 1)
    sp = _spartacus(view)
    yield from checks.temperatures(inputs, ehc=sh == 5, spartacus=sp)
    issues = checks.thermal_issues(inputs, sh, spartacus_on=sp)
    if sh == 5 and sp:
        yield from checks.facet_materials(inputs)
        issues.extend(checks.soil_issues(inputs))
    for issue in issues:
        owner = issue["path"].split("/", 1)[1].replace("/", ".")
        owner = re.sub(r"\.(\d+)", r"[\1]", owner)
        yield checks.Finding(
            f"{owner}.{issue['param']}", issue["error_text"], issue["code"]
        )


def _check_thermal(view):
    # Some supplied material properties and tsfc are read even outside EHC.
    return view.physics.code("storage_heat", 1) == 5 or any(
        finding for site in view.sites for finding in _thermal_findings(view, site)
    )


@RulesRegistry.add_rule(
    "ehc_facet_inputs_present",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{net_radiation,storage_heat}",
            "sites.*.initial_states.<surface>.{temperature,tin,tsfc}",
            "sites.*.initial_states.roofs.*.{temperature,tin,tsfc}",
            "sites.*.initial_states.walls.*.{temperature,tin,tsfc}",
        ),
        *property_paths(
            "land_cover.<surface>.thermal_layers.{dz,k,rho_cp}",
            "vertical_layers.nlayer",
            "vertical_layers.roofs.*.soil_store_capacity",
            "vertical_layers.roofs.*.thermal_layers.{dz,k,rho_cp}",
            "vertical_layers.walls.*.soil_store_capacity",
            "vertical_layers.walls.*.thermal_layers.{dz,k,rho_cp}",
        ),
    ),
    switch_paths=(_STORAGE, _NET),
    when=_check_thermal,
    when_description="EHC active or invalid thermal inputs read by another scheme",
    codes=(
        "field.missing",
        "field.needed_by_scheme",
        "value.not_finite",
        "value.out_of_range",
        "value.wrong_type",
        "vertical_layers.dimension_mismatch",
    ),
)
def validate_thermal_inputs(context):
    """Check material layers, exposed facet soil stores and initial temperatures."""
    view = context.view
    return [
        _result(site, f, "PHYSICS")
        for site in view.sites
        for f in _thermal_findings(view, site)
    ]


def _reads_thermal_layers(view):
    return view.physics.code("storage_heat", 1) in {5, 6, 7, 8}


@RulesRegistry.add_rule(
    "thermal_layers_positive",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{ehc_surface_coupling,net_radiation,storage_heat}",
        ),
        *property_paths(
            "land_cover.<surface>.thermal_layers.{dz,k,rho_cp}",
            "vertical_layers.roofs.*.thermal_layers.{dz,k,rho_cp}",
            "vertical_layers.walls.*.thermal_layers.{dz,k,rho_cp}",
        ),
    ),
    switch_paths=(_STORAGE, _NET),
    when=_reads_thermal_layers,
    when_description="storage_heat is EHC, DyOHM, DyOHM building or STEBBS",
    codes=("value.out_of_range",),
)
def validate_thermal_layers_positive(context):
    """Require a positive ``dz``, ``k`` and ``rho_cp`` in every layer read.

    Notes
    -----
    - EHC reads all layers of every land-cover surface, whatever its fraction.
      With SPARTACUS radiation it reads the roof and wall facets instead of
      ``bldgs``.
    - DyOHM reads the outermost layer of every surface, DyOHM building the
      outermost layer of ``bldgs``, and STEBBS the outermost layer of every
      surface except ``bldgs``.
    - Under EHC, a column with ``dz`` of ``-999`` or ``rho_cp`` of 0 in every
      layer counts as absent: that surface or facet stores no heat, and the
      column is not judged. With explicit surface coupling, ``-999`` in the
      first ``dz`` is enough. One exception: with explicit coupling and
      SPARTACUS radiation, ``rho_cp`` of 0 in every layer of ``water`` is
      refused, because the run would never end.
    - Anywhere else, ``-999`` is refused like any other non-positive value.
    - With explicit EHC surface coupling the model gives no error for such a
      layer, but the layer is refused there too. With SPARTACUS radiation, a bad
      layer in ``water`` can keep the run from ever ending.
    """
    view = context.view
    code = view.physics.code("storage_heat", 1)
    return [
        _result(site, finding, "PHYSICS")
        for site in view.sites
        for finding in checks.layer_signs(
            _inputs(site),
            code,
            spartacus_on=_spartacus(view),
            explicit_coupling=view.physics.code("ehc_surface_coupling", 1) == 0,
        )
    ]
