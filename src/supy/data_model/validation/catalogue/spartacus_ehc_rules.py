"""Document adapters for SPARTACUS geometry and EHC material layers."""

import re

from ...core.type import resolve_snow_use_code
from ..problem_codes import LAYER_INPUT, LAYER_LENGTH
from ..rules import (
    envelope_kernels as envelope,
    facet_water_kernels as water,
    spartacus_ehc_kernels as checks,
)
from ..rules.typed_view import TypedConfigView, model_bool
from .field_paths import ENVELOPE_FACET_PATHS, field_paths, property_paths
from .rules_core import STATIC_RULE_CATALOGUE, RulesRegistry, ValidationResult
from .waiting import null_thermal_layers, what_decides

_NET = "model.physics.net_radiation"
_STORAGE = "model.physics.storage_heat"


def layer_site(site, *, states=False, user_set_paths=None):
    """Adapt one site; ``states`` adds its ``initial_states`` block."""
    initial = None
    if states and site.raw.get("initial_states", {}) is not None:
        initial = site.initial_states
    return checks.LayerSite(
        site.index,
        site.model_name,
        site.properties,
        initial,
        strict=site.live,
        user_set_paths=user_set_paths,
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
        suggested_value=finding.fix,
        verdict="needs_input",
        _layer_check=layer_check,
    )


def _spartacus(view: TypedConfigView) -> bool:
    return view.physics.is_spartacus_enabled


def _direct_albedo_on(view):
    return _spartacus(view) and any(
        checks.direct_albedo_on(layer_site(site)) for site in view.sites
    )


def _reads_layers(view: TypedConfigView) -> bool:
    return _spartacus(view) or view.physics.code("storage_heat", 1) == 5


def _check_parameters(view):
    return _spartacus(view) or any(
        checks.spartacus_inputs(layer_site(site), active=False) for site in view.sites
    )


@RulesRegistry.add_rule(
    "vertical_layer_dimensions",
    metadata=STATIC_RULE_CATALOGUE["vertical_layer_dimensions"],
)
def validate_dimensions(context):
    """Check active vertical arrays and facet properties without repairing input."""
    results = []
    for site in context.view.sites:
        layers = f"sites[{site.index}].properties.vertical_layers"
        if not context.reads(layers):
            continue
        sp = context.reads(f"{layers}.veg_ext")
        inputs = layer_site(site, states=True)
        findings = checks.layer_inputs(inputs, spartacus=sp)
        if checks.valid_count(inputs.count):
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


def _reports_block(_site, path):
    """Return whether *path* is the SPARTACUS block."""
    return path == ("properties", "spartacus")


@RulesRegistry.add_rule(
    "spartacus_inputs_present",
    title="SPARTACUS inputs",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.net_radiation"),
        *property_paths("land_cover.{evetr,dectr}.sfr"),
    ),
    judges_alone=property_paths(
        "spartacus",
        "spartacus.{air_ext_lw,air_ext_sw,air_ssa_lw,air_ssa_sw,"
        "ground_albedo_dir_mult_fact,n_stream_lw_forest,n_stream_lw_urban,"
        "n_stream_sw_forest,n_stream_sw_urban,n_vegetation_region_forest,"
        "n_vegetation_region_urban,use_sw_direct_albedo,veg_contact_fraction_const,"
        "veg_fsd_const,veg_ssa_lw,veg_ssa_sw}",
    ),
    reports_itself=_reports_block,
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
    """Require finite SPARTACUS inputs and valid stream and vegetation counts.

    ``layer_inputs_present`` asks for ``veg_contact_fraction_const`` and
    ``veg_fsd_const``, which have no default, where the run needs them.
    """
    return [
        _result(site, finding, "PHYSICS")
        for site in context.view.sites
        for finding in checks.spartacus_inputs(
            layer_site(site),
            active=context.reads(f"sites[{site.index}].properties.spartacus"),
        )
    ]


@RulesRegistry.add_rule(
    "spartacus_geometry",
    title="SPARTACUS geometry",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.net_radiation",
            "model.physics.stebbs.enabled",
        ),
        *property_paths("land_cover.{bldgs,dectr,evetr}.sfr"),
    ),
    judges_together=property_paths(
        "building_archetype.archetype_height",
        "land_cover.bldgs.bldgh",
        "land_cover.dectr.height_deciduous_tree",
        "land_cover.evetr.height_evergreen_tree",
        "vertical_layers.{building_frac,building_scale,height,nlayer,veg_frac,"
        "veg_scale}",
    ),
    switch_paths=(_NET,),
    when=_spartacus,
    when_description=(
        "SPARTACUS active; bldgh where bldgs.sfr > 0, archetype_height with STEBBS on, "
        "and the height of a tree against the top of the layers where its sfr > 0"
    ),
    codes=("value.out_of_range", "value.wrong_order"),
    own_codes={
        "spartacus.fraction_sum": (
            "SPARTACUS building and vegetation layer fractions exceed 1.0 in a "
            "vertical layer."
        ),
        "spartacus.ground_veg_missing": (
            "SPARTACUS upper layers contain vegetation while the ground-level "
            "vegetation fraction is zero."
        ),
        "spartacus.height_exceeds_domain": (
            "Building or tree height exceeds the top of the SPARTACUS vertical layer "
            "domain."
        ),
        "spartacus.veg_above_canopy": (
            "SPARTACUS layer contains nonzero vegetation fraction above the tallest "
            "configured tree height."
        ),
    },
)
def validate_geometry(context):
    """Check the layer boundaries, the content of each layer and the canopy.

    In ``vertical_layers``, ``height`` must start at 0, and each boundary must
    lie above the one before it. No entry of ``veg_frac`` may be below 0
    (#3081). In every SPARTACUS layer that contains buildings (``building_frac``
    above 0), ``building_scale`` must be above zero. In every layer that
    contains vegetation (``veg_frac`` above 0), ``veg_scale`` must be above
    zero (#3148). ``bldgh`` and the heights of trees must fit below the top of the
    layers where the site has buildings or those trees (``sfr`` above 0), and
    ``archetype_height`` wherever STEBBS is on. The building and vegetation fractions of
    a layer must not exceed 1 together, and vegetation must reach the lowest
    layer and end at the layer that holds the tallest tree. A tree that the site
    does not have counts for this only while it ends within the layers.

    Notes
    -----
    - EHC storage heat without SPARTACUS does not read these arrays.
    - A null, a text that is no number or an array of the wrong length is left
      to ``vertical_layer_dimensions``.
    - An array that is left out is not judged; ``layer_inputs_present`` asks for
      it where the run needs it.
    """
    view = context.view
    results = []
    if _spartacus(view):
        enabled = model_bool(
            view.physics.stebbs_block.get("enabled"),
            default=view.physics.stebbs_method_int in {1, 2},
        )
        for site in view.sites:
            inputs = layer_site(site)
            findings = checks.layer_boundaries(inputs)
            findings.extend(checks.building_height(inputs, stebbs=enabled))
            findings.extend(checks.fractions(inputs))
            findings.extend(checks.canopy(inputs))
            findings.extend(checks.layer_scales(inputs))
            results.extend(_result(site, f, "PHYSICS") for f in findings)
    return results


def _stebbs(view: TypedConfigView) -> bool:
    return view.physics.stebbs_method in {1, 2}


def _warning(site, finding):
    return ValidationResult(
        status="WARNING",
        category="PHYSICS",
        parameter=finding.path,
        path=f"sites[{site.index}].{finding.path}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=finding.message,
        code=finding.code,
        verdict="notice",
    )


@RulesRegistry.add_rule(
    "building_tree_heights_agree",
    title="Building and tree heights agree",
    category="PHYSICS",
    blocking_class="advisory",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.stebbs.enabled",
            "model.physics.{net_radiation,storage_heat}",
        ),
        *property_paths("land_cover.{bldgs,dectr,evetr}.sfr"),
    ),
    judges_together=property_paths(
        "building_archetype.archetype_height",
        "land_cover.bldgs.bldgh",
        "land_cover.dectr.height_deciduous_tree",
        "land_cover.evetr.height_evergreen_tree",
        "vertical_layers.{building_frac,height,veg_frac}",
    ),
    switch_paths=(_NET, _STORAGE, "model.physics.stebbs.enabled"),
    when=lambda view: _reads_layers(view) or _stebbs(view),
    when_description=(
        "per site and per comparison: bldgh against vertical_layers where "
        "bldgs.sfr > 0 under SPARTACUS radiation or EHC storage heat; bldgh "
        "against archetype_height where bldgs.sfr > 0 with STEBBS on; each tree "
        "height (dectr, evetr) with sfr > 0 against the vegetated layers under "
        "SPARTACUS radiation"
    ),
    own_codes={
        "building.height_archetype_mismatch": (
            "Building height differs from the STEBBS building archetype height."
        ),
        "building.height_profile_mismatch": (
            "Building height differs from the mean building height implied by the "
            "vertical layer profile."
        ),
        "spartacus.tree_above_vegetation": (
            "Tree height lies above the top of the highest SPARTACUS vertical layer "
            "that holds vegetation."
        ),
    },
)
def validate_heights_agree(context):
    """Warn when the heights given for the same buildings, or trees, do not match.

    The heights a configuration gives for the same buildings, and for the
    same trees, must match (#2931). The validator warns when the building
    height ``land_cover.bldgs.bldgh`` differs from the mean building height
    implied by ``vertical_layers``,
    ``sum(building_frac[i] * (height[i+1] - height[i])) / building_frac[0]``,
    or, with STEBBS on, from ``building_archetype.archetype_height``. It also
    warns when a tree height is above the top of the highest vertical layer
    that holds vegetation (``veg_frac`` > 0). Values within 1e-6 m count as
    equal; there is no other tolerance. No value is changed, and the run is
    not stopped.

    Notes
    -----
    - A null or ``-999`` entry in ``vertical_layers.height`` or
      ``building_frac``, arrays of mismatched length, or ``building_frac[0]``
      not above 0 leave the building profile uncompared. A missing, ``-999`` or
      non-positive ``archetype_height``, ``bldgh`` or tree height leaves that
      comparison out.
    - The tree comparison is left out when no layer holds vegetation:
      ``spartacus.lowest_layer_mismatch`` reports a ``veg_frac`` of zeros. It is
      also left out when the tree is above the whole domain
      (``spartacus_geometry`` reports that).
      Trees below the vegetated layers are reported by ``spartacus_geometry``.
    - Where a field holds a value it never allows (a wrong type, a null or a
      number, such as a null in ``building_frac`` or a ``bldgh`` of -999), the
      whole rule waits for that site until the value is corrected. An error
      that depends on other fields or on the scheme (such as arrays of
      mismatched length) does not hold the rule back.
    - An omitted ``archetype_height`` or ``vertical_layers`` array is not compared.
    """
    view = context.view
    layers, stebbs, sp = _reads_layers(view), _stebbs(view), _spartacus(view)
    return [
        _warning(site, finding)
        for site in view.sites
        for finding in checks.height_agreement(
            layer_site(site, user_set_paths=context.user_set_paths),
            layers=layers,
            stebbs=stebbs,
            spartacus=sp,
        )
    ]


def _layers_carry_building_water(view: TypedConfigView) -> bool:
    try:
        snow = resolve_snow_use_code(view.physics.read("snow_use", 0))
    except (TypeError, ValueError):
        snow = None
    return water.layers_carry_building_water(
        view.physics.code("storage_heat", 1), view.physics.code("net_radiation", 3), snow
    )


@RulesRegistry.add_rule(
    "building_facet_water_agree",
    title="Building and layer water values agree",
    category="PHYSICS",
    blocking_class="advisory",
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{net_radiation,snow_use,storage_heat}",
        ),
        *property_paths(
            "land_cover.bldgs.sfr",
            "vertical_layers.{building_frac,building_scale,height,nlayer}",
        ),
    ),
    judges_together=property_paths(
        "land_cover.bldgs.{state_limit,wet_threshold}",
        "vertical_layers.{roofs,walls}.*.{state_limit,wet_threshold}",
    ),
    switch_paths=(_NET, _STORAGE, "model.physics.snow_use"),
    when=_layers_carry_building_water,
    when_description=(
        "EHC storage heat with SPARTACUS radiation and snow off, at sites where "
        "bldgs.sfr > 0"
    ),
    own_codes={
        "building.facet_water_mismatch": (
            "A water property of the buildings is not used, because every roof and "
            "wall layer has its own value and their area-weighted mean differs."
        ),
    },
)
def validate_facet_water(context):
    """Warn when no roof or wall uses the water values given for the buildings.

    When roofs and walls carry the building's water balance, a roof or wall
    layer without its own ``state_limit`` or ``wet_threshold`` uses the value
    given for ``land_cover.bldgs`` (#2933). Values given for the layers are
    kept, ``land_cover.bldgs`` then takes their area-weighted mean, and a
    ``land_cover.bldgs`` value that no layer uses is reported if it differs
    from that mean by more than one part in a million. The run is not stopped.

    Notes
    -----
    - Each property is settled alone, and each site alone. There is one
      finding for the property, not one for each layer.
    - Where only some layers have a value, the others use the building value
      and nothing is reported.
    - Where ``land_cover.bldgs`` has no value, layers without one use its
      schema default. Nothing is reported.
    - A value written in the configuration counts as given, even when it equals
      the schema default. Zero is a valid value.
    - Where a layer value is negative no mean is taken, and nothing is reported
      about that property.
    - The areas are those the model uses: for roofs, the part of
      ``building_frac`` not covered by the layer above; for walls,
      ``4 * building_frac / building_scale`` times the depth of the layer.
    - ``soil_store_capacity`` is not shared. For ``land_cover.bldgs`` it is the
      soil beneath the building; for a roof or wall it is water held in the
      layer itself.
    """
    return [
        _warning(site, finding)
        for site in context.view.sites
        for finding in water.unused_building_water(
            layer_site(site, user_set_paths=context.user_set_paths)
        )
    ]


@RulesRegistry.add_rule(
    "spartacus_direct_albedo",
    title="Direct-beam albedo multipliers",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}", "model.physics.net_radiation"),
        *property_paths(
            "land_cover.<surface>.sfr",
            "spartacus.use_sw_direct_albedo",
            "vertical_layers.building_frac",
        ),
    ),
    judges_together=(
        *field_paths("sites.*.initial_states.<vegetated>.{alb_id,lai_id}"),
        *property_paths(
            "land_cover.<vegetated>.lai.{lai_max,lai_min}",
            "land_cover.<vegetated>.{alb_max,alb_min}",
            "land_cover.{paved,bldgs,bsoil,water}.alb",
            "spartacus.ground_albedo_dir_mult_fact",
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
    - The albedo of grass changes with its leaf area, up to ``alb_max``, so
      ``alb_max`` is the value checked, whatever the season of the run and
      also where the leaf area is observed. Where ``lai_max`` is not greater
      than ``lai_min`` the albedo does not change and the value at the start
      counts.
    - On a site of buildings and trees only, the multiplier applies to the
      mean albedo of the site, with the trees at their highest albedo.
    - SPARTACUS does not use the albedo of snow.
    """
    view = context.view
    return [
        _result(site, finding, "PHYSICS")
        for site in view.sites
        for finding in checks.direct_albedo(layer_site(site, states=True))
    ]


_COUNT = "properties.vertical_layers.nlayer"


def _from_envelope(view, inputs):
    """Return what says of ``bldgs``, a roof or a wall whether the envelope gives it.

    EHC then takes its layers from there and does not read ``thermal_layers``.
    """
    spartacus = view.physics.is_spartacus_enabled

    def from_envelope(kind, index=None):
        if kind == "bldgs":
            return not spartacus and envelope.describes_building_slab(inputs)
        return envelope.facet_construction(inputs, kind, index) is not None

    return from_envelope


def _thermal_findings(context, site):
    def usable(path):
        return not context.is_refused(f"sites[{site.index}].{path}")

    def needed(path):
        return usable(path) and context.needs(f"sites[{site.index}].{path}")

    def read(path):
        return usable(path) and context.reads(f"sites[{site.index}].{path}")

    inputs = layer_site(site, states=True)
    method = context.view.physics.code("storage_heat", 1)
    yield from checks.temperatures(inputs, needed, usable, ehc=method == 5)

    from_envelope = _from_envelope(context.view, inputs)
    yield from checks.facet_materials(inputs, needed)
    for issue in (
        *checks.thermal_issues(inputs, method, needed, read, from_envelope),
        *(checks.soil_issues(inputs, needed) if usable(_COUNT) else ()),
    ):
        owner = issue["path"].split("/", 1)[1].replace("/", ".")
        owner = re.sub(r"\.(\d+)", r"[\1]", owner)
        yield checks.Finding(
            f"{owner}.{issue['param']}",
            issue["error_text"],
            issue["code"],
            fix=issue["fix"],
        )


def _reports_facet(site, path):
    """Return whether *path* is a start temperature, or null thermal layers."""
    return (
        path[:1] == ("initial_states",) and path[-1] == "temperature"
    ) or null_thermal_layers(site, path)


_THERMAL_INPUTS = (
    *field_paths(
        "sites.*.initial_states.{<surface>,roofs.*,walls.*}.{temperature,tin,tsfc}"
    ),
    *property_paths(
        "land_cover.<surface>.thermal_layers.{dz,k,rho_cp}",
        "vertical_layers.{roofs,walls}.*.{soil_store_capacity,thermal_layers.dz,"
        "thermal_layers.k,thermal_layers.rho_cp}",
    ),
)


@RulesRegistry.add_rule(
    "ehc_facet_inputs_present",
    title="EHC facet and layer inputs",
    category="PHYSICS",
    blocking_class="invariant",
    when_description=(
        "always. The boundary temperature (``tin``) check applies at each site with "
        "``storage_heat: ehc`` and ``ehc_surface_coupling: explicit``. Check the land "
        "covers with area. With SPARTACUS, check each roof and wall in place of "
        "the lumped building, including roofs with no exposed area. A restart "
        "still reads this boundary from the configuration"
    ),
    reads=(
        *field_paths(
            "sites.*.{name,gridiv}",
            "model.physics.{ehc_surface_coupling,net_radiation,storage_heat}",
        ),
        *property_paths("land_cover.<surface>.sfr", "vertical_layers.nlayer"),
        *ENVELOPE_FACET_PATHS,
    ),
    needs=_THERMAL_INPUTS,
    judges_alone=(
        "sites.*.initial_states",
        *property_paths("vertical_layers.{roofs,walls}.*.thermal_layers"),
    ),
    waits_for=what_decides(
        _THERMAL_INPUTS, usable=(*_THERMAL_INPUTS, f"sites.*.{_COUNT}")
    ),
    reports_itself=_reports_facet,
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
    """Check material layers, exposed facet soil stores and initial temperatures.

    A surface whose thermal layers are read by the chosen storage heat scheme must
    have all three lists: thickness (``dz``), conductivity (``k``) and heat capacity
    (``rho_cp``). A missing list is an error. ``ehc`` and ``dyohm`` read them for
    every surface, ``dyohm_building`` for ``bldgs`` only and ``stebbs`` for every
    surface except ``bldgs``. Under ``dyohm`` and ``dyohm_building``,
    ``dyohm_storage_inputs`` reports the lists of ``bldgs``. The lists of a roof
    or wall, and those of ``bldgs`` with ``ehc`` without SPARTACUS, can be left out
    where the run takes them from ``building_archetype.envelope``.

    A null temperature is an error where its field needs a value.

    When explicit EHC needs a boundary temperature (`tin`), supply a temperature
    in degrees Celsius. The missing value flag `-999` is an error, just like `null`.
    """
    return [
        _result(site, finding, "PHYSICS")
        for site in context.view.sites
        for finding in _thermal_findings(context, site)
    ]


def _reads_thermal_layers(view):
    return view.physics.code("storage_heat", 1) in {5, 6, 7, 8}


_LAYER_SWITCHES = field_paths(
    "model.physics.{ehc_surface_coupling,net_radiation,storage_heat}"
)
_LAYER_LISTS = property_paths(
    "land_cover.<surface>.thermal_layers.{dz,k,rho_cp}",
    "vertical_layers.roofs.*.thermal_layers.{dz,k,rho_cp}",
    "vertical_layers.walls.*.thermal_layers.{dz,k,rho_cp}",
)


@RulesRegistry.add_rule(
    "thermal_layers_positive",
    title="Positive thermal layer values",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *field_paths("sites.*.{name,gridiv}"),
        *_LAYER_SWITCHES,
        *property_paths("land_cover.bldgs.sfr"),
        *ENVELOPE_FACET_PATHS,
    ),
    judges_alone=_LAYER_LISTS,
    # Not for the envelope: also where its values are wrong, the run takes the layers
    # from there, and the other surfaces have nothing to do with it.
    waits_for=(*_LAYER_SWITCHES, *_LAYER_LISTS),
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
    - With EHC, a roof, a wall or ``bldgs`` whose layers the run takes from
      ``building_archetype.envelope`` is not judged by its own lists. Whether a
      list has five numbers is still checked (``ehc_facet_inputs_present``).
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
        for inputs in (layer_site(site),)
        for finding in checks.layer_signs(
            inputs,
            code,
            _from_envelope(view, inputs),
            spartacus_on=_spartacus(view),
            explicit_coupling=view.physics.code("ehc_surface_coupling", 1) == 0,
        )
    ]
