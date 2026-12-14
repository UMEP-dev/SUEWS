"""Document adapters for SPARTACUS geometry and EHC material layers."""

import re

from ..rules import spartacus_ehc_kernels as checks
from ..rules.typed_view import TypedConfigView, model_bool
from .rules_core import STATIC_RULE_CATALOGUE, RulesRegistry, ValidationResult

_NET = "model.physics.net_radiation"
_STORAGE = "model.physics.storage_heat"
_SITE = ("sites.*.name", "sites.*.gridiv")
_COVER = "sites.*.properties.land_cover"
_VERTICAL = "sites.*.properties.vertical_layers"
_SP = "sites.*.properties.spartacus"


def _inputs(site):
    return checks.LayerSite(
        site.index,
        site.model_name,
        site.properties,
        None if site.raw.get("initial_states", {}) is None else site.initial_states,
        strict=False,
    )


def _result(site, finding, code):
    return ValidationResult(
        status="ERROR",
        category=code.split(".", 1)[0],
        parameter=finding.path,
        path=f"sites[{site.index}].{finding.path}",
        site_index=site.index,
        site_gridid=site.model_gridiv,
        message=finding.message,
        code=code,
        verdict="needs_input",
    )


def _spartacus(view: TypedConfigView) -> bool:
    return view.physics.is_spartacus_enabled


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
        inputs = _inputs(site)
        findings = checks.layer_inputs(inputs, active=sp or ehc, spartacus=sp)
        results.extend(
            _result(site, f, "STRUCTURE.VERTICAL_LAYER_INPUT") for f in findings
        )
        if (sp or ehc) and checks.valid_count(inputs.count):
            results.extend(
                _result(
                    site,
                    f,
                    "STRUCTURE.VERTICAL_LAYER_DIMENSIONS"
                    if f.length_mismatch
                    else "STRUCTURE.VERTICAL_LAYER_INPUT",
                )
                for f in checks.dimensions(inputs, spartacus=sp)
            )
    return results


@RulesRegistry.add_rule(
    "spartacus_inputs_present",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(*_SITE, _NET, _SP, _COVER),
    switch_paths=(_NET,),
    when=_check_parameters,
    when_description="SPARTACUS active or non-finite SPARTACUS input",
)
def validate_spartacus_inputs(context):
    """Require finite SPARTACUS inputs and valid stream and vegetation counts."""
    view = context.view
    return [
        _result(site, finding, "PHYSICS.SPARTACUS_INPUTS")
        for site in view.sites
        for finding in checks.spartacus_inputs(_inputs(site), active=_spartacus(view))
    ]


@RulesRegistry.add_rule(
    "spartacus_geometry",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(
        *_SITE,
        _NET,
        _VERTICAL,
        _COVER,
        "model.physics.stebbs",
        "sites.*.properties.building_archetype",
    ),
    switch_paths=(_NET,),
    when=_spartacus,
    when_description="SPARTACUS active",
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
            results.extend(
                _result(site, f, "PHYSICS.SPARTACUS_GEOMETRY") for f in findings
            )
    return results


def _thermal_findings(view, site):
    inputs = _inputs(site)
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
        yield checks.Finding(f"{owner}.{issue['param']}", issue["error_text"])


def _check_thermal(view):
    # Some supplied material properties and tsfc are read even outside EHC.
    return view.physics.code("storage_heat", 1) == 5 or any(
        finding for site in view.sites for finding in _thermal_findings(view, site)
    )


@RulesRegistry.add_rule(
    "ehc_facet_inputs_present",
    category="PHYSICS",
    blocking_class="invariant",
    reads=(*_SITE, _STORAGE, _NET, _COVER, _VERTICAL, "sites.*.initial_states"),
    switch_paths=(_STORAGE, _NET),
    when=_check_thermal,
    when_description="EHC active or invalid thermal inputs read by another scheme",
)
def validate_thermal_inputs(context):
    """Check material layers, exposed facet soil stores and initial temperatures."""
    view = context.view
    return [
        _result(site, f, "PHYSICS.EHC_FACET_INPUTS")
        for site in view.sites
        for f in _thermal_findings(view, site)
    ]
