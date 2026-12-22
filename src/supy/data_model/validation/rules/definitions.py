"""Validator rules stated as definitions (gh#3060).

Each definition states what a rule reads, what it requires and what it reports.
The catalogue takes the rule's fields, codes and rulebook text from here, and
both the catalogue and the model checks judge with it.

A definition does not decide whether the selected schemes read its fields.
That depends on resolved option codes, so it stays in the function that
registers the rule, and ``when_description`` only describes it.

``templates`` holds the vocabulary. ``validation.catalogue`` registers each
definition with the function that reads its values.
"""

from __future__ import annotations

from ....constants import C2K
from ..required_fields import (
    STEBBS_SHADING_REQUIRED_MODES,
    stebbs_shading_requirements,
)
from .templates import (
    Above,
    AddsUpTo,
    Among,
    Definition,
    Finding,
    InOrder,
    OneOf,
    Present,
    Within,
)

VEGETATION_LAI_MAX_POSITIVE = Definition(
    rule_id="vegetation_lai_max_positive",
    category="LAND_COVER",
    when_description="active vegetated surfaces (sfr > 0)",
    each={"surface": ("evetr", "dectr", "grass")},
    fields={
        "sfr": "land_cover.{surface}.sfr",
        "lai_max": "land_cover.{surface}.lai.lai_max",
    },
    clauses=(
        Within(
            field="lai_max",
            above=0.0,
            unit="m2 m-2",
            when=Above("sfr", 0.0),
            finding=Finding(
                message=(
                    "{site}, properties.land_cover.{surface}.lai.lai_max must be "
                    "positive (> 0) when {surface}.sfr={sfr:g} > 0 (got {got}); "
                    "supply a positive lai_max (in m2 m-2) or set {surface}.sfr to 0 "
                    "if this vegetation type is absent"
                ),
                note=(
                    "Maximum LAI must be positive (> 0) on active {surface} surface "
                    "(sfr={sfr:g}, got lai_max={got})"
                ),
                fix=(
                    "Supply a positive lai_max (in m2 m-2), or set {surface}.sfr to 0 "
                    "if this vegetation type is absent"
                ),
            ),
        ),
    ),
    remark="A missing value is left to the missing-parameter checks.",
)

ROUGHNESS_LENGTH_ORDER = Definition(
    rule_id="roughness_length_order",
    category="SITE",
    when_description=(
        "z0m_in and zdm_in are read (fixed momentum roughness or RSL other than HF08)"
    ),
    options=(
        "model.physics.roughness_length_momentum",
        "model.physics.roughness_sublayer",
    ),
    fields={"z0m_in": "z0m_in", "zdm_in": "zdm_in"},
    clauses=(
        InOrder(
            field="z0m_in",
            below="zdm_in",
            finding=Finding(
                code="value.wrong_order",
                message="{site}: z0m_in ({z0m_in}) must be less than zdm_in ({zdm_in})",
            ),
        ),
    ),
    remark=(
        "Missing or null values are reported by ``site_required_scheme_fields``; "
        "values that are not finite numbers are left to their fields."
    ),
)

_SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
_SET_FRACTIONS = (
    "Set surface fractions (paved.sfr, bldgs.sfr, evetr.sfr, dectr.sfr, grass.sfr, "
    "bsoil.sfr, water.sfr) that sum to 1.0"
)

LAND_COVER_SUM = Definition(
    rule_id="land_cover_sum_kernel",
    category="LAND_COVER",
    each={"surface": _SURFACES},
    fields={"sfr": "land_cover.{surface}.sfr"},
    identity=(),
    clauses=(
        AddsUpTo(
            field="sfr",
            part="surface",
            parts=_SURFACES,
            total=1.0,
            exact_within=1e-6,
            near_within=1e-4,
            not_a_number=Finding(
                message=(
                    "Surface fraction '{surface}.sfr' ({value!r}) is not a finite "
                    "number"
                ),
                fix="Set surface fraction to a finite number between 0.0 and 1.0",
            ),
            outside=Finding(
                message=(
                    "Surface fraction '{surface}.sfr' ({got}) must be between 0.0 "
                    "and 1.0"
                ),
                fix="Set surface fraction between 0.0 and 1.0",
            ),
            all_zero=Finding(
                code="land_cover.all_fractions_zero",
                message="All surface fractions are zero or missing",
                fix=_SET_FRACTIONS,
            ),
            # ``check_land_cover_fraction_sum`` completes this one with the
            # surface that can take the remainder.
            near=Finding(
                code="land_cover.fraction_drift",
                message=(
                    "Surface fractions sum to {total:.6f} (difference "
                    "{difference:.2e} within auto-normalisation tolerance "
                    "{near_within:.1e}: {listing})"
                ),
            ),
            off=Finding(
                code="land_cover.fraction_sum",
                message=(
                    "Surface fractions sum to {total:.4f}, should equal 1.0 "
                    "(auto-normalisation range: 1.0 +/- {near_within:.1e}, current: "
                    "{listing})"
                ),
                fix=(
                    "Adjust {surface}.sfr or other surface fractions so they sum to "
                    "1.0 (within {near_within:.1e})"
                ),
            ),
        ),
    ),
)

TRAFFIC_RATE_BASIS = Definition(
    rule_id="traffic_rate_basis",
    category="EMISSIONS",
    when_description=(
        "emissions is a detailed method (4-6, 14-16, 24-26, 34-36 or 44-46)"
    ),
    options=("model.physics.emissions",),
    fields={"type_traffic_rate": "anthropogenic_emissions.co2.type_traffic_rate"},
    clauses=(
        OneOf(
            field="type_traffic_rate",
            allowed={1: "per area", 2: "per capita"},
            finding=Finding(
                code="value.not_allowed",
                message=(
                    "{site}: anthropogenic_emissions.co2.type_traffic_rate "
                    "({got}) must be 1 (traffic rate per area) or 2 (traffic rate "
                    "per capita) when a detailed emissions method reads it"
                ),
            ),
        ),
    ),
    remark=(
        "The run stops on any other number, infinity and NaN included, quoted or "
        "not. A missing or null value is left to ``active_scheme_nulls``, and other "
        "text to its field check."
    ),
)

_SHADING_NEEDS = {
    field: Among("internal_shading", modes)
    for field, modes in STEBBS_SHADING_REQUIRED_MODES.items()
}


def _shading_input(field: str, fix: str) -> Present:
    """Return the requirement that a shading mode's input is given."""
    mode = STEBBS_SHADING_REQUIRED_MODES[field][0]
    return Present(
        field=field,
        when=_SHADING_NEEDS[field],
        finding=Finding(message=stebbs_shading_requirements(mode)[field], fix=fix),
    )


INTERNAL_SHADING = Definition(
    rule_id="internal_shading",
    category="MODEL_OPTIONS",
    when_description="STEBBS active",
    options=("model.physics.stebbs",),
    fields={
        name: f"stebbs.{name}"
        for name in (
            "internal_shading",
            "reduction_factor_shading",
            "temperature_threshold_shading",
            "radiation_threshold_shading",
        )
    },
    identity=(),
    clauses=(
        OneOf(
            field="internal_shading",
            allowed={0: "disabled", 1: "always active", 2: "controlled"},
            finding=Finding(
                code="value.not_allowed",
                message=(
                    "internal_shading must be 0 (disabled), 1 (always active), or 2 "
                    "(controlled), got '{value}'."
                ),
                fix="Set internal_shading to 0, 1, or 2",
            ),
        ),
        _shading_input("reduction_factor_shading", "Provide a value between 0 and 1"),
        _shading_input(
            "temperature_threshold_shading",
            "Provide temperature_threshold_shading in degC",
        ),
        _shading_input(
            "radiation_threshold_shading",
            "Provide radiation_threshold_shading in W m-2",
        ),
        Within(
            field="reduction_factor_shading",
            at_least=0.0,
            at_most=1.0,
            when=_SHADING_NEEDS["reduction_factor_shading"],
            finding=Finding(
                message=(
                    "reduction_factor_shading must be a finite value between 0 and 1, "
                    "got '{value}'."
                ),
                fix="Set reduction_factor_shading between 0 and 1",
            ),
        ),
        Within(
            field="temperature_threshold_shading",
            above=-C2K,
            unit="degC",
            when=_SHADING_NEEDS["temperature_threshold_shading"],
            finding=Finding(
                message=(
                    "temperature_threshold_shading must be finite and greater than "
                    f"{-C2K} degC, got '{{value}}'."
                ),
                fix="Provide a physically valid threshold in degC",
            ),
        ),
        Within(
            field="radiation_threshold_shading",
            at_least=0.0,
            unit="W m-2",
            when=_SHADING_NEEDS["radiation_threshold_shading"],
            finding=Finding(
                message=(
                    "radiation_threshold_shading must be finite and at least 0.0 "
                    "W m-2, got '{value}'."
                ),
                fix="Provide a physically valid threshold in W m-2",
            ),
        ),
    ),
    remark="An unset mode is not reported by this rule.",
)
