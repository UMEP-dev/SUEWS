"""Shared kernels for site scalars, daylight saving, irrigation and conductance.

Each kernel takes plain values (numbers, strings, mappings) and returns the
finding text the ``SUEWSConfig`` model validator raises or records, so the
model adapter and the catalogue rule report the same finding with the same
words (gh#2622).
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping, Sequence
from dataclasses import dataclass
import math
from numbers import Integral, Real
from typing import Any

from pydantic import TypeAdapter, ValidationError

from ...core.type import SITE_AIR_TEMPERATURE_FIELDS
from ..read_conditions import absent_field_code

_GRIDIV_INT = TypeAdapter(int)


def effective_site_gridiv(site_raw: Any) -> int | None:
    """Resolve one site mapping's effective integer ``gridiv`` as ``Site`` does.

    An omitted ``gridiv`` key takes ``Site.gridiv``'s default (``1``). Explicit
    ``null``, mappings (such as ``{"value": 1}``), fractional floats, and
    uncoercible strings return ``None`` so field validation reports them
    without fabricating a duplicate collision.
    """
    if not isinstance(site_raw, Mapping):
        return None
    from ...core.site import Site  # ruff: ignore[import-outside-top-level]

    if "gridiv" not in site_raw:
        return int(Site.model_fields["gridiv"].default)
    raw = site_raw["gridiv"]
    if raw is None or isinstance(raw, Mapping):
        return None
    try:
        return _GRIDIV_INT.validate_python(raw)
    except ValidationError:
        return None


def _indexed_site_mappings(raw_data: Any) -> list[tuple[int, Mapping[str, Any]]]:
    """Return ``(original_index, site_mapping)`` pairs from *raw_data*'s ``sites``."""
    if not isinstance(raw_data, Mapping):
        return []
    sites = raw_data.get("sites")
    if isinstance(sites, Mapping):
        return [
            (idx, site)
            for idx, site in enumerate(sites.values())
            if isinstance(site, Mapping)
        ]
    if isinstance(sites, Sequence) and not isinstance(sites, (str, bytes)):
        return [
            (idx, site)
            for idx, site in enumerate(sites)
            if isinstance(site, Mapping)
        ]
    return []


def extract_site_gridids(raw_data: Any) -> list[int]:
    """Return resolved integer ``gridiv`` values for every valid site in *raw_data*."""
    gridids: list[int] = []
    for _idx, site in _indexed_site_mappings(raw_data):
        gridiv = effective_site_gridiv(site)
        if gridiv is not None:
            gridids.append(gridiv)
    return gridids


def find_duplicate_site_gridids(
    raw_data: Any,
) -> tuple[bool, list[tuple[int, tuple[int, ...]]]]:
    """Return ``(applies, duplicates)`` for site ``gridiv`` uniqueness.

    ``applies`` is True when two or more site mappings are present.
    ``duplicates`` lists ``(gridiv, site_indices)`` for every effective
    ``gridiv`` shared by two or more sites, preserving first-seen order and
    original ``sites`` list indices.
    """
    indexed_sites = _indexed_site_mappings(raw_data)
    if len(indexed_sites) < 2:
        return False, []
    indices_by_gridiv: dict[int, list[int]] = {}
    for idx, site in indexed_sites:
        gridiv = effective_site_gridiv(site)
        if gridiv is None:
            continue
        indices_by_gridiv.setdefault(gridiv, []).append(idx)
    duplicates = [
        (gridiv, tuple(indices))
        for gridiv, indices in indices_by_gridiv.items()
        if len(indices) >= 2
    ]
    return True, duplicates


# ---------------------------------------------------------------------------
# Site required fields (``SUEWSConfig.validate_site_required_fields``)
# ---------------------------------------------------------------------------

#: State of a site field: present, absent or null, or a ``RefValue`` with a
#: null value.
FIELD_PRESENT = "present"
FIELD_MISSING = "missing"
FIELD_NO_VALUE = "no_value"

#: Site fields every site needs, whichever schemes run.
SITE_BASE_REQUIRED_FIELDS: tuple[str, ...] = (
    "lat",
    "lng",
    "alt",
    "timezone",
    "surfacearea",
    "z",
    "lumps",
    "conductance",
    "irrigation",
    "anthropogenic_emissions",
    "land_cover",
)


def site_required_field_names(
    *,
    roughness_in_active: bool,
    spartacus_active: bool,
    vertical_layers_active: bool,
    snow_active: bool,
    non_water_active: bool,
    runoff_to_water_active: bool,
) -> list[str]:
    """Return the site fields that must hold a value for one site.

    Parameters
    ----------
    roughness_in_active : bool
        ``z0m_in`` and ``zdm_in`` are read (fixed momentum roughness, or a
        roughness sublayer method other than HF08).
    spartacus_active : bool
        ``net_radiation`` selects SPARTACUS.
    vertical_layers_active : bool
        EHC storage heat or SPARTACUS reads ``vertical_layers``.
    snow_active : bool
        ``snow_use`` is not 0.
    non_water_active : bool
        A non-water surface has a positive fraction.
    runoff_to_water_active : bool
        Non-water surfaces run off to an open-water surface.

    Returns
    -------
    list of str
        Field names in the order the model checks them.
    """
    names = list(SITE_BASE_REQUIRED_FIELDS)
    if roughness_in_active:
        names.extend(["z0m_in", "zdm_in"])
    if spartacus_active:
        names.append("spartacus")
    if vertical_layers_active:
        names.append("vertical_layers")
    if snow_active:
        names.append("snow")
    if non_water_active:
        names.append("pipecapacity")
    if runoff_to_water_active:
        names.append("runofftowater")
    return names


def check_site_required_fields(
    states: Mapping[str, str], required: Sequence[str], site_name: str
) -> list[str]:
    """Return one finding per required field that is missing or has no value.

    Parameters
    ----------
    states : Mapping
        ``FIELD_PRESENT``, ``FIELD_MISSING`` or ``FIELD_NO_VALUE`` for each
        field; a field absent from the mapping counts as present.
    required : Sequence of str
        Field names to check, from :func:`site_required_field_names`.
    site_name : str
        Site name used to prefix each finding.

    Returns
    -------
    list of str
        Findings in the order of *required*.
    """
    findings: list[str] = []
    for name in required:
        state = states.get(name, FIELD_PRESENT)
        if state == FIELD_MISSING:
            findings.append(f"{site_name}: Required field '{name}' is missing")
        elif state == FIELD_NO_VALUE:
            findings.append(f"{site_name}: Required field '{name}' has no value")
    return findings


def site_missing_properties_message(site_index: int, site_name: str) -> str:
    """Return the finding for a site whose ``properties`` block is null."""
    return f"Site {site_index} ({site_name}) is missing properties"


def check_roughness_length_order(z0m: Any, zdm: Any, site_name: str) -> str | None:
    """Return the finding when ``z0m_in`` is not less than ``zdm_in``.

    Only finite real numbers are compared; anything else is left to the
    field's own check.
    """
    if (
        _is_finite_real_number(z0m)
        and _is_finite_real_number(zdm)
        and float(z0m) >= float(zdm)
    ):
        return f"{site_name}: z0m_in ({z0m}) must be less than zdm_in ({zdm})"
    return None


def forcing_height_margin(z0m: float) -> float:
    """Return the height above ``zdm`` that ``z`` must exceed for the kernel to run.

    ``SUEWS_cal_RoughnessParameters`` stops when ``z - zdm`` is negative, and
    ``cal_Stab`` when ``log((z - zdm) / z0m) < 0.001``.
    """
    return max(z0m * math.exp(0.001), 0.0)


#: Roughness length [m] below which the kernel cannot divide a height by it.
SMALLEST_ROUGHNESS_LENGTH = 1e-300


def check_forcing_height_gap(z: Any, zdm: Any, z0m: Any, site_name: str) -> str | None:
    """Return the finding when ``z - zdm_in`` is not above ``z0m_in``.

    Only finite real numbers are compared.
    """
    if not all(_is_finite_real_number(value) for value in (z, zdm, z0m)):
        return None
    gap, needed = float(z) - float(zdm), forcing_height_margin(float(z0m))
    if gap > needed:
        return None
    return (
        f"{site_name}: forcing height z ({z}) must lie above the displacement "
        f"height zdm_in ({zdm}) by more than the roughness length z0m_in ({z0m}); "
        f"z - zdm_in is {gap:g} and must exceed {needed:g}"
    )


_EPS_FRACTION = 1e-12  # eps_fp in suews_ctrl_const.f95

#: Roughness length [m] of the surfaces without buildings or trees
#: (``SUEWS_cal_RoughnessParameters``).
_SMOOTH_ROUGHNESS_LENGTH: Mapping[str, float] = {
    "paved": 0.003,
    "grass": 0.02,
    "bsoil": 0.002,
    "water": 0.0005,
}
#: Frontal to plan area of a tree crown: ``fai_coef_tree_crown`` in the kernel.
CROWN_FRONTAL_RATIO = 2.0 * 0.65 / (math.pi * 0.25)
#: A given frontal area index of trees may be this many times the one above. That
#: one has crowns 1.3 times as tall as wide, so the limit lies at 3.9 times.
TREE_FRONTAL_AREA_FACTOR = 3.0


def computed_roughness_heights(
    method: int,
    fractions: Mapping[str, float],
    heights: Mapping[str, float],
    frontal_area_index: Mapping[str, float],
    solidity: Mapping[str, float],
) -> tuple[float, float]:
    """Return the displacement height and roughness length the kernel computes.

    Mirrors ``SUEWS_cal_RoughnessParameters`` for ``roughness_length_momentum``
    2, 3 and 4.

    Parameters
    ----------
    method : int
        ``roughness_length_momentum`` code: 2, 3 or 4.
    fractions : mapping
        Land cover fraction of each of the seven surfaces.
    heights, frontal_area_index, solidity : mapping
        Height [m], frontal area index and one minus porosity of ``bldgs``,
        ``evetr`` and ``dectr``.

    Returns
    -------
    tuple of float
        Displacement height and roughness length [m].
    """
    plan = {name: fractions[name] * solidity[name] for name in solidity}
    pai = min(max(sum(plan.values()), 0.0), 1.0)
    smooth = sum(
        length * fractions[name] for name, length in _SMOOTH_ROUGHNESS_LENGTH.items()
    )
    if pai <= 0.0:
        return 0.0, smooth
    if 1.0 - pai <= _EPS_FRACTION:
        # No ground is left between the elements, even where the fractions, which
        # may add up to slightly more than 1, still name some.
        smooth = 0.0
    zh = sum(heights[name] * area for name, area in plan.items()) / pai

    if method == 2:
        density = min(1.0, pai / 0.35)
        zdm = 0.7 * zh * density
        added = 0.1 * density
    elif method == 3:
        relative = 1.0 + 4.43 ** (-pai) * (pai - 1.0)
        fai = max(
            sum(
                frontal_area_index[name] * solidity[name]
                for name in solidity
                if fractions[name] > 0.0
            ),
            1e-5,
        )
        drag = 0.5 * 1.2 / 0.4**2 * (1.0 - relative) * fai
        zdm = relative * zh
        added = (1.0 - relative) * math.exp(-(drag**-0.5)) if drag > 0.0 else 0.0
    else:

        def sigmoid(value: float) -> float:
            return 1.0 / (1.0 + math.exp(-value))

        zdm = zh * (
            0.794 * (sigmoid(-0.945 + 3.24 * pai) - sigmoid(-0.945))
            + 0.503 * (sigmoid(-5.09 + 31.6 * pai) - sigmoid(-5.09))
        )
        drawn = min(pai, 0.73)
        added = (
            drawn
            * (1.0 - drawn) ** 2
            * (0.302 + 0.589 * math.exp(-(((drawn - 0.347) / 0.209) ** 2)))
        )
    # Each method gives the heights of the whole site: no weighting by ``pai``.
    return zdm, zh * added + smooth


# ---------------------------------------------------------------------------
# Scheme-gated site scalars (``validate_scheme_gated_parameters`` part 5)
# ---------------------------------------------------------------------------

#: ``(field, rule)`` for each scheme-gated site scalar, in checking order.
#: ``finite``: finite; ``gt0``: finite and positive; ``ge0``: finite and non-negative; ``unit``:
#: finite and in [0, 1]; ``int_ge0``: a non-negative integer.
SITE_SCHEME_SCALAR_RULES: tuple[tuple[str, str], ...] = (
    ("z0m_in", "gt0"),
    ("zdm_in", "gt0"),
    ("lambda_c", "ge0"),
    ("pipecapacity", "gt0"),
    ("runofftowater", "unit"),
    ("n_buildings", "int_ge0"),
    ("h_std", "ge0"),
    ("temperature_air_annual_mean", "finite"),
    ("temperature_air_month_mean_diffmax", "gt0"),
)


def site_scheme_scalar_activity(
    *,
    roughness_in_active: bool,
    lambda_c_active: bool,
    air_temperatures_read: frozenset[str],
    non_water_active: bool,
    runoff_to_water_active: bool,
    rsl_may_run: bool,
) -> dict[str, bool]:
    """Return whether each scheme-gated site scalar is read, keyed by field."""
    return {
        **{name: name in air_temperatures_read for name in SITE_AIR_TEMPERATURE_FIELDS},
        "z0m_in": roughness_in_active,
        "zdm_in": roughness_in_active,
        "lambda_c": lambda_c_active,
        "pipecapacity": non_water_active,
        "runofftowater": runoff_to_water_active,
        "n_buildings": rsl_may_run,
        "h_std": rsl_may_run,
    }


def exact_int(val: Any) -> int | None:
    """Return an integral real value without coercing strings or booleans."""
    if isinstance(val, bool) or type(val).__name__ == "bool_":
        return None
    if isinstance(val, Integral):
        return int(val)
    if isinstance(val, Real):
        fval = float(val)
        if math.isfinite(fval) and fval.is_integer():
            return int(fval)
    return None


_SCALAR_RANGES: Mapping[str, tuple[Any, str]] = {
    "finite": (lambda _: True, ""),
    "gt0": (lambda v: v > 0.0, "must be greater than 0"),
    "ge0": (lambda v: v >= 0.0, "must be greater than or equal to 0"),
    "unit": (lambda v: 0.0 <= v <= 1.0, "must be in range [0, 1]"),
}


def _scalar_finding(name: str, val: Any, rule: str, site_name: str) -> str | None:
    label = f"{site_name}: properties.{name} ({val!r})"
    if rule == "int_ge0":
        iv = exact_int(val)
        ok = iv is not None and iv >= 0
        return None if ok else f"{label} must be a non-negative integer"
    if not _is_finite_real_number(val):
        return f"{label} must be a finite number"
    in_range, requirement = _SCALAR_RANGES[rule]
    return None if in_range(float(val)) else f"{label} {requirement}"


def check_site_scheme_scalars(
    values: Mapping[str, Any], active: Mapping[str, bool], site_name: str
) -> list[str]:
    """Refuse scheme-gated site scalars that are unusable.

    A scalar its scheme reads must be a finite number within its range (a
    non-negative integer for ``n_buildings``); a scalar no scheme reads must
    still not be NaN or infinite.

    Parameters
    ----------
    values : Mapping
        Unwrapped value of each scalar keyed by field name; a field absent
        from the mapping is not checked.
    active : Mapping
        Whether each field is read, from :func:`site_scheme_scalar_activity`.
    site_name : str
        Site name used to prefix each finding.

    Returns
    -------
    list of str
        Findings in the order of :data:`SITE_SCHEME_SCALAR_RULES`.
    """
    findings: list[str] = []
    for name, rule in SITE_SCHEME_SCALAR_RULES:
        if name not in values:
            continue
        val = values[name]
        if not active.get(name, False):
            if _is_non_finite_value(val):
                findings.append(
                    f"{site_name}: properties.{name} ({val!r}) must be finite"
                )
            continue
        finding = _scalar_finding(name, val, rule, site_name)
        if finding is not None:
            findings.append(finding)
    return findings


def _wrapped_value(value: Any) -> Any:
    """Return the value a ``{value, ref}`` wrapper carries, else *value*."""
    from ..pipeline.document import wrapped_value  # noqa: PLC0415

    return wrapped_value(value)


def scalar_value_code(value: Any, path: str, *, integer: bool = False) -> str:
    """Name the problem with a single scalar value a check refused (gh#2870).

    The shared classifier for every check that refuses one scalar, on the
    catalogue, model-validator and engine-contract routes alike, so the same
    value gives the same code whichever route reports it. *path* names the
    field (public, dotted or relative to its site); a null value is named by
    its read condition (:func:`~..read_conditions.absent_field_code`), a
    non-finite one is ``value.not_finite``, one that is not a real number
    (or, with *integer*, not a whole one) is ``value.wrong_type``, and a
    finite number the check refused is ``value.out_of_range``. A
    ``{value, ref}`` wrapper is named by the value it carries; a problem with
    its ``ref`` is reported at the ``ref`` itself.
    """
    value = _wrapped_value(value)
    if value is None:
        return absent_field_code(path)
    if _is_non_finite_value(value):
        return "value.not_finite"
    if not _is_finite_real_number(value):
        return "value.wrong_type"
    if integer and exact_int(value) is None:
        return "value.wrong_type"
    return "value.out_of_range"


def switch_value_code(value: Any, path: str) -> str:
    """Name the problem with a value an option selector refused (gh#2870).

    Shared by the scheme resolution of the document check and the model
    check, so one written value gets one code on every route, whichever
    branch of the selector's type refused it. A number or a name that selects
    nothing is ``scheme.unknown_name`` under ``model.physics`` and
    ``value.not_allowed`` elsewhere; a value that cannot name an option at
    all (a list, a boolean, a fractional number) is ``value.wrong_type``. A
    null or non-finite value is named as :func:`scalar_value_code` names it.
    """
    value = _wrapped_value(value)
    if value is None:
        return absent_field_code(path)
    if _is_non_finite_value(value):
        return "value.not_finite"
    if isinstance(value, (list, tuple)) or type(value).__name__ in {"bool", "bool_"}:
        return "value.wrong_type"
    if isinstance(value, Real) and exact_int(value) is None:
        return "value.wrong_type"
    if str(path).startswith("model.physics"):
        return "scheme.unknown_name"
    return "value.not_allowed"


def boolean_value_code(value: Any, path: str) -> str:
    """Name the problem with a value a boolean switch refused (gh#2870).

    A null is named by its read condition and a non-finite number is
    ``value.not_finite``, as the model check names them; anything else a
    boolean switch refuses is ``value.wrong_type``.
    """
    if value is None:
        return absent_field_code(path)
    if _is_non_finite_value(value):
        return "value.not_finite"
    return "value.wrong_type"


def site_scheme_scalar_code(name: str, value: Any) -> str:
    """Name the problem :func:`check_site_scheme_scalars` found with *name*."""
    rules = dict(SITE_SCHEME_SCALAR_RULES)
    return scalar_value_code(value, name, integer=rules.get(name) == "int_ge0")


# ---------------------------------------------------------------------------
# Daylight saving comparison (``SUEWSConfig.validate_dls_parameters`` step 3)
# ---------------------------------------------------------------------------


def check_dls_schedule_mismatch(
    startdls: Any,
    enddls: Any,
    *,
    calculated_start: Any,
    calculated_end: Any,
    lat: float,
    lng: float,
    site_name: str,
) -> list[tuple[str, str]]:
    """Compare a configured DST pair with the schedule computed for the site.

    Parameters
    ----------
    startdls, enddls : number
        Configured days of year of the DST start and end.
    calculated_start, calculated_end : int or None
        Days of year computed from the site location and the model year;
        nothing is compared unless both are set.
    lat, lng : float
        Site coordinates, quoted in the findings.
    site_name : str
        Site name quoted in the findings.

    Returns
    -------
    list of (str, str)
        ``(field, message)`` for each configured day that differs.
    """
    if not (calculated_start and calculated_end):
        return []
    findings: list[tuple[str, str]] = []
    for name, user, calc in (
        ("startdls", startdls, calculated_start),
        ("enddls", enddls, calculated_end),
    ):
        if calc != user:
            findings.append((
                name,
                f"{name} for site {site_name}: DLS values differ from calculated "
                f"values based on your location (lat={lat:.2f}, lng={lng:.2f}). "
                f"Check your value ({int(user)}) against the calculated one "
                f"({int(calc)}). You might need to change your {name}.",
            ))
    return findings


# ---------------------------------------------------------------------------
# Irrigation
# ---------------------------------------------------------------------------


def find_invalid_daywat_flags(flags: Iterable[tuple[str, Any]]) -> list[str]:
    """Return ``"<day>=<value>"`` for each set weekday flag other than 0 or 1.

    *flags* yields ``(day, value)`` pairs with each value already coerced
    as the model holds it; a null flag is not checked.
    """
    from .hard_invariants import daywat_flag_is_valid  # ruff: ignore[import-outside-top-level]

    return [
        f"{day}={value!r}"
        for day, value in flags
        if value is not None and not daywat_flag_is_valid(value)
    ]


def daywat_flags_read(water_use_code: int | None) -> bool:
    """Return True when modelled water use reads the ``daywat`` flags.

    An unresolved method counts as reading them.
    """
    from ..required_fields import WATER_USE_MODELLED  # ruff: ignore[import-outside-top-level]

    return water_use_code in {None, WATER_USE_MODELLED}


@dataclass(frozen=True)
class IrrigationInputIssue:
    """An irrigation-related value the engine reads that is missing or null."""

    field: str
    path: str
    user: str

    def error_text(self, site_index: int, site_name: str) -> str:
        """Return the finding exactly as the model raises it."""
        return (
            f"sites[{site_index}] ({site_name}): {self.field} (None) must be a "
            f"finite number when {self.user}"
        )

    @property
    def message(self) -> str:
        """Short message the model records for this issue."""
        return f"{self.field} is missing or null but {self.user}"


def check_irrigation_engine_inputs(
    *,
    irrigation_active: bool,
    water_use_code: int | None,
    irrigation_values: Mapping[str, Any] | None,
    null_irrigation_fraction_surfaces: Sequence[str],
) -> list[IrrigationInputIssue]:
    """Return irrigation inputs the engine reads that are missing or null.

    Parameters
    ----------
    irrigation_active : bool
        Modelled irrigation runs (``water_use`` modelled and at least one
        ``daywat`` flag equal to 1).
    water_use_code : int or None
        Resolved ``model.physics.water_use``.
    irrigation_values : Mapping or None
        Unwrapped ``h_maintain`` and ``internalwateruse_h`` (with the model
        defaults for omitted fields); ``None`` when the block itself is null.
    null_irrigation_fraction_surfaces : Sequence of str
        Land-cover surfaces whose ``irrigation_fraction`` is explicitly null.

    Returns
    -------
    list of IrrigationInputIssue
        Issues in the order the model reports them.
    """
    from ..required_fields import (  # ruff: ignore[import-outside-top-level]
        IRRIGATION_MODELLED_REQUIRED_FIELDS,
        IRRIGATION_WATER_USE_REQUIRED_FIELDS,
        WATER_USE_MODELLED,
        WATER_USE_OBSERVED,
    )

    required: list[tuple[str, str]] = []
    if irrigation_active:
        required.extend(
            (name, "modelled irrigation is active")
            for name in IRRIGATION_MODELLED_REQUIRED_FIELDS
        )
    if irrigation_active or water_use_code == WATER_USE_OBSERVED:
        required.extend(
            (name, "water use is modelled with irrigation or observed")
            for name in IRRIGATION_WATER_USE_REQUIRED_FIELDS
        )
    # The required-field check owns a null block. Fractions are independent.
    issues = [
        IrrigationInputIssue(f"irrigation.{name}", "irrigation", user)
        for name, user in required
        if irrigation_values is not None and irrigation_values.get(name) is None
    ]
    if water_use_code == WATER_USE_MODELLED:
        issues.extend(
            IrrigationInputIssue(
                f"land_cover.{surface}.irrigation_fraction",
                f"land_cover/{surface}",
                "water use is modelled (omit the field to use its default)",
            )
            for surface in null_irrigation_fraction_surfaces
        )
    return issues


def check_irrigation_faut(faut: Any, *, active: bool, site_name: str) -> str | None:
    """Refuse an ``irrigation.faut`` modelled irrigation cannot use.

    Under active modelled irrigation ``faut`` must be a finite number in
    [0, 1]; otherwise it must still not be NaN or infinite.
    """
    if active:
        if not _is_finite_real_number(faut) or not 0.0 <= float(faut) <= 1.0:
            return (
                f"{site_name}: irrigation.faut ({faut!r}) must be finite and in "
                "range [0, 1]"
            )
        return None
    if _is_non_finite_value(faut):
        return f"{site_name}: irrigation.faut ({faut!r}) must be finite"
    return None


# ---------------------------------------------------------------------------
# Conductance (``SUEWSConfig._check_conductance``)
# ---------------------------------------------------------------------------

#: Conductance parameters evapotranspiration reads, with their descriptions.
CONDUCTANCE_CRITICAL_PARAMS: Mapping[str, str] = {
    "g_max": "Surface conductance scaling coefficient",
    "g_k": "Conductance parameter for solar radiation",
    "g_sm": "Conductance parameter for soil moisture",
    "s1": "Lower soil moisture threshold",
    "s2": "Soil moisture dependence parameter",
}


def find_missing_conductance_params(values: Mapping[str, Any]) -> list[str]:
    """Return ``"<name> (<description>)"`` for each null conductance parameter.

    *values* maps each parameter to its unwrapped value; a parameter absent
    from the mapping counts as null.
    """
    return [
        f"{name} ({description})"
        for name, description in CONDUCTANCE_CRITICAL_PARAMS.items()
        if values.get(name) is None
    ]


def conductance_missing_message(missing: Sequence[str]) -> str:
    """Return the advisory text for missing conductance parameters."""
    return (
        "Missing surface conductance parameters needed for evapotranspiration "
        f"calculations: {', '.join(missing)}"
    )


# ---------------------------------------------------------------------------
# Shared numeric predicates
# ---------------------------------------------------------------------------


def _is_finite_real_number(value: Any) -> bool:
    from ...core.type import is_finite_real_number  # ruff: ignore[import-outside-top-level]

    return is_finite_real_number(value)


def _is_non_finite_value(value: Any) -> bool:
    from ...core.type import is_non_finite_value  # ruff: ignore[import-outside-top-level]

    return is_non_finite_value(value)
