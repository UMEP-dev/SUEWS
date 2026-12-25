"""Shared kernels for engine-contract null checks (gh#2670).

``SUEWSConfig.validate_for_engine()`` refuses an explicit null on a defaulted
parameter, or on a day of a profile, that an active scheme reads. The loader
runs the same checks once the model has been built, so when another error
stops the model from building they were not reported at all. These kernels
take plain values, so the loaded model (``core/config.py``) and the
pre-load document (the ``active_scheme_nulls`` catalogue rule) report the same
findings in the same words.

Each issue is a mapping with ``error_text`` (the reported message), ``path``,
``param``, ``message`` and ``fix``, the shape of the other engine-contract
issues.
"""

from __future__ import annotations

from collections.abc import Iterable, Mapping
from dataclasses import dataclass, field
import math
from typing import Any

from ...core.type import (
    is_anthropogenic_emissions_active,
    is_finite_real_number,
    resolve_storage_heat_code,
)
from ..read_conditions import absent_field_code
from ..required_fields import (
    BIOGENIC_CO2_ENH_FAMILIES,
    BIOGENIC_CO2_ENH_FIELDS,
    BIOGENIC_CO2_ENH_SURFACE,
    BIOGENIC_CO2_NON_NULL_FAMILIES,
    BIOGENIC_CO2_SURFACES,
    DAY_PROFILE_CO2_DIGITS,
    DAY_PROFILE_CO2_MIN_METHOD,
    DAY_PROFILE_DAYS,
    DAY_PROFILE_HEAT_ALWAYS,
    DAY_PROFILE_HEAT_DIGITS,
    DAY_PROFILE_HEAT_EMISSIONS_ON,
    LAND_COVER_SURFACES,
    OHM_WET_DRY_SURFACES,
    ohm_coef_read,
)
from .emissions import biogenic_family
from .hard_invariants import _IRRIGATION_WEEKDAYS


def storage_method(physics):
    """Leave malformed selector diagnostics to the switch inspector."""
    try:
        return resolve_storage_heat_code(physics)
    except (TypeError, ValueError):
        return None


# Defaulted parameters an active scheme reads; an explicit null on one of
# them is refused (``defaulted_null_issues``).
BIOGENIC_NULL_FIELDS: tuple[str, ...] = (
    *BIOGENIC_CO2_NON_NULL_FAMILIES,
    *BIOGENIC_CO2_ENH_FIELDS,
)
STORAGE_NULL_FIELDS: tuple[str, ...] = (
    "ohm_threshold_summer_winter",
    "ohm_threshold_wet_dry",
)

DEFAULTED_NULL_FIELDS = BIOGENIC_NULL_FIELDS + STORAGE_NULL_FIELDS

# ``DayProfile`` fields under ``anthropogenic_emissions`` a scheme may read,
# as ``(section, name)``.
DAY_PROFILE_FIELDS: tuple[tuple[str, str], ...] = (
    *(("heat", name) for name in DAY_PROFILE_HEAT_ALWAYS),
    *(("heat", name) for name in DAY_PROFILE_HEAT_EMISSIONS_ON),
    *(("heat", name) for name in DAY_PROFILE_HEAT_DIGITS),
    *(("co2", name) for name in DAY_PROFILE_CO2_MIN_METHOD),
    *(("co2", name) for name in DAY_PROFILE_CO2_DIGITS),
)


@dataclass(frozen=True)
class SurfaceNulls:
    """One land-cover surface: its fraction and the defaulted fields set to null.

    ``sfr`` is ``None`` when the surface is not active (absent, or a fraction
    that is not a positive finite number). ``bioco2_all_valid`` is True when
    every biogenic CO2 coefficient checked by Fortran's ``all_veg_present``
    gate on this surface is a finite number other than the ``-999`` sentinel.
    """

    sfr: float | None
    soil_store_capacity: Any = None
    null_fields: frozenset[str] = frozenset()
    bioco2_all_valid: bool = True


@dataclass(frozen=True)
class SiteDefaultedNulls:
    """The defaulted-null inputs of one site."""

    index: int
    name: str
    surfaces: Mapping[str, SurfaceNulls] = field(default_factory=dict)


@dataclass(frozen=True)
class SiteDayProfileNulls:
    """The profile-null inputs of one site.

    ``profile_null_days`` maps ``(section, name)`` of each ``DayProfile`` that
    is given (not omitted or null) to the days explicitly set to null.
    ``daywat`` and ``daywatper`` map each given weekday to its value; a day
    left out keeps its default, and ``None`` for the whole profile means it
    is omitted or null.
    """

    index: int
    name: str
    profile_null_days: Mapping[tuple[str, str], tuple[str, ...]] = field(
        default_factory=dict
    )
    daywat: Mapping[str, Any] | None = None
    daywatper: Mapping[str, Any] | None = None


def is_valid_bioco2_number(value: Any) -> bool:
    """Mirror Fortran ``is_valid_bioco2_val``: finite real and not ``-999``."""
    return is_finite_real_number(value) and not math.isclose(
        float(value), -999.0, rel_tol=0.0, abs_tol=0.0
    )


def active_fraction(value: Any) -> float | None:
    """Return *value* as an active surface fraction (``> 0``), else ``None``."""
    if not is_finite_real_number(value) or float(value) <= 0.0:
        return None
    return float(value)


def _biogenic_issues(
    site: SiteDefaultedNulls, method: Any, family: int | None
) -> list[dict[str, str]]:
    issues: list[dict[str, str]] = []
    i, site_name = site.index, site.name
    for surf_name in BIOGENIC_CO2_SURFACES:
        surface = site.surfaces.get(surf_name)
        if family is None or surface is None or surface.sfr is None:
            continue
        for field_name, families in BIOGENIC_CO2_NON_NULL_FAMILIES.items():
            if family not in families or field_name not in surface.null_fields:
                continue
            issues.append({
                "error_text": (
                    f"sites[{i}] ({site_name}), land_cover.{surf_name}: "
                    f"{field_name} needs a number when emissions method "
                    f"{method} is active; null is not accepted "
                    "(omit the field to use its default)"
                ),
                "code": absent_field_code(
                    f"sites[{i}]/properties/land_cover/{surf_name}/{field_name}"
                ),
                "path": f"sites[{i}]/properties/land_cover/{surf_name}",
                "param": field_name,
                "message": (
                    f"{field_name} is null on active {surf_name} "
                    f"surface under emissions method {method}"
                ),
                "fix": (
                    f"Supply a finite value or omit {field_name} to use its default"
                ),
            })
    veg_total = sum(
        (site.surfaces[name].sfr or 0.0)
        for name in BIOGENIC_CO2_SURFACES
        if name in site.surfaces
    )
    if family in BIOGENIC_CO2_ENH_FAMILIES and veg_total > 0.0:
        # Fortran ``CO2_biogen`` (methods 31-36) reads ``evetr`` whenever
        # ``all_veg_present`` holds (all three vegetated surfaces have sfr > 0
        # or all legacy bio-CO2 coefficients are valid finite non-sentinels),
        # and the Rust bridge always requires the evergreen pair whenever any
        # vegetation is present. When ``all_veg_present`` is False, Fortran
        # falls back to ``iv_first`` (the first present vegetated surface in
        # evetr, dectr, grass order).
        enh_surfaces: list[str] = [BIOGENIC_CO2_ENH_SURFACE]
        all_veg_present = all(
            (surf := site.surfaces.get(name)) is not None and surf.sfr is not None
            for name in BIOGENIC_CO2_SURFACES
        ) or all(
            (surf := site.surfaces.get(name)) is not None and surf.bioco2_all_valid
            for name in BIOGENIC_CO2_SURFACES
        )
        if not all_veg_present:
            first_present = next(
                (
                    name
                    for name in BIOGENIC_CO2_SURFACES
                    if (surf := site.surfaces.get(name)) is not None
                    and surf.sfr is not None
                ),
                None,
            )
            if first_present is not None and first_present not in enh_surfaces:
                enh_surfaces.append(first_present)
        for surf_name in enh_surfaces:
            surface = site.surfaces.get(surf_name)
            if surface is None:
                continue
            for field_name in BIOGENIC_CO2_ENH_FIELDS:
                if field_name not in surface.null_fields:
                    continue
                issues.append({
                    "error_text": (
                        f"sites[{i}] ({site_name}): land_cover."
                        f"{surf_name}.{field_name} needs a "
                        f"number when emissions method {method} is active "
                        "and vegetation is present; null is not accepted "
                        "(omit the field to use its default)"
                    ),
                    "code": absent_field_code(
                        f"sites[{i}]/properties/land_cover/{surf_name}/{field_name}"
                    ),
                    "path": f"sites[{i}]/properties/land_cover/{surf_name}",
                    "param": field_name,
                    "message": (
                        f"{field_name} is null on {surf_name} under emissions "
                        f"method {method}, which reads enhancement "
                        "coefficients when vegetation is present"
                    ),
                    "fix": (
                        f"Supply a finite value or omit {field_name} to use its default"
                    ),
                })
    return issues


def storage_fields(method, surface):
    """Yield only the null checks the active method can reach on this surface."""
    if ohm_coef_read(method, surface):
        yield "ohm_threshold_summer_winter"
        if surface in OHM_WET_DRY_SURFACES:
            yield "ohm_threshold_wet_dry"


def _storage_heat_issues(
    site: SiteDefaultedNulls, sh_code: int | None
) -> list[dict[str, str]]:
    issues: list[dict[str, str]] = []
    i, site_name = site.index, site.name
    for surf_name in LAND_COVER_SURFACES:
        surface = site.surfaces.get(surf_name)
        if surface is None or surface.sfr is None:
            continue
        for field_name in storage_fields(sh_code, surf_name):
            if field_name == "ohm_threshold_wet_dry":
                capacity = surface.soil_store_capacity
                if not is_finite_real_number(capacity) or float(capacity) <= 0:
                    continue
            if field_name not in surface.null_fields:
                continue
            issues.append({
                "error_text": (
                    f"sites[{i}] ({site_name}): "
                    f"land_cover.{surf_name}.{field_name} needs a number "
                    f"when storage heat method {sh_code} (OHM) is "
                    "active; null is not accepted (omit the field to "
                    "use its default)"
                ),
                "code": absent_field_code(
                    f"sites[{i}]/properties/land_cover/{surf_name}/{field_name}"
                ),
                "path": f"sites[{i}]/properties/land_cover/{surf_name}",
                "param": field_name,
                "message": (
                    f"{field_name} is null on {surf_name} "
                    f"surface under storage heat method {sh_code}"
                ),
                "fix": (
                    f"Supply a finite value or omit {field_name} to use its default"
                ),
            })
    return issues


def defaulted_null_issues(
    sites: Iterable[SiteDefaultedNulls],
    *,
    method: Any,
    sh_code: int | None,
) -> list[dict[str, str]]:
    """Return issues for explicit nulls on defaulted parameters an active scheme reads.

    These parameters carry documented defaults, so omitting them is fine;
    they remain ``Optional`` only so inactive blocks may be nulled (gh#2363).
    Where the owning scheme reads them, an explicit null would drop the key
    from the engine YAML instead of keeping the default, leaving the engine
    bridge to refuse the run or fall back silently (gh#2087, gh#2309):

    - ``min_res_bioco2`` under every biogenic CO2 family, on active
      vegetated surfaces;
    - ``alpha_enh_bioco2`` / ``beta_enh_bioco2`` on ``evetr`` under the
      general model (31-36) whenever any vegetation is present, and on the
      first present vegetated fallback surface (``dectr`` or ``grass``) when
      an absent vegetated surface carries a missing or ``-999`` sentinel
      biogenic coefficient;
    - ``ohm_threshold_summer_winter`` on every active surface (except
      ``bldgs`` under method 7), and ``ohm_threshold_wet_dry`` on active
      vegetated and bare-soil surfaces with a positive soil store capacity,
      under the storage-heat methods that read the land-cover OHM
      coefficients (1, 6, 7, 8).

    *method* is the emissions method code and *sh_code* the storage-heat
    method code (``None`` when unresolved, which counts as reading).
    """
    family = biogenic_family(method)
    issues: list[dict[str, str]] = []
    for site in sites:
        issues.extend(_biogenic_issues(site, method, family))
        issues.extend(_storage_heat_issues(site, sh_code))
    return issues


def _profile_read_fields(method: int | None) -> list[tuple[str, str, str]]:
    digit = None if method is None else method % 10

    def _reads(min_method: int = 1, digits: tuple[int, ...] = ()) -> bool:
        if method is None:
            return True
        return method >= min_method and (not digits or digit in digits)

    return [
        *(("heat", name, "every emissions method") for name in DAY_PROFILE_HEAT_ALWAYS),
        # Method 7 takes QF from STEBBS and never enters
        # ``AnthropogenicEmissions`` (``apply_anthro_emis_overrides``).
        *(
            ("heat", name, f"emissions method {method}")
            for name in DAY_PROFILE_HEAT_EMISSIONS_ON
            if is_anthropogenic_emissions_active(method)
        ),
        *(
            ("heat", name, f"emissions method {method}")
            for name, digits in DAY_PROFILE_HEAT_DIGITS.items()
            if _reads(digits=digits)
        ),
        *(
            ("co2", name, f"emissions method {method}")
            for name, min_method in DAY_PROFILE_CO2_MIN_METHOD.items()
            if _reads(min_method=min_method)
        ),
        *(
            ("co2", name, f"emissions method {method}")
            for name, digits in DAY_PROFILE_CO2_DIGITS.items()
            if _reads(digits=digits)
        ),
    ]


def _day_null_issue(
    i: int, site_name: str, label: str, path: str, user: str
) -> dict[str, str]:
    return {
        "error_text": (
            f"sites[{i}] ({site_name}): {label} is null but {user} "
            "reads it; give a number or omit it to use its default"
        ),
        "code": absent_field_code(f"sites[{i}].properties.{label}"),
        "path": f"sites[{i}]/properties/{path}",
        "param": label.rsplit(".", 1)[-1],
        "message": f"{label} is null but {user} reads it",
        "fix": f"Supply a finite value for {label} or omit it",
    }


def _is_set_flag(flag: Any) -> bool:
    """Return True for a ``daywat`` flag of 1 (callers pass bare values)."""
    return flag == 1


def day_profile_null_issues(
    sites: Iterable[SiteDayProfileNulls],
    *,
    method: int | None,
    water_modelled: bool,
) -> list[dict[str, str]]:
    """Return issues for null day values in profiles an active scheme reads.

    ``DayProfile`` and ``WeeklyProfile`` values carry defaults, so omitting
    one is fine, but an explicit null was dropped from the engine YAML,
    leaving the engine bridge to refuse the run (gh#2309). Mirroring
    ``apply_anthro_emis_overrides`` and ``apply_irrigation_overrides`` in
    ``yaml_config.rs``, a null is reported where the scheme reads the value:

    - ``working_day``/``holiday`` of the anthropogenic heat and CO2
      ``DayProfile`` fields, under the methods listed in ``required_fields``
      (``DAY_PROFILE_*``);
    - ``irrigation.daywat.<day>`` when water use is modelled, and
      ``irrigation.daywatper.<day>`` when that day's ``daywat`` is 1.

    An unresolved emissions method (*method* ``None``) counts as reading the
    values.
    """
    read_fields = _profile_read_fields(method)
    issues: list[dict[str, str]] = []
    for site in sites:
        i, site_name = site.index, site.name
        for section, name, user in read_fields:
            for day in site.profile_null_days.get((section, name), ()):
                issues.append(
                    _day_null_issue(
                        i,
                        site_name,
                        f"anthropogenic_emissions.{section}.{name}.{day}",
                        f"anthropogenic_emissions/{section}/{name}",
                        user,
                    )
                )
        daywat = site.daywat
        if not water_modelled or daywat is None:
            continue
        daywatper = site.daywatper
        for day in _IRRIGATION_WEEKDAYS:
            if day in daywat and daywat[day] is None:
                issues.append(
                    _day_null_issue(
                        i,
                        site_name,
                        f"irrigation.daywat.{day}",
                        "irrigation/daywat",
                        "modelled water use",
                    )
                )
            elif (
                _is_set_flag(daywat.get(day))
                and daywatper is not None
                and day in daywatper
                and daywatper[day] is None
            ):
                issues.append(
                    _day_null_issue(
                        i,
                        site_name,
                        f"irrigation.daywatper.{day}",
                        "irrigation/daywatper",
                        f"modelled water use with daywat.{day} = 1",
                    )
                )
    return issues


__all__ = (
    "DAY_PROFILE_DAYS",
    "DAY_PROFILE_FIELDS",
    "DEFAULTED_NULL_FIELDS",
    "SiteDayProfileNulls",
    "SiteDefaultedNulls",
    "SurfaceNulls",
    "active_fraction",
    "day_profile_null_issues",
    "defaulted_null_issues",
)
