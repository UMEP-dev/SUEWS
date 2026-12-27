"""Tier-2 scientific advisory checks for Phase B validation.

Advisory rules emit ``WARNING`` or ``INFO`` guidance in Phase B and never
raise during ``SUEWSConfig`` loading. Keeping them in this dedicated module
separates non-blocking scientific heuristics from the Tier-1 hard invariants
in ``hard_invariants.py``.
"""

from __future__ import annotations

import calendar
from collections.abc import Sequence
from dataclasses import dataclass
import math
from typing import Any

from ...core.physics_written import model_physics_setting
from ...output.contract import PROVISIONAL_OUTPUT_GROUPS
from .spartacus_ehc_kernels import LayerSite, defaults_note
from .typed_view import SiteView


@dataclass(frozen=True)
class AdvisoryFinding:
    """One non-blocking Tier-2 advisory warning or informational note."""

    status: str  # "WARNING" or "INFO"
    category: str
    parameter: str
    message: str
    #: The problem the advisory names (a ``domain.problem`` code, gh#2870).
    code: str
    suggested_value: str | None = None
    site_index: int | None = None
    site_gridid: Any = None
    #: The configuration field the finding is about, when ``parameter`` is
    #: a short name rather than that field's path.
    path: str | None = None


def _is_in_warm_season(doy: int, latitude: float) -> bool:
    """Return True if *doy* falls inside the warm season for *latitude*."""
    if latitude >= 0:
        return 121 <= doy <= 273
    return doy >= 305 or doy <= 90


def check_irrigation_season_advisory(
    ie_start: int,
    ie_end: int,
    lat: float,
    site_name: str,
    *,
    model_year: int | None = None,
    irrigation_active: bool = True,
) -> list[AdvisoryFinding]:
    """Emit warm-season and hemisphere year-wrap advisories for active irrigation."""
    if not irrigation_active:
        return []
    if abs(lat) < 23.5:
        return []

    findings: list[AdvisoryFinding] = []
    start_in_warm = _is_in_warm_season(ie_start, lat)
    end_in_warm = _is_in_warm_season(ie_end, lat)

    if not start_in_warm or not end_in_warm:
        hemisphere = "Northern" if lat >= 0 else "Southern"
        season_range = (
            "May-September (DOY 121-273)"
            if lat >= 0
            else "November-March (DOY 305-90)"
        )
        findings.append(
            AdvisoryFinding(
                status="WARNING",
                category="IRRIGATION",
                code="irrigation.season_unusual",
                parameter=f"irrigation in site {site_name}",
                path="irrigation",
                message=(
                    f"Irrigation period (DOY {int(ie_start)} to {int(ie_end)}) falls outside "
                    f"the typical warm season for {hemisphere} Hemisphere sites (lat={lat:.2f}). "
                    f"Irrigation typically occurs during warm season: {season_range}. "
                    "Verify this configuration is intentional."
                ),
                suggested_value=f"Consider adjusting to warm season: {season_range}",
            )
        )

    if lat >= 23.5 and ie_start > ie_end:
        days_in_year = (
            366 if (model_year is not None and calendar.isleap(model_year)) else 365
        )
        findings.append(
            AdvisoryFinding(
                status="WARNING",
                category="IRRIGATION",
                code="irrigation.season_unusual",
                parameter=f"irrigation in site {site_name}",
                path="irrigation",
                message=(
                    f"Irrigation period wraps year boundary (DOY {int(ie_start)} to {int(ie_end)}). "
                    f"This means irrigation spans {days_in_year - int(ie_start) + int(ie_end)} days "
                    "including cold season. "
                    "Verify this is intentional for Northern Hemisphere."
                ),
                suggested_value="Check if ie_start should be less than ie_end",
            )
        )
    elif lat <= -23.5 and ie_start < ie_end and ie_end > 90 and ie_start < 305:
        # January to March, or November and December, lie in the warm season as they are.
        findings.append(
            AdvisoryFinding(
                status="WARNING",
                category="IRRIGATION",
                code="irrigation.season_unusual",
                parameter=f"irrigation in site {site_name}",
                path="irrigation",
                message=(
                    f"Irrigation period does not wrap year boundary (DOY {int(ie_start)} to {int(ie_end)}). "
                    "In Southern Hemisphere, warm season typically spans November-March (year-wrapping)."
                ),
                suggested_value="Check if ie_start should be greater than ie_end",
            )
        )

    return findings


def check_same_surface_unchecked_advisory(
    site_name: str,
    *,
    param_name: str,
    layers_label: str,
    property_name: str,
    archetype_label: str,
    layer_values: Sequence[Any],
    archetype_value: Any,
    site_index: int | None = None,
    site_gridid: Any = None,
) -> AdvisoryFinding:
    """Emit the advisory warning when ``same_albedo_* == 0`` or ``same_emissivity_* == 0``."""
    return AdvisoryFinding(
        status="WARNING",
        category="MODEL_OPTIONS",
        code="building.same_value_unchecked",
        parameter=param_name,
        path=f"model.physics.stebbs.{param_name}",
        site_gridid=site_gridid,
        site_index=site_index,
        message=(
            f"{param_name} == 0 for site {site_name}. No check of consistency between {layers_label} "
            f"{property_name} (found values: {list(layer_values)}) and "
            f"{archetype_label} (found value: {archetype_value})."
        ),
        suggested_value=None,
    )


def check_spartacus_lowest_layer_advisories(
    site: SiteView,
    *,
    sfr_tol: float,
    spartacus_active: bool = True,
    user_set_paths: frozenset[str] | None = None,
) -> list[AdvisoryFinding]:
    """Emit advisories when SPARTACUS lowest-layer morphology differs from land cover.

    A ``veg_frac`` that is left out is compared at its schema default.
    """
    if not spartacus_active:
        return []
    findings: list[AdvisoryFinding] = []
    site_gridid = site.gridid

    first_building_frac = site.first_vertical_value("building_frac")
    bldgs_sfr = site.surface_sfr("bldgs")
    if (
        first_building_frac is not None
        and bldgs_sfr is not None
        and abs(first_building_frac - bldgs_sfr) > sfr_tol
    ):
        findings.append(
            AdvisoryFinding(
                status="WARNING",
                category="LAND_COVER",
                code="spartacus.lowest_layer_mismatch",
                parameter="land_cover.bldgs.sfr",
                site_index=site.index,
                site_gridid=site_gridid,
                message=(
                    "Building land-cover fraction "
                    f"(land_cover.bldgs.sfr = {bldgs_sfr:.4f}) differs "
                    "from SPARTACUS lowest-layer building fraction "
                    f"(vertical_layers.building_frac[0] = {first_building_frac:.4f}). "
                    "This can be valid when the land-cover and vertical "
                    "morphology data come from different sources. Review "
                    "which source should be trusted before changing either "
                    "land_cover.bldgs.sfr or vertical_layers.building_frac."
                ),
                suggested_value=(
                    "If land_cover.bldgs.sfr is the trusted source, review "
                    "whether the vertical_layers.building_frac profile should "
                    "be rescaled. If vertical_layers.building_frac is the "
                    "trusted source, review land_cover.bldgs.sfr and manually "
                    "rebalance the affected land-cover fractions so the total "
                    "surface fraction remains 1.0."
                ),
            )
        )

    layers = LayerSite(
        site.index,
        "",  # Its messages do not name the site.
        site.properties,
        None,
        strict=False,
        user_set_paths=user_set_paths,
    )
    lowest_layer_veg_frac = layers.first("veg_frac")
    # ``spartacus_geometry`` refuses a negative fraction.
    if lowest_layer_veg_frac is not None and lowest_layer_veg_frac >= 0:
        dectr_sfr = site.surface_sfr("dectr") or 0.0
        evetr_sfr = site.surface_sfr("evetr") or 0.0
        current_tree_cover = dectr_sfr + evetr_sfr
        if abs(current_tree_cover - lowest_layer_veg_frac) > sfr_tol:
            findings.append(
                AdvisoryFinding(
                    status="WARNING",
                    category="LAND_COVER",
                    code="spartacus.lowest_layer_mismatch",
                    parameter="land_cover.tree_sfr",
                    site_index=site.index,
                    site_gridid=site_gridid,
                    message=(
                        "Tree land-cover fraction "
                        f"(dectr.sfr + evetr.sfr = {current_tree_cover:.4f}) "
                        "differs from SPARTACUS lowest-layer tree fraction "
                        f"(vertical_layers.veg_frac[0] = {lowest_layer_veg_frac:.4f}). "
                        "This can be valid when the land-cover and vertical "
                        "morphology data come from different sources or the "
                        "lowest layer is supposed to represent a trunk fraction. "
                        "Review which source should be trusted before changing "
                        "either land cover fractions or vertical_layers.veg_frac"
                        f"{defaults_note(layers, ('veg_frac',))}."
                    ),
                )
            )

    return findings


# A supplied building FAI more than this factor away from the geometry
# estimate is reported (#753). The estimate assumes square footprints of
# equal size, so real layouts scatter around it; the factor keeps the
# warning to values that disagree with the stated geometry by more than
# that scatter.
BUILDING_FAI_GEOMETRY_FACTOR: float = 1.5


def estimate_building_fai(
    height: float, sfr: float, surface_area: float, n_buildings: float = 1.0
) -> float:
    """Estimate the building frontal area index from plan geometry.

    ``n`` buildings with square footprints of equal size, mean height ``H``
    and total plan fraction ``sfr`` on a site of area ``A`` each have a
    footprint side ``sqrt(sfr * A / n)``, so their frontal area index is
    ``H * sqrt(n * sfr / A)``. With ``n = 1`` this is the single-building
    estimate that ``frontal_area_index: modelled`` uses in
    ``SUEWS_cal_RoughnessParameters`` (``suews_phys_resist.f95``), and it is
    the smallest FAI that square footprints covering ``sfr`` can present:
    splitting the same plan area into more buildings only adds frontal area.
    It is a heuristic for square footprints, not a physical minimum:
    elongated footprints seen along their long axis can present less.

    Parameters
    ----------
    height : float
        Mean building height ``bldgh`` [m].
    sfr : float
        Building plan fraction ``bldgs.sfr`` [-].
    surface_area : float
        Site area ``surfacearea`` [m2].
    n_buildings : float, optional
        Number of buildings on the site, by default 1.

    Returns
    -------
    float
        Estimated frontal area index [-].
    """
    return height * math.sqrt(n_buildings * sfr / surface_area)


def check_building_fai_geometry_advisory(
    *,
    fai: float | None,
    height: float | None,
    sfr: float | None,
    surface_area: float | None,
    n_buildings: float | None,
    site_name: str,
    site_index: int | None = None,
    site_gridid: Any = None,
) -> list[AdvisoryFinding]:
    """Warn when the supplied building FAI disagrees with the plan geometry (#753).

    The estimate comes from :func:`estimate_building_fai`. When the site gives
    more than one building (``n_buildings > 1``), the supplied FAI is expected
    within a factor :data:`BUILDING_FAI_GEOMETRY_FACTOR` of the estimate for
    that many buildings, and never below the single-building estimate. When
    it gives one building or none, only the single-building lower bound
    applies, because the building count is unknown and more buildings would
    raise the estimate.

    The range is a square-footprint heuristic, so the message says that
    footprint shape, orientation and size variation can explain some
    disagreement. The check reports; it changes nothing. Any input that is missing,
    non-positive or non-finite skips the check, since other rules report
    those values.

    Parameters
    ----------
    fai, height, sfr, surface_area : float or None
        ``faibldg``, ``bldgh``, ``bldgs.sfr`` and ``surfacearea`` [m2].
    n_buildings : float or None
        ``n_buildings``; ``None`` is read as one building.
    site_name : str
        Site label for messages.
    site_index : int, optional
        Index of the site in ``sites``.
    site_gridid : Any, optional
        Grid id of the site.

    Returns
    -------
    list of AdvisoryFinding
        A single warning when the FAI is outside the plausible range, else empty.
    """
    values = (fai, height, sfr, surface_area)
    if any(v is None or not math.isfinite(v) or v <= 0.0 for v in values):
        return []
    n = n_buildings if n_buildings is not None and math.isfinite(n_buildings) else 1.0
    fai_single = estimate_building_fai(height, sfr, surface_area)

    if n > 1.0:
        fai_estimate = estimate_building_fai(height, sfr, surface_area, n)
        low = max(fai_estimate / BUILDING_FAI_GEOMETRY_FACTOR, fai_single)
        high = fai_estimate * BUILDING_FAI_GEOMETRY_FACTOR
        if low <= fai <= high:
            return []
        geometry = (
            f"{n:g} square buildings of mean height {height:g} m covering "
            f"bldgs.sfr = {sfr:g} of surfacearea = {surface_area:g} m2 give "
            f"FAI = bldgh * sqrt(n_buildings * bldgs.sfr / surfacearea) = "
            f"{fai_estimate:.3f}"
        )
        message = (
            f"Site '{site_name}': faibldg = {fai:g} lies outside the range "
            f"{low:.3f} to {high:.3f} estimated for equal square building "
            f"footprints ({geometry}; the range allows a factor "
            f"{BUILDING_FAI_GEOMETRY_FACTOR:g} either way). Footprint shape, "
            "orientation and size variation can explain some disagreement. "
            "SUEWS uses faibldg as given."
        )
        suggestion = (
            f"Check faibldg against the square-footprint estimate "
            f"{fai_estimate:.3f}, "
            "and check bldgh, bldgs.sfr, surfacearea and n_buildings. "
            "No value has been changed."
        )
    else:
        if fai >= fai_single:
            return []
        message = (
            f"Site '{site_name}': faibldg = {fai:g} is below {fai_single:.3f}, "
            "the frontal area index of a single square building of mean "
            f"height {height:g} m covering bldgs.sfr = {sfr:g} of "
            f"surfacearea = {surface_area:g} m2 (bldgh * sqrt(bldgs.sfr / "
            "surfacearea), as frontal_area_index: modelled estimates it). "
            "Square footprints covering that fraction present at least this "
            "much frontal area; elongated footprints seen along their long "
            "axis can present less. SUEWS uses faibldg as given."
        )
        suggestion = (
            f"Check faibldg (the square-footprint estimate is at least "
            f"{fai_single:.3f} for this geometry), "
            "bldgh, bldgs.sfr and surfacearea; setting n_buildings gives a "
            "closer estimate. No value has been changed."
        )

    return [
        AdvisoryFinding(
            status="WARNING",
            category="LAND_COVER",
            code="land_cover.frontal_area",
            parameter="bldgs.faibldg",
            message=message,
            suggested_value=suggestion,
            site_index=site_index,
            site_gridid=site_gridid,
        )
    ]


def check_output_provisional_groups(
    groups: Sequence[str] | None, include_provisional: bool
) -> str | None:
    """Describe provisional groups requested without opt-in."""
    provisional = sorted(PROVISIONAL_OUTPUT_GROUPS.intersection(groups or ()))
    if provisional and not include_provisional:
        return (
            f"output.groups names provisional group(s) "
            f"{', '.join(provisional)}, whose variables may change "
            "between releases. Saving them will stop with an error unless "
            "output.include_provisional is true."
        )
    return None


def check_observed_ldown_sample_forcing(
    net_radiation: int | None, forcing_file: str | Sequence[str] | None
) -> str | None:
    """Flag sample filenames when the radiation method needs observed Ldown."""
    if net_radiation == 1 and "forcing.txt" in str(forcing_file).lower():
        setting = model_physics_setting("net_radiation", net_radiation)
        return (
            f"The setting {setting} requires observed Ldown, but "
            f"'{forcing_file}' appears to be a sample forcing file. "
            "Sample forcing files typically lack observed Ldown data. "
            "If this is sample data, use net_radiation: {narp: {ldown: air}}. "
            "If this is real data with Ldown, consider renaming the file to avoid this warning."
        )
    return None
