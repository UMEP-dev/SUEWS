"""Shared checks for vertical geometry, material layers and initial temperatures."""

from collections.abc import Callable, Mapping
from dataclasses import dataclass
from itertools import pairwise, zip_longest
from typing import Any

from ...core.physics_written import model_physics_setting
from ...core.type import (
    is_finite_real_number,
    is_non_finite_value,
    surface_thermal_layer_contract,
)
from ..pipeline.document import unwrap_entry
from ..read_conditions import absent_field_code
from ..required_fields import (
    DYOHM_BUILDING_METHODS,
    EHC_STORAGE_HEAT_METHOD,
    FACET_SOIL_REQUIRED,
    LAND_COVER_SURFACES,
    THERMAL_LAYER_COUNT,
    THERMAL_LAYER_FIELDS,
)
from .land_cover_kernels import initial_vegetation_albedo
from .site_kernels import exact_int, scalar_value_code
from .typed_view import as_float, model_integer, surface_fraction

Block = Mapping[str, Any]
#: Says whether the run needs, or reads, the field at a path of the site.
Asked = Callable[[str], bool]
FACETS = ("roofs", "walls")
_DEFAULT_FACETS = ({}, {}, {})
_ARRAYS = {
    "height": (0.0, 10.0, 20.0, 30.0),
    "building_frac": (0.4, 0.3, 0.2),
    "building_scale": (10.0, 10.0, 10.0),
    "veg_frac": (0.0, 0.0, 0.0),
    "veg_scale": (1.0, 1.0, 1.0),
    "veg_ext": (-999.0, -999.0, -999.0),
}
_STREAMS = (
    "n_stream_sw_urban",
    "n_stream_lw_urban",
    "n_stream_sw_forest",
    "n_stream_lw_forest",
)
_REGIONS = ("n_vegetation_region_urban", "n_vegetation_region_forest")
_SCATTERING = ("air_ssa_lw", "air_ssa_sw", "veg_ssa_lw", "veg_ssa_sw")
_UNIT = (*_SCATTERING, "alb", "emis")
_FLOATS = (
    *_SCATTERING,
    "air_ext_lw",
    "air_ext_sw",
    "ground_albedo_dir_mult_fact",
    "use_sw_direct_albedo",
    "veg_contact_fraction_const",
    "veg_fsd_const",
)
_TOL = 1e-6
_EPS_FRACTION = 1e-12  # eps_fp in suews_ctrl_const.f95
#: Surfaces whose albedo SPARTACUS gives to the ground below buildings and trees.
_GROUND_SURFACES = frozenset({"paved", "grass", "bsoil", "water"})
_DIRECT_ALBEDO_ON = 0.5  # the bridge switches direct albedo on from 0.5


def _block(value: Any) -> Block:
    return value if isinstance(value, Mapping) else {}


def _items(value: Any) -> tuple | list:
    return value if isinstance(value, (list, tuple)) else ()


def _value(value: Any) -> Any:
    # An empty mapping is a supplied block, even when malformed as a scalar.
    return unwrap_entry(value, value)


@dataclass(frozen=True)
class LayerSite:
    """Only the inputs read by the layer checks, before or after model loading."""

    index: int
    name: str
    props: Block
    states: Block | None
    strict: bool = True
    user_set_paths: frozenset[str] | None = None

    def number(self, raw: Any, *, material: bool = False) -> float | None:
        """Live values must already be numeric. Thermal layers also reject input booleans."""
        if self.strict:
            return float(raw) if is_finite_real_number(raw) else None
        return as_float(raw, allow_bool=not material)

    def integer(self, raw: Any) -> int | None:
        """Only documents may use the model's lax integer grammar."""
        return exact_int(raw) if self.strict else model_integer(raw, allow_bool=True)

    @property
    def vertical(self) -> Block:
        """Vertical properties available for individual field checks."""
        return _block(self.props.get("vertical_layers"))

    @property
    def cover(self) -> Block:
        """Land-cover properties supplied by the site."""
        return _block(self.props.get("land_cover"))

    def omitted(self, block: str, field: str) -> bool:
        """Whether the user left ``field`` of a site property block out.

        Read from the record of user-set fields where there is one: a loaded
        configuration carries its defaults as if they had been written.
        """
        if self.user_set_paths is None:
            return field not in _block(self.props.get(block))
        path = f"sites[{self.index}].properties.{block}.{field}"
        return path not in self.user_set_paths

    def array(self, field: str) -> Any:
        """Apply a geometry default only when the key is absent."""
        if not isinstance(self.props.get("vertical_layers", {}), Mapping):
            return None
        if field == "veg_ext" and field not in self.vertical:
            # The model gives an omitted ``veg_ext`` one entry per layer. An
            # unusable count is reported by its own check.
            count = self.count
            return _ARRAYS[field][:1] * (count if valid_count(count) else 3)
        return _value(self.vertical.get(field, _ARRAYS[field]))

    def first(self, field: str) -> float | None:
        """Return the lowest layer's entry of a vertical array as a number."""
        return next((self.number(v) for v in _items(self.array(field))), None)

    def layer_count_input(self, field: str) -> Any:
        """Only documents may wrap a layer count in a value mapping."""
        raw = self.vertical.get(field, 3 if field == "nlayer" else 5)
        return raw if self.strict else _value(raw)

    @property
    def count(self) -> int | None:
        """Resolve the site layer count with the model integer grammar."""
        if not isinstance(self.props.get("vertical_layers", {}), Mapping):
            return None
        raw = self.layer_count_input("nlayer")
        if self.strict:
            return raw if isinstance(raw, int) and not isinstance(raw, bool) else None
        return self.integer(raw)


@dataclass(frozen=True)
class Finding:
    """Site-relative field path, the message shared with the model and the problem code.

    ``length_mismatch`` marks an array whose length does not match ``nlayer``;
    deduplication reads it, not ``code``. ``fix`` says what to do about it.
    """

    path: str
    message: str
    code: str
    length_mismatch: bool = False
    fix: str | None = None


def _list_errors(
    site: LayerSite,
    raw: Any,
    label: str,
    *,
    path: str,
    required: bool,
    length: int | None = None,
) -> list[tuple[str, str]]:
    """Return ``(code, message)`` pairs for a list of finite numbers.

    *path* is the site-relative field path; a required list that is null is
    named by its read condition (:func:`absent_field_code`), and one of the
    wrong length is ``vertical_layers.dimension_mismatch``.
    """
    inner = _value(raw)
    if not isinstance(inner, (tuple, list)):
        if required:
            return [
                (
                    absent_field_code(path) if inner is None else "value.wrong_type",
                    f"{label} must be a list of finite numbers, got {inner!r}",
                )
            ]
        return (
            [("value.not_finite", f"{label} ({inner!r}) must be finite")]
            if is_non_finite_value(inner)
            else []
        )
    if required and length is not None and len(inner) != length:
        return [
            (
                "vertical_layers.dimension_mismatch",
                f"{label} must have exactly {length} items (got {len(inner)})",
            )
        ]
    errors = []
    for index, item in enumerate(inner):
        if required and site.number(item) is None:
            return [
                (
                    scalar_value_code(item, path),
                    f"{label}[{index}] ({item!r}) must be a finite number",
                )
            ]
        if not required and is_non_finite_value(item):
            errors.append((
                "value.not_finite",
                f"{label}[{index}] ({item!r}) must be finite",
            ))
    return errors


def _scalar_error(
    site: LayerSite, field: str, raw: Any, path: str
) -> tuple[str, str] | None:
    """Return ``(code, detail)`` for an invalid facet or SPARTACUS scalar.

    *path* is the site-relative field path; a refused value is named by
    :func:`scalar_value_code`.
    """
    number = site.number(raw)
    if number is None:
        return scalar_value_code(_value(raw), path), "must be a finite number"
    if field in _UNIT and not 0 <= number <= 1:
        return "value.out_of_range", "must be in [0,1]"
    if (
        field in {"roof_albedo_dir_mult_fact", "ground_albedo_dir_mult_fact"}
        and number < 0
    ):
        return "value.out_of_range", "must be non-negative"
    return None


def spartacus_inputs(site: LayerSite, *, active: bool) -> list[Finding]:
    """Omitted parameters have valid model defaults. Check supplied values."""
    block = site.props.get("spartacus", {})
    path = "properties.spartacus"
    if not isinstance(block, Mapping):
        return (
            [
                Finding(
                    path,
                    f"{site.name}: {path} is required when SPARTACUS is active",
                    absent_field_code(path) if block is None else "value.wrong_type",
                )
            ]
            if active
            else []
        )
    trees = (
        sum(
            surface_fraction(surface) or 0.0
            for key in ("evetr", "dectr")
            if isinstance(surface := site.cover.get(key, {}), Mapping)
        )
        if active
        else 0.0
    )
    findings = []
    for field in (*_STREAMS, *_REGIONS, *_FLOATS):
        if field not in block:
            continue
        raw = _value(block[field])
        label = f"{path}.{field}"
        error = None
        if not active:
            if is_non_finite_value(raw):
                error = ("value.not_finite", "must be finite")
        elif field in _FLOATS:
            error = _scalar_error(site, field, raw, label)
        else:
            number = site.integer(raw)
            if number is None:
                error = (
                    scalar_value_code(raw, label, integer=True),
                    "must be an integer",
                )
            elif field in _STREAMS and number < 1:
                findings.append(
                    Finding(
                        label,
                        f"{site.name}: {field} must be positive",
                        "value.out_of_range",
                    )
                )
            elif field in _REGIONS and trees > 1e-12 and number not in {1, 2}:
                findings.append(
                    Finding(
                        label,
                        f"{site.name}: {field} must be 1 or 2",
                        "value.not_allowed",
                    )
                )
        if error:
            code, detail = error
            findings.append(
                Finding(label, f"{site.name}: {label} ({raw!r}) {detail}", code)
            )
    return findings


def valid_count(count: int | None) -> bool:
    """Bound the number of layers before checking or padding arrays."""
    return count is not None and 1 <= count <= 15


def _count_code(raw: Any, count: int | None) -> str:
    """Code for a layer count outside ``valid_count``."""
    if count is None:
        return scalar_value_code(
            _value(raw), "properties.vertical_layers.nlayer", integer=True
        )
    return "vertical_layers.too_many" if count > 15 else "value.out_of_range"


def layer_count_code(raw: Any) -> str:
    """Code for an ``nlayer`` value the structure pass refused (gh#2870).

    Names the value as :func:`layer_inputs` does: a value that is not a whole
    number is classified by :func:`~.site_kernels.scalar_value_code`, and a
    whole number outside ``[1, 15]`` is ``vertical_layers.too_many`` above the
    limit and ``value.out_of_range`` below it.
    """
    return _count_code(raw, exact_int(_value(raw)))


def layer_inputs(site: LayerSite, *, spartacus: bool) -> list[Finding]:
    """Check selectors, finite lists and the scalars read from each facet.

    For a run that reads the layers (EHC or SPARTACUS); only SPARTACUS reads
    the vegetation lists and the facet scalars.
    """
    path = "properties.vertical_layers"
    if not isinstance(site.props.get("vertical_layers", {}), Mapping):
        return [
            Finding(
                path,
                f"{site.name}: {path} is required when EHC or SPARTACUS is active",
                absent_field_code(path)
                if site.props.get("vertical_layers") is None
                else "value.wrong_type",
            )
        ]
    findings = []
    for field in ("nlayer", "ndepth"):
        raw = site.layer_count_input(field)
        number = site.count if field == "nlayer" else site.integer(raw)
        error = None
        if field == "nlayer" and not valid_count(number):
            error = (_count_code(raw, number), "must be an integer in [1, 15]")
        elif field == "ndepth" and number != 5:
            error = ("value.not_allowed", "must be 5")
        if error:
            code, detail = error
            findings.append(
                Finding(
                    f"{path}.{field}",
                    f"{site.name}: vertical_layers.{field} ({raw!r}) {detail}",
                    code,
                )
            )
    for field in _ARRAYS:
        if field.startswith("veg_") and not spartacus:
            continue
        for code, msg in _list_errors(
            site,
            site.array(field),
            f"{site.name}: vertical_layers.{field}",
            path=f"{path}.{field}",
            required=True,
        ):
            findings.append(Finding(f"{path}.{field}", msg, code))
    if spartacus:
        findings.extend(_facet_inputs(site))
    return findings


def _facet_inputs(site: LayerSite) -> list[Finding]:
    path = "properties.vertical_layers"
    findings = []
    for kind, optical in (
        ("roofs", "roof_albedo_dir_mult_fact"),
        ("walls", "wall_specular_frac"),
    ):
        facets = site.vertical.get(kind, _DEFAULT_FACETS)
        if not isinstance(facets, (tuple, list)):
            findings.append(
                Finding(
                    f"{path}.{kind}",
                    f"{site.name}: vertical_layers.{kind} must be a list when SPARTACUS is active",
                    "value.wrong_type",
                )
            )
            continue
        for idx, facet in enumerate(facets):
            label = f"vertical_layers.{kind}[{idx}]"
            if not isinstance(facet, Mapping):
                findings.append(
                    Finding(
                        f"properties.{label}",
                        f"{site.name}: {label} must be a mapping",
                        "value.wrong_type",
                    )
                )
                continue
            for field in ("alb", "emis", "state_limit", "wet_threshold", optical):
                if field in facet and (
                    error := _scalar_error(
                        site, field, facet[field], f"properties.{label}.{field}"
                    )
                ):
                    code, detail = error
                    findings.append(
                        Finding(
                            f"properties.{label}.{field}",
                            f"{site.name}: {label}.{field} {detail}",
                            code,
                        )
                    )

    return findings


def dimensions(site: LayerSite, *, spartacus: bool) -> list[Finding]:
    """Check geometry lengths, occupancy and SPARTACUS facet counts."""
    count = site.count
    if count is None or count < 1:
        raw = site.layer_count_input("nlayer")
        return [
            Finding(
                "properties.vertical_layers.nlayer",
                f"{site.name}: vertical_layers.nlayer ({raw!r}) must be a positive integer",
                _count_code(raw, count),
            )
        ]
    findings = []

    def add(field: str, detail: str, *, code: str | None = None) -> None:
        findings.append(
            Finding(
                f"properties.vertical_layers.{field}",
                f"{site.name}: {detail}",
                code or "vertical_layers.dimension_mismatch",
                length_mismatch=code is None,
            )
        )

    for field, title in (
        ("height", "heights"),
        ("building_frac", "fractions"),
        ("building_scale", "scales"),
    ):
        values = site.array(field)
        if values is None:
            continue
        got = len(_items(values))
        if field == "height" and got != count + 1:
            add(
                field,
                f"Building heights array length ({got}) must be nlayer+1 ({count + 1})",
            )
        elif field != "height" and got != count:
            add(
                field,
                f"Building {title} array length ({got}) must match nlayer ({count})",
            )
    if not spartacus:
        return findings
    for field in ("veg_frac", "veg_scale", "veg_ext"):
        values = site.array(field)
        got = len(_items(values))
        if values is not None and (got < count or (not site.strict and got != count)):
            add(
                field,
                f"vertical_layers.{field} has {got} values; SPARTACUS (net_radiation > 1000) reads one per layer, so it needs nlayer = {count}",
            )
    # layer_inputs owns malformed elements. The remaining levels still have
    # to be non-increasing, even across a gap.
    fractions = [
        number
        for v in _items(site.array("building_frac"))
        if (number := site.number(v)) is not None
    ]
    if any(not 0 <= v <= 1 for v in fractions):
        add(
            "building_frac",
            "building_frac must be finite and in [0,1]",
            code="value.out_of_range",
        )
    elif any(b > a for a, b in pairwise(fractions)):
        add(
            "building_frac",
            "building_frac cannot increase with height",
            code="value.wrong_order",
        )
    for kind in FACETS:
        layers = site.vertical.get(kind, _DEFAULT_FACETS)
        if isinstance(layers, (tuple, list)) and len(layers) != count:
            add(
                kind,
                f"{kind[:-1].title()} layers count ({len(layers)}) must match nlayer ({count})",
            )
    if not site.strict and isinstance(site.states, Mapping):
        for kind in FACETS:
            if kind in site.states:
                layers = _value(site.states[kind])
                if isinstance(layers, (tuple, list)) and len(layers) != count:
                    findings.append(
                        Finding(
                            f"initial_states.{kind}",
                            f"{site.name}: Initial state {kind} count ({len(layers)}) must match nlayer ({count})",
                            "vertical_layers.dimension_mismatch",
                            length_mismatch=True,
                        )
                    )
    return findings


def building_height(site: LayerSite, *, stebbs: bool) -> list[Finding]:
    """Check building and active archetype heights against the domain top."""
    n = site.count
    heights = _items(site.array("height"))
    if (
        n is None
        or n < 1
        or n >= len(heights)
        or (top := site.number(heights[n])) is None
        or layer_boundaries(site)  # The top is then no height to compare with.
    ):
        return []
    inputs = {"land_cover.bldgs.bldgh": _block(site.cover.get("bldgs")).get("bldgh")}
    archetype = site.props.get("building_archetype", {})
    if stebbs and isinstance(archetype, Mapping):
        inputs["building_archetype.archetype_height"] = archetype.get(
            "archetype_height", 10.0
        )
    return [
        Finding(
            f"properties.{path}",
            f"Site '{site.name}' has {path.split('.')[-1]}={value} exceeding SPARTACUS domain top (height[{n}]={top}).",
            "spartacus.height_exceeds_domain",
        )
        for path, raw in inputs.items()
        if (value := site.number(raw)) is not None and value > top
    ]


def layer_boundaries(site: LayerSite) -> list[Finding]:
    """Boundaries start at the ground and rise, so every layer has a thickness."""
    path = "vertical_layers.height"
    heights = [site.number(v) for v in _items(site.array("height"))]
    if not heights or site.count is None or len(heights) != site.count + 1:
        return []  # ``dimensions`` reports the length.
    faults = []
    if heights[0] is not None and heights[0] != 0:
        faults.append((
            f"{path}[0] ({heights[0]}) must be 0, the ground",
            "value.out_of_range",
        ))
    for i, (below, above) in enumerate(pairwise(heights), 1):
        if below is not None and above is not None and above <= below:
            faults.append((
                f"{path}[{i}] ({above}) must be above {path}[{i - 1}] ({below})",
                "value.wrong_order",
            ))
    return [
        Finding(f"properties.{path}", f"{site.name}: {fault}", code)
        for fault, code in faults
    ]


def _negative_vegetation(site: LayerSite) -> dict[int, float]:
    """Return the ``veg_frac`` entries below 0, by layer.

    Empty for an array of the wrong length, whose entries belong to no layer.
    """
    veg = _items(site.array("veg_frac"))
    if len(veg) != site.count:
        return {}
    numbers = ((i, site.number(v)) for i, v in enumerate(veg))
    return {i: v for i, v in numbers if v is not None and v < 0}


def fractions(site: LayerSite) -> list[Finding]:
    """Check each layer's occupancy and the trunk fraction below upper vegetation."""
    veg = site.array("veg_frac")
    if not isinstance(veg, (list, tuple)):
        return []
    path = "properties.vertical_layers.veg_frac"
    negative = _negative_vegetation(site)
    findings = [
        Finding(
            path,
            f"{site.name}: vertical_layers.veg_frac[{i}] ({number}) must not be below 0",
            "value.out_of_range",
        )
        for i, number in negative.items()
    ]
    buildings = site.array("building_frac")
    if isinstance(buildings, (list, tuple)):
        for i, (b, v) in enumerate(zip_longest(buildings, veg, fillvalue=0.0)):
            left, right = site.number(b), site.number(v)
            if left is not None and right is not None and left + right - 1 > _TOL:
                findings.append(
                    Finding(
                        path,
                        f"{site.name}: vertical_layers.building_frac[{i}] + vertical_layers.veg_frac[{i}] ({left + right}) exceeds 1.0",
                        "spartacus.fraction_sum",
                    )
                )
    if (
        any((site.number(v) or 0.0) > _TOL for v in veg[1:])
        and (site.number(veg[0]) or 0.0) <= _TOL
        and 0 not in negative
    ):
        findings.append(
            Finding(
                path,
                f"{site.name}: vertical_layers.veg_frac[0] must be greater than 0 when vegetation is present in upper layers",
                "spartacus.ground_veg_missing",
            )
        )
    return findings


def _unusable_scales(site: LayerSite, kind: str) -> dict[int, tuple[float, float]]:
    """Return fraction and scale, by layer, where a filled layer has no scale above 0.

    An entry that is missing or no number is left to the checks of length and
    type, and one above ``nlayer`` belongs to no layer.
    """
    fractions = [site.number(v) for v in _items(site.array(f"{kind}_frac"))]
    scales = [site.number(v) for v in _items(site.array(f"{kind}_scale"))]
    return {
        i: (fraction, scale)
        for i, (fraction, scale) in enumerate(zip(fractions, scales))
        if (site.count is None or i < site.count)
        and fraction is not None
        and scale is not None
        and fraction > 0
        and scale <= 0
    }


def layer_scales(site: LayerSite) -> list[Finding]:
    """A layer that holds buildings, or vegetation, has a scale above 0 for them.

    SPARTACUS divides the fraction by the scale to get the length of the walls
    or the crown edges.
    """
    return [
        Finding(
            f"properties.vertical_layers.{kind}_scale",
            f"{site.name}: vertical_layers.{kind}_scale[{i}] ({scale}) must be above "
            f"0, because layer {i + 1} holds {content} "
            f"(vertical_layers.{kind}_frac[{i}] is {fraction})",
            "value.out_of_range",
        )
        for kind, content in (("building", "buildings"), ("veg", "vegetation"))
        for i, (fraction, scale) in _unusable_scales(site, kind).items()
    ]


_TREE_HEIGHTS = (
    ("dectr", "height_deciduous_tree"),
    ("evetr", "height_evergreen_tree"),
)


def canopy(site: LayerSite) -> list[Finding]:
    """Vegetation ends at the first interface reaching the tallest tree."""
    trees = [
        h
        for key, field in _TREE_HEIGHTS
        if (h := site.number(_block(site.cover.get(key)).get(field))) is not None
    ]
    heights = [site.number(v) for v in _items(site.array("height"))]
    if not trees or len(heights) < 2 or None in heights or layer_boundaries(site):
        return []
    tallest = max(trees)
    start = next((i for i, h in enumerate(heights[1:], 1) if tallest <= h), None)
    if start is None:
        return [
            Finding(
                "properties.vertical_layers.height",
                f"Site {site.name}: max_tree ({tallest}) exceeds all vertical_layers heights.",
                "spartacus.height_exceeds_domain",
            )
        ]
    findings = []
    # ``fractions`` and ``layer_scales`` report these.
    reported = {
        "veg_frac": _negative_vegetation(site),
        "veg_scale": _unusable_scales(site, "veg"),
    }
    for field in ("veg_scale", "veg_frac"):
        values = _items(site.array(field))
        for i in range(start, min(len(heights) - 1, len(values))):
            if i in reported[field]:
                continue
            if (v := site.number(values[i])) is not None and abs(v) > _TOL:
                findings.append(
                    Finding(
                        f"properties.vertical_layers.{field}",
                        f"Site {site.name}: {field}[{i}] should be zero (provided max tree height {tallest} does not reach height {heights[i + 1]} of layer {i + 1}).",
                        "spartacus.veg_above_canopy",
                    )
                )
    return findings


def _metres(value: float, difference: float) -> str:
    """Format a height or a difference in metres, to the millimetre or finer.

    A ``difference`` below a millimetre takes more digits, so that two heights
    reported as different never print as the same number.
    """
    digits = 3 if difference >= 1e-3 else 7
    return f"{value:.{digits}f}".rstrip("0").rstrip(".")


def _layer_numbers(site: LayerSite, field: str) -> list[float] | None:
    """Return a vertical array as numbers, or ``None`` if any entry is unusable."""
    values = [site.number(v) for v in _items(site.array(field))]
    if not values or any(v is None or v == -999 for v in values):
        return None
    return values


def defaults_note(site: LayerSite, fields: tuple[str, ...]) -> str:
    """Name the vertical arrays the configuration leaves to the schema default."""
    omitted = [
        f"vertical_layers.{f}" for f in fields if site.omitted("vertical_layers", f)
    ]
    if not omitted:
        return ""
    verb = "is" if len(omitted) == 1 else "are"
    return f"; {' and '.join(omitted)} {verb} the schema default, not set in the configuration"


def _archetype_height(site: LayerSite) -> tuple[float | None, bool]:
    """Return the STEBBS archetype height and whether it is the schema default."""
    from ...core.site import ArchetypeProperties  # ruff: ignore[import-outside-top-level]

    archetype = site.props.get("building_archetype", {})
    if not isinstance(archetype, Mapping):
        return None, False
    if "archetype_height" not in archetype:
        return ArchetypeProperties.model_fields["archetype_height"].default, True
    return site.number(archetype["archetype_height"]), site.omitted(
        "building_archetype", "archetype_height"
    )


def height_agreement(
    site: LayerSite, *, layers: bool, stebbs: bool, spartacus: bool
) -> list[Finding]:
    """Compare the heights a site gives for its buildings and for its trees (#2931).

    ``layers`` says the run reads ``vertical_layers`` (SPARTACUS or EHC),
    ``stebbs`` that STEBBS is on and ``spartacus`` that SPARTACUS is on.
    """
    findings = []
    bldgs = _block(site.cover.get("bldgs"))
    sfr = surface_fraction(bldgs)
    bldgh = site.number(bldgs.get("bldgh"))
    if sfr is not None and sfr > 0 and bldgh is not None and bldgh > 0:
        if layers:
            findings.extend(_building_profile(site, bldgh))
        if stebbs:
            findings.extend(_building_archetype(site, bldgh))
    if spartacus:
        findings.extend(_tree_tops(site))
    return findings


def _building_profile(site: LayerSite, bldgh: float) -> list[Finding]:
    heights = _layer_numbers(site, "height")
    fractions = _layer_numbers(site, "building_frac")
    if (
        heights is None
        or fractions is None
        or len(heights) != len(fractions) + 1
        or fractions[0] <= 0
    ):
        return []
    implied = (
        sum(f * (top - base) for f, base, top in zip(fractions, heights, heights[1:]))
        / fractions[0]
    )
    difference = abs(bldgh - implied)
    if difference <= _TOL:
        return []
    note = defaults_note(site, ("height", "building_frac"))
    return [
        Finding(
            "properties.land_cover.bldgs.bldgh",
            f"Site '{site.name}': building height land_cover.bldgs.bldgh "
            f"({_metres(bldgh, difference)} m) differs by {_metres(difference, difference)} m from the mean "
            f"building height implied by vertical_layers.height and "
            f"vertical_layers.building_frac ({_metres(implied, difference)} m){note}. Both "
            "describe the same buildings; check which is right.",
            "building.height_profile_mismatch",
        )
    ]


def _building_archetype(site: LayerSite, bldgh: float) -> list[Finding]:
    archetype, default = _archetype_height(site)
    if archetype is None or archetype == -999 or archetype <= 0:
        return []
    difference = abs(bldgh - archetype)
    if difference <= _TOL:
        return []
    note = (
        "; archetype_height is the schema default, not set in the configuration"
        if default
        else ""
    )
    return [
        Finding(
            "properties.land_cover.bldgs.bldgh",
            f"Site '{site.name}': building height land_cover.bldgs.bldgh "
            f"({_metres(bldgh, difference)} m) differs by {_metres(difference, difference)} m from the STEBBS "
            f"building_archetype.archetype_height ({_metres(archetype, difference)} m){note}. "
            "Both describe the same buildings; check which is right.",
            "building.height_archetype_mismatch",
        )
    ]


def _tree_tops(site: LayerSite) -> list[Finding]:
    heights = _layer_numbers(site, "height")
    vegetation = _layer_numbers(site, "veg_frac")
    if heights is None or vegetation is None or len(heights) != len(vegetation) + 1:
        return []
    vegetated = [i for i, f in enumerate(vegetation) if f > 0]
    if not vegetated:
        return []  # No vegetated layer, as in the schema default.
    top = heights[vegetated[-1] + 1]
    domain = max(heights[1:])
    findings = []
    for surface, field in _TREE_HEIGHTS:
        block = _block(site.cover.get(surface))
        sfr = surface_fraction(block)
        tree = site.number(block.get(field))
        if sfr is None or sfr <= 0 or tree is None or tree == -999 or tree <= 0:
            continue
        # spartacus_geometry reports a tree above the whole domain.
        excess = tree - top
        if tree > domain or excess <= _TOL:
            continue
        note = defaults_note(site, ("height",))
        findings.append(
            Finding(
                f"properties.land_cover.{surface}.{field}",
                f"Site '{site.name}': tree height land_cover.{surface}.{field} "
                f"({_metres(tree, excess)} m) is {_metres(excess, excess)} m above the top of the "
                f"highest vertical layer with veg_frac > 0 (vertical_layers.height"
                f"[{vegetated[-1] + 1}] = {_metres(top, excess)} m){note}. SPARTACUS places "
                "vegetation only in layers with veg_frac > 0; check which is right.",
                "spartacus.tree_above_vegetation",
            )
        )
    return findings


def direct_albedo_on(site: LayerSite) -> bool:
    """Return True when the site's SPARTACUS block switches direct albedo on."""
    block = _block(site.props.get("spartacus"))
    switch = site.number(_value(block.get("use_sw_direct_albedo", 0.0)))
    return switch is not None and switch >= _DIRECT_ALBEDO_ON


def _highest_vegetation_albedo(
    site: LayerSite, name: str, surface: Block
) -> tuple[float | None, str]:
    """Return the highest albedo a vegetated surface reaches, and its origin.

    A run starts with ``alb_id``; one that is omitted or null is derived from
    the initial LAI, as ``SUEWSConfig`` does. The albedo then follows the LAI
    and stays between ``alb_min`` and ``alb_max``, as in ``update_Veg``, which
    changes it only where ``lai_max`` is greater than ``lai_min``. Without usable
    limits the start counts, and without a usable start the albedo is None.
    """
    from ...core.site import (  # ruff: ignore[import-outside-top-level]
        LAIParams,
        VegetatedSurfaceProperties,
    )
    from ...core.state import InitialStateVeg  # ruff: ignore[import-outside-top-level]

    state = _block(_block(site.states).get(name))
    lai = _block(surface.get("lai"))
    inputs = {
        key: site.number(_value(block.get(key, model.model_fields[key].default)))
        for key, block, model in (
            ("lai_id", state, InitialStateVeg),
            ("lai_min", lai, LAIParams),
            ("lai_max", lai, LAIParams),
            ("alb_min", surface, VegetatedSurfaceProperties),
            ("alb_max", surface, VegetatedSurfaceProperties),
        )
    }
    given = _value(state.get("alb_id"))
    if given is not None:
        start, path = site.number(given), f"initial_states.{name}.alb_id"
        inputs.pop("lai_id")
    elif None in inputs.values():
        return None, ""
    else:
        start = initial_vegetation_albedo(surface=name, **inputs)
        path = f"derived from initial_states.{name}.lai_id"
    if start is None or None in inputs.values():
        return start, path
    limit = "alb_max" if inputs["lai_max"] > inputs["lai_min"] else "alb_min"
    if inputs[limit] > start:
        return inputs[limit], f"land_cover.{name}.{limit}"
    return start, path


def _direct_ground_albedos(site: LayerSite) -> list[tuple[str, float, str]]:
    """Return the name, highest value and origin of each albedo the kernel scales.

    These are the albedos of the ground surfaces present. A site of buildings
    and trees only has none; there the kernel scales the mean over the site.
    """
    present: dict[str, tuple[float, float | None, str]] = {}
    for name in LAND_COVER_SURFACES:
        surface = _block(site.cover.get(name))
        fraction = surface_fraction(surface) or 0.0
        if fraction <= _EPS_FRACTION:
            continue
        if name in {"grass", "evetr", "dectr"}:
            albedo, path = _highest_vegetation_albedo(site, name, surface)
        else:
            albedo = site.number(_value(surface.get("alb", 0.1)))
            path = f"land_cover.{name}.alb"
        present[name] = (fraction, albedo, path)
    if ground := [name for name in present if name in _GROUND_SURFACES]:
        return [
            (name, albedo, f"{path}: {albedo:.10g}")
            for name in ground
            for _, albedo, path in (present[name],)
            if albedo is not None
        ]
    if not present or any(albedo is None for _, albedo, _ in present.values()):
        return []
    total = sum(fraction for fraction, _, _ in present.values())
    mean = sum(fraction * albedo for fraction, albedo, _ in present.values()) / total
    origins = ", ".join(
        f"{path}: {albedo:.10g}" for _, albedo, path in present.values()
    )
    return [("the mean of buildings and trees", mean, f"{mean:.10g} from {origins}")]


def direct_albedo(site: LayerSite) -> list[Finding]:
    """Check each albedo times its direct-beam multiplier, as the kernel does.

    Judges the highest albedo of a run: ``land_cover.*.alb`` for paved, bare
    soil and water, the highest value grass can reach, and each roof's ``alb``.
    An unreadable albedo or multiplier is left to the checks of its own field.
    """
    if not direct_albedo_on(site):
        return []
    block = _block(site.props.get("spartacus"))
    findings = []

    def product(albedo: Any, multiplier: Any) -> float | None:
        """Return a product outside [0, 1], or None."""
        alb, mult = site.number(_value(albedo)), site.number(_value(multiplier))
        if alb is None or mult is None or 0 <= alb * mult <= 1:
            return None
        return alb * mult

    ground = block.get("ground_albedo_dir_mult_fact", 1.0)
    refused = []
    for name, albedo, origin in _direct_ground_albedos(site):
        value = product(albedo, ground)
        if value is not None:
            refused.append(f"{value:.10g} for {name} ({origin})")
    if refused:
        path = "properties.spartacus.ground_albedo_dir_mult_fact"
        findings.append(
            Finding(
                path,
                f"{site.name}: spartacus.ground_albedo_dir_mult_fact "
                f"({site.number(_value(ground)):.10g}) times the surface albedo must "
                "stay in [0,1] during the whole run when use_sw_direct_albedo is "
                f"on, got {', '.join(refused)}",
                "value.out_of_range",
            )
        )

    levels = [site.number(v) or 0.0 for v in _items(site.array("building_frac"))]
    roofs = _items(site.vertical.get("roofs", _DEFAULT_FACETS))
    # The roof exposed at a layer is what the layer above does not cover.
    for idx, (level, above, roof) in enumerate(
        zip(levels, [*levels[1:], 0.0], roofs, strict=False)
    ):
        if not isinstance(roof, Mapping) or level - above <= _EPS_FRACTION:
            continue
        label = f"vertical_layers.roofs[{idx}]"
        value = product(
            roof.get("alb", 0.1), roof.get("roof_albedo_dir_mult_fact", 1.0)
        )
        if value is not None:
            findings.append(
                Finding(
                    f"properties.{label}.roof_albedo_dir_mult_fact",
                    f"{site.name}: {label}.roof_albedo_dir_mult_fact times "
                    f"{label}.alb must stay in [0,1] when use_sw_direct_albedo "
                    f"is on, got {value:.10g}",
                    "value.out_of_range",
                )
            )
    return findings


def facet_materials(site: LayerSite, needed: Asked) -> list[Finding]:
    """Distinguish null material blocks from omitted blocks with empty fields."""
    findings = []
    for kind in FACETS:
        if not needed(f"properties.vertical_layers.{kind}.*.thermal_layers.dz"):
            continue
        for idx, facet in enumerate(_items(site.vertical.get(kind, _DEFAULT_FACETS))):
            if isinstance(facet, Mapping) and facet.get("thermal_layers", {}) is None:
                label = f"vertical_layers.{kind}[{idx}].thermal_layers"
                findings.append(
                    Finding(
                        f"properties.{label}",
                        f"{site.name}: {label} is required when both EHC and SPARTACUS are active",
                        absent_field_code(f"properties.{label}"),
                    )
                )
    return findings


def temperatures(
    site: LayerSite, needed: Asked, usable: Asked, *, ehc: bool
) -> list[Finding]:
    """Lumped EHC allows absent facet temperatures but validates supplied lists.

    *needed* says whether the run needs the list at a path of the site, and
    *usable* whether the model takes what is there; a layer is written ``*``.
    """
    if site.states is None:
        return (
            [
                Finding(
                    "initial_states",
                    f"{site.name}: initial_states is required when EHC is active",
                    absent_field_code("initial_states"),
                )
            ]
            if any(
                needed(f"initial_states.{field}.temperature")
                for field in LAND_COVER_SURFACES
            )
            else []
        )
    findings = []

    def check(state: Any, path: str, field: str) -> None:
        if not usable(field):
            return
        raw = (
            _block(state).get("temperature", (15.0,) * THERMAL_LAYER_COUNT)
            if isinstance(state, Mapping)
            else None
        )
        for code, msg in _list_errors(
            site,
            raw,
            f"{site.name}: {path}.temperature",
            path=f"{path}.temperature",
            required=needed(field) or (ehc and _value(raw) is not None),
            length=THERMAL_LAYER_COUNT,
        ):
            findings.append(Finding(f"{path}.temperature", msg, code))

    for field in LAND_COVER_SURFACES:
        path = f"initial_states.{field}"
        check(site.states.get(field, {}), path, f"{path}.temperature")
    for kind in FACETS:
        field = f"initial_states.{kind}.*.temperature"
        for idx, state in enumerate(_items(site.states.get(kind, _DEFAULT_FACETS))):
            check(state, f"initial_states.{kind}[{idx}]", field)
    return findings


def _material_arrays(owner, *, dyohm):
    """Leave absent or empty building arrays to the DyOHM catalogue rule."""
    for field in THERMAL_LAYER_FIELDS:
        values = _value(_block(owner).get(field))
        if not dyohm or _items(values):
            yield field, values


def _temperature_problem(
    site: LayerSite, owner: Any, field: str, user: str
) -> tuple[str, str | None] | None:
    """Omission keeps the default. Only tin has a missing temperature flag."""
    block = _block(owner)
    if field not in block:
        return None
    value = _value(block[field])
    if value is None:
        return (
            f"needs a number when {user}; null is not accepted (omit the "
            "field to use its default)",
            f"Supply a finite value or omit {field} to use its default",
        )
    if field == "tin" and site.number(value) == -999:
        return (
            "has the missing value flag -999. Supply a boundary temperature in degC.",
            None,
        )
    return None


def thermal_issues(
    site: LayerSite,
    sh_code: int | None,
    needed: Asked,
    read: Asked,
    from_envelope: Callable[..., bool],
) -> list[dict[str, str | None]]:
    """Keep the model's remediation details for material layers, tin and tsfc.

    *needed* and *read* say whether the run needs, or reads, the field at a path
    of the site; a layer of a roof or wall is written ``*``. *from_envelope*
    says whether the building envelope gives the layers of one roof or wall, or of
    ``bldgs``, whose lists can then be left out.
    """
    i, site_name = site.index, site.name
    ehc_on = sh_code == EHC_STORAGE_HEAT_METHOD
    n_layers = THERMAL_LAYER_COUNT

    issues: list[dict[str, str | None]] = []

    def _add(
        i: int,
        site_name: str,
        label: str,
        path: str,
        detail: str,
        fix: str | None,
        code: str,
    ) -> None:
        issues.append({
            "error_text": f"sites[{i}] ({site_name}): {label} {detail}",
            "code": code,
            "path": f"sites[{i}]/{path}",
            "param": label.rsplit(".", 1)[-1],
            "message": f"{label} {detail}",
            "fix": fix,
        })

    def _check_layers(
        i: int,
        site_name: str,
        owner: Any,
        prefix: str,
        path: str,
        pattern: str,
        *,
        user: str,
        reported_here: bool = True,
        dyohm: bool = False,
    ) -> None:
        for field_name, vals in _material_arrays(owner, dyohm=dyohm):
            place = f"properties.{pattern}.{field_name}"
            if not read(place):
                continue
            required = reported_here and needed(place)
            label = f"{prefix}.{field_name}"
            layer_fix = (
                f"Give {label} one finite number per material layer ({n_layers} in all)"
            )
            if vals is None:
                if required:
                    _add(
                        i,
                        site_name,
                        label,
                        path,
                        f"is missing; it must be a list of {n_layers} numbers "
                        f"when {user}",
                        layer_fix,
                        absent_field_code(label),
                    )
                continue
            if dyohm and (
                not isinstance(vals, (list, tuple))
                or any(site.number(v, material=True) is None for v in vals)
            ):
                continue
            if not isinstance(vals, (list, tuple)) or len(vals) != n_layers:
                got = len(vals) if isinstance(vals, (list, tuple)) else vals
                _add(
                    i,
                    site_name,
                    label,
                    path,
                    f"must be a list of {n_layers} numbers, one per material "
                    f"layer, when {user} (got {got!r})",
                    layer_fix,
                    "vertical_layers.dimension_mismatch"
                    if isinstance(vals, (list, tuple))
                    else "value.wrong_type",
                )
                continue
            if dyohm:
                continue
            # EHC reads every layer, the other methods the outermost.
            for idx, val in enumerate(vals if ehc_on else vals[:1]):
                if site.number(val, material=True) is None:
                    _add(
                        i,
                        site_name,
                        f"{label}[{idx}]",
                        path,
                        f"({val!r}) must be a finite number when {user}",
                        layer_fix,
                        scalar_value_code(val, label),
                    )

    def _check_temperature(
        i: int, site_name: str, owner: Any, label: str, path: str, user: str
    ) -> None:
        problem = _temperature_problem(site, owner, label.rsplit(".", 1)[-1], user)
        if problem is not None:
            _add(i, site_name, label, path, *problem, absent_field_code(label))

    setting = model_physics_setting("storage_heat", sh_code)
    for surf_name in LAND_COVER_SURFACES:
        layers = f"land_cover.{surf_name}.thermal_layers"
        _check_layers(
            i,
            site_name,
            _block(site.cover.get(surf_name, {})).get("thermal_layers"),
            layers,
            f"properties/land_cover/{surf_name}/thermal_layers",
            layers,
            # The building arrays of DyOHM have a rule of their own.
            reported_here=surf_name != "bldgs"
            or (ehc_on and not from_envelope(surf_name)),
            dyohm=(
                not site.strict
                and surf_name == "bldgs"
                and sh_code in DYOHM_BUILDING_METHODS
            ),
            user=f"{setting} reads them",
        )
    if isinstance(site.props.get("vertical_layers", {}), Mapping):
        for kind in FACETS:
            for idx, facet in enumerate(
                _items(site.vertical.get(kind, _DEFAULT_FACETS))
            ):
                layers = _block(facet).get("thermal_layers", {})
                if layers is None:
                    continue
                _check_layers(
                    i,
                    site_name,
                    layers,
                    f"vertical_layers.{kind}[{idx}].thermal_layers",
                    f"properties/vertical_layers/{kind}/{idx}/thermal_layers",
                    f"vertical_layers.{kind}.*.thermal_layers",
                    user="EHC resolves the roof and wall facets",
                    reported_here=not from_envelope(kind, idx),
                )
    if site.states is None:
        return issues
    for surf_name in LAND_COVER_SURFACES:
        surf_state = site.states.get(surf_name)
        for field_name, user in (
            ("tsfc", "the surface energy balance starts from it"),
            ("tin", "EHC reads it"),
        ):
            label = f"initial_states.{surf_name}.{field_name}"
            if needed(label):
                _check_temperature(
                    i,
                    site_name,
                    surf_state,
                    label,
                    f"initial_states/{surf_name}",
                    user,
                )
    for facet_attr in FACETS:
        facet_states = site.states.get(facet_attr)
        if not isinstance(facet_states, (list, tuple)):
            continue
        fields = [
            (field_name, user)
            for field_name, user in (
                ("tsfc", "SPARTACUS reads it"),
                ("tin", "EHC resolves the roof and wall facets"),
            )
            if needed(f"initial_states.{facet_attr}.*.{field_name}")
        ]
        for f_idx, f_state in enumerate(facet_states):
            for field_name, user in fields:
                _check_temperature(
                    i,
                    site_name,
                    f_state,
                    f"initial_states.{facet_attr}[{f_idx}].{field_name}",
                    f"initial_states/{facet_attr}/{f_idx}",
                    user,
                )

    return issues


def _ehc_column_absent(
    site: LayerSite, layers: Block, *, explicit: bool, own_solver: bool
) -> bool:
    """Whether EHC treats this column of thermal layers as not there.

    Mirrors ``column_absent`` in ``suews_phys_ehc.f95``: ``dz`` of -999 or
    ``rho_cp`` of 0 in every layer. Explicit coupling looks for -999 in the
    first ``dz`` only, and skips a column without heat capacity later, inside
    its solvers. ``own_solver`` marks the one that does not: water with
    SPARTACUS goes to ``heatcond1d_CN``, whose time step is then zero, so the
    run never ends.
    """
    dz, rho_cp = (
        [site.number(raw, material=True) for raw in _items(_value(layers.get(field)))]
        for field in ("dz", "rho_cp")
    )
    return (
        (bool(dz) and set(dz) == {-999.0})
        or (bool(rho_cp) and set(rho_cp) == {0.0} and not own_solver)
        or (explicit and dz[:1] == [-999.0])
    )


def layer_signs(
    site: LayerSite,
    sh_code: int | None,
    *,
    spartacus_on: bool,
    explicit_coupling: bool,
) -> list[Finding]:
    """Refuse a non-positive ``dz``, ``k`` or ``rho_cp`` in a layer that is read.

    EHC reads every layer of each land-cover surface whatever its fraction;
    with SPARTACUS it reads the roof and wall facets instead of ``bldgs``. A
    column that EHC treats as absent stores no heat and is not judged. The
    DyOHM schemes (6, 7 and 8) read only the outermost layer. Missing lists
    and entries that are not finite numbers are left to ``thermal_issues``
    and the DyOHM input checks.
    """
    ehc_on = sh_code == EHC_STORAGE_HEAT_METHOD
    findings = []

    def check(owner: Any, label: str, *, own_solver: bool = False) -> None:
        layers = _block(owner)
        if ehc_on and _ehc_column_absent(
            site, layers, explicit=explicit_coupling, own_solver=own_solver
        ):
            return
        for field in THERMAL_LAYER_FIELDS:
            values = _items(_value(layers.get(field)))
            numbers = [
                site.number(raw, material=True)
                for raw in (values if ehc_on else values[:1])
            ]
            refused = [
                f"{field}[{idx}] ({number:g})"
                for idx, number in enumerate(numbers)
                if number is not None and number <= 0
            ]
            if refused:
                name = f"{label}.thermal_layers.{field}"
                setting = model_physics_setting("storage_heat", sh_code)
                findings.append(
                    Finding(
                        f"properties.{name}",
                        f"{site.name}: {name} must be positive in every thermal "
                        f"layer that {setting} reads; refused: "
                        f"{', '.join(refused)}",
                        "value.out_of_range",
                    )
                )

    for surface in LAND_COVER_SURFACES:
        reads_layers, _ = surface_thermal_layer_contract(sh_code, surface)
        if sh_code is None or not reads_layers:
            continue
        if ehc_on and spartacus_on and surface == "bldgs":
            continue
        check(
            _block(site.cover.get(surface)).get("thermal_layers"),
            f"land_cover.{surface}",
            own_solver=surface == "water" and spartacus_on and explicit_coupling,
        )
    if ehc_on and spartacus_on:
        for kind in FACETS:
            for idx, facet in enumerate(_items(site.vertical.get(kind))):
                check(
                    _block(facet).get("thermal_layers"),
                    f"vertical_layers.{kind}[{idx}]",
                )
    return findings


def soil_issues(site: LayerSite, needed: Asked) -> list[dict[str, str]]:
    """Only the first nlayer facets supply soil stores to resolved EHC."""
    i, site_name = site.index, site.name
    issues = []
    if not isinstance(site.props.get("vertical_layers", {}), Mapping):
        return []
    nlayer = site.count
    for facet_attr in FACETS:
        facets = site.vertical.get(facet_attr, _DEFAULT_FACETS)
        if not isinstance(facets, (list, tuple)):
            continue
        fields = {
            field_name: texts
            for field_name, texts in FACET_SOIL_REQUIRED.items()
            if needed(f"properties.vertical_layers.{facet_attr}.*.{field_name}")
        }
        if isinstance(nlayer, int) and not isinstance(nlayer, bool):
            facets = facets[: max(nlayer, 0)]
        for f_idx, facet in enumerate(facets):
            for field_name, (message, fix) in fields.items():
                value = _value(_block(facet).get(field_name))
                if site.number(value) is not None:
                    continue
                label = f"vertical_layers.{facet_attr}[{f_idx}].{field_name}"
                state = (
                    "is missing"
                    if value is None
                    else f"({value!r}) is not a finite number"
                )
                setting = model_physics_setting("storage_heat", EHC_STORAGE_HEAT_METHOD)
                issues.append({
                    "error_text": (
                        f"sites[{i}] ({site_name}): {label} {state}; it "
                        "must be a finite number when EHC resolves the "
                        f"roof and wall facets ({setting} with SPARTACUS)"
                    ),
                    "code": scalar_value_code(value, label),
                    "path": (
                        f"sites[{i}]/properties/vertical_layers/{facet_attr}/{f_idx}"
                    ),
                    "param": field_name,
                    "message": message,
                    "fix": fix,
                })

    return issues
