"""Convert legacy observed water use (``Wuh``) from m3 to mm.

Releases up to 2026.6.5 read bulk ``Wuh`` as a volume in m3 per forcing
interval. They spread it over the irrigated area and gave each surface its
``irrigation_fraction`` of that depth. The current model reads depths in mm,
so one legacy column becomes the site mean and seven surface columns.
"""

# Optional annotations retain the supported Python 3.9 API spelling.
# ruff: file-ignore[non-pep604-annotation-optional]

from dataclasses import dataclass
import math
from typing import Optional

import numpy as np
import pandas as pd

from supy.data_model.core.field_names import bridge_columns, spellings_of

from ..._load import WUH_LANDCOVER_SUFFIXES
from .yaml_upgrade import YamlUpgradeError, _soil_raw

MM_PER_M = 1000.0
MISSING = -999
WATER_USE_CHANGE = (
    "Wuh: m3 to mm per forcing interval; Wuh now holds the site mean and seven "
    "wuh_<surface> columns hold the depths the source release gave each surface"
)
NO_IRRIGATED_AREA = (
    "Wuh has values, but no surface present at the site has an "
    "irrigation_fraction above 0. The source release applied no water in that "
    "case, so the converted depths are 0."
)


@dataclass(frozen=True)
class WaterUseDepths:
    """Depths in mm that 1 m3 of legacy ``Wuh`` stood for at one site."""

    site_mean: float
    surfaces: tuple

    @property
    def report(self) -> dict:
        """Conversion factors as the manifest records them."""
        return {
            "source_unit": "m3",
            "output_unit": "mm",
            "mm_per_m3": {
                "Wuh": self.site_mean,
                **{
                    f"wuh_{name}": depth
                    for name, depth in zip(WUH_LANDCOVER_SUFFIXES, self.surfaces)
                },
            },
        }


def _depths(where, area, fractions, irrigated) -> WaterUseDepths:
    """Apply the legacy kernel's allocation to 1 m3 of water."""
    if not (math.isfinite(area) and area > 0):
        raise YamlUpgradeError(
            f"{where}: converting Wuh from m3 to mm needs a positive surface area, got {area:g}."
        )
    for name, values in (("sfr", fractions), ("irrigation_fraction", irrigated)):
        if not all(math.isfinite(value) and value >= 0 for value in values):
            raise YamlUpgradeError(
                f"{where}: converting Wuh from m3 to mm needs finite, non-negative {name} values."
            )
    # Share of the site that receives the water.
    share = sum(sfr * part for sfr, part in zip(fractions, irrigated))
    if share <= 0:
        return WaterUseDepths(0.0, (0.0,) * len(WUH_LANDCOVER_SUFFIXES))
    return WaterUseDepths(
        MM_PER_M / area,
        tuple(MM_PER_M / (area * share) * part for part in irrigated),
    )


def _shared(depths: list) -> WaterUseDepths:
    """Return the one set of depths a single forcing file can carry."""
    if not depths:
        raise YamlUpgradeError("Converting Wuh from m3 to mm needs at least one site.")
    first = (depths[0].site_mean, *depths[0].surfaces)
    if any(
        not np.allclose(first, (other.site_mean, *other.surfaces), rtol=1e-9, atol=0)
        for other in depths[1:]
    ):
        raise YamlUpgradeError(
            "The sites differ in surface area, land cover or irrigation_fraction, so "
            "the same Wuh volume is a different depth at each, and one converted "
            "forcing file cannot serve them all. Convert each site separately, with "
            "its own forcing file."
        )
    return depths[0]


def depths_from_document(document: dict) -> WaterUseDepths:
    """Read the depths from a legacy YAML mapping, before its fields are migrated.

    The migration drops the ``irrigation_fraction`` of open water, which the
    source release still counted as irrigated area.
    """
    found = []
    fraction_names = spellings_of("SurfaceProperties", "irrigation_fraction")
    for index, site in enumerate(document.get("sites") or []):
        where = f"sites[{index}]"
        properties = site.get("properties") or {}
        land_cover = properties.get("land_cover") or {}

        def number(node, key, path):
            raw = _soil_raw(node.get(key))
            try:
                return float(raw)
            except (TypeError, ValueError) as exc:
                raise YamlUpgradeError(
                    f"{path}: converting Wuh from m3 to mm needs {key} as a number, got {raw!r}."
                ) from exc

        fractions, irrigated = [], []
        for name in WUH_LANDCOVER_SUFFIXES:
            surface = land_cover.get(name) or {}
            path = f"{where}.properties.land_cover.{name}"
            if not isinstance(surface, dict):
                raise YamlUpgradeError(f"{path} must be a mapping")
            fractions.append(number(surface, "sfr", path))
            # Every release that wrote YAML read an absent fraction as 0.
            key = next(
                (k for k in fraction_names if _soil_raw(surface.get(k)) is not None),
                None,
            )
            irrigated.append(0.0 if key is None else number(surface, key, path))
        found.append(
            _depths(
                where,
                number(properties, "surfacearea", f"{where}.properties"),
                fractions,
                irrigated,
            )
        )
    return _shared(found)


def depths_from_state(df_state: pd.DataFrame) -> WaterUseDepths:
    """Read the depths from the initial state built from tables or a snapshot."""
    fraction = bridge_columns("SurfaceProperties")["irrigation_fraction"]
    return _shared([
        _depths(
            f"grid {grid}",
            float(row["surfacearea", "0"]),
            [
                float(row["sfr_surf", f"({i},)"])
                for i in range(len(WUH_LANDCOVER_SUFFIXES))
            ],
            [float(row[f"{fraction}{name}", "0"]) for name in WUH_LANDCOVER_SUFFIXES],
        )
        for grid, row in df_state.iterrows()
    ])


def state_observes_water_use(df_state: pd.DataFrame) -> bool:
    """Return whether any grid of an initial state selects observed water use."""
    column = (bridge_columns("ModelPhysics")["water_use"], "0")
    return column in df_state.columns and bool(
        pd.to_numeric(df_state[column], errors="coerce").eq(1).any()
    )


def state_predates_depths(df_state: pd.DataFrame) -> bool:
    """Return whether a saved initial state comes from a release that read m3.

    A df_state carries no version. No release up to 2026.6.5 writes the column
    asked for here, and every later development version does. A difference from
    the packaged sample does not tell: the number of vertical layers and a
    final state change the columns as well.
    """
    return "kdown_split_method" not in df_state.columns.get_level_values(0)


def find_water_use_column(header: list) -> Optional[int]:
    """Return the position of bulk ``Wuh``, whose case has varied over releases."""
    found = [i for i, name in enumerate(header) if name.lower() == "wuh"]
    if len(found) > 1:
        raise YamlUpgradeError("Forcing has more than one Wuh column.")
    return found[0] if found else None


def _volumes(tokens: pd.Series) -> pd.Series:
    """Parse legacy volumes; an interval without a value becomes NaN."""
    try:
        values = pd.to_numeric(
            tokens.replace(["NaN", "nan", "NAN"], np.nan), errors="raise"
        ).astype(float)
    except (TypeError, ValueError) as exc:
        raise YamlUpgradeError(f"Forcing column Wuh must be numeric: {exc}") from exc
    values = values.mask(values.eq(MISSING))
    invalid = values.notna() & (~np.isfinite(values) | values.lt(0))
    if invalid.any():
        raise YamlUpgradeError(
            "Forcing column Wuh must hold non-negative volumes in m3 or "
            f"{MISSING}; {int(invalid.sum())} row(s) do not, the first at "
            f"{invalid.idxmax():%Y-%m-%d %H:%M}."
        )
    return values


def convert_water_use_table(table, depths: WaterUseDepths, replace_token):
    """Rewrite bulk ``Wuh`` in place and append the seven surface columns.

    ``table`` is the ``(lines, header_line, rows, header, frame)`` tuple of the
    paired converter, returned in the same form and always with a header row.
    Every other token and separator is kept. Returns the table, the changes and
    the warnings.
    """
    lines, header_line, rows, header, frame = table
    names = [f"wuh_{name}" for name in WUH_LANDCOVER_SUFFIXES]
    column = find_water_use_column(header)
    if column is None:
        depth = [name for name in header if name.lower() == "wu_mm"]
        raise YamlUpgradeError(
            "The configuration uses observed water use, but the forcing has no Wuh column."
            + (
                f" Its {depth[0]} column is named for mm, which needs no conversion."
                if depth
                else ""
            )
        )
    present = sorted({name.lower() for name in header} & set(names))
    if present:
        raise YamlUpgradeError(
            f"The forcing already has {', '.join(present)}. The source release did not "
            "read these columns, and the conversion writes them from Wuh. Remove them "
            "from the forcing if Wuh is in m3. If the forcing is already in mm, convert "
            "the configuration without --forcing and follow its message."
        )
    volumes = _volumes(frame.iloc[:, column])

    def append(line, values):
        body = line.rstrip()
        ending = line[len(line.rstrip("\r\n")) :]
        return f"{body} {' '.join(values)}{ending}"

    def depth_tokens(volume):
        if pd.isna(volume):
            return [str(MISSING)] * (len(names) + 1)
        return [repr(float(volume * d)) for d in (depths.site_mean, *depths.surfaces)]

    for row, volume in zip(rows, volumes):
        bulk, *surfaces = depth_tokens(volume)
        lines[row] = append(replace_token(lines[row], column, bulk), surfaces)
    if header_line is None:
        lines.insert(0, " ".join([*header, *names]) + "\n")
        header_line, rows = 0, [row + 1 for row in rows]
    else:
        lines[header_line] = append(lines[header_line], names)
    warnings = []
    missing = int(volumes.isna().sum())
    if missing:
        warnings.append(
            f"Wuh is missing in {missing} of {len(volumes)} rows and stays missing. The "
            "model refuses to run with observed water use over such rows: give them a "
            "value, or choose a period without them."
        )
    if depths.site_mean == 0 and volumes.gt(0).any():
        warnings.append(NO_IRRIGATED_AREA)
    return (
        (lines, header_line, rows, [*header, *names], frame),
        [WATER_USE_CHANGE],
        warnings,
    )
