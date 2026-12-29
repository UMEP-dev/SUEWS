"""Rules on the roughness lengths and the displacement height."""

from ..core.rule import Rule

RULES = (
    Rule(
        "z0m_in < zdm_in",
        message="z0m_in ({z0m_in} m) is usually smaller than zdm_in ({zdm_in} m). "
        "Check that the two were not swapped.",
        gives="doubt",
        source="Grimmond and Oke (1999), doi:10.1175/1520-0450"
        "(1999)038<1262:APOUAD>2.0.CO;2, Fig. 1a: over buildings and trees the "
        "roughness length stays below half of the displacement height",
        passes=[{"z0m_in": 1.9, "zdm_in": 14.2}],
        fails=[{"z0m_in": 9, "zdm_in": 8}],
        name="roughness_length_below_displacement",
    ),
    Rule(
        "smallest_roughness_length >= 1e-300",
        message="The macdonald method gives a roughness length of zero for this "
        "site, which the model cannot use. Choose another "
        "roughness_length_momentum, or correct the land cover and the heights.",
        gives="cannot run",
        source="suews_phys_resist.f95: the run divides by the roughness length",
        passes=[{"roughness_length_momentum": "macdonald"}],
        fails=[
            {
                "roughness_length_momentum": "macdonald",
                "land_cover.bldgs.sfr": 1,
                "land_cover.paved.sfr": 0,
                "land_cover.dectr.sfr": 0,
                "land_cover.grass.sfr": 0,
                "land_cover.water.sfr": 0,
            }
        ],
        name="computed_roughness_not_zero",
    ),
)
