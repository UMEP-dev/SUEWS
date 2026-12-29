"""Rules on the seven land cover fractions, and on methods that depend on them."""

from ..core.rule import Rule

_NO_BUILDINGS = {
    "land_cover.paved.sfr": 0.5,
    "land_cover.bldgs.sfr": 0,
    "land_cover.dectr.sfr": 0,
    "land_cover.grass.sfr": 0.5,
    "land_cover.water.sfr": 0,
}
_SPARTACUS = {"net_radiation": {"spartacus": {"ldown": "air"}}}

RULES = (
    Rule(
        "land_cover.area_total == 1",
        message="The land cover fractions add up to {land_cover.area_total}, but have "
        "to add up to 1. Correct the wrong ones; a surface that the site does not have "
        "gets 0.",
        gives="cannot run",
        source="The seven surfaces cover the whole area; the engine refuses any "
        "other sum (gh#3524)",
        passes=[{"land_cover.bldgs.sfr": 0.38}],
        fails=[{"land_cover.bldgs.sfr": 0.48}],
        name="land_cover_sum",
    ),
    Rule(
        "land_cover.canopy_plan_area > 0",
        when="roughness_sublayer is HF08",
        message="roughness_sublayer HF08 needs buildings or trees, and this site "
        "has none. Choose another roughness_sublayer, or correct the fractions.",
        gives="cannot run",
        source="suews_phys_rslprof.f95, RSL_cal_prms: the canopy drag length "
        "divides by this area and the run stops",
        passes=[{"roughness_sublayer": "HF08"}],
        fails=[{"roughness_sublayer": "HF08", **_NO_BUILDINGS}],
        name="hf08_needs_canopy",
    ),
    Rule(
        "land_cover.bldgs.sfr > 0",
        when="roughness_length_heat is VG00",
        message="roughness_length_heat VG00 was worked out for built-up areas, and "
        "this site has no buildings. Another method suits it better.",
        gives="doubt",
        source="Voogt and Grimmond (2000), named in suews_phys_resist.f95 at z0V; "
        "taken over from heat_roughness_without_buildings, original not read here",
        passes=[{"roughness_length_heat": "VG00"}],
        fails=[{"roughness_length_heat": "VG00", **_NO_BUILDINGS}],
        name="vg00_suits_buildings",
    ),
    Rule(
        "storage_heat is one of ehc, stebbs",
        when="net_radiation is spartacus and land_cover.bldgs.sfr > 0",
        message="SPARTACUS radiation at a site with buildings needs the "
        "temperatures of roofs and walls, which storage_heat {storage_heat} does "
        "not work out. Choose ehc or stebbs, or another net_radiation.",
        gives="cannot run",
        source="suews_ctrl_driver.f95 takes these temperatures from STEBBS or the "
        "EHC facets; taken over from check_spartacus_storage_heat (gh#1834)",
        passes=[{**_SPARTACUS, "storage_heat": "ehc"}],
        fails=[{**_SPARTACUS, "storage_heat": "ohm"}],
        name="spartacus_needs_facet_storage_heat",
    ),
)
