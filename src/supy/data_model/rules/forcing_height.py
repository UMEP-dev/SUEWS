"""Rules on the height that the forcing data come from."""

from ..core.rule import Rule

_LOGARITHM = (
    "suews_phys_resist.f95 and suews_phys_atmmoiststab.f95: the run stops where the "
    "logarithm of (z - zdm) / z0m is below 0.001"
)

RULES = (
    Rule(
        "z > forcing_height_limit",
        message="z ({z} m) is too low: with these roughness values the model needs "
        "forcing data from above {forcing_height_limit} m (zdm_in plus z0m_in). "
        "Correct z, zdm_in or z0m_in.",
        gives="cannot run",
        source=_LOGARITHM,
        passes=[{"z": 40}],
        fails=[{"z": 24, "z0m_in": 15, "zdm_in": 14.2}],
        name="forcing_height_above_given_roughness",
    ),
    Rule(
        "z > computed_forcing_height",
        message="z ({z} m) is too low: with the roughness worked out from the "
        "buildings and trees the model needs forcing data from above "
        "{computed_forcing_height} m. Correct z or the building and tree heights.",
        gives="cannot run",
        source=_LOGARITHM,
        passes=[{"roughness_length_momentum": "macdonald"}],
        fails=[{"roughness_length_momentum": "macdonald", "z": 12}],
        name="forcing_height_above_computed_roughness",
    ),
    Rule(
        "z > canopy_height",
        message="z ({z} m) is too low: forcing data must come from above the "
        "buildings and trees, here {canopy_height} m high on average. Correct z or "
        "the heights.",
        gives="cannot run",
        source="suews_phys_rslprof.f95: the run stops at or below this height",
        passes=[{"z": 40}],
        fails=[{"z": 21}],
        name="forcing_height_above_canopy",
    ),
    Rule(
        "z >= usual_height.above_mean.lowest",
        message="z ({z} m) is low for buildings of this height: forcing data usually "
        "come from {usual_height.above_mean.lowest} m or higher, where the wind no "
        "longer follows single buildings. Check z and the building height.",
        gives="doubt",
        source="practice in SUEWS, 1.5 to 2 building heights; no paper on record",
        passes=[{"z": 40}],
        fails=[{"z": 25}],
        name="forcing_height_low_for_mean_building",
    ),
    Rule(
        "z >= usual_height.above_tallest.lowest",
        message="z ({z} m) is low for buildings of this height: forcing data usually "
        "come from {usual_height.above_tallest.lowest} m or higher, where the wind no "
        "longer follows single buildings. Check z and the building height.",
        gives="doubt",
        source="practice in SUEWS, 1.5 to 2 building heights; no paper on record",
        passes=[{"net_radiation": {"spartacus": {"ldown": "air"}}, "z": 60}],
        fails=[{"net_radiation": {"spartacus": {"ldown": "air"}}, "z": 40}],
        name="forcing_height_low_for_tallest_building",
    ),
    Rule(
        "z <= usual_height.above_mean.highest",
        message="z ({z} m) is high for buildings of this height: forcing data usually "
        "come from {usual_height.above_mean.highest} m or lower. Check z and the "
        "building height.",
        gives="doubt",
        source="practice in SUEWS, 5 building heights; no paper on record",
        passes=[{"z": 40}],
        fails=[{"z": 200}],
        name="forcing_height_high_for_mean_building",
    ),
)
