"""Rules on the vertical layers that EHC and SPARTACUS read.

These two are examples: one on each layer, and one on values that only SPARTACUS
reads, which is known from the fields.
"""

from ..core.rule import Rule

RULES = (
    Rule(
        "vertical_layers.height[i + 1] > vertical_layers.height[i]",
        message="Each layer boundary has to be higher than the one below it. "
        "Correct the heights, which are counted from 0 at the ground.",
        gives="cannot run",
        source="A layer needs a thickness above 0; the run stops otherwise (gh#3081)",
        passes=[{"storage_heat": "ehc"}],
        fails=[{"storage_heat": "ehc", "vertical_layers.height": [0, 24, 13.1, 35]}],
        name="layer_heights_rise",
    ),
    Rule(
        "vertical_layers.building_frac[i] + vertical_layers.veg_frac[i] <= 1.000001",
        message="Buildings and plants together fill more than the whole of a layer. "
        "Their fractions add up to at most 1 in each layer, counted from 0 at the "
        "ground.",
        gives="cannot run",
        source="Parts of one area; taken over from spartacus_geometry",
        passes=[{"net_radiation": {"spartacus": {"ldown": "air"}}}],
        fails=[
            {
                "net_radiation": {"spartacus": {"ldown": "air"}},
                "vertical_layers.veg_frac": [0.7, 0, 0],
            }
        ],
        name="layer_not_overfull",
    ),
)
