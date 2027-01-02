"""Values of roofs, walls and vertical layers that have no default.

A run that needs one of them and does not have it stops and names it. A run that
does not use it asks for nothing.
"""

from __future__ import annotations

import copy
import re

from edited_sample import sample_with
import pytest

from supy.data_model import SUEWSConfig
from supy.data_model.core.surface import RoofLayer, VerticalLayers, WallLayer
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

RULE = "layer_inputs_present"
SITE = "sites[0].properties"
LAYERS = f"{SITE}.vertical_layers"
COVER = f"{SITE}.land_cover"
CONTACT = f"{SITE}.spartacus.veg_contact_fraction_const"
FSD = f"{SITE}.spartacus.veg_fsd_const"

GEOMETRY = {f"{LAYERS}.height", f"{LAYERS}.building_frac"}
BUILT = {
    f"{LAYERS}.building_scale",
    f"{LAYERS}.roofs[0].alb",
    f"{LAYERS}.roofs[2].emis",
    f"{LAYERS}.walls[1].alb",
    f"{LAYERS}.walls[2].emis",
}
FACETS = {f"{LAYERS}.roofs", f"{LAYERS}.walls"}
TREES = {f"{LAYERS}.veg_frac", f"{LAYERS}.veg_scale"}
EVERY = GEOMETRY | BUILT | FACETS | TREES | {CONTACT, FSD}

RADIATION = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
EHC = {"model.physics.storage_heat": "ehc"}
STEBBS = {"model.physics.storage_heat": "stebbs", "model.physics.stebbs.enabled": True}
# At a site with buildings SPARTACUS runs with EHC or STEBBS.
SPARTACUS = {**RADIATION, **EHC}
# The packaged site has buildings (0.38), deciduous trees (0.02) and grass.
NO_TREES = {f"{COVER}.dectr.sfr": 0.0, f"{COVER}.paved.sfr": 0.45}
NO_BUILDINGS = {f"{COVER}.bldgs.sfr": 0.0, f"{COVER}.paved.sfr": 0.81}
TWO_REGIONS_URBAN = {f"{SITE}.spartacus.n_vegetation_region_urban": 2}
TWO_REGIONS_FOREST = {f"{SITE}.spartacus.n_vegetation_region_forest": 2}
ONE_REGION = {
    f"{SITE}.spartacus.n_vegetation_region_urban": 1,
    f"{SITE}.spartacus.n_vegetation_region_forest": 1,
}

# What is chosen, and the values that the run then needs.
RUNS = {
    "neither scheme": ({}, set()),
    "EHC alone": (EHC, set()),
    "SPARTACUS with EHC": (
        {**SPARTACUS, **ONE_REGION},
        GEOMETRY | BUILT | FACETS | TREES | {CONTACT},
    ),
    "SPARTACUS with STEBBS": (
        {**RADIATION, **STEBBS, **ONE_REGION},
        GEOMETRY | BUILT | FACETS | TREES | {CONTACT},
    ),
    "two regions of vegetation between buildings": (
        {**SPARTACUS, **ONE_REGION, **TWO_REGIONS_URBAN},
        EVERY,
    ),
    "two regions of vegetation in a forest that is not there": (
        {**SPARTACUS, **ONE_REGION, **TWO_REGIONS_FOREST},
        EVERY - {FSD},
    ),
    "no trees": (
        {**SPARTACUS, **ONE_REGION, **TWO_REGIONS_URBAN, **NO_TREES},
        GEOMETRY | BUILT | FACETS,
    ),
    "no buildings": (
        {**RADIATION, **ONE_REGION, **TWO_REGIONS_URBAN, **NO_BUILDINGS},
        GEOMETRY | TREES,
    ),
    "no buildings, two regions of vegetation": (
        {**RADIATION, **ONE_REGION, **TWO_REGIONS_FOREST, **NO_BUILDINGS},
        GEOMETRY | TREES | {FSD},
    ),
    "no buildings, with EHC": (
        {**SPARTACUS, **ONE_REGION, **NO_BUILDINGS},
        GEOMETRY | TREES | FACETS,
    ),
}


def _errors(data):
    """Return the rule and the place of every error of the report."""
    report = validate_config(copy.deepcopy(data), mode="dev", forcing="off")
    return sorted((issue.rule_id, issue.yaml_path) for issue in report.errors)


def _assert_asked_for(data, *paths):
    """Check that the report, loading and the engine ask for *paths* and no more."""
    assert _errors(data) == sorted((RULE, path) for path in paths)
    if not paths:
        SUEWSConfig.from_dict(copy.deepcopy(data)).validate_for_engine()
        return
    with pytest.raises(ValueError) as error:
        SUEWSConfig.from_dict(copy.deepcopy(data))
    for path in paths:
        assert f"{path.removeprefix(f'{SITE}.')} needs " in str(error.value)


# The run that needs every value, and one that needs none.
ALL_OR_NONE = ("two regions of vegetation between buildings", "neither scheme")


@pytest.mark.parametrize(
    ("run", "written"),
    [
        *((run, ...) for run in RUNS),
        *((run, written) for run in ALL_OR_NONE for written in (None, {"value": None})),
    ],
    ids=str,
)
def test_a_value_is_asked_for_where_the_run_uses_it(run, written):
    chosen, needed = RUNS[run]
    for path in sorted(EVERY):
        if path in FACETS and isinstance(written, dict):
            continue  # a list of blocks has no ``value``
        data = sample_with({**chosen, path: written})
        _assert_asked_for(data, *({path} & needed))


@pytest.mark.parametrize("written", [..., {}], ids=["left out", "empty"])
@pytest.mark.parametrize("run", RUNS)
def test_a_missing_block_is_reported_once(run, written):
    chosen, needed = RUNS[run]
    data = sample_with({**chosen, LAYERS: written})
    _assert_asked_for(data, *([LAYERS] if needed else []))


def test_a_value_taken_away_later_stops_the_run():
    loaded = SUEWSConfig.from_dict(sample_with(SPARTACUS))
    for name in ("height", "building_frac", "building_scale", "veg_frac", "walls"):
        config = loaded.model_copy(deep=True)
        setattr(config.sites[0].properties.vertical_layers, name, None)
        with pytest.raises(ValueError, match=f"vertical_layers.{name} needs "):
            config.validate_for_engine()


def test_new_layers_have_no_radiation_or_geometry_values():
    for facet in (RoofLayer(), WallLayer()):
        assert facet.alb is None
        assert facet.emis is None
    layers = VerticalLayers()
    for name in ("height", "building_frac", "building_scale", "veg_frac", "veg_scale"):
        assert getattr(layers, name) is None
    assert layers.roofs is None
    assert layers.walls is None


def test_missing_values_stay_missing_in_the_state_table():
    """They are asked for once SPARTACUS is chosen."""
    missing = [f"{LAYERS}.height", f"{LAYERS}.veg_scale", f"{LAYERS}.roofs[0].alb"]
    data = sample_with(dict.fromkeys([*missing, CONTACT]))
    state = SUEWSConfig.from_dict(data).to_df_state()
    assert state["height"].isna().to_numpy().all()
    assert state["veg_scale"].isna().to_numpy().all()
    assert state["alb_roof"].isna().to_numpy().sum() == 1

    config = SUEWSConfig.from_df_state(state)
    config.validate_for_engine()
    properties = config.sites[0].properties
    assert properties.vertical_layers.height is None
    assert properties.vertical_layers.roofs[0].alb is None
    assert properties.vertical_layers.roofs[1].alb is not None
    assert properties.spartacus.veg_contact_fraction_const is None

    state["netradiationmethod", "0"] = 1003
    state["storageheatmethod", "0"] = 5
    with pytest.raises(ValueError) as error:
        SUEWSConfig.from_df_state(state).validate_for_engine()
    for path in (*missing, CONTACT):
        assert f"{path.removeprefix(f'{SITE}.')} needs " in str(error.value)


def test_a_missing_list_is_not_judged_as_well():
    """The other checks of the layers say nothing about a list that is missing."""
    for name in ("height", "building_frac", "veg_frac", "roofs", "walls"):
        report = validate_config(
            sample_with({**SPARTACUS, f"{LAYERS}.{name}": ...}), forcing="off"
        )
        named = re.compile(rf"vertical_layers\.{name}\b")
        assert [i.rule_id for i in report.issues if named.search(i.message)] == [RULE]
