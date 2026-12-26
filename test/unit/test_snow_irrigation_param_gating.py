"""Active snow and modelled irrigation reject missing parameters they read.

gh#2309: the snow density bounds and rain/snow threshold, the snow
``winter_wet`` OHM coefficients, the irrigation ponding depth and internal
water-use share defaulted to None, so an omitted or null value dropped out of
the engine YAML. ``snowpack_limit`` and ``irrigation_fraction`` carry
defaults but accepted an explicit null with the same effect. Each
configuration loaded and was refused only by the engine bridge at run time
(``yaml_config.rs``). Each is now rejected where the selected scheme reads it,
and still accepted where it does not (gh#2363).

Each case perturbs one of the physics anchors used by the adversarial
mutation harness through ``SUEWSConfig.from_dict``; one case per family also
goes through ``from_yaml`` and through a live edit checked at the engine
handoff.
"""

import copy
from importlib import import_module
from pathlib import Path
import sys

import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.physics_written import respell_options
from supy.data_model.validation import validate_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_DATA_MODEL_DIR = Path(__file__).resolve().parent
if str(_DATA_MODEL_DIR) not in sys.path:
    sys.path.insert(0, str(_DATA_MODEL_DIR))
build_anchor_dict = import_module("_physics_anchors").build_anchor_dict

PROPS = "sites.0.properties"
LC = f"{PROPS}.land_cover"
OMIT = object()

SNOW = "snow_cold"
IRRIGATION = "irrigation_and_dls"
BASELINE = "all_surfaces_baseline"
OBSERVED = "observed_and_dyohm"
FACETS = "spartacus_ehc_stebbs"


@pytest.fixture(scope="module")
def anchors():
    return {
        name: build_anchor_dict(name)
        for name in (SNOW, IRRIGATION, BASELINE, OBSERVED, FACETS)
    }


def _parent_and_key(data, dotted):
    keys = dotted.split(".")
    node = data
    for key in keys[:-1]:
        node = node[int(key)] if isinstance(node, list) else node[key]
    return node, keys[-1]


def _build(anchors, anchor, path, value, physics=None):
    """Copy *anchor*, update *physics* and write *value* at *path*.

    ``value`` is ``OMIT`` to delete the key, ``None`` for ``{value: null}``.
    """
    data = copy.deepcopy(anchors[anchor])
    data["model"]["physics"].update(physics or {})
    respell_options(data)
    parent, key = _parent_and_key(data, path)
    if value is OMIT:
        parent.pop(key)
    else:
        parent[key] = {"value": value}
    return data


# (case id, anchor, path, error fragment) -- rejected for omit and null.
REJECT_OMIT_OR_NULL = [
    # Observed water use reads the internal share too, as the bridge requires.
    (
        "irr-internal-observed",
        OBSERVED,
        f"{PROPS}.irrigation.internalwateruse_h",
        "irrigation.internalwateruse_h",
    ),
    (
        "snow-density-min",
        SNOW,
        f"{PROPS}.snow.snow_density_min",
        "snow.snow_density_min",
    ),
    (
        "snow-density-max",
        SNOW,
        f"{PROPS}.snow.snow_density_max",
        "snow.snow_density_max",
    ),
    (
        "snow-rain-threshold",
        SNOW,
        f"{PROPS}.snow.temperature_rain_snow_threshold",
        "snow.temperature_rain_snow_threshold",
    ),
    (
        "snow-ohm-winter-wet",
        SNOW,
        f"{PROPS}.snow.ohm_coef.winter_wet.a2",
        "snow.ohm_coef.winter_wet.a2",
    ),
    (
        "irr-h-maintain",
        IRRIGATION,
        f"{PROPS}.irrigation.h_maintain",
        "irrigation.h_maintain",
    ),
    (
        "irr-internal",
        IRRIGATION,
        f"{PROPS}.irrigation.internalwateruse_h",
        "irrigation.internalwateruse_h",
    ),
]

# (case id, anchor, path, error fragment) -- defaulted: null rejected, omit kept.
REJECT_NULL_ONLY = [
    # Modelled water use reads the fraction whatever the daywat flags.
    (
        "irr-fraction-no-day",
        BASELINE,
        f"{LC}.grass.irrigation_fraction",
        "land_cover.grass.irrigation_fraction",
    ),
    (
        "snowpack-limit",
        SNOW,
        f"{LC}.paved.snowpack_limit",
        "land_cover.paved.snowpack_limit",
    ),
    (
        "irr-fraction",
        IRRIGATION,
        f"{LC}.grass.irrigation_fraction",
        "land_cover.grass.irrigation_fraction",
    ),
]

# (case id, anchor, physics, path) -- the selected scheme does not read the field.
ACCEPT_INACTIVE = [
    ("snow-off-density", BASELINE, {}, f"{PROPS}.snow.snow_density_min"),
    (
        "snow-off-threshold",
        BASELINE,
        {},
        f"{PROPS}.snow.temperature_rain_snow_threshold",
    ),
    ("snow-off-ohm", BASELINE, {}, f"{PROPS}.snow.ohm_coef.winter_wet.a1"),
    ("snow-off-snowpack", BASELINE, {}, f"{LC}.paved.snowpack_limit"),
    # Water has no snowpack limit in the kernel or the bridge.
    ("snowpack-water", SNOW, {}, f"{LC}.water.snowpack_limit"),
    # Only winter_wet is read by snow storage heat.
    ("snow-ohm-other-season", SNOW, {}, f"{PROPS}.snow.ohm_coef.summer_dry.a1"),
    # Every daywat flag is 0 in the baseline, so modelled irrigation never runs.
    ("irr-no-day", BASELINE, {}, f"{PROPS}.irrigation.h_maintain"),
    ("irr-no-day-internal", BASELINE, {}, f"{PROPS}.irrigation.internalwateruse_h"),
    ("irr-observed", OBSERVED, {}, f"{PROPS}.irrigation.h_maintain"),
    ("irr-observed-fraction", OBSERVED, {}, f"{LC}.grass.irrigation_fraction"),
]


@pytest.mark.parametrize("value", [OMIT, None], ids=["omit", "null"])
@pytest.mark.parametrize(
    ("anchor", "path", "fragment"),
    [case[1:] for case in REJECT_OMIT_OR_NULL],
    ids=[case[0] for case in REJECT_OMIT_OR_NULL],
)
def test_active_scheme_rejects_missing_value(anchors, anchor, path, fragment, value):
    data = _build(anchors, anchor, path, value)
    with pytest.raises(
        ValueError, match=f"{fragment} \\(None\\) must be a finite number"
    ):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(
    ("anchor", "path", "fragment"),
    [case[1:] for case in REJECT_NULL_ONLY],
    ids=[case[0] for case in REJECT_NULL_ONLY],
)
def test_active_scheme_rejects_null_but_keeps_default(anchors, anchor, path, fragment):
    with pytest.raises(
        ValueError, match=f"{fragment} \\(None\\) must be a finite number"
    ):
        SUEWSConfig.from_dict(_build(anchors, anchor, path, None))

    config = SUEWSConfig.from_dict(_build(anchors, anchor, path, OMIT))
    node = config
    for step in path.split("."):
        node = node[int(step)] if step.isdigit() else getattr(node, step)
    assert getattr(node, "value", node) is not None


@pytest.mark.parametrize("value", [OMIT, None], ids=["omit", "null"])
@pytest.mark.parametrize(
    ("anchor", "physics", "path"),
    [case[1:] for case in ACCEPT_INACTIVE],
    ids=[case[0] for case in ACCEPT_INACTIVE],
)
def test_inactive_scheme_accepts_missing_value(anchors, anchor, physics, path, value):
    config = SUEWSConfig.from_dict(_build(anchors, anchor, path, value, physics))
    assert isinstance(config, SUEWSConfig)


@pytest.mark.parametrize(
    ("anchor", "surface", "field", "rules"),
    [
        (OBSERVED, "grass", "irrigation_fraction", []),
        (BASELINE, "grass", "irrigation_fraction", ["irrigation_engine_inputs_present"]),
        # Only vegetation is irrigated.
        (IRRIGATION, "paved", "irrigation_fraction", []),
        (IRRIGATION, "bldgs", "irrigation_fraction", []),
        (IRRIGATION, "bsoil", "irrigation_fraction", []),
        (IRRIGATION, "water", "irrigation_fraction", []),
        (SNOW, "water", "snowpack_limit", []),
        (SNOW, "grass", "snowpack_limit", ["snow_engine_inputs_present"]),
        # The exchange of water between soils does not run with snow on.
        (SNOW, "grass", "soil_depth", []),
        (SNOW, "bldgs", "saturated_hydraulic_conductivity", []),
        (SNOW, "bldgs", "soil_store_capacity", ["surface_inputs_present"]),
        (BASELINE, "grass", "soil_depth", ["surface_inputs_present"]),
        # The roof and wall layers carry the water of the buildings.
        (FACETS, "bldgs", "soil_depth", []),
        (FACETS, "bldgs", "soil_store_capacity", []),
        (FACETS, "bldgs", "saturated_hydraulic_conductivity", []),
        (FACETS, "grass", "soil_store_capacity", ["surface_inputs_present"]),
    ],
)
def test_the_report_asks_once_and_only_where_the_run_reads(
    anchors, anchor, surface, field, rules
):
    """The validation report names the null once, or not at all if it is unread."""
    data = _build(anchors, anchor, f"{LC}.{surface}.{field}", None)
    issues = validate_config(data, forcing="off").errors
    named = [i for i in issues if i.yaml_path.endswith(f".{surface}.{field}")]
    assert [i.rule_id for i in named] == rules


@pytest.mark.parametrize(
    ("anchor", "field"),
    [
        (SNOW, "soil_depth"),
        (FACETS, "soil_depth"),
        (FACETS, "soil_store_capacity"),
    ],
)
def test_observed_soil_moisture_uses_the_soil_of_every_surface(anchors, anchor, field):
    """The conversion before the run needs what the run itself then does not."""
    observed = {"soil_moisture": "observed"}
    data = _build(anchors, anchor, f"{LC}.bldgs.{field}", None, observed)
    issues = validate_config(data, forcing="off").errors
    assert "surface_inputs_present" in {
        i.rule_id for i in issues if i.yaml_path.endswith(f".bldgs.{field}")
    }


def test_snowpack_limit_on_zero_area_surface_accepts_null(anchors):
    """The bridge and kernel read ``snowpack_limit`` only where ``sfr > 0``."""
    data = _build(anchors, SNOW, f"{LC}.bsoil.snowpack_limit", None)
    land_cover = data["sites"][0]["properties"]["land_cover"]
    moved = land_cover["bsoil"]["sfr"]["value"]
    land_cover["bsoil"]["sfr"] = {"value": 0.0}
    land_cover["paved"]["sfr"] = {"value": land_cover["paved"]["sfr"]["value"] + moved}
    assert isinstance(SUEWSConfig.from_dict(data), SUEWSConfig)


@pytest.mark.parametrize(
    ("anchor", "path", "fragment", "value"),
    [
        (*REJECT_OMIT_OR_NULL[1][1:], OMIT),
        (*REJECT_OMIT_OR_NULL[4][1:], OMIT),
        (*REJECT_OMIT_OR_NULL[5][1:], OMIT),
        (*REJECT_NULL_ONLY[1][1:], None),
        (*REJECT_NULL_ONLY[2][1:], None),
    ],
    ids=[
        "snow-scalar",
        "snow-ohm",
        "irrigation-scalar",
        "snowpack-limit",
        "irr-fraction",
    ],
)
def test_from_yaml_rejects_missing_value(
    anchors, tmp_path, anchor, path, fragment, value
):
    data = _build(anchors, anchor, path, value)
    path_yaml = tmp_path / "config.yml"
    path_yaml.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    with pytest.raises(ValueError, match=fragment):
        SUEWSConfig.from_yaml(str(path_yaml))


@pytest.mark.parametrize(
    ("anchor", "attrs", "fragment"),
    [
        (SNOW, ("snow", "snow_density_max"), "snow.snow_density_max"),
        (IRRIGATION, ("irrigation", "h_maintain"), "irrigation.h_maintain"),
    ],
    ids=["snow-scalar", "irrigation-scalar"],
)
def test_live_edit_rejected_by_engine_handoff(anchors, anchor, attrs, fragment):
    """Nulling a read value after construction cannot reach the engine."""
    config = SUEWSConfig.from_dict(copy.deepcopy(anchors[anchor]))
    owner = getattr(config.sites[0].properties, attrs[0])
    with pytest.raises(ValueError, match=fragment):
        setattr(owner, attrs[1], None)
        config.validate_for_engine()


def test_anchors_still_load(anchors):
    """The active anchors supply every newly required value."""
    for name in (SNOW, IRRIGATION):
        SUEWSConfig.from_dict(copy.deepcopy(anchors[name])).validate_for_engine()
