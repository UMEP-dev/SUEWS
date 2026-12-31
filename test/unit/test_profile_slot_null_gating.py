"""Profile values an active scheme reads reject null; profile slots reject mappings.

gh#2309: a bare ``null`` in an hourly profile slot passed validation and
reached the engine YAML as null (the irrigation profiles, which the engine
bridge does not require, silently ran with 0 in that hour), and a bare
``null`` on a ``DayProfile`` or ``WeeklyProfile`` day value was dropped from
the engine YAML, leaving the bridge to refuse the run. ``{value: null}`` in a
24-hour or 10-minute slot raised a bare ``TypeError`` reported as suspected
schema drift, naming neither the profile nor the slot.

A null is now rejected where the selected scheme reads the value and still
accepted where it does not (gh#2363); a mapping in a slot is rejected
everywhere, naming the slot.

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

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_DATA_MODEL_DIR = Path(__file__).resolve().parent
if str(_DATA_MODEL_DIR) not in sys.path:
    sys.path.insert(0, str(_DATA_MODEL_DIR))
build_anchor_dict = import_module("_physics_anchors").build_anchor_dict

PROPS = "sites.0.properties"
HEAT = f"{PROPS}.anthropogenic_emissions.heat"
CO2 = f"{PROPS}.anthropogenic_emissions.co2"
IRR = f"{PROPS}.irrigation"

BASELINE = "all_surfaces_baseline"  # emissions 2, modelled water use, no watering day
CO2_ANCHOR = "co2_methods"  # emissions 12
SNOW = "snow_cold"
STEBBS = "spartacus_ehc_stebbs"
OBSERVED = "observed_and_dyohm"  # observed water use
IRRIGATION = "irrigation_and_dls"  # modelled irrigation, every day a watering day

WRAPPED_NULL = {"value": None}


@pytest.fixture(scope="module")
def anchors():
    return {
        name: build_anchor_dict(name)
        for name in (BASELINE, CO2_ANCHOR, SNOW, STEBBS, OBSERVED, IRRIGATION)
    }


def _parent_and_key(data, dotted):
    keys = dotted.split(".")
    node = data
    for key in keys[:-1]:
        node = node[int(key)] if isinstance(node, list) else node[key]
    leaf = keys[-1]
    if leaf not in node and leaf.isdigit() and int(leaf) in node:
        return node, int(leaf)
    return node, leaf


def _build(anchors, anchor, path, value, emissions=None):
    """Copy *anchor*, optionally set the emissions method, write bare *value* at *path*."""
    data = copy.deepcopy(anchors[anchor])
    if emissions is not None:
        data["model"]["physics"]["emissions"] = {"value": emissions}
        respell_options(data)
    parent, key = _parent_and_key(data, path)
    parent[key] = copy.deepcopy(value)
    return data


def _slot(profile, day, hour):
    return f"{profile}.{day}.{hour}"


# (case id, anchor, emissions override, slot path) -- active scheme reads the slot.
HOURLY_ACTIVE = [
    ("ahprof", BASELINE, None, _slot(f"{HEAT}.ahprof_24hr", "working_day", 1)),
    ("popprof", CO2_ANCHOR, None, _slot(f"{HEAT}.popprof_24hr", "holiday", 24)),
    # The traffic profile is read only under the detailed methods (units digit 4-6).
    (
        "traffic-detailed",
        BASELINE,
        4,
        _slot(f"{CO2}.profile_traffic_24hr", "holiday", 2),
    ),
    (
        "traffic-detailed-co2",
        CO2_ANCHOR,
        15,
        _slot(f"{CO2}.profile_traffic_24hr", "working_day", 9),
    ),
    (
        "human-activity",
        CO2_ANCHOR,
        None,
        _slot(f"{CO2}.profile_human_activity_24hr", "working_day", 12),
    ),
    ("snow", SNOW, None, _slot(f"{PROPS}.snow.snow_profile_24hr", "holiday", 1)),
    ("wuprofa", IRRIGATION, None, _slot(f"{IRR}.wuprofa_24hr", "working_day", 19)),
    ("wuprofm", IRRIGATION, None, _slot(f"{IRR}.wuprofm_24hr", "holiday", 7)),
]

# (case id, anchor, emissions override, slot path) -- the owning scheme is off.
HOURLY_INACTIVE = [
    (
        "ahprof-emissions-off",
        BASELINE,
        0,
        _slot(f"{HEAT}.ahprof_24hr", "working_day", 1),
    ),
    (
        "human-activity-emissions-off",
        BASELINE,
        0,
        _slot(f"{CO2}.profile_human_activity_24hr", "holiday", 3),
    ),
    (
        "snow-off",
        BASELINE,
        None,
        _slot(f"{PROPS}.snow.snow_profile_24hr", "holiday", 1),
    ),
    ("wuprofa-no-day", BASELINE, None, _slot(f"{IRR}.wuprofa_24hr", "working_day", 19)),
    ("wuprofm-observed", OBSERVED, None, _slot(f"{IRR}.wuprofm_24hr", "holiday", 7)),
    # suews_phys_anthro.f95 does not read the traffic profile under units digit
    # 1-3, and the engine bridge accepts the null there too (gh#2491).
    ("traffic-j11", BASELINE, None, _slot(f"{CO2}.profile_traffic_24hr", "holiday", 2)),
    # Neither detail, CO2 nor EHC: no result uses the heat of people (gh#3369).
    ("popprof-j11", BASELINE, None, _slot(f"{HEAT}.popprof_24hr", "holiday", 24)),
    (
        "human-activity-j11",
        BASELINE,
        None,
        _slot(f"{CO2}.profile_human_activity_24hr", "working_day", 12),
    ),
    (
        "traffic-j11-co2",
        CO2_ANCHOR,
        None,
        _slot(f"{CO2}.profile_traffic_24hr", "working_day", 9),
    ),
]

# (case id, anchor, emissions override, day-value path) -- read: null rejected.
DAY_ACTIVE = [
    ("baset-heating-l11", BASELINE, 1, f"{HEAT}.baset_heating.holiday"),
    ("baset-cooling", BASELINE, None, f"{HEAT}.baset_cooling.working_day"),
    ("qf0-beu", CO2_ANCHOR, None, f"{HEAT}.qf0_beu.working_day"),
    ("popdensdaytime", CO2_ANCHOR, None, f"{HEAT}.popdensdaytime.holiday"),
    ("qf-a-j11", BASELINE, None, f"{HEAT}.qf_a.working_day"),
    ("qf-c-j11-detailed", BASELINE, 5, f"{HEAT}.qf_c.holiday"),
    ("ah-min-l11", BASELINE, 1, f"{HEAT}.ah_min.working_day"),
    ("ah-slope-heating-l11", BASELINE, 4, f"{HEAT}.ah_slope_heating.holiday"),
    ("ah-slope-cooling-updated", BASELINE, 3, f"{HEAT}.ah_slope_cooling.working_day"),
    ("vehicle-co2", CO2_ANCHOR, None, f"{CO2}.emission_factor_co2_vehicle.working_day"),
    ("traffic-rate-detailed", BASELINE, 4, f"{CO2}.traffic_rate.holiday"),
    ("daywat-modelled", BASELINE, None, f"{IRR}.daywat.monday"),
    ("daywatper-watering-day", IRRIGATION, None, f"{IRR}.daywatper.sunday"),
]

# (case id, anchor, emissions override, day-value path) -- unread: null accepted.
DAY_INACTIVE = [
    ("baset-emissions-off", BASELINE, 0, f"{HEAT}.baset_heating.holiday"),
    ("baset-cooling-l11", BASELINE, 1, f"{HEAT}.baset_cooling.working_day"),
    ("qf0-beu-j11", BASELINE, None, f"{HEAT}.qf0_beu.working_day"),
    ("popdensdaytime-l11", BASELINE, 1, f"{HEAT}.popdensdaytime.holiday"),
    ("qf0-beu-emissions-off", BASELINE, 0, f"{HEAT}.qf0_beu.working_day"),
    ("qf-a-l11", BASELINE, 1, f"{HEAT}.qf_a.holiday"),
    ("ah-min-j11", BASELINE, None, f"{HEAT}.ah_min.working_day"),
    ("ah-slope-cooling-l11", BASELINE, 1, f"{HEAT}.ah_slope_cooling.holiday"),
    ("vehicle-no-co2", BASELINE, None, f"{CO2}.emission_factor_co2_vehicle.holiday"),
    ("traffic-rate-j11", CO2_ANCHOR, None, f"{CO2}.traffic_rate.working_day"),
    ("daywat-observed", OBSERVED, None, f"{IRR}.daywat.friday"),
    ("daywatper-no-day", BASELINE, None, f"{IRR}.daywatper.sunday"),
]

# (case id, anchor, slot path) -- ``{value: null}`` in a slot, read or not.
WRAPPED_SLOTS = [
    ("hourly-active", BASELINE, _slot(f"{HEAT}.ahprof_24hr", "holiday", 5)),
    ("day-night-active", IRRIGATION, _slot(f"{HEAT}.popprof_24hr", "working_day", 1)),
    (
        "hourly-inactive",
        BASELINE,
        _slot(f"{PROPS}.snow.snow_profile_24hr", "holiday", 24),
    ),
    (
        "ten-minute-stebbs-on",
        STEBBS,
        _slot(f"{PROPS}.stebbs.profile_appliance", "working_day", 1),
    ),
    (
        "ten-minute-stebbs-off",
        BASELINE,
        _slot(f"{PROPS}.building_archetype.profile_metabolism", "holiday", 144),
    ),
]


def _day_slot(path):
    """Return the ``<day>.<slot>`` tail of a slot path."""
    return ".".join(path.split(".")[-2:])


def _short(path):
    return path.removeprefix(f"{PROPS}.")


@pytest.mark.parametrize(
    ("anchor", "emissions", "path"),
    [case[1:] for case in HOURLY_ACTIVE],
    ids=[case[0] for case in HOURLY_ACTIVE],
)
def test_active_hourly_slot_rejects_null(anchors, anchor, emissions, path):
    with pytest.raises(ValueError, match=f"{_short(path)} are null"):
        SUEWSConfig.from_dict(_build(anchors, anchor, path, None, emissions))


@pytest.mark.parametrize(
    ("anchor", "emissions", "path"),
    [case[1:] for case in HOURLY_INACTIVE],
    ids=[case[0] for case in HOURLY_INACTIVE],
)
def test_inactive_hourly_slot_accepts_null(anchors, anchor, emissions, path):
    config = SUEWSConfig.from_dict(_build(anchors, anchor, path, None, emissions))
    assert isinstance(config, SUEWSConfig)


@pytest.mark.parametrize(
    ("anchor", "emissions", "path"),
    [case[1:] for case in DAY_ACTIVE],
    ids=[case[0] for case in DAY_ACTIVE],
)
def test_read_day_value_rejects_null(anchors, anchor, emissions, path):
    with pytest.raises(
        ValueError, match=f"{_short(path)} (is null but|needs a number)"
    ):
        SUEWSConfig.from_dict(_build(anchors, anchor, path, None, emissions))


@pytest.mark.parametrize(
    ("anchor", "emissions", "path"),
    [case[1:] for case in DAY_INACTIVE],
    ids=[case[0] for case in DAY_INACTIVE],
)
def test_unread_day_value_accepts_null(anchors, anchor, emissions, path):
    config = SUEWSConfig.from_dict(_build(anchors, anchor, path, None, emissions))
    assert isinstance(config, SUEWSConfig)


@pytest.mark.parametrize(
    ("anchor", "path"),
    [case[1:] for case in WRAPPED_SLOTS],
    ids=[case[0] for case in WRAPPED_SLOTS],
)
def test_wrapped_null_slot_is_attributed(anchors, anchor, path):
    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(_build(anchors, anchor, path, WRAPPED_NULL))
    message = str(excinfo.value)
    assert "schema drift" not in message
    assert f"{_day_slot(path)} must be a" in message


def test_from_yaml_rejects_null_slot_and_day_value(anchors, tmp_path):
    wuprofa_path = {case[0]: case[3] for case in HOURLY_ACTIVE}["wuprofa"]
    for path, fragment in (
        (wuprofa_path, f"{_short(wuprofa_path)} are null"),
        (DAY_ACTIVE[4][3], f"{_short(DAY_ACTIVE[4][3])} needs a number"),
    ):
        data = _build(anchors, IRRIGATION, path, None)
        path_yaml = tmp_path / "config.yml"
        path_yaml.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
        with pytest.raises(ValueError, match=fragment):
            SUEWSConfig.from_yaml(str(path_yaml))


def test_live_edit_rejected_by_engine_handoff(anchors):
    """Nulling a read value after construction cannot reach the engine."""
    config = SUEWSConfig.from_dict(copy.deepcopy(anchors[IRRIGATION]))
    config.sites[0].properties.irrigation.wuprofa_24hr.working_day["3"] = None
    with pytest.raises(ValueError, match=r"irrigation\.wuprofa_24hr\.working_day\.3"):
        config.validate_for_engine()

    config = SUEWSConfig.from_dict(copy.deepcopy(anchors[BASELINE]))
    config.sites[0].properties.anthropogenic_emissions.heat.qf_b.holiday = None
    with pytest.raises(
        ValueError, match=r"anthropogenic_emissions\.heat\.qf_b\.holiday"
    ):
        config.validate_for_engine()


@pytest.mark.parametrize(
    ("anchor", "emissions", "accepted"),
    [(BASELINE, None, True), (CO2_ANCHOR, None, True), (BASELINE, 4, False)],
    ids=["emissions-2", "emissions-12", "emissions-4"],
)
def test_fully_nulled_traffic_profile_follows_units_digit(
    anchors, anchor, emissions, accepted
):
    """The science fixes null every traffic slot under units digit 1-3; it reloads there."""
    data = copy.deepcopy(anchors[anchor])
    if emissions is not None:
        data["model"]["physics"]["emissions"] = {"value": emissions}
        respell_options(data)
    profile = data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"][
        "profile_traffic_24hr"
    ]
    for day in ("working_day", "holiday"):
        profile[day] = dict.fromkeys(profile[day])
    if accepted:
        SUEWSConfig.from_dict(data)
    else:
        with pytest.raises(
            ValueError,
            match=r"properties\.anthropogenic_emissions\.co2\.profile_traffic_24hr\.working_day\.1,",
        ):
            SUEWSConfig.from_dict(data)


def test_live_traffic_edit_rejected_by_engine_handoff(anchors):
    """A traffic slot nulled after construction under a detailed method cannot reach the engine."""
    data = copy.deepcopy(anchors[BASELINE])
    data["model"]["physics"]["emissions"] = {"heat": "L11", "co2": {"anthropogenic": "detailed"}}
    config = SUEWSConfig.from_dict(data)
    config.sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr.holiday[
        "5"
    ] = None
    with pytest.raises(ValueError, match=r"profile_traffic_24hr\.holiday\.5"):
        config.validate_for_engine()


@pytest.mark.parametrize(
    "value", [WRAPPED_NULL, [1.0], "1.0", True], ids=["mapping", "list", "str", "bool"]
)
def test_live_non_numeric_slot_rejected_by_engine_handoff(anchors, value):
    """A slot edited in place to a non-number cannot reach the engine, active or not."""
    data = copy.deepcopy(anchors[BASELINE])
    data["model"]["physics"]["emissions"] = {"value": "observed"}
    for anchor_data in (anchors[BASELINE], data):
        config = SUEWSConfig.from_dict(copy.deepcopy(anchor_data))
        config.sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr.working_day[
            "1"
        ] = copy.deepcopy(value)
        with pytest.raises(
            ValueError,
            match=r"anthropogenic_emissions\.heat\.ahprof_24hr\.working_day\.1 \(",
        ):
            config.validate_for_engine()


def test_anchors_still_load(anchors):
    """Every anchor supplies the values its schemes read."""
    for data in anchors.values():
        SUEWSConfig.from_dict(copy.deepcopy(data)).validate_for_engine()
