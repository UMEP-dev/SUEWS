"""Values without a default that a run reads: report, loader and engine handoff.

The numbered cases are the examples of the issue that states the rules.
"""

import copy
import re

from edited_sample import sample_with
import pytest

from supy import validate_config
from supy._check import check_state
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.site import LandCover
from supy.data_model.validation.catalogue.required_input_rules import (
    REQUIRED_INPUT_RULES,
)
from supy.data_model.validation.model_judge import judge_model
from supy.data_model.validation.required_fields import (
    CONDUCTANCE_REQUIRED,
    LAND_COVER_SURFACES,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
WATER_DRAIN = f"{SITE}.land_cover.water.storage_drain_params"
GRASS_DRAIN = f"{SITE}.land_cover.grass.storage_drain_params"
METABOLISM = f"{SITE}.anthropogenic_emissions.co2.emission_heat_metabolism_min"
#: Emissions that use the heat of human metabolism whatever the storage heat.
DETAILED = {
    "model.physics.emissions": {"heat": "J11", "co2": {"anthropogenic": "detailed"}}
}
SOIL = ("soil_depth", "soil_store_capacity", "saturated_hydraulic_conductivity")
LAI = (
    "lai_max",
    "lai_min",
    "base_temperature",
    "base_temperature_senescence",
    "gdd_base",
    "sdd_base",
)
BARE_SITE = {
    "lat": 51.5,
    "lng": -0.1,
    "alt": 40.0,
    "timezone": 0,
    "surfacearea": 100.0,
    "z": 40.0,
    "z0m_in": 1.0,
    "zdm_in": 5.0,
    "pipecapacity": 100.0,
    "runofftowater": 0.1,
}

QUIET = {
    "1 not read": {
        f"{WATER_DRAIN}.store_cap": None,
        f"{WATER_DRAIN}.store_max": None,
        f"{GRASS_DRAIN}.drain_eq.value": 3,
        f"{GRASS_DRAIN}.store_cap": None,
        f"{GRASS_DRAIN}.store_max": None,
    },
    "2 store_max stands in": {
        f"{GRASS_DRAIN}.drain_eq.value": 1,
        f"{GRASS_DRAIN}.store_max.value": 2.0,
        f"{GRASS_DRAIN}.store_cap": ...,
    },
    "growing-season totals": {
        f"{SITE}.land_cover.grass.lai.gdd_full": None,
        f"{SITE}.land_cover.grass.lai.sdd_full": {"value": None},
        f"{SITE}.land_cover.dectr.lai.gdd_full": ...,
        f"{SITE}.land_cover.dectr.lai.sdd_full": ...,
    },
    "heat of human metabolism without detail, CO2 and EHC": {
        METABOLISM: None,
        f"{SITE}.anthropogenic_emissions.co2.emission_heat_metabolism_max": ...,
        f"{SITE}.anthropogenic_emissions.co2.profile_human_activity_24hr": None,
        f"{SITE}.anthropogenic_emissions.co2.profile_traffic_24hr": {
            "working_day": {},
            "holiday": None,
        },
    },
    "8 other schemes": {
        "model.physics.leaf_area_index": "observed",
        "model.physics.frontal_area_index": "modelled",
        "model.physics.storage_heat": "observed",
        "model.physics.emissions": "observed",
        f"{SITE}.land_cover.dectr.fai_deciduous_tree": None,
        f"{SITE}.land_cover.grass.lai.base_temperature": None,
        f"{SITE}.land_cover.water.ohm_coef": None,
        METABOLISM: None,
    },
}

# edits, rule, field, and whether loading refuses it too
REFUSED = {
    "3 building height": (
        {f"{SITE}.land_cover.bldgs.bldgh": None},
        "surface_inputs_present",
        f"{SITE}.land_cover.bldgs.bldgh",
        True,
    ),
    "4 conductance block": (
        {f"{SITE}.conductance": ...},
        "conductance_parameters_present",
        f"{SITE}.conductance",
        True,
    ),
    "5 OHM coefficient": (
        {f"{SITE}.land_cover.water.ohm_coef.summer_dry.a1": ...},
        "ohm_coefficients_present",
        f"{SITE}.land_cover.water.ohm_coef.summer_dry.a1",
        False,
    ),
    "6 storage capacity": (
        {
            f"{GRASS_DRAIN}.drain_eq.value": 1,
            f"{GRASS_DRAIN}.store_cap": ...,
            f"{GRASS_DRAIN}.store_max": ...,
        },
        "storage_capacity_present",
        f"{GRASS_DRAIN}.store_cap",
        False,
    ),
    "7 emissions parameter": (
        {**DETAILED, METABOLISM: ...},
        "co2_parameters_present",
        METABOLISM,
        False,
    ),
    "7 emissions parameter with EHC": (
        {"model.physics.storage_heat": "ehc", METABOLISM: None},
        "co2_parameters_present",
        METABOLISM,
        True,
    ),
    "an OHM coefficient set to null": (
        {f"{SITE}.land_cover.water.ohm_coef.summer_dry.a1": None},
        "ohm_coefficients_present",
        f"{SITE}.land_cover.water.ohm_coef.summer_dry.a1",
        True,
    ),
    "a whole OHM block": (
        {f"{SITE}.land_cover.water.ohm_coef": ...},
        "ohm_coefficients_present",
        f"{SITE}.land_cover.water.ohm_coef",
        False,
    ),
    "all of the lai values": (
        {f"{SITE}.land_cover.grass.lai.{field}": ... for field in LAI},
        "surface_inputs_present",
        f"{SITE}.land_cover.grass.lai",
        True,
    ),
    "a storage capacity set to null": (
        {
            f"{GRASS_DRAIN}.drain_eq.value": 1,
            f"{GRASS_DRAIN}.store_cap": None,
            f"{GRASS_DRAIN}.store_max": None,
        },
        "storage_capacity_present",
        f"{GRASS_DRAIN}.store_cap",
        False,
    ),
    "a building's capacity under EHC with SPARTACUS": (
        {
            "model.physics.storage_heat": "ehc",
            "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
            f"{SITE}.land_cover.bldgs.storage_drain_params.drain_eq.value": 1,
            f"{SITE}.land_cover.bldgs.storage_drain_params.store_cap": ...,
            f"{SITE}.land_cover.bldgs.storage_drain_params.store_max": ...,
        },
        "storage_capacity_present",
        f"{SITE}.land_cover.bldgs.storage_drain_params.store_cap",
        False,
    ),
}


COVER = f"{SITE}.land_cover"
FRONTAL_AREA_RULE = "rsl_building_frontal_area"
CO2 = f"{SITE}.anthropogenic_emissions.co2"
NULL = {"value": None}
EHC_SPARTACUS = {
    "model.physics.storage_heat": "ehc",
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
}


def _capacity(surface, equation, store_cap, store_max):
    """Return the edits that give *surface* a drainage equation and its capacities.

    Water does not drain and has no field for the equation.
    """
    block = f"{COVER}.{surface}.storage_drain_params"
    drains = {} if surface == "water" else {f"{block}.drain_eq": {"value": equation}}
    return {
        **drains,
        f"{block}.store_cap": store_cap,
        f"{block}.store_max": store_max,
    }


def _fields(block, names):
    return [f"{block}.{name}" for name in names]


# Written from the issue alone, by an agent that had not seen the code. The edits, then
# what each rule names; whatever else is wrong stays with other checks.
COUNTER_EXAMPLES = {
    "three spellings of missing": (
        {
            f"{COVER}.paved.soil_depth": ...,
            f"{COVER}.bldgs.soil_store_capacity": None,
            f"{COVER}.bldgs.faibldg": NULL,
            f"{COVER}.grass.saturated_hydraulic_conductivity": NULL,
        },
        {
            "surface_inputs_present": [
                f"{COVER}.paved.soil_depth",
                f"{COVER}.bldgs.soil_store_capacity",
                f"{COVER}.grass.saturated_hydraulic_conductivity",
            ],
            # It asks for the value too, and is judged first.
            FRONTAL_AREA_RULE: [f"{COVER}.bldgs.faibldg"],
        },
    ),
    "surfaces without an area, and water": (
        {
            f"{COVER}.evetr.soil_depth": None,
            f"{COVER}.evetr.height_evergreen_tree": None,
            f"{COVER}.evetr.fai_evergreen_tree": None,
            f"{COVER}.evetr.lai.lai_max": None,
            f"{COVER}.evetr.lai.base_temperature": NULL,
            f"{COVER}.bsoil.soil_store_capacity": None,
            f"{COVER}.water.soil_depth": None,
            f"{COVER}.water.saturated_hydraulic_conductivity": None,
            f"{WATER_DRAIN}.drain_coef_1": None,
        },
        {},
    ),
    "one lai block missing and one in part": (
        {
            f"{COVER}.dectr.lai": ...,
            f"{COVER}.grass.lai.base_temperature": None,
            f"{COVER}.grass.lai.base_temperature_senescence": NULL,
        },
        {
            "surface_inputs_present": [
                f"{COVER}.dectr.lai",
                *_fields(f"{COVER}.grass.lai", LAI[2:4]),
            ]
        },
    ),
    "observed leaf area reads the limits only": (
        {
            "model.physics.leaf_area_index": "observed",
            **dict.fromkeys(_fields(f"{COVER}.dectr.lai", LAI[2:])),
            f"{COVER}.grass.lai.lai_max": NULL,
        },
        {"surface_inputs_present": [f"{COVER}.grass.lai.lai_max"]},
    ),
    "modelled frontal area still reads the heights": (
        {
            "model.physics.frontal_area_index": "modelled",
            f"{COVER}.bldgs.faibldg": None,
            f"{COVER}.dectr.fai_deciduous_tree": NULL,
            f"{COVER}.bldgs.bldgh": NULL,
            f"{COVER}.dectr.height_deciduous_tree": ...,
        },
        {
            "surface_inputs_present": [
                f"{COVER}.bldgs.bldgh",
                f"{COVER}.dectr.height_deciduous_tree",
            ]
        },
    ),
    "conductance values missing beside a bad one": (
        {
            f"{SITE}.conductance.g_max.value": "abc",
            f"{SITE}.conductance.g_k": None,
            f"{SITE}.conductance.g_t": NULL,
            f"{SITE}.conductance.kmax": ...,
        },
        {
            "conductance_parameters_present": _fields(
                f"{SITE}.conductance", ("g_k", "g_t", "kmax")
            )
        },
    ),
    "conductance set to null": ({f"{SITE}.conductance": None}, {}),
    "a coefficient, a season and a block": (
        {
            f"{COVER}.water.ohm_coef.winter_wet.a3": NULL,
            f"{COVER}.paved.ohm_coef.summer_dry": ...,
            f"{COVER}.grass.ohm_coef.winter_wet": ...,
            **{
                f"{COVER}.grass.ohm_coef.{season}.{term}": None
                for season in ("summer_dry", "summer_wet", "winter_dry")
                for term in ("a1", "a2", "a3")
            },
        },
        {
            "ohm_coefficients_present": [
                f"{COVER}.water.ohm_coef.winter_wet.a3",
                f"{COVER}.grass.ohm_coef",
                *_fields(f"{COVER}.paved.ohm_coef.summer_dry", ("a1", "a2", "a3")),
            ]
        },
    ),
    "a land cover without area needs no coefficients": (
        {
            f"{COVER}.evetr.sfr": 0.0,
            f"{COVER}.evetr.ohm_coef.winter_wet.a3": NULL,
            f"{COVER}.evetr.ohm_threshold_summer_winter": NULL,
            f"{COVER}.bsoil.sfr": 0.0,
            f"{COVER}.bsoil.ohm_coef": ...,
        },
        {},
    ),
    "stebbs reads no coefficients of buildings": (
        {
            "model.physics.storage_heat": "stebbs",
            f"{COVER}.bldgs.ohm_coef": None,
            f"{COVER}.water.ohm_coef.winter_dry.a2": None,
        },
        {"ohm_coefficients_present": [f"{COVER}.water.ohm_coef.winter_dry.a2"]},
    ),
    "dyohm_building reads those of buildings": (
        {
            "model.physics.storage_heat": "dyohm_building",
            f"{COVER}.bldgs.ohm_coef": ...,
        },
        {"ohm_coefficients_present": [f"{COVER}.bldgs.ohm_coef"]},
    ),
    "missing beside bad values": (
        {
            f"{COVER}.paved.ohm_coef.summer_dry.a1.value": "abc",
            f"{COVER}.paved.ohm_coef.summer_dry.a2": None,
            **_capacity("grass", 1, {"value": float("nan")}, None),
        },
        {"ohm_coefficients_present": [f"{COVER}.paved.ohm_coef.summer_dry.a2"]},
    ),
    "either capacity is enough": (
        {
            **_capacity("paved", 1, NULL, {"value": 0.5}),
            **_capacity("bldgs", 1, {"value": 0.5}, None),
            **_capacity("bsoil", 1, None, None),
        },
        {},
    ),
    "the stand-in is missing too": (
        {
            **_capacity("paved", 1, None, NULL),
            **_capacity("dectr", 1, ..., None),
            **_capacity("grass", 2, None, None),
        },
        {
            "storage_capacity_present": [
                f"{COVER}.paved.storage_drain_params.store_cap",
                f"{COVER}.dectr.storage_drain_params.store_cap",
            ]
        },
    ),
    "EHC with SPARTACUS": (
        {
            **EHC_SPARTACUS,
            **_capacity("bldgs", 3, None, None),
            **_capacity("paved", 3, None, None),
            f"{COVER}.water.ohm_coef": None,
        },
        {},
    ),
    **{
        f"SPARTACUS with {method}": (
            {
                **EHC_SPARTACUS,
                "model.physics.storage_heat": method,
                **_capacity("bldgs", 3, None, None),
            },
            {},
        )
        for method in ("ohm", "dyohm", "dyohm_building", "stebbs")
    },
    "EHC without SPARTACUS": (
        {
            "model.physics.storage_heat": "ehc",
            **_capacity("bldgs", 3, None, NULL),
            f"{COVER}.paved.ohm_coef": ...,
        },
        {},
    ),
    "no drainage equation": (
        {
            **EHC_SPARTACUS,
            **_capacity("bldgs", None, None, None),
            f"{COVER}.grass.storage_drain_params": ...,
        },
        {},
    ),
    "both bounds of metabolic heat": (
        {
            **DETAILED,
            f"{CO2}.emission_heat_metabolism_max": NULL,
            METABOLISM: ...,
        },
        {"co2_parameters_present": [METABOLISM, f"{CO2}.emission_heat_metabolism_max"]},
    ),
    "only the point source": (
        {
            "model.physics.storage_heat": "ehc",
            CO2: {"emission_co2_point_source": {"value": 0.0}},
        },
        {
            "anthropogenic_heat_inputs_present": [
                f"{CO2}.profile_human_activity_24hr"
            ],
            "co2_parameters_present": [
                METABOLISM,
                f"{CO2}.emission_heat_metabolism_max",
            ],
        },
    ),
    "blocks of a wrong type": (
        {f"{COVER}.water.ohm_coef": "0.5", f"{COVER}.grass.lai": [1.0, 2.0]},
        {},
    ),
}
#: Examples that nothing refuses.
VALID = {
    "a land cover without area needs no coefficients",
    "surfaces without an area, and water",
    "either capacity is enough",
    "EHC with SPARTACUS",
    "EHC without SPARTACUS",
}


def _errors(data, **options):
    """Return the rule and the path of each error, as the user reads them."""
    report = validate_config(copy.deepcopy(data), forcing="off", **options)
    return [(issue.rule_id, issue.yaml_path) for issue in report.errors]


@pytest.mark.parametrize("edits", QUIET.values(), ids=QUIET)
def test_a_value_nothing_reads_may_be_missing(edits):
    data = sample_with(edits)
    assert _errors(data) == []
    SUEWSConfig.from_dict(copy.deepcopy(data)).validate_for_engine()


@pytest.mark.parametrize(
    ("edits", "rule", "path", "on_loading"), REFUSED.values(), ids=REFUSED
)
def test_a_missing_value_is_one_error_on_every_route(edits, rule, path, on_loading):
    data = sample_with(edits)
    assert _errors(data) == [(rule, path)]
    field = path.removeprefix(f"{SITE}.")
    if on_loading:
        with pytest.raises(ValueError, match=re.escape(f"{field} needs")):
            SUEWSConfig.from_dict(copy.deepcopy(data))
        return
    config = SUEWSConfig.from_dict(copy.deepcopy(data))
    # Loading says how much a run still needs.
    assert any(
        f"a run needs 1 more value(s): {path}" in text
        for text in config._validation_summary["detailed_messages"]
    )
    with pytest.raises(ValueError, match=re.escape(f"{field} needs")):
        config.validate_for_engine()


@pytest.mark.parametrize(
    "surface", ["paved", "bldgs", "evetr", "dectr", "grass", "bsoil"]
)
def test_a_surface_with_an_area_needs_its_soil(surface):
    cover = f"{SITE}.land_cover.{surface}"
    removed = {f"{cover}.{field}": ... for field in SOIL}
    reported = {path for _, path in _errors(sample_with(removed))}
    active = sample_with({})["sites"][0]["properties"]["land_cover"][surface]["sfr"]
    assert reported == (set(removed) if active["value"] else set())


SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
WITHOUT_LEAVES = ("paved", "bldgs", "bsoil", "water")


def _covered_by(shares):
    """Return the edits that give the site these area fractions, and 0 elsewhere."""
    return {
        f"{SITE}.land_cover.{surface}.sfr": shares.get(surface, 0.0)
        for surface in SURFACES
    }


@pytest.mark.parametrize("written", [..., None, {"value": None}])
@pytest.mark.parametrize("surface", SURFACES)
def test_the_fraction_of_every_surface_is_asked_for(surface, written):
    """An absent surface says 0: no fraction is assumed for one that is left out."""
    path = f"{SITE}.land_cover.{surface}.sfr"
    data = sample_with({path: written})
    assert ("surface_inputs_present", path) in _errors(data)
    # The sum is not judged as well: it would blame the fractions that are given.
    assert not [rule for rule, _ in _errors(data) if rule == "land_cover"]
    with pytest.raises(ValueError, match=f"land_cover.{surface}.sfr"):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize("written", [..., None])
@pytest.mark.parametrize(
    ("surface", "field"),
    [
        *((surface, "emis") for surface in SURFACES),
        *((surface, "alb") for surface in WITHOUT_LEAVES),
        ("water", "state_limit"),
    ],
)
def test_a_surface_with_an_area_needs_what_describes_it(surface, field, written):
    path = f"{SITE}.land_cover.{surface}.{field}"
    half = {surface: 0.5, "grass" if surface != "grass" else "paved": 0.5}
    data = sample_with({**_covered_by(half), path: written})
    assert ("surface_inputs_present", path) in _errors(data)
    with pytest.raises(ValueError, match=f"land_cover.{surface}.{field}"):
        SUEWSConfig.from_dict(data)

    # The same gap is no fault where the surface has no area.
    elsewhere = _covered_by({"grass" if surface != "grass" else "paved": 1.0})
    asked = {place for _, place in _errors(sample_with({**elsewhere, path: ...}))}
    assert path not in asked


PLANTS = ("evetr", "dectr", "grass")
#: What describes the vegetation, and whether only modelled leaf area reads it.
OF_PLANTS = [
    *(
        (surface, field, False)
        for surface in PLANTS
        for field in ("alb_min", "alb_max", "max_conductance", "lai.lai_min")
    ),
    *(
        (surface, field, True)
        for surface in PLANTS
        for field in ("lai.gdd_base", "lai.sdd_base")
    ),
    *(
        ("dectr", field, False)
        for field in (
            "porosity_min_deciduous",
            "porosity_max_deciduous",
            "capacity_min_deciduous",
            "capacity_max_deciduous",
        )
    ),
]


@pytest.mark.parametrize(("surface", "field", "modelled_only"), OF_PLANTS)
def test_vegetation_with_an_area_needs_what_describes_it(surface, field, modelled_only):
    path = f"{SITE}.land_cover.{surface}.{field}"
    present = _covered_by({surface: 0.5, "paved": 0.5})
    for written in (..., None):
        data = sample_with({**present, path: written})
        assert ("surface_inputs_present", path) in _errors(data)
        with pytest.raises(ValueError, match=f"land_cover.{surface}.{field}"):
            SUEWSConfig.from_dict(data)

    observed = {**present, "model.physics.leaf_area_index": "observed", path: ...}
    asked = {place for _, place in _errors(sample_with(observed))}
    assert (path not in asked) is modelled_only


@pytest.mark.parametrize("missing", [..., {"value": None}], ids=["omitted", "null"])
def test_a_site_without_plants_need_not_describe_them(missing):
    data = sample_with({
        **_covered_by({"paved": 1.0}),
        **{f"{SITE}.land_cover.{s}.{field}": missing for s, field, _ in OF_PLANTS},
        **{f"sites[0].initial_states.{s}.alb_id": ... for s, _, _ in OF_PLANTS},
    })
    assert _errors(data) == []
    config = SUEWSConfig.from_dict(data)
    config.validate_for_engine()
    table = config.to_df_state()
    for column in ("laimin", "gdd_base", "sdd_base"):
        assert table[column].dtypes.eq(float).all(), column
    trees = SUEWSConfig.from_df_state(table)
    trees = trees.sites[0].properties.land_cover.dectr
    assert trees.alb_min is trees.max_conductance is trees.lai.lai_min is None
    assert trees.porosity_min_deciduous is trees.capacity_max_deciduous is None


@pytest.mark.parametrize("field", ["emis", "alb"])
def test_the_ground_between_buildings_is_taken_to_be_paved(field):
    """The model reads these values of ``paved`` wherever there are buildings."""
    path = f"{SITE}.land_cover.paved.{field}"
    data = sample_with({**_covered_by({"bldgs": 0.4, "grass": 0.6}), path: ...})
    assert ("surface_inputs_present", path) in _errors(data)


def _heat_from(method, anthropogenic=None, *, storage_heat="ohm"):
    """Return the options of a run by its heat method and its modelled CO2."""
    emissions = {"heat": method}
    if anthropogenic:
        emissions["co2"] = {"anthropogenic": anthropogenic}
        if anthropogenic == "qf_linked":
            emissions["co2"]["biogenic"] = "rectangular"
    return {
        "model.physics.emissions": emissions,
        "model.physics.storage_heat": storage_heat,
    }


PER_PERSON = {"qf_a", "qf_b", "qf_c", "baset_cooling"}
PER_AREA = {"ah_min", "ah_slope_heating"}
COOLED = PER_AREA | {"ah_slope_cooling", "baset_cooling"}
PEOPLE = {"popdensdaytime", "popdensnighttime"}
OF_PEOPLE = PEOPLE | {"qf0_beu", "popprof_24hr", "profile_human_activity_24hr"}
TRAFFIC = {"traffic_rate", "profile_traffic_24hr"}
VEHICLES = {"emission_factor_co2_vehicle"}
#: The options of a run, and what it needs of the heat, population and traffic.
#: All that model heat need baset_heating too.
HEAT_NEEDS = {
    "observed": (_heat_from("observed"), set()),
    "observed, EHC": (_heat_from("observed", storage_heat="ehc"), {"qf0_beu"}),
    "STEBBS": (_heat_from("stebbs", storage_heat="stebbs"), set()),
    "L11": (_heat_from("L11"), PER_AREA | {"ahprof_24hr"}),
    "L11, EHC": (
        _heat_from("L11", storage_heat="ehc"),
        PER_AREA | OF_PEOPLE | {"ahprof_24hr"},
    ),
    "J11": (_heat_from("J11"), PER_PERSON | PEOPLE | {"ahprof_24hr"}),
    "L11_UPDATED": (_heat_from("L11_UPDATED"), COOLED | {"ahprof_24hr"}),
    "L11, detailed": (
        _heat_from("L11", "detailed"),
        PER_AREA | OF_PEOPLE | TRAFFIC,
    ),
    "J11, detailed": (
        _heat_from("J11", "detailed"),
        PER_PERSON | OF_PEOPLE | TRAFFIC,
    ),
    "L11_UPDATED, CO2": (
        _heat_from("L11_UPDATED", "qf_linked"),
        COOLED | OF_PEOPLE | VEHICLES | {"ahprof_24hr"},
    ),
    "J11, CO2": (
        _heat_from("J11", "qf_linked"),
        PER_PERSON | OF_PEOPLE | VEHICLES | {"ahprof_24hr"},
    ),
}
HEAT_BLOCK = f"{SITE}.anthropogenic_emissions.heat"
ONE_VALUE = {"popdensnighttime": 1.0}


def _asked_of_emissions(data):
    """Return the paths below the emissions that the rule reports."""
    return {
        path.removeprefix(f"{SITE}.anthropogenic_emissions.")
        for rule, path in _errors(data)
        if rule == "anthropogenic_heat_inputs_present"
    }


@pytest.mark.parametrize(("options", "needed"), HEAT_NEEDS.values(), ids=HEAT_NEEDS)
def test_a_run_needs_the_heat_and_traffic_values_that_it_uses(options, needed):
    if options["model.physics.emissions"]["heat"] not in {"observed", "stebbs"}:
        needed = {*needed, "baset_heating"}
    # One value is left, so that each of the others is named.
    asked = _asked_of_emissions(sample_with({**options, HEAT_BLOCK: ONE_VALUE, CO2: {}}))
    assert {path.partition(".")[2] for path in asked} == needed - set(ONE_VALUE)
    alone = _asked_of_emissions(
        sample_with({**options, f"{HEAT_BLOCK}.popdensnighttime": ...})
    )
    assert alone == {f"heat.{field}" for field in needed & set(ONE_VALUE)}


BY_DAY = "baset_heating"
WAYS_TO_LEAVE_OUT = [..., None, {"value": None}]


@pytest.mark.parametrize(
    ("path", "written"),
    [
        *(
            (path, written)
            for path in (
                f"{HEAT_BLOCK}.{BY_DAY}.holiday",
                f"{HEAT_BLOCK}.popdensnighttime",
            )
            for written in WAYS_TO_LEAVE_OUT
        ),
        *(
            (path, written)
            for path in (
                f"{HEAT_BLOCK}.{BY_DAY}",
                f"{HEAT_BLOCK}.ahprof_24hr",
                f"{HEAT_BLOCK}.popprof_24hr",
                f"{CO2}.traffic_rate",
                f"{CO2}.emission_factor_co2_vehicle",
                f"{CO2}.profile_traffic_24hr",
                f"{CO2}.profile_human_activity_24hr",
            )
            for written in (*WAYS_TO_LEAVE_OUT, {})
        ),
        *((HEAT_BLOCK, written) for written in (..., None, {})),
    ],
)
def test_report_loading_and_handoff_agree_on_a_missing_emissions_value(path, written):
    """However it is left out, it is refused where it is used and nowhere else."""
    # These options read every value that the cases leave out.
    used = {
        "model.physics.emissions": {
            "heat": "J11",
            "co2": {"anthropogenic": "detailed", "biogenic": "rectangular"},
        },
        f"{CO2}.emission_co2_point_source": 0.0,
    }
    named = path.removeprefix(f"{SITE}.")
    whole = SUEWSConfig.from_dict(sample_with(used))
    whole.validate_for_engine()

    data = sample_with({**used, path: written})
    assert ("anthropogenic_heat_inputs_present", path) in _errors(data)
    with pytest.raises(ValueError, match=re.escape(f"{named} needs ")) as error:
        SUEWSConfig.from_dict(data)
    assert "schema drift" not in str(error.value)

    *way, last = named.split(".")
    holder = whole.sites[0].properties
    for step in way:
        holder = getattr(holder, step)
    setattr(holder, last, None)
    with pytest.raises(ValueError, match=re.escape(f"{named} needs ")):
        whole.validate_for_engine()

    unused = sample_with({"model.physics.emissions": "observed", path: written})
    assert not _errors(unused)
    config = SUEWSConfig.from_dict(unused)
    config.validate_for_engine()
    again = SUEWSConfig.from_df_state(config.to_df_state())
    again.validate_for_engine()
    holder = again.sites[0].properties
    for step in way:
        holder = getattr(holder, step)
    if last not in {"heat", BY_DAY, "traffic_rate", "emission_factor_co2_vehicle"}:
        assert getattr(holder, last) is None

    setattr(holder, last, None)
    again.validate_for_engine()
    again.to_df_state()


def test_the_message_names_both_options_that_read_a_value():
    """``L11`` alone does not read the population; it does with ``ehc``."""
    data = sample_with({
        "model.physics.emissions": {"heat": "L11"},
        "model.physics.storage_heat": "ehc",
        f"{HEAT_BLOCK}.popprof_24hr": None,
        f"{HEAT_BLOCK}.ah_min": None,
    })
    report = validate_config(data, forcing="off")
    message = {i.yaml_path: i.message for i in report.errors}
    method, storage = "{heat: L11}", " with model.physics.storage_heat: ehc"
    assert f"{method}{storage} reads it" in message[f"{HEAT_BLOCK}.popprof_24hr"]
    assert f"{method} reads it" in message[f"{HEAT_BLOCK}.ah_min"]


def test_the_table_check_takes_a_table_with_missing_values():
    """``check_state`` lists what it finds in a table without the CO2 values."""
    data = sample_with({"model.physics.emissions": "observed", CO2: {}})
    table = SUEWSConfig.from_dict(data).to_df_state()
    issues = check_state(table, fix=False)
    assert not [issue for issue in issues if "traf" in issue and "at index" in issue]


def test_a_file_without_emissions_loads_but_does_not_run():
    """As without a land cover: a file may be completed after it is loaded."""
    block = f"{SITE}.anthropogenic_emissions"
    data = sample_with({block: ...})
    assert ("anthropogenic_heat_inputs_present", f"{block}.heat") in _errors(data)
    config = SUEWSConfig.from_dict(data)
    with pytest.raises(ValueError, match=r"anthropogenic_emissions\.heat needs numbers"):
        config.validate_for_engine()


def test_a_missing_value_stays_missing_through_the_state_table():
    """The table holds NaN for it, and reading it back finds no number either."""
    before = LandCover()
    assert before.paved.sfr is before.paved.emis is before.water.state_limit is None
    state = before.to_df_state(1)
    # The table of a whole site has each column once, that of a block may not.
    state = state.loc[:, ~state.columns.duplicated()]
    for column in (("sfr_surf", "(0,)"), ("emis", "(0,)"), ("statelimit_surf", "(6,)")):
        assert state[column].isna().all(), column
    after = type(before).from_df_state(state, 1)
    assert after.paved.sfr is after.paved.emis is after.water.state_limit is None


@pytest.mark.parametrize("name", COUNTER_EXAMPLES)
def test_examples_written_from_the_issue(name):
    edits, expected = COUNTER_EXAMPLES[name]
    errors = _errors(sample_with(edits))
    judged = {*REQUIRED_INPUT_RULES, *expected} - {"biogenic_co2_inputs_present"}
    assert sorted(error for error in errors if error[0] in judged) == sorted(
        (rule, path) for rule, paths in expected.items() for path in paths
    )
    assert (not errors) == (name in VALID)


@pytest.mark.parametrize("written", [..., {}, {"g_max": None}])
def test_a_site_without_vegetation_needs_no_conductance(written):
    config = sample_with({
        f"{COVER}.paved.sfr.value": 0.48,
        f"{COVER}.dectr.sfr.value": 0.0,
        f"{COVER}.grass.sfr.value": 0.0,
        f"{SITE}.conductance": written,
    })
    assert _errors(config) == []
    loaded = SUEWSConfig.from_dict(config)
    loaded.validate_for_engine()
    # Plants added later need it.
    cover = loaded.sites[0].properties.land_cover
    cover.paved.sfr, cover.grass.sfr = 0.45, 0.03
    with pytest.raises(ValueError, match="conductance needs numbers for"):
        loaded.validate_for_engine()


@pytest.mark.parametrize(
    "block", [{"ref": None}, {"summer_dry": {"ref": {"desc": "survey"}}}]
)
def test_a_reference_alone_is_not_a_coefficient_set_to_null(block):
    """The file loads, as one that leaves the block out does."""
    config = SUEWSConfig.from_dict(sample_with({f"{COVER}.water.ohm_coef": block}))
    with pytest.raises(ValueError, match=r"water\.ohm_coef needs numbers for"):
        config.validate_for_engine()


def test_a_file_without_land_cover_loads_but_does_not_run():
    data = {"sites": [{"properties": BARE_SITE}]}
    assert _errors(data)
    with pytest.raises(ValueError, match="land_cover.paved.sfr needs a number"):
        SUEWSConfig.from_dict(data).validate_for_engine()


def test_each_site_is_judged_for_itself():
    data = sample_with({})
    second = copy.deepcopy(data["sites"][0])
    second.update(name="Second", gridiv=2)
    second["properties"]["conductance"]["g_t"] = None
    data["sites"].append(second)
    assert _errors(data) == [
        ("conductance_parameters_present", "sites[1].properties.conductance.g_t")
    ]


def test_a_model_built_in_python_is_judged_at_the_handoff():
    config = SUEWSConfig(sites=[{"properties": BARE_SITE}])
    land_cover = config.sites[0].properties.land_cover
    for name in LAND_COVER_SURFACES:
        getattr(land_cover, name).sfr = {"paved": 0.4, "grass": 0.6}.get(name, 0.0)
    assert {f.rule_id for f in judge_model(config, REQUIRED_INPUT_RULES)} >= {
        "surface_inputs_present",
        "conductance_parameters_present",
        "ohm_coefficients_present",
    }
    with pytest.raises(
        ValueError, match=r"land_cover\.paved\.soil_depth needs a number"
    ):
        config.validate_for_engine()
    # A state export asks only for the blocks that the input declares.
    config = SUEWSConfig(sites=[{"properties": BARE_SITE}])
    config.validate_for_engine(require_land_cover=False)


HEIGHT = f"{COVER}.bldgs.bldgh"


@pytest.mark.parametrize("go_on", [True, False], ids=["all steps", "stop on error"])
@pytest.mark.parametrize(
    "beside",
    [
        {"model.physics.storage_heat": "none_such"},
        {"model.physics.roughness_sublayer": "none_such"},
        {"model.control.zzz": [1, 2]},
    ],
    ids=["an option", "the option of the frontal area", "an unknown block"],
)
def test_beside_a_field_that_may_decide_a_null_is_an_error_and_a_gap_is_not(
    beside, go_on
):
    def named(edits):
        return {
            path
            for rule, path in _errors(
                sample_with({**edits, **beside}), continue_on_error=go_on
            )
            if rule in REQUIRED_INPUT_RULES
        }

    grass = f"{COVER}.grass.lai"
    some = {f"{grass}.lai_max": ..., f"{grass}.base_temperature": None}
    assert named({HEIGHT: ...}) == set()
    assert named({HEIGHT: None}) == {HEIGHT}
    assert named(some) == {f"{grass}.base_temperature"}
    # A block without any value is one finding, also where only some are null.
    assert named({f"{grass}.{field}": None for field in LAI} | some) == {grass}


def test_a_rule_waits_for_an_option_that_it_reads():
    null = {f"{COVER}.water.ohm_coef.summer_dry.a1": None}
    data = sample_with({**null, "model.physics.storage_heat": "none_such"})
    report = validate_config(data, forcing="off")
    assert [issue.yaml_path for issue in report.errors] == ["model.physics.storage_heat"]
    record = next(
        record
        for record in report.rule_evaluations
        if record["rule_id"] == "ohm_coefficients_present"
    )
    assert record["status"] == "blocked"


@pytest.mark.parametrize("name", ["storemax", "store_maxx"])
def test_a_capacity_under_a_wrong_name_is_not_called_missing(name):
    edits = _capacity("grass", 1, ..., ...)
    edits[f"{GRASS_DRAIN}.{name}"] = 10.0
    assert [path for _, path in _errors(sample_with(edits))] == [f"{GRASS_DRAIN}.{name}"]


def test_a_block_left_out_is_named_beside_an_unrelated_refused_field():
    block = f"{COVER}.water.ohm_coef"
    errors = _errors(sample_with({block: ..., "model.control.zzz": 1}))
    assert ("ohm_coefficients_present", block) in errors


@pytest.mark.parametrize("surface", ["grass", "water"])
def test_the_rutter_scheme_reads_the_capacity_of_every_surface(surface):
    edits = _capacity(surface, 3, None, None)
    path = f"{COVER}.{surface}.storage_drain_params.store_cap"
    assert _errors(sample_with(edits)) == []
    report = validate_config(
        sample_with({**edits, "model.physics.evapmethod": 1}), forcing="off"
    )
    (error,) = report.errors
    assert (error.rule_id, error.yaml_path) == ("storage_capacity_present", path)
    # Water has no drainage equation, and the one of grass is another.
    assert "evapmethod" in error.message
    assert "drain_eq" not in error.message


def test_a_refused_file_names_what_the_run_needs_too():
    data = sample_with({**DETAILED, HEIGHT: ..., METABOLISM: ...})
    with pytest.raises(ValueError, match="bldgh needs") as refusal:
        SUEWSConfig.from_dict(data)
    assert "emission_heat_metabolism_min needs" in str(refusal.value)


@pytest.mark.parametrize("scheme", ["variable", "most", "none_such"])
@pytest.mark.parametrize("beside", [{}, {"model.physics.storage_heat": "none_such"}])
def test_a_null_frontal_area_is_one_error_whoever_else_asks_for_it(scheme, beside):
    """The roughness sublayer check asks for it too, under the variable scheme."""
    path = f"{COVER}.bldgs.faibldg"
    edits = {path: None, "model.physics.roughness_sublayer": scheme, **beside}
    errors = _errors(sample_with(edits))
    asked_by = FRONTAL_AREA_RULE if scheme == "variable" else "surface_inputs_present"
    assert [error for error in errors if error[1] == path] == [(asked_by, path)]


LAND = f"{SITE}.land_cover"
BESIDE_A_BLOCK = {
    "null lai": (
        {f"{LAND}.grass.lai": None},
        {"grass.lai"},
    ),
    "null lai of another surface": (
        {f"{LAND}.grass.lai": None, f"{LAND}.bldgs.bldgh": None},
        {"grass.lai", "bldgs.bldgh"},
    ),
    "null lai of an absent surface": (
        {
            f"{LAND}.evetr.lai": None,
            f"{LAND}.bldgs.bldgh": None,
            f"{LAND}.paved.soil_depth": None,
        },
        {"bldgs.bldgh", "paved.soil_depth"},
    ),
    "lai of a wrong type": (
        {f"{LAND}.grass.lai": [1], f"{LAND}.bldgs.bldgh": None},
        {"bldgs.bldgh"},
    ),
    "null surface": (
        {f"{LAND}.grass": None, f"{LAND}.bldgs.bldgh": None},
        {"bldgs.bldgh"},
    ),
    "null seasons": (
        {
            f"{LAND}.paved.ohm_coef.summer_dry": None,
            f"{LAND}.water.ohm_coef.winter_wet": None,
            f"{LAND}.grass.ohm_coef.winter_wet.a1": None,
        },
        {
            "paved.ohm_coef.summer_dry",
            "water.ohm_coef.winter_wet",
            "grass.ohm_coef.winter_wet.a1",
        },
    ),
    "null drainage block": (
        {
            f"{LAND}.grass.storage_drain_params": None,
            f"{LAND}.paved.storage_drain_params.drain_eq.value": 1,
            f"{LAND}.paved.storage_drain_params.store_cap": None,
            f"{LAND}.paved.storage_drain_params.store_max": None,
        },
        {"paved.storage_drain_params.store_cap"},
    ),
}


@pytest.mark.parametrize("name", BESIDE_A_BLOCK)
def test_a_null_or_wrong_block_hides_no_other_missing_value(name):
    """Each null is one error, also beside a block that cannot be read."""
    edits, expected = BESIDE_A_BLOCK[name]
    named = [
        path.removeprefix(f"{LAND}.")
        for rule, path in _errors(sample_with(edits))
        if rule in REQUIRED_INPUT_RULES
    ]
    assert sorted(named) == sorted(expected)


def test_a_wrong_fraction_holds_back_its_own_surface_only():
    """The rule cannot say what grass needs, but it can for buildings."""
    data = sample_with({
        f"{LAND}.grass.sfr": "x",
        f"{LAND}.grass.soil_depth": None,
        f"{LAND}.bldgs.bldgh": None,
    })
    named = [path for rule, path in _errors(data) if rule == "surface_inputs_present"]
    assert named == [HEIGHT]


def test_a_drainage_block_left_out_is_one_error_under_the_rutter_scheme():
    """drainage_blocks_present names the block, so its capacity is not named."""
    data = sample_with({
        "model.physics.evapmethod": 1,
        f"{LAND}.grass.storage_drain_params": ...,
    })
    assert [rule for rule, _ in _errors(data)] == ["drainage_blocks_present"]


NULLS = {
    "conductance.g_max": (),
    "land_cover.paved.soil_depth": ("snow", "land_cover.paved.sfr"),
    "land_cover.bldgs.bldgh": ("land_cover.bldgs.sfr",),
    "land_cover.dectr.fai_deciduous_tree": (
        "frontal_area_index",
        "land_cover.dectr.sfr",
    ),
    "land_cover.grass.lai.lai_max": ("land_cover.grass.sfr",),
    "land_cover.dectr.lai.base_temperature": (
        "leaf_area_index",
        "land_cover.dectr.sfr",
    ),
    "land_cover.water.ohm_coef.summer_dry.a1": (
        "storage_heat",
        "land_cover.water.sfr",
    ),
    "land_cover.grass.ohm_coef.winter_wet.a2": (
        "storage_heat",
        "land_cover.grass.sfr",
    ),
    "anthropogenic_emissions.co2.emission_heat_metabolism_min": ("emissions",),
}
OTHER_FAULTS = (
    "frontal_area_index",
    "leaf_area_index",
    "storage_heat",
    "emissions",
    "net_radiation",
    "snow",
    "land_cover.paved.sfr",
    "land_cover.bldgs.sfr",
    "land_cover.grass.sfr",
    "land_cover.dectr.sfr",
    "land_cover.water.sfr",
    "land_cover.evetr",
    "land_cover.evetr.lai",
    "land_cover.paved.ohm_coef.winter_dry",
    "land_cover.bldgs.storage_drain_params",
    "conductance.kmax",
    "irrigation",
    "lat",
)


@pytest.mark.parametrize("fault", OTHER_FAULTS)
def test_only_what_decides_whether_a_value_is_needed_can_hold_it_back(fault):
    """All nulls are errors beside any other fault, but for the values it decides."""
    option = "." not in fault and fault not in {"irrigation", "lat"}
    data = sample_with({
        **DETAILED,
        **{f"{SITE}.{path}": None for path in NULLS},
        f"model.physics.{fault}" if option else f"{SITE}.{fault}": "none_such",
    })
    named = {(path or "").removeprefix(f"{SITE}.") for _, path in _errors(data)}
    held = {path for path, deciders in NULLS.items() if fault in deciders}
    assert set(NULLS) - named == held


@pytest.mark.parametrize("given", [{"value": 0}, ...], ids=["0", "left out"])
@pytest.mark.parametrize("capacity", [None, ...], ids=["null", "left out"])
@pytest.mark.parametrize("surface", ["bldgs", "grass"])
def test_the_capacity_is_needed_without_a_drainage_equation(surface, capacity, given):
    """Rutter reads it whatever the equation, so 0 or no equation is no excuse."""
    block = f"{COVER}.{surface}.storage_drain_params"
    data = sample_with({
        "model.physics.evapmethod": 1,
        f"{block}.drain_eq": given,
        f"{block}.store_cap": capacity,
        f"{block}.store_max": capacity,
    })
    assert _errors(data) == [("storage_capacity_present", f"{block}.store_cap")]
    config = SUEWSConfig.from_dict(copy.deepcopy(data))
    with pytest.raises(ValueError, match="store_cap"):
        config.validate_for_engine()


@pytest.mark.parametrize(
    "option", ["net_radiation", "storage_heat", "evapmethod", "frontal_area_index"]
)
def test_drainage_equation_1_reads_the_capacity_beside_any_wrong_option(option):
    data = sample_with({
        f"model.physics.{option}": "none_such",
        **_capacity("bldgs", 1, None, None),
    })
    path = f"{COVER}.bldgs.storage_drain_params.store_cap"
    assert ("storage_capacity_present", path) in _errors(data)


@pytest.mark.parametrize("gap", [None, ...], ids=["null", "left out"])
@pytest.mark.parametrize(
    ("block", "wrong", "others"),
    [
        ("conductance", "g_max", CONDUCTANCE_REQUIRED),
        ("land_cover.grass.lai", "lai_max", LAI),
    ],
)
def test_a_wrong_value_in_a_block_is_not_called_missing(block, wrong, others, gap):
    """The others are named one by one: the block is not empty."""
    missing = {f"{SITE}.{block}.{name}" for name in others if name != wrong}
    data = sample_with({
        **dict.fromkeys(missing, gap),
        f"{SITE}.{block}.{wrong}": {"value": "abc"},
    })
    named = [path for rule, path in _errors(data) if rule in REQUIRED_INPUT_RULES]
    assert sorted(named) == sorted(missing)


@pytest.mark.parametrize(
    "label",
    [
        {"sites[0].gridiv": ...},
        {"sites[0].gridiv": {"value": "1"}},
        {"sites[0].gridiv": {"value": "x"}},
        {"sites[0].name": None},
    ],
    ids=["no gridiv", "gridiv as text", "wrong gridiv", "null name"],
)
def test_a_missing_value_is_one_error_however_its_site_is_labelled(label):
    data = sample_with({
        **label,
        **DETAILED,
        METABOLISM: None,
        f"{COVER}.water.ohm_coef.summer_dry.a1": None,
        **_capacity("grass", 1, None, None),
    })
    named = [path for rule, path in _errors(data) if rule in REQUIRED_INPUT_RULES]
    assert sorted(named) == sorted([
        METABOLISM,
        f"{COVER}.water.ohm_coef.summer_dry.a1",
        f"{COVER}.grass.storage_drain_params.store_cap",
    ])


@pytest.mark.parametrize("name", ["Site when dry", "London: KCL"])
def test_values_named_one_by_one_keep_the_name_of_their_site(name):
    data = sample_with({
        "sites[0].name": name,
        **{f"{SITE}.conductance.{key}": ... for key in CONDUCTANCE_REQUIRED},
        f"{SITE}.conductance.g_max": {"value": "abc"},
    })
    report = validate_config(data, forcing="off")
    messages = {i.message for i in report.errors if i.rule_id in REQUIRED_INPUT_RULES}
    reader = "the surface conductance scheme reads it"
    assert messages == {
        f"sites[0] ({name}): conductance.{key} needs a number when {reader}"
        for key in CONDUCTANCE_REQUIRED
        if key != "g_max"
    }


@pytest.mark.parametrize(
    ("surface", "edits"),
    [
        (
            "bldgs",
            {"model.physics.evapmethod": 1, "model.physics.storage_heat": "none_such"},
        ),
        (
            "bldgs",
            {"model.physics.evapmethod": 1, "model.physics.net_radiation": "none_such"},
        ),
        (
            "water",
            {
                "model.physics.evapmethod": 1,
                f"{COVER}.water.storage_drain_params.drain_coef_1": {"value": "abc"},
            },
        ),
    ],
)
def test_one_option_that_reads_the_capacity_is_enough(surface, edits):
    """A wrong value elsewhere cannot make it unnecessary."""
    data = sample_with({**_capacity(surface, 3, None, None), **edits})
    path = f"{COVER}.{surface}.storage_drain_params.store_cap"
    assert ("storage_capacity_present", path) in _errors(data)


def test_a_capacity_left_out_is_named_beside_another_wrong_entry_of_its_block():
    data = sample_with({
        **_capacity("grass", 1, ..., ...),
        f"{COVER}.grass.storage_drain_params.ref": {"desc": [1]},
    })
    path = f"{COVER}.grass.storage_drain_params.store_cap"
    assert ("storage_capacity_present", path) in _errors(data)


def test_a_null_lai_block_is_one_error_where_only_one_value_is_read():
    data = sample_with({
        "model.physics.leaf_area_index": "observed",
        f"{COVER}.grass.lai": None,
    })
    assert _errors(data) == [("surface_inputs_present", f"{COVER}.grass.lai")]


def test_a_block_with_only_a_wrong_value_nobody_asks_for_is_one_error():
    data = sample_with({f"{COVER}.grass.lai": {"gdd_full": "x"}})
    named = [path for rule, path in _errors(data) if rule == "surface_inputs_present"]
    assert named == [f"{COVER}.grass.lai"]


def test_the_message_for_a_null_season_says_what_reads_it():
    """The check of its type refuses the null too, but does not know what for."""
    path = "land_cover.paved.ohm_coef.summer_wet"
    report = validate_config(sample_with({f"{SITE}.{path}": None}), forcing="off")
    assert [issue.message for issue in report.errors] == [
        f"sites[0] (KCL): {path} needs numbers for a1, a2, a3 "
        "when model.physics.storage_heat: ohm reads it"
    ]


def test_a_value_with_only_a_ref_does_not_hide_what_is_missing_elsewhere():
    """The check of its type names it; the others are named as if it were given."""
    given = {"g_max": {"value": "abc"}, "g_k": None, "kmax": {"ref": {"desc": "x"}}}
    errors = _errors(
        sample_with({
            **DETAILED,
            f"{SITE}.conductance": given,
            f"{COVER}.bldgs.bldgh": ...,
            METABOLISM: ...,
        })
    )
    named = [path for rule, path in errors if rule in REQUIRED_INPUT_RULES]
    assert sorted(named) == sorted([
        f"{COVER}.bldgs.bldgh",
        METABOLISM,
        *(
            f"{SITE}.conductance.{key}"
            for key in CONDUCTANCE_REQUIRED
            if key not in {"g_max", "kmax"}
        ),
    ])
    refused = {path for rule, path in errors if rule == "pydantic_model"}
    assert f"{SITE}.conductance.kmax" in refused


def test_two_faults_that_a_rule_reports_at_one_path_stay_two():
    """``snow_initial_states_range`` names every value at the block around it."""
    data = sample_with({
        "model.physics.snow": "enabled",
        "sites[0].initial_states.paved.snowdens": None,
        "sites[0].initial_states.dectr.snowwater": None,
    })
    report = validate_config(data, forcing="off", mode="dev")
    named = [i for i in report.errors if i.rule_id == "snow_initial_states_range"]
    assert {i.message.partition(" (None)")[0].split()[-1] for i in named} == {
        "initial_states.paved.snowdens",
        "initial_states.dectr.snowwater",
    }


def test_a_value_with_only_a_ref_is_not_counted_as_missing():
    """The check of its type refuses it; the others of the block are named one by one."""
    block = f"{SITE}.conductance"
    errors = _errors(sample_with({block: {"kmax": {"ref": {"desc": "x"}}}}))
    rule = "conductance_parameters_present"
    assert sorted(path for name, path in errors if name == rule) == sorted(
        f"{block}.{key}" for key in CONDUCTANCE_REQUIRED if key != "kmax"
    )


def test_a_null_block_of_growth_powers_is_named_by_a_rule():
    path = f"{COVER}.dectr.lai.lai_power"
    assert _errors(sample_with({path: None})) == [("land_cover", path)]
