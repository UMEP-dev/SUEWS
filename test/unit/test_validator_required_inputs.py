"""Values without a default that a run reads: report, loader and engine handoff.

The numbered cases are the examples of the issue that states the rules.
"""

import copy
import re

from edited_sample import sample_with
import pytest

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.catalogue.required_input_rules import (
    REQUIRED_INPUT_RULES,
)
from supy.data_model.validation.model_judge import judge_model

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
WATER_DRAIN = f"{SITE}.land_cover.water.storage_drain_params"
GRASS_DRAIN = f"{SITE}.land_cover.grass.storage_drain_params"
METABOLISM = f"{SITE}.anthropogenic_emissions.co2.emission_heat_metabolism_min"
SOIL = ("soil_depth", "soil_store_capacity", "saturated_hydraulic_conductivity")
LAI = (
    "lai_max",
    "base_temperature",
    "base_temperature_senescence",
    "gdd_full",
    "sdd_full",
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
    "8 other schemes": {
        "model.physics.leaf_area_index": "observed",
        "model.physics.frontal_area_index": "modelled",
        "model.physics.storage_heat": "observed",
        "model.physics.emissions": "observed",
        f"{SITE}.land_cover.dectr.fai_deciduous_tree": None,
        f"{SITE}.land_cover.grass.lai.gdd_full": None,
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
        {METABOLISM: ...},
        "co2_parameters_present",
        METABOLISM,
        False,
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
            f"{SITE}.land_cover.bldgs.storage_drain_params.store_cap": ...,
            f"{SITE}.land_cover.bldgs.storage_drain_params.store_max": ...,
        },
        "storage_capacity_present",
        f"{SITE}.land_cover.bldgs.storage_drain_params.store_cap",
        False,
    ),
}


COVER = f"{SITE}.land_cover"
CO2 = f"{SITE}.anthropogenic_emissions.co2"
NULL = {"value": None}
EHC_SPARTACUS = {
    "model.physics.storage_heat": "ehc",
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
}


def _capacity(surface, equation, store_cap, store_max):
    """Return the edits that give *surface* a drainage equation and its capacities."""
    block = f"{COVER}.{surface}.storage_drain_params"
    return {
        f"{block}.drain_eq": {"value": equation},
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
                f"{COVER}.bldgs.faibldg",
                f"{COVER}.grass.saturated_hydraulic_conductivity",
            ]
        },
    ),
    "surfaces without an area, and water": (
        {
            f"{COVER}.evetr.soil_depth": None,
            f"{COVER}.evetr.height_evergreen_tree": None,
            f"{COVER}.evetr.fai_evergreen_tree": None,
            f"{COVER}.evetr.lai.lai_max": None,
            f"{COVER}.evetr.lai.gdd_full": NULL,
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
            f"{COVER}.grass.lai.gdd_full": None,
            f"{COVER}.grass.lai.sdd_full": ...,
        },
        {
            "surface_inputs_present": [
                f"{COVER}.dectr.lai",
                *_fields(f"{COVER}.grass.lai", LAI[1:]),
            ]
        },
    ),
    "observed leaf area reads lai_max only": (
        {
            "model.physics.leaf_area_index": "observed",
            **dict.fromkeys(_fields(f"{COVER}.dectr.lai", LAI[1:])),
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
    "a land cover without area, a season and a block": (
        {
            f"{COVER}.evetr.ohm_coef.winter_wet.a3": NULL,
            f"{COVER}.paved.ohm_coef.summer_dry": ...,
            f"{COVER}.bsoil.ohm_coef.winter_wet": ...,
            **{
                f"{COVER}.bsoil.ohm_coef.{season}.{term}": None
                for season in ("summer_dry", "summer_wet", "winter_dry")
                for term in ("a1", "a2", "a3")
            },
        },
        {
            "ohm_coefficients_present": [
                f"{COVER}.evetr.ohm_coef.winter_wet.a3",
                f"{COVER}.bsoil.ohm_coef",
                *_fields(f"{COVER}.paved.ohm_coef.summer_dry", ("a1", "a2", "a3")),
            ]
        },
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
        {"storage_capacity_present": [f"{COVER}.bldgs.storage_drain_params.store_cap"]},
    ),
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
        {f"{CO2}.emission_heat_metabolism_max": NULL, METABOLISM: ...},
        {"co2_parameters_present": [METABOLISM, f"{CO2}.emission_heat_metabolism_max"]},
    ),
    "only the point source": (
        {CO2: {"emission_co2_point_source": {"value": 0.0}}},
        {"co2_parameters_present": [METABOLISM, f"{CO2}.emission_heat_metabolism_max"]},
    ),
    "blocks of a wrong type": (
        {f"{COVER}.water.ohm_coef": "0.5", f"{COVER}.grass.lai": [1.0, 2.0]},
        {},
    ),
}
#: Examples that nothing refuses.
VALID = {
    "surfaces without an area, and water",
    "either capacity is enough",
    "EHC without SPARTACUS",
}


def _errors(data, **options):
    """Return each error's rule and path; of two rules that agree, the one judged here."""
    report = validate_config(copy.deepcopy(data), forcing="off", **options)
    return [
        (
            next(
                (rule for rule in issue.also_reported_by if rule in REQUIRED_INPUT_RULES),
                issue.rule_id,
            ),
            issue.yaml_path,
        )
        for issue in report.errors
    ]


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


@pytest.mark.parametrize("name", COUNTER_EXAMPLES)
def test_examples_written_from_the_issue(name):
    edits, expected = COUNTER_EXAMPLES[name]
    errors = _errors(sample_with(edits))
    judged = {*REQUIRED_INPUT_RULES} - {"biogenic_co2_inputs_present"}
    assert sorted(error for error in errors if error[0] in judged) == sorted(
        (rule, path) for rule, paths in expected.items() for path in paths
    )
    assert (not errors) == (name in VALID)


@pytest.mark.parametrize("written", [..., {}, {"g_max": None}])
def test_a_site_without_vegetation_needs_conductance_for_a_run_only(written):
    config = sample_with({
        f"{COVER}.paved.sfr.value": 0.48,
        f"{COVER}.dectr.sfr.value": 0.0,
        f"{COVER}.grass.sfr.value": 0.0,
        f"{SITE}.conductance": written,
    })
    assert _errors(config) == [
        ("conductance_parameters_present", f"{SITE}.conductance")
    ]
    loaded = SUEWSConfig.from_dict(config)
    loaded.validate_for_engine(require_land_cover=False)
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
    with pytest.raises(
        ValueError, match=r"land_cover\.paved\.soil_depth needs a number"
    ):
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
    some = {f"{grass}.lai_max": ..., f"{grass}.gdd_full": None}
    assert named({HEIGHT: ...}) == set()
    assert named({HEIGHT: None}) == {HEIGHT}
    assert named(some) == {f"{grass}.gdd_full"}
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


def test_a_bad_fraction_holds_back_the_rule_for_its_own_site_only():
    data = sample_with({})
    second = copy.deepcopy(data["sites"][0]) | {"gridiv": 2, "name": "second"}
    second["properties"]["land_cover"]["bldgs"]["bldgh"] = None
    data["sites"][0]["properties"]["land_cover"]["dectr"]["sfr"]["value"] = 1.7
    data["sites"].append(second)
    data["sites"][0]["properties"]["land_cover"]["bldgs"]["bldgh"] = None
    named = [path for rule, path in _errors(data) if rule == "surface_inputs_present"]
    assert named == [HEIGHT.replace("sites[0]", "sites[1]")]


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
    assert _errors(sample_with({**edits, "model.physics.evapmethod": 1})) == [
        ("storage_capacity_present", path)
    ]


def test_a_refused_file_names_what_the_run_needs_too():
    data = sample_with({HEIGHT: ..., METABOLISM: ...})
    with pytest.raises(ValueError, match="bldgh needs") as refusal:
        SUEWSConfig.from_dict(data)
    assert "emission_heat_metabolism_min needs" in str(refusal.value)


@pytest.mark.parametrize("scheme", ["variable", "most", "none_such"])
@pytest.mark.parametrize("beside", [{}, {"model.physics.storage_heat": "none_such"}])
def test_a_null_frontal_area_is_one_error_whoever_else_asks_for_it(scheme, beside):
    """``rsl_building_frontal_area`` asks for it too, under the variable scheme."""
    path = f"{COVER}.bldgs.faibldg"
    edits = {path: None, "model.physics.roughness_sublayer": scheme, **beside}
    errors = _errors(sample_with(edits))
    assert [error for error in errors if error[1] == path] == [
        ("surface_inputs_present", path)
    ]
