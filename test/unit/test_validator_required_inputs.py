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


def _errors(data):
    report = validate_config(copy.deepcopy(data), forcing="off")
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
