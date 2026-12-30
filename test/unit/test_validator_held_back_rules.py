"""A rule that reads an invalid field is held back there, and only there.

A validation run lists every problem of a configuration, so a rule has to cope with
fields that another check refuses. The rules named below are judged piece by piece,
by site, surface, day or field: a piece whose inputs are valid reports, and one that
reads an invalid field is recorded as blocked and names that field (gh#2670). A row
of the rule table holds the rule's own problem and no other, so it shows none of
this. ``test_validator_collect_all.py`` covers the routes of the command.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from typing import Any

from edited_sample import edit, sample_with
import pytest

from supy.data_model.core import SUEWSConfig
from supy.data_model.validation import validate_config
from supy.data_model.validation.catalogue.rules_core import (
    blocking_field_paths,
    normalise_field_path,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

PIECEWISE = {
    "active_scheme_nulls",
    "anthropogenic_heat_inputs_present",
    "deciduous_porosity_range",
    "drainage_blocks_present",
    "dyohm_storage_inputs",
    "geographic",
    "hourly_profile_complete",
    "irrigation_engine_inputs_present",
    "output_frequency_timestep",
    "roughness_length_order",
    "soil_depth_capacity",
    "vegetation_albedo_range",
}

Change = Callable[[dict[str, Any]], Any]


def _sample(*changes: Change) -> dict[str, Any]:
    config = sample_with({})
    for change in changes:
        change(config)
    return config


def _at(path: str) -> str:
    """Complete a path that starts at the properties of the first site."""
    whole = path.startswith(("sites[", "model.", "strict_"))
    return path if whole else f"sites[0].properties.{path}"


def _set(path: str, value: Any) -> Change:
    """Return a change that sets one field, or removes it when ``value`` is ``...``."""
    return lambda config: edit(config, {_at(path): value})


def _set_key(key: str, value: Any) -> Change:
    """Return a change that adds a field to the site under ``key``, dots and all."""

    def change(config: dict[str, Any]) -> None:
        config["sites"][0]["properties"][key] = value

    return change


def _second_site(config: dict[str, Any]) -> None:
    config["sites"].append({
        **copy.deepcopy(config["sites"][0]),
        "gridiv": 2,
        "name": "Second",
    })


def _held(field: str, *rule_ids: str) -> dict[str, list[str]]:
    """Say that these rules are held back by one invalid field."""
    return {rule_id: [field] for rule_id in rule_ids}


# Two errors that other checks report, in fields that few rules read.
UNKNOWN_SCHEME = _set("model.physics.net_radiation", "not_a_scheme")
WRONG_SUM = _set("land_cover.paved.sfr", 0.53)

PAVED = "land_cover.paved"
GRASS = "land_cover.grass"
EVERGREEN = "land_cover.evetr"
DECIDUOUS = "land_cover.dectr"
HEAT = "anthropogenic_emissions.heat"
CO2 = "anthropogenic_emissions.co2"
WATER = "irrigation"
LAYERS = "land_cover.bldgs.thermal_layers"
NO_DRAINAGE = _set(f"{PAVED}.storage_drain_params", ...)
DRAINAGE = ("drainage_blocks_present", f"{PAVED}.storage_drain_params")
NO_ROOF_DRAINAGE = _set("land_cover.bldgs.storage_drain_params", ...)
ROOF_DRAINAGE = ("drainage_blocks_present", "land_cover.bldgs.storage_drain_params")
BAD_FRACTION = _set(f"{PAVED}.sfr", "bad")
LARGE_FRACTION = _set(f"{PAVED}.sfr", 1.2)
READ_THE_FRACTION = _held(
    f"{PAVED}.sfr", "drainage_blocks_present", "soil_depth_capacity"
)
NO_CAPACITY = (_set(f"{PAVED}.soil_depth", 0), _set(f"{PAVED}.soil_store_capacity", 10))
NULL_MONDAY = _set(f"{WATER}.daywat.monday", None)
BAD_MONDAY = _set(f"{WATER}.daywat.monday", "bad")
WATER_ON_TUESDAY = _set(f"{WATER}.daywat.tuesday", 1)
OBSERVED_WATER = _set("model.physics.water_use", "observed")
OHM = _set("model.physics.storage_heat", "ohm")
DYOHM = _set("model.physics.storage_heat", "dyohm")
BIOGENIC = _set(
    "model.physics.emissions",
    {
        "heat": "J11",
        "co2": {"anthropogenic": "detailed", "biogenic": "bellucco_general"},
    },
)
ALL_COEFFICIENTS = [
    _set(f"{surface}.{coefficient}_bio_co2", 0.03)
    for surface in (EVERGREEN, DECIDUOUS, GRASS)
    for coefficient in ("alpha", "beta", "theta")
]
SHORT_HEAT_PROFILE = _set(f"{HEAT}.ahprof_24hr.working_day.23", ...)

# What is wrong; the errors of the rules above, each with its path; and which of them
# are held back, each with the invalid fields that it names.
CASES: dict[
    str, tuple[tuple[Change, ...], list[tuple[str, str]], dict[str, list[str]]]
] = {
    # An error elsewhere holds nothing back.
    "an unknown scheme": (
        (UNKNOWN_SCHEME, NO_DRAINAGE, NULL_MONDAY),
        [DRAINAGE, ("active_scheme_nulls", f"{WATER}.daywat.monday")],
        {},
    ),
    "a wrong sum of fractions": (
        (WRONG_SUM, NO_DRAINAGE, NULL_MONDAY),
        [DRAINAGE, ("active_scheme_nulls", f"{WATER}.daywat.monday")],
        {},
    ),
    "a wrong value beside the surfaces": (
        (_set("timezone", 999), NO_DRAINAGE),
        [DRAINAGE],
        {},
    ),
    "an unknown field": ((_set("bad-key", 999), NO_DRAINAGE), [DRAINAGE], {}),
    "a field named like a path": (
        (_set_key("land_cover.paved.sfr", 42), NO_DRAINAGE),
        [DRAINAGE],
        {},
    ),
    "a field named like a wildcard": ((_set("*", 42), NO_DRAINAGE), [DRAINAGE], {}),
    # A surface.
    "a fraction that is no number": (
        (BAD_FRACTION, NO_DRAINAGE, NO_ROOF_DRAINAGE),
        [ROOF_DRAINAGE],
        READ_THE_FRACTION,
    ),
    "a fraction above 1": (
        (LARGE_FRACTION, *NO_CAPACITY),
        [],
        READ_THE_FRACTION,
    ),
    "the fraction of water": (
        (_set("land_cover.water.sfr", "bad"), NO_DRAINAGE),
        [DRAINAGE],
        {},
    ),
    "a soil depth": (
        (_set(f"{PAVED}.soil_depth", "bad"),),
        [],
        _held(f"{PAVED}.soil_depth", "soil_depth_capacity"),
    ),
    "a surface that is left out": (
        (UNKNOWN_SCHEME, _set(PAVED, ...)),
        [],
        {},
    ),
    "an empty surface": ((UNKNOWN_SCHEME, _set(PAVED, {})), [], {}),
    "a surface without values": ((UNKNOWN_SCHEME, _set(PAVED, {"ref": None})), [], {}),
    "a surface with nothing but its fraction": (
        (UNKNOWN_SCHEME, _set(PAVED, {"sfr": 0.43})),
        [DRAINAGE],
        {},
    ),
    "no surfaces": (
        (_set("land_cover", []),),
        [],
        _held(
            "land_cover",
            "deciduous_porosity_range",
            "drainage_blocks_present",
            "irrigation_engine_inputs_present",
            "soil_depth_capacity",
            "vegetation_albedo_range",
        ),
    ),
    # One of two sites.
    "a fraction in the first site": (
        (
            NO_DRAINAGE,
            _second_site,
            LARGE_FRACTION,
            NO_ROOF_DRAINAGE,
            _set("timezone", 999),
        ),
        [
            ROOF_DRAINAGE,
            (
                "drainage_blocks_present",
                f"sites[1].properties.{PAVED}.storage_drain_params",
            ),
        ],
        READ_THE_FRACTION,
    ),
    "a fraction over soil in the first site": (
        (*NO_CAPACITY, _second_site, LARGE_FRACTION),
        [("soil_depth_capacity", f"sites[1].properties.{PAVED}.soil_depth")],
        READ_THE_FRACTION,
    ),
    "a roughness length in the first site": (
        (_set("z0m_in", 6.0), _set("zdm_in", 5.0), _second_site, _set("z0m_in", "bad")),
        [("roughness_length_order", "sites[1].properties.z0m_in")],
        _held("z0m_in", "roughness_length_order"),
    ),
    "a wall ratio in the first site": (
        (DYOHM, _set("lambda_c", 0), _second_site, _set("lambda_c", -1)),
        [("dyohm_storage_inputs", "sites[1].properties.lambda_c")],
        _held("lambda_c", "dyohm_storage_inputs"),
    ),
    # Storage heat.
    "a wall ratio that is a truth value": (
        (DYOHM, _set("lambda_c", True)),
        [],
        _held("lambda_c", "dyohm_storage_inputs"),
    ),
    "a wall ratio that no scheme reads": ((OHM, _set("lambda_c", True)), [], {}),
    "one of the wall's layers": (
        (DYOHM, _set(f"{LAYERS}.dz", 123), _set(f"{LAYERS}.k", [])),
        [("dyohm_storage_inputs", f"{LAYERS}.k")],
        _held(f"{LAYERS}.dz", "dyohm_storage_inputs"),
    ),
    "one of a surface's coefficients": (
        (
            OHM,
            _set(f"{GRASS}.ohm_threshold_wet_dry", "bad"),
            _set(f"{GRASS}.ohm_threshold_summer_winter", None),
            _set(f"{EVERGREEN}.sfr", "bad"),
            _set(f"{EVERGREEN}.ohm_threshold_summer_winter", None),
        ),
        [("active_scheme_nulls", f"{GRASS}.ohm_threshold_summer_winter")],
        {
            "active_scheme_nulls": [f"{EVERGREEN}.sfr"],
            "drainage_blocks_present": [f"{EVERGREEN}.sfr"],
            "soil_depth_capacity": [f"{EVERGREEN}.sfr"],
            "vegetation_albedo_range": [f"{EVERGREEN}.sfr"],
        },
    ),
    "the soil store behind a coefficient": (
        (
            OHM,
            _set(f"{GRASS}.soil_store_capacity", "bad"),
            _set(f"{GRASS}.ohm_threshold_summer_winter", None),
            _set(f"{GRASS}.ohm_threshold_wet_dry", None),
        ),
        [("active_scheme_nulls", f"{GRASS}.ohm_threshold_summer_winter")],
        _held(
            f"{GRASS}.soil_store_capacity", "active_scheme_nulls", "soil_depth_capacity"
        ),
    ),
    # Irrigation.
    "a surface that does not exist": (
        (_set("land_cover.*", 42), _set(f"{GRASS}.irrigation_fraction", None)),
        [("irrigation_engine_inputs_present", f"{GRASS}.irrigation_fraction")],
        {},
    ),
    "one weekday": (
        (BAD_MONDAY, WATER_ON_TUESDAY, _set(f"{WATER}.daywatper.tuesday", None)),
        [("active_scheme_nulls", f"{WATER}.daywatper.tuesday")],
        # Nothing is empty that Monday decides about.
        {},
    ),
    "a weekday written as text": (
        (
            UNKNOWN_SCHEME,
            _set(f"{WATER}.daywat.monday", "1"),
            _set(f"{WATER}.daywatper.monday", None),
        ),
        [("active_scheme_nulls", f"{WATER}.daywatper.monday")],
        {},
    ),
    "a weekday that is neither 0 nor 1": (
        (_set(f"{WATER}.daywat.monday", 999), _set(f"{WATER}.daywatper.monday", None)),
        [],
        _held(
            f"{WATER}.daywat.monday",
            "active_scheme_nulls",
            "hourly_profile_complete",
            "irrigation_engine_inputs_present",
        ),
    ),
    "a weekday beside an irrigated fraction": (
        (
            BAD_MONDAY,
            _set(f"{WATER}.daywatper.monday", None),
            _set(f"{GRASS}.irrigation_fraction", None),
        ),
        [("irrigation_engine_inputs_present", f"{GRASS}.irrigation_fraction")],
        _held(
            f"{WATER}.daywat.monday",
            "active_scheme_nulls",
            "hourly_profile_complete",
            "irrigation_engine_inputs_present",
        ),
    ),
    "a weekday once another one irrigates": (
        (
            BAD_MONDAY,
            WATER_ON_TUESDAY,
            _set(f"{WATER}.wuprofa_24hr.working_day.23", ...),
            _set(f"{WATER}.faut", 2.0),
            _set(f"{WATER}.h_maintain", None),
            _set(f"{WATER}.internalwateruse_h", None),
        ),
        [
            ("hourly_profile_complete", f"{WATER}.wuprofa_24hr"),
            ("irrigation_engine_inputs_present", f"{WATER}.h_maintain"),
            ("irrigation_engine_inputs_present", f"{WATER}.internalwateruse_h"),
        ],
        _held(f"{WATER}.faut", "irrigation_engine_inputs_present"),
    ),
    "irrigation of a wrong type": (
        (OBSERVED_WATER, _set(WATER, [])),
        [],
        _held(WATER, "irrigation_engine_inputs_present"),
    ),
    "a weekday in the second site": (
        (
            _second_site,
            _set(f"{WATER}.daywat.tuesday", 1),
            _set(f"sites[1].properties.{WATER}.daywat.monday", "bad"),
            _set(f"sites[1].properties.{WATER}.h_maintain", None),
        ),
        [],
        _held(
            f"sites[1].properties.{WATER}.daywat.monday",
            "hourly_profile_complete",
            "irrigation_engine_inputs_present",
        ),
    ),
    "a weekday that observed water leaves unread": (
        (
            OBSERVED_WATER,
            _set(f"{WATER}.daywat.monday", 0.5),
            _set(f"{WATER}.daywatper.monday", None),
            _set(f"{WATER}.internalwateruse_h", None),
            SHORT_HEAT_PROFILE,
        ),
        [
            ("hourly_profile_complete", f"{HEAT}.ahprof_24hr"),
            ("irrigation_engine_inputs_present", f"{WATER}.internalwateruse_h"),
        ],
        {},
    ),
    # Emissions.
    "the emissions scheme": (
        (
            _set("model.physics.emissions", "bad"),
            NULL_MONDAY,
            _set(f"{HEAT}.baset_cooling.working_day", None),
        ),
        [("active_scheme_nulls", f"{WATER}.daywat.monday")],
        _held(
            "model.physics.emissions",
            "anthropogenic_heat_inputs_present",
            "hourly_profile_complete",
        ),
    ),
    "the water use": (
        (
            _set("model.physics.water_use", "bad"),
            NULL_MONDAY,
            _set(f"{HEAT}.baset_cooling.working_day", None),
        ),
        [("anthropogenic_heat_inputs_present", f"{HEAT}.baset_cooling.working_day")],
        _held(
            "model.physics.water_use",
            "active_scheme_nulls",
            "hourly_profile_complete",
            "irrigation_engine_inputs_present",
        ),
    ),
    "a storage heat scheme that is not known": (
        (
            _set("model.physics.storage_heat", "omh"),
            NULL_MONDAY,
            _set(f"{HEAT}.baset_cooling.working_day", None),
        ),
        [
            ("anthropogenic_heat_inputs_present", f"{HEAT}.baset_cooling.working_day"),
            ("active_scheme_nulls", f"{WATER}.daywat.monday"),
        ],
        _held(
            "model.physics.storage_heat",
            "anthropogenic_heat_inputs_present",
            "dyohm_storage_inputs",
            "hourly_profile_complete",
        ),
    ),
    "a storage heat scheme that is refused": (
        (
            _set("model.physics.storage_heat", "estm"),
            _set(f"{PAVED}.ohm_threshold_summer_winter", None),
            _set(f"{HEAT}.baset_cooling.working_day", None),
        ),
        [("anthropogenic_heat_inputs_present", f"{HEAT}.baset_cooling.working_day")],
        _held(
            "model.physics.storage_heat",
            "anthropogenic_heat_inputs_present",
            "active_scheme_nulls",
            "dyohm_storage_inputs",
            "hourly_profile_complete",
        ),
    ),
    "one day of one profile": (
        (
            _set(f"{HEAT}.baset_cooling.working_day", "bad"),
            _set(f"{HEAT}.baset_cooling.holiday", None),
            _set(f"{HEAT}.baset_heating.working_day", None),
        ),
        [
            ("anthropogenic_heat_inputs_present", f"{HEAT}.baset_cooling.holiday"),
            ("anthropogenic_heat_inputs_present", f"{HEAT}.baset_heating.working_day"),
        ],
        {},
    ),
    "a fraction that a profile does not read": (
        (LARGE_FRACTION, SHORT_HEAT_PROFILE),
        [("hourly_profile_complete", f"{HEAT}.ahprof_24hr")],
        READ_THE_FRACTION,
    ),
    "a fraction once another surface has snow": (
        (
            _set("model.physics.snow", "enabled"),
            LARGE_FRACTION,
            _set("snow.snow_profile_24hr.working_day.23", ...),
        ),
        [("hourly_profile_complete", "snow.snow_profile_24hr")],
        # With snow on the run does not use the soil depth, whatever the fraction.
        _held(f"{PAVED}.sfr", "drainage_blocks_present"),
    ),
    "a fraction beside empty values that no option reads": (
        (
            LARGE_FRACTION,
            _set("model.physics.storage_heat", "observed"),
            _set("land_cover.water.ohm_threshold_summer_winter", None),
            _set("land_cover.water.sfr", "bad"),
            _set(f"{GRASS}.alpha_enh_bioco2", None),
            _set(f"{EVERGREEN}.theta_bio_co2", "bad"),
        ),
        [],
        READ_THE_FRACTION,
    ),
    "one coefficient of the carbon uptake": (
        (
            BIOGENIC,
            _set(f"{EVERGREEN}.sfr", 0.05),
            _set(f"{PAVED}.sfr", 0.38),
            _set(f"{EVERGREEN}.alpha_enh_bioco2", "bad"),
            _set(f"{EVERGREEN}.beta_enh_bioco2", None),
            _set(f"{EVERGREEN}.min_res_bioco2", None),
        ),
        [
            ("active_scheme_nulls", f"{EVERGREEN}.beta_enh_bioco2"),
            ("active_scheme_nulls", f"{EVERGREEN}.min_res_bioco2"),
        ],
        {},
    ),
    "a fraction that decides about one of two empty values": (
        (
            _set(
                "model.physics.emissions",
                {
                    "heat": "J11",
                    "co2": {"anthropogenic": "detailed", "biogenic": "rectangular"},
                },
            ),
            _set(f"{EVERGREEN}.sfr", "bad"),
            _set(f"{EVERGREEN}.min_res_bioco2", None),
            _set(f"{GRASS}.alpha_enh_bioco2", None),
        ),
        [],
        _held(
            f"{EVERGREEN}.sfr",
            "active_scheme_nulls",
            "drainage_blocks_present",
            "soil_depth_capacity",
            "vegetation_albedo_range",
        ),
    ),
    "a pair that stands in for that of the evergreens": (
        (
            BIOGENIC,
            *ALL_COEFFICIENTS,
            _set(f"{EVERGREEN}.beta_enh_bioco2", "bad"),
            _set(f"{DECIDUOUS}.alpha_enh_bioco2", None),
        ),
        [],
        _held(f"{EVERGREEN}.beta_enh_bioco2", "active_scheme_nulls"),
    ),
    "a coefficient that only the site without evergreens needs": (
        (
            BIOGENIC,
            *ALL_COEFFICIENTS,
            _set(f"{EVERGREEN}.alpha_bio_co2", "bad"),
            _set(f"{DECIDUOUS}.alpha_enh_bioco2", None),
            _second_site,
            _set(f"{EVERGREEN}.sfr", 0.02),
            _set(f"{PAVED}.sfr", 0.41),
        ),
        [],
        {
            "active_scheme_nulls": [
                f"sites[1].properties.{EVERGREEN}.alpha_bio_co2",
            ]
        },
    ),
    "a storage heat scheme that decides about no empty value": (
        (
            _set("model.physics.storage_heat", "estm"),
            _set(f"{HEAT}.qf0_beu.working_day", None),
        ),
        [],
        # It decides whether the run uses the heat of people.
        _held(
            "model.physics.storage_heat",
            "anthropogenic_heat_inputs_present",
            "dyohm_storage_inputs",
            "hourly_profile_complete",
        ),
    ),
    "a storage heat scheme beside detailed emissions": (
        (
            _set("model.physics.storage_heat", "estm"),
            _set(
                "model.physics.emissions",
                {"heat": "J11", "co2": {"anthropogenic": "detailed"}},
            ),
            _set(f"{CO2}.profile_human_activity_24hr", None),
        ),
        [("anthropogenic_heat_inputs_present", f"{CO2}.profile_human_activity_24hr")],
        _held("model.physics.storage_heat", "dyohm_storage_inputs"),
    ),
    "a coefficient that evergreens with an area need alone": (
        (
            BIOGENIC,
            _set(f"{EVERGREEN}.alpha_bio_co2", "bad"),
            _set(f"{GRASS}.alpha_enh_bioco2", None),
        ),
        [],
        {},
    ),
    "the only fraction with carbon uptake": (
        (
            BIOGENIC,
            _set(f"{EVERGREEN}.sfr", 0.0),
            _set("land_cover.dectr.sfr", 0.0),
            _set(f"{GRASS}.sfr", 1.2),
            _set(f"{EVERGREEN}.alpha_enh_bioco2", None),
        ),
        [],
        _held(
            f"{GRASS}.sfr",
            "active_scheme_nulls",
            "drainage_blocks_present",
            "soil_depth_capacity",
            "vegetation_albedo_range",
        ),
    ),
    # Limits of vegetation.
    "a lowest albedo": (
        (_set("land_cover.dectr.alb_min", None),),
        [],
        _held("land_cover.dectr.alb_min", "vegetation_albedo_range"),
    ),
    "a lowest porosity": (
        (_set("land_cover.dectr.porosity_min_deciduous", None),),
        [],
        _held("land_cover.dectr.porosity_min_deciduous", "deciduous_porosity_range"),
    ),
    "the switch for the first albedo": (
        (
            _set("strict_initial_state_bounds", "bad"),
            _set("sites[0].initial_states.grass.alb_id", 0.9),
            _set(f"{GRASS}.alb_min", 0.8),
            _set(f"{GRASS}.alb_max", 0.2),
        ),
        [("vegetation_albedo_range", f"{GRASS}.alb_min")],
        _held("strict_initial_state_bounds", "vegetation_albedo_range"),
    ),
    "an unknown scheme over a surface that is left out": (
        (
            UNKNOWN_SCHEME,
            _set(EVERGREEN, ...),
            _set("sites[0].initial_states.evetr.alb_id", 0.9),
        ),
        [("vegetation_albedo_range", "sites[0].initial_states.evetr.alb_id")],
        {},
    ),
    # Times.
    "a time step": (
        (_set("model.control.tstep", "bad"),),
        [],
        _held("model.control.tstep", "output_frequency_timestep"),
    ),
    "a start time": (
        (
            _set("model.control.start_time", "bad"),
            _set("model.control.tstep", 300),
            _set("model.control.output.freq", 301),
        ),
        [("output_frequency_timestep", "model.control.output.freq")],
        _held("model.control.start_time", "geographic"),
    ),
    "an output interval": (
        (_set("model.control.output.freq", "bad"),),
        [],
        _held("model.control.output.freq", "output_frequency_timestep"),
    ),
    "an output interval that is a truth value": (
        (
            UNKNOWN_SCHEME,
            _set("model.control.tstep", 300),
            _set("model.control.output.freq", True),
        ),
        [("output_frequency_timestep", "model.control.output.freq")],
        {},
    ),
    # The configuration is refused before it is a model.
    "a field that the loader refuses": (
        (_set("sites[0].initial_states.qn_surfs", [1]), LARGE_FRACTION, NO_DRAINAGE),
        [],
        READ_THE_FRACTION,
    ),
}


def _whole(paths: list[str]) -> list[str]:
    return [normalise_field_path(_at(path)) for path in paths]


@pytest.mark.parametrize("case", CASES)
def test_an_invalid_field_holds_back_only_what_reads_it(case: str) -> None:
    changes, errors, held = CASES[case]
    report = validate_config(_sample(*changes), forcing="off")

    found = [
        (rule_id, normalise_field_path(issue.yaml_path))
        for issue in report.errors
        for rule_id in (issue.rule_id, *issue.also_reported_by)
        if rule_id in PIECEWISE
    ]
    assert sorted(found) == sorted(
        (rule_id, *_whole([path])) for rule_id, path in errors
    )
    records = {record["rule_id"]: record for record in report.rule_evaluations}
    blocked = {
        rule_id: [normalise_field_path(path) for path in records[rule_id]["blocked_by"]]
        for rule_id in PIECEWISE
        if records[rule_id]["status"] == "blocked"
    }
    assert blocked == {rule_id: _whole(paths) for rule_id, paths in held.items()}
    # The error in a field, or in the block around it, names the rules that wait for it.
    for rule_id in PIECEWISE:
        waits_for = blocked.get(rule_id, [])
        named = {
            normalise_field_path(issue.yaml_path)
            for issue in report.errors
            if rule_id in issue.blocked_rules
        }
        assert len(named) == len(waits_for), rule_id
        assert all(path.startswith(tuple(named)) for path in waits_for), rule_id
    # A finding that is merged into another rule's counts there, and blocks here too.
    for rule_id in PIECEWISE:
        own = [issue for issue in report.issues if issue.rule_id == rule_id]
        refuses = any(
            rule_id in {i.rule_id, *i.also_reported_by} for i in report.errors
        )
        assert records[rule_id]["issue_count"] == len(own), rule_id
        assert records[rule_id]["blocks"] == refuses, rule_id


#: Changes, the values that a rule for the site reports, and what its rules wait for.
BAD_ROUGHNESS = _set("model.physics.roughness_sublayer", "bad")
MISSING, UNUSABLE = "site_required_scheme_fields", "site_scheme_scalars_present"
NEGATIVE = "numbers_not_negative"
SITE_VALUES: dict[str, tuple[list[Change], set[tuple[str, str]], dict[str, str]]] = {
    "a roughness option": (
        [
            BAD_ROUGHNESS,
            _set("model.physics.roughness_length_momentum", "variable"),
            _set("alt", None),
            _set("z0m_in", None),
            _set("pipecapacity", None),
        ],
        {(MISSING, "alt"), (MISSING, "pipecapacity")},
        dict.fromkeys((MISSING, UNUSABLE), "model.physics.roughness_sublayer"),
    ),
    "a roughness option beside a fixed roughness length": (
        [
            BAD_ROUGHNESS,
            _set("model.physics.roughness_length_momentum", "fixed"),
            _set("z0m_in", None),
        ],
        {(MISSING, "z0m_in")},
        # The number of buildings still waits.
        {UNUSABLE: "model.physics.roughness_sublayer"},
    ),
    "one fraction beside others that need the value as well": (
        [LARGE_FRACTION, _set("pipecapacity", None)],
        {(MISSING, "pipecapacity")},
        {},
    ),
    "a number that the model refuses": (
        [_set("z0m_in", 0), _set("h_std", -1)],
        {(UNUSABLE, "h_std")},
        {UNUSABLE: "z0m_in"},
    ),
    "a negative number": (
        [
            _set("model.physics.snow", "bad"),
            _set("snow.tau_cold_snow", -0.018),
            _set("conductance.g_max", -3.5),
        ],
        {(NEGATIVE, "conductance.g_max")},
        {NEGATIVE: "model.physics.snow"},
    ),
    "a negative number of a surface whose fraction is no number": (
        [
            _set("land_cover.grass.sfr", "bad"),
            _set("land_cover.grass.soil_depth", -350),
            _set("land_cover.paved.soil_depth", -350),
        ],
        {(NEGATIVE, "land_cover.paved.soil_depth")},
        {NEGATIVE: "land_cover.grass.sfr"},
    ),
}


@pytest.mark.parametrize("case", SITE_VALUES)
def test_a_value_of_the_site_waits_for_what_decides_about_it(case: str) -> None:
    changes, errors, held = SITE_VALUES[case]
    report = validate_config(_sample(*changes), forcing="off")

    rules = {MISSING, UNUSABLE, NEGATIVE}
    assert _found(report, rules) == errors
    blocked = {
        record["rule_id"]: record["blocked_by"]
        for record in report.rule_evaluations
        if record["rule_id"] in rules and record["status"] == "blocked"
    }
    assert blocked == {rule_id: [_at(path)] for rule_id, path in held.items()}


def _found(report: Any, rule_ids: set[str]) -> set[tuple[str, str]]:
    """Return the rule and the field of each error that one of *rule_ids* found."""
    return {
        (rule_id, issue.yaml_path.removeprefix("sites[0].properties."))
        for issue in report.errors
        for rule_id in (issue.rule_id, *issue.also_reported_by)
        if rule_id in rule_ids
    }


CAPACITY = "storage_capacity_present"


def _capacity(surface: str) -> str:
    return f"land_cover.{surface}.storage_drain_params.store_cap"


def _left_empty(*surfaces: str) -> list[Change]:
    """Leave these surfaces without a storage capacity, under both of its names."""
    return [
        _set(path, None)
        for surface in surfaces
        for path in (_capacity(surface), _capacity(surface).replace("cap", "max"))
    ]


#: A rule, changes, the value it reports, and what it waits for with the others.
INPUTS_OF_OPTIONS: dict[str, tuple[str, list[Change], str, str]] = {
    "leaf growth waits for the leaf area option, respiration does not": (
        "biogenic_co2_inputs_present",
        [
            BIOGENIC,
            _set("model.physics.leaf_area_index", "bad"),
            _set(f"{GRASS}.lai.lai_power.growth_lai", None),
            _set(f"{GRASS}.resp_a", None),
        ],
        f"{GRASS}.resp_a",
        "model.physics.leaf_area_index",
    ),
    "respiration waits for the emissions option, leaf growth does not": (
        "biogenic_co2_inputs_present",
        [
            _set("model.physics.emissions", "bad"),
            _set(f"{GRASS}.lai.lai_power.growth_lai", None),
            _set(f"{GRASS}.resp_a", None),
        ],
        f"{GRASS}.lai.lai_power.growth_lai",
        "model.physics.emissions",
    ),
    "snow coefficients wait for the storage heat option": (
        "snow_engine_inputs_present",
        [
            _set("model.physics.snow", "enabled"),
            _set("model.physics.storage_heat", "bad"),
            _set("snow.temperature_rain_snow_threshold", None),
            _set("snow.ohm_coef.winter_wet.a1", None),
        ],
        "snow.temperature_rain_snow_threshold",
        "model.physics.storage_heat",
    ),
    "a capacity that the drainage equation needs waits for no option": (
        CAPACITY,
        [
            _set("model.physics.evapmethod", "bad"),
            _set("land_cover.bldgs.storage_drain_params.drain_eq", 1),
            *_left_empty("bldgs", "grass"),
        ],
        _capacity("bldgs"),
        "model.physics.evapmethod",
    ),
    "a drainage equation decides about its own surface": (
        CAPACITY,
        [
            _set("land_cover.bldgs.storage_drain_params.drain_eq", 1),
            _set(f"{PAVED}.storage_drain_params.drain_eq", "bad"),
            *_left_empty("bldgs", "paved"),
        ],
        _capacity("bldgs"),
        f"{PAVED}.storage_drain_params.drain_eq",
    ),
    "a building fraction decides about its own site": (
        "rsl_building_frontal_area",
        [
            _second_site,
            _set("model.physics.roughness_sublayer", "variable"),
            _set("land_cover.bldgs.sfr", "bad"),
            _set("sites[1].properties.land_cover.bldgs.faibldg", None),
        ],
        "sites[1].properties.land_cover.bldgs.faibldg",
        "land_cover.bldgs.sfr",
    ),
    "the soil does not wait for the frontal area option": (
        "surface_inputs_present",
        [
            _set("model.physics.frontal_area_index", "bad"),
            _set(f"{PAVED}.soil_depth", None),
        ],
        f"{PAVED}.soil_depth",
        "model.physics.frontal_area_index",
    ),
}


@pytest.mark.parametrize("case", INPUTS_OF_OPTIONS)
def test_an_input_waits_only_for_what_can_ask_for_it(case: str) -> None:
    rule_id, changes, reported, waits_for = INPUTS_OF_OPTIONS[case]
    report = validate_config(_sample(*changes), forcing="off")

    assert _found(report, {rule_id}) == {(rule_id, reported)}
    (record,) = (r for r in report.rule_evaluations if r["rule_id"] == rule_id)
    assert (record["status"], record["blocked_by"]) == ("blocked", [_at(waits_for)])


RUTTER = _set("model.physics.evapmethod", 1)
SNOW = _set("model.physics.snow", "enabled")
#: A needed value that a rule cannot look at: the rule, the changes and the
#: refused value or block. None: the rule has judged, and finds nothing.
OUT_OF_SIGHT: dict[str, tuple[str, list[Change], str | None]] = {
    "a null block": (
        CAPACITY,
        [RUTTER, _set(f"{PAVED}.storage_drain_params", None)],
        f"{PAVED}.storage_drain_params",
    ),
    "a block that is text": (
        CAPACITY,
        [RUTTER, _set(f"{PAVED}.storage_drain_params", "bad")],
        f"{PAVED}.storage_drain_params",
    ),
    "a refused value that would stand in": (
        CAPACITY,
        [
            RUTTER,
            _set(_capacity("paved"), None),
            _set(f"{PAVED}.storage_drain_params.store_max", "bad"),
        ],
        f"{PAVED}.storage_drain_params.store_max",
    ),
    "a refused value that need not stand in": (
        CAPACITY,
        [RUTTER, _set(f"{PAVED}.storage_drain_params.store_max", "bad")],
        None,
    ),
    "a refused capacity, which is there": (
        CAPACITY,
        [RUTTER, _set(_capacity("paved"), "bad")],
        None,
    ),
    "a null block of growth powers": (
        "biogenic_co2_inputs_present",
        [_set(f"{GRASS}.lai.lai_power", None)],
        f"{GRASS}.lai.lai_power",
    ),
    "a null option": (
        "rsl_building_frontal_area",
        [
            _set("model.physics.roughness_sublayer", None),
            _set("land_cover.bldgs.faibldg", None),
        ],
        "model.physics.roughness_sublayer",
    ),
    "a null season of snow coefficients": (
        "snow_engine_inputs_present",
        [SNOW, _set("snow.ohm_coef.winter_wet", None)],
        "snow.ohm_coef.winter_wet",
    ),
    "a frontal area that is text": (
        "rsl_building_frontal_area",
        [_set("land_cover.bldgs.faibldg", "bad")],
        "land_cover.bldgs.faibldg",
    ),
    "the fraction of the only vegetation": (
        "biogenic_co2_inputs_present",
        [
            BIOGENIC,
            _set(f"{EVERGREEN}.sfr", 0),
            _set(f"{DECIDUOUS}.sfr", 0),
            _set(f"{GRASS}.sfr", "bad"),
            _set(f"{GRASS}.resp_a", None),
        ],
        f"{GRASS}.sfr",
    ),
}


@pytest.mark.parametrize("case", OUT_OF_SIGHT)
def test_a_rule_that_cannot_look_at_a_value_says_so(case: str) -> None:
    rule_id, changes, refused = OUT_OF_SIGHT[case]
    report = validate_config(_sample(*changes), forcing="off")

    (record,) = (r for r in report.rule_evaluations if r["rule_id"] == rule_id)
    expected = ("completed", None) if refused is None else ("blocked", [_at(refused)])
    assert (record["status"], record.get("blocked_by")) == expected


NO_FRONTAL_AREA = _set("land_cover.bldgs.faibldg", None)
MODELLED_INDEX = _set("model.physics.frontal_area_index", "modelled")


@pytest.mark.parametrize(
    "changes",
    [
        # An option that is left out asks for nothing, nor does an unusable one
        # under an old name.
        [MODELLED_INDEX, _set("model.physics.roughness_sublayer", ...)],
        *(
            [
                MODELLED_INDEX,
                _set("model.physics.roughness_sublayer", ...),
                _set("model.physics.rslmethod", value),
            ]
            for value in (None, {"value": None}, 99)
        ),
        # Another rule asks for the frontal area of an observed index.
        [_set("model.physics.roughness_sublayer", "most")],
    ],
    ids=["left out", "old name, null", "old name, no value", "old name, 99", "observed"],
)
def test_no_roughness_sublayer_option_asks_for_the_frontal_area(changes) -> None:
    report = validate_config(_sample(*changes, NO_FRONTAL_AREA), forcing="off")
    rule_id = "rsl_building_frontal_area"
    assert not [i for i in report.errors if i.rule_id == rule_id]
    (record,) = (r for r in report.rule_evaluations if r["rule_id"] == rule_id)
    assert record["status"] == "not_applicable"


def test_a_refused_drainage_equation_leaves_only_its_capacity_open() -> None:
    """The other values that are left out are still named."""
    drainage = f"{PAVED}.storage_drain_params"
    changes = [
        _set(f"{drainage}.drain_eq", "bad"),
        _set(f"{drainage}.store_cap", ...),
        _set(f"{drainage}.store_max", ...),
        _set(f"{PAVED}.soil_depth", ...),
    ]
    report = validate_config(_sample(*changes), forcing="off")
    paths = {issue.yaml_path for issue in report.errors}
    assert paths == {_at(f"{drainage}.drain_eq"), _at(f"{PAVED}.soil_depth")}


IRRIGATION = "irrigation_engine_inputs_present"
FACETS = "ehc_facet_inputs_present"
ROOF_SOIL = "vertical_layers.roofs[0].soil_store_capacity"
#: An option under an old name, values to leave out, and those that are missed.
OLD_NAMES: dict[str, tuple[str, str, str, dict[str, Any], set[tuple[str, str]]]] = {
    "water use observed": (
        "water_use",
        "waterusemethod",
        "observed",
        {
            f"{WATER}.daywat.tuesday": 1,
            f"{WATER}.h_maintain": None,
            f"{WATER}.internalwateruse_h": None,
        },
        {(IRRIGATION, f"{WATER}.internalwateruse_h")},
    ),
    "a fixed roughness length": (
        "roughness_length_momentum",
        "roughlenmommethod",
        "fixed",
        {"model.physics.roughness_sublayer": "hf08", "z0m_in": None},
        {(MISSING, "z0m_in")},
    ),
    "no roughness sublayer": (
        "roughness_sublayer",
        "rslmethod",
        "most",
        {"model.physics.roughness_length_momentum": "fixed", "n_buildings": None},
        set(),
    ),
    "STEBBS": (
        "stebbs",
        "stebbsmethod",
        1,
        {"temperature_air_annual_mean": None},
        {(UNUSABLE, "temperature_air_annual_mean")},
    ),
    "EHC beside SPARTACUS": (
        "storage_heat",
        "storageheatmethod",
        "ehc",
        {
            "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
            ROOF_SOIL: None,
        },
        {(FACETS, ROOF_SOIL)},
    ),
    "an option that is not known": (
        "roughness_sublayer",
        "rslmethod",
        "bad",
        {"model.physics.roughness_length_momentum": "variable", "z0m_in": None},
        # As if the option was left out.
        {(MISSING, "z0m_in")},
    ),
}


@pytest.mark.parametrize("case", OLD_NAMES)
def test_an_option_under_its_old_name_still_says_what_is_needed(case: str) -> None:
    """The old name is an error, but the default is not what the file asks for."""
    name, old, option, values, missed = OLD_NAMES[case]
    config = _sample(
        _set(f"model.physics.{name}", ...),
        _set(f"model.physics.{old}", option),
        *(_set(path, value) for path, value in values.items()),
    )
    report = validate_config(config, forcing="off")

    assert _found(report, {MISSING, UNUSABLE, IRRIGATION, FACETS}) == missed
    assert f"model.physics.{old}" in {issue.yaml_path for issue in report.errors}


def test_an_option_written_as_a_code_does_not_say_what_is_needed() -> None:
    config = _sample(
        _set("model.physics.water_use", 0),
        _set(f"{WATER}.daywat.friday", {"value": None}),
    )
    report = validate_config(config, forcing="off")

    assert not _found(report, {"active_scheme_nulls"})
    held = {
        record["rule_id"]: record.get("blocked_by")
        for record in report.rule_evaluations
    }
    assert held["active_scheme_nulls"] == ["model.physics.water_use"]


#: Changes with one wrong value each, and the rules that leave it to another check.
LEFT_TO_OTHERS: dict[str, tuple[list[Change], str]] = {
    "a number of the second site": (
        [
            _set("model.physics.roughness_length_momentum", "fixed"),
            _set("sites[1].properties.z0m_in", 0.0),
        ],
        UNUSABLE,
    ),
    "an irrigated share under its old name": (
        [
            _set(f"{WATER}.daywat.tuesday", 1),
            _set(f"{GRASS}.irrigation_fraction", ...),
            _set(f"{GRASS}.irrfrac", None),
        ],
        IRRIGATION,
    ),
}


@pytest.mark.parametrize("case", LEFT_TO_OTHERS)
def test_a_value_that_another_check_refuses_is_reported_once(case: str) -> None:
    changes, rule_id = LEFT_TO_OTHERS[case]
    report = validate_config(_sample(_second_site, *changes), forcing="off")

    assert report.errors
    assert not _found(report, {rule_id})


@pytest.mark.parametrize(
    ("changes", "rule_id"),
    [
        (
            [_set(f"{GRASS}.waterdist.to_paved", 2)],
            "water_distribution_routing",
        ),
        ([_set(f"{GRASS}.lai.lai_max", -1)], "vegetation_lai_max_positive"),
        (
            [_set("sites[0].initial_states.grass.alb_id", 2)],
            "vegetation_albedo_range",
        ),
        (
            [
                _set("model.physics.soil_moisture", "observed"),
                _set("soil_observation", {"layer_depth": -1}),
            ],
            "soil_observation_consistency",
        ),
    ],
)
def test_a_number_outside_its_limits_is_still_judged_by_its_rule(
    changes: list[Change], rule_id: str
) -> None:
    """The model refuses it as well, but the rule says what the number is for."""
    report = validate_config(_sample(*changes), forcing="off")
    assert rule_id in {
        rule
        for issue in report.errors
        for rule in (issue.rule_id, *issue.also_reported_by)
    }


@pytest.mark.parametrize(
    ("read", "invalid", "blocked"),
    [
        (
            "sites.*.properties.*.paved.sfr",
            "sites[0].properties.land_cover.paved.sfr",
            True,
        ),
        ("sites.0.properties.lambda_c", "sites[0].properties.lambda_c", True),
        # Who reads a block reads every field in it, and an invalid block has no valid one.
        ("sites.*.properties.irrigation", "sites[2].properties.irrigation.faut", True),
        ("sites.*.properties.irrigation.faut", "sites[2].properties.irrigation", True),
        ("sites[1].properties.lambda_c", "sites[0].properties.lambda_c", False),
        (
            "sites.*.properties.land_cover.*.sfr",
            "sites[0].properties.land_cover.paved.alb",
            False,
        ),
    ],
)
def test_which_invalid_field_belongs_to_a_read(
    read: str, invalid: str, blocked: bool
) -> None:
    assert blocking_field_paths((read,), (invalid,)) == ((invalid,) if blocked else ())


def test_a_configuration_is_judged_as_it_is_now() -> None:
    """Also what was changed after it was loaded, and nothing is written to it."""
    config = SUEWSConfig.from_dict(_sample(NO_DRAINAGE))
    states = config.sites[0].initial_states
    states.evetr = states.evetr.model_copy(update={"sdd_id": None})
    report = validate_config(config, forcing="off")
    assert {(issue.rule_id, issue.yaml_path) for issue in report.errors} >= {
        ("invalid_model_state", "sites[0].initial_states.evetr.sdd_id"),
        (DRAINAGE[0], _at(DRAINAGE[1])),
    }
    assert states.evetr.sdd_id is None


@pytest.mark.parametrize("name", ["sites", "model"])
def test_a_configuration_without_a_part_is_refused(name: str) -> None:
    config = SUEWSConfig.from_dict(_sample())
    del config.__dict__[name]
    (issue,) = validate_config(config, forcing="off").errors
    assert (issue.rule_id, issue.yaml_path) == ("invalid_model_state", name)


def test_the_check_before_a_run_stops_at_the_first_problem() -> None:
    config = SUEWSConfig.from_dict(_sample(WRONG_SUM, NO_DRAINAGE))
    with pytest.raises(ValueError, match=r"Surface fractions sum to 1\.1, should") as error:
        config.validate_for_engine()
    assert "drainage" not in str(error.value)


def test_a_model_check_that_fails_itself_is_incomplete(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    def fail(*_args: Any, **_kwargs: Any) -> None:
        raise RuntimeError("unexpected model failure")

    monkeypatch.setattr(SUEWSConfig, "_validate_raw_mapping", fail)
    report = validate_config(_sample(), forcing="off")
    records = {record["rule_id"]: record for record in report.rule_evaluations}
    errors = [
        issue.code for issue in report.errors if issue.rule_id == "pydantic_model"
    ]
    assert errors == ["validator.internal_error"]
    record = records["pydantic_model"]
    assert (record["status"], record["issue_count"]) == ("incomplete", 1)
    assert record["verdict"] == "incomplete"
    assert "unexpected model failure" in record["error"]
