"""Rules tied to the fields and calculations that they name (gh#3534)."""

from __future__ import annotations

import ast
from pathlib import Path
import re
from types import SimpleNamespace

from edited_sample import judged_as, sample_for
import pytest

from supy.data_model.core.physics_written import option_name
from supy.data_model.core.rule import Rule, RuleError
from supy.data_model.core.rule_file import rules_in
from supy.data_model.output.contract import PROVISIONAL_OUTPUT_GROUPS
from supy.data_model.validation.rule_binding import (
    bind_rules,
    compile_rules,
    places_in_file,
)
from supy.data_model.validation.rules.site_kernels import SMALLEST_ROUGHNESS_LENGTH

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

BINDING = "supy.data_model.validation.rule_binding"
PHYSICS = "model.physics"
IN_THE_YEAR = (
    "irrigation.ie_start <= days_in_year and irrigation.ie_end <= days_in_year"
)
SITE = "sites.*.properties"
SOURCE = Path(__file__).parents[2] / "src" / "supy"

#: Rule files whose rules have a test file of their own, which says what they name.
NAMED_ELSEWHERE = (
    "buildings",
    "forcing_file",
    "forcing_of_the_run",
    "layer_geometry",
    "soil",
    "spartacus",
    "surface_albedo",
    "surface_water",
    "vegetation",
)


def _lowest(owner: str) -> tuple[str, str]:
    """Return the last value of a rule on the material layers, and its address."""
    name = f"{owner}.thermal_layers"
    address = name.replace("[i]", ".*")
    return f"{name}.lowest.rho_cp > 0", f"{SITE}.{address}@lowest.rho_cp"


def _bind(
    condition: str,
    passes: dict[str, object] | None = None,
    when: str | None = None,
    judged_where: str = "read",
):
    rule = Rule(
        name="made_up",
        condition=condition,
        message="Check it.",
        gives="doubt",
        code="value.out_of_range",
        category="SITE",
        source="made up",
        passes=[passes or {}],
        fails=[{}],
        when=when,
        judged_where=judged_where,
    )
    (bound,) = bind_rules([rule])
    return bound


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("land_cover.surface.wet_above >= 0", "not for 'land_cover.paved.wet_above'"),
        ("irrigation.internalwateruse_h is given", "needs a value in the condition"),
    ],
)
def test_only_a_value_that_a_file_gives_can_wait_for_a_run_that_needs_it(
    condition, said
):
    with pytest.raises(RuleError, match=said):
        _bind(condition, judged_where="needed")


def test_the_message_on_output_groups_lists_all_that_can_change():
    (rule,) = (
        bound.rule
        for bound in compile_rules()
        if bound.rule.name == "output_groups_that_stay_the_same"
    )
    assert ", ".join(sorted(PROVISIONAL_OUTPUT_GROUPS)) in rule.message


def test_the_rules_of_the_package_name_what_the_graph_has():
    elsewhere = {
        rule.name
        for file in NAMED_ELSEWHERE
        for rule in rules_in(
            (SOURCE / "data_model" / "rules" / f"{file}.yml").read_text(
                encoding="utf-8"
            ),
            file,
        )
    }
    named = {
        bound.rule.name: (
            bound.rule.condition,
            bound.rule.gives,
            *bound.reads.values(),
            *([bound.rule.when, *bound.applies.values()] if bound.applies else []),
        )
        for bound in compile_rules()
        if bound.rule.name not in elsewhere
    }
    z = f"{SITE}.z"
    assert named == {
        "forcing_height_above_given_roughness": (
            "z >= forcing_height_limit",
            "cannot run",
            z,
            f"{SITE}@forcing_height_limit",
        ),
        "forcing_height_above_computed_roughness": (
            "z >= computed_forcing_height",
            "cannot run",
            z,
            f"{SITE}@computed_forcing_height",
        ),
        "forcing_height_above_canopy": (
            "z > canopy_height",
            "cannot run",
            z,
            f"{SITE}@canopy_height",
        ),
        "forcing_height_above_mean_building": (
            "z > land_cover.bldgs.height",
            "cannot run",
            z,
            f"{SITE}.land_cover.bldgs@height",
        ),
        "forcing_height_low_for_mean_building": (
            "z >= usual_height.above_mean.lowest",
            "doubt",
            z,
            f"{SITE}@usual_height.above_mean.lowest",
        ),
        "forcing_height_low_for_tallest_building": (
            "z >= usual_height.above_tallest.lowest",
            "doubt",
            z,
            f"{SITE}@usual_height.above_tallest.lowest",
        ),
        "forcing_height_high_for_mean_building": (
            "z <= usual_height.above_mean.highest",
            "doubt",
            z,
            f"{SITE}@usual_height.above_mean.highest",
        ),
        "roughness_length_below_displacement": (
            "z0m_in < zdm_in",
            "doubt",
            f"{SITE}.z0m_in",
            f"{SITE}.zdm_in",
        ),
        "each_site_has_its_own_number": (
            "all_sites.same_gridiv <= 1",
            "cannot run",
            "@same_gridiv",
        ),
        "layers_of_a_surface_above_zero": (
            _lowest("land_cover.water")[0],
            "cannot run",
            _lowest("land_cover.water")[1],
            "storage_heat is one of ehc, dyohm, stebbs",
            "model.physics.storage_heat",
        ),
        "layers_of_buildings_above_zero": (
            _lowest("land_cover.bldgs")[0],
            "cannot run",
            _lowest("land_cover.bldgs")[1],
            "storage_heat is ehc and net_radiation is one of observed, narp",
            "model.physics.storage_heat",
            "model.physics.net_radiation",
        ),
        "outermost_layer_of_buildings_above_zero": (
            _lowest("land_cover.bldgs")[0],
            "cannot run",
            _lowest("land_cover.bldgs")[1],
            "storage_heat is one of dyohm, dyohm_building",
            "model.physics.storage_heat",
        ),
        "layers_of_roofs_and_walls_above_zero": (
            _lowest("vertical_layers.walls[i]")[0],
            "cannot run",
            _lowest("vertical_layers.walls[i]")[1],
            "storage_heat is ehc",
            "model.physics.storage_heat",
        ),
        "water_can_store_heat": (
            "land_cover.water.highest_heat_capacity > 0",
            "cannot run",
            f"{SITE}.land_cover.water@highest_heat_capacity",
        ),
        "output_groups_that_stay_the_same": (
            "all_sites.provisional_groups <= 0",
            "doubt",
            "@provisional_groups",
        ),
        "measured_longwave_not_from_the_sample": (
            "all_sites.sample_forcing_files <= 0",
            "doubt",
            "@sample_forcing_files",
        ),
        "local_clock_differs_from_utc": (
            "hours_from_utc > 0",
            "doubt",
            f"{SITE}@hours_from_utc",
            "model.control.output.timestamp_reference is one of "
            "local_standard_time, daylight",
            "model.control.output.timestamp_reference",
        ),
        "envelope_is_used": (
            "building_archetype.envelope_parts_used >= 1",
            "doubt",
            f"{SITE}.building_archetype@envelope_parts_used",
        ),
        "envelope_given_for_each_height": (
            "building_archetype.envelope.count.roof_by_height == "
            "vertical_layers.nlayer",
            "cannot run",
            f"{SITE}.building_archetype.envelope@count.roof_by_height",
            f"{SITE}.vertical_layers.nlayer",
            "storage_heat is ehc and net_radiation is spartacus and "
            "vertical_layers.nlayer is between 1 and 15",
            "model.physics.storage_heat",
            "model.physics.net_radiation",
            f"{SITE}.vertical_layers.nlayer",
        ),
        "roofs_and_walls_for_each_layer": (
            "initial_states.count.walls == vertical_layers.nlayer",
            "cannot run",
            "sites.*.initial_states@count.walls",
            f"{SITE}.vertical_layers.nlayer",
            "net_radiation is spartacus",
            "model.physics.net_radiation",
        ),
        "envelope_that_ehc_can_use": (
            "building_archetype.envelope.ehc_layers.roof_by_height > 0",
            "cannot run",
            f"{SITE}.building_archetype.envelope@ehc_layers.roof_by_height",
        ),
        "envelope_with_one_insulation_layer": (
            "building_archetype.envelope.insulation_layers.roof_by_height <= 1",
            "doubt",
            f"{SITE}.building_archetype.envelope@insulation_layers.roof_by_height",
        ),
        "sites_share_one_measured_soil": (
            "all_sites.different_soils <= 1",
            "cannot run",
            "@different_soils",
        ),
        "computed_roughness_not_zero": (
            "smallest_roughness_length >= 1e-300",
            "cannot run",
            f"{SITE}@smallest_roughness_length",
        ),
        "land_cover_sum": (
            "land_cover.area_total == 1",
            "cannot run",
            f"{SITE}.land_cover@area_total",
        ),
        "hf08_needs_canopy": (
            "land_cover.canopy_plan_area > 0",
            "cannot run",
            f"{SITE}.land_cover@canopy_plan_area",
            "roughness_sublayer is HF08",
            f"{PHYSICS}.roughness_sublayer",
        ),
        "vg00_suits_buildings": (
            "land_cover.bldgs.sfr > 0",
            "doubt",
            f"{SITE}.land_cover.bldgs.sfr",
            "roughness_length_heat is VG00",
            f"{PHYSICS}.roughness_length_heat",
        ),
        "spartacus_needs_facet_storage_heat": (
            "storage_heat is one of ehc, stebbs, observed",
            "cannot run",
            f"{PHYSICS}.storage_heat",
            "net_radiation is spartacus and land_cover.bldgs.sfr > 0",
            f"{PHYSICS}.net_radiation",
            f"{SITE}.land_cover.bldgs.sfr",
        ),
        "hoegstrom_needs_most": (
            "roughness_sublayer is most",
            "cannot run",
            f"{PHYSICS}.roughness_sublayer",
            "stability is hoegstrom",
            f"{PHYSICS}.stability",
        ),
        "ohm_coefficients_without_qf": (
            "ohm_inc_qf is exclude",
            "doubt",
            f"{PHYSICS}.ohm_inc_qf",
        ),
        "stebbs_storage_heat_needs_spartacus": (
            "net_radiation is spartacus",
            "cannot run",
            f"{PHYSICS}.net_radiation",
            "storage_heat is stebbs",
            f"{PHYSICS}.storage_heat",
        ),
        "spartacus_without_observed_storage_heat": (
            "storage_heat is one of ohm, ehc, dyohm, stebbs, dyohm_building",
            "cannot run",
            f"{PHYSICS}.storage_heat",
            "net_radiation is spartacus",
            f"{PHYSICS}.net_radiation",
        ),
        "stebbs_emissions_need_stebbs_storage_heat": (
            "storage_heat is stebbs",
            "cannot run",
            f"{PHYSICS}.storage_heat",
            "emissions is stebbs",
            f"{PHYSICS}.emissions",
        ),
        "stebbs_emissions_need_spartacus": (
            "net_radiation is spartacus",
            "cannot run",
            f"{PHYSICS}.net_radiation",
            "emissions is stebbs",
            f"{PHYSICS}.emissions",
        ),
        "dyohm_needs_surface_ratio": (
            "lambda_c > 0",
            "cannot run",
            f"{SITE}.lambda_c",
        ),
        "stebbs_storage_heat_needs_stebbs": (
            "stebbs.enabled is true",
            "cannot run",
            f"{PHYSICS}.stebbs.enabled",
            "storage_heat is stebbs",
            f"{PHYSICS}.storage_heat",
        ),
        "stebbs_emissions_need_stebbs": (
            "stebbs.enabled is true",
            "cannot run",
            f"{PHYSICS}.stebbs.enabled",
            "emissions is stebbs",
            f"{PHYSICS}.emissions",
        ),
        "heating_setpoint_usual": (
            "building_archetype.profile_setpoint_temperature_heating_air[i] < 30",
            "doubt",
            f"{SITE}.building_archetype.profile_setpoint_temperature_heating_air",
            "stebbs.setpoint is scheduled",
            f"{PHYSICS}.stebbs.setpoint",
        ),
        "cooling_setpoint_usual": (
            "building_archetype.profile_setpoint_temperature_cooling_air[i] > 15",
            "doubt",
            f"{SITE}.building_archetype.profile_setpoint_temperature_cooling_air",
            "stebbs.setpoint is scheduled",
            f"{PHYSICS}.stebbs.setpoint",
        ),
        "capacitance_from_material_values": (
            "stebbs.capacitance is one of default, provided",
            "doubt",
            f"{PHYSICS}.stebbs.capacitance",
        ),
        "daylight_control_off_or_on": (
            "stebbs.daylight_control is one of 0, 1",
            "cannot run",
            f"{SITE}.stebbs.daylight_control",
        ),
        "metabolism_needs_occupants": (
            "building_archetype.profile_metabolism[i] == 0",
            "cannot run",
            f"{SITE}.building_archetype.profile_metabolism",
            "building_archetype.occupants == 0",
            f"{SITE}.building_archetype.occupants",
        ),
        "hot_water_share_within_limits": (
            "stebbs.profile_flow_hot_water[i] is between 0 and 1",
            "cannot run",
            f"{SITE}.stebbs.profile_flow_hot_water",
        ),
        "snow_albedo_limits_in_order": (
            "snow.snow_albedo_min < snow.snow_albedo_max",
            "cannot run",
            f"{SITE}.snow.snow_albedo_min",
            f"{SITE}.snow.snow_albedo_max",
        ),
        "snow_water_limits_in_order": (
            "snow.water_holding_capacity_min < snow.water_holding_capacity_max",
            "cannot run",
            f"{SITE}.snow.water_holding_capacity_min",
            f"{SITE}.snow.water_holding_capacity_max",
        ),
        "irrigation_season_within_the_year": (
            "irrigation.ie_start <= irrigation.ie_end",
            "doubt",
            f"{SITE}.irrigation.ie_start",
            f"{SITE}.irrigation.ie_end",
            f"lat >= 23.5 and {IN_THE_YEAR}",
            f"{SITE}.lat",
            f"{SITE}.irrigation.ie_start",
            f"{SITE}@days_in_year",
            f"{SITE}.irrigation.ie_end",
        ),
        "irrigation_season_over_the_new_year": (
            "irrigation.ie_start >= irrigation.ie_end",
            "doubt",
            f"{SITE}.irrigation.ie_start",
            f"{SITE}.irrigation.ie_end",
            f"lat <= -23.5 and irrigation.ie_start < 305 and irrigation.ie_end > 90 and {IN_THE_YEAR}",
            f"{SITE}.lat",
            f"{SITE}.irrigation.ie_start",
            f"{SITE}.irrigation.ie_end",
            f"{SITE}@days_in_year",
        ),
        "traffic_rate_basis_known": (
            "anthropogenic_emissions.co2.traffic_basis_in_use is one of 1, 2",
            "cannot run",
            f"{SITE}.anthropogenic_emissions.co2@traffic_basis_in_use",
        ),
        "daylight_saving_has_both_days": (
            "anthropogenic_emissions.startdls and anthropogenic_emissions.enddls are given together",
            "cannot run",
        ),
        "irrigation_in_the_northern_warm_season": (
            "irrigation.ie_end is between 121 and 273",
            "doubt",
            f"{SITE}.irrigation.ie_end",
            f"lat >= 23.5 and {IN_THE_YEAR}",
            f"{SITE}.lat",
            f"{SITE}.irrigation.ie_start",
            f"{SITE}@days_in_year",
            f"{SITE}.irrigation.ie_end",
        ),
        "irrigation_in_the_southern_warm_season": (
            "irrigation.ie_end is not between 91 and 304",
            "doubt",
            f"{SITE}.irrigation.ie_end",
            f"lat <= -23.5 and {IN_THE_YEAR}",
            f"{SITE}.lat",
            f"{SITE}.irrigation.ie_start",
            f"{SITE}@days_in_year",
            f"{SITE}.irrigation.ie_end",
        ),
        "output_clock_has_first_day_of_daylight_saving": (
            "anthropogenic_emissions.startdls is given",
            "cannot run",
            "model.control.output.timestamp_reference is daylight",
            "model.control.output.timestamp_reference",
        ),
        "output_clock_has_last_day_of_daylight_saving": (
            "anthropogenic_emissions.enddls is given",
            "cannot run",
            "model.control.output.timestamp_reference is daylight and "
            "anthropogenic_emissions.startdls is given",
            "model.control.output.timestamp_reference",
        ),
        "output_frequency_above_zero": (
            "model.control.output.freq > 0",
            "cannot run",
            "model.control.output.freq",
        ),
        "snow_albedo_limits_are_fractions": (
            "snow.snow_albedo_max is between 0 and 1",
            "cannot run",
            f"{SITE}.snow.snow_albedo_max",
        ),
        "snow_water_limits_are_fractions": (
            "snow.water_holding_capacity_max is between 0 and 1",
            "cannot run",
            f"{SITE}.snow.water_holding_capacity_max",
        ),
        "irrigation_season_has_both_days": (
            "irrigation.ie_start and irrigation.ie_end are given together",
            "cannot run",
        ),
        "irrigation_days_are_in_the_year": (
            "irrigation.ie_end <= days_in_year",
            "cannot run",
            f"{SITE}.irrigation.ie_end",
            f"{SITE}@days_in_year",
        ),
        "daylight_saving_days_are_in_the_year": (
            "anthropogenic_emissions.enddls <= days_in_year",
            "cannot run",
            f"{SITE}.anthropogenic_emissions.enddls",
            f"{SITE}@days_in_year",
        ),
        "output_frequency_in_whole_steps": (
            "all_sites.output_beyond_whole_steps <= 0",
            "cannot run",
            "@output_beyond_whole_steps",
        ),
        "output_in_chunks_divides_the_day": (
            "all_sites.output_beyond_whole_day <= 0",
            "cannot run",
            "@output_beyond_whole_day",
        ),
        "output_in_chunks_keeps_the_forcing_clock": (
            "all_sites.output_clocks_apart <= 0",
            "cannot run",
            "@output_clocks_apart",
        ),
        "layer_heights_rise": (
            "vertical_layers.height[i + 1] > vertical_layers.height[i]",
            "cannot run",
            f"{SITE}.vertical_layers.height",
            f"{SITE}.vertical_layers.height",
            "net_radiation is spartacus",
            f"{PHYSICS}.net_radiation",
        ),
        "layer_not_overfull": (
            "vertical_layers.building_frac[i] + vertical_layers.veg_frac[i] <= 1.000001",
            "cannot run",
            f"{SITE}.vertical_layers.building_frac",
            f"{SITE}.vertical_layers.veg_frac",
            "net_radiation is spartacus",
            f"{PHYSICS}.net_radiation",
        ),
        "irrigation_day_is_on_or_off": (
            "irrigation.daywat.sunday is one of 0, 1",
            "cannot run",
            f"{SITE}.irrigation.daywat.sunday",
        ),
        "irrigation_numbers_not_negative": (
            "irrigation.daywatper.sunday >= 0",
            "cannot run",
            f"{SITE}.irrigation.daywatper.sunday",
        ),
        "snow_numbers_not_negative": (
            "snow.radiation_melt_factor >= 0",
            "cannot run",
            f"{SITE}.snow.radiation_melt_factor",
        ),
        "anthropogenic_heat_numbers_not_negative": (
            "anthropogenic_emissions.heat.popdensdaytime.holiday >= 0",
            "cannot run",
            f"{SITE}.anthropogenic_emissions.heat.popdensdaytime.holiday",
        ),
        "anthropogenic_heat_profile_not_negative": (
            "anthropogenic_emissions.heat.ahprof_24hr[i] >= 0",
            "cannot run",
            f"{SITE}.anthropogenic_emissions.heat.ahprof_24hr",
        ),
        "anthropogenic_co2_numbers_not_negative": (
            "anthropogenic_emissions.co2.traffic_rate.holiday >= 0",
            "cannot run",
            f"{SITE}.anthropogenic_emissions.co2.traffic_rate.holiday",
        ),
        "appliance_profile_not_negative": (
            "stebbs.profile_appliance[i] >= 0",
            "cannot run",
            f"{SITE}.stebbs.profile_appliance",
        ),
        "metabolism_profile_not_negative": (
            "building_archetype.profile_metabolism[i] >= 0",
            "cannot run",
            f"{SITE}.building_archetype.profile_metabolism",
        ),
    }


def test_the_smallest_roughness_length_is_that_of_the_present_check():
    (rule,) = (
        b.rule for b in compile_rules() if b.rule.name == "computed_roughness_not_zero"
    )
    name = "smallest_roughness_length"
    assert rule.requires.holds({name: SMALLEST_ROUGHNESS_LENGTH})
    assert not rule.requires.holds({name: SMALLEST_ROUGHNESS_LENGTH * 0.99})


@pytest.mark.parametrize("name", dict.fromkeys(b.rule.name for b in compile_rules()))
def test_every_example_gives_what_it_states(name):
    # A rule for each surface is bound once for each.
    bounds = [bound for bound in compile_rules() if bound.rule.name == name]
    for expected in ("passes", "fails", "skips"):
        for example in getattr(bounds[0].rule, expected):
            assert judged_as(bounds, example) == expected


@pytest.mark.parametrize(
    ("condition", "address"),
    [
        ("land_cover.bldgs.bldgh < 1000", f"{SITE}.land_cover.bldgs.bldgh"),
        ("land_cover.bldgs.height < 1000", f"{SITE}.land_cover.bldgs@height"),
        # Neither has a unit, and none is needed beside a number.
        (
            "land_cover.bldgs.frontal_area < 9",
            f"{SITE}.land_cover.bldgs@frontal_area",
        ),
        ("lumps.veg_type < 3", f"{SITE}.lumps.veg_type"),
        ("canopy_height < z", f"{SITE}@canopy_height"),
        ("land_cover.bldgs.sfr < land_cover.paved.sfr", f"{SITE}.land_cover.bldgs.sfr"),
        ("vertical_layers.height[i] >= 0", f"{SITE}.vertical_layers.height"),
        ("vertical_layers.height[i] < z", f"{SITE}.vertical_layers.height"),
        ("vertical_layers.walls[i].alb < 1", f"{SITE}.vertical_layers.walls.*.alb"),
        (
            "initial_states.paved.soilstore > 1",
            "sites.*.initial_states.paved.soilstore",
        ),
        ("model.control.tstep > 1", "model.control.tstep"),
        # A product has the units of its parts together.
        ("z > zdm_in + 1.001 * z0m_in", f"{SITE}.z"),
        ("land_cover.paved.sfr * z < z0m_in", f"{SITE}.land_cover.paved.sfr"),
    ],
)
def test_a_name_is_a_field_or_a_result(condition, address):
    assert next(iter(_bind(condition).reads.values())) == address


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("z > canopy_hight", "there is no value 'canopy_hight'"),
        ("roughness_length_momentum > 1", "'roughness_length_momentum' is a method"),
        ("snow > 1", "'snow' is a method"),
        ("land_cover.bldgs > 1", "'land_cover.bldgs' is not one number"),
        (
            "vertical_layers.height > 1",
            "'vertical_layers.height' is not one number; an entry of it is "
            "vertical_layers.height[i]",
        ),
        ("vertical_layers.hight[i] > 1", "there is no list 'vertical_layers.hight'"),
        ("z[i] > 1", "'z' is no list with a number for each layer"),
        ("canopy_height[i] > 1", "there is no list 'canopy_height'"),
        ("vertical_layers.roofs[i] > 1", "'vertical_layers.roofs' is no list with"),
        ("z * zdm_in > z0m_in", "it compares different units: m x m and m"),
        ("model.control.start_time > 1", "can only be compared with the other time"),
        ("vertical_layers.walls[i].albedo > 1", "'vertical_layers.walls[i].albedo'"),
        ("zz is given", "there is no place in a file for 'zz'"),
        ("land_cover.surface.sfrr > 1", "no value 'land_cover.paved.sfrr'"),
        (
            "stebbs.profile_appliance[i] < vertical_layers.building_frac[i]",
            "[i] is not the same in",
        ),
        ("z + land_cover.bldgs.sfr > 1", "it compares different units: m and 1"),
        (
            "vertical_layers.height[i] > vertical_layers.veg_frac[i]",
            "it compares different units: m and 1",
        ),
        ("z > land_cover.bldgs.sfr", "it compares different units: m and 1"),
        (
            "z > land_cover.bldgs.frontal_area",
            "'land_cover.bldgs.frontal_area' declares no unit",
        ),
    ],
)
def test_what_cannot_be_compared_is_refused_by_name(condition, said):
    with pytest.raises(RuleError) as refused:
        _bind(condition)
    assert str(refused.value).startswith("rule 'made_up': ")
    assert said in str(refused.value)


def test_a_choice_is_of_a_method_by_its_name_in_a_file():
    bound = _bind("snow is enabled", when="net_radiation is one of narp, spartacus")
    assert bound.reads == {"snow": f"{PHYSICS}.snow_use"}
    assert bound.applies == {"net_radiation": f"{PHYSICS}.net_radiation"}


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("z is ohm", "'z' is not one of the methods in model.physics"),
        ("snow_use is enabled", "'snow_use' is not one of the methods"),
        ("stebbs is default", "'stebbs' has no options to choose from"),
        (
            "storage_heat is ohmm",
            "'storage_heat' has no option 'ohmm', only observed, ohm, ",
        ),
        ("stebbs.capacitance is ohm", "has no option 'ohm', only default, provided"),
        # An option that the model does not have any more.
        ("storage_heat is estm", "'storage_heat' has no option 'estm'"),
        ("net_radiation is narp_air", "has no option 'narp_air', only observed, narp"),
        # An option with nothing but settings has no name of its own.
        (
            "emissions is heat",
            "'emissions' has no option 'heat', only observed, stebbs",
        ),
    ],
)
def test_a_choice_that_does_not_exist_is_refused_by_name(condition, said):
    for texts in ({"condition": condition}, {"condition": "z > 1", "when": condition}):
        with pytest.raises(RuleError) as refused:
            _bind(**texts)
        assert str(refused.value).startswith("rule 'made_up': ")
        assert said in str(refused.value)


def test_a_code_without_a_name_is_called_by_its_number():
    assert option_name("stability", 0) == "0"


def test_where_a_rule_applies_is_held_to_the_same():
    with pytest.raises(RuleError, match="different units: m and 1"):
        _bind("z > 1", when="storage_heat is ohm and z > land_cover.bldgs.sfr")


def test_a_name_with_two_meanings_is_refused(monkeypatch):
    block = f"{SITE}.land_cover"
    two = {f"{block}@bldgs.height": None, f"{block}.bldgs@height": None}
    graph = SimpleNamespace(uses=two, nodes={})
    monkeypatch.setattr(f"{BINDING}.compile_activation_graph", lambda: graph)
    with pytest.raises(RuleError, match=r"'land_cover\.bldgs\.height' stands for"):
        _bind("land_cover.bldgs.height > 1")


@pytest.mark.parametrize(
    ("name", "said"),
    [
        ("land_cover.bldg.sfr", "there is no value"),
        ("canopy_height", "which is calculated"),
        ("snow_use", "there is no value 'snow_use'"),
    ],
)
def test_an_example_gives_what_a_file_has(name, said):
    with pytest.raises(RuleError, match=f"^rule 'made_up': .*{said}"):
        _bind("z > 1", passes={name: 1})


def test_an_example_is_placed_as_in_the_file():
    site = "sites[0].properties"
    water = "stebbs.profile_flow_hot_water"
    for name, places in {
        "land_cover.bldgs.sfr": [f"{site}.land_cover.bldgs.sfr"],
        "snow": ["model.physics.snow"],
        "vertical_layers.height": [f"{site}.vertical_layers.height"],
        "initial_states.paved.soilstore": ["sites[0].initial_states.paved.soilstore"],
        "model.control.tstep": ["model.control.tstep"],
        "building_archetype.envelope": [f"{site}.building_archetype.envelope"],
        "vertical_layers.walls[i].alb": [f"{site}.vertical_layers.walls[i].alb"],
        "land_cover.surface.lai.lai_max": [
            f"{site}.land_cover.{surface}.lai.lai_max"
            for surface in ("evetr", "dectr", "grass")
        ],
        f"{water}.holiday.144": [f"{site}.{water}.holiday.144"],
        f"{water}.holiday": [f"{site}.{water}.holiday.{n}" for n in range(1, 145)],
    }.items():
        assert list(places_in_file(name)) == places
    assert len(places_in_file(water)) == 288


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("all_sites.no_such <= 1", "only all_sites. with same_gridiv, "),
        ("all_sites.same_gridiv[i] <= 1", "there is no list"),
    ],
)
def test_what_is_no_value_of_all_sites_is_refused(condition, said):
    with pytest.raises(RuleError, match=re.escape(said)):
        _bind(condition)
    with pytest.raises(RuleError, match="of all sites together and of one site"):
        _bind("all_sites.same_gridiv <= 1", when="z > 10")


def test_an_example_can_give_each_site_its_own_value():
    name = "all_sites[i].land_cover.paved.sfr"
    assert places_in_file(name) == ("sites[i].properties.land_cover.paved.sfr",)
    assert places_in_file("all_sites[i].gridiv") == ("sites[i].gridiv",)
    for wrong in ("all_sites[i].tstep", "all_sites[i].storage_heat"):
        with pytest.raises(RuleError):
            places_in_file(wrong)
    sites = sample_for({name: [0.1, 0.2, 0.3], "z": 40})["sites"]
    assert [site["gridiv"] for site in sites] == [1, 2, 3]
    assert [site["properties"]["z"] for site in sites] == [40, 40, 40]
    fractions = [s["properties"]["land_cover"]["paved"]["sfr"] for s in sites]
    assert fractions == [0.1, 0.2, 0.3]
    # Numbers that the example gives itself stay.
    sites = sample_for({"all_sites[i].gridiv": [4, 4]})["sites"]
    assert [site["gridiv"] for site in sites] == [4, 4]


def test_an_example_changes_the_sample_there():
    walls = "building_archetype.envelope.wall"
    water = "stebbs.profile_flow_hot_water"
    config = sample_for({
        f"{walls}[i].thickness": [0.1, 0.2],
        f"{water}.holiday.2": 0.7,
        water: 0.5,
    })
    site = config["sites"][0]["properties"]
    layers = site["building_archetype"]["envelope"]["wall"]
    assert [layer["thickness"] for layer in layers] == [0.1, 0.2]
    assert [site["stebbs"]["profile_flow_hot_water"]["holiday"][n] for n in "123"] == [
        *(0.5, 0.7, 0.5)
    ]


def test_nothing_else_in_the_package_imports_the_rules():
    own = {"rule", "rule_file", "rule_binding", "rule_check"}
    users = set()
    for path in SOURCE.rglob("*.py"):
        for node in ast.walk(ast.parse(path.read_text(encoding="utf-8"))):
            if isinstance(node, ast.ImportFrom | ast.Import):
                names = {alias.name for alias in node.names}
                modules = {*names, getattr(node, "module", None) or ""}
                if own & {module.rpartition(".")[2] for module in modules}:
                    users.add(path.stem)
    # The hidden option of ``suews validate`` that compares them with its report, and
    # the setting that lets them decide, which imports them only where it is chosen.
    assert users <= own | {"check_differences", "deciding_rules"}


def test_the_build_installs_every_rule_file():
    listed = (SOURCE / "meson.build").read_text(encoding="utf-8")
    files = list((SOURCE / "data_model" / "rules").iterdir())
    data = [path.name for path in files if path.suffix in {".py", ".yml"}]
    assert "roughness.yml" in data
    assert [n for n in data if f"'data_model/rules/{n}'" not in listed] == []
