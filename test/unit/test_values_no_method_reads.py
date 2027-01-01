"""What a file says that none of its chosen methods reads (gh#3584).

Neither the present functions nor the rules may stop the file for it. With methods that
do read the value, both still do.

Each case runs with both settings of ``SUEWS_VALIDATOR``. The table of examples in
``test_validator_rule_examples.py`` runs with the default setting only, where initial
snow values and ``.nan`` were never judged this way; so the examples of the issue on
those, and the one on a mark that no longer stops the file, stand here.
"""

from edited_sample import sample_for
import pytest

from supy._run_rust import config_to_engine_yaml  # ruff: ignore[import-private-name]
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import engine

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

NAN = float("nan")
COVER, STATES = "land_cover.", "initial_states."
ENVELOPE = "building_archetype.envelope"
EHC = {
    "storage_heat": "ehc",
    "building_archetype.area_wall_external": 200.0,
    "building_archetype.area_footprint": 100.0,
}
SPARTACUS = {"net_radiation": {"spartacus": {"ldown": "air"}}}
WITH_SNOW = {"snow": "enabled"}
WITHOUT_PLANTS = {
    f"{COVER}paved.sfr": 0.48,
    **{f"{COVER}{surface}.sfr": 0 for surface in ("evetr", "dectr", "grass")},
}


def _layer(**also):
    return {
        "thickness": 0.1,
        "conductivity": 1.0,
        "density": 1000.0,
        "specific_heat_capacity": 1000.0,
        **also,
    }


WALL_AND_ROOF = {ENVELOPE: {"wall": [_layer()], "roof": [_layer()]}}
TOO_FEW = {ENVELOPE: {"wall_by_height": [[_layer()], [_layer()]]}}
NO_THICKNESS = [0.0, 0.1, 0.1, 0.1, 0.1]

# What is wrong, methods that do not read it, methods that do, and the check that speaks.
NOT_READ = {
    "walls for two of three heights, DyOHM": (
        TOO_FEW,
        {"storage_heat": "dyohm"},
        {**EHC, **SPARTACUS},
        "building_envelope_layers",
    ),
    "walls for two of three heights, EHC without SPARTACUS": (
        TOO_FEW,
        EHC,
        {**EHC, **SPARTACUS},
        "building_envelope_layers",
    ),
    "a layer of buildings without thickness": (
        {**EHC, f"{COVER}bldgs.thermal_layers.dz": NO_THICKNESS},
        WALL_AND_ROOF,
        {},
        "thermal_layers_positive",
    ),
    "a layer of buildings without thickness, wall alone": (
        {**EHC, f"{COVER}bldgs.thermal_layers.dz": NO_THICKNESS},
        WALL_AND_ROOF,
        {ENVELOPE: {"wall": [_layer()]}},
        "thermal_layers_positive",
    ),
    "layers of walls without thickness": (
        {
            **EHC,
            **SPARTACUS,
            "vertical_layers.walls[i].thermal_layers.dz": [NO_THICKNESS] * 3,
        },
        {ENVELOPE: {"wall": [_layer()]}},
        {ENVELOPE: {"roof": [_layer()]}},
        "thermal_layers_positive",
    ),
    **{
        f"{field} of {value} at the start": (
            {STATES + field: value},
            {},
            WITH_SNOW,
            "pydantic_model",
        )
        for field, value in (
            ("paved.snowfrac", 2),
            ("bldgs.icefrac", 2),
            ("evetr.snowpack", -1),
            ("dectr.snowwater", -1),
            ("water.snowdens", -1),
            ("snowalb", 2),
        )
    },
}

HEAT, CO2 = "anthropogenic_emissions.heat.", "anthropogenic_emissions.co2."
L11, J11 = {"emissions": {"heat": "L11"}}, {"emissions": {"heat": "J11"}}
WITH_CO2 = {
    "emissions": {
        "heat": "J11",
        "co2": {"anthropogenic": "detailed", "biogenic": "rectangular"},
    }
}
DETAILED = {"emissions": {"heat": "L11", "co2": {"anthropogenic": "detailed"}}}
ALL_DAYS = {f"irrigation.daywat.{day}": 1.0 for day in ("monday", "friday")}
NO_DAY = {
    f"irrigation.daywat.{day}": 0.0
    for day in (
        "monday",
        "tuesday",
        "wednesday",
        "thursday",
        "friday",
        "saturday",
        "sunday",
    )
}

# Without these, `.nan` stopped a file only with SUEWS_VALIDATOR=graph.
NO_NUMBER = {
    **{f"{HEAT}{f}.holiday": (L11, J11) for f in ("qf_a", "qf_b", "qf_c")},
    f"{HEAT}popdensdaytime.holiday": (L11, J11),
    f"{HEAT}ah_min.holiday": (J11, L11),
    f"{HEAT}ah_slope_heating.holiday": (J11, L11),
    f"{HEAT}ah_slope_cooling.holiday": (J11, {"emissions": {"heat": "L11_updated"}}),
    f"{HEAT}qf0_beu.holiday": (J11, WITH_CO2),
    **{
        CO2 + field: (J11, WITH_CO2)
        for field in (
            "emission_co2_point_source",
            "emission_factor_co2_fuel",
            "emission_factor_co2_vehicle.holiday",
            "emission_co2_metabolism_max",
            "emission_co2_metabolism_min",
            "emission_factor_energy_vehicle",
        )
    },
    f"{CO2}traffic_rate.holiday": (J11, DETAILED),
    f"{CO2}type_traffic_rate": (J11, DETAILED),
    "irrigation.h_maintain": (NO_DAY, ALL_DAYS),
    "irrigation.internalwateruse_h": (NO_DAY, ALL_DAYS),
    "irrigation.daywatper.friday": (NO_DAY, ALL_DAYS),
    # Without plants these together move five columns of the debug output and nothing
    # else, so they count as read; the run does without them, and takes null for `.nan`.
    **{
        f"conductance.{field}": (WITHOUT_PLANTS, {})
        for field in (
            "g_max",
            "g_k",
            "g_q_base",
            "g_q_shape",
            "g_t",
            "g_sm",
            "kmax",
            "s1",
            "s2",
            "th",
            "tl",
        )
    },
}


@pytest.fixture(params=["functions", "graph"], autouse=True)
def _each_system(request, monkeypatch):
    monkeypatch.setenv("SUEWS_VALIDATOR", request.param)


def _told(changes, severity="ERROR") -> set[str]:
    result = engine.ValidationEngine().validate(sample_for(changes), mode="dev")
    return {
        finding["rule_id"]
        for finding in result.findings
        if finding["severity"] == severity
    }


@pytest.mark.parametrize("case", NOT_READ)
def test_a_value_that_no_method_reads_stops_no_file(case):
    wrong, without, reading, check = NOT_READ[case]
    assert not _told({**wrong, **without})
    assert check in _told({**wrong, **reading})


@pytest.mark.parametrize("field", NO_NUMBER)
def test_no_number_in_a_field_that_no_method_reads_stops_no_file(field):
    without, reading = NO_NUMBER[field]
    assert not _told({**without, field: NAN})
    assert _told({**reading, field: NAN})


def test_layers_that_the_envelope_replaces_do_not_reach_the_run():
    def handed_over(changes):
        return config_to_engine_yaml(SUEWSConfig(**sample_for(changes)))

    described = {**EHC, **WALL_AND_ROOF}
    with_them = {**described, f"{COVER}bldgs.thermal_layers.dz": NO_THICKNESS}
    assert handed_over(with_them) == handed_over(described)


@pytest.mark.parametrize("storage_heat", ["ehc", "dyohm"])
def test_a_fault_in_the_envelope_hides_none_in_other_layers(storage_heat):
    changes = {
        **EHC,
        "storage_heat": storage_heat,
        ENVELOPE: {"wall": [_layer(thickness=0)], "roof": [_layer()]},
        f"{COVER}paved.thermal_layers.dz": NO_THICKNESS,
    }
    assert _told(changes) == {"pydantic_model", "thermal_layers_positive"}


@pytest.mark.parametrize("part", ["wall", "window"])
def test_two_marks_for_insulation_are_a_warning(part):
    # No method reads the mark, also not where it reads the layers.
    marked = {
        ENVELOPE: {**WALL_AND_ROOF[ENVELOPE], part: [_layer(insulation=True)] * 2}
    }
    assert not _told({**EHC, **marked})
    assert "building_envelope_layers" in _told({**EHC, **marked}, "WARNING")
    assert not _told(marked)


# The first three are from the text of the issue, the others are from a reader who had
# only that text. The reader took ``.nan`` in an initial snow value to be fine with snow
# off; the data model refuses it on loading in both settings, and the text now says so.
EXAMPLES = {
    "snow on, within the limits": ({**WITH_SNOW, STATES + "paved.snowfrac": 0.5}, None),
    "snow on, beyond the limits": (
        {**WITH_SNOW, STATES + "paved.snowfrac": 2},
        {"pydantic_model"},
    ),
    "snow off, beyond the limits": ({STATES + "paved.snowfrac": 2}, None),
    "snow on, all covered": ({**WITH_SNOW, STATES + "paved.snowfrac": 1.0}, None),
    "snow on, absent trees": (
        {**WITH_SNOW, STATES + "evetr.snowfrac": 2},
        {"pydantic_model"},
    ),
    "snow off, no number": ({STATES + "paved.snowfrac": NAN}, {"pydantic_model"}),
    "no number in a coefficient of OHM": (
        {f"{COVER}paved.ohm_coef.summer_dry.a1": NAN},
        {"invalid_field_value"},
    ),
    "no number for CO2 of plants": ({f"{COVER}dectr.beta_bio_co2": NAN}, None),
    "no number for people at night": (
        {f"{HEAT}popdensnighttime": NAN},
        {"pydantic_model", "anthropogenic_emission_inputs_present"},
    ),
}


@pytest.mark.parametrize("example", EXAMPLES)
def test_the_examples_for_the_issue_hold(example):
    changes, checks = EXAMPLES[example]
    told = _told(changes)
    assert told & checks if checks else not told
