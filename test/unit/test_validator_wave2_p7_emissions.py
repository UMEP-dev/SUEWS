"""Document, kernel and live-model checks for emissions and hourly profiles."""

import pytest

from supy.data_model import SUEWSConfig
from supy.data_model.core.profile import HourlyProfile
from supy.data_model.validation.applicability import decide_rule_applicability
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.rules.emissions import (
    check_hourly_profile,
    emission_errors,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

HOURLY = "hourly_profile_complete"
HEAT = "anthropogenic_emission_inputs_present"
INPUTS = "anthropogenic_heat_inputs_present"
CO2 = "co2_parameters_present"
BIO = "biogenic_co2_inputs_present"
ANTHRO = "anthropogenic_emissions"
AH = f"{ANTHRO}.heat.ahprof_24hr"
TRAFFIC = f"{ANTHRO}.co2.profile_traffic_24hr"
_SITE_SCALARS = {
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
_MINIMAL_SITE = {"properties": _SITE_SCALARS}


def _context(props, **physics):
    return ValidationContext({
        "model": {"physics": physics},
        "sites": [{"properties": props, "gridiv": "23.0"}],
    })


def _findings(rule, context):
    assert (
        decide_rule_applicability(RulesRegistry.get_metadata(rule), context.view).value
        == "applies"
    )
    return RulesRegistry.rules[rule](context)


def _props(path, value):
    for key in reversed(path.split(".")):
        value = {key: value}
    return value


def _days(value="1.5"):
    return {
        day: {str(i): value for i in range(1, 25)} for day in ("working_day", "holiday")
    }


@pytest.mark.parametrize(
    "path",
    [
        AH,
        f"{ANTHRO}.heat.popprof_24hr",
        TRAFFIC,
        f"{ANTHRO}.co2.profile_human_activity_24hr",
        "snow.snow_profile_24hr",
        "irrigation.wuprofa_24hr",
        "irrigation.wuprofm_24hr",
    ],
)
def test_hourly_applies_reports_and_quiet(path):
    def context(value, **physics):
        props = _props(path, value)
        props.setdefault("irrigation", {})["daywat"] = {"monday": "1.0"}
        props.setdefault("land_cover", {}).setdefault("paved", {})["sfr"] = 1.0
        return _context(props, **physics)

    def check(value, rule=HOURLY):
        return _findings(
            rule,
            context(
                value,
                snow="enabled",
                water_use="modelled",
                emissions={
                    "heat": "L11",
                    "co2": {"anthropogenic": "detailed", "biogenic": "rectangular"},
                },
            ),
        )

    assert not check({})
    assert not check(_days())
    for raw, match in [
        (None, "is missing"),
        ("flat", "must be a mapping"),
        ({"working_day": {}}, "missing hours"),
        ({"holiday": None}, "holiday is missing"),
    ]:
        unread = context(raw, emissions="observed", water_use="observed")
        assert not _findings(HOURLY, unread)
        issues = check(raw)
        if path.startswith(ANTHRO) and raw is None:
            # These have no default; the rule for missing inputs owns them.
            assert not issues
            assert path in {issue.parameter for issue in check(raw, INPUTS)}
            continue
        if path == "snow.snow_profile_24hr" and not isinstance(raw, dict):
            assert not issues  # snow_block_present owns these two.
            continue
        assert any(match in issue.message for issue in issues)
        assert all(
            issue.parameter == path and issue.site_gridid == 23 for issue in issues
        )


def test_hourly_omitted_and_live_normalisation():
    assert not _findings(HOURLY, _context({}))
    # Loading accepts a missing profile that no scheme reads.
    unread = {"properties": {**_SITE_SCALARS, **_props(AH, None)}}
    SUEWSConfig(model={"physics": {"emissions": "observed"}}, sites=[unread])
    cfg = SUEWSConfig(sites=[_MINIMAL_SITE])
    profile = HourlyProfile()
    cfg.sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr = profile
    profile.working_day["01"] = profile.working_day.pop("1")
    cfg.validate_hourly_profile_hours()
    assert list(profile.working_day) == [str(i) for i in range(1, 25)]
    profile.working_day.pop("3")
    raw = {"working_day": profile.working_day, "holiday": profile.holiday}
    errors, _ = check_hourly_profile("test site", AH, raw, active=True, read=True)
    with pytest.raises(ValueError, match="missing hours") as exc:
        cfg.validate_hourly_profile_hours()
    assert errors == [("profile.incomplete", str(exc.value))]
    assert (
        [message for _, message in errors]
        == [str(exc.value)]
        == [r.message for r in _findings(HOURLY, _context(_props(AH, raw)))]
    )


@pytest.mark.parametrize("day", [{"01": 1, "1": 2}, {"-1": 1}, {"1": 1}])
def test_inactive_malformed_profile(day):
    ctx = _context(_props(AH, {"holiday": day}), emissions="observed")
    assert _findings(HOURLY, ctx)


@pytest.mark.parametrize("rule", [HOURLY, HEAT, CO2, BIO])
@pytest.mark.parametrize("method", [0, 7])
def test_not_applicable(rule, method):
    ctx = _context(
        {
            ANTHRO: {
                "heat": {"popdensnighttime": "TBD"},
                "co2": {"fraction_fossil_fuel_heating": "TBD"},
            },
            "snow": {"snow_profile_24hr": "TBD"},
            "irrigation": {"daywat": "TBD"},
        },
        emissions=method,
        leaf_area_index="observed",
        water_use="observed",
    )
    if rule in {HOURLY, HEAT}:  # They look for malformed values in any run.
        assert not _findings(rule, ctx)
        return
    assert (
        decide_rule_applicability(RulesRegistry.get_metadata(rule), ctx.view).value
        == "does_not_apply"
    )


def test_hourly_day_night_and_traffic_digits():
    path = f"{ANTHRO}.heat.popprof_24hr"
    detailed = {"heat": "L11", "co2": {"anthropogenic": "detailed"}}
    high = _context(_props(path, _days("2.1")), emissions=detailed)
    assert "[1.0, 2.0]" in _findings(HOURLY, high)[0].message
    assert (
        "plain numbers"
        in _findings(HOURLY, _context(_props(AH, _days(True))))[0].message
    )
    props = _props(TRAFFIC, _days(None))
    assert not _findings(HOURLY, _context(props, emissions={"heat": "J11"}))
    found = _findings(HOURLY, _context(props, emissions=detailed))
    assert "are null" in found[0].message


@pytest.mark.parametrize(
    "path,rule",
    [
        (AH, HEAT),
        (TRAFFIC, HEAT),
        ("snow.snow_profile_24hr", HOURLY),
        ("irrigation.wuprofm_24hr", HOURLY),
    ],
)
def test_inactive_nonfinite_profile(path, rule):
    days = _days()
    days["holiday"]["2"] = float("inf")
    ctx = _context(_props(path, days), emissions="observed")
    assert [r.message for r in _findings(rule, ctx)] == [
        f"test site: {path}.holiday.2 (inf) must be finite"
    ]


def _missing_inputs(context):
    """Return the values that the rule for missing inputs reports."""
    return {issue.parameter for issue in _findings(INPUTS, context)}


def test_a_null_density_is_a_missing_input():
    path = f"{ANTHRO}.heat.popdensnighttime"
    values = {"qf_a": {"working_day": 0.1, "holiday": 0.1}}
    for value, reported in ((None, True), ("0.5", False)):
        heat = {**values, "popdensnighttime": value}
        found = _missing_inputs(_context({ANTHRO: {"heat": heat}}))
        assert (path in found) is reported
        assert not _findings(HEAT, _context({ANTHRO: {"heat": heat}}))


@pytest.mark.parametrize("value", ["-1", float("nan"), float("inf")])
def test_heat_applies_reports(value):
    path = f"{ANTHRO}.heat.popdensnighttime"
    assert _findings(HEAT, _context(_props(path, value)))
    assert not _findings(HEAT, _context(_props(path, "0.5")))


@pytest.mark.parametrize("profile", [
        None,
        {"working_day": None, "holiday": None},
        _days(None),
    ])
def test_traffic_profile_is_asked_for_with_detailed_emissions_only(profile):
    detailed = {"heat": "J11", "co2": {"anthropogenic": "detailed"}}
    props = _props(TRAFFIC, profile)
    rule = INPUTS if profile is None else HOURLY
    found = _findings(rule, _context(props, emissions=detailed))
    assert {issue.parameter for issue in found} == {TRAFFIC}
    for unread in ({"heat": "J11"}, "observed"):
        unread_by = _context(props, emissions=unread)
        assert not _findings(HOURLY, unread_by)
        if unread != "observed":
            assert TRAFFIC not in _missing_inputs(unread_by)
    site = {"properties": {**_SITE_SCALARS, **props}}
    SUEWSConfig(model={"physics": {"emissions": "observed"}}, sites=[site])


@pytest.mark.parametrize("field", ["profile_traffic_24hr", "profile_human_activity_24hr"])
def test_a_day_without_hours_is_refused_where_the_run_uses_it(field):
    path = f"{ANTHRO}.co2.{field}"
    props = _props(path, {"working_day": {}, "holiday": {}})
    detailed = {"heat": "J11", "co2": {"anthropogenic": "detailed"}}
    found = _findings(HOURLY, _context(props, emissions=detailed))
    assert [issue.code for issue in found] == ["profile.incomplete"] * 2
    assert not _findings(HOURLY, _context(props, emissions={"heat": "J11"}))
    one_hour = _props(path, {"working_day": {"1": 1.0}, "holiday": {}})
    found = _findings(HOURLY, _context(one_hour, emissions={"heat": "J11"}))
    assert [issue.code for issue in found] == ["profile.incomplete"]


def test_scalar_model_parity():
    cfg = SUEWSConfig(sites=[_MINIMAL_SITE])
    anthro = cfg.sites[0].properties.anthropogenic_emissions
    anthro.heat.popdensnighttime = -1.0
    raw = {"popdensnighttime": -1.0}
    expected = emission_errors("test site", raw, {}, read=lambda field: True)
    with pytest.raises(ValueError, match="popdensnighttime") as exc:
        cfg.validate_scheme_gated_parameters()
    assert (
        [str(exc.value)]
        == list(expected.values())
        == [r.message for r in _findings(HEAT, _context({ANTHRO: {"heat": raw}}))]
    )


@pytest.mark.parametrize("surface", [{"sfr": "0.02"}, {"sfr": {"value": "0.02"}}])
def test_biogenic_values_are_asked_for_where_a_surface_has_an_area(surface):
    ctx = _context(
        {"land_cover": {"grass": surface, "evetr": {"sfr": 0}, "dectr": {"sfr": 0.1}}},
        emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}},
        leaf_area_index="observed",
    )
    params = {i.parameter for i in _findings(BIO, ctx)}
    assert "land_cover.grass.resp_a" in params
    assert "land_cover.dectr.resp_b" in params
    assert not any("evetr" in p or "lai_power" in p for p in params)


@pytest.mark.parametrize(
    "sfr,total_other,read",
    [("0.005", "0.005", True), ("0.004", "0.01", False), ("0.006", "0", False)],
)
def test_respiration_thresholds(sfr, total_other, read):
    ctx = _context(
        {
            "land_cover": {
                "grass": {"sfr": sfr},
                "evetr": {"sfr": total_other},
                "dectr": {"sfr": 0},
            }
        },
        emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}},
        leaf_area_index="observed",
    )
    fields = {i.parameter for i in _findings(BIO, ctx)}
    assert ("land_cover.grass.resp_a" in fields) is read
    assert "land_cover.grass.alpha_bio_co2" in fields
    assert not any("dectr" in field for field in fields)


@pytest.mark.parametrize(
    "biogenic,used",
    [
        ("rectangular", {"alpha", "beta"}),
        ("bellucco_local", {"alpha", "beta", "theta"}),
        ("bellucco_general", {"alpha", "beta", "theta"}),
        ("conductance", {"beta"}),
    ],
)
def test_light_response_is_asked_for_where_plants_have_an_area(biogenic, used):
    ctx = _context(
        {"land_cover": {"grass": {"sfr": 0.3}, "evetr": {"sfr": 0}, "dectr": {"sfr": 0}}},
        emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": biogenic}},
        leaf_area_index="observed",
    )
    asked_for = {
        i.parameter
        for i in _findings(BIO, ctx)
        if i.parameter.endswith(("alpha_bio_co2", "beta_bio_co2", "theta_bio_co2"))
    }
    assert asked_for == {f"land_cover.grass.{name}_bio_co2" for name in used}


def test_lai_power_is_read_whatever_the_emissions():
    results = _findings(
        BIO,
        _context(
            {"land_cover": {"grass": {"sfr": 0.3}, "dectr": None, "evetr": None}},
            emissions="observed",
        ),
    )
    assert {r.parameter.rpartition(".")[2] for r in results} == {
        "growth_gdd",
        "growth_lai",
        "senescence_lai",
        "senescence_sdd",
    }


@pytest.mark.parametrize(
    "key", ["fraction_fossil_fuel_heating", "fraction_fossil_fuel_non_heating"]
)
def test_co2_scalar_bounds_and_inactive_finiteness(key):
    path = f"{ANTHRO}.co2.{key}"
    assert not _findings(HEAT, _context(_props(path, {"value": "0.25"})))
    assert not _findings(HEAT, _context(_props(path, None)))
    for value in ["1.1", "-0.1"]:
        assert "in range" in _findings(HEAT, _context(_props(path, value)))[0].message
    ctx = _context(_props(path, {"value": float("nan")}), emissions="observed")
    assert "must be finite" in _findings(HEAT, ctx)[0].message


def test_co2_null_block_is_distinct_from_empty_and_omitted():
    assert not _findings(HEAT, _context({}))
    assert not _findings(HEAT, _context({ANTHRO: {"co2": {}}}))
    assert (
        "is required" in _findings(HEAT, _context({ANTHRO: {"co2": None}}))[0].message
    )


def test_inactive_snow_over_water_and_active_on_a_non_water_surface():
    props = {
        "snow": {"snow_profile_24hr": None},
        "land_cover": {
            name: {"sfr": "0"}
            for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
        },
    }
    assert not _findings(HOURLY, _context(props, snow="enabled"))
    props["land_cover"]["paved"] = {"sfr": "0.1"}
    ctx = _context(props, snow="enabled")
    assert not _findings(HOURLY, ctx)
    assert "snow.snow_profile_24hr" in _findings("snow_block_present", ctx)[0].message


@pytest.mark.parametrize(
    "path",
    [
        f"{ANTHRO}.heat.popdensnighttime",
        f"{ANTHRO}.co2.fraction_fossil_fuel_heating",
        f"{ANTHRO}.co2.fraction_fossil_fuel_non_heating",
    ],
)
def test_emission_boolean_contract(path):
    props = _props(path, True)
    SUEWSConfig.model_validate({"sites": [{"properties": {**_SITE_SCALARS, **props}}]})
    assert not _findings(HEAT, _context(props))


def test_observed_lai_skips_null_lai_power():
    ctx = _context(
        {
            "land_cover": {
                "grass": {"sfr": 1.0, "lai": {"lai_power": {"growth_lai": None}}}
            }
        },
        emissions="observed",
        leaf_area_index="observed",
    )
    lc_errors = [
        i
        for i in RulesRegistry.rules["land_cover"](ctx)
        if i.status == "ERROR" and "lai_power" in str(i.parameter)
    ]
    assert not lc_errors
