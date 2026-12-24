"""Document, kernel and live-model checks for emissions and hourly profiles."""

import pytest

from supy.data_model import SUEWSConfig
from supy.data_model.validation.applicability import decide_rule_applicability
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.rules.emissions import (
    check_hourly_profile,
    emission_errors,
    missing_co2_parameters,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

HOURLY = "hourly_profile_complete"
HEAT = "anthropogenic_emission_inputs_present"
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
        return _context(props, **physics)

    def check(value):
        return _findings(HOURLY, context(value, snow="enabled", water_use="modelled"))

    assert not check({})
    assert not check(_days())
    for raw, match in [
        (None, "is missing"),
        ("flat", "must be a mapping"),
        ({"working_day": {}}, "missing hours"),
        ({"holiday": None}, "holiday is missing"),
    ]:
        unread = context(raw, emissions="observed", water_use="observed")
        assert not RulesRegistry.get_metadata(HOURLY).applies(unread.view)
        issues = check(raw)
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
    profile = cfg.sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr
    profile.working_day["01"] = profile.working_day.pop("1")
    cfg.validate_hourly_profile_hours()
    assert list(profile.working_day) == [str(i) for i in range(1, 25)]
    profile.working_day.pop("3")
    raw = {"working_day": profile.working_day, "holiday": profile.holiday}
    errors, _ = check_hourly_profile("test site", AH, raw, active=True, em_code=2)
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
    assert (
        decide_rule_applicability(RulesRegistry.get_metadata(rule), ctx.view).value
        == "does_not_apply"
    )


def test_hourly_day_night_and_traffic_digits():
    path = f"{ANTHRO}.heat.popprof_24hr"
    assert (
        "[1.0, 2.0]"
        in _findings(HOURLY, _context(_props(path, _days("2.1"))))[0].message
    )
    assert (
        "plain numbers"
        in _findings(HOURLY, _context(_props(AH, _days(True))))[0].message
    )
    props = _props(TRAFFIC, _days(None))
    assert not _findings(HOURLY, _context(props, emissions={"heat": "J11"}))
    assert "are null" in _findings(HOURLY, _context(props, emissions={"heat": "L11", "co2": {"anthropogenic": "detailed"}}))[0].message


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


@pytest.mark.parametrize("value", [None, "-1", float("nan"), float("inf")])
def test_heat_applies_reports(value):
    path = f"{ANTHRO}.heat.popdensnighttime"
    assert _findings(HEAT, _context(_props(path, value)))
    assert not _findings(HEAT, _context(_props(path, "0.5")))


def test_scalar_model_and_summary_parity():
    cfg = SUEWSConfig(sites=[_MINIMAL_SITE])
    anthro = cfg.sites[0].properties.anthropogenic_emissions
    anthro.heat.popdensnighttime = -1.0
    raw = {"popdensnighttime": -1.0}
    expected = emission_errors("test site", raw, {}, active=True)
    with pytest.raises(ValueError, match="popdensnighttime") as exc:
        cfg.validate_scheme_gated_parameters()
    assert (
        [str(exc.value)]
        == list(expected.values())
        == [r.message for r in _findings(HEAT, _context({ANTHRO: {"heat": raw}}))]
    )
    before = cfg._validation_summary["total_warnings"]
    assert cfg._check_co2_params(anthro.co2, "test site")
    issues = _findings(CO2, _context({}))
    assert cfg._validation_summary["total_warnings"] - before == len(issues) == 3
    assert all(issue.status == "WARNING" for issue in issues)
    assert [issue.message for issue in issues] == cfg._validation_summary[
        "detailed_messages"
    ][-3:]
    assert not _findings(
        CO2,
        _context({
            ANTHRO: {
                "co2": dict.fromkeys(missing_co2_parameters("test site", {}), "0.5")
            }
        }),
    )


@pytest.mark.parametrize("surface", [{}, {"sfr": "0.02"}, {"sfr": {"value": "0.02"}}])
def test_biogenic_surface_defaults_and_thresholds(surface):
    ctx = _context(
        {"land_cover": {"grass": surface, "evetr": None}},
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
                "dectr": {"sfr": None},
            }
        },
        emissions={"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "rectangular"}},
        leaf_area_index="observed",
    )
    fields = {i.parameter for i in _findings(BIO, ctx)}
    assert ("land_cover.grass.resp_a" in fields) is read
    assert "land_cover.grass.alpha_bio_co2" in fields
    assert not any("dectr" in field for field in fields)


def test_lai_independent_of_emissions_and_model_parity():
    cfg = SUEWSConfig(sites=[_MINIMAL_SITE])
    grass = cfg.sites[0].properties.land_cover.grass
    issues = cfg._iter_vegetated_scheme_issues(
        0,
        "test site",
        "grass",
        grass,
        biogenic_family=None,
        emissions_method=0,
        require_lai_power=True,
        veg_sfr_total=3 / 7,
    )
    results = _findings(
        BIO,
        _context(
            {"land_cover": {"grass": {}, "dectr": None, "evetr": None}}, emissions="observed"
        ),
    )
    assert len(results) == 4
    assert [r.message for r in results] == [issue["error_text"] for issue in issues]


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


def test_inactive_snow_over_water_and_default_non_water_surface():
    props = {
        "snow": {"snow_profile_24hr": None},
        "land_cover": {
            name: {"sfr": "0"}
            for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
        },
    }
    assert not _findings(HOURLY, _context(props, snow="enabled"))
    props["land_cover"]["paved"] = {}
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


@pytest.mark.parametrize("emissions", [0, 12])
@pytest.mark.parametrize("selector", [999, "unknown"])
def test_invalid_lai_option_blocks_only_what_needs_it(emissions, selector):
    from supy.data_model.validation.applicability import decide_rule_applicability

    ctx = _context(
        {"land_cover": {"grass": {"sfr": 0.5}}},
        emissions=emissions,
        leaf_area_index=selector,
    )
    invalid_out = {}
    decision = decide_rule_applicability(
        RulesRegistry.get_metadata(BIO), ctx.view, invalid_out=invalid_out
    )
    assert "model.physics.leaf_area_index" in invalid_out
    if emissions == 12:
        assert decision.value == "applies"
    else:
        assert decision.value == "unknown"
        assert decision.blocked_by == ("model.physics.leaf_area_index",)
    fields = {i.parameter for i in RulesRegistry.rules[BIO](ctx)}
    assert not any("lai_power" in field for field in fields)
    assert ("land_cover.grass.alpha_bio_co2" in fields) == (emissions == 12)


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
