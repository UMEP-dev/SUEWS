"""Check model.control catalogue guards and exact model diagnostic parity."""

import warnings

from pydantic import ValidationError
import pytest

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import (
    ModelControl,
    OutputControl,
    OutputTimestampReference,
    check_stream_chunk,
)
from supy.data_model.core.type import RefValue
from supy.data_model.validation.applicability import decide_rule_applicability
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.pipeline.document import deep_freeze
from supy.data_model.validation.rules.advisory import (
    check_observed_ldown_sample_forcing,
    check_output_provisional_groups,
)
from supy.data_model.validation.rules.hard_invariants import (
    OutputSiteClock,
    check_output_daylight_timezone,
    check_output_frequency_timestep,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

RADIATION = "net_radiation_observed_ldown_sample_forcing"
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


def _findings(rule, control, *, sites=None, radiation=3):
    context = ValidationContext({
        "model": {"control": control, "physics": {"net_radiation": radiation}},
        "sites": sites or [],
    })
    assert RulesRegistry.get_metadata(rule).applies(context.view)
    return [(r.status, r.message) for r in RulesRegistry.rules[rule](context)]


@pytest.mark.parametrize(
    "rule", ["output_stream_chunk", "output_daylight_timezone", RADIATION]
)
def test_not_applicable(rule):
    context = ValidationContext({
        "model": {
            "control": {"output": {"stream_chunk": None}},
            "physics": {"net_radiation": {"value": 3}},
        }
    })
    assert not RulesRegistry.get_metadata(rule).applies(context.view)


@pytest.mark.parametrize(
    ("freq", "clock", "source", "match"),
    [
        (2100, "follow", None, "divides one day"),
        (3600, "daylight", None, "on the forcing clock"),
        (3600, "utc", "local_standard_time", "local_standard_time"),
    ],
)
def test_stream_chunk_applies_reports(freq, clock, source, match):
    output = {"stream_chunk": 1, "freq": freq, "timestamp_reference": clock}
    control = {"output": output}
    with pytest.raises(ValueError, match=match) as kernel:
        check_stream_chunk(freq, clock, source)
    with pytest.raises(ValidationError) as model:
        if source is None:
            OutputControl(**output)
        else:
            ModelControl(**control)
    message = str(kernel.value)
    assert str(model.value.errors()[0]["ctx"]["error"]) == message
    assert _findings("output_stream_chunk", control) == [("ERROR", message)]


@pytest.mark.parametrize("freq", [None, 86400])
def test_stream_chunk_applies_quiet(freq):
    control = {
        "output": {"stream_chunk": 2, "freq": freq, "timestamp_reference": "utc"},
        "forcing": {"timestamp_reference": {"value": "utc"}},
    }
    check_stream_chunk(freq, "utc", "utc")
    ModelControl(**control)
    assert not _findings("output_stream_chunk", control)


def test_groups_applies_reports():
    groups = ["STEBBS", "BEERS", "BEERS"]
    message = check_output_provisional_groups(groups, False)
    assert message and "BEERS, STEBBS" in message
    with pytest.warns(UserWarning, match="provisional group") as caught:
        OutputControl(groups=groups)
    assert str(caught[0].message) == message
    assert _findings("output_provisional_groups", {"output": {"groups": groups}}) == [
        ("WARNING", message)
    ]


@pytest.mark.parametrize(
    ("groups", "include"), [(["BEERS"], True), (["SUEWS"], False), (None, False)]
)
def test_groups_applies_quiet(groups, include):
    output = {"groups": groups, "include_provisional": include}
    assert check_output_provisional_groups(groups, include) is None
    with warnings.catch_warnings():
        warnings.simplefilter("error", UserWarning)
        OutputControl(**output)
    assert not _findings("output_provisional_groups", {"output": output})


@pytest.mark.parametrize(
    ("freq", "match"), [(0, "positive"), (-300, "positive"), (301, "multiple")]
)
def test_frequency_applies_reports(freq, match):
    control = {"tstep": {"value": 300}, "output": {"freq": freq}}
    with pytest.raises(ValueError, match=match) as kernel:
        check_output_frequency_timestep(freq, 300)
    with pytest.raises(ValidationError) as model:
        SUEWSConfig(sites=[{}], model={"control": control})
    message = str(kernel.value)
    assert message in str(model.value.errors()[0]["ctx"]["error"]).splitlines()
    assert _findings("output_frequency_timestep", control) == [("ERROR", message)]


@pytest.mark.parametrize("freq", [None, 300, 600])
def test_frequency_applies_quiet(freq):
    control = {"output": {"freq": freq}}
    check_output_frequency_timestep(freq, 300)
    SUEWSConfig(sites=[_MINIMAL_SITE], model={"control": control})
    assert not _findings("output_frequency_timestep", control)


def test_daylight_applies_reports_warning_and_combined_error():
    control = {"output": {"timestamp_reference": "daylight"}}
    sites = [
        {"name": "West", "properties": {"timezone": {"value": 0}}},
        {"name": "East", "gridiv": 2, "properties": {"timezone": 1}},
    ]
    notices, error = check_output_daylight_timezone(
        "daylight",
        [
            OutputSiteClock("West", 0, None, None),
            OutputSiteClock("East", 1, None, None),
        ],
    )
    assert error and "West:" in error and "; East:" in error
    assert len(notices) == 1
    with pytest.raises(ValidationError) as model:
        SUEWSConfig(sites=sites, model={"control": control})
    assert error in str(model.value.errors()[0]["ctx"]["error"]).splitlines()
    assert _findings("output_daylight_timezone", control, sites=sites) == [
        ("WARNING", notices[0]),
        ("ERROR", error),
    ]


def test_daylight_applies_quiet():
    control = {"output": {"timestamp_reference": "daylight"}}
    sites = [
        {
            "name": "East",
            "properties": {
                **_SITE_SCALARS,
                "timezone": 1,
                "anthropogenic_emissions": {"startdls": {"value": 86}, "enddls": 303},
            },
        }
    ]
    assert check_output_daylight_timezone(
        "daylight", [OutputSiteClock("East", 1, 86, 303)]
    ) == ([], None)
    with warnings.catch_warnings():
        warnings.filterwarnings("error", message=".*zero UTC offset")
        SUEWSConfig(sites=sites, model={"control": control})
    assert not _findings("output_daylight_timezone", control, sites=sites)


@pytest.mark.parametrize(
    "filename", ["SAMPLE_FORCING.TXT", ["met.txt", "test_forcing.txt"]]
)
def test_radiation_applies_reports(filename):
    control = {"forcing": {"file": {"value": filename}}}
    radiation = {"narp": {"ldown": "observed"}}
    message = check_observed_ldown_sample_forcing(1, filename)
    assert message and "observed Ldown" in message
    assert "model.physics.net_radiation: {narp: {ldown: observed}}" in message
    assert "NetRadiationMethod" not in message
    assert "net_radiation: {narp: {ldown: air}}" in message
    assert "renaming the file" in message
    with pytest.warns(UserWarning, match="observed Ldown") as caught:
        SUEWSConfig(
            sites=[_MINIMAL_SITE],
            model={"control": control, "physics": {"net_radiation": radiation}},
        )
    assert message in [str(w.message) for w in caught]
    assert _findings(RADIATION, control, radiation=radiation) == [("WARNING", message)]


def test_radiation_applies_quiet():
    control = {"forcing": {"file": "observations.txt"}}
    assert check_observed_ldown_sample_forcing(1, "observations.txt") is None
    assert check_observed_ldown_sample_forcing(3, "forcing.txt") is None
    with warnings.catch_warnings():
        warnings.filterwarnings("error", message=".*observed Ldown.*")
        SUEWSConfig(
            sites=[_MINIMAL_SITE],
            model={"control": control, "physics": {"net_radiation": 1}},
        )
    assert not _findings(RADIATION, control, radiation={"value": 1})


@pytest.mark.parametrize(
    "off,on", [(0, 1), ("false", "true"), ("NO", "Yes"), ("off", "ON"), ("0", "1")]
)
def test_document_provisional_opt_in(off, on):
    output = {"groups": ["BEERS"], "include_provisional": off}
    assert _findings("output_provisional_groups", {"output": output}) == [
        ("WARNING", check_output_provisional_groups(["BEERS"], False))
    ]
    output["include_provisional"] = on
    assert not _findings("output_provisional_groups", {"output": output})


def test_document_local_standard_time():
    reference = "local_standard_time"
    findings = _findings(
        "output_daylight_timezone",
        {"output": {"timestamp_reference": reference}},
        sites=[{"name": "UTC", "properties": {"timezone": {"value": "0"}}}],
    )
    assert len(findings) == 1
    assert findings[0][0] == "WARNING" and reference in findings[0][1]


@pytest.mark.parametrize(
    "rule",
    [
        "output_stream_chunk",
        "output_daylight_timezone",
        RADIATION,
        "rsl_building_frontal_area",
        "physics_scheme_fields_present",
        "vegetation_lai_max_positive",
        "drainage_coefficients",
        "land_cover_parameters_present",
        "soil_observation_consistency",
        "stebbs_blocks_present",
        "stebbs_ten_minute_profiles_complete",
        "same_surface_property_uniform",
    ],
)
def test_applicability_is_the_same_on_document_and_view(rule):
    meta = RulesRegistry.get_metadata(rule)
    assert meta.when is not None
    active = {
        "model": {
            "control": {
                "output": {"stream_chunk": "month", "timestamp_reference": "daylight"}
            },
            "physics": {
                "net_radiation": 1,
                "roughness_sublayer": 2,
                "storage_heat": 6,
                "soil_moisture": 1,
                "stebbs": {"enabled": True, "same_albedo_wall": 1},
            },
        },
        "sites": [{"properties": {"land_cover": {"grass": {"sfr": 1}}}}],
    }
    for data in (active, {}):
        view = ValidationContext(data).view
        assert decide_rule_applicability(meta, data) == decide_rule_applicability(
            meta, view
        )


@pytest.mark.parametrize("freq,tstep", [("301.0", 300), (301, "300.0")])
def test_output_interval_written_as_a_decimal(freq, tstep):
    control = {"tstep": {"value": tstep}, "output": {"freq": freq}}
    with pytest.raises(ValidationError, match="multiple"):
        SUEWSConfig(sites=[{}], model={"control": control})
    assert "multiple" in _findings("output_frequency_timestep", control)[0][1]
    if isinstance(freq, str):
        control["output"]["stream_chunk"] = "month"
        assert "divides" in _findings("output_stream_chunk", control)[0][1]


@pytest.mark.parametrize(
    "value", [float("nan"), float("inf"), 1.5, "1.5", "NaN", "Inf"]
)
def test_output_interval_that_is_no_integer_is_left_to_the_model(value):
    assert not _findings("output_frequency_timestep", {"output": {"freq": value}})


@pytest.mark.parametrize("value", [True, False])
def test_boolean_frequency_is_read_as_a_number(value):
    """A lax ``Optional[int]`` reads true as 1 and false as 0, as the model does."""
    control = {"output": {"freq": value}}
    with pytest.raises(ValidationError) as caught:
        SUEWSConfig(sites=[{}], model={"control": control})
    findings = _findings("output_frequency_timestep", control)
    assert findings and findings[0][0] == "ERROR"
    assert findings[0][1] in str(caught.value)


@pytest.mark.parametrize("step", [False, {"value": False}])
def test_false_timestep_is_an_error(step):
    assert (
        _findings(
            "output_frequency_timestep", {"tstep": step, "output": {"freq": 3600}}
        )[0][0]
        == "ERROR"
    )


@pytest.mark.parametrize(
    "freq,source,match",
    [(2100, None, "divides one day"), (3600, RefValue("utc"), "utc")],
)
def test_stream_chunk_needs_whole_days_on_one_clock(freq, source, match):
    control = {
        "output": {
            "stream_chunk": 1,
            "freq": freq,
            "timestamp_reference": "local_standard_time",
        },
        "forcing": {"timestamp_reference": source},
    }
    findings = _findings("output_stream_chunk", control)
    assert len(findings) == 1 and match in findings[0][1]


def test_stream_chunk_rule_skips_a_wrapped_output_block():
    output = {"value": {}, "stream_chunk": 1, "freq": 2100}
    context = ValidationContext({"model": {"control": {"output": output}}})
    assert not RulesRegistry.get_metadata("output_stream_chunk").applies(context.view)


@pytest.mark.parametrize("frozen", [False, True])
@pytest.mark.parametrize(
    "rule,clock",
    [
        ("output_stream_chunk", OutputTimestampReference.LOCAL_STANDARD_TIME),
        ("output_daylight_timezone", OutputTimestampReference.DAYLIGHT),
    ],
)
def test_output_clock_given_as_an_enum(rule, clock, frozen):
    def findings(reference):
        control = {
            "output": {
                "stream_chunk": 1,
                "freq": 3600,
                "timestamp_reference": reference,
            },
            "forcing": {"timestamp_reference": RefValue("utc")},
        }
        return _findings(rule, control, sites=[{"properties": {"timezone": 1}}])

    expected = findings(clock.value)
    assert any(status == "ERROR" for status, _ in expected)
    assert findings(deep_freeze(clock) if frozen else clock) == expected
