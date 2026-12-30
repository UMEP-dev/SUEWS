"""The first group checked by the rules of the data model: roughness and height.

The expected outcomes were written down before the check was built.
"""

from copy import deepcopy
import math
from pathlib import Path

import pytest
import yaml

from supy.data_model.core.rule import Comparison, Rule
from supy.data_model.rules import RULES
from supy.data_model.validation import rule_check
from supy.data_model.validation.read_conditions import Atom
from supy.data_model.validation.rule_check import (
    check_config,
    compile_rules,
    example,
    main,
    try_examples,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_SAMPLE = (
    Path(__file__).parents[2] / "src/supy/sample_data/sample_config.yml"
).read_text(encoding="utf-8")
_SITE = "sites[0].properties"
_ORDER = "roughness_length_below_displacement"
_ABOVE = "forcing_height_above_given_roughness"
_LOW = "forcing_height_low_for_mean_building"
_HEATED = "building_archetype.profile_setpoint_temperature_heating_air"
_COOLED = "building_archetype.profile_setpoint_temperature_cooling_air"
_SCHEDULED = {"stebbs.enabled": True, "stebbs.setpoint": "scheduled"}
_ANY = {"passes": [{}], "fails": [{}], "name": "on_trial"}


def _trial(condition, when=None, **changed):
    stated = {"message": "No.", "gives": "doubt", "source": "none"} | _ANY | changed
    return Rule(condition, when=when, **stated)


def _config(*left_out, physics=None, **given):
    """Return the sample with values of the site and options changed."""
    document = yaml.safe_load(_SAMPLE)
    properties = document["sites"][0]["properties"]
    for name in left_out:
        del properties[name]
    properties |= {name: {"value": value} for name, value in given.items()}
    document["model"]["physics"] |= physics or {}
    return document


def _found(report):
    """Return the rules, or else the places, of the findings by what they give."""
    found = {}
    for finding in report.findings:
        found.setdefault(finding.gives, set()).add(finding.rule or finding.paths[0])
    return found


def test_sample_has_no_finding():
    document = _config()
    before = deepcopy(document)
    report = check_config(document)
    assert (report.outcome, report.findings, report.not_checked) == (
        "no problem found",
        (),
        (),
    )
    assert document == before


def test_unusual_but_computable_value_is_a_doubt():
    report = check_config(_config(z0m_in=9, zdm_in=8))
    assert report.outcome == "runs with doubts"
    assert _found(report) == {"doubt": {_ORDER}}
    assert "z0m_in (9 m)" in str(report)
    assert "zdm_in (8 m)" in str(report)


def test_a_failed_rule_holds_back_no_other():
    report = check_config(_config(z=24, z0m_in=15))
    assert report.outcome == "cannot run"
    assert _found(report) == {
        "cannot run": {_ABOVE},
        "doubt": {_ORDER, _LOW},
    }
    assert not report.not_checked
    assert "above 29.22 m" in str(report)


def test_value_left_out_is_named_with_the_reason():
    report = check_config(_config("z0m_in"))
    assert report.outcome == "cannot run"
    assert _found(report) == {"cannot run": {f"{_SITE}.z0m_in"}}
    assert "because roughness_length_momentum is fixed" in report.findings[0].message
    assert {n.rule: n.needs for n in report.not_checked} == {
        _ORDER: (f"{_SITE}.z0m_in",),
        _ABOVE: (f"{_SITE}.z0m_in",),
    }


def test_unusable_value_gives_one_finding():
    report = check_config(_config(zdm_in="abc"))
    assert _found(report) == {"cannot run": {f"{_SITE}.zdm_in"}}
    assert {n.rule for n in report.not_checked} == {_ORDER, _ABOVE}


def test_unusable_value_does_not_hide_other_faults():
    report = check_config(_config(zdm_in="abc", z=21))
    assert _found(report) == {
        "cannot run": {f"{_SITE}.zdm_in", "forcing_height_above_canopy"},
        "doubt": {_LOW},
    }


@pytest.mark.parametrize("sublayer", ["most", "HF08", "variable"])
@pytest.mark.parametrize("method", ["variable", "macdonald", "lambdap_dependent"])
def test_values_that_are_not_used_are_not_judged(method, sublayer):
    physics = {"roughness_length_momentum": method, "roughness_sublayer": sublayer}
    for document in (
        _config(z0m_in=9, zdm_in=8, physics=physics),
        _config("z0m_in", "zdm_in", physics=physics),
    ):
        report = check_config(document)
        assert report.outcome == "no problem found", str(report)


@pytest.mark.parametrize("written", ["fixd", None])
def test_choice_that_is_missing_or_unknown_lists_the_choices(written):
    document = _config()
    del document["model"]["physics"]["roughness_length_momentum"]
    if written:
        document["model"]["physics"]["roughness_length_momentum"] = written
    report = check_config(document)
    assert report.outcome == "cannot run"
    assert len(report.findings) == 1
    assert "macdonald" in report.findings[0].message
    assert {_ORDER, _ABOVE} <= {n.rule for n in report.not_checked}


@pytest.mark.parametrize("sites", [[], None])
def test_no_site_is_not_reported_as_in_order(sites):
    assert check_config(_config() | {"sites": sites}).outcome == "cannot run"


def test_what_holds_a_rule_back_is_always_a_finding():
    document = _config()
    del document["sites"][0]["properties"]["land_cover"]
    report = check_config(document)
    named = {path for finding in report.findings for path in finding.paths}
    assert report.not_checked
    assert {path for n in report.not_checked for path in n.needs} <= named


def test_every_site_is_checked():
    document = _config()
    document["sites"].append(deepcopy(document["sites"][0]))
    document["sites"][1]["properties"]["z0m_in"] = {"value": 20}
    report = check_config(document)
    assert [f.paths[0] for f in report.findings] == ["sites[1].properties.z0m_in"]


def test_file_gives_the_report_and_an_exit_status(tmp_path, capsys):
    path = tmp_path / "site.yml"
    for document, status in ((_config(z0m_in=9, zdm_in=8), 0), (_config("z"), 1)):
        path.write_text(yaml.safe_dump(document), encoding="utf-8")
        assert main([str(path)]) == status
    shown = capsys.readouterr().out
    assert shown.isascii()
    assert "z is missing" in shown


@pytest.mark.parametrize(
    "condition",
    [
        "a",
        "a != b",
        "a < b < c",
        "a <",
        "1 < 2",
        "f(a) < b",
        "a / b < 1",
        "a[b] < 1",
        "-a < b",
        "a < 'x'",
        "a < True",
    ],
)
def test_condition_is_one_comparison(condition):
    with pytest.raises(ValueError):
        Comparison.read(condition)


@pytest.mark.parametrize(
    "changed",
    [
        {"message": " "},
        {"source": ""},
        {"gives": "error"},
        {"message": "{b} m"},
        {"passes": []},
        {"fails": []},
        {"name": "Not a name"},
    ],
)
def test_rule_has_to_say_something_and_rest_on_something(changed):
    stated = {"message": "No.", "gives": "doubt", "source": "a paper"} | _ANY | changed
    with pytest.raises(ValueError):
        Rule("a < 1", **stated)


def test_sum_and_product_are_worked_out():
    condition = Comparison.read("z > zdm + 2 * z0m")
    assert condition.names == ("z", "zdm", "z0m")
    assert condition.met({"z": 5.1, "zdm": 1, "z0m": 2})
    assert not condition.met({"z": 5.0, "zdm": 1, "z0m": 2})


def test_rounding_keeps_the_order_of_the_numbers():
    rule = Rule("a > b", message="{a} and {b}", gives="doubt", source="x", **_ANY)
    assert rule.tell({"a": 29.2, "b": 29.21500750}) == "29.2 and 29.22"
    assert rule.tell({"a": 29.2141, "b": 29.21420075}) == "29.2141 and 29.22"
    assert rule.tell({"a": 12345.5, "b": 1 / 3}) == "12345.5 and 0.3334"


@pytest.mark.parametrize("condition", ["z > nothing", "z > land_cover.bldgs"])
def test_rule_on_an_unknown_value_is_refused(monkeypatch, condition):
    monkeypatch.setattr(rule_check, "RULES", (_trial(condition),))
    with pytest.raises(rule_check.ReadConditionError, match="there is no value"):
        compile_rules.__wrapped__()


# --- the second group: land cover fractions, whose sum needs seven values ---

_COVER = f"{_SITE}.land_cover"
_SUM = "land_cover_sum"
_FLAT = {
    "paved": 0.5,
    "bldgs": 0,
    "evetr": 0,
    "dectr": 0,
    "grass": 0.5,
    "bsoil": 0,
    "water": 0,
}


def _covered(*left_out, physics=None, **fractions):
    """Return the sample with fractions changed or left out."""
    document = _config(physics=physics)
    land_cover = document["sites"][0]["properties"]["land_cover"]
    for surface in left_out:
        del land_cover[surface]["sfr"]
    for surface, value in fractions.items():
        land_cover[surface]["sfr"] = {"value": value}
    return document


def test_wrong_sum_shows_every_value():
    report = check_config(_covered(bldgs=0.48))
    assert _found(report) == {"cannot run": {_SUM}}
    text = str(report)
    assert "add up to 1.1," in text
    assert f"under {_COVER}: paved.sfr 0.43, bldgs.sfr 0.48, evetr.sfr 0," in text
    assert "water.sfr 0.14\n" in text


@pytest.mark.parametrize(
    ("off", "shown"), [(1e-7, None), (1e-4, "0.9999,"), (1e-5, "0.99999,")]
)
def test_only_rounding_is_let_through(off, shown):
    report = check_config(_covered(bldgs=0.38 - off))
    assert _found(report) == ({} if shown is None else {"cannot run": {_SUM}})
    assert shown is None or f"add up to {shown}" in str(report)


def test_values_wrong_in_the_same_way_are_one_finding():
    report = check_config(_covered(paved=43, bldgs=38, dectr=2, grass=3, water=14))
    (finding,) = report.findings
    assert len(finding.paths) == 5
    assert "bldgs.sfr 38" in str(report)
    assert _SUM in {n.rule for n in report.not_checked}


def test_left_out_fraction_is_asked_for_and_not_made_up():
    report = check_config(_covered("paved"))
    (finding,) = report.findings
    assert finding.paths == (f"{_COVER}.paved.sfr",)
    assert finding.message.startswith("paved.sfr is missing. Every run needs it.")
    assert "0 if the site has none" in finding.message
    assert [(n.rule, n.needs) for n in report.not_checked] == [(_SUM, finding.paths)]


@pytest.mark.parametrize(
    ("physics", "expected"),
    [
        ({}, {}),
        ({"roughness_sublayer": "HF08"}, {"cannot run": {"hf08_needs_canopy"}}),
        ({"roughness_length_heat": "VG00"}, {"doubt": {"vg00_suits_buildings"}}),
    ],
)
def test_method_that_needs_buildings(physics, expected):
    report = check_config(_covered(physics=physics, **_FLAT))
    assert _found(report) == expected
    for option, choice in physics.items():
        assert f"In the file, under model.physics: {option} {choice}" in str(report)


def test_faults_of_both_groups_come_at_once():
    document = _covered(bldgs=0.48)
    document["sites"][0]["properties"] |= {"z0m_in": 9, "zdm_in": 8}
    report = check_config(document)
    assert _found(report) == {"cannot run": {_SUM}, "doubt": {_ORDER}}


def test_one_missing_fraction_gets_a_hint_of_what_is_left():
    report = check_config(_covered("paved"))
    hint = "The other 6 add up to 0.57, so 0.43 is left for this one."
    assert report.findings[0].message.endswith(hint)
    # Nothing is left where the others are 1 already, rounding included.
    report = check_config(_covered("paved", bldgs=0.81 + 1e-7))
    assert report.findings[0].message.endswith("so 0 is left for this one.")


def test_no_hint_where_the_others_are_too_large():
    report = check_config(_covered("paved", bldgs=0.91))
    missing, too_large = report.findings
    assert "left for this one" not in missing.message
    assert too_large.rule == _SUM
    assert "already add up to 1.1, more than 1." in too_large.message
    assert "bldgs.sfr 0.91" in str(report)
    assert report.not_checked == ()


@pytest.mark.parametrize(
    "document",
    [_covered("paved", "water"), _covered("paved", water=3), _covered(paved="abc")],
)
def test_no_hint_unless_only_one_fraction_is_missing(document):
    report = check_config(document)
    assert "left for this one" not in str(report)
    assert [n.rule for n in report.not_checked] == [_SUM]


_SPARTACUS = {"net_radiation": {"spartacus": {"ldown": "air"}}}
_PAIR = "spartacus_needs_facet_storage_heat"


@pytest.mark.parametrize(
    ("storage_heat", "fractions", "expected"),
    [
        ("ohm", {}, {"cannot run": {_PAIR}}),
        ("ehc", {}, {}),
        ("ohm", _FLAT, {}),
    ],
)
def test_methods_that_do_not_go_together(storage_heat, fractions, expected):
    physics = {**_SPARTACUS, "storage_heat": storage_heat, "ohm_inc_qf": "exclude"}
    document = _covered(physics=physics, **fractions)
    # The top layer of the sample is 35 m high, for which z 40 m is a doubt.
    document["sites"][0]["properties"]["z"] = {"value": 60}
    report = check_config(document)
    assert _found(report) == expected
    if expected:
        assert "which storage_heat ohm does not work out" in str(report)
        assert "storage_heat ohm" in str(report).partition("model.physics:")[2]


def test_choice_waits_for_a_method_that_is_not_known():
    report = check_config(_covered(physics={**_SPARTACUS, "storage_heat": "omh"}))
    assert [n.rule for n in report.not_checked] == [_PAIR]
    assert "1 more check runs once" in str(report)


def test_waiting_checks_are_counted_by_what_they_wait_for():
    report = check_config(_config("z0m_in"))
    assert "2 more checks run once z0m_in is corrected." in str(report)
    assert _ORDER not in str(report)


# --- values given per layer, which only some methods read ---

_LAYERS = f"{_SITE}.vertical_layers"
_RISING = "layer_heights_rise"
_FULL = "layer_not_overfull"
_FALLING = {"height": [0, 24, 13.1, 35], "veg_frac": [0.7, 0, 0]}


def _layered(net_radiation="spartacus", storage_heat="ehc", **lists):
    """Return the sample with lists of the vertical layers and two methods changed."""
    document = _config(
        physics={
            "net_radiation": {net_radiation: {"ldown": "air"}},
            "storage_heat": storage_heat,
            "ohm_inc_qf": "exclude",
        },
        z=60,
    )
    layers = document["sites"][0]["properties"]["vertical_layers"]
    for name, values in lists.items():
        layers[name] = {"value": values}
    return document


def test_layers_of_the_sample_have_no_finding():
    assert check_config(_layered()).findings == ()


def test_fault_in_a_layer_names_the_entries_and_not_the_list():
    text = str(check_config(_layered(height=[0, 24, 13.1, 35])))
    assert f"under {_LAYERS}: height[1] 24, height[2] 13.1\n" in text
    text = str(check_config(_layered(veg_frac=[0.7, 0, 0])))
    assert f"under {_LAYERS}: building_frac[0] 0.38, veg_frac[0] 0.7\n" in text


def test_layers_wrong_in_the_same_way_are_one_finding():
    (finding,) = check_config(_layered(veg_frac=[0.7, 0.8, 0])).findings
    assert [path.rpartition(".")[2] for path in finding.paths] == [
        "building_frac[0]",
        "veg_frac[0]",
        "building_frac[1]",
        "veg_frac[1]",
    ]


@pytest.mark.parametrize(
    ("methods", "expected"),
    [
        (("spartacus", "ehc"), {"cannot run": {_RISING, _FULL}}),
        (("narp", "ehc"), {"cannot run": {_RISING}}),
        (("narp", "ohm"), {}),
    ],
)
def test_layers_are_judged_where_a_method_reads_them(methods, expected):
    assert _found(check_config(_layered(*methods, **_FALLING))) == expected


def test_layer_that_is_no_number_holds_its_rules_back():
    report = check_config(_layered(veg_frac=[0.02, "abc", 0]))
    assert "vertical_layers.veg_frac[1] ('abc') must be a number." in str(report)
    assert _FULL in {n.rule for n in report.not_checked}
    assert _RISING not in {n.rule for n in report.not_checked}


@pytest.mark.parametrize(
    ("condition", "failing"),
    [
        ("a[i + 1] > a[i]", (1,)),
        ("a[0] == 0", (0,)),
        ("a[i] + b[i] <= 5", (1,)),
        ("a[7] > 0", ()),  # Not in the list: its length is for another rule.
    ],
)
def test_condition_on_entries(condition, failing):
    values = {"a": (1, 4, 2), "b": (1, 2)}
    judged = Comparison.read(condition).judged(values)
    assert tuple(at for at, met in judged.items() if not met) == failing


@pytest.mark.parametrize("condition", ["a[i - 1] < a[i]", "a[j] < 1", "a[i] < i"])
def test_brackets_hold_a_number_or_i(condition):
    with pytest.raises(ValueError):
        Comparison.read(condition)


def test_message_cannot_show_a_whole_list():
    with pytest.raises(ValueError, match="as one number"):
        Rule("a[i] < 1", message="{a}", gives="doubt", source="x", **_ANY)


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("height > 1", r"height' is a list: say vertical_layers.height\[i\]"),
        ("nlayer[0] > 1", "nlayer' is one number"),
        ("roofs.alb[i] < 1", r"one for each layer: say vertical_layers.roofs\[i\].alb"),
    ],
)
def test_wrong_use_of_brackets_is_refused_with_a_reason(monkeypatch, condition, said):
    rule = _trial(f"vertical_layers.{condition}")
    monkeypatch.setattr(rule_check, "RULES", (rule,))
    with pytest.raises(rule_check.ReadConditionError, match=said):
        compile_rules.__wrapped__()


# --- ``when``, written like the condition ---


def _only(monkeypatch, *rules):
    """Let *rules* be the only ones."""
    monkeypatch.setattr(rule_check, "RULES", rules)
    bound = compile_rules.__wrapped__()
    monkeypatch.setattr(rule_check, "compile_rules", lambda: bound)


def test_when_on_an_entry_picks_the_layers(monkeypatch):
    rule = _trial("vertical_layers.height[i] > 20", "vertical_layers.veg_frac[i] > 0")
    _only(monkeypatch, rule)
    (finding,) = check_config(_layered(veg_frac=[0.02, 0, 0])).findings
    assert [path.rpartition(".")[2] for path in finding.paths] == [
        "height[0]",
        "veg_frac[0]",
    ]
    assert not check_config(_layered(veg_frac=[0, 0, 0.02])).findings


@pytest.mark.parametrize(
    ("when", "judged"),
    [
        ("net_radiation is spartacus", True),
        ("net_radiation is narp", False),
        ("net_radiation is one of narp, spartacus and h_std > 1", True),
        ("net_radiation is spartacus and h_std > 100", False),
        ("stebbs.enabled is true", False),
        ("snow is disabled", True),
        ("vertical_layers.nlayer is one of 3, 4", True),
        ("vertical_layers.nlayer is 4", False),
    ],
)
def test_when_decides_where_a_rule_is_judged(monkeypatch, when, judged):
    _only(monkeypatch, _trial("lat > 90", when))
    assert bool(check_config(_layered()).findings) == judged


def test_false_part_of_when_decides_although_another_is_unusable(monkeypatch):
    _only(monkeypatch, _trial("lat > 90", "z > 100 and h_std > 1"))
    document = _layered()
    document["sites"][0]["properties"]["h_std"] = {"value": "abc"}
    assert check_config(document).not_checked == ()
    document["sites"][0]["properties"]["z"] = {"value": 200}
    assert len(check_config(document).not_checked) == 1


@pytest.mark.parametrize(
    ("condition", "when", "said"),
    [
        ("lat > 90", "net_radiation is spartakus", "unknown scheme name"),
        ("lat > 90", "net_radation is spartacus", "there is no method"),
        ("lat > 90", "nothing > 1", "there is no value"),
        ("lat > 90", "snow_use is enabled", "the file writes 'snow_use' as 'snow'"),
    ],
)
def test_when_with_a_wrong_name_is_refused(monkeypatch, condition, when, said):
    with pytest.raises(rule_check.ReadConditionError, match=said):
        _only(monkeypatch, _trial(condition, when))


@pytest.mark.parametrize(
    ("condition", "when"),
    [("a > 1", "b[i] > 0"), ("a > 1", "b > 1 or c > 1"), ("a > 1", "b is one of")],
)
def test_when_that_cannot_be_read_is_refused(condition, when):
    with pytest.raises(ValueError):
        _trial(condition, when)


# --- what a colleague gives with a rule, and how it is tried ---


@pytest.mark.parametrize("rule", RULES, ids=lambda rule: rule.name)
def test_examples_of_every_rule_come_out_as_stated(rule):
    problems, _ = try_examples(rule)
    assert problems == []


_HEIGHTS = "vertical_layers.height"
_EMITTING = {"emissions": {"heat": "J11", "co2": {"anthropogenic": "detailed"}}}
_RIGHT = {"net_radiation": {"spartacus": {"ldown": "air"}}, "storage_heat": "ehc"}


@pytest.mark.parametrize(
    ("condition", "when", "passes", "fails", "said"),
    [
        # The sign the wrong way round, which the sample alone does not show.
        (
            f"{_HEIGHTS}[i + 1] < {_HEIGHTS}[i]",
            None,
            _RIGHT,
            {**_RIGHT, _HEIGHTS: [0, 24, 13.1, 35]},
            "should pass, but the rule is not met",
        ),
        ("z > 10", "z > 100", {}, {"z": 5}, "should pass, but the rule is not judged"),
        ("z > 10", None, {}, {"z": 20}, "should fail, but the rule is met"),
        ("z > 10", "z > 7", {}, {"z": 5}, "should fail, but the rule is not judged"),
    ],
)
def test_wrong_rule_is_found_by_its_examples(
    monkeypatch, condition, when, passes, fails, said
):
    rule = _trial(condition, when, passes=[passes], fails=[fails])
    _only(monkeypatch, rule)
    problems, _ = try_examples(rule)
    assert any(said in problem for problem in problems), problems


def test_rule_may_name_a_value_at_the_start_of_the_run(monkeypatch):
    rule = _trial(
        "initial_states.paved.soilstore <= land_cover.paved.soil_store_capacity",
        fails=[{"initial_states.paved.soilstore": 900}],
    )
    _only(monkeypatch, rule)
    problems, (report,) = try_examples(rule)
    assert problems == []
    assert "initial_states.paved.soilstore 900" in str(report)


def test_a_value_can_be_one_of_some_numbers(monkeypatch):
    basis = "anthropogenic_emissions.co2.type_traffic_rate"
    rule = _trial(
        f"{basis} is one of 1, 2",
        passes=[{**_EMITTING, basis: 1}, {**_EMITTING, basis: 2}],
        fails=[{**_EMITTING, basis: 3}],
        message=f"This is {{{basis}}}, not 1 or 2.",
    )
    _only(monkeypatch, rule)
    problems, (report,) = try_examples(rule)
    assert problems == []
    assert "This is 3, not 1 or 2." in str(report)


@pytest.mark.parametrize(
    ("condition", "judged"),
    [
        ("a is one of 1, 2.5", {0: True}),
        ("a is one of 1, -3", {0: False}),
        ("a is 2.5", {0: True}),
        ("b[i] is one of 1, 2", {0: True, 1: False}),
        ("a is between 2.5 and 3", {0: True}),
        ("a is between -1 and 2.5", {0: True}),
        ("a is between 2.6 and 3", {0: False}),
        ("a is not between 2.5 and 3", {0: False}),
        ("b[i] is not between 2 and 7", {0: True, 1: False}),
    ],
)
def test_listed_numbers_and_ranges(condition, judged):
    assert Comparison.read(condition).judged({"a": 2.5, "b": (1, 7)}) == judged


def test_range_stands_among_the_parts_of_when_and_for_each_of_several_values():
    days = "irrigation.ie_start, irrigation.ie_end"
    (start, end) = _bound(
        f"each of {days} is not between 91 and 304",
        "z is between 1 and 90 and lat <= -23.5 and water_use is modelled",
    )
    assert len(start.stated.when_compared) == 2
    used = {"irrigation.daywat.monday": 1, "z": 90, "lat": -37.8}
    for first, last, flagged in ((90, 305, 0), (91, 60, 1), (320, 304, 1)):
        given = used | {"irrigation.ie_start": first, "irrigation.ie_end": last}
        report = check_config(example(given), (start, end))
        assert len(report.findings) == flagged


def test_snow_is_the_method_and_also_the_block_of_its_values(monkeypatch):
    rule = _trial(
        "snow.snow_albedo_min < snow.snow_albedo_max",
        "snow is enabled",
        passes=[{"snow": "enabled"}],
        fails=[{"snow": "enabled", "snow.snow_albedo_min": 0.99}],
    )
    _only(monkeypatch, rule)
    problems, (report,) = try_examples(rule)
    assert problems == []
    assert "under model.physics: snow enabled" in str(report)
    assert "snow_use" not in str(report)
    report = check_config(example({"snow": "enabled", "snow.snow_albedo_max": None}))
    assert "It is needed because snow is not disabled." in str(report)


def test_missing_method_is_named_as_in_the_file(monkeypatch):
    _only(monkeypatch, _trial("lat > 0", "snow is enabled"))
    report = check_config(_config(physics={"snow": "enabld"}))
    assert "snow is 'enabld', which is not one of its choices." in str(report)
    assert "snow_use" not in str(report)


def test_example_with_an_unknown_name_is_refused():
    with pytest.raises(rule_check.ReadConditionError, match="there is no value 'zz'"):
        example({"zz": 1})


def test_two_rules_cannot_have_one_name(monkeypatch):
    with pytest.raises(rule_check.ReadConditionError, match="have the name 'on_trial'"):
        _only(monkeypatch, _trial("z > 1"), _trial("z > 2"))


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("a / b < 0.5", "write a < c"),
        ("max(a, b) < 1", "calculated value"),
        ("a > 1 and b > 1", "are two rules"),
        ("a in (1, 2)", "say 'is one of'"),
    ],
)
def test_refusal_says_what_to_write_instead(condition, said):
    with pytest.raises(ValueError, match=said):
        _trial(condition)


def test_one_rule_can_be_tried(capsys):
    assert main(["--rule", _ORDER]) == 0
    shown = capsys.readouterr().out
    assert shown.isascii()
    assert "All its examples come out as stated." in shown
    assert "z0m_in (9 m) is usually smaller than zdm_in (8 m)" in shown
    assert f"({_ABOVE})" in shown.partition("Other rules on the same values:")[2]
    assert main(["--rule", "nothing"]) == 2
    assert _ORDER in capsys.readouterr().out


# --- What the trial of all older rules asked for: yardsticks, daily profiles, layers in
# use, and examples without whole blocks. The rules here are for the tests only.

_BUILDINGS = {
    "frontal_area_index": "observed",
    "roughness_length_momentum": "macdonald",
    "roughness_sublayer": "most",  # With this a run does not use n_buildings.
    "land_cover.bldgs.faibldg": 0.3,
    "surfacearea": 1e6,
}
_BY_NUMBER = "land_cover.bldgs.faibldg * surfacearea < 1000 * n_buildings"


_VEG = f"{_SITE}.vertical_layers.veg_frac"


def _bound(condition, when=None, **changed):
    return rule_check.bind_rules((_trial(condition, when, **changed),))


def _numbered(value, **changed):
    """Return a configuration with, or without, a number of buildings."""
    document = example(_BUILDINGS | changed)
    del document["sites"][0]["properties"]["n_buildings"]
    if value is not None:
        document["sites"][0]["properties"]["n_buildings"] = {"value": value}
    return document


def test_yardstick_does_not_narrow_where_a_rule_is_judged():
    without = _bound(_BY_NUMBER)
    with_it = _bound(_BY_NUMBER, yardstick=["n_buildings"])
    assert check_config(_numbered(100), without).outcome == "no problem found"
    assert check_config(_numbered(100), with_it).outcome == "runs with doubts"
    assert check_config(_numbered(1000), with_it).outcome == "no problem found"
    said = "where roughness_sublayer is most, because n_buildings is not used there."
    assert said in rule_check.narrowed_by(without[0])
    assert "n_buildings" not in str(rule_check.narrowed_by(with_it[0]))


def test_yardstick_left_out_is_said_and_is_no_finding():
    rules = _bound(_BY_NUMBER, yardstick=["n_buildings"])
    report = check_config(_numbered(None), rules)
    assert (report.outcome, report.findings) == ("no problem found", ())
    assert "1 check on land_cover.bldgs.faibldg was not made: it compares with " in str(
        report
    )


@pytest.mark.parametrize(
    ("yardstick", "said"),
    [
        (["zz"], "zz"),
        (["frontal_area_index"], "no field"),
    ],
)
def test_wrong_yardstick_is_refused(yardstick, said):
    with pytest.raises(ValueError, match=said):
        _bound(_BY_NUMBER, "frontal_area_index is observed", yardstick=yardstick)


def test_profile_is_judged_at_each_step_of_both_days():
    rules = _bound(f"{_HEATED}[i] < {_COOLED}[i]")
    assert check_config(example(_SCHEDULED), rules).outcome == "no problem found"
    late = {f"{_HEATED}.working_day.144": 28, f"{_HEATED}.holiday.1": 29}
    (finding,) = check_config(example(_SCHEDULED | late), rules).findings
    assert [path.partition("temperature_")[2] for path in finding.paths] == [
        "heating_air.working_day.144",
        "cooling_air.working_day.144",
        "heating_air.holiday.1",
        "cooling_air.holiday.1",
    ]


def test_step_left_out_holds_back_only_itself():
    document = example(_SCHEDULED | {f"{_HEATED}.holiday.9": 40})
    del document["sites"][0]["properties"]["building_archetype"][
        _HEATED.partition(".")[2]
    ]["holiday"]["3"]
    report = check_config(document, _bound(f"{_HEATED}[i] <= 30"))
    assert _found(report).keys() == {"cannot run", "doubt"}
    assert "holiday needs a number for each step from 1 to 144" in str(report)


def test_step_that_is_no_number_is_named():
    document = example(_SCHEDULED | {f"{_HEATED}.holiday.3": "abc"})
    report = check_config(document, _bound(f"{_HEATED}[i] <= 30"))
    assert f"{_HEATED}.holiday.3 ('abc') must be a number." in str(report)
    assert report.not_checked


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        (f"{_HEATED} < 30", r"daily profile: say .*\[i\]"),
        (f"{_HEATED}[i + 1] < 30", "daily profile"),
        (f"{_HEATED}[3] < 30", "daily profile"),
        (f"{_HEATED}.holiday[i] < 30", "one day of a profile"),
        (f"{_HEATED}[i] < snow.snow_profile_24hr[i]", "the same steps of a day"),
        (f"{_HEATED}[i] < vertical_layers.height[i]", "the same steps of a day"),
    ],
)
def test_wrong_use_of_a_profile_is_refused(condition, said):
    with pytest.raises(rule_check.ReadConditionError, match=said):
        _bound(condition)


@pytest.mark.parametrize(
    ("entries", "findings"),
    [
        ([0.02, 0.01, 0], {}),
        ([0.02, 0.01, 0, 0.9], {"cannot run": {_VEG}}),
        ([0.02, 0.9], {"cannot run": {_VEG}, "doubt": {"on_trial"}}),
    ],
)
def test_only_layers_in_use_are_judged(entries, findings):
    report = check_config(
        _layered(veg_frac=entries), _bound("vertical_layers.veg_frac[i] < 0.5")
    )
    assert _found(report) == findings
    if findings:
        assert f"veg_frac has {len(entries)} entries, but 3 are needed" in str(report)


def test_layers_wait_for_how_many_there_are():
    document = _layered()
    document["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": "x"}
    report = check_config(document, _bound("vertical_layers.veg_frac[i] < 0.5"))
    assert [n.rule for n in report.not_checked] == ["on_trial"]


@pytest.mark.parametrize(
    ("changes", "said"),
    [
        ({"land_cover.bldgs": {"sfr": 0.4}}, "is a block; give its values one by one"),
        ({"z": {"value": 40}}, "is one value, not a block"),
        ({_HEATED: {"working_day": {}}}, "one number for all its steps"),
        ({f"{_HEATED}.holiday.145": 20}, "there is no value"),
    ],
)
def test_example_with_a_whole_block_is_refused(changes, said):
    with pytest.raises(rule_check.ReadConditionError, match=said):
        example(changes)


def test_report_never_covers_nothing():
    for rule in RULES:
        report = check_config(_config(), rule_check.bind_rules((rule,)))
        assert "covers  only" not in str(report)


def test_trying_a_rule_says_where_it_is_not_checked(capsys):
    assert main(["--rule", "forcing_height_above_canopy"]) == 0
    said = "Not checked: where roughness_sublayer is most, because canopy_height is"
    assert said in capsys.readouterr().out


_AT_MOST = "land_cover.bldgs.faibldg <= land_cover.bldgs.highest_usual_frontal_area"


def test_calculated_value_says_how_it_is_made_and_where_there_is_none():
    (rule,) = _bound(_AT_MOST)
    said = rule_check.describe_name(rule, rule.stated.names[1])
    assert "1.5 times the frontal area index of n_buildings equal square" in said
    (line,) = [x for x in rule_check.narrowed_by(rule) if "has no value there" in x]
    assert line.startswith("where there is only one building")
    # The words are not taken from the calculation, so hold them against it once.
    crowded = {"frontal_area_index": "observed", "land_cover.bldgs.faibldg": 0.9}
    for buildings, outcome in ((1, "no problem found"), (2, "runs with doubts")):
        document = example(crowded | {"n_buildings": buildings})
        assert check_config(document, (rule,)).outcome == outcome


def test_calculated_value_without_a_description_is_refused():
    with pytest.raises(rule_check.ReadConditionError, match=r"add in_words .*absent"):
        _bound("land_cover.bldgs.frontal_area > 0")


@pytest.mark.parametrize(
    ("steps", "shown"),
    [
        ({"working_day": 32, "holiday": 31}, ["32 at steps 1 to 144", "31 at steps"]),
        ({"working_day.7": 32, "holiday.3": 31}, ["32 at step 7", "31 at step 3"]),
        (
            {"working_day.1": 31, "working_day.2": 32.5, "working_day.9": 33},
            ["31 to 33 at steps 1 to 2 and 9"],
        ),
        (
            {f"holiday.{step}": 31 for step in range(1, 60, 2)},
            ["31 at steps 1, 3, 5, 7, 9, 11, 13 and 23 more"],
        ),
    ],
)
def test_no_wrong_step_is_left_out_silently(steps, shown):
    changes = {f"{_HEATED}.{at}": value for at, value in steps.items()}
    document = example(_SCHEDULED | changes)
    text = str(check_config(document, _bound(f"{_HEATED}[i] <= 30")))
    for (at, _), words in zip(steps.items(), shown, strict=False):
        assert f"{at.partition('.')[0]} {words}" in text


@pytest.mark.parametrize(
    ("sign", "limit"),
    [
        (sign, limit)
        for sign in ("<=", "<", ">=", ">")
        for limit in (
            0.0421637021,
            0.09486832981,
            33.150000000000006,
            0.29999999999999993,
        )
    ],
)
def test_limit_in_a_message_can_be_used_as_shown(sign, limit):
    rule = _trial(f"z {sign} limit", message="{limit}")  # ruff: ignore[missing-f-string-syntax]
    value = limit + (1 if "<" in sign else -1)
    shown = float(rule.tell({"z": value, "limit": limit}))
    assert rule.comparison.met({"z": shown, "limit": limit})
    assert shown == pytest.approx(limit, rel=1e-3)


_DAYS = ["anthropogenic_emissions.startdls", "anthropogenic_emissions.enddls"]
_WATERED = {"water_use": "modelled", "irrigation.daywat.monday": 1}
_CONTROL = "model.control"
_WALLS = "vertical_layers.walls"
_STEBBS = {"stebbs.enabled": True}
_TO_SOIL = "land_cover.paved.waterdist.to_soilstore"


@pytest.mark.parametrize(
    ("condition", "changed"),
    [
        ("irrigation.daywatper.monday >= 0", _WATERED),
        ("anthropogenic_emissions.heat.popdensdaytime.holiday >= 0", {}),
    ],
)
def test_example_can_change_one_day_or_kind_of_day(condition, changed):
    name = condition.partition(" ")[0]
    rules = _bound(condition)
    assert not check_config(example(changed | {name: 1}), rules).findings
    assert len(check_config(example(changed | {name: -1}), rules).findings) == 1


@pytest.mark.parametrize(
    ("changed", "said"),
    [
        ({_DAYS[0]: 0}, ["startdls (0) must be in range [1, 366]"]),
        (
            _WATERED | {"irrigation.ie_start": 152.5},
            ["irrigation.ie_start (152.5) must be a whole number."],
        ),
        (
            {"irrigation.daywat.monday": 0.5},
            ["irrigation.daywat.monday (0.5) is not one of the numbers"],
        ),
        (
            {f"{_CONTROL}.tstep": 0, f"{_CONTROL}.output.format": "csv"},
            [f"{_CONTROL}.tstep (0) must be", "(csv) is not one of its choices: txt"],
        ),
    ],
)
def test_every_value_that_the_run_uses_is_held_against_its_limits(changed, said):
    report = check_config(example(changed))
    assert len(report.findings) == len(said)
    for words in said:
        assert words in str(report)


def test_missing_value_that_no_rule_names_is_reported():
    document = _config()
    del document["sites"][0]["properties"]["lat"]
    assert "lat is missing. Every run needs it." in str(check_config(document))


@pytest.mark.parametrize("block", ["land_cover", "irrigation"])
def test_missing_block_is_one_fault_and_not_one_for_each_value(block):
    document = _config()
    document["sites"][0]["properties"][block] = None
    report = check_config(document)
    missing = [each for each in report.findings if "is missing" in each.message]
    assert len(missing) == 1
    assert missing[0].message.startswith(f"{block} is missing.")
    assert "The run needs from it: " in missing[0].message


def test_last_line_says_what_was_held_and_what_was_not():
    last = str(check_config(_config())).splitlines()[-1]
    assert last.startswith("Every value that the run uses was held against its own")
    assert "Whether values fit together was checked only for z, " in last


@pytest.mark.parametrize(
    ("condition", "changed", "met"),
    [
        (f"{_DAYS[0]} is given", {_DAYS[0]: 86}, True),
        (f"{_DAYS[0]} is given", {_DAYS[0]: None}, False),
        (f"{_DAYS[0]} is not given", {_DAYS[0]: None}, True),
        (f"{_DAYS[0]} is not given", {_DAYS[0]: 86}, False),
        ("{0} and {1} are given together", {_DAYS[0]: 86, _DAYS[1]: 303}, True),
        ("{0} and {1} are given together", dict.fromkeys(_DAYS), True),
        ("{0} and {1} are given together", {_DAYS[0]: 86, _DAYS[1]: None}, False),
        ("land_cover.water.waterdist is not given", {}, True),
        (
            "land_cover.water.waterdist is not given",
            {"land_cover.water.waterdist.to_grass": 1.0},
            False,
        ),
    ],
)
def test_rule_can_ask_whether_a_value_is_given(condition, changed, met):
    rules = _bound(condition.format(*_DAYS))
    found = check_config(example(changed), rules).findings
    assert [each.rule for each in found] == ([] if met else ["on_trial"])


def test_given_can_say_where_a_rule_holds():
    rules = _bound(f"{_DAYS[0]} >= 60", when=f"{_DAYS[1]} is given")
    changed = {_DAYS[0]: 30, _DAYS[1]: 303}
    assert check_config(example(changed), rules).findings
    assert not check_config(example(changed | {_DAYS[1]: None}), rules).findings


def test_given_together_is_for_the_condition_alone():
    with pytest.raises(ValueError, match="together"):
        _trial("z > 0", when=f"{_DAYS[0]} and {_DAYS[1]} are given together")


@pytest.mark.parametrize(
    ("condition", "when", "fails", "skips"),
    [
        (
            f"{_CONTROL}.tstep <= 300",
            f"{_CONTROL}.output.format is txt",
            {f"{_CONTROL}.tstep": 600},
            {f"{_CONTROL}.output.format": "parquet"},
        ),
        (
            f"{_CONTROL}.start_time < {_CONTROL}.end_time",
            None,
            {f"{_CONTROL}.end_time": "2001-01-01"},
            None,
        ),
        (
            "initial_states.surface.alb_id.start <= land_cover.surface.alb_max",
            "strict_initial_state_bounds is true and land_cover.surface.sfr > 0",
            {"initial_states.grass.alb_id": 0.9},
            {"strict_initial_state_bounds": False},
        ),
    ],
)
def test_rule_can_name_a_setting_outside_the_site(condition, when, fails, skips):
    rules = _bound(condition, when)
    assert not check_config(example({}), rules).findings
    assert [f.rule for f in check_config(example(fails), rules).findings] == [
        "on_trial"
    ]
    if skips:
        assert not check_config(example(fails | skips), rules).findings


_EACH = "each of conductance.g_max, conductance.g_k, land_cover.surface.soil_depth >= 0"


def test_each_of_judges_every_value_by_itself():
    rules = _bound(_EACH, message="{name} ({value}) is negative.")
    changed = {"conductance.g_k": -1, "land_cover.bldgs.soil_depth": -350}
    messages = {each.message for each in check_config(example(changed), rules).findings}
    assert messages == {
        "conductance.g_k (-1) is negative.",
        "land_cover.bldgs.soil_depth (-350) is negative.",
    }


@pytest.mark.parametrize(
    "condition",
    [
        "each of conductance.g_max, conductance.g_max >= 0",
        "each of conductance.g_max, conductance.no_such >= 0",
    ],
)
def test_each_of_refuses_a_name_that_is_doubled_or_unknown(condition):
    with pytest.raises(ValueError, match=r"g_max|no_such"):
        _bound(condition)


def test_rule_can_compare_the_layers_of_walls():
    rules = _bound(f"{_WALLS}[i].alb == {_WALLS}[0].alb", yardstick=[f"{_WALLS}.alb"])
    alike = example(_STEBBS | {f"{_WALLS}[i].alb": [0.5, 0.5, 0.5]})
    assert not check_config(alike, rules).findings
    other = example(_STEBBS | {f"{_WALLS}[i].alb": [0.5, 0.5, 0.4]})
    assert "walls[0].alb 0.5, walls[2].alb 0.4" in str(check_config(other, rules))


def test_rule_only_about_what_is_written_is_silent_where_it_is_left_out():
    rules = _bound(f"{_TO_SOIL} == 0", yardstick=[_TO_SOIL])
    for value, found in ((None, 0), (0, 0), (0.1, 1), (2, 1)):
        report = check_config(example({_TO_SOIL: value}), rules)
        assert len(report.findings) == found, value
        assert "Not checked" not in str(report)


@pytest.mark.parametrize(
    ("condition", "fails", "passes"),
    [
        ("lat <= -23.5", -23.4, -23.5),
        ("-23.5 >= lat", -23.4, -23.5),
        ("lat is one of -30, 2", -2, -30),
        ("lat + -0.5 * z <= -23.5", -3, -23.5),
        ("each of lat, lng <= -23.5", -23.4, -23.5),
    ],
)
def test_limit_may_be_below_zero(condition, fails, passes):
    south = {"lng": -30, "z": 40}
    rule = _trial(
        condition, fails=[south | {"lat": fails}], passes=[south | {"lat": passes}]
    )
    assert try_examples(rule, rule_check.bind_rules([rule]))[0] == []


def test_limit_below_zero_is_held_against_that_of_the_value():
    (bound,) = rule_check.bind_rules([_trial("lat >= -90")])
    assert rule_check.own_limits(bound) == "-90 to 90"


_EHC = {"net_radiation": {"spartacus": {"ldown": "air"}}, "storage_heat": "ehc"}


@pytest.mark.parametrize(
    ("changed", "place"),
    [
        ({"conductance.g_max": True}, "conductance.g_max"),
        (_EHC | {"vertical_layers.height": [0, True, 9]}, "vertical_layers.height"),
        (
            {"anthropogenic_emissions.heat.ahprof_24hr.holiday.3": False},
            "anthropogenic_emissions.heat.ahprof_24hr.holiday",
        ),
    ],
)
def test_true_is_no_number(changed, place):
    report = check_config(example(changed))
    (found,) = [f for f in report.findings if f.paths == (f"{_SITE}.{place}",)]
    assert found.gives == "cannot run"
    assert " must be a number" in found.message


@pytest.mark.parametrize("name", ["irrigation.daywat.monday", "snow.tau_cold_snow"])
def test_true_is_let_pass_for_a_switch_and_where_nothing_reads_it(name):
    assert check_config(example({name: True})).outcome == "no problem found"


@pytest.mark.parametrize(
    ("condition", "changes", "said"),
    [
        ("z >= 50", {"z": 40}, "z is 40."),
        (
            "land_cover.surface.alb_max <= 0.5",
            {"land_cover.grass.alb_max": 0.6},
            "land_cover.grass.alb_max is 0.6.",
        ),
        (
            "building_archetype.profile_setpoint_temperature_heating_air[i] < 15",
            {
                "stebbs.enabled": True,
                "stebbs.setpoint": "scheduled",
                "building_archetype.profile_setpoint_temperature_heating_air": 14,
                "building_archetype.profile_setpoint_temperature_heating_air.holiday.3": 21,
            },
            "building_archetype.profile_setpoint_temperature_heating_air is 21.",
        ),
    ],
)
def test_message_can_name_the_one_value_of_a_rule(condition, changes, said):
    rules = _bound(condition, message="{name} is {value}.")
    messages = [f.message for f in check_config(example(changes), rules).findings]
    assert said in messages


def test_message_cannot_name_one_of_two_values():
    with pytest.raises(ValueError, match="shows name"):
        _trial("z0m_in < zdm_in", message="{name} is too high.")


def test_rule_makes_no_value_necessary():
    """The envelope takes the place of the layers given for the buildings."""
    layer = {"thickness": 0.1, "conductivity": 1.2, "density": 1700}
    layer["specific_heat_capacity"] = 840
    document = example({"storage_heat": "ehc", "ehc_surface_coupling": "implicit"})
    site = document["sites"][0]["properties"]
    site["building_archetype"]["envelope"] = {"wall": [layer], "roof": [layer]}
    lowest = _bound("land_cover.bldgs.thermal_layers.lowest.dz > 0")
    assert "on_trial" in check_config(document, lowest).judged
    del site["land_cover"]["bldgs"]["thermal_layers"]
    report = check_config(document, lowest)
    assert report.findings == ()
    assert [(n.rule, n.left_out) for n in report.not_checked] == [("on_trial", True)]
    assert (
        "1 check was not made: it needs bldgs.thermal_layers.dz and "
        "bldgs.thermal_layers.rho_cp, which are not given." in str(report)
    )


def test_value_that_the_run_needs_is_still_missing():
    document = example({"land_cover.bldgs.bldgh": None})
    report = check_config(document, _bound("land_cover.bldgs.bldgh < 100"))
    assert report.outcome == "cannot run"
    assert "bldgh is missing." in str(report)
    assert not any(n.left_out for n in report.not_checked)


def test_default_of_a_whole_block_counts():
    document = example({"snow": "enabled"})
    del document["sites"][0]["properties"]["snow"]["ohm_coef"]
    assert check_config(document).findings == ()
    document["sites"][0]["properties"]["snow"]["ohm_coef"] = {"winter_wet": {"a1": 0.2}}
    assert "winter_wet.a2" in str(check_config(document))


@pytest.mark.parametrize("rule", RULES, ids=lambda rule: rule.name)
def test_no_rule_stops_what_another_lets_pass(rule):
    for passing in rule.passes:
        document = example(passing)
        findings = check_config(document).findings
        assert [found for found in findings if found.gives == "cannot run"] == []


# --- lists that have to be complete, and values the run works out ---------

_COUPLED = _EHC | {"ehc_surface_coupling": "implicit"}
_LAYER_OF = "vertical_layers.%s[i].thermal_layers.%s"


def _messages(changes, *rules):
    return [f.message for f in check_config(example(changes), rules).findings]


def test_no_rules_is_not_all_rules():
    low = example({"z": 3})
    assert check_config(low).judged
    assert check_config(low, ()).judged == ()


@pytest.mark.parametrize("facet", ["walls", "roofs"])
def test_list_with_too_few_entries_stops_the_run(facet):
    document = example(_COUPLED)
    layers = document["sites"][0]["properties"]["vertical_layers"]
    layers[facet] = layers[facet][:1]
    (found,) = check_config(document, ()).findings
    assert found.gives == "cannot run"
    assert "has 1 entry, but 3 are needed" in found.message


def test_layer_thickness_list_too_short_stops_the_run():
    document = example(_COUPLED)
    layers = document["sites"][0]["properties"]["vertical_layers"]
    layers["walls"][0]["thermal_layers"]["dz"] = {"value": [0.1, 0.1]}
    said = [f.message for f in check_config(document, ()).findings]
    assert any("has 2 entries, but 5 are needed" in line for line in said), said


def test_example_can_change_a_block_in_each_layer():
    changes = _COUPLED | {_LAYER_OF % ("walls", "dz"): [None] * 3}
    report = check_config(example(changes), ())
    assert "3 values of dz are missing. It is needed because" in str(report)
    assert "dz not given" in str(report)


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("vertical_layers.walls.thermal_layers[i].dz > 0", r"walls\[i\]\.NAME"),
        ("vertical_layers.walls[i].thermal_layers.k[i] > 0", "has two brackets"),
        ("all_sites.no_such <= 1", "only all_sites.same_gridiv, all_sites.observed"),
        ("all_sites.same_gridiv[i] <= 1", "is one number"),
    ],
)
def test_name_that_cannot_be_written_says_what_can(condition, said):
    with pytest.raises(ValueError, match=said):
        _bound(condition)


def test_example_with_the_bracket_in_the_wrong_place_is_refused():
    with pytest.raises(ValueError, match=r"is it vertical_layers\.walls\[i\]"):
        example({"vertical_layers.walls.thermal_layers[i].dz": [0.1] * 3})


def _with_envelope(**archetype):
    layer = {"thickness": 0.1, "conductivity": 1.2, "density": 1700}
    layer["specific_heat_capacity"] = 840
    document = example({"storage_heat": "ehc", "ehc_surface_coupling": "implicit"})
    held = document["sites"][0]["properties"]["building_archetype"]
    held["envelope"] = {"wall": [layer], "roof": [layer]}
    for name, value in archetype.items():
        held[name] = {"value": value}
    return document


@pytest.mark.parametrize(
    ("area", "said"),
    [(None, "area_wall_external is missing."), (0, "(0) must be greater than 0.")],
)
def test_what_a_calculation_lacks_is_named(area, said):
    """The run works the layers of the buildings out from the envelope and the areas."""
    (found,) = check_config(_with_envelope(area_wall_external=area), ()).findings
    assert found.gives == "cannot run"
    assert said in found.message
    assert found.message.endswith(
        "The run works out land_cover.bldgs.thermal_layers from it."
    )


def test_share_of_the_outer_capacity_is_silent_without_the_values():
    rules = _bound("building_archetype.outer_capacity_share.roof > 0")
    report = check_config(example({"stebbs.capacitance": "parameterise"}), rules)
    assert report.outcome == "no problem found"


# --- layers ---------------------------------------------------------------


def test_layer_with_a_refused_value_makes_the_rule_wait():
    changes = _COUPLED | {f"{_WALLS}[i].alb": [0.2, 0.2, 1.5]}
    report = check_config(example(changes), _bound(f"{_WALLS}[i].alb < 0.9"))
    assert report.outcome == "cannot run"
    assert "on_trial" not in report.judged
    assert "1 more check runs once vertical_layers.walls[2].alb is" in str(report)


def test_layer_that_the_run_does_not_use_is_judged_as_written():
    changes = {f"{_WALLS}[i].alb": [0.2, 0.2, 1.5]}
    rules = _bound(f"{_WALLS}[i].alb < 0.9", yardstick=[f"{_WALLS}.alb"])
    report = check_config(example(changes), rules)
    assert report.outcome == "runs with doubts"
    assert "vertical_layers.walls[2]: alb 1.5" in str(report)


def test_rule_on_the_material_layers_of_each_roof():
    rules = _bound(f"{_LAYER_OF % ('roofs', 'lowest.rho_cp')} > 0")
    assert not check_config(example(_COUPLED), rules).findings
    held = [[1e6] * 5, [1e6] * 5, [1e6, 1e6, 1e6, 1e6, -5]]
    changes = _COUPLED | {_LAYER_OF % ("roofs", "rho_cp"): held}
    report = check_config(example(changes), rules)
    (found,) = [f for f in report.findings if f.rule == "on_trial"]
    assert all("roofs[2].thermal_layers" in path for path in found.paths)
    assert "roofs[2].thermal_layers: rho_cp [1000000, " in str(report)


# --- what a message shows --------------------------------------------------


def test_value_is_shown_as_it_is_written():
    name = "land_cover.grass.lai.lai_min"
    (rule,) = _bound(f"{name} < 1", message=f"{{{name}}} is too high.")
    assert "3.0000001 is too high." in _messages({name: 3.0000001}, rule)


# --- all sites together ----------------------------------------------------

_SAME_SOIL = {
    "soil_moisture": "observed",
    "soil_observation.layer_depth": 0.35,
    "land_cover.water.sfr": 0.14,
} | {
    f"land_cover.{name}.soil_field_capacity": 0.45
    for name in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
}
_OF_GRASS = "all_sites[i].land_cover.grass.soil_field_capacity"


@pytest.mark.parametrize(
    ("numbers", "same"), [([1, 2, 3], 0), ([1, 2, 1], 2), ([4, 4, 4], 3)]
)
def test_rule_on_all_sites_is_judged_once_for_the_file(numbers, same):
    rules = _bound(
        "all_sites.same_gridiv <= 1", message="{all_sites.same_gridiv} sites."
    )
    report = check_config(example({"all_sites[i].gridiv": numbers}), rules)
    assert [f.message for f in report.findings] == ([f"{same} sites."] if same else [])


@pytest.mark.parametrize(
    ("changes", "outcome"),
    [
        ({"all_sites[i].gridiv": [1, 2]}, "no problem found"),
        ({_OF_GRASS: [0.45, 0.5]}, "runs with doubts"),
        ({_OF_GRASS: [0.45, None]}, "cannot run"),
        # Neither site uses an observation, and nothing is judged.
        ({_OF_GRASS: [0.45, 0.5], "soil_moisture": "modelled"}, "no problem found"),
    ],
)
def test_sites_can_be_asked_to_share_one_soil(changes, outcome):
    rules = _bound("all_sites.observed_soils <= 1")
    report = check_config(example(_SAME_SOIL | changes), rules)
    assert report.outcome == outcome
    if outcome == "runs with doubts":  # only what differs is shown
        (found,) = report.findings
        assert found.paths == tuple(
            f"sites[{n}].properties.land_cover.grass.soil_field_capacity"
            for n in range(2)
        )
    if outcome == "cannot run":
        assert "on_trial" not in report.judged


@pytest.mark.parametrize(
    ("changes", "said"),
    [
        ({"all_sites[i].lat": 3}, "one value for each site"),
        ({"all_sites[i].lat": []}, "one value for each site"),
        ({"all_sites[i].lat": [1, 2], "all_sites[i].lng": [1]}, "same length"),
        ({"all_sites[i].no_such": [1]}, "there is no value 'no_such'"),
    ],
)
def test_wrong_example_for_all_sites_is_refused(changes, said):
    with pytest.raises(ValueError, match=said):
        example(changes)


@pytest.mark.parametrize(
    ("op", "limit", "met", "not_met"),
    [
        ("gt", 0.5, "above 0.5", "at most 0.5"),
        ("gt", math.nextafter(0.5, 0), "at least 0.5", "below 0.5"),
        ("lt", 0.5, "below 0.5", "at least 0.5"),
        ("lt", math.nextafter(0.5, 1), "at most 0.5", "above 0.5"),
    ],
)
def test_limit_that_is_met_itself_is_said_so(op, limit, met, not_met):
    atom = Atom(("sites.*.properties.z",), op, limit)
    assert rule_check.side_of(atom) == met
    assert rule_check.side_of(atom, met=False) == not_met
