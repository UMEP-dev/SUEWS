"""The first group checked by the rules of the data model: roughness and height.

The expected outcomes were written down before the check was built.
"""

from copy import deepcopy
from pathlib import Path

import pytest
import yaml

from supy.data_model.core.rule import Comparison, Rule
from supy.data_model.core.site import LandCover, SiteProperties
from supy.data_model.core.surface import VerticalLayers
from supy.data_model.validation import rule_check
from supy.data_model.validation.rule_check import check_config, compile_rules, main

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_SAMPLE = (
    Path(__file__).parents[2] / "src/supy/sample_data/sample_config.yml"
).read_text(encoding="utf-8")
_SITE = "sites[0].properties"
_ORDER = "z0m_in < zdm_in"
_ABOVE = "z > forcing_height_limit"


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
        "doubt": {_ORDER, "z >= usual_height.above_mean.lowest"},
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
        "cannot run": {f"{_SITE}.zdm_in", "z > canopy_height"},
        "doubt": {"z >= usual_height.above_mean.lowest"},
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
    [{"message": " "}, {"source": ""}, {"gives": "error"}, {"message": "{b} m"}],
)
def test_rule_has_to_say_something_and_rest_on_something(changed):
    stated = {"message": "No.", "gives": "doubt", "source": "a paper"} | changed
    with pytest.raises(ValueError):
        Rule("a < 1", **stated)


def test_sum_and_product_are_worked_out():
    condition = Comparison.read("z > zdm + 2 * z0m")
    assert condition.names == ("z", "zdm", "z0m")
    assert condition.met({"z": 5.1, "zdm": 1, "z0m": 2})
    assert not condition.met({"z": 5.0, "zdm": 1, "z0m": 2})


def test_rounding_keeps_the_order_of_the_numbers():
    rule = Rule("a > b", message="{a} and {b}", gives="doubt", source="none")
    assert rule.tell({"a": 29.2, "b": 29.21500750}) == "29.2 and 29.22"
    assert rule.tell({"a": 29.2141, "b": 29.21420075}) == "29.2141 and 29.2142"
    assert rule.tell({"a": 12345.5, "b": 1 / 3}) == "12345.5 and 0.3333"


@pytest.mark.parametrize("condition", ["z > nothing", "z > land_cover.bldgs"])
def test_rule_on_an_unknown_value_is_refused(monkeypatch, condition):
    rule = Rule(condition, message="No.", gives="doubt", source="none")
    monkeypatch.setattr(SiteProperties, "rules", (rule,))
    with pytest.raises(rule_check.ReadConditionError, match="there is no value"):
        compile_rules.__wrapped__()


# --- the second group: land cover fractions, whose sum needs seven values ---

_COVER = f"{_SITE}.land_cover"
_SUM = "area_total == 1"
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
        ({"roughness_sublayer": "HF08"}, {"cannot run": {"canopy_plan_area > 0"}}),
        ({"roughness_length_heat": "VG00"}, {"doubt": {"bldgs.sfr > 0"}}),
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
_PAIR = "storage_heat is one of ehc, stebbs"


@pytest.mark.parametrize(
    ("storage_heat", "fractions", "expected"),
    [
        ("ohm", {}, {"cannot run": {_PAIR}}),
        ("ehc", {}, {}),
        ("ohm", _FLAT, {}),
    ],
)
def test_methods_that_do_not_go_together(storage_heat, fractions, expected):
    physics = {**_SPARTACUS, "storage_heat": storage_heat}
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
_RISING = "height[i + 1] > height[i]"
_FULL = "building_frac[i] + veg_frac[i] <= 1.000001"
_FALLING = {"height": [0, 24, 13.1, 35], "veg_frac": [0.7, 0, 0]}


def _layered(net_radiation="spartacus", storage_heat="ehc", **lists):
    """Return the sample with lists of the vertical layers and two methods changed."""
    document = _config(
        physics={
            "net_radiation": {net_radiation: {"ldown": "air"}},
            "storage_heat": storage_heat,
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
    assert Comparison.read(condition).failing(values) == failing


@pytest.mark.parametrize("condition", ["a[i - 1] < a[i]", "a[j] < 1", "a[i] < i"])
def test_brackets_hold_a_number_or_i(condition):
    with pytest.raises(ValueError):
        Comparison.read(condition)


def test_message_cannot_show_a_whole_list():
    with pytest.raises(ValueError, match="as one number"):
        Rule("a[i] < 1", message="{a}", gives="doubt", source="x")


@pytest.mark.parametrize(
    ("condition", "said"),
    [
        ("height > 1", r"'height' is a list: say height\[i\]"),
        ("nlayer[0] > 1", "'nlayer' is one number"),
        ("roofs.alb[i] < 1", "there is no value 'roofs.alb'"),
    ],
)
def test_wrong_use_of_brackets_is_refused_with_a_reason(monkeypatch, condition, said):
    rule = Rule(condition, message="No.", gives="doubt", source="none")
    monkeypatch.setattr(VerticalLayers, "rules", (rule,))
    with pytest.raises(rule_check.ReadConditionError, match=said):
        compile_rules.__wrapped__()


# --- ``when``, written like the condition ---


def _only(monkeypatch, cls, *rules):
    """Let *rules* be the only ones, and return them bound."""
    for other in (SiteProperties, LandCover, VerticalLayers):
        monkeypatch.setattr(other, "rules", rules if other is cls else ())
    bound = compile_rules.__wrapped__()
    monkeypatch.setattr(rule_check, "compile_rules", lambda: bound)


def _trial(condition, when=None):
    return Rule(condition, when=when, message="No.", gives="doubt", source="none")


def test_when_on_an_entry_picks_the_layers(monkeypatch):
    _only(monkeypatch, VerticalLayers, _trial("height[i] > 20", "veg_frac[i] > 0"))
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
        ("snow_use is disabled", True),
    ],
)
def test_when_decides_where_a_rule_is_judged(monkeypatch, when, judged):
    _only(monkeypatch, SiteProperties, _trial("lat > 90", when))
    assert bool(check_config(_layered()).findings) == judged


def test_false_part_of_when_decides_although_another_is_unusable(monkeypatch):
    _only(monkeypatch, SiteProperties, _trial("lat > 90", "z > 100 and h_std > 1"))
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
    ],
)
def test_when_with_a_wrong_name_is_refused(monkeypatch, condition, when, said):
    with pytest.raises(rule_check.ReadConditionError, match=said):
        _only(monkeypatch, SiteProperties, _trial(condition, when))


@pytest.mark.parametrize(
    ("condition", "when"),
    [("a > 1", "b[i] > 0"), ("a > 1", "b > 1 or c > 1"), ("a > 1", "b is one of")],
)
def test_when_that_cannot_be_read_is_refused(condition, when):
    with pytest.raises(ValueError):
        _trial(condition, when)
