"""The rules on the starting values of a run that goes on from a saved state (gh#3605).

The states here are made up, as only the compiled model can write and read one. Those of
real runs are judged in ``test/native/test_saved_state_checks.py``.
"""

from __future__ import annotations

from pathlib import Path
from typing import Any

from edited_sample import judged_as, sample_with
import pytest

from supy.data_model.core.rule import Rule, RuleError
from supy.data_model.validation import engine
from supy.data_model.validation.deciding_rules import SETTING
from supy.data_model.validation.rule_binding import bind_rules
from supy.data_model.validation.rule_check import Report, check_config
from supy.data_model.validation.saved_state import saved_facts, saved_values

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

STATES = "initial_states"
START = f"sites[0].{STATES}"
COVER = "sites[0].properties.land_cover"
NAME = "summer.json"


def _state(**values: float | None) -> dict[str, Any]:
    """Return a fit state for one grid, with *values* such as ``paved__soilstore``."""
    snow = {"snowfrac": 0.0, "snowpack": 0.0, "snowwater": 0.0}
    fields = {"soilstore": 100.0, "snowdens": 200.0, "icefrac": 0.0, **snow}
    plants = {
        "evetr": {"lai_id": 4.0, "alb_id": 0.11},
        "dectr": {"lai_id": 2.0, "alb_id": 0.15, "porosity_id": 0.3},
        "grass": {"lai_id": 2.0, "alb_id": 0.2},
    }
    names = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    state: dict[str, Any] = {n: {**fields, **plants.get(n, {})} for n in names}
    state["snowalb"] = 0.5
    for name, value in values.items():
        surface, _, field = name.rpartition("__")
        (state[surface] if surface else state)[field] = value
    return state


def _rule(**parts: Any) -> Rule:
    """Return a rule that no function stands beside."""
    given = {"message": "It is so.", "gives": "cannot run", "source": "A test"}
    given |= {"code": "value.out_of_range", "category": "INITIAL_STATES"}
    return Rule(name="made_here", passes=[{}], fails=[{}], **(given | parts))


def _judged(
    saved: dict[int, Any] | None,
    edits: dict[str, Any] | None = None,
    *,
    file: str | None = NAME,
    rule: Rule | None = None,
) -> Report:
    rules = None if rule is None else bind_rules([rule])
    facts = saved_facts(saved, file)
    return check_config(sample_with(edits or {}), rules=rules, files=facts)


def test_the_facts_of_a_saved_state_are_by_grid():
    facts = saved_facts(
        {1: _state(snowalb=0.6), 7: _state(paved__soilstore=None)}, NAME
    )
    assert facts["saved.file.name"] == NAME
    assert facts["saved.snowalb"] == {1: 0.6, 7: 0.5}
    assert facts["saved.paved.soilstore"] == {1: 100.0}
    assert facts.keys() - {"saved.file.name"} == saved_values()
    # A new run has none, and of a state that cannot be used only the name is known.
    assert saved_facts(None, NAME) == {}
    unusable = saved_facts({}, None)
    assert unusable.pop("saved.file.name") == "the saved state"
    assert not any(unusable.values())


@pytest.mark.parametrize("file", [NAME, None])
def test_the_message_names_the_file_the_value_and_what_to_change(file):
    report = _judged({1: _state(paved__soilstore=200.0)}, file=file)
    (found,) = report.findings
    assert found.gives == "cannot run"
    assert found.paths == (f"{COVER}.paved.soil_store_capacity",)
    named = file or "the saved state"
    assert found.message.startswith(
        f"The run continues from {named}. This check read from it 200 for "
        "initial_states.paved.soilstore. "
    )


@pytest.mark.parametrize("water", [200.0, 150.0000001, 150.00000000000003])
def test_a_message_has_one_number_for_a_saved_value(water):
    """It is that of the file, also where it lies just above the limit."""
    (found,) = _judged({1: _state(paved__soilstore=water)}).findings
    told = f"{water:g}" if water == 200 else repr(water)
    assert f"read from it {told} for initial_states.paved.soilstore. " in found.message
    assert f"starts with {told} mm of water, but it can hold only 150" in found.message


#: SPARTACUS with an albedo of its own for direct light.
DIRECT = {
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
    "model.physics.storage_heat": "ehc",
    "sites[0].properties.spartacus.use_sw_direct_albedo": 1,
    "sites[0].properties.spartacus.ground_albedo_dir_mult_fact": 3,
}


def test_what_a_calculation_only_reads_is_not_told_as_the_cause():
    """The albedo of the paved surface is the highest, so those of the plants are not."""
    found = _judged({1: _state()}, DIRECT | {f"{COVER}.paved.alb": 0.6}).findings
    (found,) = (f for f in found if f.rule == "ground_reflects_no_more_than_it_gets")
    start, _, rest = found.message.partition(" The ground would reflect ")
    assert rest
    assert start.startswith(f"The run continues from {NAME}. This check read from it ")
    assert "0.2 for initial_states.grass.alb_id" in start
    # Nor is any of them the place to change.
    assert not any("initial_states" in path for path in found.paths)


@pytest.mark.parametrize(
    ("field", "value", "place"),
    [
        ("grass__alb_id", 0.9, f"{COVER}.grass.alb_max"),
        ("grass__alb_id", 0.01, f"{COVER}.grass.alb_min"),
        ("grass__soilstore", 200.0, f"{COVER}.grass.soil_store_capacity"),
        ("dectr__lai_id", 0.0, f"{COVER}.dectr.lai.lai_power"),
        # No field of the configuration allows such a number, or sets a limit.
        ("grass__soilstore", -1.0, f"{START}.grass.soilstore"),
        ("dectr__porosity_id", 0.9, f"{START}.dectr.porosity_id"),
    ],
)
def test_the_field_to_change_is_the_one_that_sets_the_limit(field, value, place):
    name = f"initial_states.{field.replace('__', '.')}"
    rule = _rule(condition=f"{name} >= 999", message=f"It is {{{name}}}.")
    (found,) = _judged({1: _state(**{field: value})}, rule=rule).findings
    assert found.paths == (place,)
    assert found.message == (
        f"The run continues from {NAME}. This check read from it {value:g} for {name}. "
        f"It is {value:g}."
    )


def test_each_saved_value_that_a_check_read_is_named():
    edits = {"model.physics.snow": "enabled"}
    saved = _state(grass__soilstore=200.0, grass__snowfrac=1.0)
    (found,) = _judged({1: saved}, edits).findings
    assert found.paths[0] == f"{COVER}.grass.soil_store_capacity"
    assert (
        "read from it 200 for initial_states.grass.soilstore and 1 for "
        "initial_states.grass.snowfrac. "
    ) in found.message


def test_what_the_configuration_holds_is_not_judged_in_place_of_a_saved_value():
    wrong = {f"{START}.paved.soilstore": 500.0, f"{START}.grass.alb_id": {"value": "x"}}
    assert _judged(None, wrong).outcome == "cannot run"
    assert _judged({1: _state()}, wrong).outcome == "no problem found"
    # Nor does it matter whether there is anything.
    nothing = {f"{START}.paved": ..., f"{START}.grass.alb_id": None}
    assert _judged({1: _state()}, nothing).outcome == "no problem found"


@pytest.mark.parametrize("parts", [{}, {"yardstick": [f"{STATES}.paved.soilstore"]}])
def test_no_form_of_a_rule_reaches_the_configured_value(parts):
    """A yardstick is the number of the file, and that is the file of the state."""
    name = f"{STATES}.paved.soilstore"
    rule = _rule(condition=f"{name} <= 150", message=f"It is {{{name}}}.", **parts)
    for configured, water in ((200.0, 100.0), (100.0, 200.0), ({"value": "x"}, 100.0)):
        edits = {f"{START}.paved.soilstore": configured}
        found = _judged({1: _state(paved__soilstore=water)}, edits, rule=rule).findings
        assert [f.message.rpartition(" It is ")[2] for f in found] == (
            ["200."] if water > 150 else []
        )
    report = _judged({1: _state(paved__soilstore=None)}, rule=rule)
    assert [done.rule for done in report.not_checked] == ["made_here"]


def test_a_yardstick_that_the_run_does_not_read_is_the_saved_one_too():
    """No other way to the value would find it, as snow is off in the sample."""
    name = f"{STATES}.snowalb"
    rule = _rule(condition=f"{name} <= 0.6", yardstick=[name])
    for configured, saved in ((0.7, 0.5), (0.5, 0.7)):
        edits = {f"{START}.snowalb": configured}
        found = _judged({1: _state(snowalb=saved)}, edits, rule=rule).findings
        assert len(found) == (saved > 0.6)


def test_an_example_with_a_saved_value_is_one_of_a_run_that_goes_on():
    name = "saved.paved.soilstore"
    bounds = bind_rules([
        _rule(condition=f"{name} <= 150", message=f"It is {{{name}}}.")
    ])
    assert judged_as(bounds, {name: 100.0}) == "passes"
    assert judged_as(bounds, {name: 200.0}) == "fails"


def test_whether_a_block_is_given_is_asked_of_the_state():
    rule = _rule(condition=f"{STATES}.paved is given", message="It is left out.")
    nothing = {f"{START}.paved": ...}
    assert _judged(None, nothing, rule=rule).findings
    assert not _judged({1: _state()}, nothing, rule=rule).findings
    assert _judged({}, rule=rule).findings


def test_whether_a_value_is_given_is_asked_of_the_state():
    name = f"{STATES}.grass.alb_id"
    rule = _rule(condition=f"{name} is given", message="It is left out.")
    left_out, given = {f"{START}.grass.alb_id": None}, {f"{START}.grass.alb_id": 0.2}
    assert _judged(None, left_out, rule=rule).findings
    assert not _judged({1: _state()}, left_out, rule=rule).findings
    found = _judged({1: _state(grass__alb_id=None)}, given, rule=rule).findings
    assert [one.message for one in found if one.rule] == ["It is left out."]


@pytest.mark.parametrize(
    "saved",
    [{}, {2: _state()}, {1: _state(paved__soilstore=None)}],
    ids=["unusable", "another grid", "no such value"],
)
def test_a_rule_waits_where_the_state_has_no_such_value(saved):
    report = _judged(saved, {f"{START}.paved.soilstore": 500.0})
    held = {done.rule for done in report.not_checked}
    assert "soil_water_that_stays_within_store" in held
    assert all("initial_states" in found.message for found in report.findings)
    place = f"{START}.paved.soilstore"
    (fault,) = (f for f in report.findings if f.paths == (place,))
    assert fault.message == (
        f"The run continues from {NAME}, which has no usable value for "
        "initial_states.paved.soilstore."
    )


def test_each_site_starts_from_the_values_of_its_own_grid():
    site = sample_with({})["sites"][0]
    edits = {"sites": [site, {**site, "name": "B", "gridiv": 7}]}
    saved = {1: _state(), 7: _state(paved__soilstore=200.0)}
    (found,) = _judged(saved, edits).findings
    assert found.paths == ("sites[1].properties.land_cover.paved.soil_store_capacity",)
    # The second has no state.
    report = _judged({1: saved[7]}, edits)
    places = {path for found in report.findings for path in found.paths}
    assert f"{COVER}.paved.soil_store_capacity" in places
    assert "sites[1].initial_states.paved.soilstore" in places


def test_a_rule_can_use_the_facts_of_a_saved_state():
    rule = _rule(
        condition="saved.paved.soilstore <= 50",
        message="{saved.file.name} has {saved.paved.soilstore} mm.",
    )
    (found,) = _judged({1: _state()}, rule=rule).findings
    assert found.message.endswith(f"{NAME} has 100 mm.")
    assert found.paths == (f"{COVER}.paved.soil_store_capacity",)
    assert not _judged({1: _state(paved__soilstore=50.0)}, rule=rule).findings
    # A message alone can name the file, and a surface can stand for each in turn.
    each = _rule(condition="saved.surface.lai_id >= 100")
    assert len(_judged({1: _state()}, rule=each).findings) == 3
    shown = _rule(
        condition="lat >= 90", message="In {saved.file.name}, {saved.snowalb}."
    )
    snow = {"model.physics.snow": "enabled"}
    for albedo, told in ((0.63, "0.63"), (None, "not known")):
        found = _judged({1: _state(snowalb=albedo)}, snow, rule=shown).findings
        (found,) = (one for one in found if one.rule)
        assert found.message == f"In {NAME}, {told}."
    # It is not about a new run.
    fresh = _judged(None, rule=rule)
    assert (fresh.findings, fresh.judged, fresh.not_checked) == ((), (), ())


@pytest.mark.parametrize(
    ("parts", "reason"),
    [
        ({"condition": "saved.paved.soil_store <= 50"}, "saved.paved.soil_store"),
        ({"condition": "saved.roofs.snowfrac <= 50"}, "saved.roofs.snowfrac"),
        ({"condition": "saved.file.name <= 50"}, "is no number to compare"),
        (
            {"condition": "saved.snowalb <= 1", "message": "{saved.file.path}"},
            "saved.file.path",
        ),
        (
            {"condition": "saved.snowalb <= 1", "message": "In {forcing.file.name}."},
            "speaks of the file as written and of the saved state",
        ),
    ],
)
def test_a_rule_on_a_fact_that_does_not_fit_is_refused(parts, reason):
    with pytest.raises(RuleError, match=reason):
        bind_rules([_rule(**parts)])


def test_a_doubt_about_a_saved_value_is_told_only_if_it_is_about_the_state():
    plain = _rule(condition="initial_states.paved.soilstore <= 50", gives="doubt")
    about = _rule(condition="saved.paved.soilstore <= 50", gives="doubt")
    # Neither waits for the forcing.
    assert not any(bound.is_on_a_file for bound in bind_rules([plain, about]))
    assert _judged(None, {f"{START}.paved.soilstore": 100.0}, rule=plain).findings
    assert not _judged({1: _state()}, rule=plain).findings
    assert _judged({1: _state()}, rule=about).findings


def _said(
    monkeypatch: pytest.MonkeyPatch,
    setting: str,
    checkpoint: Path | str | None,
    *,
    water: float = 200.0,
    rule: str = "land_cover",
    place: str = f"{COVER}.paved.soil_store_capacity",
) -> dict[str, Any]:
    """Return what a validation with *setting* says on the *water* in the state.

    Without the compiled model, no file can be read: what is in it is made up here.
    """
    saved = {1: _state(paved__soilstore=water)}
    monkeypatch.setenv(SETTING, setting)
    monkeypatch.setattr(engine, "fitting_saved_states", lambda *_: saved)
    own = {"_saved_states": saved} if checkpoint is None else {"checkpoint": checkpoint}
    report = engine.ValidationEngine().validate(sample_with({}), **own)
    errors = [found for found in report.findings if found["severity"] == "ERROR"]
    (found,) = (found for found in errors if found["rule_id"] == rule)
    assert found["code"] == "value.out_of_range"
    assert found["yaml_path"] == place
    assert found["message"].count("The run continues from") == 1
    return found


@pytest.mark.parametrize("as_type", [str, Path])
def test_a_report_names_the_file_as_the_caller_did(monkeypatch, tmp_path, as_type):
    path = as_type(tmp_path / NAME)
    found = _said(monkeypatch, "graph", path)
    assert f"continues from {path}. This check read from it 200 " in found["message"]


def test_a_saved_value_that_cannot_be_changed_is_not_offered_a_new_one(monkeypatch):
    """The function suggests another soilstore, which would change nothing here."""
    found = _said(monkeypatch, "graph", None)
    assert found["verdict"] == "needs_input"
    assert found["suggested_value"] is None


def test_a_state_that_is_no_file_is_called_the_saved_state(monkeypatch):
    found = _said(monkeypatch, "graph", None)
    assert "from the saved state. This check read from it 200 for" in found["message"]


def test_what_a_function_says_on_a_saved_value_names_the_file_too(
    monkeypatch, tmp_path
):
    path = tmp_path / NAME
    for setting, called in (("graph", path), ("functions", "a saved state")):
        found = _said(
            monkeypatch,
            setting,
            path,
            water=-1.0,
            rule="saved_state_values",
            place=f"{START}.paved.soilstore",
        )
        assert found["message"].endswith(
            "saved paved.soilstore is -1 mm; the smallest value is 0 mm. The run "
            f"continues from {called}, which holds this value."
        )


def test_the_functions_say_what_they_said(monkeypatch, tmp_path):
    for checkpoint in (None, tmp_path / NAME):
        found = _said(monkeypatch, "functions", checkpoint)
        assert found["message"] == (
            "Surface 'paved' has initial soilstore 200 mm above "
            "soil_store_capacity=150 mm. The model does not move the excess on this "
            "surface to runoff before the surfaces exchange soil water. The run can "
            "stop, or a surface can lose its soil water. The run continues from a "
            "saved state, which holds this value."
        )
