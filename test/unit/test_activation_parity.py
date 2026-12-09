"""Pin where the engine and the Phase A pre-check disagree on field activation.

Whether a field is read under a given set of model switches is stated twice in
the validator: by ``engine._is_live_model_field_inactive`` on the constructed
model, and by ``phase_a._phase_a_field_unread`` on the document, which since
gh#2686 reads the read conditions declared on the schema
(``validation.read_conditions``). The engine predicate was written separately
and the two do not agree everywhere (gh#2662). Until the engine reads the same
declarations (gh#2687), this module keeps the difference from moving
unnoticed.

How each side is traced. Neither walker is re-implemented here. For every
setting, the production walkers run unchanged on their own data:

- the engine: ``engine._validate_live_model_shapes`` on the model built by
  ``SUEWSConfig(**mapping)``;
- Phase A: ``phase_a.find_missing_parameters_from_schema`` on the mapping
  the model was built from (it strips ``ref`` blocks and normalises the
  document itself).

The sample's physics block is flattened once (``flatten_physics_in_config``)
before the settings are made, so both walkers start from the flat selector
form. A disagreement that arises only from reading the readable or nested
spelling of a selector is therefore not seen here.

Record-only spies wrap the predicates the walkers look up as module globals.
Each spy calls the original, records (path, answer) and returns the answer
unchanged; the engine walker is also wrapped, only to learn the path of the
model each predicate call is about. The spies are installed for the
evaluation only and removed before any test runs. Wrapping private module
globals is an exception to the ban on monkeypatching the system under test
(``.claude/rules/tests/patterns.md``), accepted by the software maintainer
for this guard (gh#2665) because the wrappers change no answer and the guard
is removed once one statement of activation replaces the two predicates.

What is compared, per setting and per concrete path (list indices are kept,
so a difference on one element of a list is its own entry):

- predicate gaps: paths both walkers ask about on which the two field
  predicates answer differently;
- the engine's recursion guard (``_is_live_model_entirely_inactive``), which
  production consults only when it descends into a model: the paths where it
  stops the descent, kept as its own observation;
- paths only one walker asks about, recorded at their topmost point (a path
  whose nearest ancestor field is not itself asked about by that walker
  alone); descendants of such a path are not listed;
- switch values the constructor refuses, by switch and value.

The settings are the bundled sample with each enum-valued switch of
``ModelPhysics``, and the STEBBS toggle, set to each of its values in turn.
Every setting is built through the public constructor from a mapping. A value
the constructor refuses is recorded by switch and value; when the refusal
names another requirement (SPARTACUS radiation needs a facet-resolved storage
heat method, STEBBS storage heat needs SPARTACUS and the STEBBS toggle,
observed soil moisture needs an observation layer), the value is evaluated
once more with exactly that companion change, labelled
``switch=MEMBER+other=MEMBER`` (or ``+soil_observation``).

What is not compared. Only the answers on paths both walkers ask about are
compared; on a path only one walker asks about, the visit is recorded but the
answer is not, so a change of answer there (for example below
``model.physics.stebbs``, where the pre-check stops and the engine descends)
is not seen. The settings vary switches only: a branch of either predicate
that depends on land-cover fractions or on other data the sample holds fixed
is exercised at the sample's values alone.

The observations must equal ``known_activation_parity_gaps.json`` exactly. A
test fails when a gap (or any other recorded observation) appears or
disappears; update the ledger in the same change and say why in that change.
The ledger records observations, not intent: an entry says the two
predicates differ there, not which of them is right.

Regenerate the ledger (it is generated output; never edit it by hand):

    python test/unit/test_activation_parity.py --write
"""

from __future__ import annotations

import argparse
from copy import deepcopy
import enum
import json
from pathlib import Path
import re
import typing

from pydantic import ValidationError
import pytest

from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.core.type import RefValue
from supy.data_model.validation import engine
from supy.data_model.validation.pipeline import phase_a

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

LEDGER_PATH = Path(__file__).parent / "known_activation_parity_gaps.json"
SCHEMA_VERSION = 2
REGENERATE_COMMAND = "python test/unit/test_activation_parity.py --write"

ENGINE_ONLY_UNREAD = "engine_only_unread"
PRECHECK_ONLY_UNREAD = "precheck_only_unread"
ENGINE_ONLY_VISITED = "engine_only_visited"
PRECHECK_ONLY_VISITED = "precheck_only_visited"
GUARD_UNREAD = "unread"

# Ledger sections: name -> the observation keys each group in it carries.
SECTIONS = {
    "predicate_gaps": (ENGINE_ONLY_UNREAD, PRECHECK_ONLY_UNREAD),
    "engine_recursion_guard": (GUARD_UNREAD,),
    "visited_by_one_walker": (ENGINE_ONLY_VISITED, PRECHECK_ONLY_VISITED),
}

_STEBBS_TOGGLE = "stebbs.enabled"
_TRAILING_STEP = re.compile(r"(\.[^.\[\]]+|\[\d+\])$")

LEDGER_DESCRIPTION = (
    "Generated by test_activation_parity.py; do not edit by hand (gh#2662). "
    "Each setting is the bundled sample with one ModelPhysics enum switch, or "
    "the STEBBS toggle, set to one value, built with SUEWSConfig(**mapping); "
    "a setting is labelled 'switch=MEMBER'. The production engine walker "
    "(_validate_live_model_shapes) runs on the constructed model and the "
    "production Phase A walker (find_missing_parameters_from_schema) runs on "
    "the mapping the model was built from (physics block flattened first); "
    "record-only spies log each predicate call. "
    "'predicate_gaps': paths both walkers ask about where only the engine "
    "('engine_only_unread') or only Phase A ('precheck_only_unread') calls "
    "the field unread. 'engine_recursion_guard': paths where the engine's "
    "whole-model guard stops a descent the field predicate allowed. "
    "'visited_by_one_walker': topmost paths only the engine or only Phase A "
    "asks about (descendants not listed). 'refused_values': switch values "
    "the constructor refuses with the other switches as the sample has them; "
    "where the refusal names another requirement the value is evaluated with "
    "that companion change instead, labelled 'switch=MEMBER+other=MEMBER' or "
    "'+soil_observation', and a refused companion setting is listed with its "
    "suffix. In each section, "
    "settings with identical observations share a group; 'base' is the "
    "observation of the largest group, and each group lists what it adds to "
    "('added') and removes from ('removed') the base. Every evaluated setting "
    "is in exactly one group per section. Paths keep their list indices. "
    "Entries record "
    "observations, not which side is right. The test fails when a gap or any "
    "other observation appears or disappears: regenerate this file in the "
    "same change and say why."
)

# One setting's observations: {section: {key: {concrete path, ...}}}.
Observation = dict[str, dict[str, set[str]]]


def _enum_of(annotation) -> type[enum.Enum] | None:
    """Return the enum class inside a switch annotation, if there is one."""
    if isinstance(annotation, type) and issubclass(annotation, enum.Enum):
        return annotation
    for arg in typing.get_args(annotation):
        found = _enum_of(arg)
        if found is not None:
            return found
    return None


def _switch_grid() -> list[tuple[str, str, object]]:
    """List every setting as (switch, label, value written into the mapping)."""
    grid: list[tuple[str, str, object]] = []
    for name, field_info in ModelPhysics.model_fields.items():
        enum_cls = _enum_of(field_info.annotation)
        if enum_cls is not None:
            grid.extend(
                (name, member.name, {"value": member.value}) for member in enum_cls
            )
    grid.extend([(_STEBBS_TOGGLE, "True", True), (_STEBBS_TOGGLE, "False", False)])
    return grid


def _raw_switch(switch: str, label: str) -> object:
    """Return the mapping value for one switch setting, looked up by label."""
    for name, member_label, raw_value in _switch_grid():
        if (name, member_label) == (switch, label):
            return raw_value
    raise KeyError(f"{switch}={label}")


def _set_switch(mapping: dict, switch: str, raw_value: object) -> None:
    physics = mapping["model"]["physics"]
    if switch == _STEBBS_TOGGLE:
        physics["stebbs"]["enabled"] = raw_value
    else:
        physics[switch] = raw_value


def _setting_mapping(baseline: dict, switch: str, raw_value: object) -> dict:
    """Return a copy of the flattened sample with one switch set."""
    mapping = deepcopy(baseline)
    _set_switch(mapping, switch, raw_value)
    return mapping


# Values the constructor refuses alone because a root validator names another
# requirement. Each is evaluated once more with exactly what its refusal
# message asks for, so the setting is still covered through the public
# constructor; the bare refusal stays recorded. Companion switches are given
# by member label. Values refused as unavailable have no companion.
_SPARTACUS_WITH_EHC = (("storage_heat", "EHC"),)
_STEBBS_COUPLED = (("net_radiation", "LDOWN_SS_AIR"), (_STEBBS_TOGGLE, "True"))
_SWITCH_COMPANIONS: dict[tuple[str, str], tuple[tuple[str, str], ...]] = {
    ("net_radiation", "LDOWN_SS_OBSERVED"): _SPARTACUS_WITH_EHC,
    ("net_radiation", "LDOWN_SS_CLOUD"): _SPARTACUS_WITH_EHC,
    ("net_radiation", "LDOWN_SS_AIR"): _SPARTACUS_WITH_EHC,
    ("storage_heat", "STEBBS"): _STEBBS_COUPLED,
    ("emissions", "STEBBS"): (("storage_heat", "STEBBS"), *_STEBBS_COUPLED),
}
_OBSERVED_SOIL = ("soil_moisture", "OBSERVED")
_NON_WATER_SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
# Test data, read only when soil_moisture is OBSERVED: a field capacity with
# capacity * soil_depth >= soil_store_capacity on every sample surface.
_OBSERVED_SOIL_FIELD_CAPACITY = 0.6
_MM_PER_M = 1000.0


def _plain(value: object) -> object:
    return value.get("value") if isinstance(value, dict) else value


def _add_observed_soil(mapping: dict) -> None:
    """Add the whole-store observation layer observed soil moisture requires."""
    for site in mapping["sites"]:
        properties = site["properties"]
        land_cover = properties["land_cover"]
        depth_mm = _plain(land_cover["paved"]["soil_depth"])
        properties["soil_observation"] = {"layer_depth": depth_mm / _MM_PER_M}
        for surface in _NON_WATER_SURFACES:
            land_cover[surface]["soil_field_capacity"] = _OBSERVED_SOIL_FIELD_CAPACITY


def _companion(switch: str, label: str) -> tuple[str, object, list] | None:
    """Return (label suffix, mapping editor, switches it sets) for a refused value."""
    if (switch, label) == _OBSERVED_SOIL:
        return "+soil_observation", _add_observed_soil, []
    others = _SWITCH_COMPANIONS.get((switch, label))
    if others is None:
        return None

    requested = [(other, _raw_switch(other, label_)) for other, label_ in others]

    def edit(mapping: dict) -> None:
        for other, raw_value in requested:
            _set_switch(mapping, other, raw_value)

    suffix = "".join(f"+{other}={other_label}" for other, other_label in others)
    return suffix, edit, requested


def _built_value(config: SUEWSConfig, switch: str) -> object:
    """Read the switch back from the constructed model as a plain value."""
    physics = config.model.physics
    if switch == _STEBBS_TOGGLE:
        value = physics.stebbs.enabled
    else:
        value = getattr(physics, switch)
    value = getattr(value, "value", value)  # RefValue
    return getattr(value, "value", value)  # enum member


class _Recorder:
    """Record-only spies for the predicates the two production walkers call."""

    def __init__(self) -> None:
        self._stack: list[tuple[object, str]] = []
        self.engine_field: dict[str, set[bool]] = {}
        self.engine_guard: dict[str, set[bool]] = {}
        self.precheck_field: dict[str, set[bool]] = {}
        self._walk = engine._validate_live_model_shapes
        self._field = engine._is_live_model_field_inactive
        self._guard = engine._is_live_model_entirely_inactive
        self._precheck = phase_a._phase_a_field_unread

    def reset(self) -> None:
        self.engine_field, self.engine_guard, self.precheck_field = {}, {}, {}

    def _current_path(self, model_obj) -> str:
        owner, path = self._stack[-1]
        assert owner is model_obj, "engine predicate called outside its walker frame"
        return path

    def walk(self, model_obj, *, ref_value_cls, path=""):
        self._stack.append((model_obj, path))
        try:
            return self._walk(model_obj, ref_value_cls=ref_value_cls, path=path)
        finally:
            self._stack.pop()

    def field(self, model_obj, field_name):
        answer = self._field(model_obj, field_name)
        path = self._current_path(model_obj)
        full = f"{path}.{field_name}" if path else field_name
        self.engine_field.setdefault(full, set()).add(answer)
        return answer

    def guard(self, model_obj):
        answer = self._guard(model_obj)
        path = self._current_path(model_obj)
        self.engine_guard.setdefault(path, set()).add(answer)
        return answer

    def precheck(self, view, full_path):
        answer = self._precheck(view, full_path)
        self.precheck_field.setdefault(full_path, set()).add(answer)
        return answer

    def install(self, patcher: pytest.MonkeyPatch) -> None:
        patcher.setattr(engine, "_validate_live_model_shapes", self.walk)
        patcher.setattr(engine, "_is_live_model_field_inactive", self.field)
        patcher.setattr(engine, "_is_live_model_entirely_inactive", self.guard)
        patcher.setattr(phase_a, "_phase_a_field_unread", self.precheck)


def _parent(path: str) -> str:
    """Return the nearest ancestor field path ('' at the root)."""
    while True:
        path, stripped = _TRAILING_STEP.subn("", path)
        if not stripped:
            return ""  # a root-level field
        if not path.endswith("]"):
            return path


def _topmost(only: set[str]) -> set[str]:
    """Keep the paths in *only* whose nearest ancestor is not itself in *only*."""
    return {path for path in only if _parent(path) not in only}


def _observe(recorder: _Recorder) -> tuple[Observation, int]:
    """Classify one setting's trace on concrete paths."""
    engine_paths = set(recorder.engine_field)
    precheck_paths = set(recorder.precheck_field)
    both = engine_paths & precheck_paths
    obs: Observation = {
        section: {key: set() for key in keys} for section, keys in SECTIONS.items()
    }
    gaps = obs["predicate_gaps"]
    for path in both:
        engine_says = recorder.engine_field[path]
        precheck_says = recorder.precheck_field[path]
        if True in engine_says and False in precheck_says:
            gaps[ENGINE_ONLY_UNREAD].add(path)
        if False in engine_says and True in precheck_says:
            gaps[PRECHECK_ONLY_UNREAD].add(path)
    obs["engine_recursion_guard"][GUARD_UNREAD] = {
        path for path, answers in recorder.engine_guard.items() if True in answers
    }
    one = obs["visited_by_one_walker"]
    one[ENGINE_ONLY_VISITED] = _topmost(engine_paths - precheck_paths)
    one[PRECHECK_ONLY_VISITED] = _topmost(precheck_paths - engine_paths)
    return obs, len(both)


def _build(mapping: dict) -> SUEWSConfig | None:
    """Build the model through the public constructor; None when it refuses."""
    try:
        return SUEWSConfig(**deepcopy(mapping))
    except ValidationError:
        return None


def _constructed_settings(baseline: dict):
    """Yield (switch, label, requested, mapping, model or None) per setting.

    *requested* lists every (switch, raw value) pair the setting names: the
    varied switch first, then any companion switches.

    A refused value is yielded with no model, followed by its companion
    setting when it has one (the model is None again if that is refused too).
    """
    for switch, label, raw_value in _switch_grid():
        mapping = _setting_mapping(baseline, switch, raw_value)
        config = _build(mapping)
        requested = [(switch, raw_value)]
        yield switch, label, requested, mapping, config
        companion = _companion(switch, label) if config is None else None
        if companion is not None:
            suffix, edit, others = companion
            edit(mapping)
            yield switch, label + suffix, requested + others, mapping, _build(mapping)


def evaluate() -> dict:
    """Trace both production walkers over every setting; return plain data.

    Keys: "settings" {label: Observation}, "refused" and "accepted"
    {switch: [labels]}, "mismatched" [labels], "counts" {name: {label: int}}.
    """
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    baseline = safe_load_yaml(sample.read_text(encoding="utf-8"))
    flatten_physics_in_config(baseline)

    result: dict = {
        "settings": {},
        "refused": {},
        "accepted": {},
        "mismatched": [],
        "counts": {
            "both_visited": {},
            "engine_only_visited_all": {},
            "precheck_only_visited_all": {},
            "engine_field_asked": {},
            "engine_guard_asked": {},
            "precheck_field_asked": {},
        },
    }
    counts = result["counts"]
    recorder = _Recorder()
    with pytest.MonkeyPatch.context() as patcher:
        recorder.install(patcher)
        for switch, label, requested, mapping, config in _constructed_settings(
            baseline
        ):
            if config is None:
                result["refused"].setdefault(switch, []).append(label)
                continue
            setting = f"{switch}={label}"
            result["accepted"].setdefault(switch, []).append(label)
            if any(
                _built_value(config, name) != _plain(raw_value)
                for name, raw_value in requested
            ):
                result["mismatched"].append(setting)
            recorder.reset()
            engine._validate_live_model_shapes(config, ref_value_cls=RefValue)
            phase_a.find_missing_parameters_from_schema(mapping)
            result["settings"][setting], counts["both_visited"][setting] = _observe(
                recorder
            )
            engine_paths = set(recorder.engine_field)
            precheck_paths = set(recorder.precheck_field)
            counts["engine_only_visited_all"][setting] = len(
                engine_paths - precheck_paths
            )
            counts["precheck_only_visited_all"][setting] = len(
                precheck_paths - engine_paths
            )
            counts["engine_field_asked"][setting] = len(engine_paths)
            counts["engine_guard_asked"][setting] = sum(
                1 for path in recorder.engine_guard if path
            )
            counts["precheck_field_asked"][setting] = len(precheck_paths)
    return result


def _section(settings: dict[str, Observation], section: str) -> dict:
    """Store one section as a base observation plus per-group differences.

    Settings with identical observations form a group. The base is the
    observation of the largest group (ties go to the group whose first label
    sorts first); every group lists what it adds to and removes from the base.
    """
    keys = SECTIONS[section]
    groups: dict[tuple, list[str]] = {}
    for setting, obs in settings.items():
        signature = tuple(tuple(sorted(obs[section][key])) for key in keys)
        groups.setdefault(signature, []).append(setting)
    base_signature = min(
        groups, key=lambda sig: (-len(groups[sig]), sorted(groups[sig])[0])
    )
    base = {key: set(paths) for key, paths in zip(keys, base_signature)}
    rows = []
    for signature, members in groups.items():
        row: dict[str, object] = {"settings": sorted(members)}
        for key, paths in zip(keys, signature):
            row[key] = {
                "added": sorted(set(paths) - base[key]),
                "removed": sorted(base[key] - set(paths)),
            }
        rows.append(row)
    return {
        "base": {key: sorted(base[key]) for key in keys},
        "groups": sorted(rows, key=lambda row: row["settings"][0]),
    }


def build_ledger(evaluation: dict) -> dict:
    """Render an evaluation as the ledger document, in a deterministic order."""
    ledger: dict[str, object] = {
        "schema_version": SCHEMA_VERSION,
        "description": LEDGER_DESCRIPTION,
        "regenerate": REGENERATE_COMMAND,
        "refused_values": {
            switch: sorted(labels)
            for switch, labels in sorted(evaluation["refused"].items())
        },
    }
    for section in SECTIONS:
        ledger[section] = _section(evaluation["settings"], section)
    return ledger


def _expand(ledger: dict, section: str) -> dict[str, dict[str, set[str]]]:
    """Return {setting: {key: paths}} for one ledger section."""
    base = ledger[section]["base"]
    expanded: dict[str, dict[str, set[str]]] = {}
    for group in ledger[section]["groups"]:
        observation = {
            key: (set(base[key]) | set(group[key]["added"]))
            - set(group[key]["removed"])
            for key in SECTIONS[section]
        }
        for setting in group["settings"]:
            expanded[setting] = observation
    return expanded


def _setting_listing(ledger: dict, section: str) -> tuple[set[str], list[str]]:
    """Return (settings listed, settings listed more than once) for a section."""
    listed = [
        setting for group in ledger[section]["groups"] for setting in group["settings"]
    ]
    repeated = sorted({setting for setting in listed if listed.count(setting) > 1})
    return set(listed), repeated


def _differences(
    observed: dict[str, Observation], ledger: dict, section: str
) -> tuple[list[tuple[str, str, str]], list[tuple[str, str, str]]]:
    """Return (appeared, disappeared) as sorted (setting, kind, path) triples."""
    listed = _expand(ledger, section)
    appeared: list[tuple[str, str, str]] = []
    disappeared: list[tuple[str, str, str]] = []
    for setting in sorted(set(observed) | set(listed)):
        for key in SECTIONS[section]:
            seen = observed.get(setting, {}).get(section, {}).get(key, set())
            pinned = listed.get(setting, {}).get(key, set())
            appeared += [(setting, key, path) for path in sorted(seen - pinned)]
            disappeared += [(setting, key, path) for path in sorted(pinned - seen)]
    return appeared, disappeared


def _section_message(section: str, appeared: list, disappeared: list) -> str:
    return (
        f"{section}: observations appeared or disappeared relative to "
        f"{LEDGER_PATH.name}. Regenerate it in the same change with "
        f"'{REGENERATE_COMMAND}' and say why in that change. "
        f"Appeared (setting, kind, path): {appeared}. "
        f"Disappeared (setting, kind, path): {disappeared}."
    )


@pytest.fixture(scope="module")
def evaluation() -> dict:
    """Trace both production walkers over every setting, once per module."""
    return evaluate()


@pytest.fixture(scope="module")
def ledger() -> dict:
    """Read the committed ledger."""
    return json.loads(LEDGER_PATH.read_text(encoding="utf-8"))


def test_ledger_schema_is_current(ledger):
    """The committed ledger has the layout this module writes."""
    assert ledger.get("schema_version") == SCHEMA_VERSION, (
        f"{LEDGER_PATH.name} has schema_version {ledger.get('schema_version')}, "
        f"expected {SCHEMA_VERSION}; regenerate it with '{REGENERATE_COMMAND}'"
    )


def test_every_switch_keeps_two_values(evaluation):
    """Each switch contributes at least two accepted values, so none drops out."""
    switches = sorted({switch for switch, _, _ in _switch_grid()})

    thin = {
        switch: evaluation["accepted"].get(switch, [])
        for switch in switches
        if len(evaluation["accepted"].get(switch, [])) < 2
    }

    assert not thin, f"switches evaluated at fewer than two values: {thin}"


def test_constructed_model_carries_each_setting(evaluation):
    """The model built from each mapping reports the switch value written into it."""
    mismatched = evaluation["mismatched"]

    assert not mismatched, (
        f"the constructed model does not carry the requested switch value: {mismatched}"
    )


def test_both_walkers_were_traced(evaluation):
    """Every spy saw calls under every setting, and the walkers share paths.

    The guard count leaves out the root model, so the guard must have been
    consulted on at least one nested model.
    """
    counts = evaluation["counts"]
    silent = sorted(
        (name, setting)
        for name in (
            "engine_field_asked",
            "engine_guard_asked",
            "precheck_field_asked",
            "both_visited",
        )
        for setting in evaluation["settings"]
        if counts[name].get(setting, 0) == 0
    )

    assert evaluation["settings"], "no setting was evaluated"
    assert not silent, (
        "a spy recorded nothing for these (count, setting) pairs; the predicate "
        f"it wraps was probably renamed, inlined or no longer called: {silent}"
    )


def test_refused_values_match_ledger(evaluation, ledger):
    """The switch values the constructor refuses are the ones the ledger lists."""
    observed = {
        switch: sorted(labels)
        for switch, labels in sorted(evaluation["refused"].items())
    }

    assert observed == ledger["refused_values"], (
        f"refused switch values appeared or disappeared relative to "
        f"{LEDGER_PATH.name}; regenerate it in the same change with "
        f"'{REGENERATE_COMMAND}' and say why. Observed: {observed}. "
        f"Ledger: {ledger['refused_values']}."
    )


def test_ledger_lists_every_setting_once(evaluation, ledger):
    """Each section lists exactly the evaluated settings, each of them once."""
    evaluated = set(evaluation["settings"])
    problems = {}
    for section in SECTIONS:
        listed, repeated = _setting_listing(ledger, section)
        if listed != evaluated or repeated:
            problems[section] = {
                "not_listed": sorted(evaluated - listed),
                "not_evaluated": sorted(listed - evaluated),
                "listed_twice": repeated,
            }

    assert not problems, (
        f"{LEDGER_PATH.name} does not list every evaluated setting exactly once; "
        f"regenerate it with '{REGENERATE_COMMAND}'. Problems: {problems}"
    )


def test_predicate_gaps_match_ledger(evaluation, ledger):
    """Field-predicate disagreements equal the ledger, setting by setting."""
    appeared, disappeared = _differences(
        evaluation["settings"], ledger, "predicate_gaps"
    )

    assert not appeared and not disappeared, _section_message(
        "predicate_gaps", appeared, disappeared
    )


def test_engine_recursion_guard_matches_ledger(evaluation, ledger):
    """Where the engine's whole-model guard stops a descent equals the ledger."""
    appeared, disappeared = _differences(
        evaluation["settings"], ledger, "engine_recursion_guard"
    )

    assert not appeared and not disappeared, _section_message(
        "engine_recursion_guard", appeared, disappeared
    )


def test_paths_visited_by_one_walker_match_ledger(evaluation, ledger):
    """The topmost paths only one walker asks about equal the ledger."""
    appeared, disappeared = _differences(
        evaluation["settings"], ledger, "visited_by_one_walker"
    )

    assert not appeared and not disappeared, _section_message(
        "visited_by_one_walker", appeared, disappeared
    )


def _main() -> None:
    """Print the evaluation's counts; with --write, regenerate the ledger."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--write", action="store_true", help=f"rewrite {LEDGER_PATH.name}"
    )
    args = parser.parse_args()
    evaluation = evaluate()
    document = build_ledger(evaluation)
    if args.write:
        text = json.dumps(document, indent=2, ensure_ascii=True) + "\n"
        LEDGER_PATH.write_text(text, encoding="utf-8")
    counts = evaluation["counts"]
    summary = {
        "settings_evaluated": len(evaluation["settings"]),
        "refused_values": sum(len(v) for v in evaluation["refused"].values()),
        "groups": {section: len(document[section]["groups"]) for section in SECTIONS},
        "ledger_written": args.write,
    }
    for name, per_setting in counts.items():
        summary[f"{name}_min_max"] = [
            min(per_setting.values()),
            max(per_setting.values()),
        ]
    print(json.dumps(summary, indent=2))


if __name__ == "__main__":
    _main()
