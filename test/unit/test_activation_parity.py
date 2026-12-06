"""Pin where the engine and the Phase A pre-check disagree on field activation.

Whether a field is read under a given set of model switches is stated twice in
the validator: by ``engine._is_live_model_field_inactive`` on the live model,
and by ``phase_a._is_phase_a_field_inactive`` on the raw document. The two were
written separately and do not agree everywhere (gh#2662). Until one statement
replaces both, this module keeps the difference from moving unnoticed.

The test walks the bundled sample once per grid point, asking both predicates
about every field in the order the production walkers do: a field either side
calls unread is not descended into, and a field the two sides disagree on is
recorded and not descended into. The grid sets each enum-valued switch of
``ModelPhysics``, and the STEBBS toggle, to each of its values in turn, with the
other switches as the sample has them. Values the model itself refuses on
assignment are left out.

The recorded set must equal ``known_activation_parity_gaps.json`` exactly:
- a disagreement the ledger does not list fails (the two statements drifted);
- a ledger entry that no longer disagrees fails (remove it; the gap closed).

The ledger records observations, not intent: an entry says the two predicates
differ there, not which of them is right.
"""

from __future__ import annotations

from copy import deepcopy
import enum
import json
from pathlib import Path
import re
import typing

from pydantic import BaseModel, ValidationError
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
ENGINE_ONLY = "engine_only_unread"
PRECHECK_ONLY = "precheck_only_unread"
_STEBBS_TOGGLE = "stebbs.enabled"
_LIST_INDEX = re.compile(r"\[\d+\]")


def _enum_of(annotation) -> type[enum.Enum] | None:
    """Return the enum class inside a switch annotation, if there is one."""
    if isinstance(annotation, type) and issubclass(annotation, enum.Enum):
        return annotation
    for arg in typing.get_args(annotation):
        found = _enum_of(arg)
        if found is not None:
            return found
    return None


def _switch_grid() -> dict[str, list[tuple[str, object, object]]]:
    """Map each switch to its (label, live value, raw value) settings."""
    grid: dict[str, list[tuple[str, object, object]]] = {}
    for name, field_info in ModelPhysics.model_fields.items():
        enum_cls = _enum_of(field_info.annotation)
        if enum_cls is not None:
            grid[name] = [
                (member.name, member, {"value": member.value}) for member in enum_cls
            ]
    grid[_STEBBS_TOGGLE] = [("True", True, True), ("False", False, False)]
    return grid


def _is_model(value) -> bool:
    return isinstance(value, BaseModel) and not isinstance(value, RefValue)


def _disagreements(config: SUEWSConfig, raw: dict) -> dict[str, str]:
    """Return {field path: which side alone calls it unread} for one setting."""
    context = phase_a._resolve_phase_a_physics_context(raw)
    found: dict[str, str] = {}

    def visit(parent: BaseModel, name: str, path: str) -> None:
        if phase_a._is_default_backed_control_path(path):
            return
        value = getattr(parent, name, None)
        engine_unread = engine._is_live_model_field_inactive(parent, name) or (
            _is_model(value) and engine._is_live_model_entirely_inactive(value)
        )
        precheck_unread = phase_a._is_phase_a_field_inactive(path, name, context)
        if engine_unread != precheck_unread:
            found[_LIST_INDEX.sub("[*]", path)] = (
                ENGINE_ONLY if engine_unread else PRECHECK_ONLY
            )
            return
        if engine_unread:
            return
        if _is_model(value):
            descend(value, path)
        elif isinstance(value, (list, tuple)):
            for index, item in enumerate(value):
                if _is_model(item) and not engine._is_live_model_entirely_inactive(
                    item
                ):
                    descend(item, f"{path}[{index}]")

    def descend(model: BaseModel, path: str) -> None:
        for name in type(model).model_fields:
            if name == "ref" or name.startswith("_"):
                continue
            visit(model, name, f"{path}.{name}" if path else name)

    descend(config, "")
    return found


def _set_switch(config: SUEWSConfig, raw: dict, switch: str, live, plain) -> None:
    """Set one switch on the live model and on the flattened raw document."""
    physics = config.model.physics
    raw_physics = raw["model"]["physics"]
    if switch == _STEBBS_TOGGLE:
        physics.stebbs.enabled = live
        raw_physics["stebbs"]["enabled"] = plain
    else:
        setattr(physics, switch, live)
        raw_physics[switch] = plain


def _evaluate_grid() -> tuple[dict[str, set[str]], dict[str, list[str]]]:
    """Walk every grid point: ({path: directions seen}, {switch: values used})."""
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    sample_dict = safe_load_yaml(sample.read_text(encoding="utf-8"))
    baseline_raw = deepcopy(sample_dict)
    flatten_physics_in_config(baseline_raw)

    seen: dict[str, set[str]] = {}
    used: dict[str, list[str]] = {}

    def record(config: SUEWSConfig, raw: dict) -> None:
        for path, direction in _disagreements(config, raw).items():
            seen.setdefault(path, set()).add(direction)

    record(SUEWSConfig(**deepcopy(sample_dict)), baseline_raw)
    for switch, settings in _switch_grid().items():
        used[switch] = []
        for label, live, plain in settings:
            # A fresh model per setting: nothing carries over between points.
            config = SUEWSConfig(**deepcopy(sample_dict))
            raw = deepcopy(baseline_raw)
            try:
                _set_switch(config, raw, switch, live, plain)
            except ValidationError:
                continue  # the model does not offer this value
            record(config, raw)
            used[switch].append(label)
    return seen, used


@pytest.fixture(scope="module")
def observed() -> tuple[dict[str, set[str]], dict[str, list[str]]]:
    """Evaluate the grid once for the module."""
    return _evaluate_grid()


@pytest.fixture(scope="module")
def ledger() -> dict[str, set[str]]:
    """Read the committed ledger as {path: directions listed}."""
    payload = json.loads(LEDGER_PATH.read_text(encoding="utf-8"))
    listed: dict[str, set[str]] = {}
    for direction in (ENGINE_ONLY, PRECHECK_ONLY):
        for path in payload[direction]:
            listed.setdefault(path, set()).add(direction)
    return listed


def _pairs(mapping: dict[str, set[str]]) -> set[tuple[str, str]]:
    return {(path, direction) for path, dirs in mapping.items() for direction in dirs}


def test_grid_moves_every_switch(observed):
    """Each switch contributes at least two values, so none drops out silently."""
    _, used = observed

    thin = {switch: labels for switch, labels in used.items() if len(labels) < 2}

    assert not thin, f"switches evaluated at fewer than two values: {thin}"


def test_no_disagreement_outside_the_ledger(observed, ledger):
    """A field the two predicates newly disagree on must be looked at."""
    seen, _ = observed

    unlisted = sorted(_pairs(seen) - _pairs(ledger))

    assert not unlisted, (
        "the engine and the Phase A pre-check now disagree on fields the ledger "
        f"does not list; align the predicates or add them to {LEDGER_PATH.name}: "
        f"{unlisted}"
    )


def test_no_stale_ledger_entry(observed, ledger):
    """A closed gap leaves the ledger, so the ledger only ever shrinks by fixes."""
    seen, _ = observed

    stale = sorted(_pairs(ledger) - _pairs(seen))

    assert not stale, (
        f"{LEDGER_PATH.name} lists fields the two predicates no longer disagree "
        f"on; remove them: {stale}"
    )
