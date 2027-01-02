"""Contract of the validator's single normalise stage.

``normalise_config`` folds only the current readable forms the loader also
reads (canonical profile keys, public physics aliases, readable physics
families). It renames no older spelling and moves no older form: the
converter owns those, and validate converts a file labelled with an older
schema once, at its entry (gh#2671). These tests pin that: every older
spelling of a key the sample uses is left as written, the input is never
modified, and a second pass changes nothing.
"""

from __future__ import annotations

import copy
from importlib.resources import files
import json
import re

from click.testing import CliRunner
import pytest
from quick_yaml import read_yaml
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_names import unguarded_renames
from supy.data_model.core.physics_families import (
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PUBLIC_KEY_ALIASES,
)
from supy.data_model.validation import validate_config
from supy.data_model.validation.normalise import normalise_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

# Current readable aliases the loader folds itself; normalise folds them too.
_CURRENT_ALIASES = set(PHYSICS_PUBLIC_KEY_ALIASES) | set(STEBBS_PUBLIC_KEY_ALIASES)

_SAMPLE_CACHE = read_yaml(
    (files("supy") / "sample_data" / "sample_config.yml").read_text(encoding="utf-8")
)


def _sample() -> dict:
    return copy.deepcopy(_SAMPLE_CACHE)


def _older_spellings(cfg: dict) -> list[tuple[tuple, str, str]]:
    """Return ``(parent path, current key, older key)`` for every older spelling.

    Walks the first element of each list, so each distinct position is
    visited once.
    """
    older_by_current: dict[str, list[str]] = {}
    for old, new in unguarded_renames(None).items():
        if old not in _CURRENT_ALIASES:
            older_by_current.setdefault(new, []).append(old)

    found: list[tuple[tuple, str, str]] = []

    def walk(node, path: tuple) -> None:
        if isinstance(node, dict):
            for key, value in node.items():
                for old in older_by_current.get(key, ()):
                    if old not in node:
                        found.append((path, key, old))
                walk(value, (*path, key))
        elif isinstance(node, list) and node:
            walk(node[0], (*path, 0))

    walk(cfg, ())
    return found


def _parent(cfg: dict, path: tuple):
    node = cfg
    for step in path:
        node = node[step]
    return node


def _sample_path(shown: str) -> str:
    """Turn a path in a message of the loader into that of the validator's report."""
    return re.sub(r"\.(\d+)(?=\.|$)", r"[\1]", shown.replace("[gridiv=1]", "[0]"))


def _in_rounds(spellings: list[tuple[tuple, str, str]]) -> list[dict[tuple, str]]:
    """Share the older spellings out, so that one configuration holds hundreds.

    Two older names of one key exclude each other, and an older name of a block
    hides the names inside it: these go into different rounds.
    """
    rounds: list[dict[tuple, str]] = []
    for path, current, older in sorted(spellings, key=lambda found: -len(found[0])):
        key = (*path, current)
        for older_by_key in rounds:
            if not any(other[: len(key)] == key for other in older_by_key):
                older_by_key[key] = older
                break
        else:
            rounds.append({key: older})
    return rounds


def test_every_older_spelling_is_left_as_written_and_refused() -> None:
    spellings = _older_spellings(_sample())
    assert len(spellings) > 400, "the sample should exercise most of the rename table"
    for older_by_key in _in_rounds(spellings):
        cfg, expected = _sample(), {}
        for (*path, current), older in older_by_key.items():
            parent = _parent(cfg, path)
            parent[older] = parent.pop(current)
            steps = (
                f"[{s}]" if isinstance(s, int) else f".{s}" for s in (*path, older)
            )
            expected["".join(steps)[1:]] = f"renamed to '{current}'"

        data = normalise_config(cfg, repair=True).data
        for (*path, current), older in older_by_key.items():
            assert older in _parent(data, path), (path, older)
            assert current not in _parent(data, path), (path, older)

        with pytest.raises(ValueError) as refusal:
            SUEWSConfig.from_dict(copy.deepcopy(cfg))
        named = re.findall(r"^(\S+)\n.*(renamed to '\w+')", str(refusal.value), re.M)
        assert {_sample_path(path): text for path, text in named} == expected
        report = validate_config(cfg)
        unknown = {
            i.yaml_path: i.message for i in report.errors if i.code == "field.unknown"
        }
        assert unknown.keys() == expected.keys()
        assert [path for path in expected if expected[path] not in unknown[path]] == []


def test_normalise_leaves_its_input_untouched() -> None:
    sample = _sample()
    physics = sample["model"]["physics"]
    physics["netradiationmethod"] = physics.pop("net_radiation")
    before = copy.deepcopy(sample)
    normalise_config(sample)
    normalise_config(sample, repair=True)
    assert sample == before


def test_normalise_is_idempotent() -> None:
    sample = _sample()
    physics = sample["model"]["physics"]
    physics["netradiationmethod"] = physics.pop("net_radiation")
    once = normalise_config(sample, repair=True)
    twice = normalise_config(once.data, repair=True)
    assert twice.data == once.data


@pytest.mark.parametrize("inner", [True, False])
def test_nested_option_keeps_its_reference(inner: bool) -> None:
    """The reference of a nested option moves with it, wherever the user wrote it."""

    def option(name: str, fields: dict, source: str) -> dict:
        ref = {"ref": {"ID": source}}
        return {name: {**fields, **ref}} if inner else {name: fields, **ref}

    fraction = {"value": 0.6, "ref": {"ID": "fraction"}}
    physics = {
        "storage_heat": option("ohm", {"include_qf": True}, "storage"),
        "kdown_split_method": option(
            "constant", {"sw_dn_direct_frac": fraction}, "split"
        ),
    }
    data = normalise_config({"model": {"physics": physics}}).data
    assert data["model"]["physics"] == {
        "storage_heat": {"value": 1, "ref": {"ID": "storage"}},
        "ohm_inc_qf": {"value": 1},
        "kdown_split_method": {"value": 2, "ref": {"ID": "split"}},
        "sw_dn_direct_frac": fraction,
    }


def test_non_mapping_input_passes_through() -> None:
    assert normalise_config(["not", "a", "mapping"]).data == ["not", "a", "mapping"]
    assert normalise_config(None).data is None


def _sample_with_nested_and_flat_setpoint() -> dict:
    """The sample with a flat STEBBS ``setpoint`` beside its nested block."""
    cfg = _sample()
    physics = cfg["model"]["physics"]
    assert physics["stebbs"]["setpoint"] == "constant"
    physics["setpoint"] = "variable"
    return cfg


def test_flat_switch_beside_nested_stebbs_is_left_for_the_model_check() -> None:
    """A flat STEBBS switch is an older form; normalising neither folds nor drops it."""
    cfg = _sample_with_nested_and_flat_setpoint()
    for repair in (False, True):
        physics = normalise_config(cfg, repair=repair).data["model"]["physics"]
        assert "setpoint" in physics
        assert "setpoint" in physics["stebbs"]


def test_validate_refuses_flat_switch_beside_nested_stebbs() -> None:
    report = validate_config(_sample_with_nested_and_flat_setpoint(), mode="dev")
    assert report.verdict == "cannot_run"
    assert any(
        i.rule_id == "spelling_clash"
        and "setpoint" in str(i.yaml_path)
        and "stebbs.setpoint" in i.message
        for i in report.errors
    ), report.errors


@pytest.mark.parametrize("args", [[], ["--dry-run"]])
def test_command_refuses_flat_switch_beside_nested_stebbs(
    tmp_path, args: list[str]
) -> None:
    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_sample_with_nested_and_flat_setpoint()), encoding="utf-8"
    )
    result = CliRunner().invoke(
        cli, ["validate", str(path), *args, "--mode", "dev", "--format", "json"]
    )
    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    # The full run reports a structured finding; the dry run names the key in
    # its loader message. Both point at the flat switch, not the nested leaf.
    assert "physics.setpoint" in json.dumps(envelope["errors"]), envelope["errors"]


def _sample_with_malformed_nested_stebbs() -> dict:
    """The sample with a null ``stebbs.enabled`` and a stray legacy ``value``."""
    cfg = _sample()
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["enabled"] = None
    stebbs["value"] = 0
    return cfg


def test_no_check_repairs_older_stebbs_shapes() -> None:
    """A stray older ``value`` in the nested block is left for the model check (gh#2671)."""
    cfg = _sample_with_malformed_nested_stebbs()
    for repair in (False, True):
        stebbs = normalise_config(cfg, repair=repair).data["model"]["physics"]["stebbs"]
        assert stebbs["enabled"] is None
        assert stebbs["value"] == 0


def test_model_check_after_the_scientific_check_sees_the_block_as_given() -> None:
    """Validation hands the scientific check's input to the model check unrepaired."""
    report = validate_config(
        _sample_with_malformed_nested_stebbs(),
        mode="dev",
        continue_on_error=True,
    )
    assert any(
        i.rule_id == "pydantic_model" and "Extra inputs are not permitted" in i.message
        for i in report.errors
    ), report.errors
    assert report.verdict not in {"config_runnable", "run_ready"}
