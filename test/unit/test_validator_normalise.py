"""Contract of the validator's single normalise stage.

``normalise_config`` is the one place the validator folds legacy spellings
and shapes. These tests pin what it promises: every legacy spelling of a key
the sample configuration uses normalises to the same mapping as the current
spelling, the input is never modified, and a second pass changes nothing.
"""

from __future__ import annotations

import copy
from importlib.resources import files
import json

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.validation import validate_config
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.pipeline.phase_a import (
    LEGACY_SOIL_SELECTORS,
    RENAMED_PARAMS,
)

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]


def _sample() -> dict:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _legacy_sites(cfg: dict) -> list[tuple[tuple, str, str]]:
    """Return ``(parent path, current key, legacy key)`` for every legacy spelling.

    Walks the first element of each list, so each distinct position is
    visited once. Legacy observed-soil selectors are left out: the stage keeps
    them by design (see ``normalise_config``).
    """
    legacy_by_current: dict[str, list[str]] = {}
    for old, new in RENAMED_PARAMS.items():
        if old not in LEGACY_SOIL_SELECTORS:
            legacy_by_current.setdefault(new, []).append(old)

    found: list[tuple[tuple, str, str]] = []

    def walk(node, path: tuple) -> None:
        if isinstance(node, dict):
            for key, value in node.items():
                for old in legacy_by_current.get(key, ()):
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


def test_every_legacy_spelling_normalises_like_the_current_one() -> None:
    sample = _sample()
    expected = normalise_config(sample, repair=True).data
    sites = _legacy_sites(sample)
    assert len(sites) > 100, "the sample should exercise most of the alias table"

    mismatches = []
    for path, current, legacy in sites:
        cfg = copy.deepcopy(sample)
        parent = _parent(cfg, path)
        parent[legacy] = parent.pop(current)
        result = normalise_config(cfg, repair=True)
        if result.data != expected or (legacy, current) not in result.replacements:
            mismatches.append(".".join(map(str, (*path, legacy))))
    assert not mismatches, f"{len(mismatches)} legacy spellings differ: {mismatches}"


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
    assert twice.replacements == ()


def test_non_mapping_input_passes_through() -> None:
    assert normalise_config(["not", "a", "mapping"]).data == ["not", "a", "mapping"]
    assert normalise_config(None).replacements == ()


def _sample_with_nested_and_flat_setpoint() -> dict:
    """The sample with a flat STEBBS ``setpoint`` beside its nested block."""
    cfg = _sample()
    physics = cfg["model"]["physics"]
    assert physics["stebbs"]["setpoint"] == "constant"
    physics["setpoint"] = "variable"
    return cfg


_AMBIGUOUS_STEBBS = "both nested 'stebbs' and flat STEBBS physics switches"


def test_nested_stebbs_beside_a_flat_switch_is_rejected() -> None:
    cfg = _sample_with_nested_and_flat_setpoint()
    with pytest.raises(ValueError, match=_AMBIGUOUS_STEBBS):
        normalise_config(cfg)

    # The structural check repairs it: the nested value is kept and the flat
    # one dropped, as if it had never been given.
    repaired = normalise_config(cfg, repair=True).data
    assert repaired == normalise_config(_sample(), repair=True).data


@pytest.mark.parametrize("pipeline", ["B", "BC"])
def test_scientific_check_reports_ambiguous_stebbs(pipeline: str) -> None:
    report = validate_config(
        _sample_with_nested_and_flat_setpoint(), pipeline=pipeline, mode="dev"
    )
    errors = [i for i in report.issues if str(i.severity).lower().endswith("error")]
    assert report.verdict == "cannot_run"
    # With every check collected, BC also reaches the model check, which
    # rejects the same ambiguity in its own terms.
    expected = ["INITIALIZATION.MODEL_CONTROL"]
    if "C" in pipeline:
        expected.append("C.PYDANTIC.VALUE_ERROR")
    assert [i.code for i in errors] == expected
    assert _AMBIGUOUS_STEBBS in errors[0].message
    # The model check refuses it at the loader's entry, naming both spellings
    # of the one field and which is old (#2718).
    for issue in errors[1:]:
        assert issue.yaml_path == "model.physics"
        assert "'stebbs.setpoint' (newer spelling) and 'setpoint' (old spelling" in (
            issue.message
        )


@pytest.mark.parametrize("args", [["-p", "B"], ["-p", "BC"], ["--dry-run"]])
def test_command_reports_ambiguous_stebbs(tmp_path, args: list[str]) -> None:
    path = tmp_path / "config.yml"
    path.write_text(
        yaml.safe_dump(_sample_with_nested_and_flat_setpoint()), encoding="utf-8"
    )
    result = CliRunner().invoke(
        cli, ["validate", str(path), *args, "--mode", "dev", "--format", "json"]
    )
    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    assert any(_AMBIGUOUS_STEBBS in str(e.get("message")) for e in envelope["errors"])


def _sample_with_malformed_nested_stebbs() -> dict:
    """The sample with a null ``stebbs.enabled`` and a stray legacy ``value``."""
    cfg = _sample()
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["enabled"] = None
    stebbs["value"] = 0
    return cfg


def test_only_the_structural_check_repairs_legacy_shapes() -> None:
    cfg = _sample_with_malformed_nested_stebbs()

    as_given = normalise_config(cfg).data["model"]["physics"]["stebbs"]
    assert as_given["enabled"] is None
    assert as_given["value"] == 0

    repaired = normalise_config(cfg, repair=True).data["model"]["physics"]["stebbs"]
    assert "value" not in repaired


def test_model_check_after_the_scientific_check_sees_the_block_as_given() -> None:
    """BC hands the scientific check's input to the model check unrepaired."""
    report = validate_config(
        _sample_with_malformed_nested_stebbs(),
        pipeline="BC",
        mode="dev",
        continue_on_error=True,
    )
    codes = {i.code for i in report.issues if i.phase == "C"}
    assert "C.PYDANTIC.EXTRA_FORBIDDEN" in codes
    assert report.verdict not in {"config_runnable", "run_ready"}
