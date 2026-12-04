"""Contract of the validator's single normalise stage.

``normalise_config`` is the one place the validator folds legacy spellings
and shapes. These tests pin what it promises: every legacy spelling of a key
the sample configuration uses normalises to the same mapping as the current
spelling, the input is never modified, and a second pass changes nothing.
"""

from __future__ import annotations

import copy
from importlib.resources import files

import pytest
import yaml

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
    expected = normalise_config(sample).data
    sites = _legacy_sites(sample)
    assert len(sites) > 100, "the sample should exercise most of the alias table"

    mismatches = []
    for path, current, legacy in sites:
        cfg = copy.deepcopy(sample)
        parent = _parent(cfg, path)
        parent[legacy] = parent.pop(current)
        result = normalise_config(cfg)
        if result.data != expected or (legacy, current) not in result.replacements:
            mismatches.append(".".join(map(str, (*path, legacy))))
    assert not mismatches, f"{len(mismatches)} legacy spellings differ: {mismatches}"


def test_normalise_leaves_its_input_untouched() -> None:
    sample = _sample()
    physics = sample["model"]["physics"]
    physics["netradiationmethod"] = physics.pop("net_radiation")
    before = copy.deepcopy(sample)
    normalise_config(sample)
    assert sample == before


def test_normalise_is_idempotent() -> None:
    sample = _sample()
    physics = sample["model"]["physics"]
    physics["netradiationmethod"] = physics.pop("net_radiation")
    once = normalise_config(sample)
    twice = normalise_config(once.data)
    assert twice.data == once.data
    assert twice.replacements == ()


def test_non_mapping_input_passes_through() -> None:
    assert normalise_config(["not", "a", "mapping"]).data == ["not", "a", "mapping"]
    assert normalise_config(None).replacements == ()
