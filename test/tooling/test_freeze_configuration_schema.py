"""The configuration-schema freezer and its policy (gh#2733)."""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import re
import sys

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-SCHEMA", "C-TOOLING")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
SCRIPT = PROJECT_ROOT / "scripts" / "data_model" / "freeze_configuration_schema.py"
ARTEFACTS = PROJECT_ROOT / "src" / "supy" / "data_model" / "configuration" / "artefacts"
SHA256 = re.compile(r"[0-9a-f]{64}\Z")


def _load_script(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


freezer = _load_script("freeze_configuration_schema", SCRIPT)


def test_artefacts_are_consistent_and_the_source_leaf_is_current() -> None:
    """Index, manifests, release coverage, and a fresh export of the tree.

    The fresh export runs the freezer's inner script in-process (without
    the exercise step) and fails on any function the policy does not map.
    """
    assert freezer.check(fresh_source=True) == []


def test_policy_entries_are_complete() -> None:
    policy = json.loads(freezer.POLICY.read_text(encoding="utf-8"))
    kinds = set(policy["kinds"])
    assert kinds == {"key-aliases", "physics-tokens", "declared", "no-input-form"}
    seen = set()
    for entry in policy["functions"]:
        assert entry["kind"] in kinds, entry
        assert entry["reason"].strip(), entry
        assert SHA256.match(entry["sha256"]), entry
        key = (entry["qualname"], entry["sha256"])
        assert key not in seen, key
        seen.add(key)


def test_mappings_agree_with_the_tree() -> None:
    assert set(freezer.RELEASE_LINEAGE) == set(freezer.WRITTEN_LABELS)
    assert set(freezer.RELEASE_LINEAGE.values()) <= set(freezer.lineage_labels())
    for release in freezer.RELEASE_LINEAGE:
        assert (freezer.RELEASE_SAMPLES / f"{release}.yml").is_file()


def test_generated_files_are_ascii() -> None:
    for path in sorted(ARTEFACTS.rglob("*.json")):
        data = path.read_bytes()
        assert data.isascii(), path
        assert data.endswith(b"\n"), path
    assert freezer.POLICY.read_bytes().isascii()
