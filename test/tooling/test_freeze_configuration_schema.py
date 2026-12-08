"""The configuration-schema freezer (gh#2733)."""

from __future__ import annotations

import importlib.util
from pathlib import Path
import sys

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-SCHEMA", "C-TOOLING")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
SCRIPT = PROJECT_ROOT / "scripts" / "data_model" / "freeze_configuration_schema.py"
RELEASE_SAMPLES = PROJECT_ROOT / "test" / "fixtures" / "release_configs"


def _load_script(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


freezer = _load_script("freeze_configuration_schema", SCRIPT)


def test_artefacts_are_consistent() -> None:
    """Index, manifests, digests, canonical bytes, release coverage, registry."""
    assert freezer.check() == []


def test_mappings_agree_with_the_tree() -> None:
    assert set(freezer.RELEASE_LINEAGE) == set(freezer.WRITTEN_LABELS)
    assert set(freezer.RELEASE_LINEAGE.values()) <= set(freezer.lineage_labels())
    for release in freezer.RELEASE_LINEAGE:
        assert (RELEASE_SAMPLES / f"{release}.yml").is_file()


def test_generated_files_are_ascii() -> None:
    for path in sorted(freezer.ARTEFACTS.rglob("*.json")):
        data = path.read_bytes()
        assert data.isascii(), path
        assert data.endswith(b"\n"), path
