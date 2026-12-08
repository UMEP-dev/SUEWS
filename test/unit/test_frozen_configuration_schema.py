"""Frozen configuration schemas, one per release (gh#2733).

These checks read the committed artefacts under
``src/supy/data_model/configuration/artefacts/`` through the runtime module
and need no build. The released leaves are pinned by digest here, so a
change to any of them fails until the pin is changed with it; the current
label must carry a ``source`` leaf, so a schema bump that adds no artefact
fails as well.
"""

from __future__ import annotations

import copy
import hashlib
import json
from pathlib import Path

import pytest
import yaml

from supy._model_registry import list_model_versions
from supy.data_model.configuration import frozen_schema
from supy.data_model.configuration.version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SCHEMA", "C-MIGRATE")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
ARTEFACTS = PROJECT_ROOT / "src" / "supy" / "data_model" / "configuration" / "artefacts"
RELEASE_SAMPLES = PROJECT_ROOT / "test" / "fixtures" / "release_configs"
SOURCE_SAMPLE = PROJECT_ROOT / "src" / "supy" / "sample_data" / "sample_config.yml"
POLICY = PROJECT_ROOT / "scripts" / "data_model" / "configuration_freeze_policy.json"

# Release -> lineage label (the leaf key) and the label it wrote itself.
RELEASE_LINEAGE = {
    "2025.10.15": "2025.10",
    "2025.11.20": "2025.12",
    "2026.1.28": "2026.1",
    "2026.4.3": "2026.4",
    "2026.6.5": "2026.5",
}
WRITTEN_LABELS = {
    "2025.10.15": "0.1",
    "2025.11.20": "0.1",
    "2026.1.28": "2025.12",
    "2026.4.3": "2025.12",
    "2026.6.5": "2026.5",
}

# Manifest digests of the released leaves. A released artefact never
# changes: regenerate it only to fix the generator, and say so in the PR.
RELEASED_DIGESTS = {
    "2025.10": {
        "2025.10.15": "sha256:19dc6da5c8a9907bc6abc35e8d0d9831e1bf3cd01ef043a34d6d329b4adfc810"
    },
    "2025.12": {
        "2025.11.20": "sha256:5c11c0aec99825f99c748d46d27feb9a2e6415f0de4f293c7e1fee58a1a4d811"
    },
    "2026.1": {
        "2026.1.28": "sha256:2a261ff401de1cafb0a9976ccfd4094ee996080835b282b47f35d56c953237cb"
    },
    "2026.4": {
        "2026.4.3": "sha256:25b7532a48053e1ff31fd2096392e102c7ad857ed574a12a666a55e3a50cd7be"
    },
    "2026.5": {
        "2026.6.5": "sha256:1fe218b0d540d6c775828b5271c5f1488538ce28311a86de4be111a8566c4733"
    },
}


def _digest(data: bytes) -> str:
    return "sha256:" + hashlib.sha256(data).hexdigest()


def _yaml(path: Path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def test_index_matches_leaves_and_digests() -> None:
    index = frozen_schema.load_index()
    on_disk: dict[str, dict[str, str]] = {}
    written: dict[str, set[str]] = {}
    for lineage_dir in sorted(p for p in ARTEFACTS.iterdir() if p.is_dir()):
        for leaf in sorted(p for p in lineage_dir.iterdir() if p.is_dir()):
            manifest_bytes = (leaf / "manifest.json").read_bytes()
            on_disk.setdefault(lineage_dir.name, {})[leaf.name] = _digest(
                manifest_bytes
            )
            manifest = json.loads(manifest_bytes)
            assert manifest["label"] == lineage_dir.name
            assert manifest["release"] == leaf.name
            for name, expected in manifest["files"].items():
                assert _digest((leaf / name).read_bytes()) == expected, f"{leaf}/{name}"
            written.setdefault(manifest["written_label"], set()).add(lineage_dir.name)
            # load_leaf repeats the index and manifest checks in the runtime.
            frozen_schema.load_leaf(lineage_dir.name, leaf.name)
    assert index["lineages"] == on_disk
    assert {k: set(v) for k, v in index["written"].items()} == written


def test_release_mapping_is_pinned() -> None:
    lineages = frozen_schema.load_index()["lineages"]
    for release, lineage in RELEASE_LINEAGE.items():
        assert lineage in SCHEMA_VERSIONS
        assert list(lineages[lineage]) == [release]
        manifest = frozen_schema.load_leaf(lineage, release)["manifest"]
        assert manifest["written_label"] == WRITTEN_LABELS[release]
        assert manifest["package"]["version"] == release
    registry = {v.tag: v.schema_version for v in list_model_versions()}
    assert {tag: registry[tag] for tag in RELEASE_LINEAGE} == RELEASE_LINEAGE


def test_released_artefacts_are_unchanged() -> None:
    lineages = frozen_schema.load_index()["lineages"]
    released = {lineage: lineages[lineage] for lineage in RELEASED_DIGESTS}
    assert released == RELEASED_DIGESTS


def test_current_label_has_the_only_source_leaf() -> None:
    lineages = frozen_schema.load_index()["lineages"]
    assert frozen_schema.SOURCE_RELEASE in lineages.get(CURRENT_SCHEMA_VERSION, {}), (
        f"CURRENT_SCHEMA_VERSION {CURRENT_SCHEMA_VERSION} has no frozen artefact; run "
        "scripts/data_model/freeze_configuration_schema.py --source"
    )
    holders = [
        label
        for label, leaves in lineages.items()
        if frozen_schema.SOURCE_RELEASE in leaves
    ]
    assert holders == [CURRENT_SCHEMA_VERSION]
    released = set(RELEASE_LINEAGE.values())
    assert set(lineages) == released | {CURRENT_SCHEMA_VERSION}


def test_written_labels_resolve_to_candidates() -> None:
    assert frozen_schema.candidates("0.1") == [
        ("2025.10", "2025.10.15"),
        ("2025.12", "2025.11.20"),
    ]
    assert frozen_schema.candidates("2025.12") == [
        ("2025.12", "2025.11.20"),
        ("2026.1", "2026.1.28"),
        ("2026.4", "2026.4.3"),
    ]
    assert frozen_schema.candidates("2026.5") == [("2026.5", "2026.6.5")]
    with pytest.raises(frozen_schema.FrozenSchemaError):
        frozen_schema.candidates("1999.1")


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_release_sample_fits_its_artefact(release: str) -> None:
    document = _yaml(RELEASE_SAMPLES / f"{release}.yml")
    lineage = RELEASE_LINEAGE[release]
    assert frozen_schema.validate(document, lineage, release) == []
    assert (lineage, release) in frozen_schema.fits(document, WRITTEN_LABELS[release])


def test_sample_config_fits_the_source_artefact() -> None:
    document = _yaml(SOURCE_SAMPLE)
    assert (
        frozen_schema.validate(
            document, CURRENT_SCHEMA_VERSION, frozen_schema.SOURCE_RELEASE
        )
        == []
    )


def test_unknown_key_is_refused() -> None:
    document = copy.deepcopy(_yaml(SOURCE_SAMPLE))
    document["model"]["control"]["not_a_key"] = 1
    errors = frozen_schema.validate(
        document, CURRENT_SCHEMA_VERSION, frozen_schema.SOURCE_RELEASE
    )
    assert any("not_a_key" in message for message in errors)


def test_every_function_has_a_disposition() -> None:
    policy = json.loads(POLICY.read_text(encoding="utf-8"))
    kinds = set(policy["kinds"])
    mapped = {(entry["qualname"], entry["sha256"]) for entry in policy["functions"]}
    for lineage in frozen_schema.labels():
        for release in frozen_schema.releases(lineage):
            leaf = frozen_schema.load_leaf(lineage, release)
            functions = leaf["forms"]["functions"]
            assert len(functions) == leaf["manifest"]["summary"]["functions"]
            for function in functions:
                assert function["disposition"] in kinds, (
                    f"{lineage}/{release}: {function}"
                )
                assert (function["qualname"], function["sha256"]) in mapped
