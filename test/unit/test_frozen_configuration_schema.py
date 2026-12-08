"""Frozen configuration schemas, one per release (gh#2733).

These checks read the committed artefacts under
``src/supy/data_model/configuration/artefacts/`` through the runtime module.
The released leaves are pinned by digest here, so a change to any of them
fails until the pin is changed with it.

The artefacts are the releases' exports alone, without the input forms
their loaders also accepted (gh#2734 adds those). Each release's own sample
uses some of those forms, so it does not fit its bare export: the places
where it does not are pinned below, and must shrink to nothing once the
forms are added.
"""

from __future__ import annotations

import copy
import hashlib
import json
from pathlib import Path

import pytest
from jsonschema import Draft202012Validator
import yaml

from supy._model_registry import list_model_versions
import supy.data_model.configuration.frozen_schema as frozen_schema
from supy.data_model.configuration.version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SCHEMA", "C-MIGRATE")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
ARTEFACTS = PROJECT_ROOT / "src" / "supy" / "data_model" / "configuration" / "artefacts"
RELEASE_SAMPLES = PROJECT_ROOT / "test" / "fixtures" / "release_configs"
SOURCE_SAMPLE = PROJECT_ROOT / "src" / "supy" / "sample_data" / "sample_config.yml"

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
        "2025.10.15": "sha256:5d83af8a4f24ab58c86a4455a29e0da49590e81846fffe93fe61de28d25d9ad4"
    },
    "2025.12": {
        "2025.11.20": "sha256:57ccf803c8dd88ae2ccb4224d266dda1b6edd31ef109b437de1b91223215963c"
    },
    "2026.1": {
        "2026.1.28": "sha256:f2ab50fbda20ad6dd8a7aa34327aa168b9c9fa2391c3fea60ce168cdca591ecb"
    },
    "2026.4": {
        "2026.4.3": "sha256:e85b0910ee23255c00132a4a86849c27d5f914d052b7536b0c94e845214c6e71"
    },
    "2026.5": {
        "2026.6.5": "sha256:cb823143a50747c15f2b61c81583e3d5601cbe9e3254f7582de1ec4feb7de46f"
    },
}

# Where each release's own sample does not fit its bare export, as
# (path, JSON Schema keyword): the sample uses an input form there.
SAMPLE_FORM_USES = {
    "2025.10.15": [
        ("sites.0.initial_states.hdd_id", "type"),
    ],
    "2025.11.20": [
        ("sites.0.initial_states.hdd_id", "type"),
    ],
    "2026.1.28": [
        ("sites.0.initial_states.hdd_id", "type"),
    ],
    "2026.4.3": [
        ("sites.0.initial_states.hdd_id", "type"),
    ],
    "2026.6.5": [
        ("model.physics", "additionalProperties"),
        ("model.physics.emissions", "anyOf"),
        ("model.physics.frontal_area_index", "anyOf"),
        ("model.physics.net_radiation", "anyOf"),
        ("model.physics.roughness_length_heat", "anyOf"),
        ("model.physics.roughness_length_momentum", "anyOf"),
        ("model.physics.roughness_sublayer", "anyOf"),
        ("model.physics.roughness_sublayer_level", "anyOf"),
        ("model.physics.soil_moisture_deficit", "anyOf"),
        ("model.physics.stability", "anyOf"),
        ("model.physics.stebbs", "additionalProperties"),
        ("model.physics.stebbs.capacitance", "anyOf"),
        ("model.physics.stebbs.same_albedo_roof", "anyOf"),
        ("model.physics.stebbs.same_albedo_wall", "anyOf"),
        ("model.physics.stebbs.same_emissivity_roof", "anyOf"),
        ("model.physics.stebbs.same_emissivity_wall", "anyOf"),
        ("model.physics.stebbs.setpoint", "anyOf"),
        ("model.physics.storage_heat", "anyOf"),
        ("model.physics.surface_conductance", "anyOf"),
        ("model.physics.water_use", "anyOf"),
        ("sites.0.initial_states.hdd_id", "type"),
    ],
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
            schema_bytes = (leaf / "schema.json").read_bytes()
            assert _digest(schema_bytes) == manifest["files"]["schema.json"]
            assert schema_bytes == frozen_schema.canonical_bytes(
                json.loads(schema_bytes)
            )
            for label in manifest["written_labels"]:
                written.setdefault(label, set()).add(lineage_dir.name)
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
    assert frozen_schema.load_index()["lineages"] == RELEASED_DIGESTS


def test_only_releases_are_frozen() -> None:
    lineages = frozen_schema.load_index()["lineages"]
    assert set(lineages) == set(RELEASE_LINEAGE.values())
    if CURRENT_SCHEMA_VERSION not in lineages:
        assert frozen_schema.candidates(CURRENT_SCHEMA_VERSION)[-1] == (
            CURRENT_SCHEMA_VERSION,
            frozen_schema.LIVE,
        )


def test_written_labels_resolve_to_candidates() -> None:
    # Every release up to 2026.4.3 writes "0.1" on some save path (the
    # schema_version field default), so a "0.1" file may come from any of them.
    assert frozen_schema.candidates("0.1") == [
        ("2025.10", "2025.10.15"),
        ("2025.12", "2025.11.20"),
        ("2026.1", "2026.1.28"),
        ("2026.4", "2026.4.3"),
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
def test_release_sample_fits_except_where_it_uses_a_form(release: str) -> None:
    document = frozen_schema.as_json_document(_yaml(RELEASE_SAMPLES / f"{release}.yml"))
    schema = frozen_schema.schema(RELEASE_LINEAGE[release], release)
    found = sorted({
        (".".join(map(str, error.absolute_path)), error.validator)
        for error in Draft202012Validator(schema).iter_errors(document)
    })
    assert found == sorted(map(tuple, SAMPLE_FORM_USES[release]))


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_unknown_key_is_refused_by_each_release(release: str) -> None:
    document = _yaml(RELEASE_SAMPLES / f"{release}.yml")
    document["model"]["control"]["not_a_key"] = 1
    document["not_a_section"] = {}
    errors = frozen_schema.validate(document, RELEASE_LINEAGE[release], release)
    assert any("not_a_key" in message for message in errors)
    assert any("not_a_section" in message for message in errors)


def test_unknown_key_is_refused_by_the_live_schema() -> None:
    document = copy.deepcopy(_yaml(SOURCE_SAMPLE))
    document["model"]["control"]["not_a_key"] = 1
    errors = frozen_schema.validate(
        document, CURRENT_SCHEMA_VERSION, frozen_schema.LIVE
    )
    assert any("not_a_key" in message for message in errors)


def test_non_string_keys_are_reported_not_raised() -> None:
    document = _yaml(RELEASE_SAMPLES / "2026.6.5.yml")
    document[1] = "x"
    assert frozen_schema.validate(document, "2026.5", "2026.6.5")
