"""Frozen configuration schemas, one per release (gh#2733).

These checks read the committed artefacts under
``src/supy/data_model/configuration/artefacts/``, directly and through
``frozen_schema.schema()``. The released leaves are pinned by digest here, so
a change to any of them fails until the pin is changed with it.

The artefacts are the releases' exports alone, without the input forms
their loaders also accepted (gh#2734 adds those). Each release's own sample
uses some of those forms, so it does not fit its bare export: the places
where it does not are pinned below, checked with ``jsonschema`` directly.
"""

from __future__ import annotations

import hashlib
import json
from pathlib import Path
import shutil

from jsonschema import Draft202012Validator
import pytest
import yaml

from supy._model_registry import list_model_versions
import supy.data_model.configuration.frozen_schema as frozen_schema
from supy.data_model.configuration.version import SCHEMA_VERSIONS

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SCHEMA", "C-MIGRATE")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
ARTEFACTS = PROJECT_ROOT / "src" / "supy" / "data_model" / "configuration" / "artefacts"
RELEASE_SAMPLES = PROJECT_ROOT / "test" / "fixtures" / "release_configs"

# Release -> lineage label (the leaf key) and its CURRENT_SCHEMA_VERSION.
RELEASE_LINEAGE = {
    "2025.10.15": "2025.10",
    "2025.11.20": "2025.12",
    "2026.1.28": "2026.1",
    "2026.4.3": "2026.4",
    "2026.6.5": "2026.5",
}
CURRENT_SCHEMA_VERSIONS = {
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
        "2025.10.15": "sha256:7fd6f7d04274d0ed6461e3c9d0e6563e4b8e27a8c090482bfea8ad445ccef49f"
    },
    "2025.12": {
        "2025.11.20": "sha256:ffa1e4a1d02ead9e3a6ac1a685e5f12e32de4cd42a4f5dc19bf248525d15ddae"
    },
    "2026.1": {
        "2026.1.28": "sha256:69d75ffd463bc4ace4c4b3f49340fc8099916206443492c9dd9a54df97092bcc"
    },
    "2026.4": {
        "2026.4.3": "sha256:0c6de6e68905532b9c5e82e0addd9a85b0f7cd33492a6c783aaa0a67ddeb23cb"
    },
    "2026.5": {
        "2026.6.5": "sha256:27a1a1fbc7c158dfb96f53cdaa0f3a363c92c529170e6584a3f9d8816700fbe9"
    },
}

# Where each release's own sample does not fit its bare export, as
# (path, JSON Schema keyword, what is there): the unexpected keys for
# additionalProperties, otherwise the value in compact JSON. The sample uses
# an input form at each place.
SAMPLE_FORM_USES = {
    "2025.10.15": [
        (
            "sites.0.initial_states.hdd_id",
            "type",
            "[13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5]",
        ),
    ],
    "2025.11.20": [
        (
            "sites.0.initial_states.hdd_id",
            "type",
            "[13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5]",
        ),
    ],
    "2026.1.28": [
        (
            "sites.0.initial_states.hdd_id",
            "type",
            "[13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5]",
        ),
    ],
    "2026.4.3": [
        (
            "sites.0.initial_states.hdd_id",
            "type",
            "[13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5]",
        ),
    ],
    "2026.6.5": [
        ("model.physics", "additionalProperties", "leaf_area_index,snow"),
        (
            "model.physics.emissions",
            "anyOf",
            '{"co2":{"anthropogenic":"none","biogenic":"none"},"heat":"J11"}',
        ),
        ("model.physics.frontal_area_index", "anyOf", '"observed"'),
        ("model.physics.net_radiation", "anyOf", '{"narp":{"ldown":"air"}}'),
        ("model.physics.roughness_length_heat", "anyOf", '"K09"'),
        ("model.physics.roughness_length_momentum", "anyOf", '"fixed"'),
        ("model.physics.roughness_sublayer", "anyOf", '"variable"'),
        ("model.physics.roughness_sublayer_level", "anyOf", '"basic"'),
        ("model.physics.soil_moisture_deficit", "anyOf", '"modelled"'),
        ("model.physics.stability", "anyOf", '"CN98"'),
        ("model.physics.stebbs", "additionalProperties", "parameter_source"),
        ("model.physics.stebbs.capacitance", "anyOf", '"default"'),
        ("model.physics.stebbs.same_albedo_roof", "anyOf", '"disabled"'),
        ("model.physics.stebbs.same_albedo_wall", "anyOf", '"disabled"'),
        ("model.physics.stebbs.same_emissivity_roof", "anyOf", '"disabled"'),
        ("model.physics.stebbs.same_emissivity_wall", "anyOf", '"disabled"'),
        ("model.physics.stebbs.setpoint", "anyOf", '"constant"'),
        ("model.physics.storage_heat", "anyOf", '{"ohm":{"include_qf":false}}'),
        ("model.physics.surface_conductance", "anyOf", '"W16"'),
        ("model.physics.water_use", "anyOf", '"modelled"'),
        (
            "sites.0.initial_states.hdd_id",
            "type",
            "[13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5,13.5]",
        ),
    ],
}


def _digest(data: bytes) -> str:
    return "sha256:" + hashlib.sha256(data).hexdigest()


def _yaml(path: Path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _index() -> dict:
    return json.loads((ARTEFACTS / "index.json").read_text(encoding="utf-8"))


def test_index_matches_leaves_and_digests() -> None:
    on_disk: dict[str, dict[str, str]] = {}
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
    assert _index() == {"lineages": on_disk}


def test_release_mapping_is_pinned() -> None:
    lineages = _index()["lineages"]
    assert set(lineages) == set(RELEASE_LINEAGE.values())
    for release, lineage in RELEASE_LINEAGE.items():
        assert lineage in SCHEMA_VERSIONS
        assert list(lineages[lineage]) == [release]
        manifest = json.loads(
            (ARTEFACTS / lineage / release / "manifest.json").read_bytes()
        )
        assert manifest["current_schema_version"] == CURRENT_SCHEMA_VERSIONS[release]
        assert manifest["package"]["version"] == release
    registry = {v.tag: v.schema_version for v in list_model_versions()}
    assert {tag: registry[tag] for tag in RELEASE_LINEAGE} == RELEASE_LINEAGE


def test_released_artefacts_are_unchanged() -> None:
    assert _index()["lineages"] == RELEASED_DIGESTS


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_schema_reads_by_lineage_label_or_release(release: str) -> None:
    lineage = RELEASE_LINEAGE[release]
    expected = json.loads((ARTEFACTS / lineage / release / "schema.json").read_bytes())
    assert frozen_schema.schema(lineage) == expected
    assert frozen_schema.schema(release) == expected


def test_schema_returns_the_callers_own_copy() -> None:
    first = frozen_schema.schema("2025.12")
    first.clear()
    assert frozen_schema.schema("2025.12")["$defs"]


@pytest.mark.parametrize("label", ["0.1", "2026.6", "2025.11", "", "not-a-label"])
def test_schema_refuses_unknown_labels(label: str) -> None:
    with pytest.raises(frozen_schema.FrozenSchemaError, match="no frozen"):
        frozen_schema.schema(label)


@pytest.mark.parametrize("target", ["schema.json", "manifest.json"])
def test_schema_refuses_an_artefact_that_does_not_verify(
    target: str, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    leaf = copied / "2025.12" / "2025.11.20" / target
    leaf.write_bytes(leaf.read_bytes() + b" ")
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    with pytest.raises(frozen_schema.FrozenSchemaError, match="digest"):
        frozen_schema.schema("2025.12")


def _form_uses(document, schema) -> list[tuple[str, str, str]]:
    found = []
    for error in Draft202012Validator(schema).iter_errors(document):
        if error.validator == "additionalProperties":
            named = set(error.schema.get("properties", {}))
            detail = ",".join(sorted(k for k in error.instance if k not in named))
        else:
            detail = json.dumps(error.instance, sort_keys=True, separators=(",", ":"))
        found.append((".".join(map(str, error.absolute_path)), error.validator, detail))
    return sorted(found)


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_release_sample_fits_except_where_it_uses_a_form(release: str) -> None:
    document = _yaml(RELEASE_SAMPLES / f"{release}.yml")
    schema = frozen_schema.schema(release)
    assert _form_uses(document, schema) == sorted(map(tuple, SAMPLE_FORM_USES[release]))


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_unknown_key_is_refused_by_each_release(release: str) -> None:
    document = _yaml(RELEASE_SAMPLES / f"{release}.yml")
    document["model"]["control"]["not_a_key"] = 1
    document["not_a_section"] = {}
    uses = _form_uses(document, frozen_schema.schema(release))
    assert ("model.control", "additionalProperties", "not_a_key") in uses
    assert ("", "additionalProperties", "not_a_section") in uses
