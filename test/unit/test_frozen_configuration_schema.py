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
        "2025.10.15": "sha256:a505447d9d4e766b511dd0154508045c8523560f6c91d7be9665aaf187846683"
    },
    "2025.12": {
        "2025.11.20": "sha256:9c165acb06e6df2ed6557b8e35227c114679a89e8845639f8d069cbe77a1c76b"
    },
    "2026.1": {
        "2026.1.28": "sha256:a34a78fc734c50844f5b46c10232c3c19695ed9350bdd536f2d505947e6f9a67"
    },
    "2026.4": {
        "2026.4.3": "sha256:78cd834b90b7bf65e68f6100fc181dd0ffa34ad5fba2836df92986160e8551d3"
    },
    "2026.5": {
        "2026.6.5": "sha256:5ea77078962732874a3eca153729cd1b549a7fbf229a285bd47d965757f404c9"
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


def _valid_base() -> dict:
    """The 2025.10.15 sample without its one form use (hdd_id as a list)."""
    document = _yaml(RELEASE_SAMPLES / "2025.10.15.yml")
    del document["sites"][0]["initial_states"]["hdd_id"]
    return document


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_release_sample_fits_except_where_it_uses_a_form(release: str) -> None:
    document = frozen_schema.as_json_document(_yaml(RELEASE_SAMPLES / f"{release}.yml"))
    schema = frozen_schema.schema(RELEASE_LINEAGE[release], release)
    assert _form_uses(document, schema) == sorted(map(tuple, SAMPLE_FORM_USES[release]))


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_unknown_key_is_refused_by_each_release(release: str) -> None:
    document = _yaml(RELEASE_SAMPLES / f"{release}.yml")
    document["model"]["control"]["not_a_key"] = 1
    document["not_a_section"] = {}
    errors = frozen_schema.validate(document, RELEASE_LINEAGE[release], release)
    assert any("not_a_key" in message for message in errors)
    assert any("not_a_section" in message for message in errors)


def test_fits_and_validate_find_the_release_of_a_valid_file() -> None:
    document = _valid_base()
    assert frozen_schema.validate(document, "2025.10", "2025.10.15") == []
    assert frozen_schema.validate(document, "0.1") == []
    assert ("2025.10", "2025.10.15") in frozen_schema.fits(document, "0.1")


def test_ambiguous_label_reports_the_closest_candidate() -> None:
    document = _valid_base()
    document["model"]["control"]["not_a_key"] = 1
    assert frozen_schema.fits(document, "0.1") == []
    errors = frozen_schema.validate(document, "0.1")
    assert errors
    prefixes = {
        f"[{lineage}/{release}]" for lineage, release in frozen_schema.candidates("0.1")
    }
    assert all(message.split(" ", 1)[0] in prefixes for message in errors)
    assert any("not_a_key" in message for message in errors)


@pytest.mark.parametrize("release", [None, "2025.10.15"])
@pytest.mark.parametrize("limit", [0, -1])
def test_validate_refuses_a_limit_below_one(release, limit) -> None:
    document = {"bogus": 1}
    label = "0.1" if release is None else "2025.10"
    with pytest.raises(ValueError, match="limit"):
        frozen_schema.validate(document, label, release, limit=limit)


def test_returned_schemas_are_copies() -> None:
    frozen_schema.live_schema().clear()
    frozen_schema.schema("2025.10", "2025.10.15").clear()
    document = _valid_base()
    document["model"]["control"]["not_a_key"] = 1
    assert frozen_schema.validate(document, "2025.10", "2025.10.15")
    live = copy.deepcopy(_yaml(SOURCE_SAMPLE))
    live["model"]["control"]["not_a_key"] = 1
    errors = frozen_schema.validate(live, CURRENT_SCHEMA_VERSION, frozen_schema.LIVE)
    assert any("not_a_key" in message for message in errors)


def test_unknown_key_is_refused_by_the_live_schema() -> None:
    document = copy.deepcopy(_yaml(SOURCE_SAMPLE))
    document["model"]["control"]["not_a_key"] = 1
    errors = frozen_schema.validate(
        document, CURRENT_SCHEMA_VERSION, frozen_schema.LIVE
    )
    assert any("not_a_key" in message for message in errors)


def test_non_string_keys_are_read_as_json_strings() -> None:
    document = _valid_base()
    document[1] = "x"
    errors = frozen_schema.validate(document, "2025.10", "2025.10.15")
    assert any(m.startswith("<root>:") and "'1'" in m for m in errors), errors


def test_keys_that_collide_as_strings_are_reported() -> None:
    document = _valid_base()
    document["model"]["control"][1] = "x"
    document["model"]["control"]["1"] = "y"
    errors = frozen_schema.validate(document, "2025.10", "2025.10.15")
    assert len(errors) == 1
    assert errors[0].startswith("model.control:") and "'1'" in errors[0]
    with pytest.raises(frozen_schema.FrozenSchemaError, match="model.control"):
        frozen_schema.fits(document, "0.1")


@pytest.mark.parametrize(
    "args",
    [
        ["schema", "--version", "2025.10", "--format", "json"],
        ["schema", "export", "--version", "2025.10"],
    ],
)
def test_schema_cli_refuses_a_released_label(args) -> None:
    from click.testing import CliRunner

    from supy.cmd.suews_cli import cli

    result = CliRunner().invoke(cli, args)
    assert result.exit_code != 0
    text = " ".join(result.output.split())
    assert "frozen_schema.schema('2025.10')" in text


def test_underscore_keys_written_are_recorded_and_refused() -> None:
    """Releases up to 2026.4.3 write two bookkeeping keys on save.

    The root stays closed to them (gh#2734 adds them as input forms), so a
    file such a release saved does not fit its frozen schema yet.
    """
    for release, lineage in RELEASE_LINEAGE.items():
        written = frozen_schema.load_leaf(lineage, release)["manifest"][
            "underscore_keys_written"
        ]
        expected = (
            [] if release == "2026.6.5" else ["_auto_generate_annotated", "_yaml_path"]
        )
        assert written["from_yaml then to_yaml"] == expected
        assert written["from_df_state then to_yaml"] == []
    document = _valid_base()
    document["_yaml_path"] = "config.yml"
    errors = frozen_schema.validate(document, "2025.10", "2025.10.15")
    assert any(m.startswith("<root>:") and "_yaml_path" in m for m in errors)
