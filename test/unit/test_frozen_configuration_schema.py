"""Frozen configuration schemas, one per release (gh#2733).

These checks read the committed artefacts under
``src/supy/data_model/configuration/artefacts/``, directly and through
``frozen_schema.schema()``. The released leaves are pinned by digest here, so
a change to any of them fails until the pin is changed with it.

The artefacts are the releases' exports alone, without the input forms
their loaders also accepted (gh#2734 adds those). The errors that
``jsonschema`` reports when each release's own sample is checked against its
bare export are pinned below as a snapshot, which detects changes to those
recorded validation errors (a change to a sample that leaves its errors
unchanged does not show). The snapshot says nothing about whether a
release's loader accepted its sample; gh#2734 checks the samples against the
accepted forms.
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


def _frozen_release_lineages() -> dict[str, str]:
    """Release -> lineage label (the leaf key) of every frozen formal release.

    The label is the release's ``schema_version`` in the model-version
    registry, the one place that records it. A release PR adds the newest
    release to the registry and to the index's ``pending`` list before its
    wheel exists, so pending releases are left out here.
    """
    index = json.loads((ARTEFACTS / "index.json").read_text(encoding="utf-8"))
    return {
        v.tag: v.schema_version
        for v in list_model_versions()
        if v.schema_version is not None and v.tag not in index["pending"]
    }


RELEASE_LINEAGE = _frozen_release_lineages()
# Each frozen release's own CURRENT_SCHEMA_VERSION constant, which the
# registry does not record.
CURRENT_SCHEMA_VERSIONS = {
    "2025.10.15": "0.1",
    "2025.11.20": "0.1",
    "2026.1.28": "2025.12",
    "2026.4.3": "2025.12",
    "2026.6.5": "2026.5",
}

# Manifest digests of the released leaves. A released artefact never
# changes: regenerate it only to fix the generator, and say so in the PR.
# Moved by gh#2738, with no schema.json byte changed: once when
# opened_before_closing began to count objects with no additionalProperties
# as open, and again when the manifests gained the bases map; moved once
# more by gh#2733, with no schema.json byte changed, when the manifests
# gained the source record (the commit each release was built from), and
# for 2025.10.15, 2025.11.20 and 2026.1.28 again in the same change, when
# the software maintainer decided (9 Dec 2026) to record their build commit
# as inferred from the wheel's build time (evidence wheel-build-time); for
# 2025.10.15 that also replaced a commit made after the wheel was built.
# Moved for 2025.11.20 by gh#2825, with no schema.json byte changed, when its
# lineage label was renamed from "2025.12" to "2025.11".
RELEASED_DIGESTS = {
    "2025.10": {
        "2025.10.15": "sha256:690a8dfe8933eb43378404cbefd928e692e8cb53e19cdffed76d433799b2f132"
    },
    "2025.11": {
        "2025.11.20": "sha256:4677e5b70e75b006a97cf08ce0138e41c94692960d1f985bced01e8d274810a4"
    },
    "2026.1": {
        "2026.1.28": "sha256:b2ce76713f8f39400368db28a1b42dcc43be6af082794f269a298c6c66e1d72d"
    },
    "2026.4": {
        "2026.4.3": "sha256:dbe8f61d4dfbe6625c73483b9fd907c4c2792ef71d37577d2a8120b545b92cef"
    },
    "2026.5": {
        "2026.6.5": "sha256:1a49a13388aa60034077e7aa51c2ed72ee08700733aa843e31f30e501952b8b8"
    },
}

# Snapshot of the errors jsonschema reports for each release's own sample
# against its bare export, as (path, JSON Schema keyword, what is there):
# the unexpected keys for additionalProperties, otherwise the value in
# compact JSON. A snapshot only: it makes no claim about loader acceptance.
SAMPLE_BARE_SCHEMA_ERRORS = {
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
    index = _index()
    assert set(index) == {"lineages", "pending"}
    assert index["lineages"] == on_disk
    # A release PR adds its tag here before the wheel exists (the freezer's
    # --check holds the pending rule), so only the type is pinned.
    assert isinstance(index["pending"], list)


def test_release_mapping_is_pinned() -> None:
    lineages = _index()["lineages"]
    assert RELEASE_LINEAGE
    assert set(lineages) == set(RELEASE_LINEAGE.values())
    frozen = {release for releases in lineages.values() for release in releases}
    assert frozen == set(RELEASE_LINEAGE)
    assert set(CURRENT_SCHEMA_VERSIONS) == set(RELEASE_LINEAGE)
    for release, lineage in RELEASE_LINEAGE.items():
        assert lineage in SCHEMA_VERSIONS
        assert release in lineages[lineage]
        manifest = json.loads(
            (ARTEFACTS / lineage / release / "manifest.json").read_bytes()
        )
        assert manifest["current_schema_version"] == CURRENT_SCHEMA_VERSIONS[release]
        assert manifest["package"]["version"] == release


def test_released_artefacts_are_unchanged() -> None:
    assert _index()["lineages"] == RELEASED_DIGESTS


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_schema_reads_by_release_tag(release: str) -> None:
    lineage = RELEASE_LINEAGE[release]
    expected = json.loads((ARTEFACTS / lineage / release / "schema.json").read_bytes())
    assert frozen_schema.schema(release) == expected


@pytest.mark.parametrize("lineage", sorted(set(RELEASE_LINEAGE.values())))
def test_schema_reads_by_lineage_label(lineage: str) -> None:
    # The expectation follows the leaves: one shared schema digest reads by
    # lineage, several (a hotfix that changed the shape) must be refused.
    releases = sorted(_index()["lineages"][lineage])
    schemas = {
        release: (ARTEFACTS / lineage / release / "schema.json").read_bytes()
        for release in releases
    }
    if len({_digest(data) for data in schemas.values()}) == 1:
        expected = json.loads(schemas[releases[0]])
        assert frozen_schema.schema(lineage) == expected
    else:
        with pytest.raises(frozen_schema.FrozenSchemaError) as caught:
            frozen_schema.schema(lineage)
        for release in releases:
            assert release in str(caught.value)


def test_schema_returns_the_callers_own_copy() -> None:
    first = frozen_schema.schema("2025.11")
    first.clear()
    assert frozen_schema.schema("2025.11")["$defs"]


# 1999.1 is a synthetic label that no release will ever carry, so the test
# holds whatever the release calendar brings. "0.1" and "2025.12" are
# historical ambiguous file labels, not lineage labels.
@pytest.mark.parametrize("label", ["0.1", "1999.1", "2025.12", "", "not-a-label"])
def test_schema_refuses_unknown_labels(label: str) -> None:
    with pytest.raises(frozen_schema.FrozenSchemaError, match="no frozen"):
        frozen_schema.schema(label)


def test_schema_refuses_a_pending_release(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    index = json.loads((copied / "index.json").read_text(encoding="utf-8"))
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    # Unknown, then pending: the answer changes only because of the index.
    with pytest.raises(frozen_schema.FrozenSchemaError, match="no frozen"):
        frozen_schema.schema("9999.1.1")
    index["pending"] = ["9999.1.1"]
    (copied / "index.json").write_text(json.dumps(index), encoding="utf-8")
    with pytest.raises(
        frozen_schema.FrozenSchemaError,
        match=r"'9999\.1\.1' is tagged but its configuration schema is not frozen",
    ):
        frozen_schema.schema("9999.1.1")


@pytest.mark.parametrize(
    "index_bytes",
    [
        b"{}",
        b'{"lineages": [',
        b"[]",
        b'{"lineages": {"2025.10": 1}}',
        b'{"lineages": {}, "pending": "2026.12.1"}',
    ],
)
def test_schema_reports_a_damaged_index_as_its_own_error(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, index_bytes: bytes
) -> None:
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    (copied / "index.json").write_bytes(index_bytes)
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    with pytest.raises(frozen_schema.FrozenSchemaError, match="index.json"):
        frozen_schema.schema("2025.10")


@pytest.mark.parametrize(
    "manifest_bytes",
    [b'{"files": ', b"[]", b'{"label": "2025.10"}', b'{"files": {"x": 1}}'],
    ids=["not JSON", "not an object", "no files", "no schema digest"],
)
@pytest.mark.parametrize("label", ["2025.10", "2025.10.15"])
def test_schema_reports_a_damaged_manifest_as_its_own_error(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, manifest_bytes: bytes, label: str
) -> None:
    # The index carries the damaged manifest's own digest, so only the
    # manifest's content is wrong; by lineage label and by release tag.
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    (copied / "2025.10" / "2025.10.15" / "manifest.json").write_bytes(manifest_bytes)
    index = json.loads((copied / "index.json").read_bytes())
    index["lineages"]["2025.10"]["2025.10.15"] = _digest(manifest_bytes)
    (copied / "index.json").write_text(json.dumps(index), encoding="utf-8")
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    with pytest.raises(frozen_schema.FrozenSchemaError, match="manifest.json"):
        frozen_schema.schema(label)


HOTFIX = "2026.6.5.1"


@pytest.mark.parametrize("label", [2026.10, 2025.12, 2026, None, True, [], {}])
def test_schema_refuses_non_string_labels_before_resolution(label, monkeypatch) -> None:
    def unexpected(*args):
        pytest.fail("non-string labels must fail before reading or resolving")

    monkeypatch.setattr(frozen_schema, "_read_index", unexpected)
    monkeypatch.setattr(frozen_schema, "_resolve", unexpected)
    with pytest.raises(frozen_schema.FrozenSchemaError, match="label must be a string"):
        frozen_schema.schema(label)


@pytest.mark.parametrize("data", [b"\xff", b"{", b"[]", b"null"])
@pytest.mark.parametrize("label", ["2025.10", "2025.10.15"])
def test_schema_refuses_invalid_json_with_valid_digests(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, data: bytes, label: str
) -> None:
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    leaf = copied / "2025.10" / "2025.10.15"
    (leaf / "schema.json").write_bytes(data)
    manifest = json.loads((leaf / "manifest.json").read_bytes())
    manifest["files"]["schema.json"] = _digest(data)
    manifest_bytes = json.dumps(manifest).encode("utf-8")
    (leaf / "manifest.json").write_bytes(manifest_bytes)
    index = json.loads((copied / "index.json").read_bytes())
    index["lineages"]["2025.10"]["2025.10.15"] = _digest(manifest_bytes)
    (copied / "index.json").write_text(json.dumps(index), encoding="utf-8")
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    with pytest.raises(frozen_schema.FrozenSchemaError, match=r"schema.json is not"):
        frozen_schema.schema(label)


def _add_hotfix(copied: Path, schema_bytes: bytes, tag: str = HOTFIX) -> None:
    """Add ``tag`` to lineage 2026.5 with a full, valid digest chain."""
    base = json.loads((copied / "2026.5" / "2026.6.5" / "manifest.json").read_bytes())
    leaf = copied / "2026.5" / tag
    leaf.mkdir()
    (leaf / "schema.json").write_bytes(schema_bytes)
    manifest = {
        **base,
        "release": tag,
        "files": {"schema.json": _digest(schema_bytes)},
        "package": {**base["package"], "version": tag},
    }
    manifest_bytes = json.dumps(manifest, sort_keys=True).encode("ascii")
    (leaf / "manifest.json").write_bytes(manifest_bytes)
    index = json.loads((copied / "index.json").read_bytes())
    index["lineages"]["2026.5"][tag] = _digest(manifest_bytes)
    (copied / "index.json").write_text(json.dumps(index), encoding="utf-8")


def test_schema_reads_a_lineage_whose_releases_share_one_schema(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    base_bytes = (copied / "2026.5" / "2026.6.5" / "schema.json").read_bytes()
    _add_hotfix(copied, base_bytes)
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    expected = json.loads(base_bytes)
    assert frozen_schema.schema("2026.6.5") == expected
    assert frozen_schema.schema(HOTFIX) == expected
    assert frozen_schema.schema("2026.5") == expected


def test_schema_refuses_a_lineage_whose_releases_differ(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    base_bytes = (copied / "2026.5" / "2026.6.5" / "schema.json").read_bytes()
    changed = json.loads(base_bytes)
    changed["title"] = "a different shape"
    changed_bytes = (
        json.dumps(changed, sort_keys=True, separators=(",", ":")) + "\n"
    ).encode("ascii")
    _add_hotfix(copied, changed_bytes)
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    # Each release still reads by its own tag; the chain verifies.
    assert frozen_schema.schema("2026.6.5") == json.loads(base_bytes)
    assert frozen_schema.schema(HOTFIX) == changed
    with pytest.raises(
        frozen_schema.FrozenSchemaError,
        match=r"different schemas \(2026\.6\.5, 2026\.6\.5\.1\)",
    ):
        frozen_schema.schema("2026.5")


def test_schema_orders_the_releases_of_a_lineage_by_number(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    # 2026.10.1 sorts before 2026.6.5 as text but after it as a release.
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    base_bytes = (copied / "2026.5" / "2026.6.5" / "schema.json").read_bytes()
    _add_hotfix(copied, base_bytes, tag="2026.10.1")
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    real_read = frozen_schema._read
    read = []

    def spy(*parts: str) -> bytes:
        read.append("/".join(parts))
        return real_read(*parts)

    monkeypatch.setattr(frozen_schema, "_read", spy)
    # Shared schema: the lineage label reads the first release's schema.json.
    assert frozen_schema.schema("2026.5") == json.loads(base_bytes)
    assert read[-1] == "2026.5/2026.6.5/schema.json"
    # Different schemas: the refusal lists the releases in release order.
    changed = json.loads(base_bytes)
    changed["title"] = "a different shape"
    changed_bytes = (
        json.dumps(changed, sort_keys=True, separators=(",", ":")) + "\n"
    ).encode("ascii")
    _add_hotfix(copied, changed_bytes, tag="2026.10.2")
    with pytest.raises(
        frozen_schema.FrozenSchemaError,
        match=r"different schemas \(2026\.6\.5, 2026\.10\.1, 2026\.10\.2\)",
    ):
        frozen_schema.schema("2026.5")


@pytest.mark.parametrize("target", ["schema.json", "manifest.json"])
def test_schema_refuses_an_artefact_that_does_not_verify(
    target: str, tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    copied = tmp_path / "artefacts"
    shutil.copytree(ARTEFACTS, copied)
    leaf = copied / "2025.11" / "2025.11.20" / target
    leaf.write_bytes(leaf.read_bytes() + b" ")
    monkeypatch.setattr(frozen_schema, "_artefacts_root", lambda: copied)
    with pytest.raises(frozen_schema.FrozenSchemaError, match="digest"):
        frozen_schema.schema("2025.11")


def _bare_schema_errors(document, schema) -> list[tuple[str, str, str]]:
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
def test_release_sample_bare_schema_errors_snapshot(release: str) -> None:
    document = _yaml(RELEASE_SAMPLES / f"{release}.yml")
    schema = frozen_schema.schema(release)
    found = _bare_schema_errors(document, schema)
    if release not in SAMPLE_BARE_SCHEMA_ERRORS:
        # A newly frozen release: the failure prints the entry to review and
        # add (the release manual's step 8 says so).
        pytest.fail(
            f"no snapshot for {release}; add to SAMPLE_BARE_SCHEMA_ERRORS:\n"
            f"    {release!r}: {found!r},"
        )
    assert found == sorted(map(tuple, SAMPLE_BARE_SCHEMA_ERRORS[release]))


@pytest.mark.parametrize("release", sorted(RELEASE_LINEAGE))
def test_unknown_key_is_refused_by_each_release(release: str) -> None:
    document = _yaml(RELEASE_SAMPLES / f"{release}.yml")
    document["model"]["control"]["not_a_key"] = 1
    document["not_a_section"] = {}
    errors = _bare_schema_errors(document, frozen_schema.schema(release))
    assert ("model.control", "additionalProperties", "not_a_key") in errors
    assert ("", "additionalProperties", "not_a_section") in errors
