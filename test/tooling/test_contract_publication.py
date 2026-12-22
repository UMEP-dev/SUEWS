"""Tests for forcing/output contract site publication, preservation, and validation."""

from __future__ import annotations

from collections.abc import Callable, Iterator
import dataclasses
import gzip
import importlib.resources
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import stat
import subprocess
import sys
import threading
from types import ModuleType

from click.testing import CliRunner
from jsonschema import Draft202012Validator
import pytest

from supy._model_registry import list_model_versions
from supy.cmd.suews_cli import cli
import supy.data_model.contracts as contracts_mod
from supy.data_model.contracts import (
    BUNDLE_FILENAMES,
    FORCING_PUBLISHED_MANIFEST_DIGESTS,
    ContractError,
    ContractPublicationError,
    canonical_json_bytes,
    export_contract,
    forcing_contract_json_schema,
    load_contract_bundle_bytes,
    publish_contracts_site,
    sha256_digest,
    validate_published_contracts,
    write_forcing_published_snapshot,
)
from supy.data_model.forcing.version import CURRENT_FORCING_VERSION, FORCING_VERSIONS
from supy.data_model.output.version import CURRENT_OUTPUT_VERSION, OUTPUT_VERSIONS
from supy.knowledge.pack import EXCLUDED_GENERATED_ROOTS, build_pack

pytestmark = [
    pytest.mark.tooling,
    pytest.mark.os_compat,
    pytest.mark.contract("C-SCHEMA", "C-TOOLING"),
]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
SCRIPT_PATH = PROJECT_ROOT / "scripts/suews/publish_contracts.py"


def _snapshot_tree(root: Path) -> dict[str, bytes]:
    return {
        p.relative_to(root).as_posix(): p.read_bytes()
        for p in sorted(root.rglob("*"))
        if p.is_file()
    }


@pytest.fixture(scope="module")
def _baseline_site(tmp_path_factory: pytest.TempPathFactory) -> Iterator[Path]:
    """Publish the default validated contracts site once per module (per worker).

    Every arrange step that needs a plain ``publish_contracts_site(dest,
    base_url="https://suews.io", validate=True)`` tree copies this one instead
    of rebuilding it; schema validation of the bundles dominates each build.
    Tests never touch this tree directly; teardown proves it stayed intact.
    """
    root = tmp_path_factory.mktemp("contract_baseline") / "contracts"
    report = publish_contracts_site(root, base_url="https://suews.io", validate=True)
    assert report["validated"] is True
    before = _snapshot_tree(root)
    yield root
    assert _snapshot_tree(root) == before, "a test mutated the shared baseline site"


@pytest.fixture
def published_site(_baseline_site: Path) -> Callable[[Path], Path]:
    """Return a factory that materialises a private copy of the baseline site."""

    def _copy(dest: Path) -> Path:
        shutil.copytree(_baseline_site, dest, symlinks=True)
        return dest

    return _copy


def _add_indexed_historical_release(
    site_root: Path,
    interface: str,
    version: str,
    cat_bytes: bytes,
    schema_bytes: bytes,
) -> bytes:
    """Write a release bundle into ``site_root`` and record it in its prior indexes."""
    ver_dir = site_root / interface / version
    ver_dir.mkdir(parents=True, exist_ok=True)
    manifest_bytes = canonical_json_bytes({
        "files": {
            "catalogue.json": sha256_digest(cat_bytes),
            "catalogue.schema.json": sha256_digest(schema_bytes),
        },
        "interface": interface,
        "version": version,
    })
    (ver_dir / "catalogue.json").write_bytes(cat_bytes)
    (ver_dir / "catalogue.schema.json").write_bytes(schema_bytes)
    (ver_dir / "manifest.json").write_bytes(manifest_bytes)

    digests = {
        "catalogue.json": sha256_digest(cat_bytes),
        "catalogue.schema.json": sha256_digest(schema_bytes),
        "manifest.json": sha256_digest(manifest_bytes),
    }
    contract_digest = (
        digests["catalogue.json"]
        if interface == "forcing"
        else digests["manifest.json"]
    )
    iface_idx_path = site_root / interface / "index.json"
    iface_idx = json.loads(iface_idx_path.read_text(encoding="ascii"))
    base = iface_idx["base_url"]
    entry = {
        "version": version,
        "is_current": False,
        "preserved": False,
        "contract_digest": contract_digest,
        "manifest_digest": digests["manifest.json"],
        "digests": digests,
        "paths": {
            "catalogue": f"{version}/catalogue.json",
            "schema": f"{version}/catalogue.schema.json",
            "manifest": f"{version}/manifest.json",
        },
        "urls": {
            "catalogue": f"{base}/contracts/{interface}/{version}/catalogue.json",
            "schema": f"{base}/contracts/{interface}/{version}/catalogue.schema.json",
            "manifest": f"{base}/contracts/{interface}/{version}/manifest.json",
        },
    }
    versions_list = [e for e in iface_idx["versions"] if e["version"] != version]
    versions_list.append(entry)
    versions_list.sort(key=lambda e: tuple(int(x) for x in e["version"].split(".")))
    iface_idx["versions"] = versions_list
    iface_idx["version_count"] = len(versions_list)
    iface_idx_path.write_bytes(canonical_json_bytes(iface_idx))

    root_idx_path = site_root / "index.json"
    root_idx = json.loads(root_idx_path.read_text(encoding="ascii"))
    root_idx["interfaces"][interface]["versions"] = [
        e["version"] for e in versions_list
    ]
    root_idx["interfaces"][interface]["version_count"] = len(versions_list)
    root_idx_path.write_bytes(canonical_json_bytes(root_idx))
    return manifest_bytes


def test_frozen_forcing_snapshots_are_packaged_immutable_and_current(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Forcing snapshots are pinned, historically accurate, and immune to live drift."""
    assert CURRENT_FORCING_VERSION is not None
    assert set(FORCING_PUBLISHED_MANIFEST_DIGESTS) == set(FORCING_VERSIONS)
    for ver in FORCING_VERSIONS:
        for fname in ("catalogue.schema.json", "manifest.json"):
            res = importlib.resources.files("supy.data_model").joinpath(
                f"contract_artefacts/forcing/{ver}/{fname}"
            )
            assert res.is_file(), f"missing packaged forcing snapshot {ver}/{fname}"

    # Historical schemas match historical capabilities (no backwards capability leakage).
    _, bundle_100 = load_contract_bundle_bytes("forcing", "1.0.0")
    schema_100 = json.loads(bundle_100["catalogue.schema.json"].decode("utf-8"))
    assert "supported_timestamp_references" not in schema_100["properties"]
    assert (
        "declared_rate_unit" not in schema_100["$defs"]["ForcingVariable"]["properties"]
    )

    _, bundle_110 = load_contract_bundle_bytes("forcing", "1.1.0")
    schema_110 = json.loads(bundle_110["catalogue.schema.json"].decode("utf-8"))
    assert "supported_timestamp_references" in schema_110["properties"]
    assert (
        "declared_rate_unit" not in schema_110["$defs"]["ForcingVariable"]["properties"]
    )

    # Current version snapshot schema matches live forcing_contract_json_schema().
    _, current_bundle = load_contract_bundle_bytes("forcing", CURRENT_FORCING_VERSION)
    assert current_bundle["catalogue.schema.json"] == canonical_json_bytes(
        forcing_contract_json_schema()
    )

    # Historical release bytes do not change even if forcing_contract_json_schema() changes.
    monkeypatch.setattr(
        contracts_mod,
        "forcing_contract_json_schema",
        lambda: {"type": "object", "required": ["future_breaking_field"]},
    )
    _, after = load_contract_bundle_bytes("forcing", "1.0.0")
    assert after == bundle_100


def test_forcing_manifest_pin_rejects_coordinated_schema_and_manifest_tamper(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    published_site: Callable[[Path], Path],
) -> None:
    """Changing forcing schema plus its manifest fails against the pinned manifest digest."""
    base = tmp_path / "contracts"
    published_site(base)

    # Coordinated tamper in a published site: replace 1.0.0 schema with {} and recompute manifest.
    v100_dir = base / "forcing" / "1.0.0"
    cat_bytes = (v100_dir / "catalogue.json").read_bytes()
    fake_schema = canonical_json_bytes({})
    fake_manifest = canonical_json_bytes({
        "files": {
            "catalogue.json": sha256_digest(cat_bytes),
            "catalogue.schema.json": sha256_digest(fake_schema),
        },
        "interface": "forcing",
        "version": "1.0.0",
    })
    (v100_dir / "catalogue.schema.json").write_bytes(fake_schema)
    (v100_dir / "manifest.json").write_bytes(fake_manifest)
    with pytest.raises(ContractPublicationError, match="pinned digest"):
        validate_published_contracts(base, base_url="https://suews.io")

    # Coordinated tamper in packaged snapshots also fails in load_contract_bundle_bytes.
    fake_snap_root = tmp_path / "fake_contract_artefacts"
    fake_v100 = fake_snap_root / "forcing" / "1.0.0"
    fake_v100.mkdir(parents=True)
    (fake_v100 / "catalogue.schema.json").write_bytes(fake_schema)
    (fake_v100 / "manifest.json").write_bytes(fake_manifest)
    monkeypatch.setattr(
        contracts_mod, "_contract_artefacts_root", lambda: fake_snap_root
    )
    with pytest.raises(ContractError, match="pinned digest"):
        load_contract_bundle_bytes("forcing", "1.0.0")


def test_write_forcing_published_snapshot_workflow_and_overwrite_protection(
    tmp_path: Path,
) -> None:
    """New forcing release snapshot writer creates valid bundles and refuses byte overwrites."""
    fake_repo = tmp_path / "repo"
    art_dir = fake_repo / "src/supy/data_model/forcing/artefacts"
    art_dir.mkdir(parents=True)
    src_cat = (
        PROJECT_ROOT / "src/supy/data_model/forcing/artefacts/2.1.0.json"
    ).read_bytes()
    (art_dir / "2.2.0.json").write_bytes(src_cat)

    digest = write_forcing_published_snapshot("2.2.0", fake_repo)
    assert digest.startswith("sha256:")
    snap_dir = fake_repo / "src/supy/data_model/contract_artefacts/forcing/2.2.0"
    assert {p.name for p in snap_dir.iterdir()} == {
        "catalogue.schema.json",
        "manifest.json",
    }
    # Idempotent when bytes match.
    assert write_forcing_published_snapshot("2.2.0", fake_repo) == digest

    # Refuses to overwrite differing bytes.
    (snap_dir / "catalogue.schema.json").write_bytes(b"{}\n")
    with pytest.raises(ContractPublicationError, match="refusing to overwrite"):
        write_forcing_published_snapshot("2.2.0", fake_repo)


def test_publish_rejects_unrelated_destination_and_handles_permissions_and_cleanup(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Reject unrelated directories, use readable POSIX mode, and report backup cleanup failure."""
    unrelated = tmp_path / "site"
    unrelated.mkdir()
    (unrelated / "CNAME").write_text("suews.io\n", encoding="ascii")
    (unrelated / "index.html").write_text("<html>landing</html>\n", encoding="ascii")
    before_unrelated = _snapshot_tree(unrelated)

    with pytest.raises(ContractPublicationError, match="unrecognised entries"):
        publish_contracts_site(unrelated)
    assert _snapshot_tree(unrelated) == before_unrelated

    # POSIX directory mode should match normal umask-derived creation rather than
    # mkdtemp's private 0700, and preserve an existing destination's mode.
    fresh = tmp_path / "published_contracts"
    publish_contracts_site(fresh, base_url="https://suews.io", validate=True)
    if os.name == "posix":
        control = tmp_path / "umask_control_dir"
        control.mkdir()
        assert stat.S_IMODE(fresh.stat().st_mode) == stat.S_IMODE(
            control.stat().st_mode
        )
        fresh.chmod(0o755)
        publish_contracts_site(fresh, base_url="https://suews.io", validate=True)
        assert stat.S_IMODE(fresh.stat().st_mode) == 0o755

    # Post-commit backup cleanup failure still reports committed publication + warning.
    real_rmtree = shutil.rmtree
    retained_paths: list[Path] = []

    def fail_on_backup(path, *args, **kwargs):
        p = Path(path)
        if ".backup-" in p.name:
            retained_paths.append(p)
            raise PermissionError("simulated cleanup failure")
        return real_rmtree(path, *args, **kwargs)

    monkeypatch.setattr(contracts_mod.shutil, "rmtree", fail_on_backup)
    runner = CliRunner()
    res = runner.invoke(
        cli,
        [
            "contracts",
            "publish",
            "--output-dir",
            str(fresh),
            "--base-url",
            "https://suews.io/preview/pr-9",
            "--format",
            "json",
        ],
    )
    assert res.exit_code == 0, res.output
    env = json.loads(res.output)
    assert env["status"] == "warning"
    assert env["warnings"]
    assert env["data"]["retained_backup"]
    # Destination reflects the newly committed base URL.
    committed_idx = json.loads((fresh / "index.json").read_text(encoding="ascii"))
    assert committed_idx["base_url"] == "https://suews.io/preview/pr-9"
    for p in retained_paths:
        if p.exists():
            real_rmtree(p)


def test_validator_rejects_nan_json_blank_root_html_and_missing_hist_links(
    tmp_path: Path,
    published_site: Callable[[Path], Path],
) -> None:
    """Reject NaN JSON constants, blank root HTML, and missing schema/manifest links."""
    base = tmp_path / "contracts"
    published_site(base)

    # 1. Blank root index.html fails discovery-link check.
    root_html = base / "index.html"
    orig_root_html = root_html.read_text(encoding="ascii")
    root_html.write_text("", encoding="ascii")
    with pytest.raises(
        ContractPublicationError, match="missing required discovery link"
    ):
        validate_published_contracts(base, base_url="https://suews.io")
    root_html.write_text(orig_root_html, encoding="ascii")

    # 2. Removing a historical manifest link from forcing/index.html fails validation.
    forcing_html = base / "forcing" / "index.html"
    orig_forcing_html = forcing_html.read_text(encoding="ascii")
    forcing_html.write_text(
        orig_forcing_html.replace(
            'href="1.0.0/manifest.json"', 'href="1.0.0/catalogue.json"'
        ),
        encoding="ascii",
    )
    with pytest.raises(ContractPublicationError, match=r"1\.0\.0/manifest\.json"):
        validate_published_contracts(base, base_url="https://suews.io")
    forcing_html.write_text(orig_forcing_html, encoding="ascii")

    # 3. Non-standard JSON constant (NaN) in an indexed preserved catalogue fails strictly.
    nan_cat = b'{"value":NaN}\n'
    schema_bytes = canonical_json_bytes({
        "$schema": "https://json-schema.org/draft/2020-12/schema",
        "type": "object",
        "properties": {"value": {"type": "number"}},
    })
    _add_indexed_historical_release(base, "forcing", "0.6.0", nan_cat, schema_bytes)
    with pytest.raises(ContractPublicationError, match="non-standard JSON constant"):
        publish_contracts_site(tmp_path / "out_nan", preserve_from=base)


def test_knowledge_pack_excludes_contract_artefacts(tmp_path: Path) -> None:
    """Generated snapshots under ``contract_artefacts/`` are excluded from knowledge packs."""
    assert "src/supy/data_model/contract_artefacts/" in EXCLUDED_GENERATED_ROOTS
    fake_repo = tmp_path / "repo"
    (fake_repo / "src/suews/src").mkdir(parents=True)
    (fake_repo / "src/suews/src/mod.f95").write_text(
        "MODULE m\nEND MODULE\n", encoding="utf-8"
    )
    (fake_repo / "src/suews_bridge/src").mkdir(parents=True)
    (fake_repo / "src/suews_bridge/src/lib.rs").write_text(
        "pub fn f() {}\n", encoding="utf-8"
    )
    (fake_repo / "src/supy/data_model/configuration").mkdir(parents=True)
    (fake_repo / "src/supy/data_model/configuration/version.py").write_text(
        'CURRENT_SCHEMA_VERSION = "2026.6"\n', encoding="utf-8"
    )
    (fake_repo / "src/supy/_version_scm.py").write_text(
        '__version__ = version = "2026.6.0"\n', encoding="utf-8"
    )
    snap = (
        fake_repo / "src/supy/data_model/contract_artefacts/forcing/1.0.0/manifest.json"
    )
    snap.parent.mkdir(parents=True)
    snap.write_text('{"interface":"forcing"}\n', encoding="utf-8")

    pack_dir = tmp_path / "pack"
    manifest = build_pack(fake_repo, pack_dir, git_sha="abc123")
    assert "src/supy/data_model/contract_artefacts/" in manifest["excluded_roots"]
    with gzip.open(pack_dir / "chunks.jsonl.gz", "rt", encoding="utf-8") as fh:
        paths = {json.loads(line)["repo_path"] for line in fh}
    assert (
        "src/supy/data_model/contract_artefacts/forcing/1.0.0/manifest.json"
        not in paths
    )


def _expected_frozen_versions(versions: dict[str, str]) -> dict[str, str]:
    """Independently filter out development labels without calling production helpers."""
    return {ver: digest for ver, digest in versions.items() if "-dev." not in ver}


def _expected_dev_versions(versions: dict[str, str]) -> list[str]:
    return [ver for ver in versions if "-dev." in ver]


def test_publish_materialises_versioned_and_latest_artefacts(tmp_path: Path) -> None:
    """Build every registered release and matching ``latest`` aliases with valid schemas."""
    out_dir = tmp_path / "contracts"
    report = publish_contracts_site(out_dir, base_url="https://suews.io", validate=True)
    assert report["validated"] is True
    assert CURRENT_FORCING_VERSION is not None
    assert CURRENT_OUTPUT_VERSION is not None

    expected_forcing = _expected_frozen_versions(FORCING_VERSIONS)
    expected_output = _expected_frozen_versions(OUTPUT_VERSIONS)
    assert contracts_mod.get_released_contract_versions("forcing") == expected_forcing
    assert contracts_mod.get_released_contract_versions("output") == expected_output
    latest_forcing = next(reversed(expected_forcing))
    latest_output = next(reversed(expected_output))
    assert contracts_mod.get_published_contract_version("forcing") == latest_forcing
    assert contracts_mod.get_published_contract_version("output") == latest_output

    for ver, expected_digest in expected_forcing.items():
        ver_dir = out_dir / "forcing" / ver
        assert {p.name for p in ver_dir.iterdir()} == set(BUNDLE_FILENAMES)
        cat_bytes = (ver_dir / "catalogue.json").read_bytes()
        assert sha256_digest(cat_bytes) == expected_digest
        schema = json.loads(
            (ver_dir / "catalogue.schema.json").read_text(encoding="utf-8")
        )
        catalogue = json.loads(cat_bytes.decode("utf-8"))
        Draft202012Validator.check_schema(schema)
        Draft202012Validator(schema).validate(catalogue)

    for ver, expected_digest in expected_output.items():
        ver_dir = out_dir / "output" / ver
        assert {p.name for p in ver_dir.iterdir()} == set(BUNDLE_FILENAMES)
        manifest_bytes = (ver_dir / "manifest.json").read_bytes()
        assert sha256_digest(manifest_bytes) == expected_digest
        schema = json.loads(
            (ver_dir / "catalogue.schema.json").read_text(encoding="utf-8")
        )
        catalogue = json.loads((ver_dir / "catalogue.json").read_text(encoding="utf-8"))
        Draft202012Validator.check_schema(schema)
        Draft202012Validator(schema).validate(catalogue)

    for dev_ver in _expected_dev_versions(FORCING_VERSIONS):
        assert not (out_dir / "forcing" / dev_ver).exists()
    for dev_ver in _expected_dev_versions(OUTPUT_VERSIONS):
        assert not (out_dir / "output" / dev_ver).exists()

    for iface, published in (
        ("forcing", latest_forcing),
        ("output", latest_output),
    ):
        for fname in BUNDLE_FILENAMES:
            assert (out_dir / iface / "latest" / fname).read_bytes() == (
                out_dir / iface / published / fname
            ).read_bytes()

    # Clean build and preservation build agree byte-for-byte.
    preserved_dir = tmp_path / "contracts-preserved"
    publish_contracts_site(
        preserved_dir,
        base_url="https://suews.io",
        preserve_from=out_dir,
        validate=True,
    )
    assert _snapshot_tree(preserved_dir) == _snapshot_tree(out_dir)


def test_publish_preserves_historical_releases_and_keeps_destination_atomic(
    tmp_path: Path,
    published_site: Callable[[Path], Path],
) -> None:
    """Carry forward historical versions and leave existing destination untouched on conflict."""
    previous = tmp_path / "previous"
    published_site(previous)

    # Synthesise a previously published older forcing release (0.9.0) in the prior site.
    hist_ver = "0.9.0"
    cat_bytes = (previous / "forcing" / "1.0.0" / "catalogue.json").read_bytes()
    schema_bytes = (
        previous / "forcing" / "1.0.0" / "catalogue.schema.json"
    ).read_bytes()
    _add_indexed_historical_release(
        previous, "forcing", hist_ver, cat_bytes, schema_bytes
    )

    next_site = tmp_path / "next"
    report = publish_contracts_site(
        next_site,
        base_url="https://suews.io",
        preserve_from=previous,
        validate=True,
    )
    assert report["interfaces"]["forcing"]["preserved_versions"] == [hist_ver]
    assert hist_ver in report["interfaces"]["forcing"]["versions"]
    assert (
        next_site / "forcing" / hist_ver / "catalogue.json"
    ).read_bytes() == cat_bytes
    assert f"{hist_ver}/catalogue.json" in (
        next_site / "forcing" / "index.html"
    ).read_text(encoding="ascii")

    # Late output conflict leaves an existing destination tree completely byte-identical.
    existing_dest = tmp_path / "existing_dest"
    publish_contracts_site(
        existing_dest, base_url="https://suews.io/preview/pr-1", validate=True
    )
    before_dest = _snapshot_tree(existing_dest)

    tampered_prev = tmp_path / "tampered_prev"
    published_site(tampered_prev)
    bad_cat = tampered_prev / "output" / "1.0.0" / "catalogue.json"
    bad_cat.write_bytes(bad_cat.read_bytes() + b" ")
    with pytest.raises(ContractPublicationError, match=r"output/1\.0\.0"):
        publish_contracts_site(
            existing_dest,
            base_url="https://suews.io",
            preserve_from=tampered_prev,
            validate=True,
        )
    assert _snapshot_tree(existing_dest) == before_dest

    # Wrong preservation root (parent directory instead of contracts/) fails closed.
    parent_wrong = tmp_path / "wrong_parent"
    (parent_wrong / "contracts").mkdir(parents=True)
    with pytest.raises(ContractPublicationError, match="must be a contracts root"):
        publish_contracts_site(
            tmp_path / "out_wrong_parent",
            preserve_from=parent_wrong,
            validate=True,
        )


def test_publish_rejects_symlinks_without_modifying_outside_targets(
    tmp_path: Path,
) -> None:
    """Symlinks in the destination tree are rejected before any file write or deletion."""
    outside_file = tmp_path / "outside.txt"
    outside_file.write_text("do-not-touch\n", encoding="ascii")
    outside_dir = tmp_path / "outside_dir"
    outside_dir.mkdir()
    outside_marker = outside_dir / "keep.txt"
    outside_marker.write_text("intact\n", encoding="ascii")

    # Case 1: symlink file inside output_dir
    dest_file_link = tmp_path / "dest_file_link"
    (dest_file_link / "forcing").mkdir(parents=True)
    (dest_file_link / "forcing" / "index.json").symlink_to(outside_file)
    with pytest.raises(ContractPublicationError, match="symlink"):
        publish_contracts_site(dest_file_link)
    assert outside_file.read_text(encoding="ascii") == "do-not-touch\n"

    # Case 2: symlink interface directory inside output_dir
    dest_dir_link = tmp_path / "dest_dir_link"
    dest_dir_link.mkdir()
    (dest_dir_link / "forcing").symlink_to(outside_dir)
    with pytest.raises(ContractPublicationError, match="symlink"):
        publish_contracts_site(dest_dir_link)
    assert outside_marker.read_text(encoding="ascii") == "intact\n"

    # Case 3: output_dir itself is a symlink
    root_link = tmp_path / "root_link"
    root_link.symlink_to(outside_dir)
    with pytest.raises(ContractPublicationError, match="symlink"):
        publish_contracts_site(root_link)
    assert outside_marker.read_text(encoding="ascii") == "intact\n"


def test_validator_forbids_external_schema_refs_offline(
    tmp_path: Path, published_site: Callable[[Path], Path]
) -> None:
    """Preserved schemas with external ``$ref`` fail offline without network fetches."""
    base = tmp_path / "contracts"
    published_site(base)

    hist_dir = base / "forcing" / "0.7.0"
    hist_dir.mkdir(parents=True)
    cat_bytes = canonical_json_bytes({"ok": True})
    schema_bytes = canonical_json_bytes({
        "$schema": "https://json-schema.org/draft/2020-12/schema",
        "$ref": "http://127.0.0.1:9/evil-external.json",
    })
    manifest_bytes = canonical_json_bytes({
        "files": {
            "catalogue.json": sha256_digest(cat_bytes),
            "catalogue.schema.json": sha256_digest(schema_bytes),
        },
        "interface": "forcing",
        "version": "0.7.0",
    })
    (hist_dir / "catalogue.json").write_bytes(cat_bytes)
    (hist_dir / "catalogue.schema.json").write_bytes(schema_bytes)
    (hist_dir / "manifest.json").write_bytes(manifest_bytes)

    with pytest.raises(ContractPublicationError, match="fails schema validation"):
        validate_published_contracts(base, base_url="https://suews.io")


def test_validate_checks_discovery_metadata_and_latest_drift(
    tmp_path: Path,
    published_site: Callable[[Path], Path],
) -> None:
    """Validator catches metadata tampering, duplicate versions, and latest drift."""
    base = tmp_path / "contracts"
    published_site(base)

    # 1. Drift in latest/
    latest_cat = base / "forcing" / "latest" / "catalogue.json"
    orig_latest = latest_cat.read_bytes()
    latest_cat.write_bytes(orig_latest + b"\n")
    with pytest.raises(
        ContractPublicationError, match=r"forcing/latest/catalogue\.json"
    ):
        validate_published_contracts(base, base_url="https://suews.io")
    latest_cat.write_bytes(orig_latest)

    # 2. Tampered latest.urls.catalogue in interface index.json
    iface_idx_path = base / "forcing" / "index.json"
    orig_iface_idx = iface_idx_path.read_bytes()
    mutated = json.loads(orig_iface_idx.decode("ascii"))
    mutated["latest"]["urls"]["catalogue"] = (
        "https://suews.io/contracts/forcing/1.0.0/catalogue.json"
    )
    iface_idx_path.write_bytes(canonical_json_bytes(mutated))
    with pytest.raises(ContractPublicationError, match=r"latest\.urls"):
        validate_published_contracts(base, base_url="https://suews.io")

    # 3. Tampered version digest in interface index.json
    mutated = json.loads(orig_iface_idx.decode("ascii"))
    mutated["versions"][0]["digests"]["catalogue.json"] = "sha256:" + "0" * 64
    iface_idx_path.write_bytes(canonical_json_bytes(mutated))
    with pytest.raises(ContractPublicationError, match=r"digests"):
        validate_published_contracts(base, base_url="https://suews.io")

    # 4. Duplicate version entry in interface index.json
    mutated = json.loads(orig_iface_idx.decode("ascii"))
    mutated["versions"].append(dict(mutated["versions"][0]))
    iface_idx_path.write_bytes(canonical_json_bytes(mutated))
    with pytest.raises(ContractPublicationError, match="duplicate version entry"):
        validate_published_contracts(base, base_url="https://suews.io")
    iface_idx_path.write_bytes(orig_iface_idx)

    # 5. Tampered root index.json current_version / version_count
    root_idx_path = base / "index.json"
    orig_root_idx = root_idx_path.read_bytes()
    mutated_root = json.loads(orig_root_idx.decode("ascii"))
    mutated_root["interfaces"]["output"]["current_version"] = "1.0.0"
    mutated_root["interfaces"]["output"]["version_count"] = 999
    root_idx_path.write_bytes(canonical_json_bytes(mutated_root))
    with pytest.raises(ContractPublicationError, match="current_version"):
        validate_published_contracts(base, base_url="https://suews.io")
    root_idx_path.write_bytes(orig_root_idx)


def test_validate_rejects_bad_semver_and_broken_html_links(
    tmp_path: Path, published_site: Callable[[Path], Path]
) -> None:
    """Leading-zero SemVer, broken relative links, and path traversal fail closed."""
    base = tmp_path / "contracts"
    published_site(base)

    # 1. Leading-zero SemVer directory (01.0.0) rejected by preservation and validation
    bad_semver_dir = base / "forcing" / "01.0.0"
    shutil.copytree(base / "forcing" / "1.0.0", bad_semver_dir)
    with pytest.raises(ContractPublicationError, match="non-SemVer"):
        validate_published_contracts(base, base_url="https://suews.io")
    with pytest.raises(
        ContractPublicationError, match="invalid release directory name"
    ):
        publish_contracts_site(tmp_path / "reject_semver", preserve_from=base)
    shutil.rmtree(bad_semver_dir)

    # 2. Broken and escaping relative links in HTML
    index_html = base / "index.html"
    orig_html = index_html.read_text(encoding="ascii")
    index_html.write_text(
        orig_html.replace("</body>", '<a href="missing/file.json">broken</a></body>'),
        encoding="ascii",
    )
    with pytest.raises(ContractPublicationError, match="target file does not exist"):
        validate_published_contracts(base, base_url="https://suews.io")

    index_html.write_text(
        orig_html.replace("</body>", '<a href="../outside.json">escape</a></body>'),
        encoding="ascii",
    )
    with pytest.raises(ContractPublicationError, match="escapes contracts root"):
        validate_published_contracts(base, base_url="https://suews.io")
    index_html.write_text(orig_html, encoding="ascii")


def test_corrupted_packaged_output_content_rejected_by_loader_and_cli(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Corrupting output catalogue/schema while keeping manifest intact fails all exports."""
    fake_output_pkg = tmp_path / "fake_output"
    src_ver_dir = PROJECT_ROOT / "src/supy/data_model/output/artefacts/2.1.0"
    dst_ver_dir = fake_output_pkg / "artefacts/2.1.0"
    shutil.copytree(src_ver_dir, dst_ver_dir)
    # Tamper with catalogue.json while leaving manifest.json untouched.
    cat_file = dst_ver_dir / "catalogue.json"
    cat_file.write_bytes(cat_file.read_bytes() + b" ")

    monkeypatch.setattr(contracts_mod, "_resource_root", lambda iface: fake_output_pkg)

    with pytest.raises(ContractError, match="manifest"):
        load_contract_bundle_bytes("output", "2.1.0")
    with pytest.raises(ContractError, match="manifest"):
        export_contract("output", tmp_path / "cat.json", version="2.1.0")
    with pytest.raises(ContractError, match="manifest"):
        export_contract(
            "output", tmp_path / "bundle", version="2.1.0", artefact="bundle"
        )

    runner = CliRunner()
    res = runner.invoke(
        cli, ["contracts", "export", "output", "--version", "2.1.0", "--format", "json"]
    )
    assert res.exit_code == 1
    assert json.loads(res.output)["status"] == "error"


def test_standalone_script_builds_validates_and_ignores_stale_installed_supy(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """``scripts/suews/publish_contracts.py`` always uses checkout-local contracts."""
    out_dir = tmp_path / "script-contracts"
    build = subprocess.run(
        [
            sys.executable,
            str(SCRIPT_PATH),
            "--output-dir",
            str(out_dir),
            "--base-url",
            "https://suews.io",
            "--json",
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    assert build.returncode == 0, build.stdout + build.stderr
    assert json.loads(build.stdout)["validated"] is True

    check = subprocess.run(
        [
            sys.executable,
            str(SCRIPT_PATH),
            "--validate-only",
            str(out_dir),
            "--base-url",
            "https://suews.io",
            "--json",
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    assert check.returncode == 0, check.stdout + check.stderr
    expected_forcing = _expected_frozen_versions(FORCING_VERSIONS)
    expected_output = _expected_frozen_versions(OUTPUT_VERSIONS)
    check_payload = json.loads(check.stdout)
    assert check_payload["interfaces"]["forcing"] == list(expected_forcing)
    assert check_payload["interfaces"]["output"] == list(expected_output)

    # Even if an older/stale installed supy.data_model.contracts is in sys.modules,
    # the repository script still loads its own checkout's contracts module.
    stale = ModuleType("supy.data_model.contracts")
    monkeypatch.setitem(sys.modules, "supy.data_model.contracts", stale)

    spec = importlib.util.spec_from_file_location("publish_contracts_test", SCRIPT_PATH)
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)

    loaded = mod._load_contracts_module()
    assert loaded is not stale
    standalone_out = tmp_path / "standalone-contracts"
    report = loaded.publish_contracts_site(
        standalone_out, base_url="https://suews.io", validate=True
    )
    assert report["validated"] is True
    assert report["interfaces"]["forcing"]["current_version"] == next(
        reversed(expected_forcing)
    )
    assert report["interfaces"]["output"]["current_version"] == next(
        reversed(expected_output)
    )


def test_publish_dotdot_destination_alias_normalises_and_rolls_back(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    published_site: Callable[[Path], Path],
) -> None:
    """A destination containing ``..`` normalises cleanly and rolls back intact on rename error."""
    dest = tmp_path / "contracts"
    published_site(dest)
    alias = dest / ".." / "contracts"

    # Successful overwrite through a ``contracts/../contracts`` alias.
    report = publish_contracts_site(
        alias, base_url="https://suews.io/preview/pr-7", validate=True
    )
    assert report["output_dir"] == str(dest.resolve())
    before_fail = _snapshot_tree(dest)

    # Simulated failure when moving staging into place rolls back to the original tree.
    orig_rename = Path.rename

    def fail_staging_install(self: Path, target: Path) -> Path:
        if ".staging-" in self.name and target == dest.resolve():
            raise OSError("simulated staging install failure")
        return orig_rename(self, target)

    monkeypatch.setattr(Path, "rename", fail_staging_install)
    with pytest.raises(OSError, match="simulated staging install failure"):
        publish_contracts_site(alias, base_url="https://suews.io", validate=True)
    assert dest.is_dir()
    assert _snapshot_tree(dest) == before_fail
    assert not list(tmp_path.glob(".contracts.backup-*"))
    assert not list(tmp_path.glob(".contracts.staging-*"))


def test_preservation_validates_prior_index_inventory_and_digests(
    tmp_path: Path,
    published_site: Callable[[Path], Path],
) -> None:
    """Preservation fails on missing indexed releases or coordinated unpackaged tampering."""
    previous = tmp_path / "previous"
    published_site(previous)
    cat_bytes = (previous / "forcing" / "1.0.0" / "catalogue.json").read_bytes()
    schema_bytes = (
        previous / "forcing" / "1.0.0" / "catalogue.schema.json"
    ).read_bytes()
    _add_indexed_historical_release(
        previous, "forcing", "2.2.0", cat_bytes, schema_bytes
    )

    # 1. Incomplete download: index records 2.2.0, but its directory is missing.
    incomplete = tmp_path / "incomplete"
    shutil.copytree(previous, incomplete)
    shutil.rmtree(incomplete / "forcing" / "2.2.0")
    with pytest.raises(ContractPublicationError, match="missing indexed release"):
        publish_contracts_site(tmp_path / "out_incomplete", preserve_from=incomplete)

    # 2. Coordinated tamper: unpackaged 2.2.0 catalogue + manifest are both rewritten,
    #    so the bundle self-verifies but disagrees with prior forcing/index.json digests.
    tampered = tmp_path / "tampered"
    shutil.copytree(previous, tampered)
    alt_cat = (
        cat_bytes.replace(b"1.0.0", b"2.2.0")
        if b"1.0.0" in cat_bytes
        else (cat_bytes[:-1] + b" \n")
    )
    alt_manifest = canonical_json_bytes({
        "files": {
            "catalogue.json": sha256_digest(alt_cat),
            "catalogue.schema.json": sha256_digest(schema_bytes),
        },
        "interface": "forcing",
        "version": "2.2.0",
    })
    (tampered / "forcing" / "2.2.0" / "catalogue.json").write_bytes(alt_cat)
    (tampered / "forcing" / "2.2.0" / "manifest.json").write_bytes(alt_manifest)
    with pytest.raises(ContractPublicationError, match="disagree with prior"):
        publish_contracts_site(tmp_path / "out_tampered", preserve_from=tampered)


def test_ownership_check_protects_nested_unrecognised_content(
    tmp_path: Path,
    published_site: Callable[[Path], Path],
) -> None:
    """Refuse replacement when unrelated files hide under index.html or latest/."""
    # Case 1: root index.html replaced by a directory containing an unrelated file.
    dest_html_dir = tmp_path / "dest_html_dir"
    published_site(dest_html_dir)
    (dest_html_dir / "index.html").unlink()
    (dest_html_dir / "index.html").mkdir()
    keep_html = dest_html_dir / "index.html" / "keep.txt"
    keep_html.write_text("preserve-me\n", encoding="ascii")
    with pytest.raises(ContractPublicationError, match="expected regular file"):
        publish_contracts_site(dest_html_dir, base_url="https://suews.io")
    assert keep_html.read_text(encoding="ascii") == "preserve-me\n"

    # Case 2: unrelated file placed inside forcing/latest/.
    dest_latest = tmp_path / "dest_latest"
    published_site(dest_latest)
    keep_latest = dest_latest / "forcing" / "latest" / "notes.txt"
    keep_latest.write_text("do-not-delete\n", encoding="ascii")
    with pytest.raises(
        ContractPublicationError, match=r"unrecognised entries inside forcing/latest"
    ):
        publish_contracts_site(dest_latest, base_url="https://suews.io")
    assert keep_latest.read_text(encoding="ascii") == "do-not-delete\n"

    # Case 3: unrelated file placed inside a version directory.
    dest_ver = tmp_path / "dest_ver"
    published_site(dest_ver)
    keep_ver = dest_ver / "output" / "1.0.0" / "extra.txt"
    keep_ver.write_text("stay-put\n", encoding="ascii")
    with pytest.raises(
        ContractPublicationError, match=r"unrecognised entries inside output/1\.0\.0"
    ):
        publish_contracts_site(dest_ver, base_url="https://suews.io")
    assert keep_ver.read_text(encoding="ascii") == "stay-put\n"


def test_write_forcing_snapshot_atomic_on_interrupted_second_write(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """An interrupted second write leaves no partial snapshot directory and retries cleanly."""
    fake_repo = tmp_path / "repo_atomic"
    art_dir = fake_repo / "src/supy/data_model/forcing/artefacts"
    art_dir.mkdir(parents=True)
    src_cat = (
        PROJECT_ROOT / "src/supy/data_model/forcing/artefacts/2.1.0.json"
    ).read_bytes()
    (art_dir / "2.3.0.json").write_bytes(src_cat)

    orig_write_bytes = Path.write_bytes
    failed_once = {"done": False}

    def fail_manifest_write(self: Path, data: bytes) -> int:
        if self.name == "manifest.json" and not failed_once["done"]:
            failed_once["done"] = True
            raise OSError("simulated disk full on second write")
        return orig_write_bytes(self, data)

    monkeypatch.setattr(Path, "write_bytes", fail_manifest_write)
    with pytest.raises(OSError, match="simulated disk full"):
        write_forcing_published_snapshot("2.3.0", fake_repo)

    snap_parent = fake_repo / "src/supy/data_model/contract_artefacts/forcing"
    snap_dir = snap_parent / "2.3.0"
    assert not snap_dir.exists()
    assert not list(snap_parent.glob(".2.3.0.staging-*"))

    # Retry succeeds cleanly after the transient failure clears.
    digest = write_forcing_published_snapshot("2.3.0", fake_repo)
    assert digest.startswith("sha256:")
    assert {p.name for p in snap_dir.iterdir()} == {
        "catalogue.schema.json",
        "manifest.json",
    }


def test_standalone_script_text_mode_surfaces_backup_cleanup_warnings(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    published_site: Callable[[Path], Path],
) -> None:
    """Standalone text output displays retained backup path and cleanup warnings."""
    spec = importlib.util.spec_from_file_location(
        "publish_contracts_warn_test", SCRIPT_PATH
    )
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)

    loaded = mod._load_contracts_module()
    out_dir = published_site(tmp_path / "script_warn_site")

    real_rmtree = shutil.rmtree
    retained_paths: list[Path] = []

    def fail_on_backup(path, *args, **kwargs):
        p = Path(path)
        if ".backup-" in p.name:
            retained_paths.append(p)
            raise PermissionError("simulated cleanup failure")
        return real_rmtree(path, *args, **kwargs)

    monkeypatch.setattr(loaded.shutil, "rmtree", fail_on_backup)
    try:
        rc = mod.main(["--output-dir", str(out_dir), "--base-url", "https://suews.io"])
        captured = capsys.readouterr()
        assert rc == 0
        assert "[WARN]" in captured.out
        assert "Retained backup directory:" in captured.out
        assert retained_paths and str(retained_paths[0]) in captured.out
    finally:
        for p in retained_paths:
            if p.exists():
                real_rmtree(p)


def test_concurrent_thread_publishers_preserve_historical_releases(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    published_site: Callable[[Path], Path],
) -> None:
    """Concurrent in-process publishers serialise on the destination lock."""
    dest = tmp_path / "contracts"
    published_site(dest)

    hist_src = tmp_path / "hist_src"
    published_site(hist_src)
    cat_bytes = (hist_src / "forcing" / "1.0.0" / "catalogue.json").read_bytes()
    schema_bytes = (
        hist_src / "forcing" / "1.0.0" / "catalogue.schema.json"
    ).read_bytes()
    _add_indexed_historical_release(
        hist_src, "forcing", "0.9.0", cat_bytes, schema_bytes
    )

    a_entered_staging = threading.Event()
    b_started = threading.Event()
    orig_write_iface = contracts_mod._write_interface_dir

    def gated_write_iface(iface, staging_dir, base, bundles, preserved):
        if iface == "forcing" and "0.9.0" in bundles and not a_entered_staging.is_set():
            a_entered_staging.set()
            assert b_started.wait(timeout=30.0)
            contracts_mod.time.sleep(0.15)
        return orig_write_iface(iface, staging_dir, base, bundles, preserved)

    monkeypatch.setattr(contracts_mod, "_write_interface_dir", gated_write_iface)

    errors: list[BaseException] = []
    reports: dict[str, dict] = {}

    def run_a() -> None:
        try:
            reports["a"] = publish_contracts_site(
                dest,
                base_url="https://suews.io",
                preserve_from=hist_src,
                validate=False,
            )
        except BaseException as exc:  # pragma: no cover - diagnostic capture
            errors.append(exc)

    def run_b() -> None:
        try:
            assert a_entered_staging.wait(timeout=30.0)
            b_started.set()
            reports["b"] = publish_contracts_site(
                dest,
                base_url="https://suews.io",
                validate=False,
            )
        except BaseException as exc:  # pragma: no cover - diagnostic capture
            errors.append(exc)

    t_a = threading.Thread(target=run_a)
    t_b = threading.Thread(target=run_b)
    t_a.start()
    t_b.start()
    t_a.join(timeout=60.0)
    t_b.join(timeout=60.0)
    assert not errors, f"concurrent publishers raised: {errors}"
    assert "0.9.0" in reports["b"]["interfaces"]["forcing"]["versions"]
    assert (dest / "forcing" / "0.9.0" / "catalogue.json").read_bytes() == cat_bytes
    assert not list(tmp_path.glob(".contracts.publish.lock"))
    validate_published_contracts(dest, base_url="https://suews.io")


def test_concurrent_process_publishers_preserve_historical_releases(
    tmp_path: Path,
    published_site: Callable[[Path], Path],
) -> None:
    """Concurrent OS processes serialise on the destination lock without dropping history."""
    dest = tmp_path / "contracts"
    published_site(dest)

    hist_src = tmp_path / "hist_src"
    published_site(hist_src)
    cat_bytes = (hist_src / "forcing" / "1.0.0" / "catalogue.json").read_bytes()
    schema_bytes = (
        hist_src / "forcing" / "1.0.0" / "catalogue.schema.json"
    ).read_bytes()
    _add_indexed_historical_release(
        hist_src, "forcing", "0.8.0", cat_bytes, schema_bytes
    )

    ready_flag = tmp_path / "child_locked.flag"
    helper_code = (
        "from pathlib import Path\n"
        "import sys, time\n"
        "from supy.data_model import contracts\n"
        "dest = Path(sys.argv[1])\n"
        "src = Path(sys.argv[2])\n"
        "flag = Path(sys.argv[3])\n"
        "orig = contracts._write_interface_dir\n"
        "state = {'signalled': False}\n"
        "def hook(iface, staging_dir, base, bundles, preserved):\n"
        "    if not state['signalled']:\n"
        "        state['signalled'] = True\n"
        "        flag.write_text('locked', encoding='ascii')\n"
        "        time.sleep(0.3)\n"
        "    return orig(iface, staging_dir, base, bundles, preserved)\n"
        "contracts._write_interface_dir = hook\n"
        "contracts.publish_contracts_site("
        "dest, base_url='https://suews.io', preserve_from=src, validate=False)\n"
    )
    child = subprocess.Popen([
        sys.executable,
        "-c",
        helper_code,
        str(dest),
        str(hist_src),
        str(ready_flag),
    ])
    try:
        deadline = contracts_mod.time.monotonic() + 30.0
        while not ready_flag.exists():
            assert contracts_mod.time.monotonic() < deadline, (
                "child did not acquire lock"
            )
            contracts_mod.time.sleep(0.02)
        parent_report = publish_contracts_site(
            dest, base_url="https://suews.io", validate=False
        )
        assert child.wait(timeout=60.0) == 0
    finally:
        if child.poll() is None:
            child.kill()
            child.wait(timeout=5.0)
    assert "0.8.0" in parent_report["interfaces"]["forcing"]["versions"]
    assert (dest / "forcing" / "0.8.0" / "catalogue.json").read_bytes() == cat_bytes
    assert not list(tmp_path.glob(".contracts.publish.lock"))
    validate_published_contracts(dest, base_url="https://suews.io")


def test_commit_keyboard_interrupt_rolls_back_destination(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """KeyboardInterrupt after moving the prior destination restores it intact."""
    dest = tmp_path / "contracts"
    publish_contracts_site(dest, base_url="https://suews.io/before", validate=True)
    before = _snapshot_tree(dest)

    orig_rename = Path.rename

    def interrupt_staging_install(self: Path, target: Path) -> Path:
        if ".staging-" in self.name and target == dest.resolve():
            raise KeyboardInterrupt("simulated Ctrl-C during swap")
        return orig_rename(self, target)

    monkeypatch.setattr(Path, "rename", interrupt_staging_install)
    with pytest.raises(KeyboardInterrupt, match="simulated Ctrl-C"):
        publish_contracts_site(dest, base_url="https://suews.io/after", validate=True)

    assert dest.is_dir()
    assert _snapshot_tree(dest) == before
    assert not list(tmp_path.glob(".contracts.backup-*"))
    assert not list(tmp_path.glob(".contracts.staging-*"))
    validate_published_contracts(dest, base_url="https://suews.io/before")


def test_publish_recovers_orphaned_backup_after_crash_window(
    tmp_path: Path, published_site: Callable[[Path], Path]
) -> None:
    """An orphaned backup left when destination is missing is recovered automatically."""
    dest = tmp_path / "contracts"
    hist_src = tmp_path / "hist_src"
    published_site(hist_src)
    cat_bytes = (hist_src / "forcing" / "1.0.0" / "catalogue.json").read_bytes()
    schema_bytes = (
        hist_src / "forcing" / "1.0.0" / "catalogue.schema.json"
    ).read_bytes()
    _add_indexed_historical_release(
        hist_src, "forcing", "0.9.0", cat_bytes, schema_bytes
    )
    publish_contracts_site(
        dest, base_url="https://suews.io", preserve_from=hist_src, validate=True
    )

    # Simulate an abrupt crash (e.g. SIGKILL) after moving dest to backup and before
    # installing the new staging directory.
    orphaned_backup = tmp_path / ".contracts.backup-crashed"
    dest.rename(orphaned_backup)
    assert not dest.exists()

    report = publish_contracts_site(dest, base_url="https://suews.io", validate=True)
    assert dest.is_dir()
    assert "0.9.0" in report["interfaces"]["forcing"]["versions"]
    assert (dest / "forcing" / "0.9.0" / "catalogue.json").read_bytes() == cat_bytes
    assert not orphaned_backup.exists()
    validate_published_contracts(dest, base_url="https://suews.io")


def test_forcing_contract_artefacts_gitattributes_enforce_lf() -> None:
    """Immutable packaged forcing snapshots are protected with LF checkout rules."""
    gitattributes = (PROJECT_ROOT / ".gitattributes").read_text(encoding="utf-8")
    assert "src/supy/data_model/contract_artefacts/** text eol=lf" in gitattributes
    proc = subprocess.run(
        [
            "git",
            "-C",
            str(PROJECT_ROOT),
            "check-attr",
            "text",
            "eol",
            "--",
            "src/supy/data_model/contract_artefacts/forcing/1.0.0/manifest.json",
        ],
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )
    if proc.returncode == 0:
        assert "text: set" in proc.stdout
        assert "eol: lf" in proc.stdout


def test_validation_caches_reuse_compiled_validators_on_repeated_runs(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    published_site: Callable[[Path], Path],
) -> None:
    """Repeated site validation reuses compiled validators and verified bundles."""
    base = published_site(tmp_path / "contracts")
    contracts_mod._clear_validation_caches()

    counts = {"check_schema": 0, "validate": 0}
    orig_check_schema = Draft202012Validator.check_schema
    orig_validate = Draft202012Validator.validate

    def counting_check_schema(schema, *args, **kwargs):
        counts["check_schema"] += 1
        return orig_check_schema(schema, *args, **kwargs)

    def counting_validate(self, instance, *args, **kwargs):
        counts["validate"] += 1
        return orig_validate(self, instance, *args, **kwargs)

    monkeypatch.setattr(
        Draft202012Validator, "check_schema", staticmethod(counting_check_schema)
    )
    monkeypatch.setattr(Draft202012Validator, "validate", counting_validate)

    # First validation compiles unique schemas once and validates each release once.
    validate_published_contracts(base, base_url="https://suews.io")
    first_checks = counts["check_schema"]
    first_validates = counts["validate"]
    expected_releases = len(_expected_frozen_versions(FORCING_VERSIONS)) + len(
        _expected_frozen_versions(OUTPUT_VERSIONS)
    )
    assert first_validates == expected_releases
    assert 0 < first_checks <= expected_releases
    assert contracts_mod._compile_schema_validator.cache_info().misses == first_checks

    # Second validation of the identical site hits the validated-bundle cache.
    validate_published_contracts(base, base_url="https://suews.io")
    assert counts["check_schema"] == first_checks
    assert counts["validate"] == first_validates

    # Reusing a cached schema against a new malformed historical catalogue still fails
    # without recompiling the schema and never caches the failure.
    schema_bytes = (base / "forcing" / "1.0.0" / "catalogue.schema.json").read_bytes()
    bad_cat_bytes = canonical_json_bytes({"unexpected": "invalid-catalogue"})
    _add_indexed_historical_release(
        base, "forcing", "0.5.0", bad_cat_bytes, schema_bytes
    )
    before_hits = contracts_mod._compile_schema_validator.cache_info().hits
    for _ in range(2):
        with pytest.raises(ContractPublicationError, match="fails schema validation"):
            validate_published_contracts(base, base_url="https://suews.io")
    assert counts["check_schema"] == first_checks
    assert contracts_mod._compile_schema_validator.cache_info().hits == before_hits + 2
    assert counts["validate"] == first_validates + 2


def test_validation_caches_never_weaken_malformed_contract_rejections(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    published_site: Callable[[Path], Path],
) -> None:
    """Invalid schemas, non-object schemas, and tampered packaged bundles fail every time."""
    base = published_site(tmp_path / "contracts")
    validate_published_contracts(base, base_url="https://suews.io")

    # Invalid Draft 2020-12 schema fails on repeated calls and is never cached.
    bad_schema_bytes = canonical_json_bytes({
        "$schema": "https://json-schema.org/draft/2020-12/schema",
        "type": "not-a-json-schema-type",
    })
    _add_indexed_historical_release(
        base, "forcing", "0.5.0", canonical_json_bytes({}), bad_schema_bytes
    )
    before_schema_size = contracts_mod._compile_schema_validator.cache_info().currsize
    before_bundle_size = len(contracts_mod._VALIDATED_BUNDLE_CACHE)
    for _ in range(2):
        with pytest.raises(ContractPublicationError, match="fails schema validation"):
            validate_published_contracts(base, base_url="https://suews.io")
    assert (
        contracts_mod._compile_schema_validator.cache_info().currsize
        == before_schema_size
    )
    assert len(contracts_mod._VALIDATED_BUNDLE_CACHE) == before_bundle_size

    # Non-object JSON Schema raises the exact schema-object error.
    _add_indexed_historical_release(
        base, "forcing", "0.5.0", canonical_json_bytes({}), b"[1, 2]\n"
    )
    with pytest.raises(ContractPublicationError, match="schema must be a JSON object"):
        validate_published_contracts(base, base_url="https://suews.io")

    # Corrupted packaged catalogue still raises ContractError via load_contract_bundle_bytes.
    fake_output_pkg = tmp_path / "fake_output_schema_fail"
    dst_ver_dir = fake_output_pkg / "artefacts/1.0.0"
    shutil.copytree(
        PROJECT_ROOT / "src/supy/data_model/output/artefacts/1.0.0", dst_ver_dir
    )
    bad_out_cat = canonical_json_bytes({"not": "an-output-catalogue"})
    out_schema = (dst_ver_dir / "catalogue.schema.json").read_bytes()
    rebuilt_manifest = canonical_json_bytes({
        "files": {
            "catalogue.json": sha256_digest(bad_out_cat),
            "catalogue.schema.json": sha256_digest(out_schema),
        },
        "interface": "output",
        "version": "1.0.0",
    })
    (dst_ver_dir / "catalogue.json").write_bytes(bad_out_cat)
    (dst_ver_dir / "manifest.json").write_bytes(rebuilt_manifest)
    monkeypatch.setattr(contracts_mod, "_resource_root", lambda _iface: fake_output_pkg)
    monkeypatch.setitem(
        contracts_mod.OUTPUT_VERSIONS, "1.0.0", sha256_digest(rebuilt_manifest)
    )
    with pytest.raises(ContractError, match="fails schema validation"):
        load_contract_bundle_bytes("output", "1.0.0")


# Development versions (gh#2908): packaged and usable between releases, never
# published to the contract site.

_DEV_DIGEST = f"sha256:{'d' * 64}"


def test_write_forcing_published_snapshot_development_version_is_mutable(
    tmp_path: Path,
) -> None:
    """Rewrite a development snapshot in place and drop it when its release is frozen.

    A frozen snapshot survives every development write, and freezing a
    release drops only the development snapshots that target it.
    """
    fake_repo = tmp_path / "repo"
    art_dir = fake_repo / "src/supy/data_model/forcing/artefacts"
    art_dir.mkdir(parents=True)
    src_cat = (
        PROJECT_ROOT / "src/supy/data_model/forcing/artefacts/2.1.0.json"
    ).read_bytes()
    for version in ("2.1.0", "2.2.0-dev.1", "2.2.0-dev.2", "2.2.0", "2.3.0-dev.1"):
        (art_dir / f"{version}.json").write_bytes(src_cat)
    snap_root = fake_repo / "src/supy/data_model/contract_artefacts/forcing"
    write_forcing_published_snapshot("2.1.0", fake_repo)

    digest = write_forcing_published_snapshot("2.2.0-dev.1", fake_repo)
    dev_dir = snap_root / "2.2.0-dev.1"
    original = {p.name: p.read_bytes() for p in dev_dir.iterdir()}
    (dev_dir / "catalogue.schema.json").write_bytes(b"{}\n")
    (dev_dir / "stray.json").write_bytes(b"{}\n")
    assert write_forcing_published_snapshot("2.2.0-dev.1", fake_repo) == digest
    assert {p.name: p.read_bytes() for p in dev_dir.iterdir()} == original

    write_forcing_published_snapshot("2.2.0-dev.2", fake_repo)
    assert sorted(p.name for p in snap_root.iterdir()) == ["2.1.0", "2.2.0-dev.2"]

    # A development snapshot for another target is left in place while 2.2.0
    # is frozen; only the one targeting 2.2.0 goes.
    other_dev = snap_root / "2.3.0-dev.1"
    other_dev.mkdir()
    (other_dev / "manifest.json").write_bytes(b"{}\n")
    write_forcing_published_snapshot("2.2.0", fake_repo)
    assert sorted(p.name for p in snap_root.iterdir()) == [
        "2.1.0",
        "2.2.0",
        "2.3.0-dev.1",
    ]

    with pytest.raises(ContractError, match="invalid SemVer"):
        write_forcing_published_snapshot("2.2.0-rc.1", fake_repo)


def test_development_version_is_reported_but_never_published(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Show a development version in info; publish only frozen releases."""
    released_output = _expected_frozen_versions(OUTPUT_VERSIONS)
    last_frozen_output = next(reversed(released_output))
    released_forcing = _expected_frozen_versions(FORCING_VERSIONS)
    last_frozen_forcing = next(reversed(released_forcing))
    released_forcing_digests = _expected_frozen_versions(
        FORCING_PUBLISHED_MANIFEST_DIGESTS
    )

    dev_version = "9.0.0-dev.1"
    monkeypatch.setattr(
        contracts_mod, "OUTPUT_VERSIONS", {**released_output, dev_version: _DEV_DIGEST}
    )
    monkeypatch.setattr(contracts_mod, "CURRENT_OUTPUT_VERSION", dev_version)
    forcing_dev = "9.0.0-dev.4"
    monkeypatch.setattr(
        contracts_mod,
        "FORCING_VERSIONS",
        {**released_forcing, forcing_dev: _DEV_DIGEST},
    )
    monkeypatch.setattr(
        contracts_mod,
        "FORCING_PUBLISHED_MANIFEST_DIGESTS",
        {**released_forcing_digests, forcing_dev: _DEV_DIGEST},
    )
    monkeypatch.setattr(contracts_mod, "CURRENT_FORCING_VERSION", forcing_dev)

    assert contracts_mod.is_development_contract_version(dev_version)
    assert not contracts_mod.is_development_contract_version(last_frozen_output)
    assert contracts_mod.get_current_contract_version("output") == dev_version
    assert contracts_mod.get_published_contract_version("output") == last_frozen_output
    assert dev_version not in contracts_mod.get_released_contract_versions("output")

    info = contracts_mod.get_contract_info("output")["interfaces"]["output"]
    assert info["current_version"] == dev_version
    assert info["published_version"] == last_frozen_output
    dev_entry = info["versions"][-1]
    assert dev_entry["version"] == dev_version
    assert dev_entry["development"] is True
    assert dev_entry["is_current"] is True
    assert dev_entry["urls"] == {}
    assert all(not entry["development"] for entry in info["versions"][:-1])

    root = tmp_path / "contracts"
    publish_contracts_site(root, base_url="https://suews.io", validate=True)
    output_index = json.loads((root / "output/index.json").read_text(encoding="ascii"))
    assert output_index["current_version"] == last_frozen_output
    assert [entry["version"] for entry in output_index["versions"]] == list(
        released_output
    )
    assert not (root / "output" / dev_version).exists()
    assert not (root / "forcing" / forcing_dev).exists()
    root_index = json.loads((root / "index.json").read_text(encoding="ascii"))
    assert root_index["interfaces"]["forcing"]["current_version"] == last_frozen_forcing
    assert root_index["interfaces"]["output"]["current_version"] == last_frozen_output
    assert (root / "output/latest/manifest.json").read_bytes() == (
        root / "output" / last_frozen_output / "manifest.json"
    ).read_bytes()
    validate_published_contracts(root, base_url="https://suews.io")

    result = CliRunner().invoke(cli, ["contracts", "info", "output"])
    assert result.exit_code == 0, result.output
    assert f"latest published release: {last_frozen_output}" in result.output
    assert f"{dev_version}  {_DEV_DIGEST}  (development, not published)" in (
        result.output
    )


def test_unreleased_versions_carry_no_first_release(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """With no release naming a contract version, every published version says so."""
    monkeypatch.setattr(contracts_mod, "list_model_versions", lambda: [])
    root = tmp_path / "contracts"
    publish_contracts_site(root, base_url="https://suews.io", validate=True)
    root_index = json.loads((root / "index.json").read_text(encoding="ascii"))
    assert root_index["releases"] == []
    for iface in ("forcing", "output"):
        iface_index = json.loads(
            (root / iface / "index.json").read_text(encoding="ascii")
        )
        assert {entry["first_release"] for entry in iface_index["versions"]} == {None}
    root_html = (root / "index.html").read_text(encoding="ascii")
    assert "No formal SuPy release has shipped the data contracts yet" in root_html

    result = CliRunner().invoke(cli, ["contracts", "info"])
    assert result.exit_code == 0, result.output
    assert "No formal SuPy release has shipped the contracts yet." in result.output


def test_release_map_is_published_and_validated(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A registry release naming its contract versions reaches the index, HTML and info."""
    forcing = contracts_mod.get_published_contract_version("forcing")
    output = contracts_mod.get_published_contract_version("output")
    release = dataclasses.replace(
        list_model_versions()[0],
        tag="2099.1.1",
        released="2099-01-01",
        forcing_contract_version=forcing,
        output_contract_version=output,
    )
    monkeypatch.setattr(contracts_mod, "list_model_versions", lambda: [release])
    expected = [
        {
            "supy_release": "2099.1.1",
            "released": "2099-01-01",
            "forcing": forcing,
            "output": output,
        }
    ]

    root = tmp_path / "contracts"
    publish_contracts_site(root, base_url="https://suews.io", validate=True)
    root_index = json.loads((root / "index.json").read_text(encoding="ascii"))
    assert root_index["releases"] == expected
    output_index = json.loads((root / "output/index.json").read_text(encoding="ascii"))
    first = {
        entry["version"]: entry["first_release"] for entry in output_index["versions"]
    }
    assert {ver: rel for ver, rel in first.items() if rel is not None} == {
        output: "2099.1.1"
    }
    assert "<code>2099.1.1</code>" in (root / "output/index.html").read_text(
        encoding="ascii"
    )
    assert "SuPy <code>2099.1.1</code>" in (root / "index.html").read_text(
        encoding="ascii"
    )

    info = contracts_mod.get_contract_info()
    assert info["releases"] == expected
    forcing_entries = info["interfaces"]["forcing"]["versions"]
    assert {e["version"]: e["first_release"] for e in forcing_entries}[forcing] == (
        "2099.1.1"
    )
    result = CliRunner().invoke(cli, ["contracts", "info", "output"])
    assert result.exit_code == 0, result.output
    assert f"2099.1.1 (2099-01-01): forcing {forcing}, output {output}" in (
        result.output
    )
    assert "(first released in 2099.1.1)" in result.output

    # A published index whose release map disagrees with the registry fails.
    for path, mutate, message in (
        (
            root / "index.json",
            lambda data: data.update(releases=[]),
            "index.json: releases expected",
        ),
        (
            root / "output/index.json",
            lambda data: next(
                entry for entry in data["versions"] if entry["version"] == output
            ).update(first_release=None),
            f"output/index.json[{output}]: first_release expected",
        ),
    ):
        original = path.read_bytes()
        data = json.loads(original)
        mutate(data)
        path.write_bytes(canonical_json_bytes(data))
        with pytest.raises(ContractPublicationError, match=re.escape(message)):
            validate_published_contracts(root, base_url="https://suews.io")
        path.write_bytes(original)
    validate_published_contracts(root, base_url="https://suews.io")


def test_standalone_script_reads_the_checkout_registry(tmp_path: Path) -> None:
    """The standalone publisher's release map comes from the checkout, not installed SuPy."""
    checkout = tmp_path / "checkout"
    shutil.copytree(
        PROJECT_ROOT / "src/supy/data_model",
        checkout / "src/supy/data_model",
        ignore=shutil.ignore_patterns("__pycache__"),
    )
    shutil.copytree(
        PROJECT_ROOT / "src/supy/_model_registry",
        checkout / "src/supy/_model_registry",
        ignore=shutil.ignore_patterns("__pycache__"),
    )
    (checkout / "scripts/suews").mkdir(parents=True)
    shutil.copy2(SCRIPT_PATH, checkout / "scripts/suews/publish_contracts.py")
    forcing = contracts_mod.get_published_contract_version("forcing")
    output = contracts_mod.get_published_contract_version("output")
    registry = checkout / "src/supy/_model_registry/registry.yaml"
    registry.write_text(
        registry.read_text(encoding="utf-8").replace(
            "versions:\n",
            "versions:\n"
            '  - tag: "2099.1.1"\n'
            '    released: "2099-01-01"\n'
            "    schema_version: null\n"
            '    physics_era: "rust-bridge"\n'
            '    install_method: "pip"\n'
            '    reproducibility: "pip-installable"\n'
            "    reference_source: null\n"
            "    version_history_anchor: null\n"
            f'    forcing_contract_version: "{forcing}"\n'
            f'    output_contract_version: "{output}"\n',
            1,
        ),
        encoding="utf-8",
    )

    out_dir = tmp_path / "site"
    build = subprocess.run(
        [
            sys.executable,
            str(checkout / "scripts/suews/publish_contracts.py"),
            "--output-dir",
            str(out_dir),
            "--base-url",
            "https://suews.io",
            "--json",
        ],
        capture_output=True,
        text=True,
        check=False,
    )
    assert build.returncode == 0, build.stdout + build.stderr
    root_index = json.loads((out_dir / "index.json").read_text(encoding="ascii"))
    assert [rel["supy_release"] for rel in root_index["releases"]] == ["2099.1.1"]
    # The installed SuPy's registry, read in this process, has no such release.
    assert "2099.1.1" not in {
        rel["supy_release"] for rel in contracts_mod.get_contract_releases()
    }
