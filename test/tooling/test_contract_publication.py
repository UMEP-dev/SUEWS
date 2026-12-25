"""Publish the forcing and output contracts as a site, and check such a site.

``supy.data_model.contracts`` writes and checks the site;
``scripts/suews/publish_contracts.py`` is its command line. A fault that the
check must find has a row in ``WRONG_SITES``, a folder that must not be replaced
one in ``NOT_OURS``, an earlier site that cannot be used one in
``BROKEN_SOURCES``, and a release that cannot be carried forward one in
``BROKEN_RELEASES``.
"""

from __future__ import annotations

from collections.abc import Callable, Iterable, Iterator
import dataclasses
import hashlib
import importlib.util
import json
from pathlib import Path
import re
import shutil
import subprocess
import sys
from types import ModuleType
from typing import Any
from unittest import mock

from click.testing import CliRunner
from jsonschema import Draft202012Validator
import pytest

from supy.cmd.suews_cli import cli
from supy.data_model import contracts
from supy.data_model.contracts import (
    FORCING_PUBLISHED_MANIFEST_DIGESTS,
    ContractError,
    ContractPublicationError,
    canonical_json_bytes,
    export_contract,
    load_contract_bundle_bytes,
    publish_contracts_site,
    sha256_digest,
    validate_published_contracts,
    write_forcing_published_snapshot,
)
from supy.data_model.forcing.version import CURRENT_FORCING_VERSION, FORCING_VERSIONS
from supy.data_model.output.version import OUTPUT_VERSIONS

pytestmark = [
    pytest.mark.tooling,
    pytest.mark.os_compat,
    pytest.mark.contract("C-SCHEMA", "C-TOOLING"),
]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
DATA_MODEL = PROJECT_ROOT / "src/supy/data_model"
SNAPSHOTS = "src/supy/data_model/contract_artefacts"
BASE_URL = "https://suews.io"
SCRIPT = "scripts/suews/publish_contracts.py"

# The frozen releases of each interface, sorted out without the code under test.
FROZEN = {
    interface: {
        version: digest for version, digest in versions.items() if "-" not in version
    }
    for interface, versions in (
        ("forcing", FORCING_VERSIONS),
        ("output", OUTPUT_VERSIONS),
    )
}
LATEST = {interface: list(versions)[-1] for interface, versions in FROZEN.items()}

# The files of a release, by the name that the indexes give them.
FILES = {
    "catalogue": "catalogue.json",
    "schema": "catalogue.schema.json",
    "manifest": "manifest.json",
}

# A forcing release that is no longer packaged. It lies between two that are, so that
# a loop has to look at more than its first or last release to find a fault in it.
EARLIER = "1.1.5"

# The formal SuPy release of these tests: it ships the last version of each interface.
SHIPPED = {
    "supy_release": "2099.1.1",
    "released": "2099-01-01",
    "forcing": LATEST["forcing"],
    "output": LATEST["output"],
}


def _tree(root: Path) -> dict[str, bytes]:
    return {
        path.relative_to(root).as_posix(): path.read_bytes()
        for path in sorted(root.rglob("*"))
        if path.is_file()
    }


def _write(folder: Path, files: dict[str, bytes]) -> None:
    folder.mkdir(parents=True, exist_ok=True)
    for name, content in files.items():
        (folder / name).write_bytes(content)


def _edit(path: Path, change: Callable[[Any], object]) -> None:
    """Change what a JSON file holds."""
    data = json.loads(path.read_bytes())
    change(data)
    path.write_bytes(canonical_json_bytes(data))


def _bundle(
    interface: str, version: str, catalogue: bytes, schema: bytes
) -> dict[str, bytes]:
    """Return the three files of a release, with a manifest that fits the others."""
    files = {"catalogue.json": catalogue, "catalogue.schema.json": schema}
    manifest = {
        "files": {name: sha256_digest(content) for name, content in files.items()},
        "interface": interface,
        "version": version,
    }
    return files | {"manifest.json": canonical_json_bytes(manifest)}


def _paths(folder: str) -> dict[str, str]:
    return {artefact: f"{folder}/{name}" for artefact, name in FILES.items()}


def _digests(folder: Path) -> dict[str, str]:
    return {
        name: f"sha256:{hashlib.sha256((folder / name).read_bytes()).hexdigest()}"
        for name in FILES.values()
    }


def _expected_indexes(
    site: Path, base_url: str = BASE_URL, shipped: dict[str, str] | None = SHIPPED
) -> dict[str, Any]:
    """Return what the three indexes must say about the releases in a site.

    Everything in them is written down here; the code under test has no part in it.
    """
    address = f"{base_url}/contracts"
    indexes, entries = {}, {}
    for interface, packaged in FROZEN.items():
        last = LATEST[interface]
        versions = sorted(
            {path.name for path in (site / interface).iterdir() if path.is_dir()}
            - {"latest"},
            key=lambda version: [int(number) for number in version.split(".")],
        )
        digests = {
            version: _digests(site / interface / version) for version in versions
        }
        pinned = "catalogue.json" if interface == "forcing" else "manifest.json"
        first = {last: shipped["supy_release"]} if shipped else {}
        indexes[f"{interface}/index.json"] = {
            "interface": interface,
            "base_url": base_url,
            "current_version": last,
            "version_count": len(versions),
            "latest": {
                "version": last,
                "digests": digests[last],
                "paths": _paths("latest"),
                "urls": _paths(f"{address}/{interface}/latest"),
            },
            "versions": [
                {
                    "version": version,
                    "is_current": version == last,
                    "preserved": version not in packaged,
                    "first_release": first.get(version),
                    "contract_digest": digests[version][pinned],
                    "manifest_digest": digests[version]["manifest.json"],
                    "digests": digests[version],
                    "paths": _paths(version),
                    "urls": _paths(f"{address}/{interface}/{version}"),
                }
                for version in versions
            ],
        }
        entries[interface] = {
            "interface": interface,
            "current_version": last,
            "version_count": len(versions),
            "versions": versions,
            "index_path": f"{interface}/index.json",
            "index_url": f"{address}/{interface}/index.json",
            "html_path": f"{interface}/index.html",
            "html_url": f"{address}/{interface}/index.html",
            "latest_paths": _paths(f"{interface}/latest"),
            "latest_urls": _paths(f"{address}/{interface}/latest"),
        }
    root = {
        "base_url": base_url,
        "contracts_url": f"{address}/",
        "releases": [shipped] if shipped else [],
        "interfaces": entries,
    }
    return {"index.json": root, **indexes}


def _indexes(site: Path) -> dict[str, Any]:
    names = ("index.json", *(f"{interface}/index.json" for interface in FROZEN))
    return {name: json.loads((site / name).read_bytes()) for name in names}


def _write_indexes(site: Path, indexes: dict[str, Any]) -> None:
    for name, index in indexes.items():
        (site / name).write_bytes(canonical_json_bytes(index))


def _add_release(
    site: Path,
    version: str,
    *,
    catalogue: bytes | None = None,
    schema: bytes | None = None,
) -> None:
    """Give a site one more forcing release, listed in both indexes.

    Without files of its own it holds those of release 1.0.0.
    """
    first = _tree(site / "forcing/1.0.0")
    files = _bundle(
        "forcing",
        version,
        first["catalogue.json"] if catalogue is None else catalogue,
        first["catalogue.schema.json"] if schema is None else schema,
    )
    _write(site / "forcing" / version, files)
    _write_indexes(site, _expected_indexes(site))


@pytest.fixture(scope="module", autouse=True)
def formal_release() -> Iterator[None]:
    """Let the model registry hold one formal release, the one of ``SHIPPED``."""
    release = dataclasses.replace(
        contracts.list_model_versions()[0],
        tag=SHIPPED["supy_release"],
        released=SHIPPED["released"],
        forcing_contract_version=SHIPPED["forcing"],
        output_contract_version=SHIPPED["output"],
    )
    with pytest.MonkeyPatch.context() as patch:
        patch.setattr(contracts, "list_model_versions", lambda: [release])
        yield


@pytest.fixture(scope="module")
def baseline(tmp_path_factory: pytest.TempPathFactory) -> Iterator[Path]:
    """Return the site of this checkout, published once: read it, never change it."""
    root = tmp_path_factory.mktemp("baseline") / "contracts"
    report = publish_contracts_site(root, base_url=BASE_URL)
    assert report["validated"] is True
    before = _tree(root)
    yield root
    assert _tree(root) == before, "a test changed the shared site"


@pytest.fixture
def site(baseline: Path, tmp_path: Path) -> Path:
    """Return a copy of the published site for one test."""
    return Path(shutil.copytree(baseline, tmp_path / "contracts"))


# ---------------------------------------------------------------------------
# The packaged releases
# ---------------------------------------------------------------------------


def test_forcing_releases_keep_the_schema_of_their_time(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """Each is pinned; only the current one has the schema that the code gives now."""
    assert set(FORCING_PUBLISHED_MANIFEST_DIGESTS) == set(FORCING_VERSIONS)
    schemas = {
        version: load_contract_bundle_bytes("forcing", version)[1][
            "catalogue.schema.json"
        ]
        for version in FORCING_VERSIONS
    }
    assert b"supported_timestamp_references" not in schemas["1.0.0"]
    assert b"supported_timestamp_references" in schemas["1.1.0"]
    assert b"declared_rate_unit" not in schemas["1.1.0"]
    assert schemas[CURRENT_FORCING_VERSION] == canonical_json_bytes(
        contracts.forcing_contract_json_schema()
    )

    monkeypatch.setattr(contracts, "forcing_contract_json_schema", dict)
    _, bundle = load_contract_bundle_bytes("forcing", "1.0.0")
    assert bundle["catalogue.schema.json"] == schemas["1.0.0"]


def test_a_changed_package_file_is_not_handed_out(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Not by the loader, not by either form of the export, not by the command."""
    package = tmp_path / "output"
    release = package / "artefacts/2.1.0"
    shutil.copytree(DATA_MODEL / "output/artefacts/2.1.0", release)
    with (release / "catalogue.json").open("ab") as file:
        file.write(b" ")
    monkeypatch.setattr(contracts, "_resource_root", lambda _interface: package)

    with pytest.raises(ContractError, match="file digests do not match"):
        load_contract_bundle_bytes("output", "2.1.0")
    target = tmp_path / "export"
    for artefact in ("catalogue", "bundle"):
        with pytest.raises(ContractError, match="file digests do not match"):
            export_contract("output", target, version="2.1.0", artefact=artefact)
    assert not target.exists()
    result = CliRunner().invoke(
        cli, ["contracts", "export", "output", "--version", "2.1.0", "--format", "json"]
    )
    assert result.exit_code == 1
    assert json.loads(result.output)["status"] == "error"


def test_a_package_release_changed_with_its_manifest_is_refused(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The manifest digest is pinned, and the catalogue must fit its schema."""
    catalogue = (DATA_MODEL / "forcing/artefacts/1.0.0.json").read_bytes()
    _write(tmp_path / "forcing/1.0.0", _bundle("forcing", "1.0.0", catalogue, b"{}\n"))
    monkeypatch.setattr(contracts, "_contract_artefacts_root", lambda: tmp_path)
    with pytest.raises(ContractError, match="does not match pinned digest"):
        load_contract_bundle_bytes("forcing", "1.0.0")

    schema = DATA_MODEL / "output/artefacts/1.0.0/catalogue.schema.json"
    files = _bundle("output", "1.0.0", b'{"not": "a catalogue"}\n', schema.read_bytes())
    _write(tmp_path / "artefacts/1.0.0", files)
    monkeypatch.setattr(contracts, "_resource_root", lambda _interface: tmp_path)
    monkeypatch.setitem(
        contracts.OUTPUT_VERSIONS, "1.0.0", sha256_digest(files["manifest.json"])
    )
    with pytest.raises(ContractError, match="fails schema validation"):
        load_contract_bundle_bytes("output", "1.0.0")


@pytest.fixture
def snapshots(tmp_path: Path) -> Path:
    """Return the snapshot folder of a checkout with catalogues for five versions."""
    catalogues = tmp_path / "src/supy/data_model/forcing/artefacts"
    catalogue = (DATA_MODEL / "forcing/artefacts/2.1.0.json").read_bytes()
    versions = ("2.1.0", "2.2.0-dev.1", "2.2.0-dev.2", "2.2.0", "2.3.0-dev.1")
    _write(catalogues, {f"{version}.json": catalogue for version in versions})
    return tmp_path / SNAPSHOTS / "forcing"


def test_a_snapshot_of_a_frozen_release_is_written_once(
    tmp_path: Path, snapshots: Path
) -> None:
    """Writing it again changes nothing, and a different or partial one is refused."""
    digest = write_forcing_published_snapshot("2.2.0", tmp_path)
    written = _tree(snapshots / "2.2.0")
    assert set(written) == {"catalogue.schema.json", "manifest.json"}
    assert digest == sha256_digest(written["manifest.json"])
    assert write_forcing_published_snapshot("2.2.0", tmp_path) == digest

    (snapshots / "2.2.0/catalogue.schema.json").write_bytes(b"{}\n")
    with pytest.raises(ContractPublicationError, match="refusing to overwrite"):
        write_forcing_published_snapshot("2.2.0", tmp_path)
    _write(snapshots / "2.2.0", written)
    (snapshots / "2.2.0/manifest.json").unlink()
    with pytest.raises(ContractPublicationError, match="refusing to overwrite"):
        write_forcing_published_snapshot("2.2.0", tmp_path)

    with pytest.raises(ContractError, match="invalid SemVer"):
        write_forcing_published_snapshot("2.2.0-rc.1", tmp_path)


def test_a_development_snapshot_is_replaced(tmp_path: Path, snapshots: Path) -> None:
    """By its own next state, by the next development version, and by its release."""
    write_forcing_published_snapshot("2.1.0", tmp_path)
    digest = write_forcing_published_snapshot("2.2.0-dev.1", tmp_path)
    written = _tree(snapshots / "2.2.0-dev.1")
    _write(
        snapshots / "2.2.0-dev.1",
        {"catalogue.schema.json": b"{}\n", "stray.json": b"{}\n"},
    )
    assert write_forcing_published_snapshot("2.2.0-dev.1", tmp_path) == digest
    assert _tree(snapshots / "2.2.0-dev.1") == written

    write_forcing_published_snapshot("2.2.0-dev.2", tmp_path)
    assert {path.name for path in snapshots.iterdir()} == {"2.1.0", "2.2.0-dev.2"}

    # A release leaves the development version of another release alone.
    _write(snapshots / "2.3.0-dev.1", {"manifest.json": b"{}\n"})
    write_forcing_published_snapshot("2.2.0", tmp_path)
    assert {path.name for path in snapshots.iterdir()} == {
        "2.1.0",
        "2.2.0",
        "2.3.0-dev.1",
    }


def test_a_checkout_keeps_the_line_ends_of_the_snapshots() -> None:
    """Their digests are pinned, so git must not change a byte."""
    rules = (PROJECT_ROOT / ".gitattributes").read_text(encoding="utf-8")
    assert f"{SNAPSHOTS}/** text eol=lf" in rules.splitlines()

    # A later rule may take this one back. Git does not answer in a container
    # where the checkout belongs to another user.
    name = f"{SNAPSHOTS}/forcing/1.0.0/manifest.json"
    asked = subprocess.run(
        ["git", "-C", str(PROJECT_ROOT), "check-attr", "text", "eol", "--", name],
        capture_output=True,
        text=True,
        check=False,
    )
    if asked.returncode == 0:
        assert asked.stdout.splitlines() == [f"{name}: text: set", f"{name}: eol: lf"]


# ---------------------------------------------------------------------------
# The published site
# ---------------------------------------------------------------------------


def test_the_site_holds_every_frozen_release(baseline: Path, tmp_path: Path) -> None:
    """Each as it is packaged, the last one also as ``latest``; twice the same bytes."""
    for interface, versions in FROZEN.items():
        assert contracts.get_released_contract_versions(interface) == versions
        assert contracts.get_published_contract_version(interface) == LATEST[interface]
        folder = baseline / interface
        assert {path.name for path in folder.iterdir()} == {
            *versions,
            "latest",
            "index.html",
            "index.json",
        }
        pinned = "catalogue.json" if interface == "forcing" else "manifest.json"
        for version, digest in versions.items():
            files = _tree(folder / version)
            assert set(files) == set(FILES.values())
            assert sha256_digest(files[pinned]) == digest
            schema = json.loads(files["catalogue.schema.json"])
            Draft202012Validator.check_schema(schema)
            Draft202012Validator(schema).validate(json.loads(files["catalogue.json"]))
        assert _tree(folder / "latest") == _tree(folder / LATEST[interface])
    assert _indexes(baseline) == _expected_indexes(baseline)

    again = tmp_path / "again"
    publish_contracts_site(again, preserve_from=baseline)
    assert _tree(again) == _tree(baseline)


def test_releases_that_are_no_longer_packaged_are_carried_forward(
    baseline: Path, site: Path, tmp_path: Path
) -> None:
    """From the folder that is published into, and from an earlier site."""
    earlier = Path(shutil.copytree(baseline, tmp_path / "earlier"))
    files = {}
    for version, holder in (("0.8.0", site), ("0.9.0", earlier), ("0.10.0", earlier)):
        _add_release(holder, version)
        files[version] = _tree(holder / "forcing" / version)
    base_url = f"{BASE_URL}/preview/pr-7"
    report = publish_contracts_site(
        site / ".." / "contracts", base_url=base_url, preserve_from=earlier
    )
    assert report["output_dir"] == str(site.resolve())
    forcing = report["interfaces"]["forcing"]
    assert forcing["preserved_versions"] == list(files)
    assert forcing["versions"] == [*files, *FROZEN["forcing"]]
    assert {version: _tree(site / "forcing" / version) for version in files} == files
    assert _indexes(site) == _expected_indexes(site, base_url)

    published = _tree(site)
    publish_contracts_site(site, base_url=base_url)
    assert _tree(site) == published


def test_publishing_fails_when_the_written_site_is_wrong(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The check at the end reads the written files, and its errors stop the run."""
    check = mock.Mock(wraps=contracts.validate_published_contracts)
    monkeypatch.setattr(contracts, "validate_published_contracts", check)
    monkeypatch.setattr(
        contracts, "_render_root_index_html", lambda _index: "<html></html>\n"
    )
    target = tmp_path / "contracts"
    with pytest.raises(ContractPublicationError, match=r"index\.html: missing") as err:
        publish_contracts_site(target, base_url=BASE_URL)
    assert str(err.value).endswith(
        f"The files are in {target.resolve()}: delete or restore that directory before "
        "publishing again"
    )
    assert check.mock_calls == [mock.call(target.resolve(), base_url=BASE_URL)]


def _info_of_output() -> str:
    result = CliRunner().invoke(cli, ["contracts", "info", "output"])
    assert result.exit_code == 0, result.output
    return result.output


def test_a_development_version_is_shown_but_not_published(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The site ends with the last frozen release of each interface."""
    digest = f"sha256:{'d' * 64}"
    current = {"forcing": "8.0.0-dev.4", "output": "9.0.0-dev.1"}
    for interface, version in current.items():
        name = interface.upper()
        monkeypatch.setattr(
            contracts, f"{name}_VERSIONS", {**FROZEN[interface], version: digest}
        )
        monkeypatch.setattr(contracts, f"CURRENT_{name}_VERSION", version)

    target = tmp_path / "contracts"
    publish_contracts_site(target, base_url=BASE_URL)
    for interface, versions in FROZEN.items():
        assert contracts.get_current_contract_version(interface) == current[interface]
        index = json.loads((target / interface / "index.json").read_bytes())
        assert index["current_version"] == LATEST[interface]
        assert [entry["version"] for entry in index["versions"]] == list(versions)
        assert not (target / interface / current[interface]).exists()

    info = contracts.get_contract_info("output")["interfaces"]["output"]
    assert info["current_version"] == version == current["output"]
    assert info["published_version"] == LATEST["output"]
    *frozen, last = info["versions"]
    assert not any(entry["development"] for entry in frozen)
    assert last["version"] == version
    assert last["development"] is last["is_current"] is True
    assert last["urls"] == {}
    shown = _info_of_output()
    assert f"latest published release: {LATEST['output']}" in shown
    assert f"{version}  {digest}  (development, not published)" in shown


def _first_releases() -> dict[str, dict[str, str]]:
    """Return which release first shipped which version, as the info has it."""
    return {
        interface: {
            entry["version"]: entry["first_release"]
            for entry in info["versions"]
            if entry["first_release"] is not None
        }
        for interface, info in contracts.get_contract_info()["interfaces"].items()
    }


def test_the_release_that_first_ships_a_version_is_named(baseline: Path) -> None:
    """On the pages and in the info, as in the indexes."""
    tag = SHIPPED["supy_release"]
    for page, text in (
        ("index.html", f"SuPy <code>{tag}</code>"),
        ("forcing/index.html", f"<code>{tag}</code>"),
        ("output/index.html", f"<code>{tag}</code>"),
    ):
        assert (baseline / page).read_text(encoding="ascii").count(text) == 1
    assert contracts.get_contract_info()["releases"] == [SHIPPED]
    assert _first_releases() == {name: {last: tag} for name, last in LATEST.items()}
    info = _info_of_output()
    assert (
        f"{tag} (2099-01-01): forcing {LATEST['forcing']}, output {LATEST['output']}"
    ) in info
    assert f"(first released in {tag})" in info


def test_without_a_formal_release_none_is_named(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setattr(contracts, "list_model_versions", list)
    site = tmp_path / "contracts"
    publish_contracts_site(site, base_url=BASE_URL)
    assert _indexes(site) == _expected_indexes(site, shipped=None)
    assert "No formal SuPy release has shipped the data contracts yet" in (
        site / "index.html"
    ).read_text(encoding="ascii")
    assert _first_releases() == {name: {} for name in FROZEN}
    assert "No formal SuPy release has shipped the contracts yet." in _info_of_output()


# ---------------------------------------------------------------------------
# The check of a site
# ---------------------------------------------------------------------------


def _faults(site: Path) -> list[str]:
    """Return what the check says about a site, one text for each fault."""
    try:
        validate_published_contracts(site, base_url=BASE_URL)
    except ContractPublicationError as err:
        heading, *faults = str(err).split("\n- ")
        count = len(faults)
        assert heading == f"Contract site validation failed with {count} error(s):"
        return faults
    return []


def _unnamed(faults: list[str], expected: Iterable[str]) -> list[str]:
    """Return the expected beginnings that no fault has."""
    return [text for text in expected if not any(f.startswith(text) for f in faults)]


def _fields(indexes: dict[str, Any]) -> Iterator[tuple[str, dict[str, Any], str]]:
    """Yield each field of the indexes: its name, its holder and its key.

    Not the few by which the check finds the others: those have rows in
    ``WRONG_SITES``.
    """
    root = indexes["index.json"]
    parts = [("index.json", root, {"base_url", "interfaces"})]
    for interface, entry in root["interfaces"].items():
        name = f"{interface}/index.json"
        index = indexes[name]
        parts += [
            (f"index.json[{interface}]", entry, set()),
            (name, index, {"latest", "versions"}),
            (f"{name}.latest", index["latest"], set()),
        ]
        for release in index["versions"]:
            parts.append((f"{name}[{release['version']}]", release, {"version"}))
    for part, holder, left_out in parts:
        for key in sorted(set(holder) - left_out):
            yield f"{part}.{key}", holder, key


def _about(field: str) -> str:
    """Return a pattern for a fault of a field; some have a colon in place of a dot."""
    return re.escape(field).replace(r"\.", r"(\.|: )") + "(: | )"


LEFT_OUT = object()


def _entry(number: int) -> Callable[[Any], Any]:
    """Give a mapping one wrong entry; any other value stays as it is."""

    def change(value: Any) -> Any:
        if not isinstance(value, dict):
            return value
        return value | {list(value)[number]: "another"}

    return change


# How the fields of the indexes can be wrong -> what becomes of their values.
WRONG_VALUES: dict[str, Callable[[Any], Any]] = {
    "another value": lambda _: "another",
    "null": lambda _: None,
    "left out": lambda _: LEFT_OUT,
    "another catalogue": _entry(0),
    "another schema": _entry(1),
    "another manifest": _entry(2),
    "an entry too many": lambda value: (
        value | {"more": "another"} if isinstance(value, dict) else value
    ),
}


@pytest.mark.parametrize("change", WRONG_VALUES.values(), ids=list(WRONG_VALUES))
def test_each_field_of_the_indexes_is_checked(
    site: Path, change: Callable[[Any], Any]
) -> None:
    """All of them are wrong at once, and the check names each with its release."""
    indexes = _expected_indexes(site)
    wrong = []
    for field, holder, key in _fields(indexes):
        value = holder.pop(key)
        new = change(value)
        if new is not LEFT_OUT:
            holder[key] = new
        if new != value:
            wrong.append(field)
    _write_indexes(site, indexes)
    faults = _faults(site)
    assert wrong
    assert not [
        field
        for field in wrong
        if not any(re.match(_about(field), fault) for fault in faults)
    ]


def test_each_link_between_the_pages_is_needed(site: Path) -> None:
    """The start page and the page of each interface lead to every file."""
    expected = {"index.html": {"index.json"}}
    for interface, versions in FROZEN.items():
        pages = {"index.html", "index.json"}
        latest = {f"latest/{name}" for name in FILES.values()}
        expected["index.html"] |= {f"{interface}/{name}" for name in pages | latest}
        expected[f"{interface}/index.html"] = {
            "../index.html",
            "index.json",
            *latest,
            *(f"{version}/{name}" for version in versions for name in FILES.values()),
        }
    for page, links in expected.items():
        text = (site / page).read_text(encoding="ascii")
        assert set(re.findall(r'href="(?!https://)([^"]+)"', text)) == links
        text = re.sub(r'href="[^"]+"', 'href="#"', text)
        (site / page).write_text(text, encoding="ascii")
    start = expected.pop("index.html")
    assert sorted(_faults(site)) == sorted(
        [f"index.html: missing required discovery link {link!r}" for link in start]
        + [
            f"{page}: missing link to {link}"
            for page in expected
            for link in expected[page]
        ]
    )


@pytest.mark.parametrize("name", FILES.values())
def test_each_file_of_a_release_is_needed(site: Path, name: str) -> None:
    """One byte more is a fault, and so is a file that is missing."""
    releases = [
        f"{interface}/{version}"
        for interface, versions in FROZEN.items()
        for version in versions
    ]
    latest = [f"{interface}/latest" for interface in LATEST]

    def lengthen(folders: list[str]) -> None:
        for folder in folders:
            with (site / folder / name).open("ab") as file:
                file.write(b"\n")

    lengthen(latest)
    assert not _unnamed(
        _faults(site),
        [
            f"{interface}/latest/{name}: bytes differ from {interface}/{last}/{name}"
            for interface, last in LATEST.items()
        ],
    )
    lengthen(releases)
    assert not _unnamed(
        _faults(site), [f"{folder}/manifest.json: " for folder in releases]
    )
    for folder in (*releases, *latest):
        (site / folder / name).unlink()
    assert not _unnamed(
        _faults(site),
        [
            f"{folder}: directory must contain exactly"
            for folder in (*releases, *latest)
        ],
    )


def test_each_page_and_index_is_needed(site: Path) -> None:
    names = [
        f"{folder}index.{kind}"
        for folder in ("", "forcing/", "output/")
        for kind in ("html", "json")
    ]
    for name in names:
        (site / name).unlink()
    names.remove("index.html")
    expected = ["missing top-level index.html", *(f"{name}: missing" for name in names)]
    assert not _unnamed(_faults(site), expected)


def _add_link(site: Path, target: str) -> None:
    page = site / "index.html"
    text = page.read_text(encoding="ascii")
    page.write_text(
        text.replace("</body>", f'<a href="{target}">more</a></body>'), encoding="ascii"
    )


def _schema(**content: object) -> bytes:
    draft = "https://json-schema.org/draft/2020-12/schema"
    return canonical_json_bytes({"$schema": draft, **content})


def _put(name: str, *path: Any, value: Any) -> Callable[[Path], None]:
    """Put a value into an index of a site."""

    def change(index: Any) -> None:
        *parents, key = path
        for parent in parents:
            index = index[parent]
        index[key] = value

    return lambda site: _edit(site / name, change)


# What is wrong -> how it gets into a site, and how the fault begins.
WRONG_SITES: dict[str, tuple[Callable[[Path], object], str]] = {
    "an address that is none": (
        _put("index.json", "base_url", value="another"),
        "index.json: invalid base_url: ",
    ),
    "another address": (
        _put("index.json", "base_url", value="https://example.org"),
        f"index.json: base_url 'https://example.org' does not match '{BASE_URL}'",
    ),
    "no interfaces": (
        _put("index.json", "interfaces", value=None),
        "index.json: 'interfaces' must be a JSON object",
    ),
    "no latest release": (
        _put("output/index.json", "latest", value=None),
        "output/index.json: missing or invalid 'latest' object",
    ),
    "no list of releases": (
        _put("output/index.json", "versions", value=None),
        "output/index.json: 'versions' must be a list",
    ),
    "a release with another number": (
        _put("forcing/index.json", "versions", 1, "version", value="1.0.9"),
        "forcing/index.json: versions list ['1.0.0', '1.0.9', ",
    ),
    "a release listed twice": (
        lambda site: _edit(
            site / "forcing/index.json",
            lambda index: index["versions"].append(index["versions"][1]),
        ),
        "forcing/index.json: duplicate version entry '1.1.0'",
    ),
    "a folder that is no version": (
        lambda site: shutil.copytree(site / "forcing/1.0.0", site / "forcing/01.0.0"),
        "forcing/: unexpected non-SemVer subdirectories: ['01.0.0']",
    ),
    "a link to nothing": (
        lambda site: _add_link(site, "missing/file.json"),
        "index.html href='missing/file.json': target file does not exist: ",
    ),
    "a link out of the site": (
        lambda site: _add_link(site, "../outside.json"),
        "index.html href='../outside.json': path escapes contracts root: ",
    ),
    "a schema changed with its manifest": (
        lambda site: _write(
            site / "forcing/1.1.0",
            _bundle(
                "forcing",
                "1.1.0",
                (site / "forcing/1.1.0/catalogue.json").read_bytes(),
                b"{}\n",
            ),
        ),
        "forcing/1.1.0/manifest.json: digest ",
    ),
    "a catalogue that does not fit its schema": (
        lambda site: _add_release(site, EARLIER, catalogue=b'{"unexpected": 1}\n'),
        f"forcing/{EARLIER}: catalogue fails schema validation: ",
    ),
    "a schema that is none": (
        lambda site: _add_release(site, EARLIER, schema=_schema(type="no such type")),
        f"forcing/{EARLIER}: catalogue fails schema validation: ",
    ),
    "a schema that is a list": (
        lambda site: _add_release(site, EARLIER, schema=b"[1, 2]\n"),
        f"forcing/{EARLIER}/catalogue.schema.json: schema must be a JSON object",
    ),
    # Must be answered without a request to that address.
    "a schema that refers to another address": (
        lambda site: _add_release(
            site, EARLIER, schema=_schema(**{"$ref": "http://127.0.0.1:9/other.json"})
        ),
        f"forcing/{EARLIER}: catalogue fails schema validation: ",
    ),
}


@pytest.mark.parametrize(
    ("spoil", "message"), WRONG_SITES.values(), ids=list(WRONG_SITES)
)
def test_a_wrong_site_is_found(
    site: Path, spoil: Callable[[Path], object], message: str
) -> None:
    """And found again: only a release that passed is not checked a second time."""
    assert not _faults(site)
    spoil(site)
    with mock.patch("urllib.request.urlopen") as request:
        for _ in range(2):
            assert not _unnamed(_faults(site), [message])
    assert not request.called


def test_a_release_that_passed_is_not_checked_again(
    site: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Nor is a schema read again that another release already brought along."""
    compile_schema = contracts._compile_schema_validator
    checked: list[bytes] = []

    def count(schema: bytes) -> Draft202012Validator:
        checked.append(schema)
        return compile_schema(schema)

    contracts._clear_validation_caches()
    assert not _faults(site)
    monkeypatch.setattr(contracts, "_compile_schema_validator", count)
    first = _tree(site / "forcing/1.0.0")
    _add_release(site, EARLIER, catalogue=first["catalogue.json"] + b"\n")
    schemas = compile_schema.cache_info().misses
    for _ in range(2):
        assert not any("schema validation" in fault for fault in _faults(site))
        assert checked == [first["catalogue.schema.json"]]
    assert compile_schema.cache_info().misses == schemas


# ---------------------------------------------------------------------------
# What publishing refuses
# ---------------------------------------------------------------------------


def _another_site(site: Path) -> None:
    shutil.rmtree(site)
    _write(site, {"CNAME": b"suews.io\n", "index.html": b"<html>landing</html>\n"})


def _page_folder(site: Path) -> None:
    (site / "index.html").unlink()
    _write(site / "index.html", {"keep.txt": b"keep\n"})


def _move_out(site: Path, name: str) -> None:
    """Move a part of the site elsewhere and put a symlink in its place."""
    elsewhere = site.parent / "elsewhere"
    (site / name).rename(elsewhere)
    (site / name).symlink_to(elsewhere)


# What is in the folder -> how it gets there, and why the folder is not replaced.
NOT_OURS: dict[str, tuple[Callable[[Path], object], str]] = {
    "another site": (
        _another_site,
        r"containing unrecognised entries: \['CNAME'\]",
    ),
    "a folder in place of a page": (_page_folder, "expected regular file at"),
    "a file more in latest": (
        lambda site: _write(site / "forcing/latest", {"notes.txt": b"keep\n"}),
        r"unrecognised entries inside forcing/latest: \['notes.txt'\]",
    ),
    "a file more in a release": (
        lambda site: _write(site / "output/2.0.0", {"extra.txt": b"keep\n"}),
        r"unrecognised entries inside output/2\.0\.0: \['extra.txt'\]",
    ),
    "a symlink to a file": (
        lambda site: _move_out(site, "forcing/index.json"),
        "refuses symlink inside tree",
    ),
    "a symlink to a folder": (
        lambda site: _move_out(site, "forcing"),
        "refuses symlink inside tree",
    ),
    "a symlink to the site": (
        lambda site: _move_out(site, ""),
        "refuses symlink target",
    ),
}


@pytest.mark.parametrize(("spoil", "message"), NOT_OURS.values(), ids=list(NOT_OURS))
def test_a_folder_with_anything_else_is_not_replaced(
    site: Path, tmp_path: Path, spoil: Callable[[Path], object], message: str
) -> None:
    """Nothing changes, neither in the folder nor where a symlink leads."""
    spoil(site)
    before = _tree(tmp_path)
    with pytest.raises(ContractPublicationError, match=message):
        publish_contracts_site(site, base_url=f"{BASE_URL}/preview")
    assert _tree(tmp_path) == before


def _release_again(earlier: Path) -> None:
    _add_release(earlier, EARLIER)
    schema = _schema(type="object")
    site = earlier.parent / "contracts"
    _add_release(site, EARLIER, catalogue=b"{}\n", schema=schema)


# Why an earlier site cannot be used -> how it gets that way, and the message.
BROKEN_SOURCES: dict[str, tuple[Callable[[Path], object], str]] = {
    "it is not there": (shutil.rmtree, "preserve_from directory does not exist"),
    "it holds a symlink": (
        lambda site: _move_out(site, "forcing/index.json"),
        "preserve_from: refuses symlink inside tree",
    ),
    "it is no contracts site": (
        lambda site: shutil.rmtree(site / "output"),
        r"must be a contracts root .*missing \['output'\]",
    ),
    "a release is not listed": (
        lambda site: shutil.copytree(site / "forcing/1.0.0", site / "forcing/1.1.5"),
        r"unindexed release directory\(ies\): \['1\.1\.5'\]",
    ),
    "a folder is no version": (
        lambda site: shutil.copytree(site / "forcing/1.0.0", site / "forcing/01.0.0"),
        r"forcing/01\.0\.0: invalid release directory name",
    ),
    "a packaged release was changed": (
        lambda site: _write(site / "output/2.0.0", {"catalogue.json": b"{}\n"}),
        r"output/2\.0\.0/manifest\.json: metadata or file digests do not match",
    ),
    "the site that is there holds another release of that number": (
        _release_again,
        r"forcing/1\.1\.5: conflicting historical bytes across preserved sources",
    ),
}


@pytest.mark.parametrize(
    ("spoil", "message"), BROKEN_SOURCES.values(), ids=list(BROKEN_SOURCES)
)
def test_nothing_is_written_when_an_earlier_site_cannot_be_used(
    baseline: Path,
    site: Path,
    tmp_path: Path,
    spoil: Callable[[Path], object],
    message: str,
) -> None:
    """The site that is there stays as it is, whichever interface has the fault."""
    earlier = Path(shutil.copytree(baseline, tmp_path / "earlier"))
    spoil(earlier)
    before = _tree(site)
    with pytest.raises(ContractPublicationError, match=message):
        publish_contracts_site(
            site, base_url=f"{BASE_URL}/preview", preserve_from=earlier
        )
    assert _tree(site) == before


def _rewrite(folder: Path, catalogue: bytes) -> None:
    """Change the catalogue of a release together with its manifest."""
    schema = (folder / "catalogue.schema.json").read_bytes()
    _write(folder, _bundle("forcing", folder.name, catalogue, schema))


# What is wrong with a release -> how it gets that way, and the message.
BROKEN_RELEASES: dict[str, tuple[Callable[[Path], object], str]] = {
    "it is missing": (
        shutil.rmtree,
        r"missing indexed release directory\(ies\): \['{}'\]",
    ),
    "it was changed with its manifest": (
        lambda folder: _rewrite(folder, b"\n" + _tree(folder)["catalogue.json"]),
        "forcing/{}: preserved bundle digests disagree with prior",
    ),
    "its catalogue holds NaN": (
        lambda folder: _rewrite(folder, b'{"value": NaN}\n'),
        r"forcing/{}/catalogue\.json: .*non-standard JSON constant 'NaN'",
    ),
}


@pytest.mark.parametrize(
    ("holder", "version"),
    [("earlier", "0.9.0"), ("contracts", "99.0.0")],
    ids=["first", "last"],
)
@pytest.mark.parametrize(
    ("spoil", "message"), BROKEN_RELEASES.values(), ids=list(BROKEN_RELEASES)
)
def test_nothing_is_written_when_a_release_cannot_be_kept(
    baseline: Path,
    site: Path,
    tmp_path: Path,
    spoil: Callable[[Path], object],
    message: str,
    holder: str,
    version: str,
) -> None:
    """Neither the first one of an earlier site nor the last of the one that is there."""
    earlier = Path(shutil.copytree(baseline, tmp_path / "earlier"))
    _add_release(tmp_path / holder, version)
    spoil(tmp_path / holder / "forcing" / version)
    before = _tree(site)
    with pytest.raises(
        ContractPublicationError, match=message.format(re.escape(version))
    ):
        publish_contracts_site(
            site, base_url=f"{BASE_URL}/preview", preserve_from=earlier
        )
    assert _tree(site) == before


# ---------------------------------------------------------------------------
# The script
# ---------------------------------------------------------------------------


@pytest.fixture
def unchanged_script() -> ModuleType:
    """The script as a module."""
    spec = importlib.util.spec_from_file_location("publish", PROJECT_ROOT / SCRIPT)
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


@pytest.fixture
def script(unchanged_script: ModuleType, monkeypatch: pytest.MonkeyPatch) -> ModuleType:
    """The script, made to use the ``contracts`` that is imported here."""
    monkeypatch.setattr(unchanged_script, "_load_contracts_module", lambda: contracts)
    return unchanged_script


def test_the_script_does_not_use_a_package_that_is_loaded(
    unchanged_script: ModuleType,
) -> None:
    loaded = unchanged_script._load_contracts_module()
    assert loaded is not contracts
    assert loaded._contract_artefacts_root() == PROJECT_ROOT / SNAPSHOTS


CHECKED = {
    "contracts_dir": "/site",
    "interfaces": {"forcing": ["1.0.0", "1.1.0"], "output": ["1.0.0"]},
    "html_files_checked": 3,
    "relative_links_checked": 40,
}
PUBLISHED = {
    "output_dir": "/site",
    "interfaces": {
        "forcing": {
            "current_version": "1.1.0",
            "versions": ["0.9.0", "1.0.0", "1.1.0"],
            "preserved_versions": ["0.9.0"],
        },
        "output": {
            "current_version": "1.0.0",
            "versions": ["1.0.0"],
            "preserved_versions": [],
        },
    },
    "validated": False,
    "validation": None,
}
SNAPSHOT = {"interface": "forcing", "version": "1.0.0", "manifest_digest": "sha256:0"}

# Arguments of the script -> the function it calls, how, what that returns, and
# what is printed: as text, and with --json.
CALLS: dict[str, tuple[str, str, object, object, list[str], object]] = {
    "publish": (
        "--output-dir site",
        "publish_contracts_site",
        mock.call(Path("site"), base_url=BASE_URL, preserve_from=None, validate=True),
        PUBLISHED | {"validated": True, "validation": CHECKED},
        [
            "[OK] Published contracts to /site",
            "  - forcing: current=1.1.0, versions=3, preserved=1",
            "  - output: current=1.0.0, versions=1, preserved=0",
            "[OK] Validated 3 HTML page(s) and 40 relative link(s)",
        ],
        PUBLISHED | {"validated": True, "validation": CHECKED},
    ),
    "publish with every option": (
        "--output-dir site --base-url https://a.org --preserve-from old --no-validate",
        "publish_contracts_site",
        mock.call(
            Path("site"),
            base_url="https://a.org",
            preserve_from=Path("old"),
            validate=False,
        ),
        PUBLISHED,
        [
            "[OK] Published contracts to /site",
            "  - forcing: current=1.1.0, versions=3, preserved=1",
            "  - output: current=1.0.0, versions=1, preserved=0",
        ],
        PUBLISHED,
    ),
    "check": (
        "--validate-only site",
        "validate_published_contracts",
        mock.call(Path("site"), base_url=BASE_URL),
        CHECKED,
        [
            "[OK] Validated contracts directory: /site",
            "  - forcing: 1.0.0, 1.1.0",
            "  - output: 1.0.0",
            "  - HTML pages: 3, relative links: 40",
        ],
        CHECKED,
    ),
    "check at another address": (
        "--validate-only site --base-url https://a.org",
        "validate_published_contracts",
        mock.call(Path("site"), base_url="https://a.org"),
        CHECKED | {"interfaces": {}},
        [
            "[OK] Validated contracts directory: /site",
            "  - HTML pages: 3, relative links: 40",
        ],
        CHECKED | {"interfaces": {}},
    ),
    "write a snapshot": (
        "--write-forcing-snapshot 1.0.0",
        "write_forcing_published_snapshot",
        mock.call("1.0.0", PROJECT_ROOT),
        "sha256:0",
        ["[OK] Wrote forcing snapshot 1.0.0: sha256:0"],
        SNAPSHOT,
    ),
}


@pytest.mark.parametrize(
    ("arguments", "name", "call", "result", "text", "data"), CALLS.values(), ids=CALLS
)
def test_the_script_passes_its_options_on_and_prints_the_result(
    script: ModuleType,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    arguments: str,
    name: str,
    call: object,
    result: object,
    text: list[str],
    data: object,
) -> None:
    function = mock.Mock(return_value=result)
    monkeypatch.setattr(contracts, name, function)
    assert script.main(arguments.split()) == 0
    assert capsys.readouterr().out.splitlines() == text
    assert script.main([*arguments.split(), "--json"]) == 0
    assert json.loads(capsys.readouterr().out) == data
    for error in (OSError, ContractError, ContractPublicationError):
        function.side_effect = error("the reason")
        assert script.main(arguments.split()) == 1
        assert capsys.readouterr().err == "[contracts] FAILED: the reason\n"
    assert function.mock_calls == [call] * 5


@pytest.mark.parametrize(
    "arguments",
    [[], ["--output-dir", "site", "--validate-only", "site"]],
    ids=["nothing", "two things"],
)
def test_the_script_does_one_thing_at_a_time(
    script: ModuleType, capsys: pytest.CaptureFixture[str], arguments: list[str]
) -> None:
    assert script.main(arguments) == 2
    assert "specify exactly one of --output-dir" in capsys.readouterr().err


# A release that ships the last frozen contracts, as an entry of the model registry.
REGISTRY_ENTRY = f"""versions:
  - tag: "2099.1.1"
    released: "2099-01-01"
    schema_version: null
    physics_era: "rust-bridge"
    install_method: "pip"
    reproducibility: "pip-installable"
    reference_source: null
    version_history_anchor: null
    forcing_contract_version: "{LATEST["forcing"]}"
    output_contract_version: "{LATEST["output"]}"
"""


def _replace(path: Path, old: str, new: str) -> None:
    text = path.read_text(encoding="utf-8")
    assert text.count(old) == 1
    path.write_text(text.replace(old, new), encoding="utf-8")


def test_the_script_publishes_what_its_own_checkout_holds(tmp_path: Path) -> None:
    """Code and model registry come from there, not from an installed SuPy."""
    checkout, target = tmp_path / "checkout", tmp_path / "contracts"
    for folder in ("src/supy/data_model", "src/supy/_model_registry"):
        shutil.copytree(
            PROJECT_ROOT / folder,
            checkout / folder,
            ignore=shutil.ignore_patterns("__pycache__"),
        )
    _write(checkout / "scripts/suews", {})
    shutil.copy2(PROJECT_ROOT / SCRIPT, checkout / SCRIPT)
    _replace(
        checkout / "src/supy/data_model/contracts.py",
        "<h1>SUEWS Data Contracts</h1>",
        "<h1>The contracts of this checkout</h1>",
    )
    _replace(
        checkout / "src/supy/_model_registry/registry.yaml",
        "versions:\n",
        REGISTRY_ENTRY,
    )

    def run(*arguments: object) -> str:
        done = subprocess.run(
            [sys.executable, str(checkout / SCRIPT), *map(str, arguments)],
            capture_output=True,
            text=True,
            check=False,
        )
        assert done.returncode == 0, done.stdout + done.stderr
        return done.stdout

    printed = run("--output-dir", target, "--base-url", BASE_URL)
    assert f"[OK] Published contracts to {target.resolve()}\n" in printed
    assert "[OK] Validated " in printed
    page = (target / "index.html").read_text(encoding="ascii")
    assert "<h1>The contracts of this checkout</h1>" in page
    releases = json.loads((target / "index.json").read_bytes())["releases"]
    assert [release["supy_release"] for release in releases] == ["2099.1.1"]

    report = json.loads(run("--output-dir", target, "--base-url", BASE_URL, "--json"))
    assert report["validated"] is True
    report = json.loads(
        run("--validate-only", target, "--base-url", BASE_URL, "--json")
    )
    assert report["interfaces"] == {
        interface: list(versions) for interface, versions in FROZEN.items()
    }
