#!/usr/bin/env python3
"""Freeze one configuration schema per release (gh#2733).

Writes ``src/supy/data_model/configuration/artefacts/<lineage>/<release>/``
(``schema.json``, ``manifest.json``) and the index ``artefacts/index.json``
(``lineages``: ``lineage -> {release: manifest digest}``; ``pending``: the
release tags not frozen yet). A leaf is keyed by its lineage label in
``version.SCHEMA_VERSIONS``. Only formal releases are frozen.

Every registry entry outside ``PRE_SCHEMA_RELEASES`` is a formal release
of the YAML-schema era, and its ``schema_version`` in ``registry.yaml`` is
its lineage label. Freezing is a post-publication step, because it installs
the release's published wheel. The release PR adds the registry entry, the
tag's ``CURRENT_SCHEMA_VERSIONS`` entry here and, with ``--mark-pending``,
the tag to the index's ``pending`` list; once the wheel is on PyPI, a
follow-up PR runs ``--release <tag>``, which writes the leaf and drops the
tag from ``pending``. ``--check`` fails if such a release has no
``schema_version`` in the registry, if ``CURRENT_SCHEMA_VERSIONS`` names
other releases than the registry, if a formal release has neither an
artefact nor a pending entry, if ``pending`` holds anything but the newest
formal release or a tag missing from the registry or
``CURRENT_SCHEMA_VERSIONS``, or if a pending release already has an
artefact.

``--release`` reads and validates the index before it installs anything,
prepares every file it will write, and then publishes them together:
temporary files renamed into place, the index last. If any step fails, the
artefact tree is left as it was. A released artefact never changes: for a
release that already has a leaf, ``--release`` succeeds without writing when
the new export gives the same ``schema.json`` and the same manifest apart
from the record of the freezing environment (``ENVIRONMENT_FIELDS``: the
interpreter and pydantic versions, the wheel and its sha256, the dependency
cut-off), saying so when that record differs, and otherwise refuses,
naming what differs, unless ``--force`` is given (to fix the generator
only).

The export runs inside each release's own environment, in
``freeze_configuration_schema_inner.py``, which also holds the closing rule
and the canonical byte form. The manifest records, under ``bases``, the base
models of each configuration model of the release, taken from the
release's own installed package in that environment. The closing rule is applied at export time,
and the export fails if any object schema with named properties is left
open to other keys.

Usage
-----
    # a release: install its wheel from PyPI, verified by digest, and freeze it
    python scripts/data_model/freeze_configuration_schema.py --release 2026.6.5

    # integrity: index against leaves, pending rule, digests, canonical bytes,
    # closure, mapping
    python scripts/data_model/freeze_configuration_schema.py --check

    # a release PR: add the new tag to the index's pending list, then --check
    python scripts/data_model/freeze_configuration_schema.py --mark-pending 2026.12.1

A release environment is ``uv venv --python 3.12``; the release's wheel for
that interpreter is downloaded, checked against PyPI's sha256 and installed
with ``jsonschema``, ``pyyaml`` and dependencies resolved with
``--exclude-newer <last wheel upload + 1 h>``. The export runs in two
separate processes, each in a clean environment with ``-P -s``, and the two
must give the same bytes.

Exit codes: 0 success, 1 a freeze or check failure, 2 usage error. Each
problem ``--check`` finds is one ``FAIL`` line on stderr, and so is a
failed step of ``--release`` or ``--mark-pending`` (PyPI, the wheel
download, ``uv``, an unreadable registry, a damaged artefact), except that a
failed export is followed by the export's own error output; an error the
freezer does not anticipate still ends in a traceback.
"""

from __future__ import annotations

import argparse
import ast
import datetime as dt
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import urllib.error
import urllib.request

REPO = Path(__file__).resolve().parents[2]
HERE = Path(__file__).resolve().parent
INNER = HERE / "freeze_configuration_schema_inner.py"
CONFIGURATION = REPO / "src" / "supy" / "data_model" / "configuration"
VERSION_FILE = CONFIGURATION / "version.py"
ARTEFACTS = CONFIGURATION / "artefacts"
INDEX = ARTEFACTS / "index.json"
REGISTRY = REPO / "src" / "supy" / "_model_registry" / "registry.yaml"
PYTHON = "3.12"
PYPI_JSON = "https://pypi.org/pypi/supy/{version}/json"

# Each formal release's lineage label (the leaf key) is its schema_version in
# registry.yaml; release_lineages() reads it there, so the tag-to-label fact
# is kept in one place.

# Release tag -> the CURRENT_SCHEMA_VERSION constant its own package carries.
# The registry does not record it; it is checked against each release's own
# package when the release is frozen.
CURRENT_SCHEMA_VERSIONS: dict[str, str] = {
    "2025.10.15": "0.1",
    "2025.11.20": "0.1",
    "2026.1.28": "2025.12",
    "2026.4.3": "2025.12",
    "2026.6.5": "2026.5",
}

# Registry tags before the YAML-schema era: they have no configuration
# schema to freeze. This is the one list of exceptions; every other
# registry entry is a formal release that needs a frozen schema or a
# pending entry.
PRE_SCHEMA_RELEASES: frozenset[str] = frozenset({
    "2016a",
    "2017a",
    "2017b",
    "2018a",
    "2018b",
    "2018c",
    "2019a",
    "2020a",
    "2021a",
    "2025.7.6",
})

LEAF_FILES = ("schema.json", "manifest.json")
RELEASE_TAG = re.compile(r"\d+\.\d+\.\d+(\.\d+)?")
RELEASE_LABEL = re.compile(r"\d{4}\.\d{1,2}")


class FreezeFailure(RuntimeError):
    """A release could not be frozen, or a check failed."""


def _load_inner():
    spec = importlib.util.spec_from_file_location("freeze_schema_inner", INNER)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


inner = _load_inner()


def digest_bytes(data: bytes) -> str:
    """Return the ``sha256:<hex>`` digest used by the index and manifests."""
    return "sha256:" + hashlib.sha256(data).hexdigest()


def dump_json(obj) -> bytes:
    """Readable manifest and index bytes: sorted keys, ASCII, trailing newline."""
    text = json.dumps(obj, indent=1, sort_keys=True, ensure_ascii=True)
    return (text + "\n").encode("ascii")


def _version_constant(name: str):
    tree = ast.parse(VERSION_FILE.read_text(encoding="utf-8"))
    for node in tree.body:
        targets = node.targets if isinstance(node, ast.Assign) else []
        if isinstance(node, ast.AnnAssign):
            targets = [node.target]
        for target in targets:
            if isinstance(target, ast.Name) and target.id == name:
                return ast.literal_eval(node.value)
    raise FreezeFailure(f"{name} not found in version.py")


def release_key(tag: str) -> tuple[int, ...]:
    """Sort key for a CalVer release tag (``YYYY.M.D`` or ``YYYY.M.D.PATCH``)."""
    return tuple(int(part) for part in tag.split("."))


def newest_release() -> str:
    """Return the newest formal release in ``registry.yaml``."""
    return max(
        (tag for tag in release_lineages() if RELEASE_TAG.fullmatch(tag)),
        key=release_key,
    )


def lineage_labels() -> list[str]:
    """Return the keys of ``SCHEMA_VERSIONS`` from the tree without importing it."""
    return list(_version_constant("SCHEMA_VERSIONS"))


def registry_entries() -> dict[str, str | None]:
    """Release tag -> schema_version (``None`` when absent) for every registry entry."""
    try:
        import yaml
    except ImportError as exc:
        raise FreezeFailure(
            "registry.yaml cannot be read: PyYAML is not installed"
        ) from exc
    try:
        data = yaml.safe_load(REGISTRY.read_text(encoding="utf-8"))
        return {
            str(entry["tag"]): (
                None
                if entry.get("schema_version") is None
                else str(entry["schema_version"])
            )
            for entry in data.get("versions", [])
        }
    except (OSError, yaml.YAMLError, AttributeError, KeyError, TypeError) as exc:
        raise FreezeFailure(f"registry.yaml is not readable: {exc!r}") from exc


def release_lineages() -> dict[str, str]:
    """Release tag -> lineage label (its ``schema_version``) for every formal release.

    The leaf key of a release; read from ``registry.yaml``.
    """
    return {
        tag: version
        for tag, version in registry_entries().items()
        if version is not None and tag not in PRE_SCHEMA_RELEASES
    }


# ---------------------------------------------------------------------------
# Release environments
# ---------------------------------------------------------------------------


def _fetch(url: str, what: str, timeout: int) -> bytes:
    """Return the bytes at ``url``; a network failure is a ``FreezeFailure``."""
    try:
        with urllib.request.urlopen(url, timeout=timeout) as resp:  # noqa: S310
            return resp.read()
    except urllib.error.HTTPError as exc:
        raise FreezeFailure(f"{what}: {url} answered HTTP {exc.code}") from exc
    except (urllib.error.URLError, OSError) as exc:
        raise FreezeFailure(f"{what}: {url} could not be read: {exc}") from exc


def pypi_release(version: str) -> dict:
    """Return the release's files and the --exclude-newer cut-off."""
    url = PYPI_JSON.format(version=version)
    raw = _fetch(url, f"supy {version} on PyPI (is the release published yet?)", 60)
    try:
        data = json.loads(raw.decode("utf-8"))
        files = [
            {
                "filename": item["filename"],
                "sha256": item["digests"]["sha256"],
                "upload_time": item["upload_time_iso_8601"],
                "url": item["url"],
            }
            for item in data["urls"]
        ]
    except (UnicodeDecodeError, json.JSONDecodeError, KeyError, TypeError) as exc:
        raise FreezeFailure(f"{url}: not the PyPI JSON expected ({exc!r})") from exc
    if not files:
        raise FreezeFailure(f"supy {version} has no files on PyPI")
    last = max(
        dt.datetime.fromisoformat(f["upload_time"].replace("Z", "+00:00"))
        for f in files
    )
    cutoff = (last + dt.timedelta(hours=1)).replace(microsecond=0)
    return {"files": files, "exclude_newer": cutoff.strftime("%Y-%m-%dT%H:%M:%SZ")}


def _run(command: list[str], **kwargs) -> subprocess.CompletedProcess:
    """Run ``command`` with ``check=True``; a failure is a ``FreezeFailure``."""
    try:
        return subprocess.run(command, check=True, **kwargs)
    except FileNotFoundError as exc:
        raise FreezeFailure(f"{command[0]} is not on PATH") from exc
    except subprocess.CalledProcessError as exc:
        raise FreezeFailure(
            f"{' '.join(command[:3])} ... failed with exit status {exc.returncode}"
        ) from exc


def _uv_install(python: Path, exclude_newer: str, *requirements, reinstall=()):
    command = ["uv", "pip", "install", "--quiet", "--python", str(python)]
    command += ["--exclude-newer", exclude_newer]
    for name in reinstall:
        command += ["--reinstall-package", name]
    _run([*command, *requirements])


def _wheel_tags(filename: str) -> set[str]:
    pythons, abis, platforms = filename[:-4].split("-")[-3:]
    return {
        f"{p}-{a}-{pl}"
        for p in pythons.split(".")
        for a in abis.split(".")
        for pl in platforms.split(".")
    }


def install_release(version: str, work: Path, release: dict) -> tuple[Path, dict]:
    """Install the release's own wheel, verified by digest; return (python, wheel)."""
    python = work / f"venv-{version}" / "bin" / "python"
    if not python.exists():
        _run(["uv", "venv", "--quiet", "--python", PYTHON, str(python.parents[1])])
    _uv_install(python, release["exclude_newer"], "packaging")
    out = _run(
        [
            str(python),
            "-I",
            "-c",
            "from packaging import tags; print('\\n'.join(map(str, tags.sys_tags())))",
        ],
        capture_output=True,
        text=True,
    )
    wheels = [f for f in release["files"] if f["filename"].endswith(".whl")]
    chosen = next(
        (
            wheel
            for tag in out.stdout.split()
            for wheel in wheels
            if tag in _wheel_tags(wheel["filename"])
        ),
        None,
    )
    if chosen is None:
        raise FreezeFailure(f"supy {version} has no wheel for this interpreter")
    path = work / "wheels" / chosen["filename"]
    path.parent.mkdir(parents=True, exist_ok=True)
    if not path.is_file() or _sha256(path) != chosen["sha256"]:
        path.write_bytes(_fetch(chosen["url"], chosen["filename"], 300))
    if _sha256(path) != chosen["sha256"]:
        raise FreezeFailure(f"{chosen['filename']}: sha256 does not match PyPI")
    _uv_install(
        python,
        release["exclude_newer"],
        str(path),
        "jsonschema",
        "pyyaml",
        reinstall=("supy",),
    )
    return python, chosen


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def export(python: Path) -> tuple[bytes, dict]:
    """Export the closed schema in two separate processes; return bytes, record.

    Each run gets a clean environment (``PATH``, a temporary ``HOME`` and
    ``TMPDIR``) and ``-P -s`` (no script or user site directory on
    ``sys.path``). The two runs must write the same bytes.
    """
    outputs = []
    with tempfile.TemporaryDirectory(prefix="freeze-out-") as tmp:
        for run in ("1", "2"):
            env = {
                "PATH": os.environ.get("PATH", "/usr/bin:/bin"),
                "HOME": tmp,
                "TMPDIR": tmp,
                "LC_ALL": "C.UTF-8",
            }
            schema_path = Path(tmp) / f"schema-{run}.json"
            record_path = Path(tmp) / f"record-{run}.json"
            proc = subprocess.run(
                [
                    str(python),
                    "-P",
                    "-s",
                    str(INNER),
                    "--schema",
                    str(schema_path),
                    "--out",
                    str(record_path),
                ],
                env=env,
                cwd=tmp,
                capture_output=True,
                text=True,
            )
            if proc.returncode != 0:
                raise FreezeFailure(proc.stderr.strip()[-4000:] or "export failed")
            outputs.append((
                schema_path.read_bytes(),
                json.loads(record_path.read_text(encoding="utf-8")),
            ))
    if outputs[0][0] != outputs[1][0]:
        raise FreezeFailure("two exports of the same release gave different bytes")
    if outputs[0][1].get("bases") != outputs[1][1].get("bases"):
        raise FreezeFailure("two exports of the same release gave different bases")
    return outputs[0]


# ---------------------------------------------------------------------------
# Leaves and the index
# ---------------------------------------------------------------------------


def read_pending() -> list[str]:
    """Return the committed index's ``pending`` tags, refusing a malformed index."""
    if not INDEX.is_file():
        return []
    problems: list[str] = []
    pending = _read_pending_entries(
        json.loads(INDEX.read_text(encoding="utf-8")), problems
    )
    if problems:
        raise FreezeFailure("; ".join(problems))
    return pending


def build_index(
    pending: list[str], extra: dict[tuple[str, str], bytes] | None = None
) -> dict:
    """Return the index for the leaves on disk, plus ``extra`` leaves not written yet.

    ``extra`` maps ``(lineage, release)`` to that leaf's manifest bytes.
    """
    lineages: dict[str, dict[str, str]] = {}
    for manifest_path in sorted(ARTEFACTS.glob("*/*/manifest.json")):
        release, lineage = manifest_path.parent.name, manifest_path.parent.parent.name
        lineages.setdefault(lineage, {})[release] = digest_bytes(
            manifest_path.read_bytes()
        )
    for (lineage, release), manifest_bytes in (extra or {}).items():
        lineages.setdefault(lineage, {})[release] = digest_bytes(manifest_bytes)
    lineages = {
        lineage: dict(sorted(releases.items()))
        for lineage, releases in sorted(lineages.items())
    }
    return {"lineages": lineages, "pending": sorted(set(pending), key=release_key)}


def is_release_label(label: str) -> bool:
    """True for a released lineage label (``YYYY.M``), false for a dev label."""
    return RELEASE_LABEL.fullmatch(label) is not None


def release_lineage(version: str) -> str:
    """Return the lineage of a release to freeze, refusing one the maps do not hold."""
    lineage = release_lineages().get(version)
    if lineage is None:
        raise FreezeFailure(
            f"{version} is not a formal release with a schema_version in registry.yaml"
        )
    if not is_release_label(lineage):
        raise FreezeFailure(
            f"lineage {lineage!r} of {version} is not a released label (YYYY.M); "
            "development labels are not frozen"
        )
    if version not in CURRENT_SCHEMA_VERSIONS:
        raise FreezeFailure(f"{version} is not a release in CURRENT_SCHEMA_VERSIONS")
    if lineage not in lineage_labels():
        raise FreezeFailure(
            f"lineage {lineage!r} of {version} is not in SCHEMA_VERSIONS"
        )
    return lineage


def prepare_release(version: str, work: Path) -> tuple[str, bytes, bytes]:
    """Export one release; return its lineage, schema bytes and manifest bytes.

    Nothing under ``ARTEFACTS`` is written here.
    """
    lineage = release_lineage(version)
    release = pypi_release(version)
    python, wheel = install_release(version, work, release)
    schema_bytes, record = export(python)
    if record["package_version"] != version:
        raise FreezeFailure(f"environment has supy {record['package_version']}")
    expected = CURRENT_SCHEMA_VERSIONS[version]
    if record["current_schema_version"] != expected:
        raise FreezeFailure(
            f"supy {version} carries CURRENT_SCHEMA_VERSION "
            f"{record['current_schema_version']!r}, expected {expected!r}"
        )
    manifest = {
        "bases": record["bases"],
        "label": lineage,
        "release": version,
        "current_schema_version": record["current_schema_version"],
        "files": {"schema.json": digest_bytes(schema_bytes)},
        "export": (
            "SUEWSConfig.model_json_schema(), closed by "
            "freeze_configuration_schema_inner.close_schema"
        ),
        "opened_before_closing": record["opened_before_closing"],
        "python": record["python"],
        "pydantic": record["pydantic"],
        "pydantic_core": record["pydantic_core"],
        "package": {
            "name": "supy",
            "version": version,
            "wheel": wheel["filename"],
            "wheel_sha256": wheel["sha256"],
            "exclude_newer": release["exclude_newer"],
        },
        "generator": "scripts/data_model/freeze_configuration_schema.py",
    }
    return lineage, schema_bytes, dump_json(manifest)


def _publish_files(files: dict[Path, bytes]) -> None:
    """Write ``files`` together, or not at all.

    Every file is first written to a temporary file beside its target; the
    temporary files are then renamed into place in order. If any step
    fails or is interrupted, the targets already replaced get their old
    bytes back (or are removed if they did not exist) and the directories
    made here are removed; an ``OSError`` is raised as ``FreezeFailure``,
    anything else (such as ``KeyboardInterrupt``) as it was.
    """
    originals = {path: path.read_bytes() if path.is_file() else None for path in files}
    made: list[Path] = []
    temps: dict[Path, Path] = {}
    replaced: list[Path] = []
    try:
        for path, data in files.items():
            temps[path] = _stage(path, data, made)
        for path, temp in temps.items():
            # Recorded first, so an interrupt between the rename and the
            # record cannot leave a replaced target out of the rollback.
            replaced.append(path)
            os.replace(temp, path)
    except BaseException as exc:
        # An interrupt between two renames would otherwise leave a leaf with
        # no index entry; it is rolled back too, then re-raised as it was.
        _roll_back(originals, replaced, made)
        if not isinstance(exc, OSError):
            raise
        raise FreezeFailure(
            f"publishing failed, artefacts left as they were: {exc}"
        ) from exc
    finally:
        for temp in temps.values():
            temp.unlink(missing_ok=True)


def _stage(path: Path, data: bytes, made: list[Path]) -> Path:
    """Write ``data`` to a temporary file beside ``path``; record directories made."""
    missing = []
    parent = path.parent
    while not parent.exists():
        missing.append(parent)
        parent = parent.parent
    for directory in reversed(missing):
        directory.mkdir()
        made.append(directory)
    handle, name = tempfile.mkstemp(prefix=f".{path.name}.", dir=path.parent)
    try:
        with os.fdopen(handle, "wb") as stream:
            stream.write(data)
    except BaseException:
        Path(name).unlink(missing_ok=True)
        raise
    return Path(name)


def _roll_back(
    originals: dict[Path, bytes | None], replaced: list[Path], made: list[Path]
) -> None:
    """Give replaced targets their old bytes back and remove what was made.

    ``replaced`` may name a target whose rename never happened; a new one
    is then simply absent, and an existing one gets its own bytes again.
    """
    for path in reversed(replaced):
        if originals[path] is None:
            path.unlink(missing_ok=True)
        else:
            path.write_bytes(originals[path])
    for directory in reversed(made):
        for leftover in directory.iterdir():
            leftover.unlink()
        directory.rmdir()


# Manifest fields that record the environment a release was frozen in rather
# than the release itself: the interpreter, the resolved pydantic versions,
# the wheel picked for the interpreter's platform and its digest, and the
# dependency cut-off. They can differ between two machines that export the
# same schema; every other field describes the release.
ENVIRONMENT_FIELDS: tuple[tuple[str, ...], ...] = (
    ("python",),
    ("pydantic",),
    ("pydantic_core",),
    ("package", "wheel"),
    ("package", "wheel_sha256"),
    ("package", "exclude_newer"),
)


def _release_fields(manifest: dict) -> dict:
    """Return ``manifest`` without its ``ENVIRONMENT_FIELDS``."""
    kept = json.loads(json.dumps(manifest))
    for path in ENVIRONMENT_FIELDS:
        holder = kept
        for key in path[:-1]:
            holder = holder.get(key) if isinstance(holder, dict) else None
        if isinstance(holder, dict):
            holder.pop(path[-1], None)
    return kept


def _leaf_differences(leaf: Path, schema_bytes: bytes, manifest_bytes: bytes):
    """Compare a new export with a frozen leaf.

    Returns ``(release, environment)``: what differs in the release itself
    (``schema.json``, or ``manifest.json`` with the names of the differing
    fields outside ``ENVIRONMENT_FIELDS``), and whether the environment
    record alone differs. Both empty means the bytes are identical.
    """
    old_schema = (leaf / "schema.json").read_bytes()
    old_manifest_bytes = (leaf / "manifest.json").read_bytes()
    release = [] if old_schema == schema_bytes else ["schema.json"]
    if old_manifest_bytes == manifest_bytes:
        return release, False
    old = _release_fields(json.loads(old_manifest_bytes.decode("utf-8")))
    new = _release_fields(json.loads(manifest_bytes.decode("utf-8")))
    fields = sorted(key for key in set(old) | set(new) if old.get(key) != new.get(key))
    if fields:
        release.append(f"manifest.json ({', '.join(fields)})")
    return release, not fields


def freeze_releases(versions: list[str], work: Path, force: bool = False) -> None:
    """Freeze ``versions``: validate, prepare every leaf, then publish them together.

    The committed artefacts must pass ``check()`` first, so a damaged index or
    leaf is reported before any wheel is fetched and is never rewritten.

    A released artefact never changes: a release that already has a leaf is
    left as it is when the new export gives the same ``schema.json`` and the
    same manifest outside ``ENVIRONMENT_FIELDS`` (a different environment
    record is reported and the committed one kept, with or without
    ``force``), and is refused, naming what differs, unless ``force`` is
    given.
    """
    problems = check()
    if problems:
        raise FreezeFailure(
            "the committed artefacts do not pass --check; fix them before "
            "freezing: " + "; ".join(problems)
        )
    pending = read_pending()
    for version in versions:
        release_lineage(version)
    prepared = {version: prepare_release(version, work) for version in versions}
    files: dict[Path, bytes] = {}
    extra: dict[tuple[str, str], bytes] = {}
    unchanged: dict[str, str] = {}
    for version, (lineage, schema_bytes, manifest_bytes) in prepared.items():
        leaf = ARTEFACTS / lineage / version
        if leaf.is_dir():
            changed, environment = _leaf_differences(leaf, schema_bytes, manifest_bytes)
            if not changed:
                unchanged[version] = (
                    "; the environment record in manifest.json differs and the "
                    "committed one was kept"
                    if environment
                    else ""
                )
                continue
            if not force:
                raise FreezeFailure(
                    f"{lineage}/{version} is already frozen and the new export "
                    f"differs in {', '.join(changed)}; a released artefact never "
                    "changes, so give --force only to fix the generator"
                )
        files[leaf / "schema.json"] = schema_bytes
        files[leaf / "manifest.json"] = manifest_bytes
        extra[lineage, version] = manifest_bytes
    index = build_index([tag for tag in pending if tag not in prepared], extra)
    files[INDEX] = dump_json(index)
    _publish_files(files)
    for version, (lineage, schema_bytes, _) in prepared.items():
        state = "unchanged" if version in unchanged else "froze"
        print(
            f"{state} {version} as {lineage}/{version}: {len(schema_bytes)} bytes"
            f"{unchanged.get(version, '')}"
        )


def mark_pending(tag: str) -> None:
    """Add ``tag`` to the index's ``pending`` list, in the canonical form.

    Refused for a tag that is not a release tag, one that already has a leaf,
    and an index whose ``pending`` list is malformed or whose ``lineages`` do
    not match the leaves on disk (it is never rewritten over that evidence).
    Whether the rest of the release PR is in place is left to ``check()``.
    """
    if not RELEASE_TAG.fullmatch(tag):
        raise FreezeFailure(f"{tag!r} is not a release tag (YYYY.M.D or YYYY.M.D.N)")
    index = _read_json(INDEX.read_bytes()) if INDEX.is_file() else None
    if not isinstance(index, dict):
        raise FreezeFailure("artefacts/index.json is missing or not a JSON object")
    pending = read_pending()
    if index.get("lineages") != build_index(pending)["lineages"]:
        raise FreezeFailure(
            "artefacts/index.json does not match the leaves on disk; fix it first"
        )
    frozen = sorted(
        f"{p.parent.name}/{p.name}" for p in ARTEFACTS.glob(f"*/{tag}") if p.is_dir()
    )
    if frozen:
        raise FreezeFailure(f"{tag} already has an artefact ({frozen[0]})")
    if tag in pending:
        print(f"{tag} is already pending in artefacts/index.json")
        return
    _publish_files({INDEX: dump_json(build_index([*pending, tag]))})
    print(f"marked {tag} pending in artefacts/index.json")


def _read_pending_entries(index: dict, problems: list[str]) -> list[str]:
    """Return the index's well-formed pending tags, reporting any others."""
    pending = index.get("pending")
    if not isinstance(pending, list):
        problems.append("artefacts/index.json: pending must be a list of release tags")
        return []
    malformed = [
        tag
        for tag in pending
        if not (isinstance(tag, str) and RELEASE_TAG.fullmatch(tag))
    ]
    if malformed:
        problems.append(
            "artefacts/index.json: pending holds entries that are not release tags: "
            f"{malformed!r}"
        )
    return [tag for tag in pending if tag not in malformed]


def _map_problems(entries: dict[str, str | None], known: list[str]) -> list[str]:
    """Check the registry, CURRENT_SCHEMA_VERSIONS and SCHEMA_VERSIONS agree."""
    problems = [
        f"pre-schema release {tag} (PRE_SCHEMA_RELEASES) is not in registry.yaml"
        for tag in sorted(PRE_SCHEMA_RELEASES - set(entries))
    ]
    for tag, version in sorted(entries.items()):
        if tag in PRE_SCHEMA_RELEASES:
            if version is not None:
                problems.append(
                    f"pre-schema release {tag} has schema_version {version!r} "
                    "in registry.yaml"
                )
        elif version is None:
            problems.append(
                f"release {tag} has no schema_version in registry.yaml; give it "
                "one, or list it in PRE_SCHEMA_RELEASES"
            )
        elif not RELEASE_TAG.fullmatch(tag):
            problems.append(f"release {tag} in registry.yaml is not a CalVer tag")
    lineages = release_lineages()
    if set(CURRENT_SCHEMA_VERSIONS) != set(lineages):
        problems.append(
            "registry.yaml and CURRENT_SCHEMA_VERSIONS name different formal "
            f"releases: {sorted(set(CURRENT_SCHEMA_VERSIONS) ^ set(lineages))}"
        )
    problems += [
        f"release {release}: lineage label {lineage!r} is not in SCHEMA_VERSIONS"
        for release, lineage in sorted(lineages.items())
        if lineage not in known
    ]
    problems += [
        f"release {release}: lineage label {lineage!r} is a development label, "
        "not a released one (YYYY.M)"
        for release, lineage in sorted(lineages.items())
        if not is_release_label(lineage)
    ]
    return problems


def _pending_problems(
    pending: list[str],
    expected: set[tuple[str, str]],
    on_disk: set[tuple[str, str]],
) -> list[str]:
    """Apply the pending rule to the formal releases and the leaves on disk."""
    problems = [
        f"release {release} has neither an artefact under {lineage}/ "
        "nor a pending entry"
        for lineage, release in sorted(expected - on_disk)
        if release not in pending
    ]
    lineages = release_lineages()
    newest = newest_release() if lineages else None
    frozen = {release for _, release in on_disk}
    for tag in pending:
        missing = [
            name
            for name, release_map in (
                ("registry.yaml", lineages),
                ("CURRENT_SCHEMA_VERSIONS", CURRENT_SCHEMA_VERSIONS),
            )
            if tag not in release_map
        ]
        if missing:
            problems.append(f"pending release {tag} is not in {' or '.join(missing)}")
        if tag != newest:
            problems.append(
                f"pending holds {tag}, which is not the newest formal release "
                f"({newest})"
            )
        if tag in frozen:
            problems.append(f"release {tag} is pending but already has an artefact")
    return problems


def _read_json(data: bytes):
    """Return the JSON value in ``data``, or ``None`` if it is not readable JSON."""
    try:
        return json.loads(data.decode("utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError):
        return None


def _leaf_problems(lineage: str, release: str) -> list[str]:
    """Check one leaf: files, canonical bytes, path, digests, closure, versions."""
    leaf = ARTEFACTS / lineage / release
    missing = [name for name in LEAF_FILES if not (leaf / name).is_file()]
    if missing:
        return [f"{lineage}/{release}: missing {', '.join(missing)}"]
    problems = []
    manifest_bytes = (leaf / "manifest.json").read_bytes()
    manifest = _read_json(manifest_bytes)
    schema_digest = None
    if isinstance(manifest, dict) and isinstance(manifest.get("files"), dict):
        schema_digest = manifest["files"].get("schema.json")
    if not isinstance(schema_digest, str):
        return [
            f"{lineage}/{release}/manifest.json is not a JSON object with a "
            "schema.json digest under files"
        ]
    if manifest_bytes != dump_json(manifest):
        problems.append(f"{lineage}/{release}/manifest.json is not canonical")
    problems += [
        f"{lineage}/{release}/manifest.json: {key} is {manifest.get(key)!r}, "
        f"not {expected!r} as its path says"
        for key, expected in (("label", lineage), ("release", release))
        if manifest.get(key) != expected
    ]
    data = (leaf / "schema.json").read_bytes()
    if digest_bytes(data) != schema_digest:
        problems.append(f"{lineage}/{release}/schema.json: digest mismatch")
    schema = _read_json(data)
    if not isinstance(schema, dict):
        return [*problems, f"{lineage}/{release}/schema.json is not a JSON object"]
    if data != inner.canonical_bytes(schema):
        problems.append(f"{lineage}/{release}/schema.json is not canonical")
    try:
        # This also rejects unsafe testing contexts and object compositions,
        # even when every individual object already has its keys closed.
        left_open = inner.unclosed_objects(schema)
    except inner.UnhandledSchemaForm as exc:
        problems.append(f"{lineage}/{release}/schema.json: {exc}")
        left_open = []
    if left_open:
        problems.append(
            f"{lineage}/{release}/schema.json leaves {len(left_open)} object "
            f"schemas open, first {left_open[0]}"
        )
    bases = manifest.get("bases")
    if bases is not None and not (
        isinstance(bases, dict)
        and all(
            isinstance(names, list) and all(isinstance(n, str) for n in names)
            for names in bases.values()
        )
    ):
        problems.append(
            f"{lineage}/{release}/manifest.json: bases is not a map of model "
            "name -> [base model names]"
        )
    expected = CURRENT_SCHEMA_VERSIONS.get(release)
    if expected is not None and manifest.get("current_schema_version") != expected:
        problems.append(
            f"{lineage}/{release}: current_schema_version "
            f"{manifest.get('current_schema_version')!r} is not {expected!r}"
        )
    return problems


def check() -> list[str]:
    """Return integrity problems (empty when the artefacts are consistent)."""
    if not INDEX.is_file():
        return ["artefacts/index.json is missing"]
    problems: list[str] = []
    try:
        index = json.loads(INDEX.read_text(encoding="utf-8"))
    except (UnicodeDecodeError, json.JSONDecodeError) as exc:
        return [f"artefacts/index.json is not readable JSON: {exc}"]
    if not isinstance(index, dict):
        return ["artefacts/index.json is not a JSON object"]
    pending = _read_pending_entries(index, problems)
    if index != build_index(pending):
        problems.append("artefacts/index.json does not match the leaves on disk")
    if INDEX.read_bytes() != dump_json(index):
        problems.append("artefacts/index.json is not in canonical form")
    problems += _map_problems(registry_entries(), lineage_labels())
    expected = {(lineage, release) for release, lineage in release_lineages().items()}
    on_disk = {(p.parent.name, p.name) for p in ARTEFACTS.glob("*/*") if p.is_dir()}
    for lineage, release in sorted(on_disk - expected):
        problems.append(
            f"{lineage}/{release} is not a formal release with that schema_version "
            "in registry.yaml"
        )
    problems += _pending_problems(pending, expected, on_disk)
    for lineage, release in sorted(on_disk & expected):
        problems += _leaf_problems(lineage, release)
    return problems


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--release", action="append", default=[], help="release tag")
    parser.add_argument("--check", action="store_true", help="check the artefacts")
    parser.add_argument(
        "--mark-pending",
        metavar="TAG",
        help="add a newly tagged release to the index's pending list, then check",
    )
    parser.add_argument(
        "--work-dir",
        type=Path,
        help="where release environments are built and reused (default: temporary)",
    )
    parser.add_argument(
        "--force",
        action="store_true",
        help="with --release: replace an already-frozen release whose export differs",
    )
    args = parser.parse_args(argv)
    if [bool(args.release), args.check, bool(args.mark_pending)].count(True) != 1:
        parser.error("give one of --release, --check or --mark-pending")
    if args.force and not args.release:
        parser.error("--force applies to --release only")
    try:
        if args.mark_pending:
            mark_pending(args.mark_pending)
        if args.check or args.mark_pending:
            problems = check()
            for problem in problems:
                print(f"FAIL {problem}", file=sys.stderr)
            if problems:
                return 1
            print("frozen configuration schemas: OK")
            return 0
        with tempfile.TemporaryDirectory(prefix="freeze-env-") as tmp:
            work = (args.work_dir or Path(tmp)).resolve()
            work.mkdir(parents=True, exist_ok=True)
            freeze_releases(args.release, work, force=args.force)
    except FreezeFailure as exc:
        print(f"FAIL {exc}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
