#!/usr/bin/env python3
"""Freeze one configuration schema per release (gh#2733).

Writes ``src/supy/data_model/configuration/artefacts/<lineage>/<release>/``
(``schema.json``, ``manifest.json``) and the index ``artefacts/index.json``
(``lineages``: ``lineage -> {release: manifest digest}``; ``pending``: the
release tags not frozen yet). A leaf is keyed by its lineage label in
``version.SCHEMA_VERSIONS``. Only formal releases are frozen.

Freezing is a post-publication step, because it installs the release's
published wheel. The release PR adds the new tag to ``RELEASE_LINEAGE``,
``CURRENT_SCHEMA_VERSIONS`` and the index's ``pending`` list; once the wheel
is on PyPI, a follow-up PR runs ``--release <tag>``, which writes the leaf
and drops the tag from ``pending``. ``--check`` fails if a formal release has
neither an artefact nor a pending entry, if ``pending`` holds anything but
the newest formal release, or if a pending release already has an artefact.

The export runs inside each release's own environment, in
``freeze_configuration_schema_inner.py``, which also holds the closing rule
and the canonical byte form. The closing rule is applied at export time,
and the export fails if any object schema with named properties is left
open to other keys.

Usage
-----
    # a release: install its wheel from PyPI, verified by digest, and freeze it
    python scripts/data_model/freeze_configuration_schema.py --release 2026.6.5

    # integrity: index against leaves, pending rule, digests, canonical bytes,
    # closure, mapping
    python scripts/data_model/freeze_configuration_schema.py --check

A release environment is ``uv venv --python 3.12``; the release's wheel for
that interpreter is downloaded, checked against PyPI's sha256 and installed
with ``jsonschema``, ``pyyaml`` and dependencies resolved with
``--exclude-newer <last wheel upload + 1 h>``. The export runs in two
separate processes, each in a clean environment with ``-P -s``, and the two
must give the same bytes.

Exit codes: 0 success, 1 a freeze or check failure, 2 usage error.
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

# Release tag -> its lineage label in version.SCHEMA_VERSIONS (the leaf key).
RELEASE_LINEAGE: dict[str, str] = {
    "2025.10.15": "2025.10",
    "2025.11.20": "2025.12",
    "2026.1.28": "2026.1",
    "2026.4.3": "2026.4",
    "2026.6.5": "2026.5",
}

# Release tag -> the CURRENT_SCHEMA_VERSION constant its own package carries.
CURRENT_SCHEMA_VERSIONS: dict[str, str] = {
    "2025.10.15": "0.1",
    "2025.11.20": "0.1",
    "2026.1.28": "2025.12",
    "2026.4.3": "2025.12",
    "2026.6.5": "2026.5",
}

LEAF_FILES = ("schema.json", "manifest.json")
RELEASE_TAG = re.compile(r"\d+\.\d+\.\d+(\.\d+)?")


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
    """Return the newest formal release in ``RELEASE_LINEAGE``."""
    return max(RELEASE_LINEAGE, key=release_key)


def lineage_labels() -> list[str]:
    """Return the keys of ``SCHEMA_VERSIONS`` from the tree without importing it."""
    return list(_version_constant("SCHEMA_VERSIONS"))


def registry_lineages() -> dict[str, str]:
    """Release tag -> schema_version for every registry entry that has one."""
    import yaml

    data = yaml.safe_load(REGISTRY.read_text(encoding="utf-8"))
    return {
        str(entry["tag"]): str(entry["schema_version"])
        for entry in data.get("versions", [])
        if entry.get("schema_version") is not None
    }


# ---------------------------------------------------------------------------
# Release environments
# ---------------------------------------------------------------------------


def pypi_release(version: str) -> dict:
    """Return the release's files and the --exclude-newer cut-off."""
    with urllib.request.urlopen(PYPI_JSON.format(version=version), timeout=60) as resp:  # noqa: S310
        data = json.load(resp)
    files = [
        {
            "filename": item["filename"],
            "sha256": item["digests"]["sha256"],
            "upload_time": item["upload_time_iso_8601"],
            "url": item["url"],
        }
        for item in data["urls"]
    ]
    if not files:
        raise FreezeFailure(f"supy {version} has no files on PyPI")
    last = max(
        dt.datetime.fromisoformat(f["upload_time"].replace("Z", "+00:00"))
        for f in files
    )
    cutoff = (last + dt.timedelta(hours=1)).replace(microsecond=0)
    return {"files": files, "exclude_newer": cutoff.strftime("%Y-%m-%dT%H:%M:%SZ")}


def _uv_install(python: Path, exclude_newer: str, *requirements, reinstall=()):
    command = ["uv", "pip", "install", "--quiet", "--python", str(python)]
    command += ["--exclude-newer", exclude_newer]
    for name in reinstall:
        command += ["--reinstall-package", name]
    subprocess.run([*command, *requirements], check=True)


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
        subprocess.run(
            ["uv", "venv", "--quiet", "--python", PYTHON, str(python.parents[1])],
            check=True,
        )
    _uv_install(python, release["exclude_newer"], "packaging")
    out = subprocess.run(
        [
            str(python),
            "-I",
            "-c",
            "from packaging import tags; print('\\n'.join(map(str, tags.sys_tags())))",
        ],
        check=True,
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
        with urllib.request.urlopen(chosen["url"], timeout=300) as resp:  # noqa: S310
            path.write_bytes(resp.read())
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
    return outputs[0]


# ---------------------------------------------------------------------------
# Leaves and the index
# ---------------------------------------------------------------------------


def read_pending() -> list[str]:
    """Return the ``pending`` list of the committed index (empty if none)."""
    if not INDEX.is_file():
        return []
    return list(json.loads(INDEX.read_text(encoding="utf-8")).get("pending", []))


def build_index(pending: list[str]) -> dict:
    """Return the index for the leaves on disk and the given pending tags."""
    lineages: dict[str, dict[str, str]] = {}
    for manifest_path in sorted(ARTEFACTS.glob("*/*/manifest.json")):
        release, lineage = manifest_path.parent.name, manifest_path.parent.parent.name
        lineages.setdefault(lineage, {})[release] = digest_bytes(
            manifest_path.read_bytes()
        )
    return {"lineages": lineages, "pending": sorted(set(pending), key=release_key)}


def freeze_release(version: str, work: Path) -> None:
    lineage = RELEASE_LINEAGE.get(version)
    if lineage is None:
        raise FreezeFailure(f"{version} is not a release in RELEASE_LINEAGE")
    if lineage not in lineage_labels():
        raise FreezeFailure(
            f"lineage {lineage!r} of {version} is not in SCHEMA_VERSIONS"
        )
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
    leaf = ARTEFACTS / lineage / version
    leaf.mkdir(parents=True, exist_ok=True)
    (leaf / "schema.json").write_bytes(schema_bytes)
    (leaf / "manifest.json").write_bytes(dump_json(manifest))
    pending = [tag for tag in read_pending() if tag != version]
    INDEX.write_bytes(dump_json(build_index(pending)))
    print(f"froze {version} as {lineage}/{version}: {len(schema_bytes)} bytes")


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
    newest = newest_release()
    frozen = {release for _, release in on_disk}
    for tag in pending:
        if tag != newest:
            problems.append(
                f"pending holds {tag}, which is not the newest formal release "
                f"({newest})"
            )
        if tag in frozen:
            problems.append(f"release {tag} is pending but already has an artefact")
    return problems


def check() -> list[str]:
    """Return integrity problems (empty when the artefacts are consistent)."""
    if not INDEX.is_file():
        return ["artefacts/index.json is missing"]
    problems: list[str] = []
    index = json.loads(INDEX.read_text(encoding="utf-8"))
    pending = _read_pending_entries(index, problems)
    if index != build_index(pending):
        problems.append("artefacts/index.json does not match the leaves on disk")
    if INDEX.read_bytes() != dump_json(index):
        problems.append("artefacts/index.json is not in canonical form")
    registry = registry_lineages()
    if registry != RELEASE_LINEAGE:
        problems.append(
            "RELEASE_LINEAGE does not match the schema_version entries of "
            f"registry.yaml: {sorted(set(registry.items()) ^ set(RELEASE_LINEAGE.items()))}"
        )
    known = lineage_labels()
    expected = {(lineage, release) for release, lineage in RELEASE_LINEAGE.items()}
    on_disk = {(p.parent.name, p.name) for p in ARTEFACTS.glob("*/*") if p.is_dir()}
    for lineage, release in sorted(on_disk - expected):
        problems.append(f"{lineage}/{release} is not a release in RELEASE_LINEAGE")
    problems += _pending_problems(pending, expected, on_disk)
    for lineage, release in sorted(on_disk & expected):
        leaf = ARTEFACTS / lineage / release
        if lineage not in known:
            problems.append(f"lineage label {lineage!r} is not in SCHEMA_VERSIONS")
        missing = [name for name in LEAF_FILES if not (leaf / name).is_file()]
        if missing:
            problems.append(f"{lineage}/{release}: missing {', '.join(missing)}")
            continue
        manifest_bytes = (leaf / "manifest.json").read_bytes()
        manifest = json.loads(manifest_bytes)
        if manifest_bytes != dump_json(manifest):
            problems.append(f"{lineage}/{release}/manifest.json is not canonical")
        data = (leaf / "schema.json").read_bytes()
        if digest_bytes(data) != manifest["files"]["schema.json"]:
            problems.append(f"{lineage}/{release}/schema.json: digest mismatch")
        schema = json.loads(data)
        if data != inner.canonical_bytes(schema):
            problems.append(f"{lineage}/{release}/schema.json is not canonical")
        left_open = inner.unclosed_objects(schema)
        if left_open:
            problems.append(
                f"{lineage}/{release}/schema.json leaves {len(left_open)} object "
                f"schemas open, first {left_open[0]}"
            )
        if manifest.get("current_schema_version") != CURRENT_SCHEMA_VERSIONS[release]:
            problems.append(
                f"{lineage}/{release}: current_schema_version "
                f"{manifest.get('current_schema_version')!r} is not "
                f"{CURRENT_SCHEMA_VERSIONS[release]!r}"
            )
    return problems


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--release", action="append", default=[], help="release tag")
    parser.add_argument("--check", action="store_true", help="check the artefacts")
    parser.add_argument(
        "--work-dir",
        type=Path,
        help="where release environments are built and reused (default: temporary)",
    )
    args = parser.parse_args(argv)
    if bool(args.release) == args.check:
        parser.error("give --release or --check")
    try:
        if args.check:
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
            for version in args.release:
                freeze_release(version, work)
    except FreezeFailure as exc:
        print(f"FAIL {exc}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
