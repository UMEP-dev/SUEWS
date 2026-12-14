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
``CURRENT_SCHEMA_VERSIONS``, if a pending release already has an
artefact, or if the input-form supplements do not cover the frozen
releases one to one, a supplement's bytes do not give the digest
``input_forms/index.json`` records, or its ``schema_sha256`` is not the
``schema.json`` digest of its release's manifest.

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

The manifest also records, under ``source``, a commit to export the
release's schema from and the evidence for it (``SOURCE_EVIDENCE``).
``wheel-commit-hash`` and ``release-build-run`` name the commit the
release was built from; ``wheel-build-time`` names a build commit inferred
from the wheel's build time. ``--release`` reads the commit from the
wheel's ``supy/_version_scm.py`` (``__commit_hash__``, evidence
``wheel-commit-hash``) and resolves it to a full SHA with git. For a wheel
that records no commit hash it infers one (evidence ``wheel-build-time``)
from the release's manylinux x86_64 wheel on PyPI (``reference_wheel``),
whatever the platform the freezer runs on: the files of a manylinux wheel
carry one zip timestamp, the build time on the runner's UTC clock, while
macOS and Windows wheels carry several. The inferred commit is the newest
first-parent commit of ``--base-ref`` committed at or before that time,
found by walking first-parent history from the tip (``git rev-list
--first-parent --min-age -n 1``), not by sorting on date. The timestamp
rule carries the inference: it was checked against the two releases with a
direct record of their build commit (2026.4.3 and 2026.6.5, on their
manylinux wheels), and is not proven. It rests on two premises: that the
release was built from the first-parent tip of the base ref, and that
committer dates order commits as they landed (merge-queue commits are
dated when queued). It names the wrong commit if either fails, for
example when a commit that leaves the packaged sources unchanged is
dated at or before the build time but landed after the checkout, or when
the release was built from a commit behind the tip; it also needs the
base ref fetched before the freeze. A workflow run record or a commit
hash in the wheel would settle it. The inferred commit is accepted only when every
source file in that wheel equals the file at that commit, apart from the
files generated at build time (``GENERATED_IN_WHEEL``); that check only
guards against a commit with different sources, since several consecutive
commits match each wheel. A manylinux wheel whose files carry more than one
timestamp is refused.
``--source-commit <full sha>`` overrides the inference, under the same
source check against the same wheel; a commit other than the inferred one
is recorded as ``sources-match-wheel``, which is not necessarily the build
commit (several commits can match, and the schema export is the same from
any of them).
The comparison runs from the wheel to the commit only: a commit may hold
package files the wheel does not ship (build helpers, and modules left out
of the install list), as the recorded commits do. ``release-build-run`` is
recorded by hand, for a commit identified from the release workflow's run
on the tag. For a release already frozen, ``--release`` carries the
committed ``source`` forward, whatever its evidence, and refuses a
``--source-commit`` (or a wheel commit) other than it unless ``--force``.

``--reexport`` fails closed: each frozen release's commit must already be
in the clone (nothing is fetched by SHA) and an ancestor of ``--base-ref``,
otherwise that is its one problem and none of its code is imported. It then
rebuilds the release's dependency environment (the release's wheel
installed with the manifest's dependency cut-off, then supy itself
removed), exports the schema from ``git archive`` of the recorded commit,
and fails unless the export reproduces the manifest's ``schema.json``
digest, which the committed ``schema.json`` must match too; a pydantic or
pydantic_core version other than the manifest's is a problem of its own.
It needs the network, ``uv`` and the full history of the base ref.
``--append-only BASE_REF`` fails if a file of a leaf present at the tip of
``BASE_REF`` has changed in any byte or gone, if ``index.json`` lost a
leaf or dropped a pending release whose leaf was not added, or if
``input_forms/index.json`` lost or changed a recorded release digest (new
entries may be appended, and each appended supplement must match its index
digest and its release's ``schema.json`` digest); a branch behind
a base that has since gained a leaf must be rebased first.

Usage
-----
    # a release: install its wheel from PyPI, verified by digest, and freeze it
    python scripts/data_model/freeze_configuration_schema.py --release 2026.6.5

    # integrity: index against leaves, pending rule, digests, canonical bytes,
    # closure, mapping, source record
    python scripts/data_model/freeze_configuration_schema.py --check

    # a release PR: add the new tag to the index's pending list, then --check
    python scripts/data_model/freeze_configuration_schema.py --mark-pending 2026.12.1

    # reproduce each stored schema from its recorded source commit
    python scripts/data_model/freeze_configuration_schema.py --reexport
    python scripts/data_model/freeze_configuration_schema.py --reexport 2026.6.5

    # released artefacts unchanged against a base
    python scripts/data_model/freeze_configuration_schema.py --append-only origin/master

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
from collections.abc import Callable
import datetime as dt
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tarfile
import tempfile
import urllib.error
import urllib.request
import zipfile

from jsonschema import SchemaError

REPO = Path(__file__).resolve().parents[2]
HERE = Path(__file__).resolve().parent
INNER = HERE / "freeze_configuration_schema_inner.py"
CONFIGURATION = REPO / "src" / "supy" / "data_model" / "configuration"
VERSION_FILE = CONFIGURATION / "version.py"
ARTEFACTS = CONFIGURATION / "artefacts"
INDEX = ARTEFACTS / "index.json"
# The input-form supplements keep their own digest index (gh#2734).
INPUT_FORMS_INDEX = "input_forms/index.json"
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
FULL_SHA = re.compile(r"[0-9a-f]{40}")
SHORT_SHA = re.compile(r"[0-9a-f]{7,40}")
DEFAULT_BASE_REF = "origin/master"

# Why a manifest's source commit is the one to export the release from:
#   wheel-commit-hash    the build commit: the wheel's supy/_version_scm.py
#                        names it (__commit_hash__), resolved to a full SHA
#                        with git;
#   release-build-run    the build commit: the release workflow's run on the
#                        tag built from it (recorded by hand, with the run
#                        named in the PR that recorded it);
#   wheel-build-time     a build commit inferred, not proven: the newest
#                        first-parent commit of the base ref committed at or
#                        before the build time of the release's manylinux
#                        x86_64 wheel (its one zip timestamp, read as UTC),
#                        found by walking first-parent history from the tip,
#                        not by a date sort (wheel_build_commit). It assumes
#                        the release was built from the first-parent tip and
#                        that committer dates order commits as they landed
#                        (merge-queue commits are dated when queued); either
#                        failing, or an unfetched base ref, can name the
#                        wrong commit. The wheel's sources must match it, which
#                        guards only against a commit with different
#                        sources. The rule was checked against the two
#                        releases with a direct record (2026.4.3 and
#                        2026.6.5, on their manylinux wheels);
#   sources-match-wheel  not necessarily the build commit: a commit given with
#                        --source-commit, other than the build-time one, whose
#                        sources match the wheel. Several commits can match,
#                        and the export is the same from any of them.
SOURCE_EVIDENCE = (
    "wheel-commit-hash",
    "release-build-run",
    "wheel-build-time",
    "sources-match-wheel",
)

# Files of a wheel's supy/ package that are written at build time, not taken
# from git, so they are left out when a wheel's sources are compared with a
# commit (a prefix ending in "/" names a directory). Every other source file
# must be in the commit with the same bytes.
GENERATED_IN_WHEEL = (
    "supy/_version_scm.py",
    "supy/supy_driver.py",
    "supy/_vendor/f90wrap/",
    "supy/knowledge/pack/current/manifest.json",
)
# The files of a wheel that count as its sources in that comparison.
WHEEL_SOURCE_SUFFIXES = (".py", ".json", ".yml", ".yaml")


class FreezeFailure(RuntimeError):
    """A release could not be frozen, or a check failed."""


def _load_module(path: Path):
    """Load source helpers without importing the installed SuPy package."""
    spec = importlib.util.spec_from_file_location(path.stem, path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


inner = _load_module(INNER)
frozen_schema = _load_module(CONFIGURATION / "frozen_schema.py")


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


def _download_wheel(work: Path, chosen: dict) -> Path:
    """Download ``chosen`` (a PyPI file) to ``work/wheels``, verified by digest."""
    path = work / "wheels" / chosen["filename"]
    path.parent.mkdir(parents=True, exist_ok=True)
    if not path.is_file() or _sha256(path) != chosen["sha256"]:
        path.write_bytes(_fetch(chosen["url"], chosen["filename"], 300))
    if _sha256(path) != chosen["sha256"]:
        raise FreezeFailure(f"{chosen['filename']}: sha256 does not match PyPI")
    return path


def reference_wheel_file(version: str, release: dict) -> dict:
    """Return the PyPI file the build commit is inferred from, whatever the platform.

    The release's manylinux x86_64 wheel for cp312, else its abi3 manylinux
    x86_64 wheel (the first by file name if several): manylinux wheels carry
    one zip timestamp, the build time, and other platforms' wheels do not.
    """
    linux = sorted(
        (
            f
            for f in release["files"]
            if f["filename"].endswith(".whl")
            and any(
                tag.split("-")[2].startswith("manylinux") and tag.endswith("_x86_64")
                for tag in _wheel_tags(f["filename"])
            )
        ),
        key=lambda f: f["filename"],
    )
    for wanted in ("cp312-cp312-", "-abi3-"):
        for f in linux:
            if any(wanted in tag for tag in _wheel_tags(f["filename"])):
                return f
    raise FreezeFailure(
        f"supy {version} has no cp312 or abi3 manylinux x86_64 wheel on PyPI, "
        "the wheel its build commit is inferred from"
    )


def reference_wheel(version: str, release: dict, work: Path) -> Path:
    """Download and verify ``reference_wheel_file``; return its path."""
    return _download_wheel(work, reference_wheel_file(version, release))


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
    path = _download_wheel(work, chosen)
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


# Runs the inner script against a release's source tree rather than an
# installed supy: a ``supy`` package object whose search path is the tree is
# put in ``sys.modules`` first, so ``import supy.data_model`` reads the tree
# and nothing runs ``supy/__init__.py`` (which needs the compiled driver).
# Arguments: the tree's ``supy`` directory, the release tag, the inner
# script, then the inner script's own arguments.
SOURCE_LAUNCHER = """\
import importlib.machinery, runpy, sys, types
root, version, inner = sys.argv[1:4]
spec = importlib.machinery.ModuleSpec("supy", None, is_package=True)
spec.submodule_search_locations = [root]
package = types.ModuleType("supy")
package.__path__ = [root]
package.__spec__ = spec
package.__version__ = version
package.__file__ = root + "/__init__.py"
sys.modules["supy"] = package
sys.argv = [inner, *sys.argv[4:]]
runpy.run_path(inner, run_name="__main__")
"""


def export(python: Path, source: tuple[Path, str] | None = None) -> tuple[bytes, dict]:
    """Export the closed schema in two separate processes; return bytes, record.

    Each run gets a clean environment (``PATH``, a temporary ``HOME`` and
    ``TMPDIR``) and ``-P -s`` (no script or user site directory on
    ``sys.path``). The two runs must write the same bytes.

    With ``source`` (the ``supy`` directory of a source tree and the release
    tag), the package is read from that tree through ``SOURCE_LAUNCHER``
    instead of the environment's installed supy.
    """
    launcher = (
        [] if source is None else ["-c", SOURCE_LAUNCHER, str(source[0]), source[1]]
    )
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
                    *launcher,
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
# Source commits
# ---------------------------------------------------------------------------


def _git(*args: str, data: bool = False) -> subprocess.CompletedProcess:
    """Run ``git -C REPO args``; the result is returned whatever its status."""
    try:
        return subprocess.run(
            ["git", "-C", str(REPO), *args],
            check=False,
            capture_output=True,
            text=not data,
        )
    except FileNotFoundError as exc:
        raise FreezeFailure("git is not on PATH") from exc


def resolve_commit(name: str) -> str | None:
    """Return the full SHA of commit ``name`` in this clone, or ``None``.

    ``None`` too when ``name`` is ambiguous; nothing is fetched.
    """
    proc = _git("rev-parse", "--verify", "--quiet", f"{name}^{{commit}}")
    sha = proc.stdout.strip() if proc.returncode == 0 else ""
    return sha if FULL_SHA.fullmatch(sha) else None


def is_shallow() -> bool:
    """Tell whether this clone is shallow (its history is cut off)."""
    proc = _git("rev-parse", "--is-shallow-repository")
    return proc.returncode == 0 and proc.stdout.strip() == "true"


def _history_hint(base_ref: str) -> str:
    return (
        f"; this clone is shallow, and the check needs the full history of {base_ref}"
        if is_shallow()
        else ""
    )


def missing_commit(sha: str, base_ref: str) -> str | None:
    """Return why commit ``sha`` is not in this clone, or ``None`` if it is.

    Nothing is fetched: a commit is only ever read from the history already
    fetched, so fetch ``base_ref`` (its full history) first.
    """
    if _git("cat-file", "-e", f"{sha}^{{commit}}").returncode == 0:
        return None
    return (
        f"commit {sha} is not in this clone; fetch the history of {base_ref} "
        "and retry (the freezer never fetches a commit by its SHA)"
        + _history_hint(base_ref)
    )


def ancestry_problem(sha: str, base_ref: str) -> str | None:
    """Return why ``sha`` is not an ancestor of ``base_ref``, or ``None``."""
    if resolve_commit(base_ref) is None:
        return f"base ref {base_ref} is not a commit in this clone"
    proc = _git("merge-base", "--is-ancestor", sha, base_ref)
    if proc.returncode == 0:
        return None
    if proc.returncode == 1:
        return f"commit {sha} is not an ancestor of {base_ref}" + _history_hint(
            base_ref
        )
    return (
        f"git merge-base --is-ancestor {sha} {base_ref} failed: {proc.stderr.strip()}"
    )


def archive_source(sha: str, dest: Path) -> Path:
    """Extract ``src/supy`` at commit ``sha`` under ``dest``; return its ``supy``."""
    archive = dest / "source.tar"
    proc = _git("archive", "--format=tar", "-o", str(archive), sha, "src/supy")
    if proc.returncode != 0:
        raise FreezeFailure(f"git archive {sha} src/supy failed: {proc.stderr.strip()}")
    tree = dest / "tree"
    with tarfile.open(archive) as tar:
        tar.extractall(tree, filter="data")
    archive.unlink()
    return tree / "src" / "supy"


def wheel_commit_hash(wheel: Path) -> str | None:
    """Return ``__commit_hash__`` of the wheel's ``supy/_version_scm.py``, if any.

    ``None`` when the file or the name is absent, and when the value is not a
    hexadecimal commit hash (a build without git writes such a placeholder);
    a file that is not readable Python with a literal value is refused.
    """
    try:
        with zipfile.ZipFile(wheel) as archive:
            text = archive.read("supy/_version_scm.py").decode("utf-8")
    except KeyError:
        return None
    except (OSError, zipfile.BadZipFile, UnicodeDecodeError) as exc:
        raise FreezeFailure(
            f"{wheel.name}: cannot read supy/_version_scm.py: {exc}"
        ) from exc
    try:
        for node in ast.parse(text).body:
            if isinstance(node, ast.Assign) and any(
                isinstance(target, ast.Name) and target.id == "__commit_hash__"
                for target in node.targets
            ):
                value = ast.literal_eval(node.value)
                break
        else:
            return None
    except (SyntaxError, ValueError, TypeError) as exc:
        raise FreezeFailure(
            f"{wheel.name}: supy/_version_scm.py does not give __commit_hash__ "
            f"as a literal: {exc}"
        ) from exc
    if isinstance(value, str) and SHORT_SHA.fullmatch(value):
        return value
    return None


def _is_generated(name: str) -> bool:
    return any(
        name.startswith(entry) if entry.endswith("/") else name == entry
        for entry in GENERATED_IN_WHEEL
    )


def wheel_source_differences(wheel: Path, source: Path) -> list[str]:
    """Return the wheel's source files that differ from the tree at ``source``.

    ``source`` is a ``src/supy`` directory, as ``archive_source`` returns.
    A source file is any ``WHEEL_SOURCE_SUFFIXES`` file under ``supy/``
    outside ``GENERATED_IN_WHEEL``; one missing from the tree is reported
    with ``(absent at the commit)``.
    """
    differing = []
    with zipfile.ZipFile(wheel) as archive:
        for name in sorted(archive.namelist()):
            if not (
                name.startswith("supy/")
                and name.endswith(WHEEL_SOURCE_SUFFIXES)
                and not _is_generated(name)
            ):
                continue
            path = source.parent / name
            if not path.is_file():
                differing.append(f"{name} (absent at the commit)")
            elif path.read_bytes() != archive.read(name):
                differing.append(name)
    return differing


def wheel_build_time(wheel: Path) -> dt.datetime:
    """Return the wheel's build time: the one timestamp all its zip entries carry.

    Meant for a manylinux wheel (``reference_wheel``), whose files carry one
    zip timestamp, the build time; macOS and Windows wheels carry several.
    The timestamp is read as UTC (the runners' clock). A wheel whose entries
    carry more than one timestamp is refused, because which of them is the
    build time cannot be told.
    """
    try:
        with zipfile.ZipFile(wheel) as archive:
            stamps = {info.date_time for info in archive.infolist()}
    except (OSError, zipfile.BadZipFile) as exc:
        raise FreezeFailure(f"{wheel.name}: cannot read the wheel: {exc}") from exc
    if len(stamps) != 1:
        raise FreezeFailure(
            f"{wheel.name}: its files carry {len(stamps)} different timestamps, "
            "so its build time cannot be read"
        )
    return dt.datetime(*stamps.pop(), tzinfo=dt.UTC)


def wheel_build_commit(wheel: Path, base_ref: str) -> str:
    """Return the build commit inferred from the wheel's build time.

    The newest first-parent commit of ``base_ref`` whose committer date is
    at or before ``wheel_build_time``: the first such commit met walking
    first-parent history from the tip, not a date sort. Refused when there
    is none; a warning, not a failure, when it is the tip of ``base_ref``,
    which may then be stale.
    """
    built = wheel_build_time(wheel)
    if resolve_commit(base_ref) is None:
        raise FreezeFailure(
            f"cannot infer the build commit of {wheel.name}: base ref {base_ref} "
            "is not a commit in this clone"
        )
    proc = _git(
        "rev-list",
        "--first-parent",
        "-n",
        "1",
        f"--min-age={int(built.timestamp())}",
        base_ref,
        "--",
    )
    commit = proc.stdout.strip() if proc.returncode == 0 else ""
    if not FULL_SHA.fullmatch(commit):
        raise FreezeFailure(
            f"no first-parent commit of {base_ref} was made at or before "
            f"{built:%Y-%m-%dT%H:%M:%SZ}, when {wheel.name} was built"
            + _history_hint(base_ref)
        )
    if commit == resolve_commit(base_ref):
        print(
            f"warning: the build commit inferred for {wheel.name} is the tip of "
            f"{base_ref}; fetch {base_ref} if it may be stale",
            file=sys.stderr,
        )
    return commit


def _require_matching_sources(wheel: Path, commit: str, base_ref: str) -> None:
    """Refuse ``commit`` unless the wheel's sources match it."""
    problem = missing_commit(commit, base_ref)
    if problem is not None:
        raise FreezeFailure(problem)
    with tempfile.TemporaryDirectory(prefix="freeze-source-") as tmp:
        differing = wheel_source_differences(wheel, archive_source(commit, Path(tmp)))
    if differing:
        raise FreezeFailure(
            f"the sources in {wheel.name} do not match commit {commit}: "
            f"{len(differing)} files differ, first {', '.join(differing[:5])}"
        )


def release_source(
    wheel: Path,
    source_commit: str | None = None,
    committed: dict | None = None,
    force: bool = False,
    base_ref: str = DEFAULT_BASE_REF,
    reference: Callable[[], Path] | None = None,
) -> dict:
    """Return the manifest's ``source`` record for the release built as ``wheel``.

    For a release already frozen, ``committed`` is its manifest's record,
    and it is carried forward as it is, whatever its evidence. Only with
    ``force`` is it replaced; without, a ``source_commit``, or a commit the
    wheel names, other than the committed one is refused.

    Otherwise the commit the wheel names is used when there is one
    (``wheel-commit-hash``), and ``source_commit`` must then agree with it.
    For a wheel that names none, the build commit is inferred from the build
    time of the reference wheel (``reference()``, the release's manylinux
    wheel; ``wheel`` itself when ``reference`` is None) with
    ``wheel_build_commit`` on ``base_ref``, and accepted when the reference
    wheel's sources match it (``wheel-build-time``). ``source_commit``, a
    full SHA already in this clone, overrides that inference when its
    sources match the reference wheel; it is recorded as ``wheel-build-time`` when it
    is the inferred commit and as ``sources-match-wheel`` otherwise. Nothing
    is guessed or fetched: a commit that git cannot resolve, or resolves
    ambiguously, is refused.
    """
    short = wheel_commit_hash(wheel)
    full = None
    if short is not None:
        full = resolve_commit(short)
        if full is None or not full.startswith(short):
            raise FreezeFailure(
                f"{wheel.name} was built from commit {short}, which git cannot "
                f"resolve to one commit in this clone; fetch {base_ref} and retry"
            )
    if committed is not None and not force:
        for name, commit in (("--source-commit", source_commit), (wheel.name, full)):
            if commit is not None and commit != committed["commit"]:
                raise FreezeFailure(
                    f"{name} names commit {commit}, but the committed source of "
                    f"this release is {committed['commit']}; a released artefact "
                    "never changes, so give --force only to fix it"
                )
        return dict(committed)
    if full is not None:
        if source_commit is not None and source_commit != full:
            raise FreezeFailure(
                f"--source-commit {source_commit} is not the commit {full} that "
                f"{wheel.name} records"
            )
        return {"commit": full, "evidence": "wheel-commit-hash"}
    built = wheel if reference is None else reference()
    if source_commit is None:
        commit = wheel_build_commit(built, base_ref)
        _require_matching_sources(built, commit, base_ref)
        return {"commit": commit, "evidence": "wheel-build-time"}
    if not FULL_SHA.fullmatch(source_commit):
        raise FreezeFailure(
            f"--source-commit {source_commit!r} is not a full 40-character commit "
            "SHA (see git rev-parse)"
        )
    _require_matching_sources(built, source_commit, base_ref)
    try:
        inferred = wheel_build_commit(built, base_ref)
    except FreezeFailure:
        inferred = None
    evidence = (
        "wheel-build-time" if inferred == source_commit else "sources-match-wheel"
    )
    return {"commit": source_commit, "evidence": evidence}


# ---------------------------------------------------------------------------
# Leaves and the index
# ---------------------------------------------------------------------------


def read_pending() -> list[str]:
    """Return the committed index's ``pending`` tags, refusing a malformed index."""
    if not INDEX.is_file():
        return []
    problems: list[str] = []
    try:
        index = frozen_schema._loads_unique_json(INDEX.read_bytes(), "artefacts/index.json")
    except frozen_schema.FrozenSchemaError as exc:
        raise FreezeFailure(str(exc)) from exc
    pending = _read_pending_entries(index, problems)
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


def _committed_source(lineage: str, version: str) -> dict | None:
    """Return the ``source`` record of the release's committed leaf, if any."""
    path = ARTEFACTS / lineage / version / "manifest.json"
    manifest = _read_json(path.read_bytes()) if path.is_file() else None
    source = manifest.get("source") if isinstance(manifest, dict) else None
    return source if source is not None and not source_problems(source) else None


def prepare_release(
    version: str,
    work: Path,
    source_commit: str | None = None,
    force: bool = False,
    base_ref: str = DEFAULT_BASE_REF,
) -> tuple[str, bytes, bytes]:
    """Export one release; return its lineage, schema bytes and manifest bytes.

    Nothing under ``ARTEFACTS`` is written here. The ``source`` record comes
    from ``release_source``: the committed one for a release already frozen
    (replaced only with ``force``), otherwise the wheel's commit, or the
    build commit inferred from the release's manylinux wheel, or
    ``source_commit``.
    """
    lineage = release_lineage(version)
    release = pypi_release(version)
    python, wheel = install_release(version, work, release)
    source = release_source(
        work / "wheels" / wheel["filename"],
        source_commit,
        committed=_committed_source(lineage, version),
        force=force,
        base_ref=base_ref,
        reference=lambda: reference_wheel(version, release, work),
    )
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
        "source": source,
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
# same schema; every other field describes the release. ``source`` is one of
# those: it names the commit ``--reexport`` reproduces the schema from, so a
# new export naming another commit is a change to the release, refused
# without ``--force``, not an environment record kept quietly.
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
    old = _release_fields(frozen_schema._loads_unique_json(old_manifest_bytes, "manifest.json"))
    new = _release_fields(frozen_schema._loads_unique_json(manifest_bytes, "manifest.json"))
    fields = sorted(key for key in set(old) | set(new) if old.get(key) != new.get(key))
    if fields:
        release.append(f"manifest.json ({', '.join(fields)})")
    return release, not fields


def freeze_releases(
    versions: list[str],
    work: Path,
    force: bool = False,
    source_commit: str | None = None,
    base_ref: str = DEFAULT_BASE_REF,
) -> None:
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
    if source_commit is not None and len(versions) != 1:
        raise FreezeFailure("--source-commit applies to one --release only")
    prepared = {
        version: prepare_release(version, work, source_commit, force, base_ref)
        for version in versions
    }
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
        return frozen_schema._loads_unique_json(data, "frozen artefact")
    except frozen_schema.FrozenSchemaError:
        return None


def source_problems(source) -> list[str]:
    """Check a manifest's ``source`` record: a full commit SHA and its evidence."""
    if source is None:
        return ["no source (the commit the schema is exported from)"]
    if not (isinstance(source, dict) and set(source) == {"commit", "evidence"}):
        return ["source is not an object with exactly commit and evidence"]
    problems = []
    commit = source["commit"]
    if not (isinstance(commit, str) and FULL_SHA.fullmatch(commit)):
        problems.append(f"source commit {commit!r} is not a full 40-character SHA")
    if source["evidence"] not in SOURCE_EVIDENCE:
        problems.append(
            f"source evidence {source['evidence']!r} is not one of "
            f"{', '.join(SOURCE_EVIDENCE)}"
        )
    return problems


def _leaf_problems(lineage: str, release: str) -> list[str]:
    """Check one leaf: files, canonical bytes, path, digests, closure, versions."""
    leaf = ARTEFACTS / lineage / release
    missing = [name for name in LEAF_FILES if not (leaf / name).is_file()]
    extra = sorted(p.name for p in leaf.iterdir() if p.name not in LEAF_FILES)
    problems = (
        [
            f"{lineage}/{release}: holds files other than {', '.join(LEAF_FILES)}: "
            f"{', '.join(extra)}"
        ]
        if extra
        else []
    )
    if missing:
        return [*problems, f"{lineage}/{release}: missing {', '.join(missing)}"]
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
    problems += [
        f"{lineage}/{release}/manifest.json: {problem}"
        for problem in source_problems(manifest.get("source"))
    ]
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
        index = frozen_schema._loads_unique_json(INDEX.read_bytes(), "artefacts/index.json")
    except frozen_schema.FrozenSchemaError as exc:
        return [str(exc)]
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


def _supplement_schema(lineage: str, release: str) -> tuple[str, dict, dict]:
    """Verify the manifest against the frozen bytes even in append-only mode."""
    manifest_path = ARTEFACTS / lineage / release / "manifest.json"
    try:
        manifest = _read_json(manifest_path.read_bytes())
        schema_data = manifest_path.with_name("schema.json").read_bytes()
    except OSError as exc:
        raise ValueError(f"cannot verify manifest.json schema digest: {exc}") from exc
    files = manifest.get("files") if isinstance(manifest, dict) else None
    expected = files.get("schema.json") if isinstance(files, dict) else None
    if expected != digest_bytes(schema_data):
        raise ValueError("missing or invalid schema.json digest in manifest.json")
    schema = _read_json(schema_data)
    definitions = schema.get("$defs", {}) if isinstance(schema, dict) else None
    if not isinstance(definitions, dict):
        raise ValueError("invalid frozen schema definitions")
    return expected, schema, manifest


_check_local_refs = frozen_schema.check_local_refs


def supplement_problems(release: str, digest, lineage: str | None) -> list[str]:
    """Check one input-form supplement against its index digest and its release.

    The file's bytes must give the digest ``input_forms/index.json`` records,
    and its ``schema_sha256`` must be the ``schema.json`` digest in the frozen
    release's manifest (``lineage`` is that release's lineage, or ``None``
    when no leaf is frozen for it).
    """
    name = f"input_forms/{release}.json"
    path = ARTEFACTS / name
    if not path.is_file():
        return [f"{name} is missing ({INPUT_FORMS_INDEX} lists it)"]
    data = path.read_bytes()
    if digest_bytes(data) != digest:
        return [f"{name}: digest does not match {INPUT_FORMS_INDEX}"]
    if lineage is None:
        return [f"{name}: {release} has no frozen artefact"]
    try:
        expected, schema, manifest = _supplement_schema(lineage, release)
    except ValueError as exc:
        return [f"{name}: {exc}"]
    forms = _read_json(data)
    problems = []
    if not isinstance(forms, dict):
        return [f"{name} is not a JSON object"]
    if forms.get("release") != release:
        problems.append(f"{name}: release is {forms.get('release')!r}, not {release}")
    if forms.get("package") != manifest.get("package"):
        problems.append(f"{name}: package does not match the frozen wheel")
    if forms.get("schema_sha256") != expected:
        problems.append(
            f"{name}: schema_sha256 does not match {lineage}/{release}/manifest.json"
        )
    problems.extend(
        f"{name}: {error}" for error in frozen_schema.input_section_errors(forms, schema.get("$defs", {}))
    )
    if not problems:
        try:
            _check_local_refs(schema)
            assembled = frozen_schema.assemble_input_schema(schema, forms)
            _check_local_refs(assembled)
            frozen_schema._ReleaseMatcher(assembled, forms["rules"])
        except SchemaError as exc:
            problems.append(f"{name}: invalid input schema: {exc.message}")
        except ValueError as exc:
            problems.append(f"{name}: {exc}")
    return problems


def _read_input_forms_index(problems: list[str]) -> dict | None:
    """Return ``input_forms/index.json`` as a release -> digest map, or None."""
    path = ARTEFACTS / INPUT_FORMS_INDEX
    if not path.is_file():
        problems.append(f"{INPUT_FORMS_INDEX} is missing")
        return None
    index = _read_json(path.read_bytes())
    if not isinstance(index, dict) or not all(
        isinstance(v, str) for v in index.values()
    ):
        problems.append(f"{INPUT_FORMS_INDEX} is not a JSON object of release digests")
        return None
    return index


def input_forms_problems() -> list[str]:
    """Check that every frozen release has one supplement, intact and its own.

    Coverage is two-way: every leaf on disk has an index entry, every index
    entry has a leaf, and every supplement file on disk is listed. Each
    listed supplement then passes ``supplement_problems``.
    """
    problems: list[str] = []
    leaves = frozen_leaves(problems)
    index = _read_input_forms_index(problems)
    if index is None:
        return problems
    listed = {
        p.stem for p in (ARTEFACTS / "input_forms").glob("*.json") if p.name != "index.json"
    }
    for release in sorted(set(leaves) - set(index)):
        problems.append(f"{INPUT_FORMS_INDEX} has no entry for frozen release {release}")
    for release in sorted(listed - set(index)):
        problems.append(f"input_forms/{release}.json is not listed in {INPUT_FORMS_INDEX}")
    for release in sorted(index):
        problems += supplement_problems(release, index[release], leaves.get(release))
    return problems


# ---------------------------------------------------------------------------
# Re-export from the source commit
# ---------------------------------------------------------------------------


def frozen_leaves(problems: list[str]) -> dict[str, str]:
    """Index leaves by release, reporting tags shared by multiple lineages."""
    leaves = {}
    for leaf in sorted(ARTEFACTS.glob("*/*")):
        if not leaf.is_dir():
            continue
        release, lineage = leaf.name, leaf.parent.name
        if release in leaves:
            problems.append(
                f"duplicate release {release} in lineages {leaves[release]} and {lineage}"
            )
        else:
            leaves[release] = lineage
    return leaves


def reexport_environment(release: str, manifest: dict, work: Path) -> Path:
    """Build the release's dependency environment; return its interpreter.

    The release's own wheel is installed as ``--release`` installs it, with
    the manifest's dependency cut-off, and then supy itself is removed, so
    the export can read the package only from the source tree.
    """
    found = pypi_release(release)
    found["exclude_newer"] = manifest["package"]["exclude_newer"]
    python, _ = install_release(release, work, found)
    _run(["uv", "pip", "uninstall", "--quiet", "--python", str(python), "supy"])
    return python


def environment_versions(python: Path) -> dict[str, str]:
    """Return the pydantic and pydantic_core versions ``python`` imports."""
    code = (
        "import json, pydantic, pydantic_core; print(json.dumps({'pydantic': "
        "pydantic.VERSION, 'pydantic_core': pydantic_core.__version__}))"
    )
    out = _run([str(python), "-I", "-c", code], capture_output=True, text=True)
    return json.loads(out.stdout)


def reexport_problems(
    label: str,
    manifest: dict,
    versions: dict[str, str],
    schema_bytes: bytes,
    record: dict,
) -> list[str]:
    """Compare a re-export with the manifest of its leaf; return the problems.

    The environment's pydantic versions, the ``schema.json`` digest and the
    record of the release itself (``current_schema_version``, ``bases``,
    ``opened_before_closing``) are each reported on their own line.
    """
    problems = [
        f"{label}: the environment has {name} {versions.get(name)}, the manifest "
        f"records {manifest.get(name)}"
        for name in ("pydantic", "pydantic_core")
        if versions.get(name) != manifest.get(name)
    ]
    commit = manifest["source"]["commit"]
    digest = digest_bytes(schema_bytes)
    stored = manifest["files"]["schema.json"]
    if digest != stored:
        problems.append(
            f"{label}: schema.json digest mismatch: the re-export from {commit} "
            f"gives {digest}, the manifest records {stored}"
        )
    problems += [
        f"{label}: {key} of the re-export from {commit} differs from the manifest"
        for key in ("current_schema_version", "bases", "opened_before_closing")
        if record.get(key) != manifest.get(key)
    ]
    return problems


def _reexport_manifest_problems(manifest) -> list[str]:
    """Return what a manifest lacks for ``--reexport`` to compare with it."""
    if not isinstance(manifest, dict):
        return ["manifest.json is not a JSON object"]
    problems = [
        f"manifest.json: {problem}"
        for problem in source_problems(manifest.get("source"))
    ]
    fields = {
        "files.schema.json": (manifest.get("files") or {}).get("schema.json")
        if isinstance(manifest.get("files"), dict)
        else None,
        "package.exclude_newer": (manifest.get("package") or {}).get("exclude_newer")
        if isinstance(manifest.get("package"), dict)
        else None,
        "pydantic": manifest.get("pydantic"),
        "pydantic_core": manifest.get("pydantic_core"),
    }
    problems += [
        f"manifest.json: {name} is missing or not a string"
        for name, value in fields.items()
        if not isinstance(value, str)
    ]
    return problems


def reexport_release(
    lineage: str, release: str, work: Path, base_ref: str
) -> list[str]:
    """Re-export one frozen release from its source commit; return the problems.

    Fails closed: the commit must already be in this clone (nothing is
    fetched) and an ancestor of ``base_ref``, or no code of it is imported
    and the release's only problem is that one. The committed
    ``schema.json`` must match the manifest's digest too, so that a
    reproduced digest means the file on disk is reproduced.
    """
    label = f"{lineage}/{release}"
    leaf = ARTEFACTS / lineage / release
    manifest = _read_json((leaf / "manifest.json").read_bytes())
    problems = [f"{label}/{p}" for p in _reexport_manifest_problems(manifest)]
    if problems:
        return problems
    commit = manifest["source"]["commit"]
    refused = missing_commit(commit, base_ref) or ancestry_problem(commit, base_ref)
    if refused is not None:
        return [f"{label}: {refused}"]
    stored = manifest["files"]["schema.json"]
    on_disk = leaf / "schema.json"
    if not on_disk.is_file() or digest_bytes(on_disk.read_bytes()) != stored:
        problems.append(
            f"{label}/schema.json on disk does not match the manifest's digest {stored}"
        )
    python = reexport_environment(release, manifest, work)
    versions = environment_versions(python)
    with tempfile.TemporaryDirectory(prefix="freeze-reexport-") as tmp:
        root = archive_source(commit, Path(tmp))
        schema_bytes, record = export(python, source=(root, release))
    return problems + reexport_problems(label, manifest, versions, schema_bytes, record)


def reexport(releases: list[str], work: Path, base_ref: str) -> list[str]:
    """Re-export ``releases`` (every frozen one when empty); return the problems."""
    problems = []
    leaves = frozen_leaves(problems)
    if problems:
        return problems
    chosen = releases or sorted(leaves, key=release_key)
    for release in chosen:
        if release not in leaves:
            problems.append(f"{release} has no frozen artefact")
            continue
        try:
            found = reexport_release(leaves[release], release, work, base_ref)
        except FreezeFailure as exc:
            found = [f"{leaves[release]}/{release}: {exc}"]
        problems += found
        if not found:
            print(f"re-export of {leaves[release]}/{release} reproduces schema.json")
    return problems


# ---------------------------------------------------------------------------
# Append-only against a base
# ---------------------------------------------------------------------------


def _index_leaves(index) -> set[tuple[str, str]]:
    lineages = index.get("lineages") if isinstance(index, dict) else None
    if not isinstance(lineages, dict):
        return set()
    return {
        (lineage, release)
        for lineage, releases in lineages.items()
        if isinstance(releases, dict)
        for release in releases
    }


def _index_pending(index) -> set[str]:
    pending = index.get("pending") if isinstance(index, dict) else None
    return (
        {tag for tag in pending if isinstance(tag, str)}
        if isinstance(pending, list)
        else set()
    )


def _index_lineage_sets(index) -> dict[str, set[str]]:
    lineages = index.get("lineages") if isinstance(index, dict) else None
    if not isinstance(lineages, dict):
        return {}
    return {
        lineage: set(releases)
        for lineage, releases in lineages.items()
        if isinstance(lineage, str) and isinstance(releases, dict)
    }


def _valid_lineage_name(name: object) -> bool:
    return (
        isinstance(name, str)
        and bool(name.strip())
        and name != "."
        and not any(bad in name for bad in ("/", "\\", "..", "\0"))
    )


def _lineage_renames(old: dict, new: dict) -> dict[tuple[str, str], str]:
    """Return ``{(old_lineage, release): new_lineage}`` for pure lineage-directory renames.

    Requires a strict 1-to-1 bijection between removed lineage directories and
    newly introduced lineage directories whose release sets are identical, with
    every moved release appearing in no other lineage. Merges into existing
    lineages, merges of two lineages, splits, and duplicate releases are rejected.
    """
    old_sets, new_sets = _index_lineage_sets(old), _index_lineage_sets(new)
    new_by_release: dict[str, set[str]] = {}
    for lineage, releases in new_sets.items():
        for release in releases:
            new_by_release.setdefault(release, set()).add(lineage)
    removed = {lin: rels for lin, rels in old_sets.items() if lin not in new_sets and rels}
    added = {lin: rels for lin, rels in new_sets.items() if lin not in old_sets and rels}
    matched_new: set[str] = set()
    renames: dict[tuple[str, str], str] = {}
    for old_lineage, old_releases in sorted(removed.items()):
        candidates = [
            new_lineage
            for new_lineage, new_releases in added.items()
            if new_releases == old_releases
            and _valid_lineage_name(new_lineage)
            and all(new_by_release.get(r) == {new_lineage} for r in old_releases)
        ]
        if len(candidates) != 1 or candidates[0] in matched_new:
            continue
        new_lineage = candidates[0]
        matched_new.add(new_lineage)
        for release in old_releases:
            renames[old_lineage, release] = new_lineage
    return renames


def index_append_problems(old_bytes: bytes, base_ref: str) -> list[str]:
    """Compare ``index.json`` with its bytes at the base, by meaning.

    Every leaf the base lists must still be listed (its digest is tied to
    the leaf by ``--check``), or moved via a pure 1-to-1 lineage-directory
    bijection whose bytes and manifest are verified by ``append_only_problems``.
    A release may leave ``pending`` only when its leaf is newly added. Added
    leaves and added pending tags (``--mark-pending``) are allowed.
    """
    old = _read_json(old_bytes)
    if not isinstance(old, dict):
        return [f"index.json at {base_ref} is not a readable JSON object"]
    new = _read_json(INDEX.read_bytes()) if INDEX.is_file() else None
    if not isinstance(new, dict):
        return [f"index.json is missing or not a JSON object (it is one at {base_ref})"]
    old_leaves, new_leaves = _index_leaves(old), _index_leaves(new)
    renames = _lineage_renames(old, new)
    problems = [
        f"index.json no longer lists {lineage}/{release}, which it lists at {base_ref}"
        for lineage, release in sorted(old_leaves - new_leaves)
        if (lineage, release) not in renames
    ]
    old_releases = {release for _, release in old_leaves}
    added = {release for _, release in new_leaves} - old_releases
    problems += [
        f"index.json drops {tag} from pending, but no leaf for {tag} is added"
        for tag in sorted(_index_pending(old) - _index_pending(new), key=release_key)
        if tag not in added
    ]
    return problems


def _renamed_manifest_problems(
    old_bytes: bytes,
    new_bytes: bytes,
    *,
    old_sub: str,
    new_sub: str,
    new_lineage: str,
    release: str,
    new_index: dict,
    base_ref: str,
) -> list[str]:
    """Verify a renamed leaf's manifest differs only in its lineage ``label``."""
    old_manifest = _read_json(old_bytes)
    new_manifest = _read_json(new_bytes)
    if not isinstance(old_manifest, dict) or not isinstance(new_manifest, dict):
        return [
            f"{new_sub} is not a readable JSON object after rename from {base_ref}:{old_sub}"
        ]
    if new_manifest.get("label") != new_lineage:
        return [
            f"{new_sub} label is {new_manifest.get('label')!r}, expected {new_lineage!r}"
        ]
    if new_bytes != dump_json(new_manifest):
        return [
            f"{new_sub} is not canonical JSON after rename from {base_ref}:{old_sub}"
        ]
    old_body = {k: v for k, v in old_manifest.items() if k != "label"}
    new_body = {k: v for k, v in new_manifest.items() if k != "label"}
    if new_body != old_body:
        return [
            f"{new_sub} changes fields other than 'label' relative to {base_ref}:{old_sub}; "
            "a lineage rename may only update manifest.label"
        ]
    recorded = new_index.get("lineages", {}).get(new_lineage, {}).get(release)
    actual = digest_bytes(new_bytes)
    if recorded != actual:
        return [
            f"index.json digest for renamed {new_lineage}/{release} ({recorded!r}) "
            f"does not match {new_sub} ({actual})"
        ]
    return []


def input_forms_append_problems(old_bytes: bytes, base_ref: str) -> list[str]:
    """Compare ``input_forms/index.json`` with its bytes at the base, by meaning.

    Every release digest the base records must still be recorded with the
    same digest; new release entries may be appended, as for ``index.json``.
    """
    old = _read_json(old_bytes)
    path = ARTEFACTS / INPUT_FORMS_INDEX
    new = _read_json(path.read_bytes()) if path.is_file() else None
    if not isinstance(new, dict):
        return [
            f"{INPUT_FORMS_INDEX} is missing or not a JSON object "
            f"(it is one at {base_ref})"
        ]
    if not isinstance(old, dict):
        return [f"{INPUT_FORMS_INDEX} at {base_ref} is not a readable JSON object"]
    problems = []
    for release in sorted(old):
        if release not in new:
            problems.append(
                f"{INPUT_FORMS_INDEX} no longer lists {release}, "
                f"which it lists at {base_ref}"
            )
        elif new[release] != old[release]:
            problems.append(
                f"{INPUT_FORMS_INDEX} changes the digest of {release} recorded "
                f"at {base_ref}; a released supplement never changes"
            )
    return problems


def _renamed_leaf_problems(
    sub: str,
    old: bytes,
    new_lineage: str,
    new_index: dict,
    base_ref: str,
) -> list[str]:
    """Verify one file from a renamed lineage leaf against its base bytes."""
    _, release, filename = sub.split("/")
    new_sub = f"{new_lineage}/{release}/{filename}"
    target = ARTEFACTS / new_lineage / release / filename
    if not target.is_file():
        return [
            f"{sub} is at {base_ref} (renamed to {new_sub}) but {new_sub} is missing"
        ]
    new_bytes = target.read_bytes()
    if filename == "manifest.json":
        return _renamed_manifest_problems(
            old,
            new_bytes,
            old_sub=sub,
            new_sub=new_sub,
            new_lineage=new_lineage,
            release=release,
            new_index=new_index,
            base_ref=base_ref,
        )
    if new_bytes != old:
        return [
            f"{new_sub} differs from {base_ref}:{sub}; "
            "a renamed artefact must keep identical bytes"
        ]
    return []


def _base_lineage_renames(
    base_ref: str, rel: str, new_index: object
) -> dict[tuple[str, str], str]:
    """Resolve pure 1-to-1 lineage renames between ``base_ref`` and disk."""
    if not isinstance(new_index, dict):
        return {}
    shown_index = _git("show", f"{base_ref}:{rel}/index.json", data=True)
    if shown_index.returncode != 0:
        return {}
    old_index = _read_json(shown_index.stdout)
    return _lineage_renames(old_index, new_index) if isinstance(old_index, dict) else {}


def append_only_problems(base_ref: str) -> list[str]:
    """Return how the artefacts change what ``base_ref`` holds, beyond additions.

    Every file under ``ARTEFACTS`` at ``base_ref`` must be on disk with the
    same bytes, except ``index.json`` and ``input_forms/index.json``, which
    are compared by meaning (``index_append_problems`` and
    ``input_forms_append_problems``), and pure 1-to-1 lineage-directory
    renames where ``schema.json`` (and any other non-manifest files) keep
    identical bytes and ``manifest.json`` changes only its ``label`` field.
    The current tree also needs complete, valid supplements for all frozen
    leaves. The comparison is with the tip of ``base_ref``: a branch behind
    a base that has since gained a leaf lacks that leaf and fails until it
    is rebased onto the base.
    """
    if resolve_commit(base_ref) is None:
        return [f"base ref {base_ref} is not a commit in this clone"]
    rel = ARTEFACTS.relative_to(REPO).as_posix()
    listing = _git("ls-tree", "-r", "-z", "--name-only", base_ref, "--", rel)
    if listing.returncode != 0:
        return [f"git ls-tree {base_ref} -- {rel} failed: {listing.stderr.strip()}"]
    problems = input_forms_problems()
    new_index = _read_json(INDEX.read_bytes()) if INDEX.is_file() else None
    renames = _base_lineage_renames(base_ref, rel, new_index)
    for old_lineage, new_lineage in sorted(
        {(old_lin, new_lin) for (old_lin, _), new_lin in renames.items()}
    ):
        if (ARTEFACTS / old_lineage).exists():
            problems.append(
                f"{old_lineage} still exists alongside renamed {new_lineage}"
            )
    for name in sorted(n for n in listing.stdout.split("\0") if n):
        sub = name[len(rel) + 1 :]
        shown = _git("show", f"{base_ref}:{name}", data=True)
        if shown.returncode != 0:
            problems.append(f"{sub}: cannot be read at {base_ref}")
            continue
        old = shown.stdout
        if sub == "index.json":
            problems += index_append_problems(old, base_ref)
            continue
        if sub == INPUT_FORMS_INDEX:
            problems += input_forms_append_problems(old, base_ref)
            continue
        parts = sub.split("/")
        if len(parts) == 3 and (parts[0], parts[1]) in renames:
            problems += _renamed_leaf_problems(
                sub, old, renames[parts[0], parts[1]], new_index, base_ref
            )
            continue
        path = ARTEFACTS / sub
        if not path.is_file():
            problems.append(f"{sub} is at {base_ref} but is gone")
        elif path.read_bytes() != old:
            problems.append(
                f"{sub} differs from {base_ref}; a released artefact never changes"
            )
    return problems


def _check_report(supplements: bool) -> tuple[list[str], str]:
    """Return the problems and success line of ``--check`` or ``--mark-pending``.

    ``--check`` also checks the input-form supplements; ``check()`` does not,
    because ``--release`` runs it before a new leaf can have its supplement.
    """
    if supplements:
        return (
            check() + input_forms_problems(),
            "frozen configuration schemas and input-form supplements: OK",
        )
    return check(), "frozen configuration schemas: OK"


def _report(problems: list[str], ok: str) -> int:
    for problem in problems:
        print(f"FAIL {problem}", file=sys.stderr)
    if problems:
        return 1
    print(ok)
    return 0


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
        "--reexport",
        nargs="*",
        metavar="RELEASE",
        help=(
            "re-export frozen releases (default: all) from the commit each "
            "manifest records and compare with the stored digest; needs network "
            "and uv"
        ),
    )
    parser.add_argument(
        "--append-only",
        metavar="BASE_REF",
        help=(
            "fail if a released artefact present at BASE_REF changed or vanished; "
            "compares with the tip of BASE_REF, so rebase a branch that is behind it"
        ),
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
    parser.add_argument(
        "--source-commit",
        metavar="SHA",
        help=(
            "with one --release whose wheel records no commit: the full SHA of "
            "a commit whose package sources match the wheel, used instead of "
            "the commit inferred from the wheel's build time"
        ),
    )
    parser.add_argument(
        "--base-ref",
        default=DEFAULT_BASE_REF,
        help=(
            "with --reexport: each source commit must be an ancestor of this "
            "ref; with --release: the build commit of a wheel that records no "
            "commit is inferred from this ref's first-parent history "
            f"(default: {DEFAULT_BASE_REF})"
        ),
    )
    args = parser.parse_args(argv)
    modes = [
        bool(args.release),
        args.check,
        bool(args.mark_pending),
        args.reexport is not None,
        bool(args.append_only),
    ]
    if modes.count(True) != 1:
        parser.error(
            "give one of --release, --check, --mark-pending, --reexport or "
            "--append-only"
        )
    if args.force and not args.release:
        parser.error("--force applies to --release only")
    if args.source_commit is not None and len(args.release) != 1:
        parser.error("--source-commit applies to one --release only")
    if args.base_ref != DEFAULT_BASE_REF and args.reexport is None and not args.release:
        parser.error("--base-ref applies to --reexport and --release only")
    try:
        if args.mark_pending:
            mark_pending(args.mark_pending)
        if args.check or args.mark_pending:
            return _report(*_check_report(supplements=args.check))
        if args.append_only:
            return _report(
                append_only_problems(args.append_only),
                f"released configuration schemas unchanged since {args.append_only}: OK",
            )
        with tempfile.TemporaryDirectory(prefix="freeze-env-") as tmp:
            work = (args.work_dir or Path(tmp)).resolve()
            work.mkdir(parents=True, exist_ok=True)
            if args.reexport is not None:
                return _report(
                    reexport(args.reexport, work, args.base_ref),
                    "re-exported configuration schemas: OK",
                )
            freeze_releases(
                args.release,
                work,
                force=args.force,
                source_commit=args.source_commit,
                base_ref=args.base_ref,
            )
    except (FreezeFailure, frozen_schema.FrozenSchemaError) as exc:
        print(f"FAIL {exc}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
