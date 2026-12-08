#!/usr/bin/env python3
"""Freeze one configuration schema per release (gh#2733).

Writes ``src/supy/data_model/configuration/artefacts/<lineage>/<release>/``
(``schema.json``, ``before_forms.json``, ``manifest.json``) and the index
``artefacts/index.json`` (``lineages``: ``lineage -> {release: manifest
digest}``; ``written``: ``written label -> [lineage, ...]``). A leaf is keyed
by its lineage label in ``version.SCHEMA_VERSIONS``; the label the release
wrote into its YAML (its own ``CURRENT_SCHEMA_VERSION``) is kept in the
manifest as ``written_label``. The work
inside each package is done by ``freeze_configuration_schema_inner.py``,
which runs in that package's own environment; the dispositions it needs are
in ``configuration_freeze_policy.json`` beside this file.

Usage
-----
    # a release: build its environment from PyPI and freeze it
    python scripts/data_model/freeze_configuration_schema.py --release 2026.6.5

    # the tree: freeze CURRENT_SCHEMA_VERSION as the source leaf, replacing
    # any other lineage's source leaf (dev labels are replaced, not
    # appended, until a release freezes them)
    python scripts/data_model/freeze_configuration_schema.py --source

    # integrity: index against leaves, release mapping, source leaf; with
    # --source as well, the source leaf against a fresh export of the tree
    python scripts/data_model/freeze_configuration_schema.py --check [--source]

A release environment is ``uv venv --python 3.12`` with
``uv pip install --exclude-newer <last wheel upload + 1 h> supy==<release>
jsonschema pyyaml``. The tree is frozen with the current interpreter and
``SUEWS_SOURCE_LANE_ONLY=1``, importing ``supy`` from ``src/``; it needs the
runtime dependencies of ``pyproject.toml`` and no compiled extension.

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
import shutil
import subprocess
import sys
import tempfile
import urllib.request

REPO = Path(__file__).resolve().parents[2]
HERE = Path(__file__).resolve().parent
ARTEFACTS = REPO / "src" / "supy" / "data_model" / "configuration" / "artefacts"
INDEX = ARTEFACTS / "index.json"
POLICY = HERE / "configuration_freeze_policy.json"
INNER = HERE / "freeze_configuration_schema_inner.py"
RUNTIME = REPO / "src" / "supy" / "data_model" / "configuration" / "frozen_schema.py"
VERSION_FILE = REPO / "src" / "supy" / "data_model" / "configuration" / "version.py"
RELEASE_SAMPLES = REPO / "test" / "fixtures" / "release_configs"
SOURCE_SAMPLE = REPO / "src" / "supy" / "sample_data" / "sample_config.yml"
CORE = REPO / "src" / "supy" / "data_model" / "core"
SOURCE = "source"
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

# Release tag -> the CURRENT_SCHEMA_VERSION its own package carries, which is
# what its YAML files say in schema_version (kept as written_label).
WRITTEN_LABELS: dict[str, str] = {
    "2025.10.15": "0.1",
    "2025.11.20": "0.1",
    "2026.1.28": "2025.12",
    "2026.4.3": "2025.12",
    "2026.6.5": "2026.5",
}

LEAF_FILES = ("schema.json", "before_forms.json", "manifest.json")
STATIC_FORM_KEYS = ("functions", "forms", "notes")
ENUMERATION = (
    "walk of the validation side of SUEWSConfig.__pydantic_core_schema__ "
    "(serialization schemas skipped) for function-before, function-wrap and "
    "function-plain nodes and enum missing hooks"
)


class FreezeFailure(RuntimeError):
    """A release or the tree could not be frozen, or a check failed."""


def dump_json(obj) -> bytes:
    """Canonical artefact bytes: sorted keys, ASCII only, trailing newline."""
    return (json.dumps(obj, indent=1, sort_keys=True, ensure_ascii=True) + "\n").encode(
        "ascii"
    )


def digest(data: bytes) -> str:
    return "sha256:" + hashlib.sha256(data).hexdigest()


def _version_constant(name: str):
    tree = ast.parse(VERSION_FILE.read_text(encoding="utf-8"))
    for node in tree.body:
        targets = []
        if isinstance(node, ast.Assign):
            targets = node.targets
        elif isinstance(node, ast.AnnAssign):
            targets = [node.target]
        for target in targets:
            if (
                isinstance(target, ast.Name)
                and target.id == name
                and node.value is not None
            ):
                return ast.literal_eval(node.value)
    raise FreezeFailure(f"{name} not found in version.py")


def current_label() -> str:
    """Return ``CURRENT_SCHEMA_VERSION`` from the tree without importing it."""
    return _version_constant("CURRENT_SCHEMA_VERSION")


def lineage_labels() -> list[str]:
    """Return the keys of ``SCHEMA_VERSIONS`` from the tree without importing it."""
    return list(_version_constant("SCHEMA_VERSIONS"))


def tree_digest() -> str:
    """Digest of what the schema gate watches: data_model/core and the sample."""
    sha = hashlib.sha256()
    files = sorted(p for p in CORE.rglob("*.py") if "__pycache__" not in p.parts)
    files.append(SOURCE_SAMPLE)
    for path in files:
        sha.update(path.relative_to(REPO).as_posix().encode("utf-8") + b"\0")
        sha.update(path.read_bytes() + b"\0")
    return "sha256:" + sha.hexdigest()


def source_commit(given: str | None = None) -> str:
    """Return the last commit that changed what ``tree_digest`` covers.

    That commit, not HEAD, is what the source leaf was exported from, and it
    stays put across commits that touch nothing the export reads. Where the
    tree is not a git checkout (a copy on a compute host), ``given`` supplies
    it; where both exist they must agree.
    """
    try:
        out = subprocess.run(
            [
                "git",
                "-C",
                str(REPO),
                "log",
                "-1",
                "--format=%H",
                "--",
                CORE.relative_to(REPO).as_posix(),
                SOURCE_SAMPLE.relative_to(REPO).as_posix(),
            ],
            check=True,
            capture_output=True,
            text=True,
        )
        found = out.stdout.strip() or None
    except (OSError, subprocess.CalledProcessError):
        found = None
    if found and given and found != given:
        raise FreezeFailure(f"--commit {given} disagrees with git ({found})")
    commit = found or given
    if not commit:
        raise FreezeFailure("the tree is not a git checkout; pass --commit")
    return commit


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


def build_release_env(version: str, work: Path, exclude_newer: str) -> Path:
    """Create (or reuse) the release's virtual environment; return its python."""
    venv = work / f"venv-{version}"
    python = venv / "bin" / "python"
    if not python.exists():
        subprocess.run(
            ["uv", "venv", "--quiet", "--python", PYTHON, str(venv)], check=True
        )
        subprocess.run(
            [
                "uv",
                "pip",
                "install",
                "--quiet",
                "--python",
                str(python),
                "--exclude-newer",
                exclude_newer,
                f"supy=={version}",
                "jsonschema",
                "pyyaml",
            ],
            check=True,
        )
    return python


def installed_wheel(python: Path, files: list[dict]) -> dict:
    """Return the PyPI file entry matching the installed supy wheel's tags."""
    code = (
        "import importlib.metadata as m; d = m.distribution('supy'); "
        "print('\\n'.join(l.split(':', 1)[1].strip() for l in "
        "(d.read_text('WHEEL') or '').splitlines() if l.startswith('Tag:')))"
    )
    out = subprocess.run(
        [str(python), "-I", "-c", code], check=True, capture_output=True, text=True
    )
    tags = {t for t in out.stdout.split() if t}
    for entry in files:
        name = entry["filename"]
        if not name.endswith(".whl"):
            continue
        parts = name[:-4].split("-")
        pythons, abis, platforms = parts[-3], parts[-2], parts[-1]
        wheel_tags = {
            f"{p}-{a}-{pl}"
            for p in pythons.split(".")
            for a in abis.split(".")
            for pl in platforms.split(".")
        }
        if wheel_tags & tags:
            return entry
    raise FreezeFailure(f"installed wheel tags {sorted(tags)} match no PyPI file")


# ---------------------------------------------------------------------------
# Running the inner script
# ---------------------------------------------------------------------------


def run_inner(
    python: Path, sample: Path, *, source: bool, exercise: bool = True
) -> dict:
    """Run the inner script under ``python`` and return its result."""
    with tempfile.TemporaryDirectory(prefix="freeze-out-") as tmp:
        out = Path(tmp) / "result.json"
        command = [str(python)]
        env = dict(os.environ)
        if source:
            env["PYTHONPATH"] = os.pathsep.join([
                str(REPO / "src"),
                env.get("PYTHONPATH", ""),
            ]).rstrip(os.pathsep)
            env["SUEWS_SOURCE_LANE_ONLY"] = "1"
        else:
            command.append("-I")
        command += [
            str(INNER),
            "--policy",
            str(POLICY),
            "--sample",
            str(sample),
            "--out",
            str(out),
        ]
        if not exercise:
            command.append("--no-exercise")
        proc = subprocess.run(command, env=env, cwd=tmp, capture_output=True, text=True)
        if proc.returncode != 0:
            raise FreezeFailure(proc.stderr.strip()[-4000:] or "inner script failed")
        return json.loads(out.read_text(encoding="utf-8"))


def load_inner_module():
    """Import the inner script in-process (used for the source freshness check)."""
    spec = importlib.util.spec_from_file_location(
        "freeze_configuration_schema_inner", INNER
    )
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def load_runtime_module():
    """Import the runtime module from the tree by path (stdlib + jsonschema)."""
    spec = importlib.util.spec_from_file_location("frozen_schema_runtime", RUNTIME)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


# ---------------------------------------------------------------------------
# Writing leaves and the index
# ---------------------------------------------------------------------------


def leaf_content(label: str, release: str, result: dict) -> tuple[bytes, bytes]:
    """Return the schema.json and before_forms.json bytes of a leaf."""
    exercise = result.get("exercise") or {}
    forms_doc = {
        "label": label,
        "written_label": result["label"],
        "release": release,
        "enumeration": ENUMERATION,
        "functions": result["functions"],
        "forms": result["forms"],
        "notes": result["notes"],
        "exercise": exercise.get("results", {}),
    }
    return dump_json(result["schema"]), dump_json(forms_doc)


def summarise(result: dict) -> dict:
    exercise = (result.get("exercise") or {}).get("results", {})
    forms = result["forms"]
    dispositions: dict[str, int] = {}
    for item in result["functions"]:
        dispositions[item["disposition"]] = dispositions.get(item["disposition"], 0) + 1
    return {
        "functions": len(result["functions"]),
        "dispositions": dispositions,
        "forms": len(forms),
        "forms_checked": sum(1 for r in exercise.values() if r["status"] == "checked"),
        "forms_unexercised": sum(
            1 for r in exercise.values() if r["status"] != "checked"
        ),
        "forms_partial": sum(1 for f in forms if f["partial"]),
        "forms_not_merged": sum(1 for f in forms if not f["merge"]),
        "loads": (result.get("exercise") or {}).get("loads", 0),
    }


def write_leaf(label: str, release: str, result: dict, provenance: dict) -> Path:
    schema_bytes, forms_bytes = leaf_content(label, release, result)
    manifest = {
        "label": label,
        "written_label": result["label"],
        "release": release,
        "files": {
            "schema.json": digest(schema_bytes),
            "before_forms.json": digest(forms_bytes),
        },
        "generator": "scripts/data_model/freeze_configuration_schema.py",
        "policy": digest(POLICY.read_bytes()),
        "python": PYTHON,
        "pydantic": result["pydantic"],
        "opened_before_closing": result["opened"],
        "helpers": result["helpers"],
        "summary": summarise(result),
        **provenance,
    }
    leaf = ARTEFACTS / label / release
    leaf.mkdir(parents=True, exist_ok=True)
    (leaf / "schema.json").write_bytes(schema_bytes)
    (leaf / "before_forms.json").write_bytes(forms_bytes)
    (leaf / "manifest.json").write_bytes(dump_json(manifest))
    return leaf


def leaves_on_disk() -> dict[str, dict[str, Path]]:
    found: dict[str, dict[str, Path]] = {}
    if not ARTEFACTS.is_dir():
        return found
    for label_dir in sorted(p for p in ARTEFACTS.iterdir() if p.is_dir()):
        for leaf in sorted(p for p in label_dir.iterdir() if p.is_dir()):
            found.setdefault(label_dir.name, {})[leaf.name] = leaf
    return found


def build_index() -> dict[str, dict]:
    lineages: dict[str, dict[str, str]] = {}
    written: dict[str, list[str]] = {}
    for label, releases in leaves_on_disk().items():
        for release, leaf in releases.items():
            manifest_bytes = (leaf / "manifest.json").read_bytes()
            lineages.setdefault(label, {})[release] = digest(manifest_bytes)
            written_label = json.loads(manifest_bytes)["written_label"]
            if label not in written.setdefault(written_label, []):
                written[written_label].append(label)
    for names in written.values():
        names.sort(
            key=lambda text: [
                int(p) if p.isdigit() else -1
                for p in text.replace("dev", "").split(".")
            ]
        )
    return {"lineages": lineages, "written": written}


def write_index() -> None:
    ARTEFACTS.mkdir(parents=True, exist_ok=True)
    INDEX.write_bytes(dump_json(build_index()))


def check_sample(label: str, release: str, sample: Path) -> list[str]:
    import yaml

    runtime = load_runtime_module()
    document = yaml.safe_load(sample.read_text(encoding="utf-8"))
    leaf = ARTEFACTS / label / release
    schema = json.loads((leaf / "schema.json").read_text(encoding="utf-8"))
    forms = json.loads((leaf / "before_forms.json").read_text(encoding="utf-8"))[
        "forms"
    ]
    return runtime._errors(runtime.merge_forms(schema, forms), document, 50)


# ---------------------------------------------------------------------------
# Commands
# ---------------------------------------------------------------------------


def freeze_release(version: str, work: Path) -> None:
    label = RELEASE_LINEAGE.get(version)
    if label is None:
        raise FreezeFailure(f"{version} is not a release in RELEASE_LINEAGE")
    if label not in lineage_labels():
        raise FreezeFailure(
            f"lineage label {label!r} of {version} is not in SCHEMA_VERSIONS"
        )
    sample = RELEASE_SAMPLES / f"{version}.yml"
    release = pypi_release(version)
    python = build_release_env(version, work, release["exclude_newer"])
    wheel = installed_wheel(python, release["files"])
    result = run_inner(python, sample, source=False)
    if result["label"] != WRITTEN_LABELS[version]:
        raise FreezeFailure(
            f"supy {version} carries CURRENT_SCHEMA_VERSION {result['label']!r}, "
            f"expected {WRITTEN_LABELS[version]!r}"
        )
    if result["package_version"] != version:
        raise FreezeFailure(
            f"environment has supy {result['package_version']}, not {version}"
        )
    provenance = {
        "package": {
            "name": "supy",
            "version": version,
            "wheel": wheel["filename"],
            "wheel_sha256": wheel["sha256"],
            "exclude_newer": release["exclude_newer"],
            "index": PYPI_JSON.format(version=version),
        },
        "sample": f"test/fixtures/release_configs/{version}.yml",
    }
    write_leaf(label, version, result, provenance)
    write_index()
    errors = check_sample(label, version, sample)
    if errors:
        raise FreezeFailure(
            f"the {version} sample does not validate against its artefact:\n  "
            + "\n  ".join(errors)
        )
    print(
        f"froze {version} as {label}/{version}: {json.dumps(summarise(result), sort_keys=True)}"
    )


def freeze_source(commit: str | None = None) -> None:
    label = current_label()
    if label in RELEASE_LINEAGE.values():
        raise FreezeFailure(
            f"CURRENT_SCHEMA_VERSION {label!r} is a released label; freeze the release instead"
        )
    commit = source_commit(commit)
    result = run_inner(Path(sys.executable), SOURCE_SAMPLE, source=True)
    if result["label"] != label:
        raise FreezeFailure(
            f"the tree reports {result['label']!r}, version.py says {label!r}"
        )
    leaf = ARTEFACTS / label / SOURCE
    tree = tree_digest()
    for other_label, releases in leaves_on_disk().items():
        if other_label != label and SOURCE in releases:
            shutil.rmtree(releases[SOURCE])
            if not any(p.is_dir() for p in (ARTEFACTS / other_label).iterdir()):
                shutil.rmtree(ARTEFACTS / other_label)
    provenance = {
        "commit": commit,
        "tree_digest": tree,
        "tree_digest_covers": "src/supy/data_model/core/**/*.py and src/supy/sample_data/sample_config.yml",
        "sample": "src/supy/sample_data/sample_config.yml",
    }
    write_leaf(label, SOURCE, result, provenance)
    write_index()
    errors = check_sample(label, SOURCE, SOURCE_SAMPLE)
    if errors:
        raise FreezeFailure(
            "sample_config.yml does not validate against the source artefact:\n  "
            + "\n  ".join(errors)
        )
    print(
        f"froze the tree as {label}/{SOURCE}: {json.dumps(summarise(result), sort_keys=True)}"
    )


def check(fresh_source: bool) -> list[str]:
    """Return integrity problems (empty when the artefacts are consistent)."""
    problems: list[str] = []
    if not INDEX.is_file():
        return ["artefacts/index.json is missing"]
    index = json.loads(INDEX.read_text(encoding="utf-8"))
    if index != build_index():
        problems.append("artefacts/index.json does not match the leaves on disk")
    committed = index.get("lineages", {})
    known = lineage_labels()
    for label in committed:
        if label not in known:
            problems.append(f"lineage label {label!r} is not in SCHEMA_VERSIONS")
    for label, releases in leaves_on_disk().items():
        for release, leaf in releases.items():
            missing = [name for name in LEAF_FILES if not (leaf / name).is_file()]
            if missing:
                problems.append(f"{label}/{release}: missing {', '.join(missing)}")
                continue
            manifest = json.loads((leaf / "manifest.json").read_text(encoding="utf-8"))
            for name, expected in manifest["files"].items():
                if digest((leaf / name).read_bytes()) != expected:
                    problems.append(
                        f"{label}/{release}/{name}: digest does not match the manifest"
                    )
    for release, label in RELEASE_LINEAGE.items():
        if release not in committed.get(label, {}):
            problems.append(f"release {release} has no artefact under {label}/")
        elif (
            WRITTEN_LABELS[release] not in index.get("written", {})
            or label not in index["written"][WRITTEN_LABELS[release]]
        ):
            problems.append(
                f"written label {WRITTEN_LABELS[release]!r} does not list {label}"
            )
    label = current_label()
    if SOURCE not in committed.get(label, {}):
        problems.append(
            f"CURRENT_SCHEMA_VERSION {label!r} has no source artefact; run "
            "freeze_configuration_schema.py --source"
        )
    for other, releases in committed.items():
        if other != label and SOURCE in releases:
            problems.append(f"label {other!r} still has a source artefact")
    if fresh_source and not problems:
        problems.extend(compare_source())
    return problems


def compare_source() -> list[str]:
    """Compare the committed source leaf with a fresh export (no exercise)."""
    inner = load_inner_module()
    result = inner.freeze(POLICY, SOURCE_SAMPLE, exercise=False)
    if "unmapped" in result:
        return [
            f"function without a disposition: {i['module']}:{i['qualname']} {i['sha256']}"
            for i in result["unmapped"]
        ]
    label = current_label()
    leaf = ARTEFACTS / label / SOURCE
    problems = []
    schema = json.loads((leaf / "schema.json").read_text(encoding="utf-8"))
    if schema != result["schema"]:
        problems.append(
            f"{label}/source/schema.json differs from a fresh export of the tree"
        )
    forms_doc = json.loads((leaf / "before_forms.json").read_text(encoding="utf-8"))
    fresh = json.loads(leaf_content(label, SOURCE, result)[1].decode("ascii"))
    for key in STATIC_FORM_KEYS:
        if forms_doc.get(key) != fresh.get(key):
            problems.append(
                f"{label}/source/before_forms.json: {key} differ from a fresh export"
            )
    return problems


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--release", action="append", default=[], help="release tag to freeze"
    )
    parser.add_argument(
        "--source",
        action="store_true",
        help="freeze (or, with --check, compare) the tree",
    )
    parser.add_argument(
        "--check", action="store_true", help="check the committed artefacts"
    )
    parser.add_argument(
        "--commit",
        help="with --source on a tree that is not a git checkout: the last commit "
        "that changed src/supy/data_model/core or sample_config.yml",
    )
    parser.add_argument(
        "--work-dir",
        type=Path,
        help="where release environments are built and reused (default: a temporary directory)",
    )
    args = parser.parse_args(argv)
    if not (args.release or args.source or args.check):
        parser.error("give --release, --source or --check")
    if args.check and args.release:
        parser.error(
            "--check compares the source leaf only; re-freeze a release to compare it"
        )
    try:
        if args.check:
            problems = check(fresh_source=args.source)
            for problem in problems:
                print(f"FAIL {problem}", file=sys.stderr)
            if problems:
                return 1
            print("frozen configuration schemas: OK")
            return 0
        if args.release:
            if args.work_dir:
                args.work_dir.mkdir(parents=True, exist_ok=True)
                for version in args.release:
                    freeze_release(version, args.work_dir)
            else:
                with tempfile.TemporaryDirectory(prefix="freeze-env-") as tmp:
                    for version in args.release:
                        freeze_release(version, Path(tmp))
        if args.source:
            freeze_source(args.commit)
    except FreezeFailure as exc:
        print(f"FAIL {exc}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
