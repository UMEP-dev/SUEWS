"""Run SUEWS user journeys and keep logs outside the user's run directory."""

from dataclasses import dataclass, field
import hashlib
import json
import os
from pathlib import Path
import subprocess
import time


def snapshot(directory: Path) -> dict[str, str]:
    """Record file contents and directory entries, without timestamp races."""
    result = {}
    for path in sorted(directory.rglob("*")):
        name = path.relative_to(directory).as_posix()
        if path.is_symlink():
            result[name] = "symlink:" + os.readlink(path)
        elif path.is_file():
            result[name] = hashlib.sha256(path.read_bytes()).hexdigest()
        elif path.is_dir():
            result[name + "/"] = "directory"
    return result


def journey_interpreter(python: str, invocation_dir: Path) -> str:
    """Anchor interpreter paths before the probe changes directory."""
    if not os.path.dirname(python):
        return python  # Leave bare commands to PATH lookup.
    # Resolving a venv symlink would select its base interpreter instead.
    return str(invocation_dir / python)


def clean_environment() -> dict[str, str]:
    """Prevent source-path injection without removing runtime guard settings."""
    env = os.environ.copy()
    env.pop("PYTHONPATH", None)
    env.pop("PYTHONHOME", None)
    env["PYTHONNOUSERSITE"] = "1"
    env["PYTHONUTF8"] = "1"
    env["MPLBACKEND"] = "Agg"
    return env


_PROBE = r"""
import hashlib
import importlib.metadata as metadata
import importlib.resources as resources
import importlib.util
import json
import os
from pathlib import Path
import sys
import sysconfig
from packaging.requirements import Requirement

paths = json.loads(sys.argv[1])
dist = metadata.distribution("supy")
direct = json.loads(dist.read_text("direct_url.json") or "{}")
editable = bool(direct.get("dir_info", {}).get("editable"))
assert editable == (sys.argv[2] == "editable"), "Expected a wheel or the matching local dev install"
from supy._version_scm import __commit_hash__
from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION

problems = []
for requirement in dist.requires or []:
    req = Requirement(requirement)
    if req.marker is not None and not req.marker.evaluate({"extra": ""}):
        continue
    try:
        found = metadata.version(req.name)
    except metadata.PackageNotFoundError:
        problems.append(f"Missing {req.name}")
    else:
        if found not in req.specifier:
            problems.append(f"{req}: installed {found}")
assert not problems, "Unmet wheel requirements: " + "; ".join(problems)
package = resources.files("supy")
hashes = {}
for name in paths:
    data = package.joinpath(*name.split("/")).read_bytes().replace(b"\r\n", b"\n")
    hashes[name] = hashlib.sha256(data).hexdigest()
console = Path(sysconfig.get_path("scripts")) / ("suews.exe" if os.name == "nt" else "suews")
assert console.is_file(), f"Missing installed console script: {console}"
print(json.dumps({
    "version": dist.version,
    "commit": __commit_hash__,
    "schema": CURRENT_SCHEMA_VERSION,
    "python": sys.executable,
    "installation": sys.argv[2],
    "distribution_origin": str(dist.locate_file("supy/__init__.py")),
    "package_origin": importlib.util.find_spec("supy").origin,
    "console": str(console),
    "package_files": hashes,
    "dependencies": {name: metadata.version(name) for name in
        ("numpy", "pandas", "scipy", "pydantic", "pyarrow")},
    "archive_info": direct.get("archive_info", {}),
}, sort_keys=True))
"""


def verify_runtime(
    python: str,
    repo_root: Path,
    evidence_dir: Path,
    expected_commit: str | None = None,
    *,
    editable: bool = False,
) -> dict:
    """Match the installed package to the checkout and recorded sample inputs."""
    manifest = json.loads(
        (repo_root / "test/fixtures/user_journeys/manifest.json").read_text(
            encoding="utf-8"
        )
    )
    # Compare implementation modules with the live checkout. A harmless source
    # edit must not require a checksum refresh in every subsequent PR.
    expected_files = dict(manifest["package_files"])
    for name in manifest["implementation_files"]:
        data = (repo_root / "src/supy" / name).read_bytes().replace(b"\r\n", b"\n")
        expected_files[name] = hashlib.sha256(data).hexdigest()
    mode = "editable" if editable else "wheel"
    evidence_dir.mkdir(parents=True, exist_ok=True)
    probe_dir = evidence_dir / "probe"
    probe_dir.mkdir()
    proc = subprocess.run(
        [python, "-I", "-c", _PROBE, json.dumps(list(expected_files)), mode],
        cwd=probe_dir,
        env=clean_environment(),
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
        timeout=60,
        check=False,
    )
    (evidence_dir / "runtime.stdout.txt").write_text(proc.stdout, encoding="utf-8")
    (evidence_dir / "runtime.stderr.txt").write_text(proc.stderr, encoding="utf-8")
    assert proc.returncode == 0, (
        f"Journey {mode} preflight failed:\n{proc.stdout}\n{proc.stderr}"
    )
    runtime = json.loads(proc.stdout)
    origin = Path(runtime["package_origin"]).resolve()
    checkout = (repo_root / "src/supy/__init__.py").resolve()
    if editable:
        assert origin == checkout, f"Imported another checkout: {origin}"
    else:
        assert (
            origin != checkout
            and origin == Path(runtime["distribution_origin"]).resolve()
        ), f"Imported a package outside the selected wheel: {origin}"
    assert runtime["schema"] == manifest["schema"], (
        "Schema changed: review the journey inventory first"
    )
    for name, expected in expected_files.items():
        assert runtime["package_files"][name] == expected, (
            f"Installed package mismatch: supy/{name}"
        )
    if not editable:
        if expected_commit is None:
            if (repo_root / ".git").exists():
                expected_commit = subprocess.check_output(
                    ["git", "-C", str(repo_root), "rev-parse", "HEAD"],
                    text=True,
                    timeout=10,
                ).strip()
            else:
                expected_commit = manifest["source_commit"]
        actual = runtime["commit"]
        assert len(actual) >= 7 and expected_commit.startswith(actual), (
            f"Wheel commit {actual!r} does not match {expected_commit!r}; "
            "install the matching wheel or explicitly pass --journey-expected-commit"
        )
    runtime["expected_commit"] = expected_commit
    (evidence_dir / "runtime.json").write_text(
        json.dumps(runtime, indent=2) + "\n", encoding="utf-8"
    )
    return runtime


@dataclass
class Journey:
    """Execute public entry points and retain the evidence for every attempted step."""

    python: str
    console: str
    repo_root: Path
    evidence_dir: Path
    schema_version: str
    step: int = field(default=0, init=False)

    @staticmethod
    def snapshot(directory: Path) -> dict[str, str]:
        return snapshot(directory)

    def _run(
        self, command: list[str], cwd: Path, timeout: int
    ) -> subprocess.CompletedProcess:
        cwd = cwd.resolve()
        assert cwd.is_dir(), f"Create a fresh working directory before running: {cwd}"
        assert not cwd.is_relative_to(self.repo_root.resolve()), (
            "Journeys must run outside the checkout"
        )
        assert not self.evidence_dir.resolve().is_relative_to(cwd), (
            "Logs must not become user artefacts"
        )
        self.step += 1
        step_dir = self.evidence_dir / f"step-{self.step:02d}"
        step_dir.mkdir(parents=True)
        record = {"argv": command, "cwd": str(cwd), "before": snapshot(cwd)}
        started = time.perf_counter()
        try:
            result = subprocess.run(
                command,
                cwd=cwd,
                env=clean_environment(),
                capture_output=True,
                text=True,
                encoding="utf-8",
                errors="replace",
                timeout=timeout,
                check=False,
            )
            record["returncode"] = result.returncode
            (step_dir / "stdout.txt").write_text(result.stdout, encoding="utf-8")
            (step_dir / "stderr.txt").write_text(result.stderr, encoding="utf-8")
            return result
        except subprocess.TimeoutExpired as exc:
            record["timeout_seconds"] = timeout
            for name, value in (("stdout", exc.stdout), ("stderr", exc.stderr)):
                data = (
                    value.decode("utf-8", errors="replace")
                    if isinstance(value, bytes)
                    else value or ""
                )
                (step_dir / f"{name}.txt").write_text(data, encoding="utf-8")
            raise
        finally:
            record["elapsed_seconds"] = time.perf_counter() - started
            record["after"] = snapshot(cwd)
            (step_dir / "record.json").write_text(
                json.dumps(record, indent=2) + "\n", encoding="utf-8"
            )

    def run_cli(
        self, args: list[str], cwd: Path, timeout: int = 180
    ) -> subprocess.CompletedProcess:
        return self._run([self.console, *args], cwd, timeout)

    def run_python(
        self, script: str, cwd: Path, timeout: int = 180
    ) -> subprocess.CompletedProcess:
        return self._run([self.python, "-I", "-c", script], cwd, timeout)
