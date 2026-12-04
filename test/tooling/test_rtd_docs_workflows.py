"""Contract tests for RTD docs-sync and release-docs-anchor workflows (gh#2178)."""

from __future__ import annotations

import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
from typing import Any

import pytest
import yaml

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
WORKFLOWS_DIR = REPO_ROOT / ".github/workflows"
DOCS_SYNC_WORKFLOW = WORKFLOWS_DIR / "docs-sync.yml"
RELEASE_ANCHOR_WORKFLOW = WORKFLOWS_DIR / "release-docs-anchor.yml"
CONF_PY = REPO_ROOT / "docs/source/conf.py"
_SHA_REF_RE = re.compile(r"^[^@\s]+@[0-9a-fA-F]{40}$")
_CANONICAL_CONF = 'extensions = ["sphinx_gallery.gen_gallery"]\n'


def _load_workflow(path: Path) -> dict[str, Any]:
    """Parse a GitHub Actions workflow YAML file."""
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def _get_step(steps: list[dict[str, Any]], name: str) -> dict[str, Any]:
    """Return the first workflow step matching ``name``."""
    return next(step for step in steps if step.get("name") == name)


def _git(repo: Path, *args: str) -> str:
    """Run a git command in ``repo`` and return stripped stdout."""
    proc = subprocess.run(
        ["git", "-C", str(repo), *args],
        check=True,
        capture_output=True,
        text=True,
    )
    return proc.stdout.strip()


def _parse_github_output(path: Path) -> dict[str, str]:
    """Parse key=value lines written to a ``GITHUB_OUTPUT`` file."""
    result: dict[str, str] = {}
    for line in path.read_text(encoding="utf-8").splitlines():
        if "=" in line:
            key, value = line.split("=", 1)
            result[key] = value
    return result


def _run_step(
    work: Path,
    script: str,
    extra_env: dict[str, str] | None = None,
) -> subprocess.CompletedProcess[str]:
    """Execute a workflow bash step inside ``work``."""
    env = {**os.environ, **(extra_env or {})}
    return subprocess.run(
        ["bash", "-c", script],
        cwd=work,
        env=env,
        capture_output=True,
        text=True,
        check=False,
    )


def _run_step_with_output(
    work: Path,
    script: str,
    output_path: Path,
    extra_env: dict[str, str] | None = None,
) -> dict[str, str]:
    """Run a workflow bash step, assert exit code 0, and return parsed GITHUB_OUTPUT."""
    output_path.write_text("", encoding="utf-8")
    env = {"GITHUB_OUTPUT": str(output_path), **(extra_env or {})}
    res = _run_step(work, script, env)
    assert res.returncode == 0, res.stdout + res.stderr
    return _parse_github_output(output_path)


def _push_master_file(work: Path, rel_path: str, content: str, message: str) -> str:
    """Commit ``rel_path`` on master, push to origin, and return the new commit SHA."""
    _git(work, "checkout", "-q", "master")
    target = work / rel_path
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(content, encoding="utf-8")
    _git(work, "add", rel_path)
    _git(work, "commit", "-q", "-m", message)
    sha = _git(work, "rev-parse", "HEAD")
    _git(work, "push", "-q", "origin", "master")
    _git(work, "fetch", "-q", "origin")
    return sha


def _init_divergent_rtd_repo(tmp_path: Path) -> tuple[Path, str]:
    """Create a bare origin and clone where rtd carries legacy conf.py and .prebuilt."""
    origin = tmp_path / "origin.git"
    work = tmp_path / "work"
    subprocess.run(
        ["git", "init", "--bare", "-q", str(origin)],
        check=True,
        capture_output=True,
    )
    subprocess.run(
        ["git", "clone", "-q", str(origin), str(work)],
        check=True,
        capture_output=True,
    )
    _git(work, "config", "user.name", "Test Bot")
    _git(work, "config", "user.email", "test@example.com")
    _git(work, "checkout", "-q", "-b", "master")

    (work / "docs" / "source").mkdir(parents=True)
    (work / ".github" / "workflows").mkdir(parents=True)
    (work / "docs" / "source" / "conf.py").write_text(_CANONICAL_CONF, encoding="utf-8")
    (work / ".github" / "workflows" / "docs-sync.yml").write_text(
        "# v1\n", encoding="utf-8"
    )
    _git(work, "add", "-A")
    _git(work, "commit", "-q", "-m", "initial master")
    base_master = _git(work, "rev-parse", "HEAD")
    _git(work, "push", "-q", "origin", "master")

    _git(work, "checkout", "-q", "-b", "rtd", "master")
    (work / "docs" / "source" / "conf.py").write_text(
        '_PREBUILT_GALLERY = True\nextensions = ["sphinx_gallery.load_style"]\n',
        encoding="utf-8",
    )
    auto_examples = work / "docs" / "source" / "auto_examples"
    html_dir = work / "docs" / "build" / "html"
    auto_examples.mkdir(parents=True)
    html_dir.mkdir(parents=True)
    (auto_examples / ".prebuilt").write_text("", encoding="utf-8")
    (auto_examples / "stale_tutorial.rst").write_text("stale\n", encoding="utf-8")
    (work / "docs" / "source" / "sg_execution_times.rst").write_text(
        "old times\n", encoding="utf-8"
    )
    (html_dir / "stale.html").write_text("<html>stale</html>\n", encoding="utf-8")
    (work / "docs" / ".docs-source.json").write_text(
        json.dumps({"source_commit": base_master}, indent=2) + "\n",
        encoding="utf-8",
    )
    _git(work, "add", "-A")
    _git(work, "commit", "-q", "-m", "legacy prebuilt rtd state")
    _git(work, "push", "-q", "origin", "rtd")
    _git(work, "fetch", "-q", "origin")
    return work, base_master


def _write_fresh_build_outputs(work: Path) -> None:
    """Replace stale gallery and HTML outputs with a fresh simulated Sphinx build."""
    auto_examples = work / "docs" / "source" / "auto_examples"
    html_dir = work / "docs" / "build" / "html"
    if auto_examples.exists():
        shutil.rmtree(auto_examples)
    times_rst = work / "docs" / "source" / "sg_execution_times.rst"
    if times_rst.exists():
        times_rst.unlink()
    if (work / "docs" / "build").exists():
        shutil.rmtree(work / "docs" / "build")
    auto_examples.mkdir(parents=True)
    html_dir.mkdir(parents=True)
    (auto_examples / "tutorial_01.rst").write_text("fresh\n", encoding="utf-8")
    times_rst.write_text("fresh times\n", encoding="utf-8")
    (html_dir / "index.html").write_text("<html>fresh</html>\n", encoding="utf-8")


@pytest.mark.smoke
@pytest.mark.core
def test_rtd_workflows_never_create_prebuilt_marker_and_abort_on_gallery_errors() -> (
    None
):
    """docs-sync and release-docs-anchor execute fresh tutorials and never touch .prebuilt."""
    for workflow_path in sorted(WORKFLOWS_DIR.glob("*.yml")):
        text = workflow_path.read_text(encoding="utf-8")
        assert ".prebuilt" not in text, (
            f"Retired .prebuilt marker still referenced in {workflow_path.name}"
        )

    docs_sync = _load_workflow(DOCS_SYNC_WORKFLOW)
    anchor = _load_workflow(RELEASE_ANCHOR_WORKFLOW)

    for wf_name, wf in (
        ("docs-sync.yml", docs_sync),
        ("release-docs-anchor.yml", anchor),
    ):
        for job_id, job in wf["jobs"].items():
            for step in job["steps"]:
                uses = step.get("uses")
                if uses:
                    assert _SHA_REF_RE.match(uses), (
                        f"Unpinned action in {wf_name}:{job_id}: {uses}"
                    )

    sync_steps = docs_sync["jobs"]["sync"]["steps"]
    merge_run = str(_get_step(sync_steps, "Merge master into rtd")["run"])
    detect_run = str(_get_step(sync_steps, "Detect docs changes")["run"])
    build_run = str(_get_step(sync_steps, "Install supy and build docs")["run"])
    commit_run = str(_get_step(sync_steps, "Commit docs build artefacts")["run"])
    validate_run = str(_get_step(sync_steps, "Validate docs-only divergence")["run"])

    assert "git checkout origin/master -- docs/source/conf.py" in merge_run
    assert "docs/source/conf.py" in validate_run
    assert ".github/workflows/docs-sync.yml" in detect_run
    assert "CONF_RECONCILED" in detect_run
    assert "rm -rf source/auto_examples source/sg_execution_times.rst" in build_run
    assert "SPHINX_GALLERY_ABORT=true" in build_run
    assert "git rm -r --cached --ignore-unmatch --quiet docs/source/auto_examples/" in (
        commit_run
    )

    anchor_steps = anchor["jobs"]["anchor"]["steps"]
    anchor_build_run = str(
        _get_step(anchor_steps, "Install supy and build docs")["run"]
    )
    anchor_commit_run = str(_get_step(anchor_steps, "Commit anchor artefacts")["run"])
    assert "rm -rf source/auto_examples source/sg_execution_times.rst build" in (
        anchor_build_run
    )
    assert "SPHINX_GALLERY_ABORT=true" in anchor_build_run
    assert "git rm -r --cached --ignore-unmatch --quiet docs/source/auto_examples/" in (
        anchor_commit_run
    )


@pytest.mark.smoke
@pytest.mark.core
def test_master_conf_py_unconditionally_loads_sphinx_gallery_gen_gallery() -> None:
    """docs/source/conf.py on master is the sole Sphinx config and honours SPHINX_GALLERY_ABORT."""
    conf_text = CONF_PY.read_text(encoding="utf-8")
    assert '"sphinx_gallery.gen_gallery"' in conf_text
    assert "sphinx_gallery.load_style" not in conf_text
    assert "_PREBUILT_GALLERY" not in conf_text
    assert ".prebuilt" not in conf_text
    assert 'os.environ.get("SPHINX_GALLERY_ABORT"' in conf_text


@pytest.mark.core
@pytest.mark.skipif(
    sys.platform == "win32" or shutil.which("bash") is None,
    reason="Workflow shell steps run under bash on Linux CI",
)
def test_docs_sync_reconciles_divergent_rtd_and_prunes_stale_artefacts(
    tmp_path: Path,
) -> None:
    """Real docs-sync steps reconcile conf.py, trigger rebuild, prune .prebuilt, and validate."""
    steps = _load_workflow(DOCS_SYNC_WORKFLOW)["jobs"]["sync"]["steps"]
    work, _ = _init_divergent_rtd_repo(tmp_path)
    new_master = _push_master_file(
        work, "README_OTHER.txt", "unrelated\n", "unrelated master change"
    )

    merge_out = _run_step_with_output(
        work,
        str(_get_step(steps, "Merge master into rtd")["run"]),
        tmp_path / "merge.out",
    )
    assert merge_out == {"merge_conflict": "false", "conf_reconciled": "true"}
    assert (work / "docs" / "source" / "conf.py").read_text(encoding="utf-8") == (
        _CANONICAL_CONF
    )

    detect_out = _run_step_with_output(
        work,
        str(_get_step(steps, "Detect docs changes")["run"]),
        tmp_path / "detect.out",
        {
            "FORCE_DOCS_REBUILD": "false",
            "CONF_RECONCILED": merge_out["conf_reconciled"],
        },
    )
    assert detect_out["docs_changed"] == "true"

    _write_fresh_build_outputs(work)
    res_commit = _run_step(
        work,
        str(_get_step(steps, "Commit docs build artefacts")["run"]),
        {"CURRENT_MASTER": new_master, "SOURCE_TAG": ""},
    )
    assert res_commit.returncode == 0, res_commit.stdout + res_commit.stderr
    tracked = set(_git(work, "ls-files").splitlines())
    assert "docs/source/auto_examples/.prebuilt" not in tracked
    assert "docs/source/auto_examples/stale_tutorial.rst" not in tracked
    assert "docs/build/html/stale.html" not in tracked
    assert "docs/source/auto_examples/tutorial_01.rst" in tracked
    assert "docs/source/sg_execution_times.rst" in tracked
    assert "docs/build/html/index.html" in tracked
    provenance = json.loads(
        (work / "docs" / ".docs-source.json").read_text(encoding="utf-8")
    )
    assert provenance["source_commit"] == new_master

    validate_run = str(_get_step(steps, "Validate docs-only divergence")["run"])
    res_validate = _run_step(work, validate_run)
    assert res_validate.returncode == 0, res_validate.stdout + res_validate.stderr

    # Tampering with rtd's conf.py must fail Step 7 validation.
    (work / "docs" / "source" / "conf.py").write_text("# diverged\n", encoding="utf-8")
    _git(work, "add", "docs/source/conf.py")
    _git(work, "commit", "-q", "-m", "tamper conf.py")
    res_fail = _run_step(work, validate_run)
    assert res_fail.returncode != 0
    assert "docs/source/conf.py diverges from master" in res_fail.stdout


@pytest.mark.core
@pytest.mark.skipif(
    sys.platform == "win32" or shutil.which("bash") is None,
    reason="Workflow shell steps run under bash on Linux CI",
)
def test_docs_sync_resolves_conf_py_only_conflict_and_tracks_workflow_edits(
    tmp_path: Path,
) -> None:
    """docs-sync resolves a conf.py-only merge conflict and triggers on docs-sync.yml edits."""
    steps = _load_workflow(DOCS_SYNC_WORKFLOW)["jobs"]["sync"]["steps"]
    merge_run = str(_get_step(steps, "Merge master into rtd")["run"])
    detect_run = str(_get_step(steps, "Detect docs changes")["run"])

    work, _ = _init_divergent_rtd_repo(tmp_path)

    # Edit docs/source/conf.py on master so git merge hits a conf.py-only conflict.
    updated_conf = 'extensions = ["sphinx_gallery.gen_gallery"]\nnitpicky = True\n'
    master_v2 = _push_master_file(
        work, "docs/source/conf.py", updated_conf, "update conf.py on master"
    )
    assert _run_step_with_output(work, merge_run, tmp_path / "merge_conf.out") == {
        "merge_conflict": "false",
        "conf_reconciled": "true",
    }
    assert (work / "docs" / "source" / "conf.py").read_text(encoding="utf-8") == (
        updated_conf
    )

    # Record provenance at master_v2 on rtd, then push an unrelated commit to master.
    (work / "docs" / ".docs-source.json").write_text(
        json.dumps({"source_commit": master_v2}, indent=2) + "\n", encoding="utf-8"
    )
    _git(work, "add", "docs/.docs-source.json")
    _git(work, "commit", "-q", "-m", "record sync at master_v2")
    _git(work, "push", "-q", "origin", "rtd")

    _push_master_file(work, "UNRELATED.txt", "noop\n", "unrelated change")
    merge_noop = _run_step_with_output(work, merge_run, tmp_path / "merge_noop.out")
    assert merge_noop["conf_reconciled"] == "false"
    detect_noop = _run_step_with_output(
        work,
        detect_run,
        tmp_path / "detect_noop.out",
        {"FORCE_DOCS_REBUILD": "false", "CONF_RECONCILED": "false"},
    )
    assert detect_noop["docs_changed"] == "false"

    # Editing docs-sync.yml itself must trigger a docs rebuild.
    _push_master_file(
        work, ".github/workflows/docs-sync.yml", "# v2\n", "update docs-sync workflow"
    )
    _run_step_with_output(work, merge_run, tmp_path / "merge_wf.out")
    detect_wf = _run_step_with_output(
        work,
        detect_run,
        tmp_path / "detect_wf.out",
        {"FORCE_DOCS_REBUILD": "false", "CONF_RECONCILED": "false"},
    )
    assert detect_wf["docs_changed"] == "true"


@pytest.mark.core
@pytest.mark.skipif(
    sys.platform == "win32" or shutil.which("bash") is None,
    reason="Workflow shell steps run under bash on Linux CI",
)
def test_release_docs_anchor_commit_step_prunes_stale_gallery_and_prebuilt(
    tmp_path: Path,
) -> None:
    """release-docs-anchor Commit anchor artefacts drops .prebuilt and stale files."""
    anchor_steps = _load_workflow(RELEASE_ANCHOR_WORKFLOW)["jobs"]["anchor"]["steps"]
    commit_run = str(_get_step(anchor_steps, "Commit anchor artefacts")["run"])

    work, _ = _init_divergent_rtd_repo(tmp_path)
    _git(work, "checkout", "-q", "rtd")
    _write_fresh_build_outputs(work)

    gh_anchor = tmp_path / "anchor.out"
    gh_anchor.write_text("", encoding="utf-8")
    res = _run_step(
        work,
        commit_run,
        {
            "GITHUB_OUTPUT": str(gh_anchor),
            "RELEASE_TAG": "2026.11.28",
            "SOURCE_REF": "rtd",
        },
    )
    assert res.returncode == 0, res.stdout + res.stderr
    tracked = set(_git(work, "ls-files").splitlines())
    assert "docs/source/auto_examples/.prebuilt" not in tracked
    assert "docs/source/auto_examples/stale_tutorial.rst" not in tracked
    assert "docs/build/html/stale.html" not in tracked
    assert "docs/source/auto_examples/tutorial_01.rst" in tracked
    assert "docs/source/sg_execution_times.rst" in tracked
    assert "docs/build/html/index.html" in tracked
    assert _parse_github_output(gh_anchor)["anchor_sha"] == _git(
        work, "rev-parse", "HEAD"
    )
