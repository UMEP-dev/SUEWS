"""Contract tests for GitHub Pages multi-version docs workflows."""

import ast
from pathlib import Path
import re
import shutil
import subprocess

import pytest
import yaml

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
WORKFLOWS_DIR = REPO_ROOT / ".github" / "workflows"
PAGES_DEPLOY = WORKFLOWS_DIR / "pages-deploy.yml"
RELEASE_ARCHIVE = WORKFLOWS_DIR / "release-docs-archive.yml"


def _load_yaml(path: Path) -> dict:
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def test_rtd_workflows_and_config_are_retired() -> None:
    """Legacy Read the Docs workflows and config must not remain in the repo."""
    assert not (REPO_ROOT / ".readthedocs.yml").exists()
    assert not (WORKFLOWS_DIR / "docs-sync.yml").exists()
    assert not (WORKFLOWS_DIR / "release-docs-anchor.yml").exists()


def test_pages_deploy_publishes_production_docs_and_releases() -> None:
    """pages-deploy.yml builds production /docs/ and /releases/ without docs-test."""
    text = PAGES_DEPLOY.read_text(encoding="utf-8")
    data = _load_yaml(PAGES_DEPLOY)
    triggers = data[True] if True in data else data["on"]

    assert "workflow_dispatch" in triggers
    assert "workflow_run" not in triggers
    assert "https://suews.io/docs-test" not in text
    assert 'SUEWS_DOCS_BASE_URL: "https://suews.io/docs"' in text
    assert 'SUEWS_DOCS_PDF_FILENAME: "suews-docs-latest.pdf"' in text
    assert "DOCS_SUBPATH: docs" in text
    assert "DOCS_BASE_URL: https://suews.io/docs" in text
    assert "make docs-pdf" in text
    assert "texlive-xetex" in text
    assert 'wanted = {f"suews-docs-{tag}.tar.gz", f"suews-docs-{tag}.pdf"}' in text
    assert "--latest-pdf docs/build/latex/SUEWS.pdf" in text
    assert '--docs-dir "_site/${DOCS_SUBPATH}"' in text
    assert "scripts/suews/assemble_docs_site.py" in text
    assert "scripts/suews/build_releases_page.py" in text


def test_release_docs_archive_builds_banner_free_tarball_for_release_tag() -> None:
    """release-docs-archive.yml archives tagged release HTML and PDF without moving tags."""
    text = RELEASE_ARCHIVE.read_text(encoding="utf-8")
    data = _load_yaml(RELEASE_ARCHIVE)
    triggers = data[True] if True in data else data["on"]

    assert data["name"] == "Build release docs archive"
    assert "published" in triggers["release"]["types"]
    dispatch_inputs = triggers["workflow_dispatch"]["inputs"]
    assert "release_tag" in dispatch_inputs
    assert "pdf_only" in dispatch_inputs
    assert "docs_ref" in dispatch_inputs
    assert "docs_revision" in dispatch_inputs
    assert 'SUEWS_DOCS_BASE_URL: "https://suews.io/docs"' in text
    assert "SUEWS_DOCS_PDF_FILENAME:" in text
    assert "SUEWS_DOCS_REVISION:" in text
    assert "texlive-xetex" in text
    assert "-D latex_use_xindy=0" in text
    assert "-D latex_use_xindy=False" not in text
    assert 'uv pip install ".[${DOCS_EXTRA}]"' in text
    assert "SUEWS_DOCS_VERSION_REF" in text
    assert "get_commit_info" in text
    assert "commit/unknown" in text
    assert "texescape" in text
    assert "suews-docs-${RELEASE_TAG}.pdf" in text
    assert "suews-docs-${RELEASE_TAG}-${DOCS_REVISION}.pdf" in text
    assert 'gh release upload "${RELEASE_TAG}" "suews-docs-${RELEASE_TAG}-${DOCS_REVISION}.pdf" --repo "${GH_REPO}"' in text
    assert "Development Version:" in text
    assert "gh release upload" in text
    non_comment = "\n".join(
        line for line in text.splitlines() if not line.lstrip().startswith("#")
    ).lower()
    assert "rtd" not in non_comment
    assert "git push" not in non_comment


def test_docs_workflows_shell_and_inline_python_parse_cleanly() -> None:
    """All shell steps in docs workflows pass bash -n and inline PY heredocs parse via ast."""
    bash = shutil.which("bash")
    assert bash is not None, "bash must be available to syntax-check workflow steps"
    heredoc_re = re.compile(r"<<'PY'\n(.*?)\nPY(?:\n|$)", re.DOTALL)

    for workflow in (PAGES_DEPLOY, RELEASE_ARCHIVE):
        data = _load_yaml(workflow)
        for job_name, job in data.get("jobs", {}).items():
            for idx, step in enumerate(job.get("steps", [])):
                run_script = step.get("run")
                if not run_script:
                    continue
                step_label = f"{workflow.name}::{job_name}::{step.get('name', idx)}"
                res = subprocess.run(
                    [bash, "-n"],
                    input=run_script,
                    text=True,
                    capture_output=True,
                    check=False,
                )
                assert res.returncode == 0, f"bash -n failed for {step_label}:\n{res.stderr}"
                for block in heredoc_re.findall(run_script):
                    ast.parse(block, filename=step_label)


@pytest.mark.parametrize(
    ("workflow", "job", "build", "publish"),
    [
        (PAGES_DEPLOY, "deploy", "make docs-pdf", "assemble_docs_site.py"),
        (RELEASE_ARCHIVE, "archive", "all-pdf", "gh release upload"),
    ],
)
def test_pdf_checks_run_before_publication(workflow, job, build, publish):
    steps = _load_yaml(workflow)["jobs"][job]["steps"]
    runs = [step.get("run", "") for step in steps]
    (index,) = [i for i, run in enumerate(runs) if "check_docs_pdf.py" in run]
    assert any(build in run for run in runs[:index])
    assert index < next(i for i, run in enumerate(runs) if publish in run)
    assert not steps[index].get("continue-on-error")
    assert "uv run" in runs[index] and "docs/build/latex/SUEWS.pdf" in runs[index]
    if workflow == PAGES_DEPLOY:
        assert any("download" in run and "gh" in run for run in runs[:index])
        assert steps[index]["if"] == "github.event_name != 'pull_request'"
        assert "_docs_archives/suews-docs-*.pdf" in runs[index]
    else:
        assert "if" not in steps[index]  # Includes PDF-only backfills.
        assert steps[index]["env"]["WORKFLOW_SHA"] == "${{ github.workflow_sha }}"
