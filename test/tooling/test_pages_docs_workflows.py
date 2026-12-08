"""Contract tests for GitHub Pages multi-version docs workflows."""

from pathlib import Path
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
