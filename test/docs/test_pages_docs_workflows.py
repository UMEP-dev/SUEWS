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
    """pages-deploy.yml builds production /docs/, /releases/, and triggers on release archive."""
    text = PAGES_DEPLOY.read_text(encoding="utf-8")
    data = _load_yaml(PAGES_DEPLOY)
    triggers = data[True] if True in data else data["on"]

    assert "workflow_run" in triggers
    assert "Build release docs archive" in triggers["workflow_run"]["workflows"]
    assert "https://suews.io/docs-test" not in text
    assert 'SUEWS_DOCS_BASE_URL: "https://suews.io/docs"' in text
    assert "DOCS_SUBPATH: docs" in text
    assert "DOCS_BASE_URL: https://suews.io/docs" in text
    assert "scripts/suews/assemble_docs_site.py" in text
    assert "scripts/suews/build_releases_page.py" in text


def test_release_docs_archive_builds_banner_free_tarball_for_release_tag() -> None:
    """release-docs-archive.yml archives tagged release HTML without moving tags."""
    text = RELEASE_ARCHIVE.read_text(encoding="utf-8")
    data = _load_yaml(RELEASE_ARCHIVE)
    triggers = data[True] if True in data else data["on"]

    assert data["name"] == "Build release docs archive"
    assert "published" in triggers["release"]["types"]
    assert "release_tag" in triggers["workflow_dispatch"]["inputs"]
    assert 'SUEWS_DOCS_BASE_URL: "https://suews.io/docs"' in text
    assert "Development Version:" in text
    assert "gh release upload" in text
    non_comment = "\n".join(
        line for line in text.splitlines() if not line.lstrip().startswith("#")
    ).lower()
    assert "rtd" not in non_comment
    assert "git push" not in non_comment
