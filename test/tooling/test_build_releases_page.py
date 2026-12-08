"""Unit tests for ``scripts/suews/build_releases_page.py``."""

from pathlib import Path
import sys

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO_ROOT / "scripts" / "suews"))

import build_releases_page as brp  # noqa: E402


def test_format_release_date_handles_iso_and_year_only() -> None:
    """ISO dates format into British editorial form; bare years pass through."""
    assert brp.format_release_date("2026-06-05") == "5 June 2026"
    assert brp.format_release_date("2020-05-14") == "14 May 2020"
    assert brp.format_release_date("2013") == "2013"


def test_render_inline_markdown_escapes_html_and_links_issues() -> None:
    """Inline Markdown renders code/bold/issue links while escaping raw HTML."""
    rendered = brp.render_inline_markdown(
        "Fixed <script>alert(1)</script> in `suews run` (**important**, #1500)"
    )
    assert "<script>" not in rendered
    assert "&lt;script&gt;alert(1)&lt;/script&gt;" in rendered
    assert "<code>suews run</code>" in rendered
    assert "<strong>important</strong>" in rendered
    assert 'href="https://github.com/UMEP-dev/SUEWS/issues/1500"' in rendered


def test_build_releases_page_from_repo_sources(tmp_path: Path) -> None:
    """Generator builds a valid HTML release history from live repo sources."""
    output_html = tmp_path / "releases" / "index.html"
    brp.build_releases_page(
        path_registry=REPO_ROOT / "src/supy/_model_registry/registry.yaml",
        dir_releases_md=REPO_ROOT / ".github/releases",
        path_archive=REPO_ROOT / "site/releases/archive.yaml",
        path_output=output_html,
        docs_base_url="https://suews.io/docs-test",
    )

    content = output_html.read_text(encoding="utf-8")
    assert output_html.is_file()
    assert "<!DOCTYPE html>" in content
    assert 'id="2026.6.5"' in content
    assert 'id="2025.10.15"' in content
    assert 'id="2020a"' in content
    assert 'id="2011b"' in content
    assert "https://suews.io/docs-test/2026.6.5/" in content
    assert "https://suews.io/docs-test/2020a/" in content
    assert "https://suews.io/docs-test/2019a/" in content
    assert "https://suews.io/docs-test/stable/" in content
    assert "15 versions" in content
    assert "SUEWS_V2020a_Manual.pdf" in content
    assert "SUEWS_V2019a_Manual.pdf" in content
    assert "SUEWS_V2017b_Manual.pdf" in content
    assert ".release-version a:hover {\n            color: var(--accent-highlight);\n            border-bottom-color: var(--accent-highlight);" in content
    assert ".release-links a:hover,\n        .legacy-links a:hover {\n            border-bottom-color: var(--accent-highlight);\n            text-decoration: none;" in content


def test_build_releases_page_links_modern_pdfs_when_present(tmp_path: Path) -> None:
    """Modern CalVer cards render a PDF manual link only when the PDF exists in dir_docs."""
    docs_dir = tmp_path / "docs"
    (docs_dir / "2026.6.5").mkdir(parents=True)
    (docs_dir / "2026.6.5" / "suews-docs-2026.6.5.pdf").write_bytes(b"%PDF-1.5")
    (docs_dir / "2026.4.3").mkdir(parents=True)

    output_html = tmp_path / "releases" / "index.html"
    brp.build_releases_page(
        path_registry=REPO_ROOT / "src/supy/_model_registry/registry.yaml",
        dir_releases_md=REPO_ROOT / ".github/releases",
        path_archive=REPO_ROOT / "site/releases/archive.yaml",
        path_output=output_html,
        docs_base_url="https://suews.io/docs",
        dir_docs=docs_dir,
    )

    content = output_html.read_text(encoding="utf-8")
    assert "https://suews.io/docs/2026.6.5/suews-docs-2026.6.5.pdf" in content
    assert "https://suews.io/docs/2026.4.3/suews-docs-2026.4.3.pdf" not in content
