"""Unit tests for ``scripts/suews/assemble_docs_site.py``."""

import io
import json
from pathlib import Path
import sys
import tarfile

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(REPO_ROOT / "scripts" / "suews"))

import assemble_docs_site as ads  # noqa: E402


def _make_docs_tarball(path_tar: Path, files: dict[str, bytes]) -> None:
    """Create a gzip-compressed tar archive containing ``files``."""
    with tarfile.open(path_tar, mode="w:gz") as tar:
        for name, payload in files.items():
            info = tarfile.TarInfo(name=name)
            info.size = len(payload)
            tar.addfile(info, io.BytesIO(payload))


def test_sort_version_tags_orders_calver_ahead_of_legacy() -> None:
    """CalVer tags sort newest-first ahead of legacy year+letter releases."""
    tags = ["2020a", "2025.10.15", "2026.6.5", "2026.1.28", "2025.11.20", "2026.4.3"]
    assert ads.sort_version_tags(tags) == [
        "2026.6.5",
        "2026.4.3",
        "2026.1.28",
        "2025.11.20",
        "2025.10.15",
        "2020a",
    ]


def test_extract_archive_safely_rejects_traversal_and_symlinks(tmp_path: Path) -> None:
    """Archive extraction refuses parent-directory traversal and symlinks."""
    traversal_tar = tmp_path / "traversal.tar.gz"
    _make_docs_tarball(traversal_tar, {"../escape.html": b"evil"})
    with pytest.raises(ValueError, match="unsafe tar member path"):
        ads.extract_archive_safely(traversal_tar, tmp_path / "out1")

    symlink_tar = tmp_path / "symlink.tar.gz"
    with tarfile.open(symlink_tar, mode="w:gz") as tar:
        info = tarfile.TarInfo(name="link.html")
        info.type = tarfile.SYMTYPE
        info.linkname = "/etc/passwd"
        tar.addfile(info)
    with pytest.raises(ValueError, match="non-regular tar member"):
        ads.extract_archive_safely(symlink_tar, tmp_path / "out2")


def test_assemble_docs_site_builds_versions_switcher_and_redirects(
    tmp_path: Path,
) -> None:
    """Full assembly writes latest, archived tags, stable, switcher.json, and redirects."""
    latest_dir = tmp_path / "build_html"
    latest_dir.mkdir()
    (latest_dir / "index.html").write_text("<h1>latest</h1>", encoding="utf-8")

    archives_dir = tmp_path / "archives"
    archives_dir.mkdir()
    _make_docs_tarball(
        archives_dir / "suews-docs-2026.6.5.tar.gz",
        {"index.html": b"<h1>2026.6.5</h1>"},
    )
    _make_docs_tarball(
        archives_dir / "suews-docs-2026.4.3.tar.gz",
        {"index.html": b"<h1>2026.4.3</h1>"},
    )

    redirects_file = tmp_path / "redirects.yaml"
    redirects_file.write_text(
        "redirects:\n"
        '  api/python-cli-equivalents.html: "api/command-line.html"\n'
        '  sub-tutorials/suews-simulation-tutorial.html: "auto_examples/index.html"\n',
        encoding="utf-8",
    )

    out_dir = tmp_path / "docs-test"
    summary = ads.assemble_docs_site(
        path_latest=latest_dir,
        path_out=out_dir,
        base_url="https://suews.io/docs-test",
        dir_archives=archives_dir,
        path_redirects=redirects_file,
    )

    assert summary["stable_tag"] == "2026.6.5"
    assert summary["versions"] == ["2026.6.5", "2026.4.3"]
    assert summary["redirects_written"] == 4

    assert (out_dir / "stable" / "index.html").read_text(
        encoding="utf-8"
    ) == "<h1>2026.6.5</h1>"
    assert (out_dir / "latest" / "index.html").read_text(
        encoding="utf-8"
    ) == "<h1>latest</h1>"
    assert "./stable/" in (out_dir / "index.html").read_text(encoding="utf-8")

    stub = (out_dir / "latest" / "api" / "python-cli-equivalents.html").read_text(
        encoding="utf-8"
    )
    assert "url=../api/command-line.html" in stub

    switcher = json.loads((out_dir / "switcher.json").read_text(encoding="utf-8"))
    assert [item["version"] for item in switcher] == [
        "stable",
        "latest",
        "2026.6.5",
        "2026.4.3",
    ]
    assert switcher[0]["preferred"] is True
    assert switcher[0]["name"] == "2026.6.5 (stable)"
    assert switcher[0]["url"] == "https://suews.io/docs-test/stable/"
    assert all("preferred" not in item for item in switcher[1:])


def test_assemble_docs_site_requires_archive_unless_fallback_enabled(
    tmp_path: Path,
) -> None:
    """Missing archives fail closed unless ``fallback_stable_from_latest`` is set."""
    latest_dir = tmp_path / "build_html"
    latest_dir.mkdir()
    (latest_dir / "index.html").write_text("<h1>latest</h1>", encoding="utf-8")

    with pytest.raises(ValueError, match="No archived stable version available"):
        ads.assemble_docs_site(
            path_latest=latest_dir,
            path_out=tmp_path / "out_fail",
            base_url="https://suews.io/docs-test",
        )

    summary = ads.assemble_docs_site(
        path_latest=latest_dir,
        path_out=tmp_path / "out_ok",
        base_url="https://suews.io/docs-test",
        fallback_stable_from_latest=True,
    )
    assert summary["stable_tag"] is None
    assert (tmp_path / "out_ok" / "stable" / "index.html").is_file()


def test_inject_fallback_switcher_skips_native_and_redirects(tmp_path: Path) -> None:
    """Fallback switcher injects only into legacy HTML lacking native switcher."""
    legacy = tmp_path / "legacy.html"
    legacy.write_text("<html><body><h1>Old</h1></body></html>", encoding="utf-8")

    native = tmp_path / "native.html"
    native.write_text(
        '<html><body><div class="version-switcher__container"></div></body></html>',
        encoding="utf-8",
    )

    redirect = tmp_path / "redirect.html"
    redirect.write_text(
        '<html><head><meta http-equiv="refresh" content="0; url=x.html"></head><body></body></html>',
        encoding="utf-8",
    )

    count = ads.inject_fallback_switcher(
        tmp_path,
        switcher_url="https://suews.io/docs-test/switcher.json",
        current_version="2026.6.5",
        is_stable=False,
    )
    assert count == 1
    rendered = legacy.read_text(encoding="utf-8")
    assert "suews-docs-fallback-switcher" in rendered
    assert "https://suews.io/docs-test/switcher.json" in rendered
    assert "left:12px;bottom:12px" in rendered
    assert "width:232px" in rendered
    assert "suews-ver-trigger" in rendered
    assert "suews-ver-panel" in rendered
    assert ".suews-ver-item:visited" in rendered
    assert 'html[data-theme="light"] .suews-ver-pill' in rendered
    assert 'html[data-theme="dark"] .suews-ver-pill' in rendered
    assert "suews-docs-fallback-switcher" not in native.read_text(encoding="utf-8")
    assert "suews-docs-fallback-switcher" not in redirect.read_text(encoding="utf-8")


def test_extract_archive_safely_strips_query_suffixes(tmp_path: Path) -> None:
    """Query-suffixed filenames from legacy RTD mirrors are normalised cleanly."""
    tar_path = tmp_path / "query.tar.gz"
    _make_docs_tarball(
        tar_path,
        {
            "index.html": b"<h1>ok</h1>",
            "_static/styles/theme.css?digest=abc123": b"body{}",
            "_static/pygments.css?v=03e4": b".k{}",
        },
    )
    out_dir = tmp_path / "extracted"
    ads.extract_archive_safely(tar_path, out_dir)
    assert (out_dir / "_static" / "styles" / "theme.css").read_text(encoding="utf-8") == "body{}"
    assert (out_dir / "_static" / "pygments.css").read_text(encoding="utf-8") == ".k{}"


def test_rewrite_logo_links_points_modern_and_legacy_logos_to_home(tmp_path: Path) -> None:
    """Top-left logo anchors in modern and legacy archives link to suews.io."""
    root_page = tmp_path / "index.html"
    root_page.write_text(
        '<a class="navbar-brand logo" href="#"><img src="logo.svg"/></a>'
        '<a href="install.html">Install</a>',
        encoding="utf-8",
    )
    sub_page = tmp_path / "inputs" / "forcing.html"
    sub_page.parent.mkdir()
    sub_page.write_text(
        '<a class="navbar-brand logo" href="../index.html"><img src="../logo.svg"/></a>',
        encoding="utf-8",
    )
    legacy_page = tmp_path / "legacy.html"
    legacy_page.write_text(
        '<a href="#" class="icon icon-home"> SUEWS</a>',
        encoding="utf-8",
    )
    redirect_page = tmp_path / "old.html"
    redirect_page.write_text(
        '<meta http-equiv="refresh" content="0; url=new.html">'
        '<a class="navbar-brand logo" href="#">skip</a>',
        encoding="utf-8",
    )

    updated = ads.rewrite_logo_links(tmp_path)
    assert updated == 3
    assert '<a class="navbar-brand logo" href="https://suews.io/">' in root_page.read_text(
        encoding="utf-8"
    )
    assert '<a href="install.html">Install</a>' in root_page.read_text(encoding="utf-8")
    assert '<a class="navbar-brand logo" href="https://suews.io/">' in sub_page.read_text(
        encoding="utf-8"
    )
    assert '<a href="https://suews.io/" class="icon icon-home">' in legacy_page.read_text(
        encoding="utf-8"
    )
    assert 'href="#"' in redirect_page.read_text(encoding="utf-8")


def test_assemble_docs_site_generates_legacy_pdf_redirects_and_switcher_entries(
    tmp_path: Path,
) -> None:
    """PDF-only legacy versions get same-origin redirect stubs and switcher entries."""
    latest_dir = tmp_path / "build_html"
    latest_dir.mkdir()
    (latest_dir / "index.html").write_text("<h1>latest</h1>", encoding="utf-8")

    archives_dir = tmp_path / "archives"
    archives_dir.mkdir()
    _make_docs_tarball(
        archives_dir / "suews-docs-2026.6.5.tar.gz",
        {"index.html": b"<h1>2026.6.5</h1>"},
    )
    _make_docs_tarball(
        archives_dir / "suews-docs-2019a.tar.gz",
        {"index.html": b"<h1>2019a HTML</h1>"},
    )

    archive_yaml = tmp_path / "archive.yaml"
    archive_yaml.write_text(
        "legacy:\n"
        '  - tag: "2019a"\n'
        '    manual_pdf: "https://example.org/SUEWS_V2019a_Manual.pdf"\n'
        '  - tag: "2017b"\n'
        '    manual_pdf: "https://zenodo.org/records/17739547/files/SUEWS_V2017b_Manual.pdf?download=1"\n'
        '  - tag: "2016a"\n'
        '    manual_pdf: "https://zenodo.org/records/17739547/files/SUEWS_V2016a_Manual.pdf?download=1"\n'
        '  - tag: "2014b"\n'
        '    manual_pdf: "https://zenodo.org/records/17739547/files/SUEWS_V2014b_Manual.pdf?download=1"\n',
        encoding="utf-8",
    )

    out_dir = tmp_path / "docs-test"
    summary = ads.assemble_docs_site(
        path_latest=latest_dir,
        path_out=out_dir,
        base_url="https://suews.io/docs-test",
        dir_archives=archives_dir,
        path_archive=archive_yaml,
    )

    assert summary["versions"] == ["2026.6.5", "2019a"]
    assert summary["pdf_versions"] == ["2017b", "2016a", "2014b"]

    # Archived HTML for 2019a is preserved, never overwritten by a PDF redirect stub.
    assert (out_dir / "2019a" / "index.html").read_text(encoding="utf-8") == (
        "<h1>2019a HTML</h1>"
    )

    # PDF-only versions get same-origin redirect stubs to their external PDF URLs.
    stub_2017b = (out_dir / "2017b" / "index.html").read_text(encoding="utf-8")
    assert 'http-equiv="refresh"' in stub_2017b
    assert "SUEWS_V2017b_Manual.pdf" in stub_2017b
    assert "../stable/" in stub_2017b

    switcher = json.loads((out_dir / "switcher.json").read_text(encoding="utf-8"))
    assert [(item["name"], item["version"], item["url"]) for item in switcher] == [
        ("2026.6.5 (stable)", "stable", "https://suews.io/docs-test/stable/"),
        ("dev (latest)", "latest", "https://suews.io/docs-test/latest/"),
        ("2026.6.5", "2026.6.5", "https://suews.io/docs-test/2026.6.5/"),
        ("2019a", "2019a", "https://suews.io/docs-test/2019a/"),
        ("2017b (PDF)", "2017b", "https://suews.io/docs-test/2017b/"),
        ("2016a (PDF)", "2016a", "https://suews.io/docs-test/2016a/"),
        ("2014b (PDF)", "2014b", "https://suews.io/docs-test/2014b/"),
    ]


def test_sync_brand_theme_updates_modern_versions_and_skips_legacy(
    tmp_path: Path,
) -> None:
    """Brand theme sync updates modern sphinx-book-theme trees and skips legacy ones."""
    canonical_css = tmp_path / "canonical-brand.css"
    canonical_css.write_text(":root { --pst-color-background: #0F1119; }\n", encoding="utf-8")

    modern_dir = tmp_path / "2026.6.5"
    (modern_dir / "_static").mkdir(parents=True)
    (modern_dir / "_static" / "brand.css").write_text("/* old */\n", encoding="utf-8")
    page = modern_dir / "index.html"
    page.write_text(
        "<html><head><title>SUEWS</title></head><body>"
        '<a href="https://umep-dev.github.io/SUEWS/brand/showcase.html">Brand</a>'
        "</body></html>",
        encoding="utf-8",
    )
    redirect = modern_dir / "old.html"
    redirect.write_text(
        '<html><head><meta http-equiv="refresh" content="0; url=index.html"></head></html>',
        encoding="utf-8",
    )

    updated = ads.sync_brand_theme(modern_dir, path_brand_css=canonical_css)
    assert updated == 1
    assert (modern_dir / "_static" / "brand.css").read_text(encoding="utf-8") == (
        ":root { --pst-color-background: #0F1119; }\n"
    )
    rendered = page.read_text(encoding="utf-8")
    assert "Instrument+Sans" in rendered
    assert "JetBrains+Mono" in rendered
    assert "https://suews.io/brand/" in rendered
    assert "showcase.html" not in rendered
    assert "Instrument+Sans" not in redirect.read_text(encoding="utf-8")

    # Idempotent on second run
    assert ads.sync_brand_theme(modern_dir, path_brand_css=canonical_css) == 0

    # Legacy RTD archive without _static/brand.css is left untouched
    legacy_dir = tmp_path / "2020a"
    legacy_dir.mkdir()
    legacy_page = legacy_dir / "index.html"
    legacy_page.write_text("<html><head></head><body>Legacy</body></html>", encoding="utf-8")
    assert ads.sync_brand_theme(legacy_dir, path_brand_css=canonical_css) == 0
    assert "Instrument+Sans" not in legacy_page.read_text(encoding="utf-8")


def test_assemble_docs_site_syncs_brand_theme_into_stable_and_archives(
    tmp_path: Path,
) -> None:
    """assemble_docs_site propagates brand.css into modern archives and stable/."""
    latest_dir = tmp_path / "latest_build"
    latest_dir.mkdir()
    (latest_dir / "index.html").write_text(
        "<html><head></head><body>Latest</body></html>", encoding="utf-8"
    )

    archives_dir = tmp_path / "archives"
    archives_dir.mkdir()
    _make_docs_tarball(
        archives_dir / "suews-docs-2026.6.5.tar.gz",
        {
            "index.html": b"<html><head></head><body>Modern</body></html>",
            "_static/brand.css": b"/* old */",
        },
    )
    _make_docs_tarball(
        archives_dir / "suews-docs-2020a.tar.gz",
        {
            "index.html": b"<html><head></head><body>Legacy</body></html>",
        },
    )

    canonical_css = tmp_path / "brand.css"
    canonical_css.write_text("/* unified suews.io theme */\n", encoding="utf-8")

    out_dir = tmp_path / "out"
    summary = ads.assemble_docs_site(
        path_latest=latest_dir,
        path_out=out_dir,
        base_url="https://suews.io/docs",
        dir_archives=archives_dir,
        path_brand_css=canonical_css,
    )
    assert summary["brand_theme_pages"] == 2
    assert (out_dir / "stable" / "_static" / "brand.css").read_text(encoding="utf-8") == (
        "/* unified suews.io theme */\n"
    )
    assert "Instrument+Sans" in (out_dir / "stable" / "index.html").read_text(encoding="utf-8")
    assert "Instrument+Sans" in (out_dir / "2026.6.5" / "index.html").read_text(encoding="utf-8")
    assert "Instrument+Sans" not in (out_dir / "2020a" / "index.html").read_text(encoding="utf-8")


def test_assemble_docs_site_copies_pdfs_and_wires_fallback_links(tmp_path: Path) -> None:
    """Latest, archived, stable, and legacy HTML versions receive PDF manuals and links."""
    latest_dir = tmp_path / "latest_build"
    latest_dir.mkdir()
    (latest_dir / "index.html").write_text(
        '<html><body><div class="version-switcher__container"></div></body></html>',
        encoding="utf-8",
    )
    latest_pdf = tmp_path / "SUEWS.pdf"
    latest_pdf.write_bytes(b"%PDF-1.5 latest")

    archives_dir = tmp_path / "archives"
    archives_dir.mkdir()
    _make_docs_tarball(
        archives_dir / "suews-docs-2026.6.5.tar.gz",
        {"index.html": b"<html><body><h1>2026.6.5</h1></body></html>"},
    )
    (archives_dir / "suews-docs-2026.6.5.pdf").write_bytes(b"%PDF-1.5 2026.6.5")
    _make_docs_tarball(
        archives_dir / "suews-docs-2020a.tar.gz",
        {"index.html": b"<html><body><h1>2020a</h1></body></html>"},
    )
    # Orphan PDF without a matching HTML tarball is ignored safely.
    (archives_dir / "suews-docs-9999.1.1.pdf").write_bytes(b"%PDF-1.5 orphan")

    archive_yaml = tmp_path / "archive.yaml"
    archive_yaml.write_text(
        "legacy:\n"
        '  - tag: "2020a"\n'
        '    manual_pdf: "https://github.com/UMEP-dev/SUEWS/releases/download/2020a/SUEWS_V2020a_Manual.pdf"\n',
        encoding="utf-8",
    )

    out_dir = tmp_path / "out"
    summary = ads.assemble_docs_site(
        path_latest=latest_dir,
        path_out=out_dir,
        base_url="https://suews.io/docs",
        path_latest_pdf=latest_pdf,
        dir_archives=archives_dir,
        path_archive=archive_yaml,
    )

    assert (out_dir / "latest" / "suews-docs-latest.pdf").read_bytes() == b"%PDF-1.5 latest"
    assert (out_dir / "2026.6.5" / "suews-docs-2026.6.5.pdf").read_bytes() == b"%PDF-1.5 2026.6.5"
    assert (out_dir / "stable" / "suews-docs-2026.6.5.pdf").read_bytes() == b"%PDF-1.5 2026.6.5"
    assert not (out_dir / "9999.1.1").exists()
    assert summary["pdfs_published"] == ["latest", "2026.6.5", "stable"]

    html_2026 = (out_dir / "2026.6.5" / "index.html").read_text(encoding="utf-8")
    assert "https://suews.io/docs/2026.6.5/suews-docs-2026.6.5.pdf" in html_2026
    html_stable = (out_dir / "stable" / "index.html").read_text(encoding="utf-8")
    assert "https://suews.io/docs/stable/suews-docs-2026.6.5.pdf" in html_stable
    html_2020a = (out_dir / "2020a" / "index.html").read_text(encoding="utf-8")
    assert "SUEWS_V2020a_Manual.pdf" in html_2020a


def test_assemble_docs_site_rejects_missing_latest_pdf(tmp_path: Path) -> None:
    """Passing a missing --latest-pdf fails loudly instead of silently skipping."""
    latest_dir = tmp_path / "latest_build"
    latest_dir.mkdir()
    (latest_dir / "index.html").write_text("<h1>latest</h1>", encoding="utf-8")

    with pytest.raises(FileNotFoundError, match="Latest PDF manual not found"):
        ads.assemble_docs_site(
            path_latest=latest_dir,
            path_out=tmp_path / "out",
            base_url="https://suews.io/docs",
            path_latest_pdf=tmp_path / "missing.pdf",
            fallback_stable_from_latest=True,
        )


def test_assemble_docs_site_rejects_traversal_pdf_and_archive_tags(tmp_path: Path) -> None:
    """Dot-dot tags in archive or PDF filenames cannot write outside path_out."""
    latest_dir = tmp_path / "latest_build"
    latest_dir.mkdir()
    (latest_dir / "index.html").write_text("<h1>latest</h1>", encoding="utf-8")

    archives_dir = tmp_path / "archives"
    archives_dir.mkdir()
    (archives_dir / "suews-docs-...pdf").write_bytes(b"%PDF-1.5 evil")

    with pytest.raises(ValueError, match="Unsafe PDF version tag"):
        ads.assemble_docs_site(
            path_latest=latest_dir,
            path_out=tmp_path / "out_pdf",
            base_url="https://suews.io/docs",
            dir_archives=archives_dir,
            fallback_stable_from_latest=True,
        )
    assert not (tmp_path / "suews-docs-...pdf").exists()

    tar_archives_dir = tmp_path / "tar_archives"
    tar_archives_dir.mkdir()
    _make_docs_tarball(
        tar_archives_dir / "suews-docs-...tar.gz",
        {"index.html": b"<h1>evil</h1>"},
    )
    with pytest.raises(ValueError, match="Unsafe archive version tag"):
        ads.assemble_docs_site(
            path_latest=latest_dir,
            path_out=tmp_path / "out_tar",
            base_url="https://suews.io/docs",
            dir_archives=tar_archives_dir,
            fallback_stable_from_latest=True,
        )


def test_inject_fallback_switcher_handles_native_switcher_pdf_and_updates_idempotently(
    tmp_path: Path,
) -> None:
    """PDF links are added to native-switcher pages lacking native PDF controls, and fallback snippets update idempotently."""
    native_no_pdf = tmp_path / "native_no_pdf.html"
    native_no_pdf.write_text(
        '<html><body><div class="version-switcher__container"></div></body></html>',
        encoding="utf-8",
    )
    native_with_pdf = tmp_path / "native_with_pdf.html"
    native_with_pdf.write_text(
        '<html><body><div class="version-switcher__container"></div>'
        '<div class="suews-pdf-download"><a href="suews-docs-2026.6.5.pdf">PDF</a></div>'
        "</body></html>",
        encoding="utf-8",
    )
    legacy = tmp_path / "legacy.html"
    legacy.write_text("<html><body><h1>2025.10.15</h1></body></html>", encoding="utf-8")

    # Initial pass without PDF injects only the legacy fallback switcher.
    count_initial = ads.inject_fallback_switcher(
        tmp_path,
        switcher_url="https://suews.io/docs/switcher.json",
        current_version="2026.6.5",
        is_stable=False,
        pdf_url=None,
    )
    assert count_initial == 1
    assert "suews-docs-pdf-link" not in native_no_pdf.read_text(encoding="utf-8")

    # Second pass with PDF updates both native_no_pdf and the existing legacy snippet,
    # while leaving native_with_pdf untouched.
    pdf_url = "https://suews.io/docs/2026.6.5/suews-docs-2026.6.5.pdf"
    count_with_pdf = ads.inject_fallback_switcher(
        tmp_path,
        switcher_url="https://suews.io/docs/switcher.json",
        current_version="2026.6.5",
        is_stable=False,
        pdf_url=pdf_url,
    )
    assert count_with_pdf == 2
    assert "suews-docs-pdf-link" in native_no_pdf.read_text(encoding="utf-8")
    assert pdf_url in native_no_pdf.read_text(encoding="utf-8")
    assert "suews-docs-pdf-link" not in native_with_pdf.read_text(encoding="utf-8")
    assert pdf_url in legacy.read_text(encoding="utf-8")

    # Repeating the identical pass is a no-op (idempotent).
    count_repeat = ads.inject_fallback_switcher(
        tmp_path,
        switcher_url="https://suews.io/docs/switcher.json",
        current_version="2026.6.5",
        is_stable=False,
        pdf_url=pdf_url,
    )
    assert count_repeat == 0


def test_inject_fallback_switcher_escapes_script_closing_sequences(tmp_path: Path) -> None:
    """URLs embedded inside generated <script> snippets escape </script> sequences."""
    page = tmp_path / "index.html"
    page.write_text("<html><body><h1>legacy</h1></body></html>", encoding="utf-8")
    evil_url = "https://example.org/</script><script>alert(1)</script>.pdf"
    ads.inject_fallback_switcher(
        tmp_path,
        switcher_url="https://suews.io/docs/switcher.json",
        current_version="2019a",
        is_stable=False,
        pdf_url=evil_url,
    )
    rendered = page.read_text(encoding="utf-8")
    assert "</script><script>alert(1)" not in rendered
    assert "\\u003c/script\\u003e" in rendered


def test_assemble_docs_site_fallback_stable_with_missing_explicit_tag_injects_pdf_link(
    tmp_path: Path,
) -> None:
    """When an explicit --stable-tag is unavailable and fallback mirrors latest/, stable/ keeps the PDF link."""
    latest_dir = tmp_path / "latest_build"
    latest_dir.mkdir()
    (latest_dir / "index.html").write_text(
        '<html><body><div class="version-switcher__container"></div><h1>latest</h1></body></html>',
        encoding="utf-8",
    )
    latest_pdf = tmp_path / "SUEWS.pdf"
    latest_pdf.write_bytes(b"%PDF-1.5 latest")

    out_dir = tmp_path / "out"
    summary = ads.assemble_docs_site(
        path_latest=latest_dir,
        path_out=out_dir,
        base_url="https://suews.io/docs",
        path_latest_pdf=latest_pdf,
        stable_tag="2099.1.1",
        fallback_stable_from_latest=True,
    )
    assert (out_dir / "stable" / "suews-docs-latest.pdf").read_bytes() == b"%PDF-1.5 latest"
    assert "stable" in summary["pdfs_published"]
    stable_html = (out_dir / "stable" / "index.html").read_text(encoding="utf-8")
    assert "suews-docs-pdf-link" in stable_html
    assert "https://suews.io/docs/stable/suews-docs-latest.pdf" in stable_html
