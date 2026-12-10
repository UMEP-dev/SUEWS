#!/usr/bin/env python3
"""Assemble a multi-version Sphinx documentation tree for GitHub Pages.

Packages the freshly built development docs (``latest/``), archived version
tarballs (``<tag>/`` and ``stable/``), a PyData/Sphinx-Book-Theme
``switcher.json`` manifest, a root redirect ``index.html`` -> ``./stable/``,
and static HTML redirect stubs from ``docs/redirects.yaml``.
"""

import argparse
import html
import json
from pathlib import Path
import re
import shutil
import tarfile
from typing import Any

import yaml

ARCHIVE_NAME_RE = re.compile(r"^suews-docs-(?P<tag>[A-Za-z0-9._-]+)\.tar\.gz$")
PDF_NAME_RE = re.compile(r"^suews-docs-(?P<tag>[A-Za-z0-9._-]+)\.pdf$")
CALVER_RE = re.compile(r"^(?P<year>\d{4})\.(?P<month>\d+)\.(?P<day>\d+)$")
SITE_HOME_URL = "https://suews.io/"
_NAVBAR_LOGO_RE = re.compile(r'<a class="navbar-brand logo" href="[^"]*">')
_RTD_HOME_RE = re.compile(r'<a href="[^"]*" class="icon icon-home">')
BRAND_FONTS_CSS_URL = (
    "https://fonts.googleapis.com/css2?"
    "family=Instrument+Sans:wght@400;500;600;700&"
    "family=JetBrains+Mono:wght@400;500&display=swap"
)
LEGACY_BRAND_SHOWCASE_URL = "https://umep-dev.github.io/SUEWS/brand/showcase.html"
BRAND_HOME_URL = "https://suews.io/brand/"


def sort_version_tags(tags: list[str]) -> list[str]:
    """Sort release tags newest first, placing CalVer tags ahead of legacy ones.

    Parameters
    ----------
    tags : list[str]
        Release version tags such as ``2026.6.5`` or ``2020a``.

    Returns
    -------
    list[str]
        Tags sorted from newest to oldest.
    """

    def _sort_key(tag: str) -> tuple[int, tuple[int, ...], str]:
        match = CALVER_RE.match(tag)
        if match:
            return (
                2,
                (
                    int(match.group("year")),
                    int(match.group("month")),
                    int(match.group("day")),
                ),
                tag,
            )
        year_match = re.match(r"^(\d{4})([a-z]?)(?:\.(\d+))?$", tag)
        if year_match:
            suffix = ord(year_match.group(2)) if year_match.group(2) else 0
            patch = int(year_match.group(3)) if year_match.group(3) else 0
            return (1, (int(year_match.group(1)), suffix, patch), tag)
        return (0, (0,), tag)

    return sorted(tags, key=_sort_key, reverse=True)


def extract_archive_safely(path_archive: Path, path_dest: Path) -> None:
    """Extract a ``.tar.gz`` docs archive safely without path traversal.

    Rejects absolute paths, ``..`` segments, symlinks, hardlinks, and device
    nodes before writing any files to disk.

    Parameters
    ----------
    path_archive : Path
        Path to the ``suews-docs-<tag>.tar.gz`` archive.
    path_dest : Path
        Target directory where archive files are written.

    Raises
    ------
    ValueError
        If any archive member is unsafe (traversal, symlink, or special file).
    """
    if path_dest.exists():
        shutil.rmtree(path_dest)
    path_dest.mkdir(parents=True, exist_ok=True)
    dest_resolved = path_dest.resolve()

    with tarfile.open(path_archive, mode="r:gz") as tar:
        members = tar.getmembers()
        normalized_members: list[tuple[tarfile.TarInfo, Path]] = []
        for member in members:
            if (
                member.issym()
                or member.islnk()
                or not (member.isfile() or member.isdir())
            ):
                raise ValueError(
                    f"Refusing non-regular tar member {member.name!r} in {path_archive.name}"
                )
            # Legacy RTD mirrors saved query-suffixed static URLs literally
            # (e.g. ``theme.css?digest=abc``); strip any query suffix so static
            # hosts serve the asset cleanly.
            clean_name = member.name.split("?", 1)[0]
            if not clean_name or clean_name in {".", "./"}:
                continue
            rel_path = Path(clean_name)
            if rel_path.is_absolute() or ".." in rel_path.parts:
                raise ValueError(
                    f"Refusing unsafe tar member path {member.name!r} in {path_archive.name}"
                )
            target_path = (dest_resolved / rel_path).resolve()
            if not target_path.is_relative_to(dest_resolved):
                raise ValueError(
                    f"Tar member escapes destination: {member.name!r} in {path_archive.name}"
                )
            normalized_members.append((member, target_path))

        for member, target_path in normalized_members:
            if member.isdir():
                target_path.mkdir(parents=True, exist_ok=True)
                continue
            target_path.parent.mkdir(parents=True, exist_ok=True)
            src = tar.extractfile(member)
            if src is None:
                continue
            with src, target_path.open("wb") as dst:
                shutil.copyfileobj(src, dst)


def load_legacy_pdf_manuals(path_archive: Path) -> dict[str, str]:
    """Load legacy version tag to PDF manual URL mappings from ``archive.yaml``.

    Parameters
    ----------
    path_archive : Path
        Path to ``site/releases/archive.yaml``.

    Returns
    -------
    dict[str, str]
        Mapping of version tag to public PDF URL for entries declaring
        ``manual_pdf``.
    """
    raw: dict[str, Any] = yaml.safe_load(path_archive.read_text(encoding="utf-8")) or {}
    manuals: dict[str, str] = {}
    for entry in raw.get("legacy", []):
        tag = str(entry.get("tag", "")).strip()
        pdf_url = str(entry.get("manual_pdf") or "").strip()
        if not tag or not pdf_url:
            continue
        if not re.fullmatch(r"[A-Za-z0-9._-]+", tag) or ".." in tag:
            raise ValueError(f"Unsafe legacy version tag in archive.yaml: {tag!r}")
        if not pdf_url.startswith(("https://", "http://")):
            raise ValueError(f"Non-HTTP manual_pdf URL for {tag!r}: {pdf_url!r}")
        manuals[tag] = pdf_url
    return manuals


def build_switcher_manifest(
    *,
    base_url: str,
    stable_tag: str | None,
    version_tags: list[str],
    pdf_version_tags: list[str] | None = None,
) -> list[dict[str, Any]]:
    """Build a ``pydata-sphinx-theme`` ``switcher.json`` payload.

    Parameters
    ----------
    base_url : str
        Public docs base URL without trailing slash (for example
        ``https://suews.io/docs-test``).
    stable_tag : str | None
        Release tag aliased by ``stable/``, if any.
    version_tags : list[str]
        Archived HTML release tags to list in the switcher.
    pdf_version_tags : list[str] | None, optional
        Older release tags archived only as PDF manuals; each points to a
        same-origin redirect stub at ``<base_url>/<tag>/`` to avoid cross-origin
        switcher probes, by default ``None``.

    Returns
    -------
    list[dict[str, Any]]
        Ordered switcher entries with ``preferred: True`` on ``stable``.
    """
    root = base_url.rstrip("/")
    stable_label = f"{stable_tag} (stable)" if stable_tag else "stable"
    entries: list[dict[str, Any]] = [
        {
            "name": stable_label,
            "version": "stable",
            "url": f"{root}/stable/",
            "preferred": True,
        },
        {
            "name": "dev (latest)",
            "version": "latest",
            "url": f"{root}/latest/",
        },
    ]
    html_set = set(version_tags)
    for tag in sort_version_tags(version_tags):
        entries.append({
            "name": tag,
            "version": tag,
            "url": f"{root}/{tag}/",
        })
    pdf_only = [tag for tag in (pdf_version_tags or []) if tag not in html_set]
    for tag in sort_version_tags(pdf_only):
        entries.append({
            "name": f"{tag} (PDF)",
            "version": tag,
            "url": f"{root}/{tag}/",
        })
    return entries


def _render_redirect_html(target_url: str) -> str:
    """Build a minimal static HTML redirect page."""
    target_esc = html.escape(target_url, quote=True)
    return (
        "<!DOCTYPE html>\n"
        '<html lang="en">\n'
        "<head>\n"
        '    <meta charset="UTF-8">\n'
        f'    <meta http-equiv="refresh" content="0; url={target_esc}">\n'
        f'    <link rel="canonical" href="{target_esc}">\n'
        "    <title>Redirecting&hellip;</title>\n"
        "</head>\n"
        "<body>\n"
        f'    <p>Redirecting to <a href="{target_esc}">{target_esc}</a>.</p>\n'
        "</body>\n"
        "</html>\n"
    )


def _render_pdf_redirect_html(tag: str, pdf_url: str) -> str:
    """Build a same-origin redirect page for a PDF-only historical release."""
    tag_esc = html.escape(tag)
    url_esc = html.escape(pdf_url, quote=True)
    return (
        "<!DOCTYPE html>\n"
        '<html lang="en">\n'
        "<head>\n"
        '    <meta charset="UTF-8">\n'
        '    <meta name="viewport" content="width=device-width, initial-scale=1.0">\n'
        f'    <meta http-equiv="refresh" content="0; url={url_esc}">\n'
        f"    <title>SUEWS v{tag_esc} Manual (PDF)</title>\n"
        "    <style>"
        "body{font-family:system-ui,-apple-system,sans-serif;max-width:42rem;"
        "margin:4rem auto;padding:0 1.25rem;line-height:1.6;color:#1d202b;}"
        "a{color:#2c5282;} .actions{margin-top:1.25rem;display:flex;gap:1.25rem;}"
        "</style>\n"
        "</head>\n"
        "<body>\n"
        f"    <h1>SUEWS v{tag_esc} User Manual (PDF)</h1>\n"
        "    <p>This historical release is archived as a PDF manual. Your browser "
        "should open or download the PDF automatically.</p>\n"
        '    <div class="actions">\n'
        f'        <a href="{url_esc}">Download SUEWS v{tag_esc} PDF manual</a>\n'
        '        <a href="../stable/">Return to current SUEWS documentation</a>\n'
        "    </div>\n"
        "</body>\n"
        "</html>\n"
    )


def _compute_redirect_target(source_rel: str, destination: str) -> str:
    """Resolve a redirect destination relative to ``source_rel``."""
    if destination.startswith(("http://", "https://", "/")):
        return destination
    depth = len(Path(source_rel).parent.parts)
    prefix = "../" * depth
    return f"{prefix}{destination}"


_FALLBACK_SWITCHER_START = "<!-- suews-docs-fallback-switcher -->"
_FALLBACK_SWITCHER_END = "<!-- /suews-docs-fallback-switcher -->"
_FALLBACK_SWITCHER_RE = re.compile(
    r"\n?<!-- suews-docs-fallback-switcher -->.*?<!-- /suews-docs-fallback-switcher -->\n?",
    re.DOTALL,
)
_LEGACY_FALLBACK_SWITCHER_RE = re.compile(
    r"\n?<!-- suews-docs-fallback-switcher -->.*?</script>\n?",
    re.DOTALL,
)
_PDF_LINK_START = "<!-- suews-docs-pdf-link -->"
_PDF_LINK_END = "<!-- /suews-docs-pdf-link -->"
_PDF_LINK_RE = re.compile(
    r"\n?<!-- suews-docs-pdf-link -->.*?<!-- /suews-docs-pdf-link -->\n?",
    re.DOTALL,
)


def _js_json(value: object) -> str:
    """Serialize *value* as JSON safe to embed inside an HTML ``<script>`` tag."""
    return (
        json.dumps(value)
        .replace("<", "\\u003c")
        .replace(">", "\\u003e")
        .replace("&", "\\u0026")
        .replace("\u2028", "\\u2028")
        .replace("\u2029", "\\u2029")
    )


def _render_pdf_link_snippet(*, pdf_url: str) -> str:
    """Return a self-contained PDF download control for archives with a native switcher."""
    pdf_js = _js_json(pdf_url)
    return (
        f"\n{_PDF_LINK_START}\n"
        "<style>"
        ".suews-pdf-fallback{margin:0.5rem 0.75rem 0;}"
        ".suews-pdf-fallback a{display:flex;align-items:center;justify-content:center;"
        "gap:0.4rem;width:100%;padding:0.45rem 0.75rem;border-radius:6px;"
        "font-size:0.85rem;font-weight:600;text-decoration:none;"
        "color:var(--pst-color-primary,#0077B6);"
        "background:var(--pst-color-surface,#f8f9fa);"
        "border:1px solid var(--pst-color-border,#d0d7de);}"
        ".suews-pdf-fallback a:hover{text-decoration:underline;}"
        ".suews-pdf-fallback--floating{position:fixed;left:12px;bottom:12px;z-index:9990;margin:0;}"
        "</style>\n"
        "<script>(function(){"
        f"var pdfUrl={pdf_js};"
        "var wrap=document.createElement('div');wrap.className='suews-pdf-download suews-pdf-fallback';"
        "var a=document.createElement('a');a.href=pdfUrl;a.textContent='Download PDF';"
        "a.title='Download this documentation version as a PDF manual';"
        "wrap.appendChild(a);"
        "var host=document.querySelector('.sidebar-primary-items__end')"
        "||document.querySelector('.bd-sidebar-primary');"
        "if(host){host.appendChild(wrap);}"
        "else{wrap.className+=' suews-pdf-fallback--floating';document.body.appendChild(wrap);}"
        "})();</script>\n"
        f"{_PDF_LINK_END}\n"
    )


def _render_fallback_switcher_snippet(
    *,
    switcher_url: str,
    current_version: str,
    is_stable: bool,
    pdf_url: str | None = None,
) -> str:
    """Return a self-contained Read the Docs–style version and PDF flyout for archived HTML."""
    switcher_js = _js_json(switcher_url)
    version_js = _js_json(current_version)
    stable_js = "true" if is_stable else "false"
    pdf_js = _js_json(pdf_url) if pdf_url else "null"
    return (
        f"\n{_FALLBACK_SWITCHER_START}\n"
        "<style>"
        ".suews-ver-pill{"
        "--sv-bg:#151824;--sv-panel:#1A1D2E;--sv-hover:rgba(255,255,255,.07);"
        "--sv-fg:rgba(255,255,255,.92);--sv-muted:rgba(255,255,255,.62);"
        "--sv-border:rgba(255,255,255,.13);--sv-accent:#F7B538;"
        "--sv-accent-bg:rgba(247,181,56,.14);--sv-shadow:0 8px 24px rgba(0,0,0,.42);"
        "position:fixed;left:12px;bottom:12px;z-index:9990;"
        "width:232px;max-width:calc(100vw - 24px);"
        "font-family:var(--pst-font-family-base,'Instrument Sans',system-ui,-apple-system,sans-serif);"
        "font-size:12.5px;line-height:1.35;color:var(--sv-fg);"
        "background:var(--sv-bg);border:1px solid var(--sv-border);"
        "border-radius:6px;box-shadow:var(--sv-shadow);overflow:hidden;}"
        'html[data-theme="light"] .suews-ver-pill{'
        "--sv-bg:#FFFFFF;--sv-panel:#F8FAFC;--sv-hover:rgba(5,88,165,.06);"
        "--sv-fg:#1E293B;--sv-muted:#475569;--sv-border:#CBD5E1;"
        "--sv-accent:#0558a5;--sv-accent-bg:rgba(5,88,165,.10);"
        "--sv-shadow:0 8px 24px rgba(15,23,42,.12);}"
        'html[data-theme="dark"] .suews-ver-pill{'
        "--sv-bg:#151824;--sv-panel:#1A1D2E;--sv-hover:rgba(255,255,255,.07);"
        "--sv-fg:rgba(255,255,255,.92);--sv-muted:rgba(255,255,255,.62);"
        "--sv-border:rgba(255,255,255,.13);--sv-accent:#F7B538;"
        "--sv-accent-bg:rgba(247,181,56,.14);--sv-shadow:0 8px 24px rgba(0,0,0,.42);}"
        ".suews-ver-trigger{"
        "display:flex;align-items:center;justify-content:space-between;gap:8px;"
        "width:100%;margin:0;padding:8px 11px;border:0;background:transparent;"
        "color:var(--sv-fg);font:inherit;cursor:pointer;text-align:left;}"
        ".suews-ver-trigger:hover{background:var(--sv-hover);}"
        ".suews-ver-trigger:focus-visible,.suews-ver-pill a:focus-visible{"
        "outline:2px solid var(--sv-accent);outline-offset:-2px;}"
        ".suews-ver-trigger-main{display:flex;align-items:center;gap:6px;min-width:0;}"
        ".suews-ver-icon{flex:0 0 auto;color:var(--sv-accent);}"
        ".suews-ver-prefix{font-family:var(--pst-font-family-monospace,'JetBrains Mono',ui-monospace,monospace);"
        "font-size:11px;color:var(--sv-muted);}"
        ".suews-ver-cur{font-weight:600;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;}"
        ".suews-ver-chev{flex:0 0 auto;color:var(--sv-muted);transition:transform .16s ease;}"
        ".suews-ver-pill.is-open .suews-ver-chev{transform:rotate(180deg);}"
        ".suews-ver-panel{display:none;background:var(--sv-panel);border-bottom:1px solid var(--sv-border);}"
        ".suews-ver-pill.is-open .suews-ver-panel{display:block;}"
        ".suews-ver-sec{padding:9px 11px;border-top:1px solid var(--sv-border);}"
        ".suews-ver-sec:first-child{border-top:0;}"
        ".suews-ver-hd{margin:0 0 6px;font-family:var(--pst-font-family-monospace,'JetBrains Mono',ui-monospace,monospace);"
        "font-size:10px;font-weight:600;letter-spacing:.14em;text-transform:uppercase;color:var(--sv-muted);}"
        ".suews-ver-grid{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:4px;"
        "max-height:240px;overflow-y:auto;}"
        ".suews-ver-item,.suews-ver-item:visited{display:block;padding:4px 7px;border-radius:4px;font-size:12px;"
        "color:var(--sv-fg);text-decoration:none;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;}"
        ".suews-ver-item:hover{background:var(--sv-hover);color:var(--sv-accent);text-decoration:none;}"
        ".suews-ver-item.is-active,.suews-ver-item.is-active:visited{background:var(--sv-accent-bg);color:var(--sv-accent);font-weight:600;}"
        ".suews-ver-item.is-wide{grid-column:1 / -1;}"
        ".suews-ver-pill a.suews-ver-pdf,.suews-ver-pill a.suews-ver-pdf:visited{"
        "display:flex;align-items:center;justify-content:space-between;gap:8px;"
        "padding:6px 9px;border-radius:5px;border:1px solid var(--sv-border);"
        "background:var(--sv-bg);color:var(--sv-fg);font-size:12px;font-weight:500;"
        "text-decoration:none;transition:border-color .15s ease,color .15s ease;}"
        ".suews-ver-pill a.suews-ver-pdf:hover{border-color:var(--sv-accent);color:var(--sv-accent);text-decoration:none;}"
        ".suews-ver-pdf-left{display:inline-flex;align-items:center;gap:6px;}"
        ".suews-ver-pdf-tag{font-family:var(--pst-font-family-monospace,'JetBrains Mono',ui-monospace,monospace);"
        "font-size:10px;font-weight:600;color:var(--sv-accent);letter-spacing:.06em;}"
        ".suews-ver-links{display:flex;align-items:center;gap:10px;flex-wrap:wrap;}"
        ".suews-ver-links a,.suews-ver-links a:visited{font-size:11.5px;color:var(--sv-muted);text-decoration:none;}"
        ".suews-ver-links a:hover{color:var(--sv-accent);text-decoration:underline;}"
        "@media (max-width:959px){.suews-ver-pill{width:auto;min-width:196px;}}"
        "@media (prefers-reduced-motion:reduce){.suews-ver-chev,.suews-ver-pill a.suews-ver-pdf{transition:none;}}"
        "</style>\n"
        "<script>(function(){"
        f"var url={switcher_js},cur={version_js},isStable={stable_js},pdfUrl={pdf_js};"
        "function mkSvg(w,h,d,cls){"
        "var ns='http://www.w3.org/2000/svg',s=document.createElementNS(ns,'svg');"
        "s.setAttribute('viewBox','0 0 16 16');s.setAttribute('width',String(w));"
        "s.setAttribute('height',String(h));s.setAttribute('aria-hidden','true');"
        "if(cls)s.setAttribute('class',cls);"
        "var p=document.createElementNS(ns,'path');p.setAttribute('fill','currentColor');p.setAttribute('d',d);"
        "s.appendChild(p);return s;}"
        "fetch(url).then(function(r){return r.ok?r.json():[];}).then(function(items){"
        "if(!Array.isArray(items)||!items.length)return;"
        "var active=null;"
        "items.forEach(function(it){if(it.version===cur||(isStable&&it.version==='stable'))active=it;});"
        "var curLabel=active?(active.name||active.version):(isStable?'stable':cur);"
        "var box=document.createElement('div');box.className='suews-ver-pill';"
        "box.setAttribute('role','region');box.setAttribute('aria-label','Documentation versions and downloads');"
        "var panel=document.createElement('div');panel.className='suews-ver-panel';panel.id='suews-ver-panel';"
        "var vSec=document.createElement('div');vSec.className='suews-ver-sec';"
        "var vHd=document.createElement('div');vHd.className='suews-ver-hd';vHd.textContent='Versions';"
        "vSec.appendChild(vHd);"
        "var grid=document.createElement('div');grid.className='suews-ver-grid';"
        "items.forEach(function(it){"
        "var a=document.createElement('a');a.className='suews-ver-item';"
        "var lbl=it.name||it.version;a.href=it.url;a.textContent=lbl;a.title=lbl;"
        "if(lbl.length>12)a.className+=' is-wide';"
        "if(it===active){a.className+=' is-active';a.setAttribute('aria-current','page');}"
        "grid.appendChild(a);});"
        "vSec.appendChild(grid);panel.appendChild(vSec);"
        "if(pdfUrl){"
        "var dSec=document.createElement('div');dSec.className='suews-ver-sec';"
        "var dHd=document.createElement('div');dHd.className='suews-ver-hd';dHd.textContent='Downloads';"
        "dSec.appendChild(dHd);"
        "var dl=document.createElement('a');dl.className='suews-ver-pdf';dl.href=pdfUrl;"
        "dl.title='Download PDF manual';"
        "var dlL=document.createElement('span');dlL.className='suews-ver-pdf-left';"
        "dlL.appendChild(mkSvg(13,13,'M8 1a.75.75 0 0 1 .75.75v6.69l2.22-2.22a.75.75 0 1 1 1.06 1.06l-3.5 3.5a.75.75 0 0 1-1.06 0l-3.5-3.5a.75.75 0 1 1 1.06-1.06l2.22 2.22V1.75A.75.75 0 0 1 8 1ZM2.75 13.5a.75.75 0 0 0 0 1.5h10.5a.75.75 0 0 0 0-1.5H2.75Z',''));"
        "var dlT=document.createElement('span');dlT.textContent='PDF manual';dlL.appendChild(dlT);"
        "var dlTag=document.createElement('span');dlTag.className='suews-ver-pdf-tag';dlTag.textContent='PDF';"
        "dl.appendChild(dlL);dl.appendChild(dlTag);dSec.appendChild(dl);panel.appendChild(dSec);}"
        "var lSec=document.createElement('div');lSec.className='suews-ver-sec';"
        "var lHd=document.createElement('div');lHd.className='suews-ver-hd';lHd.textContent='On SUEWS';"
        "var lRow=document.createElement('div');lRow.className='suews-ver-links';"
        "[['Releases','https://suews.io/releases/'],['GitHub','https://github.com/UMEP-dev/SUEWS'],['Community','https://community.suews.io']].forEach(function(pair){"
        "var lk=document.createElement('a');lk.href=pair[1];lk.textContent=pair[0];lRow.appendChild(lk);});"
        "lSec.appendChild(lHd);lSec.appendChild(lRow);panel.appendChild(lSec);"
        "var btn=document.createElement('button');btn.type='button';btn.className='suews-ver-trigger';"
        "btn.setAttribute('aria-expanded','false');btn.setAttribute('aria-controls','suews-ver-panel');"
        "var main=document.createElement('span');main.className='suews-ver-trigger-main';"
        "main.appendChild(mkSvg(14,14,'M2 2.5A2.5 2.5 0 0 1 4.5 0h8.75a.75.75 0 0 1 .75.75v12.5a.75.75 0 0 1-.75.75h-2.5a.75.75 0 0 1 0-1.5h1.75v-2h-8a1 1 0 0 0-.714 1.7.75.75 0 1 1-1.072 1.05A2.495 2.495 0 0 1 2 11.5Zm10.5-1h-8a1 1 0 0 0-1 1v6.708A2.486 2.486 0 0 1 4.5 9h8Z','suews-ver-icon'));"
        "var pre=document.createElement('span');pre.className='suews-ver-prefix';pre.textContent='v:';"
        "var curEl=document.createElement('span');curEl.className='suews-ver-cur';curEl.textContent=curLabel;"
        "main.appendChild(pre);main.appendChild(curEl);"
        "btn.appendChild(main);"
        "btn.appendChild(mkSvg(12,12,'M3.22 10.53a.75.75 0 0 1 0-1.06l4.25-4.25a.75.75 0 0 1 1.06 0l4.25 4.25a.75.75 0 0 1-1.06 1.06L8 6.81 4.28 10.53a.75.75 0 0 1-1.06 0Z','suews-ver-chev'));"
        "function setOpen(open){box.classList.toggle('is-open',open);btn.setAttribute('aria-expanded',open?'true':'false');}"
        "btn.addEventListener('click',function(e){e.stopPropagation();setOpen(!box.classList.contains('is-open'));});"
        "document.addEventListener('click',function(e){if(!box.contains(e.target))setOpen(false);});"
        "document.addEventListener('keydown',function(e){if(e.key==='Escape'&&box.classList.contains('is-open')){setOpen(false);btn.focus();}});"
        "box.appendChild(panel);box.appendChild(btn);document.body.appendChild(box);"
        "}).catch(function(){});"
        "})();</script>\n"
        f"{_FALLBACK_SWITCHER_END}\n"
    )


def inject_fallback_switcher(
    path_version_dir: Path,
    *,
    switcher_url: str,
    current_version: str,
    is_stable: bool,
    pdf_url: str | None = None,
) -> int:
    """Inject or update a version switcher and PDF control in archived HTML.

    Pages that already carry both ``version-switcher__container`` (native
    ``pydata-sphinx-theme`` switcher) and ``suews-pdf-download`` (native
    sidebar PDF button), as well as static redirect stubs, are left untouched.
    Pages with a native switcher but no native PDF button receive a lightweight
    PDF link snippet when ``pdf_url`` is given. Pages with an existing fallback
    switcher snippet are updated idempotently so newly backfilled PDF links are
    picked up cleanly.

    Parameters
    ----------
    path_version_dir : Path
        Root directory of an archived documentation version.
    switcher_url : str
        Public URL of ``switcher.json``.
    current_version : str
        Version identifier represented by ``path_version_dir``.
    is_stable : bool
        Whether ``path_version_dir`` is the ``stable/`` alias.
    pdf_url : str | None, optional
        Optional public URL to the version's PDF manual, rendered beside the
        version selector inside the switcher pill (or as a standalone sidebar
        link when a native switcher is present without a native PDF button).

    Returns
    -------
    int
        Number of HTML files updated.
    """
    snippet = _render_fallback_switcher_snippet(
        switcher_url=switcher_url,
        current_version=current_version,
        is_stable=is_stable,
        pdf_url=pdf_url,
    )
    pdf_snippet = _render_pdf_link_snippet(pdf_url=pdf_url) if pdf_url else None
    updated = 0
    for html_path in sorted(path_version_dir.rglob("*.html")):
        text = html_path.read_text(encoding="utf-8", errors="replace")
        if 'http-equiv="refresh"' in text or "</body>" not in text:
            continue

        new_text = text
        if "version-switcher__container" in text:
            has_injected_pdf = _PDF_LINK_START in text
            has_native_pdf = "suews-pdf-download" in text and not has_injected_pdf
            if has_native_pdf:
                continue
            if pdf_snippet is not None:
                if has_injected_pdf:
                    new_text = _PDF_LINK_RE.sub(lambda _: pdf_snippet, text, count=1)
                else:
                    new_text = text.replace("</body>", pdf_snippet + "</body>", 1)
            elif has_injected_pdf:
                new_text = _PDF_LINK_RE.sub("", text, count=1)
        elif _FALLBACK_SWITCHER_START in text:
            if _FALLBACK_SWITCHER_END in text:
                new_text = _FALLBACK_SWITCHER_RE.sub(lambda _: snippet, text, count=1)
            else:
                new_text = _LEGACY_FALLBACK_SWITCHER_RE.sub(lambda _: snippet, text, count=1)
        else:
            new_text = text.replace("</body>", snippet + "</body>", 1)

        if new_text != text:
            html_path.write_text(new_text, encoding="utf-8")
            updated += 1
    return updated


def rewrite_logo_links(
    path_version_dir: Path,
    *,
    home_url: str = SITE_HOME_URL,
) -> int:
    """Point the top-left documentation logo link back to the main site home.

    Updates both modern ``sphinx-book-theme`` / ``pydata-sphinx-theme``
    (``<a class="navbar-brand logo" href="...">``) and legacy RTD-themed
    (``<a href="..." class="icon icon-home">``) HTML files across frozen
    archived releases while skipping static redirect stubs.

    Parameters
    ----------
    path_version_dir : Path
        Root directory of one rendered documentation version.
    home_url : str, optional
        Destination URL for the top-left brand link, by default
        ``"https://suews.io/"``.

    Returns
    -------
    int
        Number of HTML files updated.
    """
    home_esc = html.escape(home_url, quote=True)
    navbar_repl = f'<a class="navbar-brand logo" href="{home_esc}">'
    rtd_repl = f'<a href="{home_esc}" class="icon icon-home">'
    updated = 0
    for html_path in sorted(path_version_dir.rglob("*.html")):
        text = html_path.read_text(encoding="utf-8", errors="replace")
        if 'http-equiv="refresh"' in text:
            continue
        new_text = _NAVBAR_LOGO_RE.sub(navbar_repl, text)
        new_text = _RTD_HOME_RE.sub(rtd_repl, new_text)
        if new_text != text:
            html_path.write_text(new_text, encoding="utf-8")
            updated += 1
    return updated


def sync_brand_theme(
    path_version_dir: Path,
    *,
    path_brand_css: Path,
    fonts_css_url: str = BRAND_FONTS_CSS_URL,
) -> int:
    """Sync the current SUEWS brand stylesheet and fonts into a modern version tree.

    Only version directories that already ship ``_static/brand.css`` (modern
    ``sphinx-book-theme`` releases) are updated; legacy RTD-theme archives such
    as ``2019a`` and ``2020a`` are left untouched. Also repairs the retired
    ``brand/showcase.html`` footer link if present.

    Parameters
    ----------
    path_version_dir : Path
        Root directory of a rendered documentation version.
    path_brand_css : Path
        Canonical ``docs/source/_static/brand.css`` stylesheet to copy in.
    fonts_css_url : str, optional
        Webfont stylesheet URL injected into ``<head>`` when not already present.

    Returns
    -------
    int
        Number of HTML files updated.
    """
    target_css = path_version_dir / "_static" / "brand.css"
    if not target_css.is_file() or not path_brand_css.is_file():
        return 0

    shutil.copy2(path_brand_css, target_css)
    font_link = f'<link rel="stylesheet" href="{html.escape(fonts_css_url, quote=True)}" />\n'
    updated = 0
    for html_path in sorted(path_version_dir.rglob("*.html")):
        text = html_path.read_text(encoding="utf-8", errors="replace")
        if 'http-equiv="refresh"' in text:
            continue
        new_text = text
        if "</head>" in new_text and "Instrument+Sans" not in new_text:
            new_text = new_text.replace("</head>", font_link + "</head>", 1)
        if LEGACY_BRAND_SHOWCASE_URL in new_text:
            new_text = new_text.replace(LEGACY_BRAND_SHOWCASE_URL, BRAND_HOME_URL)
        if new_text != text:
            html_path.write_text(new_text, encoding="utf-8")
            updated += 1
    return updated


def write_redirect_stubs(path_version_dir: Path, path_redirects: Path) -> int:
    """Write static HTML redirect stubs inside one version directory.

    Parameters
    ----------
    path_version_dir : Path
        Root directory of a rendered docs version (such as ``_site/docs-test/latest``).
    path_redirects : Path
        Path to ``docs/redirects.yaml``.

    Returns
    -------
    int
        Number of redirect stubs written (existing real pages are never overwritten).
    """
    raw: dict[str, Any] = (
        yaml.safe_load(path_redirects.read_text(encoding="utf-8")) or {}
    )
    mapping: dict[str, str] = raw.get("redirects", {})
    version_resolved = path_version_dir.resolve()
    written = 0
    for src_rel, dest in mapping.items():
        rel_path = Path(src_rel)
        if rel_path.is_absolute() or ".." in rel_path.parts:
            raise ValueError(f"Unsafe redirect source path: {src_rel!r}")
        stub_path = (version_resolved / rel_path).resolve()
        if not stub_path.is_relative_to(version_resolved):
            raise ValueError(f"Redirect path escapes target root: {src_rel!r}")
        if stub_path.exists():
            continue
        stub_path.parent.mkdir(parents=True, exist_ok=True)
        target_href = _compute_redirect_target(src_rel, str(dest))
        stub_path.write_text(_render_redirect_html(target_href), encoding="utf-8")
        written += 1
    return written


def assemble_docs_site(
    *,
    path_latest: Path,
    path_out: Path,
    base_url: str,
    path_latest_pdf: Path | None = None,
    dir_archives: Path | None = None,
    stable_tag: str | None = None,
    path_redirects: Path | None = None,
    path_archive: Path | None = None,
    path_brand_css: Path | None = None,
    fallback_stable_from_latest: bool = False,
) -> dict[str, Any]:
    """Assemble the complete multi-version documentation tree.

    Parameters
    ----------
    path_latest : Path
        Freshly built Sphinx HTML directory for ``latest/``.
    path_out : Path
        Destination directory (for example ``_site/docs-test``).
    base_url : str
        Public URL base corresponding to ``path_out``.
    path_latest_pdf : Path | None, optional
        Freshly built PDF manual for ``latest/`` (copied to
        ``latest/suews-docs-latest.pdf``), by default ``None``.
    dir_archives : Path | None, optional
        Directory holding ``suews-docs-<tag>.tar.gz`` archives and optional
        ``suews-docs-<tag>.pdf`` manuals, by default ``None``.
    stable_tag : str | None, optional
        Explicit release tag to mirror into ``stable/``. When ``None``, the
        newest archived tag is chosen automatically.
    path_redirects : Path | None, optional
        Optional ``docs/redirects.yaml`` file for retired-page redirect stubs.
    path_archive : Path | None, optional
        Optional ``site/releases/archive.yaml`` file used to emit same-origin
        redirect stubs and switcher entries for PDF-only historical releases.
    path_brand_css : Path | None, optional
        Optional canonical ``brand.css`` synced into modern archived versions
        and ``stable/`` so styling matches ``latest/`` and ``suews.io``.
    fallback_stable_from_latest : bool, optional
        When ``True`` and no archives are present, mirror ``latest/`` into
        ``stable/`` so local or bootstrap previews remain navigable.

    Returns
    -------
    dict[str, Any]
        Summary dictionary with ``stable_tag``, ``versions``, ``pdf_versions``,
        ``pdfs_published``, ``redirects_written``, ``fallback_switcher_pages``,
        ``logo_links_rewritten``, and ``brand_theme_pages``.
    """
    if not path_latest.is_dir():
        raise FileNotFoundError(f"Latest docs directory not found: {path_latest}")
    if path_latest_pdf is not None and not path_latest_pdf.is_file():
        raise FileNotFoundError(f"Latest PDF manual not found: {path_latest_pdf}")

    if path_out.exists():
        shutil.rmtree(path_out)
    path_out.mkdir(parents=True, exist_ok=True)

    shutil.copytree(path_latest, path_out / "latest")

    pdfs_published: list[str] = []
    if path_latest_pdf is not None:
        shutil.copy2(path_latest_pdf, path_out / "latest" / "suews-docs-latest.pdf")
        pdfs_published.append("latest")

    archived_tags: list[str] = []
    local_pdf_names: dict[str, str] = {}
    out_resolved = path_out.resolve()
    if dir_archives and dir_archives.is_dir():
        for archive_path in sorted(dir_archives.glob("suews-docs-*.tar.gz")):
            match = ARCHIVE_NAME_RE.match(archive_path.name)
            if not match:
                continue
            tag = match.group("tag")
            if tag in {".", ".."} or ".." in tag:
                raise ValueError(f"Unsafe archive version tag: {tag!r}")
            target_dir = (out_resolved / tag).resolve()
            if not target_dir.is_relative_to(out_resolved):
                raise ValueError(f"Archive tag escapes destination: {tag!r}")
            extract_archive_safely(archive_path, target_dir)
            archived_tags.append(tag)

        archived_tag_set = set(archived_tags)
        for pdf_path in sorted(dir_archives.glob("suews-docs-*.pdf")):
            match = PDF_NAME_RE.match(pdf_path.name)
            if not match:
                continue
            tag = match.group("tag")
            if tag in {".", ".."} or ".." in tag:
                raise ValueError(f"Unsafe PDF version tag: {tag!r}")
            if tag not in archived_tag_set:
                continue
            dest_name = f"suews-docs-{tag}.pdf"
            dest_pdf = (out_resolved / tag / dest_name).resolve()
            if not dest_pdf.is_relative_to(out_resolved):
                raise ValueError(f"PDF destination escapes output root: {tag!r}")
            shutil.copy2(pdf_path, dest_pdf)
            local_pdf_names[tag] = dest_name
            pdfs_published.append(tag)

    sorted_tags = sort_version_tags(archived_tags)
    chosen_stable = stable_tag or (sorted_tags[0] if sorted_tags else None)
    stable_from_latest = False
    if chosen_stable and (path_out / chosen_stable).is_dir():
        shutil.copytree(path_out / chosen_stable, path_out / "stable")
        if chosen_stable in local_pdf_names:
            pdfs_published.append("stable")
    elif fallback_stable_from_latest:
        shutil.copytree(path_out / "latest", path_out / "stable")
        stable_from_latest = True
        if path_latest_pdf is not None:
            pdfs_published.append("stable")
    else:
        raise ValueError(
            "No archived stable version available; pass --archives-dir with at least "
            "one suews-docs-<tag>.tar.gz archive or --fallback-stable-from-latest."
        )

    legacy_pdf_manuals: dict[str, str] = {}
    if path_archive and path_archive.is_file():
        legacy_pdf_manuals = load_legacy_pdf_manuals(path_archive)

    root_url = base_url.rstrip("/")
    switcher_url = f"{root_url}/switcher.json"
    fallback_injected = 0
    for tag in sorted_tags:
        if tag in local_pdf_names:
            tag_pdf_url: str | None = f"{root_url}/{tag}/{local_pdf_names[tag]}"
        else:
            tag_pdf_url = legacy_pdf_manuals.get(tag)
        fallback_injected += inject_fallback_switcher(
            path_out / tag,
            switcher_url=switcher_url,
            current_version=tag,
            is_stable=False,
            pdf_url=tag_pdf_url,
        )

    if stable_from_latest:
        stable_pdf_url: str | None = (
            f"{root_url}/stable/suews-docs-latest.pdf"
            if path_latest_pdf is not None
            else None
        )
    elif chosen_stable and chosen_stable in local_pdf_names:
        stable_pdf_url = f"{root_url}/stable/{local_pdf_names[chosen_stable]}"
    elif chosen_stable and chosen_stable in legacy_pdf_manuals:
        stable_pdf_url = legacy_pdf_manuals[chosen_stable]
    else:
        stable_pdf_url = None
    fallback_injected += inject_fallback_switcher(
        path_out / "stable",
        switcher_url=switcher_url,
        current_version="stable",
        is_stable=True,
        pdf_url=stable_pdf_url,
    )

    logo_links_rewritten = 0
    for version_dir in [path_out / "latest", path_out / "stable"] + [
        path_out / tag for tag in sorted_tags
    ]:
        if version_dir.is_dir():
            logo_links_rewritten += rewrite_logo_links(version_dir)

    brand_theme_pages = 0
    if path_brand_css and path_brand_css.is_file():
        for tag in sorted_tags:
            brand_theme_pages += sync_brand_theme(
                path_out / tag,
                path_brand_css=path_brand_css,
            )
        brand_theme_pages += sync_brand_theme(
            path_out / "stable",
            path_brand_css=path_brand_css,
        )

    redirects_written = 0
    if path_redirects and path_redirects.is_file():
        redirects_written += write_redirect_stubs(path_out / "latest", path_redirects)
        redirects_written += write_redirect_stubs(path_out / "stable", path_redirects)

    pdf_tags: list[str] = []
    if legacy_pdf_manuals:
        html_tag_set = set(sorted_tags)
        pdf_only = {
            tag: url for tag, url in legacy_pdf_manuals.items() if tag not in html_tag_set
        }
        pdf_tags = sort_version_tags(list(pdf_only))
        for tag in pdf_tags:
            pdf_dir = path_out / tag
            pdf_dir.mkdir(parents=True, exist_ok=True)
            (pdf_dir / "index.html").write_text(
                _render_pdf_redirect_html(tag, pdf_only[tag]),
                encoding="utf-8",
            )

    switcher = build_switcher_manifest(
        base_url=base_url,
        stable_tag=chosen_stable,
        version_tags=sorted_tags,
        pdf_version_tags=pdf_tags,
    )
    (path_out / "switcher.json").write_text(
        json.dumps(switcher, indent=2) + "\n",
        encoding="utf-8",
    )
    (path_out / "index.html").write_text(
        _render_redirect_html("./stable/"),
        encoding="utf-8",
    )

    return {
        "stable_tag": chosen_stable,
        "versions": sorted_tags,
        "pdf_versions": pdf_tags,
        "pdfs_published": pdfs_published,
        "redirects_written": redirects_written,
        "fallback_switcher_pages": fallback_injected,
        "logo_links_rewritten": logo_links_rewritten,
        "brand_theme_pages": brand_theme_pages,
    }


def main(argv: list[str] | None = None) -> int:
    """Run the multi-version docs assembly CLI.

    Parameters
    ----------
    argv : list[str] | None, optional
        Optional argument vector, by default ``None`` (uses ``sys.argv``).

    Returns
    -------
    int
        Process exit status (``0`` on success).
    """
    parser = argparse.ArgumentParser(
        description="Assemble a multi-version Sphinx docs tree for GitHub Pages."
    )
    parser.add_argument(
        "--latest-dir",
        type=Path,
        required=True,
        help="Path to the freshly built Sphinx HTML directory.",
    )
    parser.add_argument(
        "--latest-pdf",
        type=Path,
        default=None,
        help="Optional path to the freshly built PDF manual for latest/.",
    )
    parser.add_argument(
        "--out-dir",
        type=Path,
        required=True,
        help="Destination output directory (for example _site/docs-test).",
    )
    parser.add_argument(
        "--base-url",
        required=True,
        help="Public base URL corresponding to --out-dir.",
    )
    parser.add_argument(
        "--archives-dir",
        type=Path,
        default=None,
        help="Optional directory of suews-docs-<tag>.tar.gz and suews-docs-<tag>.pdf historical archives.",
    )
    parser.add_argument(
        "--stable-tag",
        default=None,
        help="Optional release tag to mirror into stable/ (defaults to newest archive).",
    )
    parser.add_argument(
        "--redirects-file",
        type=Path,
        default=Path("docs/redirects.yaml"),
        help="Declarative YAML redirect map for retired documentation paths.",
    )
    parser.add_argument(
        "--archive-yaml",
        type=Path,
        default=None,
        help="Optional site/releases/archive.yaml for PDF-only legacy version redirects.",
    )
    parser.add_argument(
        "--brand-css",
        type=Path,
        default=Path("docs/source/_static/brand.css"),
        help="Canonical brand.css synced into modern archived versions and stable/.",
    )
    parser.add_argument(
        "--fallback-stable-from-latest",
        action="store_true",
        help="Mirror latest/ into stable/ when no historical archives are present.",
    )
    args = parser.parse_args(argv)
    summary = assemble_docs_site(
        path_latest=args.latest_dir,
        path_out=args.out_dir,
        base_url=args.base_url,
        path_latest_pdf=args.latest_pdf,
        dir_archives=args.archives_dir,
        stable_tag=args.stable_tag,
        path_redirects=args.redirects_file,
        path_archive=args.archive_yaml,
        path_brand_css=args.brand_css,
        fallback_stable_from_latest=args.fallback_stable_from_latest,
    )
    print(
        f"Assembled docs at {args.out_dir} "
        f"(stable={summary['stable_tag'] or 'latest-fallback'}, "
        f"archived={len(summary['versions'])}, "
        f"pdfs_published={len(summary['pdfs_published'])}, "
        f"pdf_versions={len(summary['pdf_versions'])}, "
        f"redirects={summary['redirects_written']})"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
