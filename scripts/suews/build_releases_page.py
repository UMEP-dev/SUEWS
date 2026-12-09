#!/usr/bin/env python3
"""Generate the editorial ``site/releases/index.html`` page for suews.io.

Combines three authoritative sources:

1. ``src/supy/_model_registry/registry.yaml`` for release tags, dates, schema
   versions, physics eras, and benchmark status.
2. ``.github/releases/<tag>.md`` for modern CalVer release notes.
3. ``site/releases/archive.yaml`` for pre-Markdown CalVer releases and the
   frozen 2011--2020 Fortran-era archive.

The rendered page reuses the canonical ``site/css/tokens.css``,
``site/css/base.css``, and ``site/css/subpage.css`` design system.
"""

import argparse
from dataclasses import dataclass, field
from datetime import datetime
import html
from pathlib import Path
import re
from typing import Any

import yaml

REPO_URL = "https://github.com/UMEP-dev/SUEWS"
PYPI_URL = "https://pypi.org/project/supy"
CALVER_RE = re.compile(r"^202[5-9]\.\d+\.\d+$")
ISSUE_REF_RE = re.compile(r"(?<!\w)#(\d+)\b")
INLINE_CODE_RE = re.compile(r"`([^`]+)`")
BOLD_RE = re.compile(r"\*\*([^*]+)\*\*")
MD_LINK_RE = re.compile(r"\[([^\]]+)\]\((https?://[^)\s]+)\)")
HEADING_RE = re.compile(r"^(#{2,3})\s+(.*)$")


@dataclass(frozen=True)
class ReleaseEntry:
    """Structured metadata and user-facing notes for one SUEWS release."""

    tag: str
    released: str
    summary: str
    highlights: list[str] = field(default_factory=list)
    breaking: list[str] = field(default_factory=list)
    schema_version: str | None = None
    physics_era: str | None = None
    reproducibility: str | None = None
    github_tag: str | None = None
    docs_archived: bool = False
    manual_pdf: str | None = None
    manual_doi: str | None = None


def format_release_date(raw_date: str) -> str:
    """Format an ISO date string into British editorial form.

    Parameters
    ----------
    raw_date : str
        Release date as ``YYYY-MM-DD`` or ``YYYY``.

    Returns
    -------
    str
        Human-readable date such as ``5 June 2026`` or the raw year string.
    """
    cleaned = raw_date.strip()
    try:
        parsed = datetime.strptime(cleaned, "%Y-%m-%d")
    except ValueError:
        return cleaned
    return f"{parsed.day} {parsed.strftime('%B %Y')}"


def render_inline_markdown(text: str) -> str:
    """Convert inline Markdown spans into escaped HTML safely.

    Parameters
    ----------
    text : str
        Plain or inline-Markdown string from a release note.

    Returns
    -------
    str
        Escaped HTML with code spans, bold spans, links, and issue links.
    """
    escaped = html.escape(text.strip(), quote=True)
    escaped = MD_LINK_RE.sub(
        r'<a href="\2" target="_blank" rel="noopener noreferrer">\1</a>',
        escaped,
    )
    escaped = INLINE_CODE_RE.sub(r"<code>\1</code>", escaped)
    escaped = BOLD_RE.sub(r"<strong>\1</strong>", escaped)
    return ISSUE_REF_RE.sub(
        rf'<a href="{REPO_URL}/issues/\1" target="_blank" rel="noopener noreferrer">#\1</a>',
        escaped,
    )


def parse_release_markdown(path_md: Path) -> tuple[str, list[str], list[str]]:
    """Extract summary, highlights, and breaking changes from a release note.

    Parameters
    ----------
    path_md : Path
        Path to ``.github/releases/<tag>.md``.

    Returns
    -------
    tuple[str, list[str], list[str]]
        ``(summary, highlights, breaking)`` extracted from the Markdown file.
    """
    lines = path_md.read_text(encoding="utf-8").splitlines()
    section = ""
    subsection = ""
    summary_parts: list[str] = []
    highlights: list[str] = []
    breaking: list[str] = []

    skip_sections = {"installation", "full changelog", "citation", "documentation"}
    skip_subsections = {"build system and ci", "ci and security", "maintenance"}

    for raw_line in lines:
        line = raw_line.strip()
        if not line or line == "---":
            continue
        match = HEADING_RE.match(line)
        if match:
            level = len(match.group(1))
            title = match.group(2).strip().lower()
            if level == 2:
                section = title
                subsection = ""
            else:
                subsection = title
            continue
        if section in skip_sections:
            continue
        if section == "what's new" and not subsection:
            if line.lower().startswith("version "):
                continue
            summary_parts.append(line)
            continue
        if subsection in skip_subsections:
            continue
        if subsection == "breaking changes":
            item = line.removeprefix("- ").strip()
            if item.lower().startswith("none."):
                continue
            if item.lower().startswith("upgrade existing yamls"):
                continue
            if line.startswith("- ") or not breaking:
                breaking.append(item)
            continue
        if line.startswith("- "):
            highlights.append(line[2:].strip())
        elif subsection and not line.startswith("**") and len(highlights) < 12:
            highlights.append(line)

    summary = " ".join(summary_parts).strip()
    return summary, highlights[:12], breaking[:10]


def load_release_entries(
    path_registry: Path,
    dir_releases_md: Path,
    path_archive: Path,
) -> tuple[list[ReleaseEntry], list[ReleaseEntry]]:
    """Load modern CalVer and legacy release entries in descending order.

    Parameters
    ----------
    path_registry : Path
        Path to ``src/supy/_model_registry/registry.yaml``.
    dir_releases_md : Path
        Directory holding ``.github/releases/<tag>.md`` files.
    path_archive : Path
        Path to ``site/releases/archive.yaml``.

    Returns
    -------
    tuple[list[ReleaseEntry], list[ReleaseEntry]]
        ``(modern_entries, legacy_entries)`` ordered newest first.
    """
    registry_raw: dict[str, Any] = yaml.safe_load(
        path_registry.read_text(encoding="utf-8")
    )
    archive_raw: dict[str, Any] = yaml.safe_load(
        path_archive.read_text(encoding="utf-8")
    )
    registry_by_tag: dict[str, dict[str, Any]] = {
        str(item["tag"]): item for item in registry_raw.get("versions", [])
    }
    archive_modern: dict[str, dict[str, Any]] = {
        str(item["tag"]): item for item in archive_raw.get("modern", [])
    }

    modern_entries: list[ReleaseEntry] = []
    seen_modern: set[str] = set()
    for item in registry_raw.get("versions", []):
        tag = str(item["tag"])
        if not CALVER_RE.match(tag):
            continue
        path_md = dir_releases_md / f"{tag}.md"
        if path_md.is_file():
            summary, highlights, breaking = parse_release_markdown(path_md)
        elif tag in archive_modern:
            arch = archive_modern[tag]
            summary = str(arch.get("summary", "")).strip()
            highlights = [str(x) for x in arch.get("highlights", [])]
            breaking = [str(x) for x in arch.get("breaking", [])]
        else:
            continue
        seen_modern.add(tag)
        modern_entries.append(
            ReleaseEntry(
                tag=tag,
                released=str(item.get("released", "")),
                summary=summary,
                highlights=highlights,
                breaking=breaking,
                schema_version=item.get("schema_version"),
                physics_era=item.get("physics_era"),
                reproducibility=item.get("reproducibility"),
                github_tag=f"{REPO_URL}/releases/tag/{tag}",
            )
        )

    legacy_entries: list[ReleaseEntry] = []
    for arch in archive_raw.get("legacy", []):
        tag = str(arch["tag"])
        if tag in seen_modern:
            continue
        reg = registry_by_tag.get(tag, {})
        legacy_entries.append(
            ReleaseEntry(
                tag=tag,
                released=str(arch.get("released") or reg.get("released", "")),
                summary=str(arch.get("summary", "")).strip(),
                physics_era=reg.get("physics_era"),
                reproducibility=reg.get("reproducibility"),
                github_tag=arch.get("github_tag"),
                docs_archived=bool(arch.get("docs_archived", False)),
                manual_pdf=arch.get("manual_pdf"),
                manual_doi=arch.get("manual_doi"),
            )
        )

    return modern_entries, legacy_entries


def _discover_published_pdf_tags(dir_docs: Path | None) -> set[str]:
    """Return release tags that have a published ``suews-docs-<tag>.pdf``."""
    if dir_docs is None or not dir_docs.is_dir():
        return set()
    tags: set[str] = set()
    for pdf_path in dir_docs.glob("*/suews-docs-*.pdf"):
        tag = pdf_path.parent.name
        if pdf_path.is_file() and pdf_path.name == f"suews-docs-{tag}.pdf":
            tags.add(tag)
    return tags


def _render_modern_entry(
    entry: ReleaseEntry,
    *,
    is_latest: bool,
    docs_base_url: str,
    has_pdf: bool = False,
) -> str:
    """Render one modern CalVer release card as editorial HTML."""
    tag_esc = html.escape(entry.tag)
    date_label = html.escape(format_release_date(entry.released))
    badges: list[str] = []
    if is_latest:
        badges.append('<span class="release-badge release-badge-latest">Latest</span>')
    if entry.schema_version:
        badges.append(
            f'<span class="release-badge">Schema {html.escape(entry.schema_version)}</span>'
        )
    if entry.physics_era:
        badges.append(
            f'<span class="release-badge">{html.escape(entry.physics_era)}</span>'
        )

    docs_url = f"{docs_base_url.rstrip('/')}/{tag_esc}/"
    links: list[str] = [
        f'<a href="{REPO_URL}/releases/tag/{tag_esc}" target="_blank" rel="noopener noreferrer">GitHub Release</a>',
        f'<a href="{PYPI_URL}/{tag_esc}/" target="_blank" rel="noopener noreferrer">PyPI</a>',
        f'<a href="{html.escape(docs_url, quote=True)}">Documentation</a>',
    ]
    if has_pdf:
        pdf_url = f"{docs_base_url.rstrip('/')}/{tag_esc}/suews-docs-{tag_esc}.pdf"
        links.append(f'<a href="{html.escape(pdf_url, quote=True)}">PDF manual</a>')
    if entry.reproducibility == "benchmarked":
        links.append('<a href="/benchmark/">Benchmark</a>')

    details_html = ""
    if entry.highlights or entry.breaking:
        parts: list[str] = []
        if entry.highlights:
            items = "\n".join(
                f"                    <li>{render_inline_markdown(item)}</li>"
                for item in entry.highlights
            )
            parts.append(
                '                <div class="release-detail-group">\n'
                '                    <h3 class="release-subheading">Highlights</h3>\n'
                '                    <ul class="release-bullets">\n'
                f"{items}\n"
                "                    </ul>\n"
                "                </div>"
            )
        if entry.breaking:
            items = "\n".join(
                f"                    <li>{render_inline_markdown(item)}</li>"
                for item in entry.breaking
            )
            parts.append(
                '                <div class="release-detail-group release-breaking">\n'
                '                    <h3 class="release-subheading">Breaking changes &amp; upgrades</h3>\n'
                '                    <ul class="release-bullets">\n'
                f"{items}\n"
                "                    </ul>\n"
                "                </div>"
            )
        open_attr = " open" if is_latest else ""
        summary_label = (
            "Highlights and upgrade notes" if entry.breaking else "Highlights"
        )
        details_html = (
            f'            <details class="release-details"{open_attr}>\n'
            f"                <summary>{summary_label}</summary>\n"
            + "\n".join(parts)
            + "\n            </details>\n"
        )

    return (
        f'        <article class="release-item" id="{tag_esc}">\n'
        f'            <span id="v{tag_esc}" class="release-anchor" aria-hidden="true"></span>\n'
        '            <div class="release-header">\n'
        f'                <h2 class="release-version"><a href="#{tag_esc}">v{tag_esc}</a></h2>\n'
        f'                <time class="release-date" datetime="{html.escape(entry.released)}">{date_label}</time>\n'
        "            </div>\n"
        f'            <div class="release-badges">{"".join(badges)}</div>\n'
        f'            <p class="release-summary">{render_inline_markdown(entry.summary)}</p>\n'
        f"{details_html}"
        f'            <div class="release-links">{" &middot; ".join(links)}</div>\n'
        "        </article>"
    )


def _render_legacy_entry(entry: ReleaseEntry, *, docs_base_url: str) -> str:
    """Render one historical 2011--2020 Fortran-era entry."""
    tag_esc = html.escape(entry.tag)
    date_label = html.escape(format_release_date(entry.released))
    links: list[str] = []
    if entry.github_tag:
        links.append(
            f'<a href="{html.escape(entry.github_tag, quote=True)}" target="_blank" rel="noopener noreferrer">Release tag</a>'
        )
    if entry.docs_archived:
        docs_url = f"{docs_base_url.rstrip('/')}/{tag_esc}/"
        links.append(f'<a href="{html.escape(docs_url, quote=True)}">Documentation</a>')
    if entry.manual_pdf:
        links.append(
            f'<a href="{html.escape(entry.manual_pdf, quote=True)}" target="_blank" rel="noopener noreferrer">PDF manual</a>'
        )
    if entry.manual_doi:
        links.append(
            f'<a href="{html.escape(entry.manual_doi, quote=True)}" target="_blank" rel="noopener noreferrer">Zenodo DOI</a>'
        )
    links_html = (
        f'\n                    <div class="legacy-links">{" &middot; ".join(links)}</div>'
        if links
        else ""
    )
    return (
        f'                <article class="legacy-entry" id="{tag_esc}">\n'
        f'                    <span id="v{tag_esc}" class="release-anchor" aria-hidden="true"></span>\n'
        '                    <div class="legacy-meta">\n'
        f'                        <span class="legacy-version">v{tag_esc}</span>\n'
        f'                        <span class="legacy-date">{date_label}</span>\n'
        "                    </div>\n"
        '                    <div class="legacy-body">\n'
        f"                        <p>{render_inline_markdown(entry.summary)}</p>{links_html}\n"
        "                    </div>\n"
        "                </article>"
    )


def render_releases_html(
    modern_entries: list[ReleaseEntry],
    legacy_entries: list[ReleaseEntry],
    *,
    docs_base_url: str = "https://docs.suews.io",
    pdf_tags: set[str] | None = None,
) -> str:
    """Render the complete standalone HTML for ``site/releases/index.html``.

    Parameters
    ----------
    modern_entries : list[ReleaseEntry]
        Modern CalVer releases ordered newest first.
    legacy_entries : list[ReleaseEntry]
        Historical 2011--2020 Fortran-era releases ordered newest first.
    docs_base_url : str, optional
        Base documentation URL for per-version docs links, by default
        ``"https://docs.suews.io"``.
    pdf_tags : set[str] | None, optional
        Set of modern release tags that have a published PDF manual under
        ``<docs_base_url>/<tag>/suews-docs-<tag>.pdf``.

    Returns
    -------
    str
        Complete UTF-8 HTML document matching the ``suews.io`` subpage system.
    """
    available_pdfs = pdf_tags or set()
    modern_html = "\n\n".join(
        _render_modern_entry(
            entry,
            is_latest=(idx == 0),
            docs_base_url=docs_base_url,
            has_pdf=(entry.tag in available_pdfs),
        )
        for idx, entry in enumerate(modern_entries)
    )
    legacy_html = "\n".join(
        _render_legacy_entry(entry, docs_base_url=docs_base_url)
        for entry in legacy_entries
    )
    latest_tag = html.escape(modern_entries[0].tag) if modern_entries else ""
    stable_docs = html.escape(f"{docs_base_url.rstrip('/')}/stable/", quote=True)

    return f"""<!DOCTYPE html>
<html lang="en">
<head>
    <meta charset="UTF-8">
    <meta name="viewport" content="width=device-width, initial-scale=1.0">
    <title>Releases &mdash; SUEWS</title>
    <meta name="description" content="Plain-language release history for SUEWS, covering modern CalVer releases and the 2011-2020 Fortran archive.">
    <link rel="canonical" href="https://suews.io/releases/">

    <link rel="icon" type="image/svg+xml" href="/brand/assets/icon-disk/suews-icon-dark-disk.svg">

    <link rel="preconnect" href="https://fonts.googleapis.com">
    <link rel="preconnect" href="https://fonts.gstatic.com" crossorigin>
    <link href="https://fonts.googleapis.com/css2?family=Instrument+Sans:wght@400;500;600;700&family=Crimson+Pro:ital,wght@0,400;0,500;1,400&family=JetBrains+Mono:wght@400;500&display=swap" rel="stylesheet">

    <link rel="stylesheet" href="/css/tokens.css">
    <link rel="stylesheet" href="/css/base.css">
    <link rel="stylesheet" href="/css/subpage.css">

    <style>
        body {{ overflow-x: hidden; }}

        .install-strip {{
            margin-top: 24px;
            display: inline-flex;
            flex-wrap: wrap;
            align-items: center;
            gap: 12px 20px;
            padding: 12px 16px;
            border: 1px solid var(--border-medium);
            border-radius: 6px;
            background: var(--bg-surface);
        }}

        .install-strip code {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.85rem;
            color: var(--text-primary);
        }}

        .install-meta {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.72rem;
            text-transform: uppercase;
            letter-spacing: 0.12em;
            color: var(--accent-label);
        }}

        .release-timeline {{
            display: flex;
            flex-direction: column;
        }}

        .release-item {{
            position: relative;
            padding: 32px 0;
            border-top: 1px solid var(--border-light);
            max-width: 74ch;
        }}

        .release-item:last-child {{
            border-bottom: 1px solid var(--border-light);
        }}

        .release-anchor {{
            position: absolute;
            top: -24px;
        }}

        .release-header {{
            display: flex;
            flex-wrap: wrap;
            align-items: baseline;
            justify-content: space-between;
            gap: 8px 20px;
            margin-bottom: 10px;
        }}

        .release-version {{
            font-family: 'Crimson Pro', Georgia, serif;
            font-size: 1.75rem;
            font-weight: 500;
            line-height: 1.15;
            margin: 0;
        }}

        .release-version a {{
            color: var(--text-primary);
            text-decoration: none;
            border-bottom: 1px solid transparent;
            padding-bottom: 2px;
            transition: color var(--transition-standard), border-color var(--transition-standard);
        }}

        .release-version a:hover {{
            color: var(--accent-highlight);
            border-bottom-color: var(--accent-highlight);
            text-decoration: none;
        }}

        .release-date {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.78rem;
            color: var(--text-muted);
            letter-spacing: 0.04em;
        }}

        .release-badges {{
            display: flex;
            flex-wrap: wrap;
            gap: 8px;
            margin-bottom: 14px;
        }}

        .release-badge {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.7rem;
            letter-spacing: 0.08em;
            text-transform: uppercase;
            padding: 3px 9px;
            border-radius: 4px;
            border: 1px solid var(--border-medium);
            color: var(--text-secondary);
        }}

        .release-badge-latest {{
            border-color: var(--accent-highlight);
            color: var(--accent-highlight);
        }}

        .release-summary {{
            font-size: 0.98rem;
            color: var(--text-secondary);
            line-height: 1.7;
            margin: 0 0 16px;
        }}

        .release-summary code,
        .release-bullets code {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.84em;
            padding: 1px 5px;
            border-radius: 3px;
            background: var(--bg-surface);
            color: var(--text-primary);
        }}

        .release-details {{
            margin: 0 0 16px;
        }}

        .release-details > summary {{
            cursor: pointer;
            font-family: 'Instrument Sans', system-ui, sans-serif;
            font-size: 0.88rem;
            font-weight: 600;
            color: var(--text-primary);
            list-style: none;
            display: inline-flex;
            align-items: center;
            gap: 8px;
            padding: 4px 0;
        }}

        .release-details > summary::-webkit-details-marker {{
            display: none;
        }}

        .release-details > summary::before {{
            content: '+';
            font-family: 'JetBrains Mono', monospace;
            color: var(--accent-highlight);
            width: 1ch;
        }}

        .release-details[open] > summary::before {{
            content: '-';
        }}

        .release-details > summary:focus-visible {{
            outline: 2px solid var(--accent-highlight);
            outline-offset: 4px;
        }}

        .release-detail-group {{
            margin-top: 14px;
        }}

        .release-breaking {{
            padding-left: 14px;
            border-left: 2px solid var(--sun-gold);
        }}

        .release-subheading {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.72rem;
            text-transform: uppercase;
            letter-spacing: 0.14em;
            color: var(--accent-label);
            margin: 0 0 8px;
        }}

        .release-bullets {{
            margin: 0;
            padding-left: 18px;
            color: var(--text-secondary);
            font-size: 0.92rem;
            line-height: 1.65;
        }}

        .release-bullets li + li {{
            margin-top: 6px;
        }}

        .release-bullets a,
        .release-summary a,
        .release-links a,
        .legacy-links a {{
            color: var(--accent-highlight);
            text-decoration: none;
            border-bottom: 1px solid transparent;
            transition: border-color var(--transition-standard);
        }}

        .release-bullets a:hover,
        .release-summary a:hover,
        .release-links a:hover,
        .legacy-links a:hover {{
            border-bottom-color: var(--accent-highlight);
            text-decoration: none;
        }}

        .release-links {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.78rem;
            color: var(--text-muted);
        }}

        .legacy-accordion {{
            max-width: 74ch;
        }}

        .legacy-accordion > summary {{
            cursor: pointer;
            font-family: 'Crimson Pro', Georgia, serif;
            font-size: 1.3rem;
            font-weight: 500;
            color: var(--text-primary);
            padding: 14px 0;
            list-style: none;
            display: flex;
            align-items: baseline;
            justify-content: space-between;
            gap: 16px;
            border-top: 1px solid var(--border-light);
            border-bottom: 1px solid var(--border-light);
        }}

        .legacy-accordion > summary::-webkit-details-marker {{
            display: none;
        }}

        .legacy-accordion > summary:focus-visible {{
            outline: 2px solid var(--accent-highlight);
            outline-offset: 4px;
        }}

        .legacy-count {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.72rem;
            text-transform: uppercase;
            letter-spacing: 0.14em;
            color: var(--accent-label);
        }}

        .legacy-list {{
            display: flex;
            flex-direction: column;
        }}

        .legacy-entry {{
            display: grid;
            grid-template-columns: 9rem 1fr;
            gap: 8px 24px;
            padding: 18px 0;
            border-bottom: 1px solid var(--border-light);
            align-items: baseline;
        }}

        .legacy-meta {{
            display: flex;
            flex-direction: column;
            gap: 2px;
        }}

        .legacy-version {{
            font-family: 'Crimson Pro', Georgia, serif;
            font-size: 1.15rem;
            font-weight: 500;
            color: var(--text-primary);
        }}

        .legacy-date {{
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.72rem;
            color: var(--text-muted);
        }}

        .legacy-body p {{
            margin: 0;
            font-size: 0.92rem;
            color: var(--text-secondary);
            line-height: 1.6;
        }}

        .legacy-links {{
            margin-top: 6px;
            font-family: 'JetBrains Mono', monospace;
            font-size: 0.74rem;
            color: var(--text-muted);
        }}

        @media (max-width: 640px) {{
            .legacy-entry {{
                grid-template-columns: 1fr;
            }}
        }}

        @media (prefers-reduced-motion: reduce) {{
            *, *::before, *::after {{
                transition: none !important;
                animation: none !important;
            }}
        }}
    </style>
</head>
<body>
    <button class="theme-toggle" id="themeToggle" aria-label="Toggle theme">
        <svg class="icon-sun" viewBox="0 0 24 24">
            <circle cx="12" cy="12" r="5"/>
            <line x1="12" y1="1" x2="12" y2="3"/>
            <line x1="12" y1="21" x2="12" y2="23"/>
            <line x1="4.22" y1="4.22" x2="5.64" y2="5.64"/>
            <line x1="18.36" y1="18.36" x2="19.78" y2="19.78"/>
            <line x1="1" y1="12" x2="3" y2="12"/>
            <line x1="21" y1="12" x2="23" y2="12"/>
            <line x1="4.22" y1="19.78" x2="5.64" y2="18.36"/>
            <line x1="18.36" y1="5.64" x2="19.78" y2="4.22"/>
        </svg>
        <svg class="icon-moon" viewBox="0 0 24 24">
            <path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"/>
        </svg>
    </button>

    <div class="signature-ring" aria-hidden="true"></div>

    <main>
        <header class="subpage-header">
            <div class="container">
                <a href="/" class="back-link">
                    <span class="arrow" aria-hidden="true">&larr;</span>
                    Back to suews.io
                </a>
                <div class="subpage-label">Releases</div>
                <h1 class="subpage-title">Release <em>history</em></h1>
                <p class="subpage-lede">
                    A readable record of how SUEWS has evolved from standalone Fortran
                    releases to the Python-wrapped, YAML-configured model used today.
                </p>
                <p class="subpage-intro">
                    Install or upgrade via PyPI, browse per-version
                    <a href="{stable_docs}">documentation</a>, or inspect the complete
                    commit-level
                    <a href="{REPO_URL}/blob/master/CHANGELOG.md" target="_blank" rel="noopener noreferrer">CHANGELOG.md</a>
                    on GitHub.
                </p>
                <div class="install-strip">
                    <span class="install-meta">Current release: v{latest_tag}</span>
                    <code>pip install --upgrade supy</code>
                </div>
            </div>
        </header>

        <section class="subpage-group" aria-labelledby="modern-releases-label">
            <div class="container">
                <div class="subpage-group-header">
                    <span class="subpage-group-label" id="modern-releases-label">Modern CalVer releases (2025&ndash;present)</span>
                    <div class="subpage-group-line"></div>
                </div>
                <div class="release-timeline">
{modern_html}
                </div>
            </div>
        </section>

        <section class="subpage-group" aria-labelledby="legacy-releases-label">
            <div class="container">
                <div class="subpage-group-header">
                    <span class="subpage-group-label" id="legacy-releases-label">Historical archive (2011&ndash;2020)</span>
                    <div class="subpage-group-line"></div>
                </div>
                <details class="legacy-accordion">
                    <summary>
                        <span>Legacy standalone Fortran releases (2011b&ndash;2020a)</span>
                        <span class="legacy-count">{len(legacy_entries)} versions</span>
                    </summary>
                    <div class="legacy-list">
{legacy_html}
                    </div>
                </details>
            </div>
        </section>
    </main>

    <footer class="footer">
        <div class="container">
            <nav class="footer-nav" aria-label="Secondary navigation">
                <ul>
                    <li><a href="/team/">Team</a></li>
                    <li><a href="/funding/">Funding</a></li>
                    <li><a href="/releases/">Releases</a></li>
                    <li><a href="/dependencies/">Dependencies</a></li>
                    <li><a href="/brand/">Brand</a></li>
                </ul>
            </nav>
            <p class="footer-legal">&copy; 2025&ndash;<span id="current-year"></span> SUEWS Team</p>
        </div>
    </footer>

    <script>
        document.getElementById('current-year').textContent = new Date().getFullYear();

        const toggle = document.getElementById('themeToggle');
        const root = document.documentElement;

        function getPreferredTheme() {{
            const saved = localStorage.getItem('theme');
            if (saved) return saved;
            return window.matchMedia('(prefers-color-scheme: light)').matches ? 'light' : 'dark';
        }}

        function setTheme(theme) {{
            root.setAttribute('data-theme', theme === 'light' ? 'light' : 'dark');
            localStorage.setItem('theme', theme);
        }}

        setTheme(getPreferredTheme());

        toggle.addEventListener('click', () => {{
            const current = root.getAttribute('data-theme') ||
                (window.matchMedia('(prefers-color-scheme: light)').matches ? 'light' : 'dark');
            setTheme(current === 'light' ? 'dark' : 'light');
        }});

        window.matchMedia('(prefers-color-scheme: light)').addEventListener('change', (e) => {{
            if (!localStorage.getItem('theme')) {{
                setTheme(e.matches ? 'light' : 'dark');
            }}
        }});
    </script>
</body>
</html>
"""


def build_releases_page(
    *,
    path_registry: Path,
    dir_releases_md: Path,
    path_archive: Path,
    path_output: Path,
    docs_base_url: str = "https://docs.suews.io",
    dir_docs: Path | None = None,
) -> Path:
    """Build and write ``site/releases/index.html``.

    Parameters
    ----------
    path_registry : Path
        Path to ``src/supy/_model_registry/registry.yaml``.
    dir_releases_md : Path
        Directory holding ``.github/releases/<tag>.md`` files.
    path_archive : Path
        Path to ``site/releases/archive.yaml``.
    path_output : Path
        Destination HTML file path.
    docs_base_url : str, optional
        Base URL for per-version documentation links, by default
        ``"https://docs.suews.io"``.
    dir_docs : Path | None, optional
        Assembled multi-version docs directory (for example ``_site/docs``)
        scanned for published ``<tag>/suews-docs-<tag>.pdf`` manuals.

    Returns
    -------
    Path
        Written HTML file path.
    """
    modern_entries, legacy_entries = load_release_entries(
        path_registry=path_registry,
        dir_releases_md=dir_releases_md,
        path_archive=path_archive,
    )
    rendered = render_releases_html(
        modern_entries,
        legacy_entries,
        docs_base_url=docs_base_url,
        pdf_tags=_discover_published_pdf_tags(dir_docs),
    )
    path_output.parent.mkdir(parents=True, exist_ok=True)
    path_output.write_text(rendered, encoding="utf-8")
    return path_output


def main(argv: list[str] | None = None) -> int:
    """Run the release-history page generator CLI.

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
        description="Build the static suews.io/releases/index.html page."
    )
    parser.add_argument(
        "--registry",
        type=Path,
        default=Path("src/supy/_model_registry/registry.yaml"),
        help="Path to the model version registry YAML.",
    )
    parser.add_argument(
        "--releases-dir",
        type=Path,
        default=Path(".github/releases"),
        help="Directory containing curated release Markdown notes.",
    )
    parser.add_argument(
        "--archive",
        type=Path,
        default=Path("site/releases/archive.yaml"),
        help="Path to historical release archive YAML.",
    )
    parser.add_argument(
        "--output",
        type=Path,
        default=Path("site/releases/index.html"),
        help="Output HTML path.",
    )
    parser.add_argument(
        "--docs-base-url",
        default="https://docs.suews.io",
        help="Base URL for per-version documentation links.",
    )
    parser.add_argument(
        "--docs-dir",
        type=Path,
        default=None,
        help="Optional assembled multi-version docs directory scanned for published PDF manuals.",
    )
    args = parser.parse_args(argv)
    out = build_releases_page(
        path_registry=args.registry,
        dir_releases_md=args.releases_dir,
        path_archive=args.archive,
        path_output=args.output,
        docs_base_url=args.docs_base_url,
        dir_docs=args.docs_dir,
    )
    print(f"Wrote {out}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
