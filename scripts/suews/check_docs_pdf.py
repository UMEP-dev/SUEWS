# /// script
# requires-python = ">=3.12"
# dependencies = ["pymupdf==1.28.2"]
# ///
"""Check SUEWS manuals with uv run --no-project scripts/suews/check_docs_pdf.py PDF..."""

import argparse
from pathlib import Path
import re
import sys
from typing import Any


def check_manual(doc: Any) -> None:
    """Check the PDF outline, printed contents and back-of-book indexes."""
    outline = doc.get_toc()
    if not outline or any(not 1 <= page <= len(doc) for _, _, page in outline):
        raise ValueError("Missing bookmarks or invalid bookmark destination")

    chapters = [(title, page) for level, title, page in outline if level == 1]
    titles = [title for title, _ in chapters]
    if titles[:2] != ["Introduction", "Installation"]:
        raise ValueError(
            f"Expected Introduction and Installation first, got {titles[:2]!a}"
        )
    # The seven home-page questions belong under chapter 1. Installation
    # must start chapter 2 even when the home-page text or pagination changes.
    if [level for level, _, _ in outline[:9]] != [1] + [2] * 7 + [1]:
        raise ValueError(
            "Expected seven sections under Introduction before Installation"
        )
    chapter_names = [name.lower() for name in titles]
    for title in (
        "Introduction",
        "Installation",
        "Input Files",
        "Output Files",
        "Python API Reference",
        "References",
    ):
        if chapter_names.count(title.lower()) != 1:
            raise ValueError(f"Expected one {title} chapter")
    if sum(title.lower() == "references" for _, title, _ in outline) != 1:
        raise ValueError("Duplicate References bookmark")

    # Bookmark pages are one-based, whereas page indexes and link targets
    # in PyMuPDF are zero-based.
    if chapters[0][1] <= 2 or not doc[1].get_text().strip().startswith("Contents"):
        raise ValueError("Missing Contents heading after the cover")
    targets = {
        link.get("page")
        for i in range(1, chapters[0][1] - 1)
        for link in doc[i].get_links()
    }
    for title, page in chapters:
        if page - 1 not in targets:
            raise ValueError(f"Missing Contents link to {title!a} on PDF page {page}")

    check_indexes(doc, chapters)


def check_indexes(doc: Any, chapters: list[tuple[str, int]]) -> None:
    """Read from the option index through the final general index."""
    options = [
        (title, page)
        for title, page in chapters
        if title in {"Input Option Index", "YAML Option Index"}
    ]
    if len(options) != 1 or chapters[-1][0] != "Index":
        raise ValueError("Expected an option index and a final Index chapter")
    title, first = options[0]
    if first >= chapters[-1][1]:
        raise ValueError("Option index must precede the general Index")
    if not doc[first - 1].get_text().strip().startswith(title):
        raise ValueError(f"Missing {title} heading on PDF page {first}")
    # Include the output and general indexes. Ignore literal question marks
    # in tutorials and code samples before the first index.
    errors = []
    for i in range(first - 1, len(doc)):
        text = doc[i].get_text()
        if not text.strip():
            raise ValueError(f"Cannot read index text on PDF page {i + 1}")
        for match in re.finditer(r"(?:^([^,\n]+),(?:\s*\d+,)*\s*)?\?\s*\?", text, re.M):
            entry = match.group(1) or "index entry"
            errors.append(f"PDF page {i + 1}, {entry!a} has unresolved ??")
    if errors:
        raise ValueError("\n".join(errors))


def main() -> int:
    """Report all affected manuals in one CI run."""
    # The CLI's inline dependency stays out of the project's test environment.
    import pymupdf  # ruff: ignore[import-outside-top-level]

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("manuals", nargs="+", type=Path)
    failed = False
    for path in parser.parse_args().manuals:
        try:
            with pymupdf.open(path) as doc:
                check_manual(doc)
        except (OSError, ValueError, RuntimeError) as exc:
            print(f"[ERROR] {path}: {exc}", file=sys.stderr)
            failed = True
        else:
            print(f"[OK] {path} chapters, contents and indexes")
    return int(failed)


if __name__ == "__main__":
    sys.exit(main())
