"""Rendered manual checks using the bookmark and page data exposed by PyMuPDF."""

from contextlib import nullcontext
import sys
from types import SimpleNamespace

import pytest

from scripts.suews.check_docs_pdf import check_manual, main

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]


class Manual(list):
    """A small manual with shared section pages and a two-page option index."""

    def __init__(self, option_title="Input Option Index"):
        self.outline = [
            [1, "Introduction", 3],
            *[[2, f"Question {n}?", 3] for n in range(7)],
            [1, "Installation", 4],
            [1, "Input Files", 5],
            [1, "Output Files", 6],
            [1, "Python API Reference", 6],
            [1, "References", 7],
            [1, option_title, 8],
            [1, "Index", 10],
        ]
        texts = [
            "Cover",
            "Contents",
            "Introduction",
            "Installation",
            "Example code containing ??",
            "Output Files",
            "References",
            option_title + "\nheight, 3",
            "value, 4",
            "Index\nheight, 3",
        ]
        super().__init__(SimpleNamespace(get_text=lambda t=t: t) for t in texts)
        self[1].get_links = lambda: [{"page": n} for n in (2, 3, 4, 5, 6, 7, 9)]

    def get_toc(self):
        return self.outline


@pytest.mark.parametrize("title", ["Input Option Index", "YAML Option Index"])
def test_index_references_are_checked_beyond_the_first_page(title):
    doc = Manual(title)
    check_manual(doc)
    doc[8].get_text = lambda: "value,\n??"
    with pytest.raises(ValueError, match=r"page 9, 'value' has unresolved \?\?"):
        check_manual(doc)


@pytest.mark.parametrize(
    ("position", "level", "message"),
    [
        (1, 1, "Installation first"),
        (7, 3, "seven sections"),
        (8, 2, "Installation first"),
        (9, 2, "Input Files"),
        (13, 2, "option index"),
    ],
)
def test_wrong_chapter_level(position, level, message):
    doc = Manual()
    doc.outline[position][0] = level
    with pytest.raises(ValueError, match=message):
        check_manual(doc)


def test_duplicate_references_and_missing_contents_links():
    doc = Manual()
    doc.outline.insert(11, [2, "REFERENCES", 6])
    with pytest.raises(ValueError, match="Duplicate References"):
        check_manual(doc)

    doc = Manual()
    doc[1].get_links = lambda: []
    with pytest.raises(ValueError, match="Contents link"):
        check_manual(doc)


def test_cli_reports_all_failures_and_checks_remaining_manuals(monkeypatch, capsys):
    def open_manual(path):
        if path.name == "missing.pdf":
            # PyMuPDF's FileNotFoundError derives from RuntimeError.
            raise RuntimeError("missing file")
        doc = Manual()
        if path.name == "broken.pdf":
            doc[9].get_text = lambda: "Index\nheight, 3, ??"
        return nullcontext(doc)

    monkeypatch.setitem(sys.modules, "pymupdf", SimpleNamespace(open=open_manual))
    monkeypatch.setattr(sys, "argv", ["check", "missing.pdf", "broken.pdf", "ok.pdf"])
    assert main() == 1
    output = capsys.readouterr()
    assert "missing.pdf" in output.err
    assert "broken.pdf: PDF page 10, 'height'" in output.err
    assert "ok.pdf" in output.out
    monkeypatch.setattr(sys, "argv", ["check", "ok.pdf"])
    assert main() == 0
