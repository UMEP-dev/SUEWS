"""Locate declared names and stored statements. Leave the judgement to the reader."""

import argparse
import ast
from collections import defaultdict
from collections.abc import Iterable, Iterator
from difflib import get_close_matches
from functools import cache
import json
import os
from pathlib import Path
import re

ROOT = Path(__file__).resolve().parents[2]
HEADER = re.compile(
    r"^\s*(?:(?:pure|elemental|recursive|real(?:\([^)]*\))?|integer|logical|"
    r"pub(?:\(crate\))?|async|unsafe|const|double precision)\s+)*"
    r"(subroutine|function|def|fn|class|module\s+procedure|module)\s+(\w+)",
    re.I,
)
END = re.compile(r"^\s*end\s*(subroutine|function|module)\b", re.I)


def evidence(root: Path) -> dict:
    """Load the statements indexed by transfer address."""
    return json.loads((root / "dev-ref/process-links.json").read_text(encoding="utf-8"))


def lines(file: Path) -> list[str]:
    """Read physical lines without their line endings."""
    return file.read_text(encoding="utf-8").splitlines()


def routines(file: Path) -> dict:
    """Index likely routine boundaries, retaining physical line numbers."""
    blocks = defaultdict(list)
    name = "<module>"
    if file.suffix == ".py":
        source = lines(file)
        numbered = [(i, line.strip()) for i, line in enumerate(source, 1)]
        for node in ast.walk(ast.parse("\n".join(source))):
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef, ast.ClassDef)):
                blocks[node.name].append(numbered[node.lineno - 1 : node.end_lineno])
        return blocks
    margin = 0
    kind = ""
    for number, line in enumerate(lines(file), 1):
        text = line.strip()
        if match := HEADER.match(line):
            kind, name = match[1].lower(), match[2]
            if file.suffix != ".rs":
                name = name.lower()
            margin = len(line) - len(line.lstrip())
            blocks[name].append([])
        if not blocks[name]:
            blocks[name].append([])
        blocks[name][-1].append((number, text))
        if END.match(line) or (kind == "fn" and line == " " * margin + "}"):
            name = "<module>"
    return blocks


def locate(blocks: dict, anchor: dict) -> Iterator[int]:
    """Match a complete sequence, ignoring only per-line surrounding space."""
    wanted = anchor["statement"].splitlines()
    symbol = anchor["routine"]
    if Path(anchor["path"]).suffix not in {".rs", ".py"}:
        symbol = symbol.lower()
    for block in blocks.get(symbol, ()):
        for i, (number, text) in enumerate(block):
            if text == wanted[0] and [s for _, s in block[i : i + len(wanted)]] == wanted:
                yield number


def _nearest(blocks, anchor, found):
    """Show the first changed line of the closest statement in this routine."""
    symbol = anchor["routine"]
    rows = blocks.get(symbol, blocks.get(symbol.lower(), ()))
    wanted = anchor["statement"].splitlines()
    choices = {
        "\n".join(t for _, t in block[i : i + len(wanted)]): n
        for block in rows
        for i, (n, _) in enumerate(block)
        if n not in found
    }
    close = get_close_matches(anchor["statement"], choices, 1, 0.4)
    if close:
        for i, line in enumerate(close[0].splitlines()):
            if line != wanted[i]:
                return f"{choices[close[0]] + i} {line}"
    return "unknown"


def checked(
    entries: dict, root: Path, files: Iterable[str] = ()
) -> Iterator[tuple[str, str, dict]]:
    """Locate the saved statements in the selected files."""

    @cache
    def index(path):
        try:
            return routines(root / path)
        except (OSError, UnicodeError, SyntaxError):
            return {}

    selected = set(files)
    for key, entry in entries.items():
        for side in ("written_at", "read_at"):
            for anchor in entry[side]:
                path = anchor["path"]
                if not selected or path in selected:
                    blocks = index(path)
                    found = list(locate(blocks, anchor))
                    row = dict(anchor, lines=found)
                    if len(found) < anchor.get("times", 1):
                        row["nearest"] = _nearest(blocks, anchor, found)
                    yield key, side, row


def drift(files: Iterable[str] = (), root: Path = ROOT) -> dict:
    """Group changed statements by routine and show all affected links."""
    entries = evidence(root)
    paths = {
        a["path"]
        for entry in entries.values()
        for side in ("written_at", "read_at")
        for a in entry[side]
    }
    selected = set()
    missing = []
    for name in files:
        path = Path(os.path.relpath((root / name).resolve(), root)).as_posix()
        matches = [p for p in paths if p == path or p.endswith("/" + path)]
        if len(matches) == 1:
            selected.add(matches[0])
        else:
            missing.append(name)
    warnings = {}
    count = 0
    if selected or not missing:
        for key, side, row in checked(entries, root, selected):
            count += 1
            if "nearest" in row:
                group = tuple(row[k] for k in ("path", "routine", "statement"))
                warnings.setdefault(group, dict(row, links=[]))["links"].append(f"{key} ({side})")
    return {
        "scope": "Links between processes only. Excludes fields, order of statements, later assignments and preprocessor changes.",
        "checked": count,
        "not covered": missing,
        "warning": "changed or missing statements"
        if warnings
        else ("none" if count else "not covered"),
        "statements": list(warnings.values()),
    }


def main() -> None:
    """Run before a build using only the Python standard library."""
    parser = argparse.ArgumentParser()
    parser.add_argument("files", nargs="*")
    parser.add_argument("--json", action="store_true")
    args = parser.parse_args()
    report = drift(args.files)
    if args.json:
        print(json.dumps(report, indent=2))
        return
    for key, value in report.items():
        if key != "statements" and value != []:
            print(f"{key}: {value}")
    for row in report["statements"]:
        print(f"{row['path']}:{row['routine']} ({len(row['lines'])} of {row.get('times', 1)})")
        print(
            row["statement"],
            "nearest now: " + row["nearest"],
            *row["links"],
            sep="\n  ",
        )


if __name__ == "__main__":
    main()
