"""Locate declared names and stored statements. Leave the judgement to the reader."""

import ast
from collections import defaultdict
from functools import cache
import inspect
import json
from pathlib import Path
import re

from supy.data_model.core.field_names import known_spellings
from supy.data_model.validation.provisions import PROCESSES

ROOT = Path(__file__).resolve().parents[2]
HEADER = re.compile(
    r"^\s*(?:(?:pure|elemental|recursive|real(?:\([^)]*\))?|integer|logical|"
    r"pub(?:\(crate\))?|async|unsafe|const|double precision)\s+)*"
    r"(subroutine|function|def|fn|class|module\s+procedure|module)\s+(\w+)",
    re.I,
)
END = re.compile(r"^\s*end\s*(subroutine|function|module)\b", re.I)


def evidence(root):
    """Load the statements indexed by transfer address."""
    return json.loads((root / "dev-ref/process-links.json").read_text(encoding="utf-8"))


def lines(file):
    """Read physical lines without their line endings."""
    return file.read_text(encoding="utf-8").splitlines()


def routines(file):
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


def locate(blocks, anchor):
    """Match a complete sequence, ignoring only per-line surrounding space."""
    wanted = anchor["statement"].splitlines()
    symbol = anchor["routine"]
    if Path(anchor["path"]).suffix not in {".rs", ".py"}:
        symbol = symbol.lower()
    for block in blocks.get(symbol, ()):
        for i, (number, text) in enumerate(block):
            if (
                text == wanted[0]
                and [s for _, s in block[i : i + len(wanted)]] == wanted
            ):
                yield number


def checked(entries, root, files=()):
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
                    yield (
                        key,
                        side,
                        dict(anchor, lines=list(locate(index(path), anchor))),
                    )


def drift(files=(), root=ROOT):
    """Warn about missing statements without failing a command."""
    warnings = defaultdict(list)
    count = 0
    for key, side, anchor in checked(evidence(root), root, files):
        count += 1
        if not anchor["lines"]:
            warnings[key].append(dict(anchor, side=side))
    return {
        "checked": count,
        "warning": "changed or missing statements" if warnings else "none",
        "links": dict(warnings),
    }


def link_source(graph, name, describe, root=ROOT):
    """Show declarations alongside the evidence for each matching transfer."""
    entries = evidence(root)
    result = {}
    for edge in graph.provisions.edges:
        if not edge.transfer or name not in {
            edge.declared,
            f"{edge.source}>{edge.target}",
        }:
            continue
        key = edge.declared
        row = result[key] = {
            "declaration": describe(edge),
            "evidence": entries.get(key, "unknown"),
        }
        if key in entries:
            entry = entries[key]
            row["evidence"] = dict(entry, read_at=[], written_at=[])
            for _, side, anchor in checked({key: entry}, root):
                if not anchor["lines"]:
                    anchor["status"] = "changed or missing statement"
                row["evidence"][side].append(anchor)
    if not result:
        raise ValueError(f"unknown process link {name}")
    return result


def matcher(names):
    """Recognise known names inside longer component names."""
    # Also show fused forms and components with suffixes such as alb_surf.
    parts = ["_?".join(map(re.escape, s.split("_"))) for s in names]
    return re.compile(r"(?<![a-z0-9])(?:" + "|".join(parts) + r")(?![a-z0-9])", re.I)


def hits(rows, pattern):
    """Return numbered candidate lines, excluding whole-line comments."""
    return [
        f"{n} {text}"
        for n, text in rows
        if pattern.search(text) and not text.lstrip().startswith(("!", "#", "//"))
    ]


def _locations(graph, path, declaration):
    points = {
        point for r in declaration["direct"] for point in PROCESSES[r["process"]].at
    }
    points.update(
        point
        for d in declaration["demands"]
        if d["target"] in PROCESSES
        for point in PROCESSES[d["target"]].at
    )
    calculations = {}
    for edge in graph.provides_to(path):
        use = graph.uses.get(edge.target)
        if use and use.calculate:
            fn = use.calculate
            args = [r.argument for r in use.reads if r.address == path]
            location = Path(inspect.getfile(fn)).relative_to(ROOT)
            point = f"{location}:{fn.__name__}"
            calculations[point] = args
            points.add(point)
    return points, calculations


def _matches(root, names, points, calculations, packed):
    places = {}
    index = cache(routines)
    for point in sorted(points):
        filename, symbol = point.split(":")
        file = root / filename
        if file.suffix not in {".py", ".rs"}:
            symbol = symbol.lower()
        blocks = index(file).get(symbol, ()) if file.exists() else ()
        rows = [row for block in blocks for row in block]
        matches = hits(rows, matcher(names.union(calculations.get(point, ()))))
        places[point] = {
            "line": rows[0][0] if rows else None,
            "lines": matches,
            "array_candidates": hits(rows, packed) if packed else [],
            "status": "found in the declared routine, condition to be read by you"
            if matches
            else "unknown",
        }
    return places


def value_source(graph, declaration, root=ROOT):
    """Collect name matches without inferring whether a gate holds."""
    declaration = declaration.copy()
    path = declaration["value"]
    node = graph.nodes[path]
    names = set(known_spellings(node.owner.__name__, node.name))
    names.add(node.name)
    points, calculations = _locations(graph, path, declaration)
    declaration.pop("direct")
    pattern = matcher(names)
    # A packed field can travel under the name of its containing array.
    holder = node.parent.split(".")[-1]
    packed = matcher([holder]) if hasattr(node.owner, "to_list") else None
    owner = Path(inspect.getfile(node.owner)).relative_to(ROOT)
    other = {}
    for file in [
        root / owner,
        *sorted((root / "src/suews_bridge/src").glob("*.rs")),
        *sorted((root / "src/suews_bridge/c_api").glob("*.f95")),
        root / "src/suews/src/suews_ctrl_driver.f95",
    ]:
        if file.exists() and (
            matches := hits(
                enumerate(lines(file), 1),
                matcher(names | {holder}) if packed else pattern,
            )
        ):
            other[str(file.relative_to(root))] = matches
    return {
        "declaration": declaration,
        "spellings": sorted(names),
        "calculation_arguments": calculations,
        "routines": _matches(root, names, points, calculations, packed),
        "other_name_matches": other,
        "condition": "unknown until read by you",
    }
