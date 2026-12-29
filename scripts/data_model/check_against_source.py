"""Find declared names without judging conditions."""

from collections.abc import Callable, Iterable
from difflib import get_close_matches
from functools import cache
import inspect
from pathlib import Path
import re

from scripts.data_model.drift import HEADER, ROOT, checked, evidence, lines, routines
from supy.data_model.core.field_names import known_spellings
from supy.data_model.validation.provisions import PROCESSES
from supy.data_model.validation.read_conditions import ActivationGraph


def link_source(graph: ActivationGraph, name: str, describe: Callable, root: Path = ROOT) -> dict:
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
                if "nearest" in anchor:
                    anchor["status"] = "changed or missing statement"
                row["evidence"][side].append(anchor)
    if not result:
        choices = set(entries) | {
            f"{e.source}>{e.target}" for e in graph.provisions.edges if e.transfer
        }
        raise ValueError(
            f"unknown process link {name}, near {get_close_matches(name, sorted(choices), cutoff=0.2)}"
        )
    return result


def matcher(names: Iterable[str]) -> re.Pattern:
    """Recognise known names inside longer component names."""
    # Also show fused forms and components with suffixes such as alb_surf.
    parts = ["_?".join(map(re.escape, s.split("_"))) for s in names]
    return re.compile(r"(?<![a-z0-9])(?:" + "|".join(parts) + r")(?![a-z0-9])", re.I)


def hits(rows: Iterable[tuple[int, str]], pattern: re.Pattern) -> list[str]:
    """Exclude routine signatures and comments, including trailing comments."""
    found = []
    header = False
    for n, text in rows:
        code = re.split(r"!|#|//", text, maxsplit=1)[0].strip()
        if HEADER.match(code) or header:
            header = code.endswith("&") or (("(" in code or header) and ")" not in code)
        elif pattern.search(code) and not code.lower().startswith((
            "end subroutine",
            "end function",
        )):
            found.append(f"{n} {code}")
    return found


def _locations(graph, path, declaration):
    points = {point for r in declaration["direct"] for point in PROCESSES[r["process"]].at}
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
        aliases = names.union(calculations.get(point, ()))
        exact = hits(
            rows,
            re.compile(r"\b(?:" + "|".join(map(re.escape, aliases)) + r")\b", re.I),
        )
        matches = hits(rows, matcher(aliases))
        places[point] = {
            "line": rows[0][0] if rows else None,
            "lines": matches,
            "array_candidates": hits(rows, packed) if packed else [],
            "status": "name found in the declared routine, condition to be read by you"
            if exact
            else "similar name only"
            if matches
            else "unknown",
        }
    return places


def value_source(graph: ActivationGraph, declaration: dict, root: Path = ROOT) -> dict:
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
