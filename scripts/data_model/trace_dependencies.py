"""Ask about declared SUEWS dependencies. See trace-dependencies/SKILL.md."""

import argparse
from collections.abc import Iterable, Iterator, Mapping
from difflib import get_close_matches
from functools import partial
import json
from pathlib import Path
import re
import sys
from typing import Any

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
from scripts.data_model import drift

if __name__ == "__main__" and sys.argv[1:2] == ["drift"]:
    del sys.argv[1]
    drift.main()
    sys.exit()

import yaml

from supy.data_model.core._yaml_io import load_user_yaml  # ruff: ignore[import-private-name] -- shared YAML loader
from supy.data_model.core.physics_families import PHYSICS_FAMILIES
from supy.data_model.core.physics_written import (
    WRITTEN_FORMS,
    option_text,
    readable_forms,
)
from supy.data_model.validation.condition_logic import (
    allowed_values,
    compare_conditions,
)
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.provisions import (
    PROCESSES,
    Edge,
    Route,
    derived_condition,
    required_condition,
    routes_to,
)
from supy.data_model.validation.read_conditions import (
    ActivationGraph,
    Condition,
    compile_activation_graph,
    condition_at,
    pattern_of,
    with_option,
)
from supy.data_model.validation.source_values import source_view
from supy.util.converter.yaml_upgrade import to_current_schema

sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "docs"))
from rulebook_field_coverage import read_when_text

from scripts.data_model.check_against_source import link_source, value_source
from scripts.data_model.graph_changes import graph_file


def when(condition: Condition) -> str:
    """Render the compiled condition in the option vocabulary."""
    return read_when_text(condition, "")


def resolve(names: Iterable[str], query: str) -> str:
    """Accept a unique dotted suffix. Never silently choose a surface."""
    if query in names:
        return query
    matches = sorted(
        n for n in names if n.endswith("." + query) or n.replace(".*", "").endswith("." + query)
    )
    if len(matches) != 1:
        raise ValueError(
            f"{query}: "
            + (
                ", ".join(matches)
                or f"unknown name, near {get_close_matches(query, sorted(names), cutoff=0.45)}"
            )
        )
    return matches[0]


def field(graph: ActivationGraph, query: str) -> str:
    """Resolve a schema value by suffix."""
    return resolve(graph.value_fields, pattern_of(query))


def output(graph: ActivationGraph, query: str) -> str:
    """Resolve a qualified or unique output name."""
    return resolve([n for n in graph.provisions.by_target if n.startswith("output.")], query)


def edge_info(edge: Edge) -> dict:
    """Describe one declared dependency with its timing and scope."""
    info = {
        "source": edge.source,
        "target": edge.target,
        "kind": edge.kind,
        "when": when(edge.condition),
        "declared": edge.declared,
    }
    if edge.target.endswith("@fallback"):
        info["only when missing"] = edge.target.partition("@")[0]
    if edge.affects is not None:
        info["affects"] = edge.affects
    if edge.kind == "value" and edge.target in PROCESSES:
        info["outputs"] = edge.outputs if edge.narrowed else "unknown"
    if link := edge.transfer:
        info.update(
            quantity=link.quantities,
            step=link.step,
            phase=link.at,
            during=link.during,
            outputs="unknown" if link.outputs.patterns is None else edge.outputs,
        )
    return info


def receipt(route: Route) -> dict:
    """Show the path to a process and the outputs at that receipt."""
    return {
        "process": route.process,
        "quantity": route.path[-1].transfer.quantities
        if route.possible
        else route.path[-1].affects
        if route.path and route.path[-1].affects is not None
        else "within process unknown",
        "when": when(route.condition),
        **({"role": "choice"} if any(e.kind == "choice" for e in route.path) else {}),
        "via": [e.target for e in route.path if not e.transfer],
        "transfers": [
            dict(edge_info(e), arrival_step=t[0])
            for e, t in zip((e for e in route.path if e.transfer), route.timing, strict=True)
        ],
        "candidate_outputs": route.outputs if route.unnarrowed else (),
        "delay_steps": route.delay_steps,
        "outputs": "unknown" if route.unnarrowed else route.outputs,
    }


def process(graph: ActivationGraph, name: str | None) -> dict:
    """List the process and its immediate inputs."""
    if not name:
        return {"processes": sorted(PROCESSES)}
    if name in graph.uses:
        return {
            "calculation": name,
            "by": graph.uses[name].declared.by,
            "inputs": [edge_info(e) for e in graph.comes_from(name)],
        }
    name = resolve(PROCESSES, name)
    p = PROCESSES[name]
    inputs = [edge_info(e) for e in graph.comes_from(name)]
    return {
        "process": name,
        "title": p.title,
        "runs": when(graph.provisions.runs[name]),
        "at": p.at,
        "scope": "Upper bound. Only inputs with affects restrict onward quantities.",
        "outputs": p.outputs,
        "quantity": "see affects on incoming receipts and quantity on onward links",
        "onward": [edge_info(e) for e in graph.provides_to(name) if e.transfer],
        "inputs": inputs,
    }


def writer(graph: ActivationGraph, name: str) -> dict:
    """Look up the writer and any retained starting values."""
    address = output(graph, name)
    result = {
        "output": address,
        "writers": [edge_info(e) for e in graph.comes_from(address)],
    }
    if address in graph.provisions.starting_outputs:
        result["starting_value_when"] = when(graph.provisions.starting_outputs[address])
    return result


def path_answer(
    graph: ActivationGraph, start: str, end: str, links: int, steps: int, limit: int
) -> dict:
    """Show the earliest witness for each first process and any binding limits."""
    if start in PROCESSES and "model.physics." + start in graph.value_fields:
        raise ValueError(f"choose process:{start} or model.physics.{start}")
    source = (
        resolve(PROCESSES, start[8:])
        if start.startswith("process:")
        else start
        if start in PROCESSES
        else field(graph, start)
    )
    end = end.removeprefix("process:")
    target = end if end in PROCESSES else output(graph, end)
    routes, cuts = routes_to(graph, source, target, max_links=links, max_steps=steps, limit=limit)
    result = {"source": source, "target": target, "cut": bool(cuts)}
    if cuts:
        result["unknown beyond limits, raise"] = sorted(cuts)
    if routes:
        route = routes[0]
        status = "possible route" if route.possible else "direct"
        if target.startswith("output."):
            if route.unnarrowed:
                status = "unknown (candidate output)"
            if source not in PROCESSES:
                result["possible ways"] = [
                    f"step {r.delay_steps} "
                    + " -> ".join(e.target for e in r.path)
                    + (" (candidate only)" if r.unnarrowed else "")
                    for r in routes
                ]
        example = receipt(route)
        example["when (for this route only)"] = example.pop("when")
        example["other first recipients found"] = len(routes) - 1
        example["other parallel links on this chain (before gates)"] = sum(
            sum(
                e.transfer is not None and e.target == hop.target and e != hop
                for e in graph.provides_to(hop.source)
            )
            for hop in route.path
            if hop.transfer
        )
        return dict(result, status=status, route=example)
    unknown = cuts or (source not in PROCESSES and not uses(graph, source))
    return dict(result, status="unknown" if unknown else "no declared route")


def uses(graph: ActivationGraph, path: str) -> Condition:
    """Exclude presence-only requirements from value and choice dependencies."""
    return derived_condition((e for e in graph.provides_to(path) if e.kind != "demand"), path)


def option(graph: ActivationGraph, name: str, label: str) -> tuple[str, set[int]]:
    """Resolve a named physics option to its accepted codes."""
    path = resolve([p for p in graph.value_fields if p.startswith("model.physics.")], name)
    key = path.split(".")[-1]
    if key == "enabled":
        return path, {resolve(("true", "false"), label.lower()) == "true"}
    if key not in WRITTEN_FORMS:
        raise ValueError(f"{name} is not a switch, near {get_close_matches(key, WRITTEN_FORMS)}")
    forms = readable_forms(key)
    codes = {c for c in forms if label in {str(c), option_text(key, c).strip("'\"")}}
    codes.update(set(PHYSICS_FAMILIES.get(key, {}).get(label, ())) & forms.keys())
    if not codes:
        raise ValueError(f"{label}: choose from {forms}")
    return path, codes


def switch(graph: ActivationGraph, name: str, before: str, after: str) -> dict:
    """Compare declared reads, uses and process gates under two settings."""
    path, old = option(graph, name, before)
    _, new = option(graph, name, after)
    allowed = partial(allowed_values, graph)

    def changes(items):
        result = {"start": {}, "stop": {}, "conditional": {}}
        for address, condition in items:
            left, right = (with_option(condition, path, codes) for codes in (old, new))
            if left == right or compare_conditions(left, right, allowed).relation == "equal":
                continue
            if not left:
                result["start"][address] = when(right)
            elif not right:
                result["stop"][address] = when(left)
            else:
                result["conditional"][address] = {
                    "before": when(left),
                    "after": when(right),
                }
        return result

    return {
        "option": path,
        "links": changes(
            (e.declared, e.transfer_condition)
            for e in graph.provisions.edges
            if e.transfer
        ),
        "has to be given": changes(
            (p, required_condition(graph, p)) for p in graph.value_fields
        ),
        "before": before,
        "after": after,
        "processes": changes(graph.provisions.runs.items()),
        "reads": changes((p, graph.condition(p)) for p in graph.value_fields),
        "uses": changes((p, uses(graph, p)) for p in graph.value_fields),
        "scope": "by the declarations, link gates compared separately from process runs",
    }


def load_config(file: str) -> tuple[dict, Any]:
    """Use the same schema conversion and switch view as validation."""
    document = load_user_yaml(Path(file).read_text(encoding="utf-8"))
    if not isinstance(document, dict):
        raise ValueError("expected a configuration mapping")
    data = normalise_config(to_current_schema(document).document).data
    return data, source_view(data)


def positions(data: dict, pattern: str) -> Iterator[tuple[str, Any, str]]:
    """Stop at the first absent block, retaining indices for condition evaluation."""

    def visit(path, raw, keys):
        if (
            not keys
            or raw is None
            or raw in ([], {})
            or (isinstance(raw, Mapping) and set(raw) == {"ref"})
        ):
            value = (
                raw.get("value")
                if isinstance(raw, Mapping) and ("ref" in raw or "value" in raw)
                else raw
            )
            yield (
                path,
                None if keys or value in ([], {}) else value,
                ".".join([path, *keys]),
            )
        elif keys[0] == "*":
            for i, item in enumerate(raw):
                yield from visit(f"{path}[{i}]", item, keys[1:])
        else:
            key = keys[0]
            yield from visit(
                f"{path}.{key}" if path else key,
                raw.get(key) if isinstance(raw, Mapping) else None,
                keys[1:],
            )

    yield from visit("", data, pattern.split("."))


def config(graph: ActivationGraph, file: str) -> dict:
    """Collect omissions once per missing container, even across several children."""
    data, view = load_config(file)
    groups = {
        key: set()
        for key in (
            "given_not_read",
            "read_not_given",
            "unknown",
            "use_unknown",
            "has to be given",
        )
    }
    for path in graph.value_fields:
        for place, raw, full in positions(data, path):
            read = graph.is_read(view, full)
            if raw is None and condition_at(
                required_condition(graph, path), view, full
            ):
                groups["has to be given"].add(place)
            if read is None:
                groups["unknown"].add(place)
            elif read and raw is None:
                groups["read_not_given"].add(place)
            elif not read and raw is not None:
                groups["given_not_read"].add(place)
            elif read and condition_at(uses(graph, path), view, full) is not True:
                groups["use_unknown"].add(place)
    groups["unknown"] -= groups["read_not_given"]
    return {
        "scope": "by the declarations, defaults may supply omissions",
        **{k: sorted(v) for k, v in groups.items()},
    }


def value(
    graph: ActivationGraph,
    name: str,
    *,
    further: bool = False,
    file: str | None = None,
    setting: tuple[str, str] | None = None,
) -> dict:
    """Give direct readers first and optional downstream possibilities."""
    path = field(graph, name)
    read = graph.condition(path)
    edges = graph.provides_to(path)
    taken = uses(graph, path)
    values = {e.target for e in edges if e.kind == "value"}
    choices = [e for e in edges if e.kind == "choice" and e.target in values]
    result = {
        "value": path,
        "read_when": when(read),
        "has to be given": when(required_condition(graph, path)),
        "uses_when": when(taken) if taken else "unknown",
        "takes": [
            edge_info(e) for e in edges if e.kind != "demand" and e not in choices
        ],
        "demands": [edge_info(e) for e in edges if e.kind == "demand"],
    }
    if choices:
        result["also decides whether other uses take place"] = [
            edge_info(e) for e in choices
        ]
    result["scope"] = (
        "By the declarations. Only compatible routes shown. Without affects, all onward quantities remain possible."
    )
    if path in graph.provisions.unused:
        result["unused_reason"] = graph.provisions.unused[path]
    if edges:
        result.update(
            derived=when(graph.derived_condition(path)),
            derived_vs_read=graph.compare_with_derived(path).relation,
        )
    routes = graph.output_routes(path, max_links=int(further))
    inactive = "not read and no declared use under this setting"
    if file:
        data, view = load_config(file)
        result["by the declarations"] = {}
        for p, raw, full in positions(data, path):
            active = condition_at(taken, view, full)
            reading = graph.is_read(view, full)
            result["by the declarations"][p] = {
                "given": raw is not None,
                "read": reading,
                "has to be given": condition_at(
                    required_condition(graph, path), view, full
                ),
                "use": "active"
                if active
                else inactive
                if active is reading is False
                else "unknown",
                "active_targets": [
                    e.target
                    for e in edges
                    if e.kind != "demand"
                    and condition_at(e.condition, view, full)
                    and not (
                        e.target.endswith("@fallback")
                        and any(
                            given is not None
                            and place.partition(".")[0] == p.partition(".")[0]
                            for place, given, _ in positions(
                                data, e.target.partition("@")[0]
                            )
                        )
                    )
                ],
            }
        routes = [
            r
            for r in routes
            if any(
                condition_at(r.condition, view, f) is not False for _, _, f in positions(data, path)
            )
        ]
    if setting:
        key, codes = option(graph, *setting)
        residual = with_option(taken, key, codes)
        left = with_option(read, key, codes)
        result["by the declarations"] = {
            "setting": setting,
            "read": when(left),
            "has to be given": when(
                with_option(required_condition(graph, path), key, codes)
            ),
            "use": when(residual) if residual else "unknown" if left else inactive,
        }
        routes = [r for r in routes if with_option(r.condition, key, codes)]
    routes = list(routes)
    result["direct"] = [receipt(r) for r in routes if not r.possible]
    if further:
        result["possible_routes"] = [receipt(r) for r in routes if r.possible]
    return result


def render(item: Any, indent: str = "", asked: str = "") -> Iterator[str]:
    """Keep every field in text mode, including empty groups and unknowns."""
    if isinstance(item, Mapping):
        asked = item.get("target", asked) if "source" in item and "cut" in item else asked
        if "declared" in item and "kind" in item:
            yield f"{indent}{item['kind']} {item['source']} -> {item['target']} ({item['declared']})"
            item = {
                k: v for k, v in item.items() if k not in {"kind", "source", "target", "declared"}
            }
            indent += "  "
        if not item:
            yield indent + "(none)"
        for key, value in item.items():
            yield from _section(key, value, indent, asked)
    elif isinstance(item, (list, tuple)):
        if not item:
            yield indent + "(none)"
        for value in item:
            yield from render(value, indent, asked)
    else:
        yield indent + str(item)


def _section(key, value, indent, asked):
    if key == "onward":
        for edge in value:
            yield (
                indent
                + f"via {', '.join(edge['quantity'])} -> {edge['target']} (+{edge['step']}, {edge['phase']}, gates in --json)"
            )
    elif key == "links" and isinstance(value, dict):
        yield (
            indent
            + f"links with changed conditions: {sum(map(len, value.values()))} (list in --json)"
        )
    elif key == "possible_routes":
        groups = {}
        for r in value:
            groups.setdefault(r["process"], set()).update(r["transfers"][-1]["quantity"])
        for p, q in groups.items():
            yield indent + f"possible -> {p} via " + ", ".join(sorted(q))
    elif key == "routines":
        missing = [p for p, v in value.items() if not v["lines"] and not v["array_candidates"]]
        if missing:
            yield indent + "unmatched: " + ", ".join(missing)
        yield from render({p: v for p, v in value.items() if p not in missing}, indent)
    elif key == "has to be given" and value == "never":
        yield indent + "has to be given: no explicit requirement by the declarations"
    elif key in {"start", "stop", "conditional"}:
        yield indent + key
        yield from render(_surfaces(value), indent + "  ")
    elif key == "when" and isinstance(value, str) and len(value) > 500:
        yield f"{indent}when (excerpt): {value[:240]} ... (full condition in --json)"
    elif not isinstance(value, (Mapping, list, tuple)):
        missing = "none" if key in {"unknown", "condition_text", "during"} else "unknown"
        yield f"{indent}{key}: {value if value is not None else missing}"
    elif key in {"candidate_outputs", "outputs"} and len(value) > 12:
        yield f"{indent}{key} ({len(value)}): {', '.join(([asked] if asked in value else []) + [v for v in value if v != asked][:12])} ... (all in --json)"
    else:
        yield indent + str(key)
        yield from render(value, indent + "  ", asked)


def _surfaces(items):
    groups = {}
    for path, condition in items.items():
        match = re.search(r"\.(paved|bldgs|evetr|dectr|grass|bsoil|water)\.", path)
        surface = match[1] if match else ""
        if isinstance(condition, dict):
            row = f"{path}: from {condition['before']} to {condition['after']}"
        else:
            row = f"{path}: {condition}"
        template = row.replace(f".{surface}.", ".{}.") if surface else row
        groups.setdefault(template, []).append(surface)
    return [line.replace("{}", ",".join(names)) for line, names in groups.items()]


def answer(args: argparse.Namespace) -> dict:
    """Dispatch one query. Drift works even with a broken graph declaration."""
    if args.command == "drift":
        return drift.drift(args.files)
    graph = compile_activation_graph()
    if args.command == "path":
        return path_answer(graph, args.start, args.end, args.links, args.steps, args.limit)
    if args.command == "value":
        return value(graph, args.name, further=args.next, file=args.config, setting=args.option)
    if args.command == "switch":
        return switch(graph, args.name, args.before, args.after)
    if args.command in {"diff", "export"}:
        result = graph_file(graph, args.command, args.name, when)
    elif args.command == "source":
        result = (
            link_source(graph, args.name, edge_info)
            if ">" in args.name
            else value_source(graph, value(graph, args.name))
        )
    else:
        query = {"config": config, "output": writer, "process": process}[args.command]
        result = query(graph, args.name)
    return result


def main(argv: list[str] | None = None) -> None:
    """Write one answer as text or JSON."""
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(dest="command", required=True)
    for name in (
        "value",
        "process",
        "output",
        "path",
        "switch",
        "config",
        "source",
        "drift",
        "export",
        "diff",
    ):
        command = commands.add_parser(name)
        command.add_argument("--json", action="store_true")
        if name in {"export", "diff"}:
            command.add_argument("name", metavar="FILE")
        elif name == "path":
            command.add_argument("start")
            command.add_argument("end")
            command.add_argument("--links", type=int, default=4)
            command.add_argument("--steps", type=int, default=2)
            command.add_argument("--limit", type=int, default=4000)
        elif name == "drift":
            command.add_argument("files", nargs="*")
        else:
            command.add_argument("name", nargs="?" if name == "process" else None)
        if name == "value":
            command.add_argument("--next", action="store_true")
            group = command.add_mutually_exclusive_group()
            group.add_argument("--config")
            group.add_argument("--option", nargs=2, metavar=("NAME", "SETTING"))
        if name == "switch":
            command.add_argument("before")
            command.add_argument("after")
    args = parser.parse_args(argv)
    try:
        result = answer(args)
    except (KeyError, ValueError, OSError, yaml.YAMLError) as exc:
        parser.error(str(exc))
    text = json.dumps(result, indent=2) if args.json else "\n".join(render(result))
    if not args.json and args.command != "source":
        text = re.sub(r"\d+\.\d{6,}(?:e[+-]?\d+)?", lambda m: f"{float(m[0]):.5g}", text)
    print(text.encode("ascii", "backslashreplace").decode("ascii"))


if __name__ == "__main__":
    main()
