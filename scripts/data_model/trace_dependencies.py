"""Ask about declared SUEWS dependencies. See trace-dependencies/SKILL.md."""

import argparse
from collections.abc import Mapping
from functools import partial
import json
from pathlib import Path
import sys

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
    condition_at,
    derived_condition,
    find_route,
    with_option,
)
from supy.data_model.validation.read_conditions import (
    compile_activation_graph,
    pattern_of,
)
from supy.data_model.validation.source_values import source_view
from supy.util.converter.yaml_upgrade import to_current_schema

sys.path.insert(0, str(Path(__file__).resolve().parents[2]))
sys.path.insert(0, str(Path(__file__).resolve().parents[2] / "docs"))
from rulebook_field_coverage import read_when_text

from scripts.data_model.check_against_source import drift, link_source, value_source
from scripts.data_model.graph_changes import graph_file


def when(condition):
    """Render the compiled condition in the option vocabulary."""
    return read_when_text(condition, "")


def resolve(names, query):
    """Accept a unique dotted suffix. Never silently choose a surface."""
    if query in names:
        return query
    matches = sorted(n for n in names if n.endswith("." + query))
    if len(matches) != 1:
        raise ValueError(f"{query}: " + (", ".join(matches) or "unknown name"))
    return matches[0]


def field(graph, query):
    """Resolve a schema value by suffix."""
    return resolve(graph.value_fields, pattern_of(query))


def output(graph, query):
    """Resolve a qualified or unique output name."""
    return resolve(
        [n for n in graph.provisions.by_target if n.startswith("output.")], query
    )


def edge_info(edge):
    """Describe one declared dependency with its timing and scope."""
    info = {
        "source": edge.source,
        "target": edge.target,
        "kind": edge.kind,
        "when": when(edge.condition),
        "declared": edge.declared,
    }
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


def receipt(route):
    """Show the path to a process and the outputs at that receipt."""
    return {
        "process": route.process,
        "when": when(route.condition),
        "via": [e.target for e in route.path if not e.transfer],
        "transfers": [
            dict(edge_info(e), arrival_step=t[0])
            for e, t in zip(
                (e for e in route.path if e.transfer), route.timing, strict=True
            )
        ],
        "candidate_outputs": route.outputs if route.unnarrowed else (),
        "delay_steps": route.delay_steps,
        "outputs": "unknown" if route.unnarrowed else route.outputs,
    }


def process(graph, name):
    """List the process and its immediate inputs."""
    if name in graph.uses:
        return {
            "calculation": name,
            "by": graph.uses[name].declared.by,
            "inputs": [edge_info(e) for e in graph.comes_from(name)],
        }
    p = PROCESSES[name]
    inputs = [edge_info(e) for e in graph.comes_from(name)]
    return {
        "process": name,
        "title": p.title,
        "runs": when(graph.provisions.runs[name]),
        "at": p.at,
        "outputs": p.outputs,
        "inputs": inputs,
    }


def writer(graph, name):
    """Look up the writer and any retained starting values."""
    address = output(graph, name)
    result = {
        "output": address,
        "writers": [edge_info(e) for e in graph.comes_from(address)],
    }
    if address in graph.provisions.starting_outputs:
        result["starting_value_when"] = when(graph.provisions.starting_outputs[address])
    return result


def path_answer(graph, start, end, links, steps, limit):
    """Report a witness or distinguish exhaustion from a bounded search."""
    source = start if start in PROCESSES else field(graph, start)
    target = end if end in PROCESSES else output(graph, end)
    route, cut = find_route(
        graph, source, target, max_links=links, max_steps=steps, limit=limit
    )
    result = {"source": source, "target": target, "cut": cut}
    if route:
        status = "possible route" if route.possible else "direct"
        if route.unnarrowed and target.startswith("output."):
            status = "unknown (candidate output)"
        return dict(result, status=status, route=receipt(route))
    unknown = cut or (source not in PROCESSES and not uses(graph, source))
    return dict(result, status="unknown" if unknown else "no declared route")


def uses(graph, path):
    """Exclude presence-only requirements from value and choice dependencies."""
    return derived_condition(
        (e for e in graph.provides_to(path) if e.kind != "demand"), path
    )


def option(graph, name, label):
    """Resolve a named physics option to its accepted codes."""
    key = name.removeprefix("model.physics.")
    path = "model.physics." + key
    if key not in WRITTEN_FORMS or path not in graph.value_fields:
        raise ValueError(f"unknown physics option {name}")
    forms = readable_forms(key)
    codes = {c for c in forms if label in {str(c), option_text(key, c).strip("'\"")}}
    codes.update(set(PHYSICS_FAMILIES.get(key, {}).get(label, ())) & forms.keys())
    if not codes:
        raise ValueError(f"{label}: choose from {forms}")
    return path, codes


def switch(graph, name, before, after):
    """Compare declared reads, uses and process gates under two settings."""
    path, old = option(graph, name, before)
    _, new = option(graph, name, after)
    allowed = partial(allowed_values, graph)

    def changes(items):
        result = {"start": {}, "stop": {}, "conditional": {}}
        for address, condition in items:
            left, right = (with_option(condition, path, codes) for codes in (old, new))
            if (
                left == right
                or compare_conditions(left, right, allowed).relation == "equal"
            ):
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
        "before": before,
        "after": after,
        "processes": changes(graph.provisions.runs.items()),
        "reads": changes((p, graph.condition(p)) for p in graph.value_fields),
        "uses": changes((p, uses(graph, p)) for p in graph.value_fields),
        "scope": "by the declarations, undeclared uses unknown",
    }


def load_config(file):
    """Use the same schema conversion and switch view as validation."""
    document = load_user_yaml(Path(file).read_text(encoding="utf-8"))
    if not isinstance(document, dict):
        raise ValueError("expected a configuration mapping")
    data = normalise_config(to_current_schema(document).document).data
    return data, source_view(data)


def positions(data, pattern):
    """Expand actual list indices, retaining absent keys and empty blocks."""
    places = [("", data)]
    for key in pattern.split("."):
        if key == "*":
            places = [
                (f"{p}[{i}]", item)
                for p, v in places
                if isinstance(v, list)
                for i, item in enumerate(v)
            ]
        else:
            places = [
                (
                    f"{p}.{key}" if p else key,
                    v.get(key) if isinstance(v, Mapping) else None,
                )
                for p, v in places
            ]
    return places


def config(graph, file):
    """Separate omissions from supplied values outside the read conditions."""
    data, view = load_config(file)
    result = {
        "scope": "by the declarations, defaults may supply omissions",
        "given_not_read": [],
        "read_not_given": [],
        "unknown": [],
        "use_unknown": [],
    }
    for path in graph.value_fields:
        for place, raw in positions(data, path):
            value = raw.get("value", raw) if isinstance(raw, Mapping) else raw
            read = graph.is_read(view, place)
            if read is None:
                result["unknown"].append(place)
            elif read and value is None:
                result["read_not_given"].append(place)
            elif not read and value is not None:
                result["given_not_read"].append(place)
            elif read and condition_at(uses(graph, path), view, place) is not True:
                result["use_unknown"].append(place)
    return result


def value(graph, name, *, further=False, file=None, setting=None):
    """Give direct readers first and optional downstream possibilities."""
    path = field(graph, name)
    read = graph.condition(path)
    edges = graph.provides_to(path)
    taken = uses(graph, path)
    result = {
        "value": path,
        "read_when": when(read),
        "uses_when": when(taken) if taken else "unknown",
        "takes": [edge_info(e) for e in edges if e.kind != "demand"],
        "demands": [edge_info(e) for e in edges if e.kind == "demand"],
    }
    if file or setting:
        result["scope"] = (
            "General declarations and routes. See 'by the declarations' for this setting."
        )
    if path in graph.provisions.unused:
        result["unused_reason"] = graph.provisions.unused[path]
    if edges:
        result.update(
            derived=when(graph.derived_condition(path)),
            derived_vs_read=graph.compare_with_derived(path).relation,
        )
    if file:
        data, view = load_config(file)
        result["by the declarations"] = {
            p: {
                "read": graph.is_read(view, p),
                "use": "active" if condition_at(taken, view, p) else "unknown",
                "active_targets": [
                    e.target
                    for e in edges
                    if e.kind != "demand" and condition_at(e.condition, view, p)
                ],
            }
            for p, _ in positions(data, path)
        }
    if setting:
        key, codes = option(graph, *setting)
        residual = with_option(taken, key, codes)
        result["by the declarations"] = {
            "setting": setting,
            "read": when(with_option(read, key, codes)),
            "use": when(residual) if residual else "unknown",
        }
    routes = list(graph.output_routes(path, max_links=int(further)))
    result["direct"] = [receipt(r) for r in routes if not r.possible]
    if further:
        result["possible_routes"] = [receipt(r) for r in routes if r.possible]
    return result


def render(item, indent=""):
    """Keep every field in text mode, including empty groups and unknowns."""
    if isinstance(item, Mapping):
        if "declared" in item and "kind" in item:
            yield f"{indent}{item['kind']} {item['source']} -> {item['target']} ({item['declared']})"
            item = {
                k: v
                for k, v in item.items()
                if k not in {"kind", "source", "target", "declared"}
            }
            indent += "  "
        if not item:
            yield indent + "(none)"
        for key, value in item.items():
            if key == "when" and isinstance(value, str) and len(value) > 500:
                yield f"{indent}when (excerpt): {value[:240]} ... (full condition in --json)"
            elif not isinstance(value, (Mapping, list, tuple)):
                missing = (
                    "none"
                    if key in {"unknown", "condition_text", "during"}
                    else "unknown"
                )
                yield f"{indent}{key}: {value if value is not None else missing}"
            elif key in {"candidate_outputs", "outputs"} and len(value) > 12:
                yield f"{indent}{key} ({len(value)}): {', '.join(value[:12])} ... (all in --json)"
            else:
                yield indent + str(key)
                yield from render(value, indent + "  ")
    elif isinstance(item, (list, tuple)):
        if not item:
            yield indent + "(none)"
        for value in item:
            yield from render(value, indent)
    else:
        yield indent + str(item)


def answer(args):
    """Dispatch one query. Drift works even with a broken graph declaration."""
    if args.command == "drift":
        return drift(args.files)
    graph = compile_activation_graph()
    if args.command == "path":
        return path_answer(
            graph, args.start, args.end, args.links, args.steps, args.limit
        )
    if args.command == "value":
        return value(
            graph, args.name, further=args.next, file=args.config, setting=args.option
        )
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


def main(argv=None):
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
            command.add_argument("name")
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
    print(text.encode("ascii", "backslashreplace").decode("ascii"))


if __name__ == "__main__":
    main()
