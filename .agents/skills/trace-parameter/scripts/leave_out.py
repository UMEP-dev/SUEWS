"""Show what happens when one parameter is left out of the sample configuration.

    PYTHONPATH=src python leave_out.py PATH [--set PATH=VALUE ...] [--config FILE]

PATH is written as in the YAML, with list positions, for example
sites[0].properties.land_cover.bldgs.alb. Use --set to choose the options or
areas that make the model use the parameter, or to give a parameter that the
file does not hold. The trial ends where the configuration is handed to the
bridge, which can still fill in a value or stop. Needs no kernel build and
writes only to a temporary directory.
"""

from __future__ import annotations

import argparse
from pathlib import Path
import re
import sys
import tempfile
from typing import Any

import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.physics_families import PHYSICS_PUBLIC_KEY_ALIASES
from supy.data_model.core.resolution import resolve_for_export
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.read_conditions import compile_activation_graph

SAMPLE = Path("src/supy/sample_data/sample_config.yml")


def in_model(path: str) -> str:
    """Return *path* with an option's YAML name replaced by its model name."""
    block, _, option = path.rpartition(".")
    if block != "model.physics":
        return path
    return f"{block}.{PHYSICS_PUBLIC_KEY_ALIASES.get(option, option)}"


def split_path(path: str) -> list[str | int]:
    """Return the keys and list positions of *path*."""
    parts = re.findall(r"[^.\[\]]+", path)
    return [int(part) if part.isdigit() else part for part in parts]


def find_holder(doc: Any, path: str) -> Any:
    """Return the mapping or list that holds the last key of *path*."""
    for key in split_path(path)[:-1]:
        doc = doc[key]
    return doc


def find_value(config: Any, path: str) -> Any:
    """Return the value that the loaded *config* holds at *path*."""
    for key in split_path(path):
        config = config[key] if isinstance(key, int) else getattr(config, key)
    return config


def load(doc: Any, file: Path) -> tuple[SUEWSConfig, SUEWSConfig]:
    """Write *doc* to *file*; return it as loaded and as handed to the run."""
    file.write_text(yaml.safe_dump(doc), encoding="utf-8")
    config = SUEWSConfig.from_yaml(str(file))
    return config, resolve_for_export(config, contract="engine")[0]


def check(file: Path) -> tuple[list[str], list[str]]:
    """Return the findings on *file* and the lines of the text report."""
    report = validate_config(str(file), forcing="off", mode="dev")
    found = [f"{i.severity} {i.code}: {i.message}" for i in report.issues]
    return found, report.to_text().splitlines()


def show_new(title: str, before: list[str], after: list[str]) -> None:
    """Print the lines of *after* that *before* does not have."""
    new = [line for line in after if line.strip() and line not in before]
    print(f"{title}: {len(new) or 'none'}")
    for line in new:
        print(f"  {line.strip()}")


def show_values(config: SUEWSConfig, for_run: SUEWSConfig, path: str) -> None:
    """Print what the loaded and the exported configuration hold at *path*."""
    try:
        print(f"left out, the field holds: {find_value(config, path)}")
        print(f"left out, the bridge gets: {find_value(for_run, path)}")
    except (AttributeError, KeyError, IndexError, TypeError):
        print(
            "left out, the file loads, but the model keeps no field of this name: "
            "leave out the option that holds it, or read how its block is loaded"
        )
        return
    graph = compile_activation_graph()
    try:
        print(f"declared as read here: {graph.is_read(config, path)}")
        print(f"declared as required here: {graph.is_required(config, path)}")
    except KeyError:
        print("declared as read or required here: not a path of the graph")


def main() -> None:
    """Leave the parameter out, load the file and check it."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("path")
    parser.add_argument("--set", action="append", default=[], metavar="PATH=VALUE")
    parser.add_argument("--config", type=Path, default=SAMPLE)
    args = parser.parse_args()
    args.path = re.sub(r"\.(\d+)(?=\.|\[|$)", r"[\1]", args.path)
    args.path = args.path.removesuffix(".value")
    if isinstance(split_path(args.path)[-1], int):
        sys.exit("name a parameter, not a position in a list")

    doc = yaml.safe_load(args.config.read_text(encoding="utf-8"))
    for item in args.set:
        path, value = item.split("=", 1)
        find_holder(doc, path)[split_path(path)[-1]] = yaml.safe_load(value)

    with tempfile.TemporaryDirectory() as folder:
        file = Path(folder) / "left_out.yml"
        try:
            load(doc, file)
        except Exception as error:  # any refusal spoils the trial
            sys.exit(f"the file is refused before anything is left out: {error}")

        before = check(file)
        name = split_path(args.path)[-1]
        try:
            holder = find_holder(doc, args.path)
            print(f"in the file: {holder.pop(name)}")
        except (KeyError, IndexError, TypeError):
            sys.exit(
                "not in the file, so there is nothing to leave out: check the "
                "name as the YAML writes it, or give a value with --set"
            )
        try:
            config, for_run = load(doc, file)
        except Exception as error:  # any refusal is the answer here
            print(f"left out: the file is refused: {error}")
        else:
            show_values(config, for_run, in_model(args.path))
        after = check(file)

    show_new("findings that leaving it out brings", before[0], after[0])
    show_new("new lines in the text report", before[1], after[1])


if __name__ == "__main__":
    main()
