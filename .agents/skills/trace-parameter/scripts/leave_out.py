"""Show what happens when one parameter is left out of the sample configuration.

    PYTHONPATH=src python leave_out.py PATH [--set PATH=VALUE ...] [--config FILE]

PATH is written as in the YAML, with list positions, for example
sites[0].properties.land_cover.bldgs.alb. Use --set to choose the options or
areas that make the model use the parameter. Needs no kernel build and writes
only to a temporary directory.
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
from supy.data_model.core.resolution import resolve_for_export
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.read_conditions import compile_activation_graph

SAMPLE = Path("src/supy/sample_data/sample_config.yml")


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


def main() -> None:
    """Leave the parameter out, load the file and check it."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("path")
    parser.add_argument("--set", action="append", default=[], metavar="PATH=VALUE")
    parser.add_argument("--config", type=Path, default=SAMPLE)
    args = parser.parse_args()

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

        name = split_path(args.path)[-1]
        holder = find_holder(doc, args.path)
        print(f"in the file: {holder.pop(name) if name in holder else 'not given'}")
        try:
            config, for_run = load(doc, file)
        except Exception as error:  # any refusal is the answer here
            print(f"left out: the file is refused: {error}")
        else:
            graph = compile_activation_graph()
            print(f"left out, the field holds: {find_value(config, args.path)}")
            print(f"left out, the run gets: {find_value(for_run, args.path)}")
            print(f"declared as read here: {graph.is_read(config, args.path)}")
            print(f"declared as required here: {graph.is_required(config, args.path)}")
        report = validate_config(str(file), forcing="off", mode="dev")

    named = [
        issue
        for issue in report.issues
        if (issue.yaml_path or "").startswith(args.path) or args.path in issue.message
    ]
    print(f"findings on it: {len(named) or 'none'}")
    for issue in named:
        print(f"  {issue.severity} {issue.code}: {issue.message}")
    shown = args.path in report.to_text()
    print(f"named in the text report: {'yes' if shown else 'no'}")


if __name__ == "__main__":
    main()
