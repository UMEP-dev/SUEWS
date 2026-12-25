"""The packaged sample configuration with some of its fields changed, for tests."""

from __future__ import annotations

import copy
from functools import lru_cache
from importlib.resources import files
import re
from typing import Any

import yaml


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    path = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))


def place(config: Any, path: str) -> tuple[Any, Any]:
    """Return the block of *config* that holds the field at *path*, and its key."""
    *way, key = [
        int(index) if index else name
        for index, name in re.findall(r"\[(\d+)\]|([^.\[\]]+)", path)
    ]
    for step in way:
        config = config[step]
    return config, key


def edit(config: dict[str, Any], edits: dict[str, Any]) -> dict[str, Any]:
    """Set the field at each path, or remove it where the value is ``...``."""
    for path, value in edits.items():
        block, key = place(config, path)
        if value is ...:
            del block[key]
        else:
            block[key] = copy.deepcopy(value)
    return config


def sample_with(edits: dict[str, Any]) -> dict[str, Any]:
    """Return a copy of the sample, changed by :func:`edit`."""
    return edit(copy.deepcopy(_sample()), edits)


def in_plain_numbers(node: Any) -> Any:
    """Return a part of a configuration without wrappers and references."""
    if isinstance(node, dict) and "value" in node:
        return in_plain_numbers(node["value"])
    if isinstance(node, dict):
        return {key: in_plain_numbers(node[key]) for key in node if key != "ref"}
    return [in_plain_numbers(item) for item in node] if isinstance(node, list) else node
