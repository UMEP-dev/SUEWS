"""The packaged sample configuration with some of its fields changed, for tests."""

from __future__ import annotations

from collections.abc import Sequence
import copy
from functools import lru_cache
from importlib.resources import files
import re
from typing import Any

import yaml

from supy._load import (  # ruff: ignore[import-private-name]
    _read_forcing_table,
    load_SUEWS_Forcing_met_df_yaml,
)
from supy.data_model.validation.forcing_facts import (
    DRIVERS,
    WITH_LIMITS,
    fact_names,
    forcing_facts,
)
from supy.data_model.validation.read_conditions import pattern_of
from supy.data_model.validation.rule_binding import places_in_file
from supy.data_model.validation.rule_check import check_config


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    path = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(path.read_text(encoding="utf-8"))


@lru_cache(maxsize=1)
def sample_facts() -> dict[str, Any]:
    """Return the facts about the forcing file of the sample. Do not change them."""
    path = files("supy") / "sample_data" / "Kc_2012_data_60.txt"
    table = _read_forcing_table(path)
    return forcing_facts(
        load_SUEWS_Forcing_met_df_yaml(str(path)), table, path, path.name
    )


def facts_for(example: dict[str, Any]) -> dict[str, Any]:
    """Return the facts that an example of a rule gives about a forcing file.

    One of ``forcing.column`` or ``forcing.driver`` is given to each such column.
    """
    given = {}
    for name, value in example.items():
        before, _, fact = name.rpartition(".")
        each = {"forcing.column": WITH_LIMITS, "forcing.driver": DRIVERS}.get(before)
        names = [f"forcing.{column}.{fact}" for column in each or ()] or [name]
        given |= {name: value for name in names if name in fact_names()}
    return given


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


def sample_for(example: dict[str, Any]) -> dict[str, Any]:
    """Return the sample with the values that an example of a rule gives.

    A number for a daily profile stands for all its steps, also where one step is given
    too. ``walls[i].alb`` takes a list with a value for each layer, and the sample then
    has as many of these layers. ``all_sites[i].lat`` does the same for sites, which are
    then numbered from 1. A block that the sample does not have is added. What it says
    about the forcing file is left out (:func:`facts_for`).
    """
    example = {n: v for n, v in example.items() if not facts_for({n: v})}
    config = copy.deepcopy(_sample())
    # What all sites have in common before what sets them apart.
    order = sorted(example, key=lambda n: (n.startswith("all_sites"), n.count(".")))
    for name in order:
        for path in places_in_file(name):
            block, layered, inner = path.partition("[i].")
            _make_way(config, block)
            if not layered:
                edit(config, {path: example[name]})
                continue
            holder, key = place(config, block)
            old, values = holder.get(key) or [{}], example[name]
            holder[key] = [
                copy.deepcopy(old[min(n, len(old) - 1)]) for n in range(len(values))
            ]
            if block == "sites" and len(values) != len(old):
                for n, site in enumerate(holder[key]):
                    site["gridiv"] = n + 1
            for layer, value in zip(holder[key], values, strict=True):
                _make_way(layer, inner)
                edit(layer, {inner: value})
    return config


def judged_as(bounds: Sequence[Any], example: dict[str, Any]) -> str:
    """Return whether one rule ``passes``, ``fails`` or ``skips`` an example.

    *bounds* holds the rule as ``bind_rules`` gives it: once, or once for each surface or
    value. It is skipped where it is not judged on any value that only the example is
    about.
    """
    document = sample_for(example)
    rules = tuple(bounds)
    given_facts = facts_for(example)
    facts = {**sample_facts(), **given_facts}
    report = check_config(document, rules=rules, files=facts)
    if any(found.rule for found in report.findings):
        return "fails"
    columns = {name.split(".")[1] for name in given_facts} - {"file", "time"}
    if not columns <= {done.column for done in report.judged}:
        return "skips"  # That the other columns are in order says nothing of this one.
    places = {
        place.replace("[i]", ".*") for n in example for place in places_in_file(n)
    }
    given = {pattern_of(place) for place in places}
    named = [
        {
            a.partition("@")[0]
            for part in (b.reads, b.applies, b.asked)
            for a in part.values()
        }
        for b in rules
    ]
    shared = set.intersection(*named) if len(rules) > 1 else set()
    about = [b for b, own in zip(rules, named, strict=True) if (own - shared) & given]
    judged = check_config(document, rules=tuple(about) or rules, files=facts).judged
    return "passes" if judged else "skips"


def _make_way(config: Any, path: str) -> None:
    """Add the blocks around the field at *path* that *config* does not have."""
    *blocks, _ = path.split(".")
    for step in blocks:
        name, _, index = step.partition("[")
        if index:
            config = config[name][int(index[:-1])]
            continue
        if config.get(name) is None:
            config[name] = {}
        config = config[name]
