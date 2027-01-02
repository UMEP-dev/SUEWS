"""The packaged sample configuration with some of its fields changed, for tests."""

from __future__ import annotations

from collections.abc import Sequence
import copy
from functools import lru_cache
from importlib.resources import files
from pathlib import Path
import re
from typing import Any

import numpy as np
from quick_yaml import read_yaml

from supy._load import (  # ruff: ignore[import-private-name]
    _read_forcing_table,
    load_SUEWS_Forcing_met_df_yaml,
)
from supy._run_period import (  # ruff: ignore[import-private-name]
    read_bound,
    resolve_run_period,
)
from supy.data_model.validation.forcing_facts import (
    RUN,
    RUN_TIMES,
    TIMES,
    Hours,
    facts_called,
    forcing_facts,
    run_facts,
    run_times,
    sunshine_facts,
)
from supy.data_model.validation.pipeline.structure_checks import (
    _control_tstep,  # ruff: ignore[import-private-name]
    _load_forcing_frame,  # ruff: ignore[import-private-name]
    _resolve_forcing_file_entry,  # ruff: ignore[import-private-name]
)
from supy.data_model.validation.read_conditions import pattern_of
from supy.data_model.validation.rule_binding import places_in_file
from supy.data_model.validation.rule_check import check_config
from supy.data_model.validation.saved_state import saved_facts, saved_values
from supy.suews_sim import (
    _select_run_forcing,  # ruff: ignore[import-private-name]
)

_SAMPLE_FORCING = "Kc_2012_data_60.txt"
#: The site of the sample, as a saved state names it.
_GRID = 1


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    path = files("supy") / "sample_data" / "sample_config.yml"
    return read_yaml(path.read_text(encoding="utf-8"))


@lru_cache(maxsize=1)
def sample_facts() -> dict[str, Any]:
    """Return the facts about the forcing file of the sample. Do not change them."""
    path = files("supy") / "sample_data" / _SAMPLE_FORCING
    rows = load_SUEWS_Forcing_met_df_yaml(str(path))
    table = _read_forcing_table(path)
    return forcing_facts(rows, table, path, path.name) | sunshine_facts(rows)


@lru_cache(maxsize=4)
def _sample_rows(tstep: int) -> Any:
    """Return the forcing of the sample as a validation prepares it for a time step."""
    folder = Path(str(files("supy") / "sample_data"))
    return _load_forcing_frame(_SAMPLE_FORCING, folder, tstep)


@lru_cache(maxsize=32)
def _run_of_the_sample(tstep: int, start: Any, end: Any) -> dict[str, Any]:
    """Return the facts about a run with the forcing of the sample.

    As in a validation, there are none for a run that ends before it begins, and only
    its times where the forcing does not cover it.
    """
    rows = _sample_rows(tstep)
    try:
        period = resolve_run_period(start, end, rows.index)
    except ValueError:
        return {}
    times = run_times(period, rows.index, tstep)
    try:
        taken, _ = _select_run_forcing(rows, start, end, tstep=tstep)
    except ValueError:
        return times
    return times | run_facts(taken)


def facts_about(document: dict[str, Any], rules: Sequence[Any]) -> dict[str, Any]:
    """Return what *rules* can need to know of the forcing of an edited sample.

    That is nothing for a configuration that does not name the file of the sample.
    """
    control = document["model"]["control"]
    _, named = _resolve_forcing_file_entry(control)
    named = in_plain_numbers(named)
    if (named if isinstance(named, list) else [named]) != [_SAMPLE_FORCING]:
        return {}
    facts = dict(sample_facts())
    tstep = _control_tstep(control)
    if tstep is not None and any(RUN in bound.is_about for bound in rules):
        bounds = (control.get(name) for name in ("start_time", "end_time"))
        facts |= _run_of_the_sample(tstep, *bounds)
    return facts


def facts_for(example: dict[str, Any]) -> dict[str, Any]:
    """Return the facts that an example of a rule gives about a file.

    A time stands in an example as a text, and the hours with sunshine as pairs of them.
    """
    given = {}
    for name, value in example.items():
        facts = facts_called(name)
        is_time = facts and name.rpartition(".")[2] in TIMES
        given |= dict.fromkeys(facts, read_bound(value, name) if is_time else value)
    if (when := "forcing.sunshine.when") in given:
        begin, end = np.array(given[when], dtype="datetime64[s]").T
        given |= {when: Hours(begin, end), "forcing.sunshine.hours": len(begin)}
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
    value. It fails where it gives a finding, whatever else the example names. It is
    skipped where it is not judged on any value that only the example is about. What the
    example says of the forcing goes before that of the sample. Where a validation does
    not come to the forcing, or to the rows of the run, it says nothing of them either.
    With a saved value the run goes on from a state that has no other value.
    """
    document = sample_for(example)
    rules = tuple(bounds)
    given_facts = facts_for(example)
    if facts := facts_about(document, rules):
        has_rows = f"{RUN}.time.rows" in facts
        facts |= {
            name: value
            for name, value in given_facts.items()
            if has_rows or name in RUN_TIMES or not name.startswith(f"{RUN}.")
        }
    if saved := given_facts.keys() & saved_values():
        facts |= saved_facts({}, None)
        facts |= {name: {_GRID: given_facts[name]} for name in saved}
    report = check_config(document, rules=rules, files=facts)
    if any(found.rule for found in report.findings):
        return "fails"
    judged = {done.column for done in report.judged}
    # A condition on two columns is judged for none of them alone.
    named_there = {
        fact.rpartition(".")[0]
        for bound in rules
        if bound.column in judged
        for fact in bound.facts
    }
    if not {name.rpartition(".")[0] for name in given_facts} <= named_there:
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
