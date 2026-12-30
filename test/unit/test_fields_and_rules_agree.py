"""The fields and the rules say alike when a value is needed.

A field of the data model says when its value is needed (``read_when`` and
``required_when``), and the first pass over a configuration warns by it. The
rules of the catalogue refuse a missing value by conditions of their own. Here
all values that the fields call needed are set to null at once, and a rule has to
ask for each of them; then all the others, and no rule may ask for one. Where the
two differ, ``DIFFERENT`` says why. The configurations are those of the other
validator tests, and one for each value of the options that decide most
(``OPTIONS``).
"""

from __future__ import annotations

from collections.abc import Iterator
from copy import deepcopy
from functools import cache
import re
from typing import Any

from edited_sample import edit, place
import pytest
from test_validator_rule_limits import (
    CHANGED,
    _configurations,  # ruff: ignore[import-private-name]
)
from validator_field_reads import (
    SCHEMES,
    plain_context,
)

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.physics_families import (
    canonical_physics_name,
    flatten_physics_in_config,
)
from supy.data_model.validation.catalogue.field_paths import field_paths
from supy.data_model.validation.catalogue.rules_core import RulesRegistry
from supy.data_model.validation.read_conditions import (
    _schema_leaf,  # ruff: ignore[import-private-name]
    compile_activation_graph,
    pattern_of,
)
from supy.data_model.validation.source_values import source_view

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

GRAPH = compile_activation_graph()
DAYS = ("working_day", "holiday")

#: The codes by which a rule says that a value is not there.
ABSENT = {
    "field.missing",
    "field.needed_by_scheme",
    "land_cover.water_routing",
    "profile.incomplete",
    "soil_observation.inconsistent",
}

#: Options tried with every value: a configuration to start from, other changes to
#: it, the option and the codes of its values.
OPTIONS: dict[str, tuple[str, dict[str, Any], str, tuple[int, ...]]] = {
    "emissions": (
        "observed",
        {"sites[0].properties.land_cover.evetr.sfr": 0.0},
        "model.physics.emissions",
        (*range(1, 7), *(10 * ten + one for ten in range(1, 5) for one in range(1, 7))),
    ),
    "storage_heat_with_snow": (
        "spartacus",
        {},
        "model.physics.storage_heat",
        (0, 1, 5, 6, 7, 8),
    ),
    "setpoint": ("dyohm_stebbs", {}, "model.physics.stebbs.setpoint", (0, 1, 2)),
    "capacitance": ("dyohm_stebbs", {}, "model.physics.stebbs.capacitance", (0, 1, 2)),
    "internal_shading": (
        "dyohm_stebbs",
        {},
        "sites[0].properties.stebbs.internal_shading",
        (0, 1, 2),
    ),
    "evaporation": ("observed", {}, "model.physics.evapmethod", (1, 2)),
}

HINT = "null is a choice; the first pass asks whether it was meant"
ONE_OF_TWO = "one of the two is enough, and the first pass asks for both"

#: Fields that the first pass asks for and no rule does, or the other way round:
#: the reason, and a configuration that shows it.
DIFFERENT: dict[str, tuple[str, str]] = {
    "anthropogenic_emissions.{startdls,enddls}": (HINT, "observed"),
    "irrigation.{ie_start,ie_end}": (HINT, "low_trees"),
    "initial_states.<vegetated>.alb_id": (
        "null stands for the albedo of the season",
        "observed",
    ),
    "land_cover.<surface>.storage_drain_params.{store_cap,store_max}": (
        ONE_OF_TWO,
        "evaporation_1",
    ),
    "land_cover.<land>.soil_field_capacity": (
        "the rule stops at the first fault of a site",
        "matching_soil_layer",
    ),
    "building_archetype.{area_wall_external,area_footprint}": (
        "EHC needs them only at a site whose envelope gives the wall and the roof",
        "slab_like_the_envelope",
    ),
}


@cache
def _all_configurations() -> dict[str, dict[str, Any]]:
    """Return the configurations of the other tests and those of ``OPTIONS``."""
    known = _configurations()
    configs = {name: known[name] for name in {*SCHEMES, *CHANGED}}
    for option, (base, changes, field, codes) in OPTIONS.items():
        for code in codes:
            config = edit(deepcopy(known[base]), changes)
            # An option without names is written as its number.
            value = canonical_physics_name(field.rpartition(".")[2], code)
            edit(config, {field: code if value is None else value})
            configs[f"{option}_{code}"] = config
    return configs


def _short(path: str) -> str:
    """Return *path* as the tables write it: without the site and the layer."""
    path = re.sub(r"^sites\[\d+\]\.(properties\.)?", "", path)
    return re.sub(r"\[\d+\]", "[*]", path)


def _values(
    block: Any, path: str = "", *, blocks: bool = False
) -> Iterator[tuple[str, Any]]:
    """Yield every value under *block* with its path; a day of a profile is one.

    With *blocks* those are yielded too, in front of what they hold.
    """
    items = (
        ((f"{path}.{key}".lstrip("."), key, value) for key, value in block.items())
        if isinstance(block, dict)
        else ((f"{path}[{i}]", i, value) for i, value in enumerate(block))
    )
    for where, key, value in items:
        if isinstance(value, dict | list) and key not in DAYS:
            if blocks:
                yield where, value
            yield from _values(value, where, blocks=blocks)
        else:
            yield where, value


@cache
def _may_be_null(pattern: str) -> bool:
    try:
        annotation = _schema_leaf(SUEWSConfig, pattern).annotation
    except KeyError:
        return False
    return type(None) in getattr(annotation, "__args__", ())


@cache
def _rules_for_absent_values() -> tuple[str, ...]:
    return tuple(
        rule_id
        for rule_id in RulesRegistry.rules
        if ABSENT & set(RulesRegistry.get_metadata(rule_id).codes)
    )


def _asked_for(config: dict[str, Any], fields: list[str]) -> set[str]:
    """Set *fields* to null and return those that a rule asks for."""
    config = deepcopy(config)
    for field in fields:
        block, key = place(config, field)
        block[key] = None
    context = plain_context(config)
    named: dict[str, set[str]] = {}
    for rule_id in _rules_for_absent_values():
        if RulesRegistry.get_metadata(rule_id).applies(context.view):
            for found in RulesRegistry.rules[rule_id](context):
                if found.code in ABSENT:
                    words = found.message.replace("a1 to a3", "a1 a2 a3")
                    where = named.setdefault(str(found.path), set())
                    where.update(re.findall(r"\w+", words))

    def is_named(field: str) -> bool:
        """Say whether a rule names *field*, or a block above it and the field in words."""
        below = field.partition("].")[2] or field
        inner = below.removeprefix("properties.")
        name = field.rpartition(".")[2]
        for way in (field, below, inner, inner.removeprefix("land_cover.")):
            if way in named:
                return True
            while "." in way:
                way = way.rpartition(".")[0]
                if name in named.get(way, ()):
                    return True
        return False

    return {field for field in fields if is_named(field)}


@cache
def _source(name: str) -> Any:
    """Return a configuration as the conditions of the fields read it."""
    flat = deepcopy(_all_configurations()[name])
    return source_view(flatten_physics_in_config(flat) or flat)


@cache
def _differences(name: str) -> tuple[frozenset[str], frozenset[str]]:
    """Return what the fields need and no rule asks for, and the reverse."""
    config = _all_configurations()[name]
    view = _source(name)
    fields: dict[bool, list[str]] = {True: [], False: []}
    for field, value in _values(config):
        pattern = pattern_of(field)
        if (
            value is not None
            and pattern.startswith("sites.")
            and ".ref." not in pattern
            and pattern not in GRAPH.sources
            and _may_be_null(pattern)
        ):
            needed = GRAPH.is_required(view, field)
            assert needed is not None, f"{field} does not say whether it is needed"
            fields[needed].append(field)
    not_asked = set(fields[True]) - _asked_for(config, fields[True])
    return (
        frozenset(map(_short, not_asked)),
        frozenset(map(_short, _asked_for(config, fields[False]))),
    )


@pytest.mark.parametrize("name", sorted(_all_configurations()))
def test_fields_and_rules_ask_for_the_same_values(name):
    known = set(field_paths(*DIFFERENT))
    not_asked, not_needed = _differences(name)
    assert not not_asked - known, "needed by the field, and no rule asks for it"
    assert not not_needed - known, "a rule asks for it, and the field does not need it"


@pytest.mark.parametrize("pattern", DIFFERENT)
def test_a_known_difference_is_still_there(pattern):
    differences = frozenset().union(*_differences(DIFFERENT[pattern][1]))
    assert differences & set(field_paths(pattern)), "the two agree: remove the entry"


#: How a value is written that the model refuses, and whether the whole block is.
REFUSED = {
    "text": ("abc", False),
    "only a ref": ({"ref": {"desc": "to be measured"}}, False),
    "a block that is text": ("abc", True),
}
#: The model check, too, calls a value of the site with only a ref missing, and a
#: snow block that is text is no snow block. An ``ohm_coef`` block may hold a ref,
#: so one with only a ref is accepted and lacks all its numbers.
CALLED_MISSING = {
    ("ohm_coefficients_present", "only a ref"),
    ("site_required_scheme_fields", "only a ref"),
    ("snow_block_present", "text"),
    ("snow_block_present", "a block that is text"),
}


def _needed_somewhere(rule_id: str) -> dict[str, set[str]]:
    """Return configurations that need the values *rule_id* asks for, and where."""
    left = {
        re.sub(r"^sites\.\*\.(properties\.)?", "", path).replace(".*", "[*]")
        for path in RulesRegistry.get_metadata(rule_id).needs
    }
    chosen: dict[str, set[str]] = {}
    for name in sorted(_all_configurations()):
        view = _source(name)
        fields = {
            field
            for field, value in _values(_all_configurations()[name], blocks=True)
            if value is not None
            and _short(field) in left
            and GRAPH.is_required(view, field)
        }
        if fields:
            chosen[name] = fields
            left -= set(map(_short, fields))
    return chosen


@pytest.mark.parametrize(
    ("rule_id", "written"),
    [
        (rule_id, written)
        for rule_id in RulesRegistry.rules
        if RulesRegistry.get_metadata(rule_id).needs
        for written in REFUSED
        if (rule_id, written) not in CALLED_MISSING
    ],
)
def test_a_refused_value_is_not_called_missing(rule_id, written):
    """Its own check names it. A rule that asks for it says no more, or waits."""
    value, whole_block = REFUSED[written]
    seen = 0
    for name, fields in _needed_somewhere(rule_id).items():
        config = deepcopy(_all_configurations()[name])
        places = {
            field.rpartition(".")[0] if whole_block else field for field in fields
        }
        # The block of a site or a surface holds what decides about the need.
        places = {
            p for p in places if not re.search(r"(properties|land_cover\.\w+)$", p)
        }
        # What a refused block holds is refused with it.
        places = {
            p
            for p in places
            if not any(p.startswith((f"{other}.", f"{other}[")) for other in places)
        }
        for path in sorted(places):
            block, key = place(config, path)
            block[key] = deepcopy(value)
        seen += len(places)
        report = validate_config(config, forcing="off")
        called_missing = {
            path
            for path in places
            for issue in report.errors
            if rule_id in (issue.rule_id, *issue.also_reported_by)
            and issue.code in ABSENT
            and (
                str(issue.yaml_path).startswith(path)
                # A finding on a block names its fields in the message.
                or path.startswith(f"{issue.yaml_path}.")
                and re.search(rf"\b{path.rpartition('.')[2]}\b", issue.message)
            )
        }
        assert not called_missing
    assert seen or whole_block
