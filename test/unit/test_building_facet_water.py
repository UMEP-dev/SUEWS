"""Water values a building shares with its roof and wall layers (#2933).

Cases P, F and N are the examples of the issue's validation-rule sections;
cases C are counter-examples an independent reviewer wrote from the issue text
alone. Each is a set of edits to the packaged sample configuration, what the
rule reports, and the values a run then uses.
"""

from __future__ import annotations

from collections.abc import Mapping
import copy
from functools import lru_cache
from importlib.resources import files
from pathlib import Path
import re
from types import MappingProxyType
from typing import Any, NamedTuple

import pytest
import yaml

import supy
from supy.data_model import SUEWSConfig
from supy.data_model.core.building_facet_water import BUILDING_FACET_WATER
from supy.data_model.core.resolution import resolve_for_export

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

RULE = "building_facet_water_agree"
_EHC = {"model.physics.storage_heat": "ehc"}
_SPARTACUS = {"model.physics.net_radiation": {"spartacus": {"ldown": "air"}}}
_ACTIVE = {**_EHC, **_SPARTACUS}
_NO_BUILDINGS = {
    "sites[0].properties.land_cover.bldgs.sfr": {"value": 0.0},
    "sites[0].properties.land_cover.paved.sfr": {"value": 0.81},
}
_KINDS = ("roofs", "walls")
# The sample's land_cover.bldgs values.
_BUILDING = {"state_limit": 0.25, "wet_threshold": 0.6}


def _bldgs(field: str, site: int = 0) -> str:
    return f"sites[{site}].properties.land_cover.bldgs.{field}"


def _layers(field: str, *values: float | None, site: int = 0) -> dict[str, Any]:
    """Edits giving three roofs, then three walls; None leaves a layer out."""
    paths = [
        f"sites[{site}].properties.vertical_layers.{kind}[{i}].{field}"
        for kind in _KINDS
        for i in range(3)
    ]
    return {
        path: {"value": value}
        for path, value in zip(paths, values, strict=True)
        if value is not None
    }


class Case(NamedTuple):
    """Edits to the sample, the warnings expected and the values a run uses."""

    name: str
    edits: dict[str, Any]
    # (path, building value and mean as the message writes them)
    findings: tuple[tuple[str, str, str], ...] = ()
    # Per property that is not at the sample's values: the building, the layers.
    # A second site's are under "1:<property>".
    used: Mapping[str, tuple[float, list[float]]] = MappingProxyType({})
    status: str = "completed"
    remove: tuple[str, ...] = ()


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.load(text, Loader=getattr(yaml, "CSafeLoader", yaml.SafeLoader))


def _edited(edits: dict[str, Any], remove: tuple[str, ...] = ()) -> dict[str, Any]:
    """Apply path edits to a copy of the sample, adding a second site if named."""
    config = copy.deepcopy(_sample())
    if any(path.startswith("sites[1]") for path in edits):
        second = copy.deepcopy(config["sites"][0])
        config["sites"].append({**second, "name": "second", "gridiv": 2})

    def parent(path: str) -> tuple[Any, Any]:
        *parents, last = [
            int(token) if token.isdigit() else token
            for token in re.findall(r"[^.\[\]]+", path)
        ]
        node: Any = config
        for key in parents:
            node = node[key]
        return node, last

    for path in remove:
        node, last = parent(path)
        del node[last]
    for path, value in edits.items():
        node, last = parent(path)
        node[last] = value
    return config


def _used(config: SUEWSConfig, site: int, field: str) -> tuple[float, list[float]]:
    """Return a property of the building and of its roofs and walls, as numbers."""
    props = config.sites[site].properties
    owners = [
        props.land_cover.bldgs,
        *props.vertical_layers.roofs,
        *props.vertical_layers.walls,
    ]
    raw = [getattr(owner, field) for owner in owners]
    first, *rest = [float(getattr(value, "value", value)) for value in raw]
    return first, rest


_ROOF = "sites[0].properties.vertical_layers.roofs[0]"
_WET = "wet_threshold"
_LIMIT = "state_limit"

_CASES = [
    # Configurations that must pass.
    Case("P1-no-layer-value", _ACTIVE),
    Case(
        "P2-roofs-set",
        {**_ACTIVE, **_layers(_WET, 2.0, 2.0, 2.0, None, None, None)},
        used={_WET: (1.0737, [2.0, 2.0, 2.0, 0.6, 0.6, 0.6])},
    ),
    # Configurations that must fail.
    Case(
        "F1-all-layers-set",
        {**_ACTIVE, **_layers(_WET, *[5.0] * 6)},
        ((_bldgs(_WET), "0.6", "5.0"),),
        used={_WET: (5.0, [5.0] * 6)},
    ),
    Case(
        "F2-roofs-and-walls-differ",
        {**_ACTIVE, **_layers(_WET, 0.6, 0.6, 0.6, 5.0, 5.0, 5.0)},
        ((_bldgs(_WET), "0.6", "3.51"),),
        used={_WET: (3.5113, [0.6, 0.6, 0.6, 5.0, 5.0, 5.0])},
    ),
    # Configurations where the rule does not apply.
    Case(
        "N1-sample-schemes",
        _layers(_WET, *[5.0] * 6),
        used={_WET: (0.6, [5.0] * 6), _LIMIT: (0.25, [10.0] * 6)},
        status="not_applicable",
    ),
]

_COUNTER_EXAMPLES = [
    Case(
        "C1-six-values",
        {**_ACTIVE, **_layers(_LIMIT, 1.0, 2.0, 3.0, 0.5, 1.5, 4.0)},
        ((_bldgs(_LIMIT), "0.25", "1.30"),),
        used={_LIMIT: (1.3018, [1.0, 2.0, 3.0, 0.5, 1.5, 4.0])},
    ),
    Case(
        "C2-one-layer-left-out",
        {**_ACTIVE, **_layers(_LIMIT, 5.0, 5.0, 5.0, 5.0, 5.0, None)},
        used={_LIMIT: (4.8308, [5.0, 5.0, 5.0, 5.0, 5.0, 0.25])},
    ),
    Case(
        "C3-each-property-alone",
        {
            **_ACTIVE,
            **_layers(_LIMIT, 1.0, None, None, None, None, None),
            **_layers(_WET, *[5.0] * 6),
        },
        ((_bldgs(_WET), "0.6", "5.0"),),
        used={
            _LIMIT: (0.3241, [1.0, 0.25, 0.25, 0.25, 0.25, 0.25]),
            _WET: (5.0, [5.0] * 6),
        },
    ),
    Case(
        "C4-mean-is-the-building-value",
        {**_ACTIVE, **_layers(_WET, 0.8045, 0.6, 0.045, 0.6, 0.6, 0.6)},
        used={_WET: (0.6, [0.8045, 0.6, 0.045, 0.6, 0.6, 0.6])},
    ),
    Case(
        "C5-inside-the-tolerance",
        {**_ACTIVE, **_layers(_WET, *[0.6000003] * 6)},
        used={_WET: (0.6, [0.6000003] * 6)},
    ),
    Case(
        "C6-outside-the-tolerance",
        {**_ACTIVE, **_layers(_WET, *[0.600003] * 6)},
        ((_bldgs(_WET), "0.6", "0.600003"),),
        used={_WET: (0.600003, [0.600003] * 6)},
    ),
    Case(
        "C7-no-building-value",
        {**_ACTIVE, **_layers(_WET, 0.6, 0.6, 0.6, 5.0, 5.0, 5.0)},
        used={_WET: (3.5113, [0.6, 0.6, 0.6, 5.0, 5.0, 5.0])},
        remove=(_bldgs(_WET),),
    ),
    Case(
        "C8-schema-default-inherited",
        {**_ACTIVE, **_layers(_LIMIT, None, 2.0, None, None, None, None)},
        used={
            _LIMIT: (8.3752, [10.0, 2.0, 10.0, 10.0, 10.0, 10.0]),
            _WET: (0.5, [0.5] * 6),
        },
        remove=(_bldgs(_LIMIT), _bldgs(_WET)),
    ),
    Case(
        "C9-written-schema-defaults",
        {
            **_ACTIVE,
            _bldgs(_LIMIT): {"value": 10.0},
            **_layers(_LIMIT, *[1.0] * 6),
            **_layers(_WET, *[0.5] * 6),
        },
        ((_bldgs(_LIMIT), "10.0", "1.0"), (_bldgs(_WET), "0.6", "0.5")),
        used={_LIMIT: (1.0, [1.0] * 6), _WET: (0.5, [0.5] * 6)},
    ),
    Case(
        "C10-negative-layer-value",
        {
            **_ACTIVE,
            **_layers(_WET, 5.0, 5.0, 5.0, 5.0, -999, 5.0),
            **_layers(_LIMIT, *[1.0] * 6),
        },
        ((_bldgs(_LIMIT), "0.25", "1.0"),),
        used={
            _WET: (0.6, [5.0, 5.0, 5.0, 5.0, -999.0, 5.0]),
            _LIMIT: (1.0, [1.0] * 6),
        },
    ),
    Case(
        "C11-zero-walls",
        {**_ACTIVE, **_layers(_WET, 0.6, 0.6, 0.6, 0.0, 0.0, 0.0)},
        ((_bldgs(_WET), "0.6", "0.203"),),
        used={_WET: (0.2030, [0.6, 0.6, 0.6, 0.0, 0.0, 0.0])},
    ),
    Case(
        "C12-zero-building-values",
        {
            **_ACTIVE,
            _bldgs(_LIMIT): {"value": 0.0},
            _bldgs(_WET): {"value": 0.0},
            **_layers(_LIMIT, *[0.0] * 6),
            **_layers(_WET, None, 1.0, None, None, None, None),
        },
        used={
            _LIMIT: (0.0, [0.0] * 6),
            _WET: (0.2031, [0.0, 1.0, 0.0, 0.0, 0.0, 0.0]),
        },
    ),
    Case(
        "C13-ehc-alone",
        {
            **_EHC,
            **_layers(_LIMIT, 5.0, None, None, None, None, None),
            **_layers(_WET, *[5.0] * 6),
        },
        used={
            _LIMIT: (0.25, [5.0, 10.0, 10.0, 10.0, 10.0, 10.0]),
            _WET: (0.6, [5.0] * 6),
        },
        status="not_applicable",
    ),
    Case(
        "C14a-spartacus-without-ehc",
        {
            **_SPARTACUS,
            # The loader refuses SPARTACUS with OHM; STEBBS is the other scheme.
            "model.physics.storage_heat": "stebbs",
            "model.physics.stebbs.enabled": True,
            **_layers(_WET, *[5.0] * 6),
        },
        used={_WET: (0.6, [5.0] * 6), _LIMIT: (0.25, [10.0] * 6)},
        status="not_applicable",
    ),
    Case(
        "C14b-snow-on",
        {
            **_ACTIVE,
            "model.physics.snow": "enabled",
            **_layers(_WET, *[5.0] * 6),
        },
        used={_WET: (0.6, [5.0] * 6), _LIMIT: (0.25, [10.0] * 6)},
        status="not_applicable",
    ),
    Case(
        "C14c-no-buildings",
        {**_ACTIVE, **_NO_BUILDINGS, **_layers(_WET, *[5.0] * 6)},
        used={_WET: (0.6, [5.0] * 6), _LIMIT: (0.25, [10.0] * 6)},
    ),
    Case(
        "C15-second-site",
        {
            **_ACTIVE,
            **_layers(_WET, 2.0, None, None, None, None, None),
            _bldgs(_WET, 1): {"value": 0.8},
            **_layers(_WET, 0.6, 0.6, 0.6, 5.0, 5.0, 5.0, site=1),
        },
        ((_bldgs(_WET, 1), "0.8", "3.51"),),
        used={
            _WET: (0.7384, [2.0, 0.6, 0.6, 0.6, 0.6, 0.6]),
            f"1:{_WET}": (3.5113, [0.6, 0.6, 0.6, 5.0, 5.0, 5.0]),
        },
    ),
]


@pytest.mark.parametrize("case", _CASES + _COUNTER_EXAMPLES, ids=lambda c: c.name)
def test_rule_reports_each_example_as_stated(case: Case) -> None:
    """One warning per stated property, with both numbers and both ways out."""
    report = supy.validate_config(
        _edited(case.edits, case.remove),
        mode="public",
        forcing="off",
        science_fixes="suggest",
    )
    hits = {i.yaml_path: i for i in report.issues if i.rule_id == RULE}

    assert sorted(hits) == sorted(path for path, *_ in case.findings)
    for path, building, mean in case.findings:
        issue, field = hits[path], path.rpartition(".")[2]
        assert issue.severity == "WARNING"
        assert issue.suggested_value is None and not issue.applied_fix
        assert f"land_cover.bldgs.{field} ({building} mm) is not used" in issue.message
        assert f"area-weighted mean {mean}" in issue.message
        assert f"delete {field}" in issue.message
        assert f"change land_cover.bldgs.{field}" in issue.message
        assert ("'second'" in issue.message) == path.startswith("sites[1]")
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == RULE]
    assert (record["status"], record["blocks"]) == (case.status, False)


@pytest.mark.parametrize("case", _CASES + _COUNTER_EXAMPLES, ids=lambda c: c.name)
def test_a_run_uses_the_stated_values(case: Case) -> None:
    """Fill the layers left out, then give the building the mean of all of them."""
    config = SUEWSConfig.from_dict(_edited(case.edits, case.remove))
    before = config.model_dump(mode="json")
    contract = "serialisation" if "C10" in case.name else "engine"
    resolved, report = resolve_for_export(config, contract=contract)

    for site in range(len(config.sites)):
        for field, value in _BUILDING.items():
            key = f"{site}:{field}" if site else field
            building, layers = case.used.get(key, (value, [value] * 6))
            used, used_layers = _used(resolved, site, field)
            assert used_layers == layers
            assert used == pytest.approx(building, rel=2e-4, abs=1e-12)
            if key not in case.used:
                assert used == value, "a value every layer takes is kept exactly"
    changed = {item.target_path for item in report.derived}
    assert len(changed) == len(report.derived)
    assert config.model_dump(mode="json") == before, "the user's file is not changed"


def test_an_omitted_layer_value_is_reported_as_the_one_the_run_uses() -> None:
    """The omitted-value notice states the building value, not the schema default."""

    def notices(edits: dict[str, Any]) -> dict[str, Any]:
        report = supy.validate_config(
            _edited(edits), mode="public", forcing="off", science_fixes="suggest"
        )
        return {
            i.yaml_path.rpartition(".")[2]: (i.suggested_value, i.message)
            for i in report.issues
            if i.rule_id == "default_applied" and ".vertical_layers." in i.yaml_path
        }

    for field, (default, building) in {_LIMIT: (10.0, 0.25), _WET: (0.5, 0.6)}.items():
        value, message = notices({})[field]
        assert value == pytest.approx(default) and "default value" in message
        value, message = notices(_ACTIVE)[field]
        assert value == pytest.approx(building) and "default value" not in message


def test_the_settled_configuration_is_settled() -> None:
    """Settling a second time reports nothing and changes nothing."""
    config = SUEWSConfig.from_dict(
        _edited({**_ACTIVE, **_layers(_WET, 0.6, 0.6, 0.6, 5.0, 5.0, 5.0)})
    )
    resolved, first = resolve_for_export(config)
    again, second = resolve_for_export(resolved)

    assert {item.target_path for item in first.derived} > {_bldgs(_WET)}
    assert second.derived == ()
    assert again.model_dump(mode="json") == resolved.model_dump(mode="json")


def test_each_derived_value_names_its_sources() -> None:
    """The record says what was replaced, by what, and whether the user wrote it."""
    config = SUEWSConfig.from_dict(
        _edited({**_ACTIVE, **_layers(_WET, 2.0, 2.0, 2.0, None, None, None)})
    )
    _, report = resolve_for_export(config)
    derived = {item.target_path: item for item in report.derived}

    wall = derived["sites[0].properties.vertical_layers.walls[1].wet_threshold"]
    assert wall.source_paths == (_bldgs(_WET),)
    assert (wall.previous_value, wall.resolved_value) == (0.5, 0.6)
    assert not wall.was_user_set
    building = derived[_bldgs(_WET)]
    assert len(building.source_paths) == 6
    assert building.previous_value == pytest.approx(0.6)
    assert building.was_user_set


@pytest.mark.parametrize("field", [_LIMIT, _WET])
@pytest.mark.parametrize("kind", ["bldgs", *_KINDS])
def test_water_reads_each_source_that_changes_a_value(kind: str, field: str) -> None:
    """A building supplies an omitted roof value. A given layer alters the mean."""
    if kind == "bldgs":
        source, target = _bldgs(field), f"{_ROOF}.{field}"
    else:
        source = f"sites[0].properties.vertical_layers.{kind}[0].{field}"
        target = _bldgs(field)

    def derived(value: float) -> float:
        config = SUEWSConfig.from_dict(_edited({**_ACTIVE, source: {"value": value}}))
        _, report = resolve_for_export(config)
        item = next(d for d in report.derived if d.target_path == target)
        assert source in item.source_paths
        return item.resolved_value

    assert derived(2.0) > derived(1.0)
    assert source.replace("[0]", ".*") in BUILDING_FACET_WATER.reads


def test_a_layer_without_area_has_no_weight_and_is_filled() -> None:
    """Take the areas of the kernel: a covered roof and a flat layer weigh nothing."""
    fractions = "sites[0].properties.vertical_layers.building_frac"
    config = SUEWSConfig.from_dict(
        _edited({
            **_ACTIVE,
            fractions: {"value": [0.38, 0.38, 0.0]},
            **_layers(_WET, 50.0, 2.0, None, 2.0, 2.0, 50.0),
        })
    )
    resolved, _ = resolve_for_export(config)
    building, layers = _used(resolved, 0, _WET)
    assert layers == [50.0, 2.0, 0.6, 2.0, 2.0, 50.0]
    assert building == pytest.approx(2.0)


def test_a_state_table_holds_final_values() -> None:
    """A state table is not settled again when it is loaded (gh#2930)."""
    config = SUEWSConfig.from_dict(
        _edited({**_ACTIVE, **_layers(_WET, 2.0, 2.0, 2.0, None, None, None)})
    )
    table = config.to_df_state()
    assert table["wetthresh_wall", "(1,)"].item() == pytest.approx(0.6)
    assert table["wetthresh_surf", "(1,)"].item() == pytest.approx(1.0737, rel=1e-4)

    resolved, report = resolve_for_export(SUEWSConfig.from_df_state(table))
    assert report.status == "already_resolved"
    assert _used(resolved, 0, _WET)[1] == [2.0, 2.0, 2.0, 0.6, 0.6, 0.6]


@pytest.mark.parametrize(
    "case",
    [c for c in _CASES + _COUNTER_EXAMPLES if "C10" not in c.name],
    ids=lambda c: c.name,
)
def test_a_saved_file_settles_as_the_original(case: Case, tmp_path: Path) -> None:
    """Saving writes no schema default that would count as given on reload."""
    config = SUEWSConfig.from_dict(_edited(case.edits, case.remove))
    path = tmp_path / "saved.yml"
    config.to_yaml(str(path))
    reloaded = SUEWSConfig.from_yaml(str(path))

    for site in range(len(config.sites)):
        for field in _BUILDING:
            assert _used(reloaded, site, field) == _used(config, site, field)
            assert _used(resolve_for_export(reloaded)[0], site, field) == _used(
                resolve_for_export(config)[0], site, field
            )


@pytest.mark.parametrize(
    ("edits", "match"),
    [
        ({f"{_ROOF}.{_WET}": {"value": None}}, "null is not accepted"),
        # C16: three layers of values with nlayer 2.
        (
            {"sites[0].properties.vertical_layers.nlayer": {"value": 2}},
            r"must be nlayer\+1",
        ),
    ],
    ids=["null", "C16-more-values-than-layers"],
)
def test_what_the_loader_refuses(edits: dict[str, Any], match: str) -> None:
    """These never reach the rule: a layer is left to the building by omission."""
    with pytest.raises(ValueError, match=match):
        SUEWSConfig.from_dict(_edited({**_ACTIVE, **edits}))


def test_the_sample_has_no_layer_placeholders() -> None:
    """The sample leaves both properties to the building and has dry layer soil."""
    site = _sample()["sites"][0]
    for kind in _KINDS:
        for layer in site["properties"]["vertical_layers"][kind]:
            assert not _BUILDING.keys() & layer.keys()
            assert layer["soil_store_capacity"]["value"] == pytest.approx(0.0)
        for state in site["initial_states"][kind]:
            assert state["soilstore"]["value"] == pytest.approx(0.0)
