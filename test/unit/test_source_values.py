"""The source reader gives each read-condition source the state the model gives it.

``supy.data_model.validation.source_values`` reads each source a read
condition depends on (and each site's ``nlayer``) as omitted, accepted or
refused. This test builds ``SUEWSConfig`` from the sample with one source
written in each spelling of a corpus, bare and as ``{value: ...}``, in a
setting where the model reads that source, and compares:

- the model builds: the reader gives the value the built model holds;
- the model refuses the value at the source's own block (a field error at or
  under that block, or a block check naming it): the reader gives ``REFUSED``;
- the block takes the value and a rule of the catalogue then refuses it by
  name (``daylight_control: 2``): the reader gives the value as written.

A refusal elsewhere (a check that combines the value with other fields, such
as layer heights that no longer match ``nlayer``) says nothing about how the
value is read; such cases are counted and kept below a bound, and every
source must have at least one accepted and one refused spelling compared.
"""

from __future__ import annotations

import copy
from enum import Enum
import math

from pydantic import ValidationError
import pytest

from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.core.type import RefValue
from supy.data_model.validation.read_conditions import compile_activation_graph
from supy.data_model.validation.source_values import (
    NLAYER,
    REFUSED,
    read_source,
    source_view,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SOURCES = sorted(compile_activation_graph().sources | {NLAYER})

# Settings tried in turn until one has the model read the source: the sample;
# water use modelled (irrigation days); SPARTACUS with EHC (layer counts);
# STEBBS with a parameterised capacitance, windows and shading (its options).
_CONTEXTS = (
    (),
    (("model.physics.water_use", 0),),
    (("model.physics.net_radiation", 1003), ("model.physics.storage_heat", 5)),
    (
        ("model.physics.stebbs.enabled", True),
        ("model.physics.stebbs.capacitance", "parameterise"),
        ("sites.*.properties.stebbs.internal_shading", 2),
        ("sites.*.properties.stebbs.daylight_control", 1),
        ("sites.*.properties.building_archetype.ratio_window_to_wall", 0.4),
    ),
)

_CORPUS = (
    True, False, 0, 1, 2, 5, -1, 0.0, 0.5, 1.0, math.nan,
    "0", "1", "2", "0.0", "true", "abc", None,
)  # fmt: skip

# Most refusals of a value combine it with nothing; allow a few that do.
_MAX_OTHER = len(_CORPUS) // 2


@pytest.fixture(scope="module")
def sample() -> dict:
    path = trv_supy_module / "sample_data" / "sample_config.yml"
    mapping = safe_load_yaml(path.read_text(encoding="utf-8"))
    flatten_physics_in_config(mapping)
    return mapping


def _set(mapping: dict, pattern: str, value) -> None:
    node = mapping
    *head, last = pattern.replace("*", "0").split(".")
    for seg in head:
        node = node[int(seg)] if isinstance(node, list) else node.setdefault(seg, {})
    node[last] = value


def _held(config, pattern: str):
    value = config
    for seg in pattern.replace("*", "0").split("."):
        value = value[int(seg)] if isinstance(value, list) else getattr(value, seg)
    return _plain(value)


def _plain(value):
    if isinstance(value, RefValue):
        value = value.value
    return value.value if isinstance(value, Enum) else value


def _same(a, b) -> bool:
    if isinstance(a, float) and isinstance(b, float) and math.isnan(a):
        return math.isnan(b)
    return type(a) is type(b) and a == b


def _as_written(value, raw) -> bool:
    if value is None or raw is None:
        return value is raw
    return _same(float(value), float(raw))


def _setting(sample: dict, pattern: str) -> dict:
    """Return the first setting in which the model reads *pattern*."""
    if pattern == NLAYER:
        return _one_layer(sample)
    graph = compile_activation_graph()
    for context in _CONTEXTS:
        mapping = copy.deepcopy(sample)
        for path, value in context:
            _set(mapping, path, value)
        if (
            graph.is_read(SUEWSConfig(**mapping), pattern.replace("*", "0"))
            is not False
        ):
            return mapping
    raise AssertionError(f"no setting reads {pattern}")


def _one_layer(sample: dict) -> dict:
    """SPARTACUS with EHC on one layer, so ``nlayer`` 1 matches every list.

    The layer count is no read-condition source: it bounds the layer lists,
    which are read here.
    """
    mapping = copy.deepcopy(sample)
    for path, value in _CONTEXTS[2]:
        _set(mapping, path, value)
    site = mapping["sites"][0]
    layers = site["properties"]["vertical_layers"]
    for key, value in layers.items():
        if isinstance(value, dict) and isinstance(value.get("value"), list):
            top = value["value"][-1]
            value["value"] = (
                [value["value"][0], top] if key == "height" else value["value"][:1]
            )
        elif isinstance(value, list):
            layers[key] = value[:1]
    for facet in ("roofs", "walls"):
        site["initial_states"][facet] = site["initial_states"][facet][:1]
    return mapping


def _model_verdict(mapping: dict, pattern: str):
    """Return ("held", value), ("refused", None), ("rule", None) or ("other", reason)."""
    try:
        config = SUEWSConfig(**mapping)
    except ValidationError as exc:
        block = pattern.replace("*", "0").rsplit(".", 1)[0]
        block_tail = ".".join(pattern.split(".")[-3:-1])
        for error in exc.errors():
            loc = ".".join(str(part) for part in error["loc"])
            if loc.startswith(block) or (not loc and block_tail in error["msg"]):
                return "refused", None
            if not loc and f" {pattern.rsplit('.', 1)[1]} " in error["msg"]:
                return "rule", None
        return "other", str(exc).splitlines()[1:3]
    return "held", _held(config, pattern)


@pytest.mark.parametrize("pattern", _SOURCES)
def test_reader_gives_the_state_the_model_gives(sample, pattern):
    base = _setting(sample, pattern)
    counts = {"held": 0, "refused": 0, "rule": 0, "other": 0}
    disagree, other = [], []
    for raw in _CORPUS:
        for written in (raw, {"value": raw}):
            mapping = copy.deepcopy(base)
            _set(mapping, pattern, written)
            verdict, model_value = _model_verdict(mapping, pattern)
            counts[verdict] += 1
            reader = read_source(pattern, written)
            if verdict == "other":
                other.append((written, model_value))
            elif verdict == "refused":
                if reader is not REFUSED:
                    disagree.append((written, "model refuses", reader))
            elif verdict == "rule":
                if reader is REFUSED or not _as_written(_plain(reader), raw):
                    disagree.append((written, "a rule refuses", reader))
            elif reader is REFUSED or not _same(_plain(reader), model_value):
                disagree.append((written, model_value, reader))
    assert not disagree, disagree
    assert counts["held"] and counts["refused"], counts
    assert counts["other"] <= _MAX_OTHER, other


def test_source_reference_is_part_of_the_cached_verdict():
    raw = {"value": 3, "ref": {"desc": "survey"}}
    assert read_source(NLAYER, raw) == 3
    raw["ref"]["unknown"] = "field"
    assert read_source(NLAYER, raw) is REFUSED
    del raw["ref"]["unknown"]
    assert read_source(NLAYER, raw) == 3


def test_omitted_source_takes_the_model_default(sample):
    """Omitted sources read as the default the built model holds."""
    mapping = copy.deepcopy(sample)
    physics = mapping["model"]["physics"]
    del physics["snow_use"]
    del physics["stebbs"]
    del mapping["sites"][0]["properties"]["vertical_layers"]["nlayer"]

    view = source_view(mapping)
    config = SUEWSConfig(**mapping)

    for pattern in ("model.physics.snow_use", "model.physics.stebbs.enabled", NLAYER):
        node = view
        for seg in pattern.replace("*", "0").split("."):
            node = node[int(seg)] if isinstance(node, list) else node[seg]
        assert _same(_plain(node), _held(config, pattern)), pattern


def test_view_leaves_the_document_and_unread_blocks_alone(sample):
    """The view copies what it changes and leaves a block written as a scalar."""
    mapping = copy.deepcopy(sample)
    mapping["model"]["physics"]["stebbs"] = {"value": 99}
    before = copy.deepcopy(mapping)

    view = source_view(mapping)

    assert mapping == before
    assert view["model"]["physics"]["stebbs"] == {"value": 99}
    assert "sites" in view and isinstance(view["sites"], list)
