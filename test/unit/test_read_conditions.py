"""Hold the read conditions declared on the schema equal to the engine (gh#2672).

The ``read_when`` declarations on the data-model classes are compiled into the
activation graph by ``validation/read_conditions.py``. At this step the
validator does not use the graph; the engine keeps its own predicates
(``engine._is_live_model_field_inactive`` and
``engine._is_live_model_entirely_inactive``). This module checks that the two
give the same answer, so that a later step can replace the predicates by the
graph.

How the engine is traced. Its walker (``engine._validate_live_model_shapes``)
runs unchanged on each constructed model; record-only spies wrap the walker
(to learn the path of each model) and the two predicates (to record each
answer), call the original and return its answer unchanged. They are installed
only while the settings are evaluated. The technique is the one the
activation-parity guard of gh#2662 uses. Spying on private validator
functions departs from the monkeypatch ban in ``tests/patterns.md``; it is a
recorded maintainer exception for the two transitional parity tests, stated
under "Recorded decision" in the pull request that adds this module, and lasts
until the engine and Phase A read the schema declarations, when this module is
removed.

The settings. Every setting is the bundled sample (with a soil observation
layer added, which observed soil moisture requires and modelled soil moisture
ignores) with some values changed in the mapping, built through
``SUEWSConfig(**mapping)``; a model is never edited after construction. The
values come from the compiled graph itself:

- for each set of switches one compiled condition names together, every
  combination of their values (model switches take each value of their enum
  or both booleans);
- for site data a condition names (land-cover fractions, irrigation day
  flags), each such path set in turn to each threshold the declarations
  compare it with, just below and just above it, on top of each combination
  of the model switches in that condition, starting once from the sample and
  once from zero for every data path of that condition.

A combination the constructor refuses is recorded, not forced: the parity is
checked on valid configurations only. An unreadable or missing switch (where
the engine fails open) is a later step.

What is compared: for every field the engine asks about in every accepted
setting, whether the compiled graph says it is read equals the engine's
answer; and where the engine's whole-model guard stops a descent, the graph
says nothing inside is read. A changed declaration or a changed engine branch
makes the test fail.
"""

from copy import deepcopy
from enum import Enum
import itertools
import math
import re

from pydantic import BaseModel, ConfigDict, Field, ValidationError
import pytest

from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import StorageHeatMethod
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.core.read_when import NON_WATER_SURFACES, is_in, read_when
from supy.data_model.core.type import RefValue
from supy.data_model.validation import engine, read_conditions as rc
from supy.data_model.validation.read_conditions import (
    NEVER,
    ReadConditionError,
    compile_activation_graph,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_STEP = 0.05
_INDEX = re.compile(r"\[(\d+)\]")
# Test data, read only when soil_moisture is observed: a whole-store
# observation layer and a field capacity with capacity * depth >= the
# store capacity on every sample surface.
_OBSERVED_SOIL_FIELD_CAPACITY = 0.6
_MM_PER_M = 1000.0


# --- settings ------------------------------------------------------------


def _baseline() -> dict:
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    mapping = safe_load_yaml(sample.read_text(encoding="utf-8"))
    flatten_physics_in_config(mapping)
    for site in mapping["sites"]:
        properties = site["properties"]
        land_cover = properties["land_cover"]
        depth = land_cover["paved"]["soil_depth"]
        depth_mm = depth["value"] if isinstance(depth, dict) else depth
        properties["soil_observation"] = {"layer_depth": depth_mm / _MM_PER_M}
        for surface in NON_WATER_SURFACES:
            land_cover[surface]["soil_field_capacity"] = _OBSERVED_SOIL_FIELD_CAPACITY
    return mapping


def _leaf_kind(path: str) -> tuple[str, type[Enum] | None]:
    return rc._leaf_kind(rc._schema_leaf(SUEWSConfig, path))


def _is_data(path: str) -> bool:
    return _leaf_kind(path)[0] == "number"


def _switch_domain(path: str) -> list:
    kind, enum_cls = _leaf_kind(path)
    if kind == "bool":
        return [False, True]
    return [member.value for member in enum_cls]


def _data_values(conditions: list[rc.Condition]) -> dict[str, list[float]]:
    """Each data path's test values in *conditions*: thresholds, just below, just above."""
    values: dict[str, set[float]] = {}
    atoms = (atom for condition in conditions for conj in condition for atom in conj)
    for atom in atoms:
        for path in filter(_is_data, atom.paths):
            found = values.setdefault(path, {0.0})
            if atom.op in {"gt", "lt"}:
                t = atom.operand
                found |= {t, t + _STEP} | ({t - _STEP} if t >= _STEP else set())
            else:
                found |= set(atom.operand)
    return {path: sorted(v) for path, v in values.items()}


def _set(mapping: dict, path: str, value) -> None:
    """Write *value* at *path* (``*`` = every site) the way the mapping holds it."""
    segments = path.split(".")
    targets = [mapping]
    for seg in segments[:-1]:
        nxt = []
        for target in targets:
            if seg == "*":
                nxt.extend(target)
            else:
                nxt.append(target.setdefault(seg, {}))
        targets = nxt
    leaf = segments[-1]
    for target in targets:
        current = target.get(leaf)
        if isinstance(current, dict):
            current["value"] = value
        elif isinstance(value, bool) or isinstance(current, (int, float)):
            target[leaf] = value  # booleans and plain numbers (day flags) stay plain
        else:
            target[leaf] = {"value": value}


def _condition_groups(
    graph: rc.ActivationGraph,
) -> dict[tuple[frozenset, frozenset], list[rc.Condition]]:
    """Compiled conditions keyed by the (model switches, data paths) they name."""
    groups: dict[tuple[frozenset, frozenset], list[rc.Condition]] = {}
    for condition in graph.gated.values():
        paths = {p for conj in condition for atom in conj for p in atom.paths}
        data = frozenset(p for p in paths if _is_data(p))
        groups.setdefault((frozenset(paths - data), data), []).append(condition)
    return groups


# A switch value the constructor accepts only together with other switch
# values, as its refusal message says: STEBBS storage heat needs SPARTACUS
# radiation and the STEBBS toggle; STEBBS emissions need STEBBS storage heat.
# Such a value is evaluated once more with exactly those companions, where the
# setting does not already fix them. It is still built by the constructor.
_STEBBS_STORAGE = {
    "model.physics.net_radiation": 1003,  # ldown_ss_air
    "model.physics.stebbs.enabled": True,
}
_COMPANIONS: dict[tuple[str, object], dict[str, object]] = {
    ("model.physics.storage_heat", 7): _STEBBS_STORAGE,  # stebbs
    ("model.physics.emissions", 7): {  # stebbs
        "model.physics.storage_heat": 7,
        **_STEBBS_STORAGE,
    },
}
# Values the constructor refuses whatever the other switches are.
_UNAVAILABLE = {
    "model.physics.storage_heat": [4],  # estm
    "model.physics.roughness_length_momentum": [5],  # alternative
}


def _with_companions(edits: dict) -> dict | None:
    extra: dict = {}
    for key, companions in _COMPANIONS.items():
        if edits.get(key[0]) == key[1]:
            extra.update({p: v for p, v in companions.items() if p not in edits})
    return {**edits, **extra} if extra else None


def _settings(graph: rc.ActivationGraph) -> list[tuple[tuple, ...]]:
    """Every setting as a sorted tuple of (path, value) edits to the baseline."""
    out: set[tuple] = set()
    for (switches, data), conditions in _condition_groups(graph).items():
        data_values = _data_values(conditions)
        ordered = sorted(switches)
        for combo in itertools.product(*(_switch_domain(p) for p in ordered)):
            edits = dict(zip(ordered, combo))
            out.add(tuple(sorted(edits.items())))
            companion = _with_companions(edits)
            if companion is not None:
                out.add(tuple(sorted(companion.items())))
            for start in ("sample", "zero"):
                base = dict(edits)
                if start == "zero":
                    base.update(dict.fromkeys(data, 0.0))
                for path in sorted(data):
                    for value in data_values[path]:
                        out.add(tuple(sorted({**base, path: value}.items())))
    return sorted(out, key=repr)


# --- tracing the engine --------------------------------------------------


class _Recorder:
    """Record-only spies on the engine walker and its two predicates."""

    def __init__(self) -> None:
        self._stack: list[tuple[object, str]] = []
        self.field: dict[str, bool] = {}
        self.guard: dict[str, bool] = {}
        self._walk = engine._validate_live_model_shapes
        self._field = engine._is_live_model_field_inactive
        self._guard = engine._is_live_model_entirely_inactive

    def walk(self, model_obj, *, ref_value_cls, path=""):
        self._stack.append((model_obj, path))
        try:
            return self._walk(model_obj, ref_value_cls=ref_value_cls, path=path)
        finally:
            self._stack.pop()

    def _path(self, model_obj) -> str:
        owner, path = self._stack[-1]
        assert owner is model_obj, "engine predicate called outside its walker frame"
        return path

    def on_field(self, model_obj, field_name):
        answer = self._field(model_obj, field_name)
        path = self._path(model_obj)
        self.field[f"{path}.{field_name}" if path else field_name] = answer
        return answer

    def on_guard(self, model_obj):
        answer = self._guard(model_obj)
        self.guard[self._path(model_obj)] = answer
        return answer

    def install(self, patcher: pytest.MonkeyPatch) -> None:
        patcher.setattr(engine, "_validate_live_model_shapes", self.walk)
        patcher.setattr(engine, "_is_live_model_field_inactive", self.on_field)
        patcher.setattr(engine, "_is_live_model_entirely_inactive", self.on_guard)


def _dotted(path: str) -> str:
    return _INDEX.sub(r".\1", path)


def evaluate() -> dict:
    """Trace the engine over every setting and compare with the compiled graph."""
    graph = compile_activation_graph()
    baseline = _baseline()
    result: dict = {
        "accepted": 0,
        "refused": [],
        "mismatches": [],
        "asked": {},  # pattern -> set of compiled answers seen
        "untraced": [],  # accepted settings where a spy recorded no call
    }
    recorder = _Recorder()
    with pytest.MonkeyPatch.context() as patcher:
        recorder.install(patcher)
        for edits in _settings(graph):
            mapping = deepcopy(baseline)
            for path, value in edits:
                _set(mapping, path, value)
            try:
                config = SUEWSConfig(**mapping)
            except ValidationError:
                result["refused"].append(edits)
                continue
            result["accepted"] += 1
            recorder.field, recorder.guard = {}, {}
            engine._validate_live_model_shapes(config, ref_value_cls=RefValue)
            if not recorder.field or not recorder.guard:
                result["untraced"].append(edits)
            _compare(graph, config, recorder, edits, result)
    return result


def _compare(graph, config, recorder: _Recorder, edits, result: dict) -> None:
    """Compare one setting's engine answers with the compiled graph."""
    for path, inactive in recorder.field.items():
        compiled = graph.is_read(config, path)
        result["asked"].setdefault(rc.pattern_of(path), set()).add(compiled)
        if compiled is not (not inactive):
            result["mismatches"].append((edits, path, not inactive, compiled))
    # Where the guard stops a descent, nothing directly inside may be read.
    for path, inactive in recorder.guard.items():
        if not inactive:
            continue
        prefix = _dotted(path) + "."
        for pattern in graph.nodes:
            concrete = _bind_prefix(pattern, prefix)
            if (
                concrete
                and concrete.count(".") == prefix.count(".")
                and graph.is_read(config, concrete)
            ):
                result["mismatches"].append((edits, concrete, "unread (guard)", True))


def _bind_prefix(pattern: str, prefix: str) -> str | None:
    """Return *pattern* with its leading part bound to the concrete *prefix*."""
    pat = pattern.split(".")
    pre = prefix.rstrip(".").split(".")
    if len(pat) <= len(pre):
        return None
    for p, c in zip(pat, pre):
        if p != c and not (p == "*" and c.isdigit()):
            return None
    return ".".join(pre + pat[len(pre) :])


@pytest.fixture(scope="module")
def evaluation() -> dict:
    return evaluate()


# --- parity --------------------------------------------------------------


def test_every_spy_recorded_calls_in_every_setting(evaluation):
    """Both engine predicates were called in each accepted setting.

    Without this, a predicate renamed or inlined in the engine would read as
    a setting with nothing to compare, and the parity test would pass.
    """
    assert evaluation["accepted"] > 0, "no setting was accepted by the constructor"
    assert not evaluation["untraced"], (
        "the spies recorded no field-predicate or recursion-guard call for "
        f"these settings: {evaluation['untraced'][:5]}"
    )


def test_compiled_graph_equals_engine(evaluation):
    """For every field the engine asks about, the graph gives the engine's answer."""
    mismatches = evaluation["mismatches"]
    assert evaluation["accepted"] > 0, "no setting was accepted by the constructor"
    shown = [
        f"{path}: engine says read={engine_read}, graph says {graph_read} under {dict(edits)}"
        for edits, path, engine_read, graph_read in mismatches[:20]
    ]
    assert not mismatches, (
        f"{len(mismatches)} disagreements between the read_when declarations and "
        "the engine predicates; first ones:\n" + "\n".join(shown)
    )


def test_every_declaration_is_exercised(evaluation):
    """Each declared field is asked about, and seen both read and unread."""
    graph = compile_activation_graph()
    declared = set()
    for path, node in graph.nodes.items():
        decl = rc.compile_class(node.owner)
        own = decl.fields.get(node.name, decl.default)
        # A field declaring "always" adds nothing of its own: its block is checked.
        if own is not None and own != ((),):
            declared.add(path)
    asked = evaluation["asked"]
    never_asked = sorted(p for p in declared if p not in asked)
    one_sided = sorted(
        p
        for p in declared
        if p in asked
        and graph.nodes[p].condition not in {NEVER, rc.ALWAYS}
        and asked[p] != {True, False}
    )
    assert not never_asked, (
        f"declared fields the engine never asked about: {never_asked}"
    )
    assert not one_sided, f"declared fields seen only read or only unread: {one_sided}"


def test_every_switch_value_is_accepted_somewhere(evaluation):
    """Every value of every switch in the graph is in a valid setting, bar the unavailable."""
    graph = compile_activation_graph()
    accepted: dict[str, set] = {}
    refused = {tuple(edits) for edits in evaluation["refused"]}
    for edits in _settings(graph):
        if edits in refused:
            continue
        for path, value in edits:
            accepted.setdefault(path, set()).add(value)
    missing = {
        path: sorted(set(_switch_domain(path)) - accepted.get(path, set()))
        for path in graph.sources
        if not _is_data(path)
    }
    missing = {p: v for p, v in missing.items() if v}
    assert missing == _UNAVAILABLE, (
        f"switch values never accepted by the constructor: {missing}"
    )


# --- the compiler --------------------------------------------------------


def test_graph_sources_and_gates_are_derived_from_the_schema():
    """The compiled sources are the switches the declarations name."""
    graph = compile_activation_graph()
    assert "model.physics.storage_heat" in graph.sources
    assert "model.physics.stebbs.enabled" in graph.sources
    assert "sites.*.properties.snow" in graph.edges["model.physics.snow_use"]
    assert graph.condition("sites[0].properties.narp_trans_site") == NEVER


def test_a_declaration_is_inherited_by_what_its_block_holds():
    graph = compile_activation_graph()
    block = graph.condition("sites.*.properties.snow")
    inner = graph.condition("sites.*.properties.snow.tau_cold_snow")
    assert block and inner == block


def _compile(root: type[BaseModel]) -> rc.ActivationGraph:
    return compile_activation_graph.__wrapped__(root)


def test_unknown_switch_is_refused_naming_the_field():
    class Root(BaseModel):
        x: float = Field(
            default=0.0,
            json_schema_extra={"read_when": read_when(is_in("model.nope", True))},
        )

    with pytest.raises(ReadConditionError, match=r"Root\.x: .*'model\.nope'"):
        _compile(Root)


def test_unknown_value_is_refused_naming_the_field():
    class Physics(BaseModel):
        storage_heat: int = 1

    class Model(BaseModel):
        physics: Physics = Physics()

    class Root(BaseModel):
        model: Model = Model()
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": read_when(is_in("model.physics.storage_heat", "ehc"))
            },
        )

    # storage_heat is an int here, not a switch with names: refused as such.
    with pytest.raises(ReadConditionError, match=r"Root\.x"):
        _compile(Root)

    class Physics2(BaseModel):
        storage_heat: StorageHeatMethod = StorageHeatMethod.EHC

    class Model2(BaseModel):
        physics: Physics2 = Physics2()

    class Root2(BaseModel):
        model: Model2 = Model2()
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": read_when(is_in("model.physics.storage_heat", "no_such"))
            },
        )

    with pytest.raises(ReadConditionError, match=r"Root2\.x: .*no_such"):
        _compile(Root2)


def test_cycle_among_gates_is_refused_naming_a_field():
    class Root(BaseModel):
        a: bool = Field(
            default=True, json_schema_extra={"read_when": read_when(is_in("b", True))}
        )
        b: bool = Field(
            default=True, json_schema_extra={"read_when": read_when(is_in("a", True))}
        )

    with pytest.raises(
        ReadConditionError, match=r"Root\.[ab]: read conditions form a cycle"
    ):
        _compile(Root)


def test_class_default_is_replaced_by_a_field_declaration():
    class Block(BaseModel):
        model_config = ConfigDict(
            json_schema_extra={"read_when": read_when(is_in("on", True))}
        )
        gated: float = 0.0
        free: float = Field(
            default=0.0, json_schema_extra={"read_when": {"any_of": [[]]}}
        )

    class Root(BaseModel):
        on: bool = False
        block: Block = Block()

    graph = _compile(Root)
    assert graph.is_read(Root(on=False), "block.gated") is False
    assert graph.is_read(Root(on=True), "block.gated") is True
    assert graph.is_read(Root(on=False), "block.free") is True


def test_unreadable_switch_gives_no_answer():
    class Root(BaseModel):
        on: bool | None = None
        x: float = Field(
            default=0.0, json_schema_extra={"read_when": read_when(is_in("on", True))}
        )

    assert _compile(Root).is_read(Root(), "x") is None


def test_sum_and_bounds_are_compared_as_declared():
    graph = compile_activation_graph()
    cond = graph.condition("sites.*.properties.n_buildings")
    sums = [a for conj in cond for a in conj if len(a.paths) > 1]
    assert sums and sums[0].op == "gt"
    assert math.isclose(sums[0].operand, 0.1, rel_tol=1e-6)
