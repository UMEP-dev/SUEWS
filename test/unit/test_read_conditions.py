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
``SUEWSConfig(**mapping)``; a model is never edited after construction. Most
values come from the compiled graph itself:

- for each set of switches one compiled condition names together, every
  combination of their values (model switches take each value of their enum
  or both booleans);
- for site data a condition names (land-cover fractions, irrigation day
  flags), each such path set in turn to each threshold the declarations
  compare it with, just below and just above it, on top of each combination
  of the model switches in that condition, starting once from the sample and
  once from zero for every data path of that condition.

Because a declaration that loses a dependency would also drop it from those
settings, witnesses written from the sample's data, not from the
declarations, are added: each land-cover fraction alone, each ordered pair
of surfaces (0.99 and 0.01), each irrigation day alone, and one setting at
the variable-RSL bound with several non-zero fractions, each under the
sample switches and under variable RSL with modelled water use.

A combination the constructor refuses is recorded, not forced: the parity is
checked on valid configurations only. An unreadable or missing switch (where
the engine fails open) is a later step.

What is compared: for every field the engine asks about in every accepted
setting, whether the compiled graph says it is read equals the engine's
answer; and below every field the engine skips, and every model its guard
skips whole, the graph says unread (False) at every depth.

Sensitivity is shown, not argued: every declaration is changed in each small
way (drop an alternative or a test, flip a test, drop a value, move a bound
by one step, drop a term of a sum) and each change must contradict a
recorded engine answer; the few that no valid configuration can tell apart
are listed with their reason.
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
from supy.data_model.core.read_when import (
    NON_WATER_SURFACES,
    f32,
    gt,
    is_in,
    not_in,
    read_when,
)
from supy.data_model.core.type import RefValue
from supy.data_model.validation import engine
import supy.data_model.validation.read_conditions as rc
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


# Witnesses written from the sample's data, not from the declarations. If a
# declaration loses a dependency, the generated settings above stop varying
# it; these still vary every land-cover fraction and every irrigation day on
# its own, under the sample switches and under the switches that make those
# values matter (variable RSL, modelled water use). One more sits at the RSL
# bound with several non-zero fractions: the engine adds them from left to
# right, so a tree fraction of half a float64 ulp at the bound is lost.
_HALF_ULP_AT_RSL_BOUND = 2.0**-57


def _witnesses(baseline: dict) -> list[tuple[tuple, ...]]:
    properties = baseline["sites"][0]["properties"]
    surfaces = [s for s in properties["land_cover"] if s != "ref"]
    days = [d for d in properties["irrigation"]["daywat"] if d != "ref"]
    sfr = "sites.*.properties.land_cover.{}.sfr".format
    day = "sites.*.properties.irrigation.daywat.{}".format
    data = [
        {sfr(s): float(s == chosen) for s in surfaces} for chosen in [None, *surfaces]
    ]
    # Every ordered pair of surfaces, one nearly whole and one a sliver.
    data += [
        {sfr(s): {big: 0.99, small: 0.01}.get(s, 0.0) for s in surfaces}
        for big in surfaces
        for small in surfaces
        if big != small
    ]
    data += [{day(d): float(d == chosen) for d in days} for chosen in [None, *days]]
    bound = f32(0.1)
    data.append({
        **{sfr(s): 0.0 for s in surfaces},
        sfr("bldgs"): bound,
        sfr("evetr"): _HALF_ULP_AT_RSL_BOUND,
        sfr("dectr"): _HALF_ULP_AT_RSL_BOUND,
        sfr("grass"): 1.0 - bound - 2 * _HALF_ULP_AT_RSL_BOUND,
    })
    contexts = [
        {},
        {
            "model.physics.roughness_sublayer": rc.resolve_scalar_name(
                "roughness_sublayer", "variable"
            ),
            "model.physics.water_use": rc.resolve_scalar_name("water_use", "modelled"),
        },
    ]
    return sorted(
        {
            tuple(sorted({**context, **values}.items()))
            for context in contexts
            for values in data
        },
        key=repr,
    )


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
        # pattern -> [(config, concrete path, engine says read)], for the sweep
        "answers": {},
    }
    recorder = _Recorder()
    with pytest.MonkeyPatch.context() as patcher:
        recorder.install(patcher)
        for edits in _settings(graph) + _witnesses(baseline):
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
        result["answers"].setdefault(rc.pattern_of(path), []).append((
            config,
            _dotted(path),
            not inactive,
        ))
        if compiled is not (not inactive):
            result["mismatches"].append((edits, path, not inactive, compiled))
    # Below a field the engine skips, or a model its guard skips whole, the
    # engine reads nothing: the graph must say unread (False, not None) for
    # every position at any depth below it.
    stops = [p for p, inactive in recorder.field.items() if inactive]
    stops += [p for p, inactive in recorder.guard.items() if inactive and p]
    for stop in stops:
        for concrete in _descendants(graph, _dotted(stop)):
            compiled = graph.is_read(config, concrete)
            if compiled is not False:
                result["mismatches"].append((
                    edits,
                    concrete,
                    f"unread (below {stop})",
                    compiled,
                ))


_DESCENDANT_PATTERNS: dict[str, list[str]] = {}


def _descendants(graph: rc.ActivationGraph, stop: str) -> list[str]:
    """Every position below the concrete path *stop*, as a concrete path.

    Leading segments are bound to *stop*; a list index further down becomes
    0, which a condition never reads (conditions bind only the site index).
    """
    pattern = rc.pattern_of(stop)
    if pattern not in _DESCENDANT_PATTERNS:
        _DESCENDANT_PATTERNS[pattern] = [
            p for p in graph.nodes if p.startswith(pattern + ".")
        ]
    head = stop.split(".")
    return [
        ".".join(
            head + ["0" if seg == "*" else seg for seg in p.split(".")[len(head) :]]
        )
        for p in _DESCENDANT_PATTERNS[pattern]
    ]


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


def test_a_sum_is_added_left_to_right_as_the_engine_adds():
    """At a bound, compensated summation and left-to-right addition differ."""

    class Root(BaseModel):
        a: float = 0.0
        b: float = 0.0
        c: float = 0.0
        x: float = Field(
            default=0.0,
            json_schema_extra={"read_when": read_when(gt(["a", "b", "c"], f32(0.1)))},
        )

    tiny = _HALF_ULP_AT_RSL_BOUND
    root = Root(a=f32(0.1), b=tiny, c=tiny)
    assert (root.a + root.b + root.c > f32(0.1)) is False  # the engine's arithmetic
    assert _compile(Root).is_read(root, "x") is False


def test_a_switch_value_outside_its_domain_gives_no_answer():
    class Physics(BaseModel):
        storage_heat: int | StorageHeatMethod = StorageHeatMethod.EHC
        enabled: bool | int = True

    class Root(BaseModel):
        physics: Physics = Physics()
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": read_when(not_in("physics.storage_heat", "observed"))
            },
        )
        y: float = Field(
            default=0.0,
            json_schema_extra={"read_when": read_when(is_in("physics.enabled", True))},
        )

    graph = _compile(Root)
    assert graph.is_read(Root(), "x") is True
    assert graph.is_read({"physics": {"storage_heat": 999}}, "x") is None
    assert graph.is_read({"physics": {"enabled": 1}}, "y") is None


def test_a_redefined_field_must_repeat_its_base_declaration():
    """The exported schema has no class hierarchy, so each field carries its own."""

    class Base(BaseModel):
        on: bool = True
        x: float = Field(
            default=0.0, json_schema_extra={"read_when": read_when(is_in("on", True))}
        )

    class Child(Base):
        x: float = Field(default=1.0)

    with pytest.raises(ReadConditionError, match=r"Child\.x: redefines"):
        _compile(Child)


def test_every_redefined_waterdist_carries_its_condition_in_the_exported_schema():
    schema = SUEWSConfig.model_json_schema()
    carriers = {
        name: d["properties"]["waterdist"]
        for name, d in schema["$defs"].items()
        if "waterdist" in d.get("properties", {})
    }
    assert len(carriers) >= 4
    missing = sorted(n for n, prop in carriers.items() if "read_when" not in prop)
    assert not missing, f"waterdist without read_when in the exported schema: {missing}"


# --- sensitivity, shown mechanically ------------------------------------


def _mutants(raw: tuple) -> list[tuple[str, tuple]]:
    """Small changes to one parsed declaration, each named."""
    out: list[tuple[str, tuple]] = []

    def with_conj(i: int, conj: tuple | None) -> tuple:
        rest = list(raw)
        if conj is None:
            del rest[i]
        else:
            rest[i] = conj
        return tuple(rest)

    flip = {"in": "not_in", "not_in": "in", "gt": "lt", "lt": "gt"}
    for i, conj in enumerate(raw):
        if len(raw) > 1:
            out.append((f"drop alternative {i}", with_conj(i, None)))
        for j, (paths, op, operand) in enumerate(conj):
            others = conj[:j] + conj[j + 1 :]
            out.append((f"drop test {i}.{j}", with_conj(i, others)))
            out.append((
                f"{op} -> {flip[op]} {i}.{j}",
                with_conj(i, (*others, (paths, flip[op], operand))),
            ))
            if op in {"in", "not_in"} and len(operand) > 1:
                for value in operand:
                    fewer = [v for v in operand if v != value]
                    out.append((
                        f"{op} without {value!r} {i}.{j}",
                        with_conj(i, (*others, (paths, op, fewer))),
                    ))
            if op in {"gt", "lt"}:
                moved = operand + _STEP if op == "gt" else operand - _STEP
                out.append((
                    f"{op} {operand:g} -> {moved:g} {i}.{j}",
                    with_conj(i, (*others, (paths, op, moved))),
                ))
                if len(paths) > 1:
                    for path in paths:
                        shorter = tuple(p for p in paths if p != path)
                        out.append((
                            f"sum without {path} {i}.{j}",
                            with_conj(i, (*others, (shorter, op, operand))),
                        ))
    return out


def _declaration_sites(graph: rc.ActivationGraph):
    """Yield (site name, raw declaration, [(node, parent condition, extra)])."""
    sites: dict[tuple, list] = {}
    for path, node in graph.nodes.items():
        decl = rc.compile_class(node.owner)
        own = node.name in decl.fields
        raw = decl.fields[node.name] if own else decl.default
        if raw is None or raw == ((),):
            continue
        owner_path = path.rsplit(".", 1)[0] if "." in path else ""
        parent_key = owner_path[:-2] if owner_path.endswith(".*") else owner_path
        parent = graph.nodes[parent_key].condition if parent_key else rc.ALWAYS
        extra = rc.ALWAYS
        if parent_key:
            p_node = graph.nodes[parent_key]
            override = (
                rc
                .compile_class(p_node.owner)
                .child_overrides.get(p_node.name, {})
                .get(node.name)
            )
            if override is not None:
                extra = rc._resolve(SUEWSConfig, override, owner_path, path)
        site = (node.owner.__name__, node.name if own else "(class default)")
        sites.setdefault((site, repr(raw)), (raw, []))[1].append((
            node,
            owner_path,
            parent,
            extra,
        ))
    for (site, _), (raw, uses) in sites.items():
        yield ".".join(site), raw, uses


# Mutants no valid configuration can tell apart, with the reason. Each is
# still a change to the declaration, so the list is checked both ways.
_EQUIVALENT_MUTANTS = {
    # STEBBS storage heat is accepted only with stebbs.enabled, which the
    # first alternative already reads.
    "SiteProperties.stebbs: in without 'stebbs' 2.0": "stebbs storage heat needs stebbs.enabled",
    # The block above (site stebbs) already requires implicit EHC in this
    # alternative, so dropping the coupling test changes nothing.
    "StebbsProperties.temperature_air_indoor_initial: drop test 1.1": "repeated by the block",
    "StebbsProperties.temperature_air_month_mean_diffmax: drop test 1.1": "repeated by the block",
}


def test_every_small_change_to_a_declaration_is_caught(evaluation):
    """Each mutant of each declaration disagrees with the engine somewhere.

    Instead of arguing that the parity test is sensitive, change each
    declaration in every small way (drop an alternative or a test, flip a
    test, drop a value, move a bound by one step, drop a term of a sum),
    recompute the field's condition, and require at least one recorded
    engine answer it contradicts.
    """
    graph = compile_activation_graph()
    answers = evaluation["answers"]
    survivors = []
    total = 0
    for site, raw, uses in _declaration_sites(graph):
        for label, mutant in _mutants(raw):
            total += 1
            killed = False
            for node, owner_path, parent, extra in uses:
                own = rc._resolve(SUEWSConfig, mutant, owner_path, site)
                condition = rc._and(rc._and(parent, own), extra)
                for config, concrete, engine_read in answers.get(node.path, ()):
                    if (
                        rc._evaluate(condition, config, concrete.split("."))
                        is not engine_read
                    ):
                        killed = True
                        break
                if killed:
                    break
            if not killed:
                survivors.append(f"{site}: {label}")
    assert total > 100
    unexplained = sorted(set(survivors) - set(_EQUIVALENT_MUTANTS))
    stale = sorted(set(_EQUIVALENT_MUTANTS) - set(survivors))
    assert not stale, f"listed as equivalent but now caught, remove: {stale}"
    assert not unexplained, (
        f"{len(unexplained)} of {total} mutants not caught:\n" + "\n".join(unexplained)
    )
