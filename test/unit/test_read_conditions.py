"""Compare the read conditions declared on the schema with the engine (gh#2672).

The ``read_when`` declarations on the data-model classes are compiled into the
activation graph by ``validation/read_conditions.py``. At this step the
validator does not use the graph; the engine keeps its own predicates
(``engine._is_live_model_field_inactive`` and
``engine._is_live_model_entirely_inactive``). The declarations state what the
running model reads, and the engine's predicates were written for validation,
so the two agree except where the model source reads less than the engine
assumes. This module checks that they give the same answer everywhere else,
and that each such place is listed with the source that decides it
(``_SOURCE_DIFFERENCES``), so that a later step can replace the predicates by
the graph.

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
``SUEWSConfig(**mapping)``; a model is never edited after construction. A
combination the constructor refuses is recorded, not forced: parity is
checked on valid configurations only.

What is claimed is parity on these enumerated axes, and nothing beyond them:

- Generated from the graph: for each set of switches one compiled condition
  names together, every combination of their values; for the site data it
  names, each threshold, just below and just above it.
- Derived by machine, not from the declarations (see "Axes" below):
  contexts chosen from the engine's own recorded answers so that every field
  whose engine answer varies is asked in one of them; inside each context
  every switch under ``model.physics`` (from the schema) takes each value of
  its domain, and every land-cover fraction and irrigation day of the sample
  is varied on its own; and a second site, where each surface alone at the
  first site meets the next surface alone at the second.

The checks that hold these axes (the coverage-contract tests below) check
less than the axes themselves; each says what its assertion checks. Measured
at 406a016, not asserted: every switch takes an accepted value other than
the context's own in every context (81 of 81 pairs), and the two-site rows
separate the sites for 11 of the 17 site fields gated on site data.

Not covered: unreadable or missing values (the engine's predicates treat
them differently, some as read and some as unread, for example a missing
land-cover fraction as an absent surface; a later step); switch combinations
outside the chosen contexts beyond those the graph generates; sites beyond
two; conditions on irrigation days and on water together with land, which
the two-site rows never set differently at the two sites (the five
irrigation fields gated on the days and ``runofftowater`` are not compared
across sites); positions the engine never asks about.

What is compared: for every field the engine asks about in every accepted
setting, whether the compiled graph says it is read equals the engine's
answer, except at the listed source differences, where the graph may say
unread (False) when the engine says read, and nothing else; and below every
field the engine skips, and every model its guard skips whole, the graph says
unread (False) at every depth.

Sensitivity is shown, not argued: every declaration the compiler read (its
inventory, which a test holds equal to the exported JSON Schema) is changed
in each small way (replaced by always or never, an alternative or a test
dropped, a test flipped, a value dropped, a bound moved by one step, a term
of a sum dropped) and each change must contradict a recorded engine answer;
the few that no valid configuration can tell apart are listed with their
reason. Engine answers at the listed source differences do not count, and a
declaration used only there is not swept: the engine cannot confirm it, and
its evidence is the source lines cited in the pull request.

Cost: the settings are evaluated once, in a module fixture, measured at
about 100 CPU-s on a local machine after #2707 and #2708 (a measurement, not
a bound; hosted runners have taken longer). The cost rule in
``tests/patterns.md`` reads the ``call`` phase, so the fixture sets no
marker. The mutation sweep
(``test_every_small_change_to_a_declaration_is_caught``) is the one test
body above two seconds and carries ``medium``; the other test bodies stay
under two seconds and need no cost marker.
"""

from copy import deepcopy
from dataclasses import dataclass, field
from enum import Enum
import hashlib
import itertools
import math
import pickle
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
    always,
    describe_read_when,
    f32,
    gt,
    is_in,
    never,
    not_in,
    read_when,
)
from supy.data_model.core.type import RefValue
from supy.data_model.validation import engine
from supy.data_model.validation.engine import validate_config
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
    # Beside three other xdist workers, the setup of the module fixture
    # `evaluation` took 193 to 296 s on the source lane, against the 300 s
    # faulthandler_timeout; the lane runs `serial` modules alone (gh#2705).
    pytest.mark.serial,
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
            elif isinstance(target, list):
                nxt.append(target[int(seg)])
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


# Axes. Beyond the generated settings above, the engine is compared on axes
# derived by machine from the schema, the sample and the engine's own recorded
# answers, never from the declarations, so a declaration that omits a
# dependency still meets a setting that varies it.
#
# - Sources: every switch under ``model.physics`` (each enum or boolean leaf
#   of the schema), every land-cover fraction and every irrigation day flag
#   of the sample. This is a superset of the sources the declarations name.
# - Contexts: the engine asks about a field only where the blocks above it
#   are read. The candidates are the switch settings of the generated
#   settings; which of them become contexts is decided by the engine answers
#   recorded there, greedily: the sample's own switches first, then, while
#   some field whose engine answer varies is not yet asked in a chosen
#   context, the recorded switch setting that asks the most such fields
#   (ties broken by the order of the setting's text).
# - Inside each context, each source is varied on its own: each switch takes
#   each value of its domain (with the companions the constructor requires),
#   and the site data take the data rows below.
# - Sites: in each context, a second site is added, and each surface alone at
#   the first site meets the next surface alone at the second, so that a
#   condition on one surface's fraction bound to the wrong site answers
#   wrongly at one of them. Irrigation days, and water together with land,
#   are never set differently at the two sites: conditions on them are not
#   compared across sites.
_HALF_ULP_AT_RSL_BOUND = 2.0**-57
_SECOND_SITE = "__second_site__"


def _physics_switches() -> list[str]:
    """Every enum or boolean leaf under ``model.physics``, from the schema."""
    physics = rc._held_model(SUEWSConfig.model_fields["model"].annotation)[0]
    physics = rc._held_model(physics.model_fields["physics"].annotation)[0]
    found: list[str] = []

    def walk(cls, prefix: str) -> None:
        for name, info in cls.model_fields.items():
            held, _ = rc._held_model(info.annotation)
            if held is not None:
                walk(held, f"{prefix}{name}.")
            elif rc._leaf_kind(info.annotation)[0] in {"enum", "bool"}:
                found.append(f"{prefix}{name}")

    walk(physics, "model.physics.")
    return found


def _site_data(baseline: dict) -> tuple[list[str], list[str]]:
    """The sample's land-cover surfaces and irrigation days."""
    properties = baseline["sites"][0]["properties"]
    surfaces = [s for s in properties["land_cover"] if s != "ref"]
    days = [d for d in properties["irrigation"]["daywat"] if d != "ref"]
    return surfaces, days


def _sfr(surface: str, site: str = "*") -> str:
    return f"sites.{site}.properties.land_cover.{surface}.sfr"


def _data_rows(baseline: dict) -> list[dict]:
    """Site data varied one source at a time, written from the sample's data."""
    surfaces, days = _site_data(baseline)
    day = "sites.*.properties.irrigation.daywat.{}".format
    rows = [
        {_sfr(s): float(s == chosen) for s in surfaces} for chosen in [None, *surfaces]
    ]
    # Every ordered pair of surfaces, one nearly whole and one a sliver.
    rows += [
        {_sfr(s): {big: 0.99, small: 0.01}.get(s, 0.0) for s in surfaces}
        for big in surfaces
        for small in surfaces
        if big != small
    ]
    rows += [{day(d): float(d == chosen) for d in days} for chosen in [None, *days]]
    # The variable-RSL bound with several non-zero fractions: the engine adds
    # from left to right, so a fraction of half a float64 ulp there is lost.
    bound = f32(0.1)
    rows.append({
        **{_sfr(s): 0.0 for s in surfaces},
        _sfr("bldgs"): bound,
        _sfr("evetr"): _HALF_ULP_AT_RSL_BOUND,
        _sfr("dectr"): _HALF_ULP_AT_RSL_BOUND,
        _sfr("grass"): 1.0 - bound - 2 * _HALF_ULP_AT_RSL_BOUND,
    })
    return rows


def _two_site_rows(baseline: dict) -> list[dict]:
    """Each surface alone at the first site, the next surface alone at the second."""
    surfaces, _ = _site_data(baseline)
    rows = []
    for i, first in enumerate(surfaces):
        second = surfaces[(i + 1) % len(surfaces)]
        row = {_SECOND_SITE: True}
        row.update({_sfr(s, "0"): float(s == first) for s in surfaces})
        row.update({_sfr(s, "1"): float(s == second) for s in surfaces})
        rows.append(row)
    return rows


def _switch_setting(config, switches: list[str]) -> tuple:
    """The switch values of a constructed configuration, as edits."""
    return tuple(
        (path, rc._plain(rc._lookup(config, path.split(".")), path.rsplit(".", 1)[-1]))
        for path in switches
    )


def _choose_contexts(
    records: list[tuple[tuple, set[str]]], gated: set[str], sample: tuple
) -> list[tuple]:
    """Greedy cover of the engine-gated fields by recorded switch settings."""
    asked: dict[tuple, set[str]] = {}
    for setting, fields in records:
        asked.setdefault(setting, set()).update(fields & gated)
    chosen = [sample]
    covered = set(asked.get(sample, set()))
    while covered != gated:
        best = max(sorted(asked, key=repr), key=lambda s: len(asked[s] - covered))
        if not asked[best] - covered:
            break
        chosen.append(best)
        covered |= asked[best]
    return chosen


def _context_settings(
    contexts: list[tuple], switches: list[str], baseline: dict
) -> list[tuple[tuple, list[tuple[int, str]]]]:
    """(edits, [(context index, axis), ...]) for every source varied in each context.

    A setting two contexts reach (a switch set back to another context's
    value) is evaluated once and counted for each.
    """
    out: dict[tuple, list[tuple[int, str]]] = {}
    data = [("data", row) for row in _data_rows(baseline)]
    data += [("two sites", row) for row in _two_site_rows(baseline)]
    for index, context in enumerate(contexts):
        base = dict(context)
        for path in switches:
            for value in _switch_domain(path):
                edits = {**base, path: value}
                for (key, required), companions in _COMPANIONS.items():
                    if edits.get(key) == required:
                        edits.update(companions)
                key = tuple(sorted(edits.items(), key=repr))
                out.setdefault(key, []).append((index, path))
        for axis, row in data:
            key = tuple(sorted({**base, **row}.items(), key=repr))
            out.setdefault(key, []).append((index, axis))
    return sorted(out.items(), key=repr)


# --- where the declarations follow the model source ---------------------
#
# The declarations state what the running model reads (``core/read_when.py``),
# and on the families below that is narrower than the engine's predicate: the
# engine treats the field as read, the model source does not read it. Each
# entry names the positions, why they differ, and the source that decides.
# The comparison accepts exactly that disagreement there (engine read, graph
# unread, never the reverse and never "no answer"); every entry must be
# observed, so an entry the declarations no longer need fails as stale. The
# engine cannot confirm these declarations, so the mutation sweep does not
# count answers at these positions; the source lines, given in full in the
# pull request that adds the entries, are their evidence.
_LC = "sites.*.properties.land_cover"
_ALL = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
_VEG = ("evetr", "dectr", "grass")
_BIOCO2 = (
    "alpha_bio_co2",
    "alpha_enh_bioco2",
    "beta_bio_co2",
    "beta_enh_bioco2",
    "min_res_bioco2",
    "resp_a",
    "resp_b",
    "theta_bio_co2",
)
_SOURCE_DIFFERENCES: dict[str, tuple[tuple[str, ...], str]] = {
    "stebbs parameter source": (
        ("model.physics.stebbs.parameters",),
        "the bridge composes stebbsmethod = 0 when STEBBS is off, else the "
        "source code; bridge and kernel test only 'default or provided', so "
        "the two values run the same (field_renames.rs, stebbs flatten; "
        "suews_ctrl_driver.f95, STEBBS call)",
    ),
    "stebbs same_* switches": (
        tuple(
            f"model.physics.stebbs.{name}"
            for name in (
                "same_albedo_wall",
                "same_albedo_roof",
                "same_emissivity_wall",
                "same_emissivity_roof",
            )
        ),
        "the bridge moves them to flat keys that nothing reads "
        "(field_renames.rs, stebbs flatten; yaml_config.rs has no reader)",
    ),
    "roof and wall initial states": (
        ("sites.*.initial_states.roofs", "sites.*.initial_states.walls"),
        "the lists are read only with SPARTACUS facets (lumped "
        "EHC only checks a supplied list's length); within them soilstore, "
        "state and tin are read only by facet-resolved EHC and the snow "
        "states never (yaml_config.rs, initial-state and EHC facet parsing)",
    ),
    "biogenic CO2": (
        tuple(f"{_LC}.{s}.{f}" for s in _VEG for f in _BIOCO2),
        "read only for emissions methods 11 and above, by family and "
        "vegetation fraction; the enhanced pair is read on deciduous trees "
        "or grass only when the kernel's first-present fallback can take it "
        "from them "
        "(yaml_config.rs, biogenic CO2 parsing; suews_phys_biogenco2.f95)",
    ),
    "OHM coefficients and thresholds": (
        tuple(
            f"{_LC}.{s}.{f}"
            for s in _ALL
            for f in (
                "ohm_coef",
                "ohm_threshold_summer_winter",
                "ohm_threshold_wet_dry",
            )
        ),
        "OHM runs for storage heat 1, 3, 6, 7, 8; static coefficients are "
        "read for 1, 3, 8; the wet/dry threshold only on pervious land with "
        "a soil store (yaml_config.rs, apply_ohm_overrides; "
        "suews_phys_ohm.f95, OHM_coef_surface)",
    ),
    "snowpack limit": (
        tuple(f"{_LC}.{s}.snowpack_limit" for s in _ALL),
        "read only with snow on, on present non-water surfaces "
        "(yaml_config.rs, apply_snow_overrides; suews_phys_snow.f95)",
    ),
    "soil field capacity": (
        tuple(f"{_LC}.{s}.soil_field_capacity" for s in _ALL),
        "read only by the observed soil-moisture conversion, on present "
        "non-water surfaces (supy/util/_forcing.py)",
    ),
    "land-cover material layers": (
        tuple(
            f"{_LC}.{s}.thermal_layers.{f}" for s in _ALL for f in ("dz", "k", "rho_cp")
        )
        + tuple(f"{_LC}.{s}.thermal_layers" for s in _ALL),
        "dz only under the storage schemes that conduct through the layers; "
        "k and rho_cp also by the diagnostic DyOHM surface temperature, "
        "except where the scheme reads no layer for the surface, where the "
        "block holding them is unread too (yaml_config.rs, surface thermal "
        "layers; suews_ctrl_driver.f95, DyOHM surface temperature; "
        "suews_phys_ohm.f95, OHM_yl_cal calls)",
    ),
}


def _source_difference(pattern: str) -> str | None:
    """The family whose positions include *pattern* (itself or below), if any."""
    for family, (paths, _) in _SOURCE_DIFFERENCES.items():
        if any(pattern == p or pattern.startswith(p + ".") for p in paths):
            return family
    return None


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


def _mapping(baseline: bytes, edits: tuple) -> dict:
    # The baseline travels pickled: unpickling plain YAML data is several
    # times faster than deepcopy, and each setting needs a fresh mapping.
    mapping = pickle.loads(baseline)
    edits = dict(edits)
    if edits.pop(_SECOND_SITE, False):
        second = deepcopy(mapping["sites"][0])
        second["name"] = f"{second['name']}_second"
        second["gridiv"] += 1
        mapping["sites"].append(second)
    for path, value in edits.items():
        _set(mapping, path, value)
    return mapping


def evaluate() -> dict:
    """Trace the engine over every setting and compare with the compiled graph.

    First over the settings generated from the graph; then, from the engine
    answers recorded there, the contexts are chosen and the settings that vary
    every source inside each context are evaluated.
    """
    graph = compile_activation_graph()
    baseline = _baseline()
    frozen = pickle.dumps(baseline)
    switches = _physics_switches()
    result: dict = {
        "accepted": 0,
        "refused": [],
        "mismatches": [],
        "asked": {},  # pattern -> set of compiled answers seen
        "untraced": [],  # accepted settings where a spy recorded no call
        # family -> patterns where the source-following declaration was seen
        # to differ from the engine (see _SOURCE_DIFFERENCES)
        "source_differences": {},
        # pattern -> [(snapshot, concrete path, engine says read)], for the
        # sweep; the snapshot holds only the values its conditions read
        "answers": {},
        "switches": switches,
        # (context index, axis, edits, accepted) of each context setting
        "in_context": [],
        "context_asked": set(),  # patterns the engine asked in context settings
    }
    recorder = _Recorder()
    records: list[tuple[tuple, set[str]]] = []
    # Different edits can give the same document (an edit that writes the
    # value the sample already holds, or a companion another setting also
    # sets). Each distinct document is built, traced and compared with the
    # graph once, and its outcome (a refusal included) is recorded again
    # under every setting that gives it. This assumes the constructor, the
    # engine walk and the graph answer the same on every visit to an
    # identical document: every test that reads this fixture sees one
    # observation per distinct document, and an answer that changed on a
    # second visit would not be seen.
    outcomes: dict[bytes, _Outcome | None] = {}

    def run(edits: tuple) -> bool:
        mapping = _mapping(frozen, edits)
        key = hashlib.blake2b(pickle.dumps(mapping)).digest()
        if key not in outcomes:
            outcomes[key] = _trace(graph, recorder, switches, mapping)
        outcome = outcomes[key]
        if outcome is None:
            result["refused"].append(edits)
            return False
        result["accepted"] += 1
        if outcome.untraced:
            result["untraced"].append(edits)
        _record(result, outcome, edits)
        records.append((outcome.switch_setting, outcome.asked))
        return True

    with pytest.MonkeyPatch.context() as patcher:
        recorder.install(patcher)
        for edits in _settings(graph):
            run(edits)
        engine_answers: dict[str, set[bool]] = {}
        for pattern, seen in result["answers"].items():
            engine_answers[pattern] = {read for _, _, read in seen}
        gated = {p for p, seen in engine_answers.items() if seen == {True, False}}
        sample = _switch_setting(SUEWSConfig(**baseline), switches)
        contexts = _choose_contexts(records, gated, sample)
        result["gated"], result["contexts"] = gated, contexts
        for edits, tags in _context_settings(contexts, switches, baseline):
            accepted = run(edits)
            for index, axis in tags:
                result["in_context"].append((index, axis, edits, accepted))
            if accepted:
                result["context_asked"] |= records[-1][1]
    return result


@dataclass
class _Outcome:
    """What tracing one accepted document gave, before it is filed by setting."""

    untraced: bool
    switch_setting: tuple
    asked: set[str]
    # (pattern, compiled answer, answers entry)
    answers: list[tuple[str, bool | None, tuple]] = field(default_factory=list)
    # (family, pattern)
    source_differences: list[tuple[str, str]] = field(default_factory=list)
    # (path, engine answer, compiled answer)
    mismatches: list[tuple] = field(default_factory=list)


def _trace(graph, recorder: _Recorder, switches, mapping: dict) -> _Outcome | None:
    """Build *mapping* and trace the engine on it; None when the model refuses it."""
    try:
        config = SUEWSConfig(**mapping)
    except ValidationError:
        return None
    recorder.field, recorder.guard = {}, {}
    engine._validate_live_model_shapes(config, ref_value_cls=RefValue)
    outcome = _Outcome(
        untraced=not recorder.field or not recorder.guard,
        switch_setting=_switch_setting(config, switches),
        asked={rc.pattern_of(p) for p in recorder.field},
    )
    _compare(graph, config, recorder, outcome)
    return outcome


def _record(result: dict, outcome: _Outcome, edits: tuple) -> None:
    """File one setting's outcome in *result* under its edits."""
    for pattern, compiled, entry in outcome.answers:
        result["asked"].setdefault(pattern, set()).add(compiled)
        result["answers"].setdefault(pattern, []).append(entry)
    for family, pattern in outcome.source_differences:
        result["source_differences"].setdefault(family, set()).add(pattern)
    for mismatch in outcome.mismatches:
        result["mismatches"].append((edits, *mismatch))


def _compare(graph, config, recorder: _Recorder, outcome: _Outcome) -> None:
    """Compare one setting's engine answers with the compiled graph."""
    for path, inactive in recorder.field.items():
        compiled = graph.is_read(config, path)
        pattern, dotted = rc.pattern_of(path), _dotted(path)
        outcome.answers.append((
            pattern,
            compiled,
            (_snapshot(graph, pattern, dotted, config), dotted, not inactive),
        ))
        if compiled is not (not inactive):
            family = _source_difference(pattern)
            if family is not None and not inactive and compiled is False:
                outcome.source_differences.append((family, pattern))
            else:
                outcome.mismatches.append((path, not inactive, compiled))
    # Below a field the engine skips, or a model its guard skips whole, the
    # engine reads nothing: the graph must say unread (False, not None) for
    # every position at any depth below it.
    stops = [p for p, inactive in recorder.field.items() if inactive]
    stops += [p for p, inactive in recorder.guard.items() if inactive and p]
    for stop in stops:
        for concrete in _descendants(graph, _dotted(stop)):
            compiled = graph.is_read(config, concrete)
            if compiled is not False:
                outcome.mismatches.append((
                    concrete,
                    f"unread (below {stop})",
                    compiled,
                ))


_SWEEP_SOURCES: dict[str, set[str]] = {}


def _sweep_sources(graph: rc.ActivationGraph, pattern: str) -> set[str]:
    """Every source path a sweep mutant of *pattern*'s condition can read.

    A mutant replaces one declaration the field carries (its own or a
    per-child override) and keeps the parent's condition, so its sources are
    among those of the parent condition and of each declaration resolved on
    its own (resolved apart, so a ``never`` elsewhere cannot hide them).
    """
    if pattern not in _SWEEP_SOURCES:
        node = graph.nodes[pattern]
        sources = set()
        if node.parent:
            sources |= rc._sources_of(graph.nodes[node.parent].condition)
        for site in (node.site, node.override):
            if site is not None:
                resolved = rc._resolve(
                    SUEWSConfig, site.raw, node.owner_path, site.name
                )
                sources |= rc._sources_of(resolved)
        _SWEEP_SOURCES[pattern] = sources
    return _SWEEP_SOURCES[pattern]


def _snapshot(graph: rc.ActivationGraph, pattern: str, concrete: str, config) -> dict:
    """The values *config* holds at the sources of *pattern*, as a nested mapping.

    The sweep evaluates thousands of mutant conditions against each recorded
    answer; keeping these few values instead of the whole configuration keeps
    the fixture small (holding every accepted SUEWSConfig took about 2 GB).
    """
    segments = concrete.split(".")
    snapshot: dict = {}
    for source in _sweep_sources(graph, pattern):
        bound = rc._bind(source, segments)
        value = rc._lookup(config, bound)
        level = snapshot
        for seg in bound[:-1]:
            level = level.setdefault(seg, {})
        level[bound[-1]] = value
    return snapshot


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
    """The sweep's result, shared by the module's tests: read it, never edit it.

    Settings that give the same document share that document's outcome, so
    one snapshot mapping in ``answers`` can be filed under several settings;
    editing it would change every setting that shares it.
    """
    return evaluate()


# --- parity --------------------------------------------------------------


def test_every_spy_recorded_calls_for_every_accepted_document(evaluation):
    """Both engine predicates were called for each accepted document.

    A setting that gives the same document as an earlier one takes that
    document's trace, so the check is made once per distinct document.
    Without this, a predicate renamed or inlined in the engine would read as
    a setting with nothing to compare, and the parity test would pass.
    """
    assert evaluation["accepted"] > 0, "no setting was accepted by the constructor"
    assert not evaluation["untraced"], (
        "the spies recorded no field-predicate or recursion-guard call for "
        f"these settings: {evaluation['untraced'][:5]}"
    )


def test_compiled_graph_equals_engine(evaluation):
    """For every field the engine asks about, the graph gives the engine's answer.

    Except on the positions listed in ``_SOURCE_DIFFERENCES``, where the
    declarations follow the model source: there only "engine read, graph
    unread" is accepted. Each distinct document is compared once and its
    mismatches are filed under every setting that gives it (see
    ``evaluate``).
    """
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


def test_every_source_difference_is_observed(evaluation):
    """Each listed difference from the engine occurs, at every family."""
    seen = evaluation["source_differences"]
    stale = sorted(set(_SOURCE_DIFFERENCES) - set(seen))
    assert not stale, f"listed source differences never observed, remove: {stale}"
    for family, (paths, _) in _SOURCE_DIFFERENCES.items():
        unseen = sorted(
            p
            for p in paths
            if not any(q == p or q.startswith(p + ".") for q in seen[family])
        )
        assert not unseen, f"{family}: positions never seen to differ: {unseen}"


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


# --- the coverage contract ----------------------------------------------


def test_the_contexts_ask_every_field_the_engine_gates(evaluation):
    """Every field whose engine answer varies is asked inside the chosen contexts."""
    missing = sorted(evaluation["gated"] - evaluation["context_asked"])
    assert evaluation["gated"], "no field with a varying engine answer was recorded"
    assert not missing, f"engine-gated fields no context asks about: {missing}"


def test_site_data_and_second_site_are_varied_in_every_context(evaluation):
    """Each data row and each two-site row is accepted in every context.

    This checks acceptance only, not that the two sites get opposite engine
    answers; that holds for 11 of the 17 site fields gated on site data
    (measured at 406a016, not asserted).
    """
    refused = sorted(
        (index, axis)
        for index, axis, _, accepted in evaluation["in_context"]
        if axis in {"data", "two sites"} and not accepted
    )
    assert not refused, f"site-data settings the constructor refused: {refused[:10]}"
    per_context = {
        index
        for index, axis, _, accepted in evaluation["in_context"]
        if axis == "two sites" and accepted
    }
    assert per_context == set(range(len(evaluation["contexts"])))


def test_every_switch_is_varied_inside_every_context(evaluation):
    """In each context each switch has at least one row of its own.

    This checks that the row exists, not that the constructor accepted it or
    that it sets a value other than the context's own. Measured at 406a016,
    not asserted: each of the 81 (context, switch) pairs has an accepted row
    at another value.
    """
    tried: dict[tuple[int, str], list[bool]] = {}
    for index, axis, _, accepted in evaluation["in_context"]:
        if axis.startswith("model.physics."):
            tried.setdefault((index, axis), []).append(accepted)
    expected = {
        (i, path)
        for i in range(len(evaluation["contexts"]))
        for path in evaluation["switches"]
    }
    assert set(tried) <= expected
    # A switch value equal to the context's own is the context setting itself.
    never_varied = sorted(key for key in expected if key not in tried)
    assert not never_varied, f"switches never varied in a context: {never_varied}"


# --- the compiler --------------------------------------------------------


def test_graph_sources_and_gates_are_derived_from_the_schema():
    """The compiled sources are the switches the declarations name."""
    graph = compile_activation_graph()
    assert "model.physics.storage_heat" in graph.sources
    assert "model.physics.stebbs.enabled" in graph.sources
    assert "sites.*.properties.snow" in graph.edges["model.physics.snow_use"]
    # The retired input is absent, rather than a declared unread field (gh#2651).
    assert "sites.*.properties.narp_trans_site" not in graph.nodes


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
    """Small changes to one parsed declaration, each named.

    Every declaration is also replaced whole by "always" and by "never",
    which are the only changes an "always" or "never" declaration has.
    """
    out: list[tuple[str, tuple]] = []
    if raw != rc.ALWAYS:
        out.append(("-> always", rc.ALWAYS))
    if raw != rc.NEVER:
        out.append(("-> never", rc.NEVER))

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


def _condition_with(graph: rc.ActivationGraph, node, site, raw: tuple) -> rc.Condition:
    """The node's condition with the declaration at *site* replaced by *raw*."""
    parent = graph.nodes[node.parent].condition if node.parent else rc.ALWAYS

    def resolved(declared_site):
        if declared_site is None:
            return rc.ALWAYS
        written = raw if declared_site == site else declared_site.raw
        return rc._resolve(SUEWSConfig, written, node.owner_path, site.name)

    return rc._and(rc._and(parent, resolved(node.site)), resolved(node.override))


def _schema_sites() -> set[tuple[str, str | None, str | None]]:
    """Every read condition the exported JSON Schema carries, by class name."""
    schema = SUEWSConfig.model_json_schema()
    found = set()
    models = {**schema.get("$defs", {}), SUEWSConfig.__name__: schema}
    for name, definition in models.items():
        if rc.READ_WHEN_KEY in definition:
            found.add((name, None, None))
        for fld, prop in definition.get("properties", {}).items():
            if rc.READ_WHEN_KEY in prop:
                found.add((name, fld, None))
            for child in prop.get(rc.READ_WHEN_FIELDS_KEY, {}):
                found.add((name, fld, child))
    return found


def test_the_compiler_reads_every_declaration_the_schema_carries():
    """The sweep's inventory is the compiler's, and equals the exported schema's."""
    inventory = {
        (s.owner.__name__, s.field, s.child) for s in compile_activation_graph().sites
    }
    assert inventory == _schema_sites()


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


def _sweep(evaluation) -> tuple[int, list[str], list]:
    graph = compile_activation_graph()
    answers = evaluation["answers"]
    uses: dict = {}
    for node in graph.nodes.values():
        for site in (node.site, node.override):
            if site is not None:
                uses.setdefault(site, []).append(node)
    survivors, total, source_only = [], 0, []
    for site in graph.sites:
        # Positions where the declarations follow the model source give the
        # engine no say (see _SOURCE_DIFFERENCES).
        checked = [n for n in uses[site] if _source_difference(n.path) is None]
        if not checked:
            source_only.append(site)
            continue
        for label, mutant in _mutants(site.raw):
            total += 1
            killed = any(
                rc._evaluate(condition, snapshot, concrete.split("."))
                is not engine_read
                for node in checked
                for condition in [_condition_with(graph, node, site, mutant)]
                for snapshot, concrete, engine_read in answers.get(node.path, ())
            )
            if not killed:
                survivors.append(f"{site.name}: {label}")
    return total, survivors, source_only


@pytest.mark.medium  # Sweep over every declaration: about 18-30 CPU-s on CI.
def test_every_small_change_to_a_declaration_is_caught(evaluation):
    """Each mutant of each declaration disagrees with the engine somewhere.

    Instead of arguing that the parity test is sensitive, change each
    declaration the compiler read (fields, class defaults, per-child
    overrides, "always" and "never" included) in every small way: replace it
    by always or never, drop an alternative or a test, flip a test, drop a
    value, move a bound by one step, drop a term of a sum. Recompute the
    affected fields' conditions and require at least one recorded engine
    answer each contradicts.
    """
    total, survivors, _ = _sweep(evaluation)
    assert total > 100
    unexplained = sorted(set(survivors) - set(_EQUIVALENT_MUTANTS))
    stale = sorted(set(_EQUIVALENT_MUTANTS) - set(survivors))
    assert not stale, f"listed as equivalent but now caught, remove: {stale}"
    assert not unexplained, (
        f"{len(unexplained)} of {total} mutants not caught:\n" + "\n".join(unexplained)
    )


def test_a_redefined_field_must_repeat_its_base_per_child_conditions():
    class Held(BaseModel):
        k: float = 0.0

    class Base(BaseModel):
        layers: Held = Field(
            default_factory=Held,
            json_schema_extra={"read_when_fields": {"k": never()}},
        )

    class Child(Base):
        layers: Held = Field(default_factory=Held)

    class Root(BaseModel):
        child: Child = Field(default_factory=Child)

    with pytest.raises(ReadConditionError, match=r"Child\.layers: .*read_when_fields"):
        _compile(Root)


def test_a_redefined_field_must_repeat_each_inherited_per_child_entry():
    class Held(BaseModel):
        k: float = 0.0
        dz: float = 0.0

    class Base(BaseModel):
        layers: Held = Field(
            default_factory=Held,
            json_schema_extra={"read_when_fields": {"k": never(), "dz": never()}},
        )

    class Child(Base):
        layers: Held = Field(
            default_factory=Held,
            json_schema_extra={"read_when_fields": {"k": always()}},
        )

    class Root(BaseModel):
        child: Child = Field(default_factory=Child)

    with pytest.raises(ReadConditionError, match=r"Child\.layers: .*\['dz'\]"):
        _compile(Root)


_EVETR_ALPHA = "sites.0.properties.land_cover.evetr.alpha_bio_co2"

# A setting that runs STEBBS storage heat: the validator accepts method 7
# only with STEBBS enabled and a SPARTACUS radiation method.
_STEBBS_STORAGE = {
    "model.physics.storage_heat": 7,
    "model.physics.stebbs.enabled": True,
    "model.physics.net_radiation": 1003,
}


def _balanced(**fractions: float) -> dict:
    """Edits setting site 0's *fractions*, with paved taking up the difference.

    The fractions of a site must sum to one; a witness that moved one of them
    alone would describe a configuration the model refuses.
    """
    land_cover = _baseline()["sites"][0]["properties"]["land_cover"]

    def sfr(surface: str) -> float:
        value = land_cover[surface]["sfr"]
        return value["value"] if isinstance(value, dict) else value

    paved = sfr("paved") - sum(v - sfr(s) for s, v in fractions.items())
    assert 0.0 <= paved <= 1.0, f"paved cannot balance {fractions}"
    return {
        **{_sfr(s, "0"): v for s, v in fractions.items()},
        _sfr("paved", "0"): paved,
    }


def _admissible(edits: dict) -> SUEWSConfig:
    """The sample with *edits* applied, as a configuration the model accepts.

    Accepted means the validator's own route (``validate_config``, ``dev``
    mode so that the experimental STEBBS and snow options count, scientific
    fixes off) gives at least ``config_runnable``. A refused setting fails the
    calling test with the validator's reasons; it is never dropped. The checks
    that only the Rust bridge or the kernel make after loading cannot run in a
    test without the built package, so they are not part of this boundary.
    The configuration is returned after ``SUEWSConfig`` has filled in its
    defaults.
    """
    mapping = _baseline()
    for at, value in edits.items():
        _set(mapping, at, value)
    report = validate_config(deepcopy(mapping), mode="dev", science_fixes="off")
    if not report.is_config_runnable:
        reasons = [getattr(e, "message", str(e)) for e in report.errors]
        pytest.fail(f"the model refuses this setting ({report.verdict}): {reasons}")
    return SUEWSConfig(**mapping)


# Expected answers taken from the model source for concrete settings of the
# sample (flattened physics), one row per claim the declarations make where
# they differ from the engine predicate: (path, edits, read). The
# parity test only checks the direction of a difference; these rows pin the
# answer itself, at settings the model accepts (``_admissible``). The source
# side is read from the code, not observed by running the kernel; sources are
# cited in the pull request that added each row.
_SOURCE_WITNESSES = [
    # STEBBS block: parameters never read; capacitance read with STEBBS on.
    (
        "model.physics.stebbs.parameters",
        {"model.physics.stebbs.enabled": True},
        False,
    ),
    (
        "model.physics.stebbs.capacitance",
        {"model.physics.stebbs.enabled": True},
        True,
    ),
    (
        "model.physics.stebbs.capacitance",
        {"model.physics.stebbs.enabled": False},
        False,
    ),
    (
        "model.physics.stebbs.same_albedo_wall",
        {"model.physics.stebbs.enabled": True},
        False,
    ),
    # Roof states: SPARTACUS only; tin only under explicit EHC coupling.
    (
        "sites[0].initial_states.roofs[0].tsfc",
        {"model.physics.net_radiation": 3},
        False,
    ),
    (
        "sites[0].initial_states.roofs[0].tsfc",
        {"model.physics.net_radiation": 1003, "model.physics.storage_heat": 5},
        True,
    ),
    (
        "sites[0].initial_states.roofs[0].tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 0,
        },
        True,
    ),
    (
        "sites[0].initial_states.roofs[0].tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 1,
        },
        False,
    ),
    # Enhanced biogenic pair: read on evergreen trees, and on the first
    # present vegetated surface when evergreen trees are absent.
    (
        "sites[0].properties.land_cover.evetr.alpha_enh_bioco2",
        {"model.physics.emissions": 31},
        True,
    ),
    (
        "sites[0].properties.land_cover.dectr.alpha_enh_bioco2",
        {
            "model.physics.emissions": 31,
            _sfr("evetr", "0"): 0.0,
            _sfr("dectr", "0"): 0.02,
            _EVETR_ALPHA: -999.0,  # sentinel: the kernel takes its fallback
        },
        True,
    ),
    (
        "sites[0].properties.land_cover.dectr.alpha_enh_bioco2",
        {"model.physics.emissions": 31, **_balanced(evetr=0.1)},
        False,
    ),
    (
        "sites[0].properties.land_cover.grass.beta_enh_bioco2",
        {
            "model.physics.emissions": 31,
            **_balanced(evetr=0.0, dectr=0.0),
            _EVETR_ALPHA: -999.0,  # sentinel: the kernel takes its fallback
        },
        True,
    ),
    (
        "sites[0].properties.land_cover.grass.beta_enh_bioco2",
        {
            "model.physics.emissions": 31,
            _sfr("evetr", "0"): 0.0,
            _sfr("dectr", "0"): 0.02,
        },
        False,
    ),
    # The other biogenic fields: by emissions family and fractions.
    (
        "sites[0].properties.land_cover.grass.beta_bio_co2",
        {"model.physics.emissions": 41},
        True,
    ),
    (
        "sites[0].properties.land_cover.grass.resp_a",
        {"model.physics.emissions": 11},
        True,
    ),
    (
        "sites[0].properties.land_cover.grass.resp_a",
        {"model.physics.emissions": 2},
        False,
    ),
    # OHM: the wet/dry threshold never on paved; read on grass with a soil store.
    (
        "sites[0].properties.land_cover.paved.ohm_threshold_wet_dry",
        {"model.physics.storage_heat": 1},
        False,
    ),
    (
        "sites[0].properties.land_cover.grass.ohm_threshold_wet_dry",
        {"model.physics.storage_heat": 1},
        True,
    ),
    (
        "sites[0].properties.land_cover.grass.ohm_coef",
        {"model.physics.storage_heat": 6},
        False,
    ),
    # Snow and observed soil moisture.
    (
        "sites[0].properties.land_cover.grass.snowpack_limit",
        {"model.physics.snow_use": 0},
        False,
    ),
    (
        "sites[0].properties.land_cover.grass.snowpack_limit",
        {"model.physics.snow_use": 1},
        True,
    ),
    (
        "sites[0].properties.land_cover.water.soil_field_capacity",
        {"model.physics.soil_moisture": 1},
        False,
    ),
    (
        "sites[0].properties.land_cover.grass.soil_field_capacity",
        {"model.physics.soil_moisture": 1},
        True,
    ),
    # Material layers: dz only under EHC, DyOHM and the surface's own scheme
    # (STEBBS off the buildings, DyOHM-building on them).
    (
        "sites[0].properties.land_cover.paved.thermal_layers.dz",
        {"model.physics.storage_heat": 1},
        False,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.dz",
        {"model.physics.storage_heat": 5},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.dz",
        _STEBBS_STORAGE,
        True,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.dz",
        _STEBBS_STORAGE,
        False,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.dz",
        {"model.physics.storage_heat": 8},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.dz",
        {"model.physics.storage_heat": 8},
        False,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.rho_cp",
        {"model.physics.storage_heat": 1},
        True,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.rho_cp",
        {"model.physics.storage_heat": 8},
        True,
    ),
    # Material layers: k read outside the storage schemes too (the
    # diagnostic DyOHM surface temperature).
    (
        "sites[0].properties.land_cover.paved.thermal_layers.k",
        {"model.physics.storage_heat": 1},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.k",
        {"model.physics.storage_heat": 5},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.k",
        {"model.physics.storage_heat": 8},
        False,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.k",
        _STEBBS_STORAGE,
        False,
    ),
    # k and rho_cp on and off the buildings under the two layer schemes
    # that skip one of them (STEBBS skips the buildings, DyOHM-building
    # skips the rest).
    (
        "sites[0].properties.land_cover.paved.thermal_layers.k",
        _STEBBS_STORAGE,
        True,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.k",
        {"model.physics.storage_heat": 8},
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.rho_cp",
        _STEBBS_STORAGE,
        True,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers.rho_cp",
        _STEBBS_STORAGE,
        False,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers.rho_cp",
        {"model.physics.storage_heat": 8},
        False,
    ),
    # The block itself: unread where the scheme reads none of its layers
    # (STEBBS on the buildings, DyOHM-building on the other surfaces), read
    # under the other of the two. Under storage heat 7 the kernel skips the
    # buildings in the diagnostic DyOHM surface temperature
    # (suews_ctrl_driver.f95:1424) and computes building DyOHM coefficients
    # only for 6 and 8 (suews_phys_ohm.f95:197-206); under 8 the diagnostic
    # update returns at once (suews_ctrl_driver.f95:1418) and the
    # non-building coefficients are skipped (suews_phys_ohm.f95:207-242).
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers",
        _STEBBS_STORAGE,
        False,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers",
        _STEBBS_STORAGE,
        True,
    ),
    (
        "sites[0].properties.land_cover.paved.thermal_layers",
        {"model.physics.storage_heat": 8},
        False,
    ),
    (
        "sites[0].properties.land_cover.bldgs.thermal_layers",
        {"model.physics.storage_heat": 8},
        True,
    ),
]


@pytest.mark.parametrize(("path", "edits", "read"), _SOURCE_WITNESSES)
def test_declarations_give_the_answer_the_source_gives(path, edits, read):
    config = _admissible(edits)
    graph = compile_activation_graph()
    assert graph.is_read(config, path) is read


# Declared over-inclusions: settings the model accepts where the declaration
# says read but the model source does not read the field, because the source
# decides on a value the condition vocabulary (switches and site data) cannot
# name. Over-including a read is the safe direction (see
# ``core/read_when.py``). Each row is (path, edits, premise, why): the premise
# is the source line that decides, cited from reading the code, not observed
# by running the kernel (no kernel runs in this test). The test checks that the
# setting is admissible and that the declaration still says read there; it
# cannot check the premise, which a change to the cited source would void.
# A narrowed declaration fails the test and moves the row to
# ``_SOURCE_WITNESSES``.
_DECLARED_OVER_INCLUSIONS = [
    (
        "sites[0].properties.land_cover.dectr.alpha_enh_bioco2",
        {
            "model.physics.emissions": 31,
            _sfr("evetr", "0"): 0.0,
            _sfr("dectr", "0"): 0.02,
        },
        "src/suews/src/suews_phys_biogenco2.f95:171-186",
        "every vegetated surface's coefficients are valid numbers (not the "
        "-999 sentinel, not NaN), so the kernel takes the all-present branch "
        "with the evergreen pair and never reaches its first-present fallback "
        "(suews_phys_biogenco2.f95:239-262) that would use this pair",
    ),
    (
        "sites[0].properties.land_cover.grass.beta_enh_bioco2",
        {"model.physics.emissions": 31, **_balanced(evetr=0.0, dectr=0.0)},
        "src/suews/src/suews_phys_biogenco2.f95:171-186",
        "as above, for grass when evergreen and deciduous trees are absent",
    ),
    (
        "sites[0].initial_states.roofs[0].tin",
        {
            "model.physics.net_radiation": 1003,
            "model.physics.storage_heat": 5,
            "model.physics.ehc_surface_coupling": 0,
            # Only the first layer is the sentinel: the kernel tests that
            # one alone, so deeper finite layers do not matter.
            "sites.0.properties.vertical_layers.roofs.0.thermal_layers.dz": [
                -999.0,
                0.1,
                0.1,
                0.01,
                0.01,
            ],
        },
        "src/suews/src/suews_phys_ehc.f95:1057",
        "the roof column's first layer thickness is the -999 sentinel, so "
        "explicit EHC skips the conduction that uses tin as its inner "
        "boundary",
    ),
]


@pytest.mark.parametrize(("path", "edits", "premise", "why"), _DECLARED_OVER_INCLUSIONS)
def test_declared_over_inclusions_still_say_read(path, edits, premise, why):
    config = _admissible(edits)
    graph = compile_activation_graph()
    assert graph.is_read(config, path) is True, f"{why} ({premise})"


def test_a_setting_the_model_refuses_fails_with_its_reason():
    """A witness or over-inclusion row must describe a configuration the model accepts.

    STEBBS storage heat without STEBBS enabled, and fractions that do not sum
    to one, are refused by the validator; the row fails, naming why.
    """
    with pytest.raises(pytest.fail.Exception, match="requires STEBBS to be enabled"):
        _admissible({"model.physics.storage_heat": 7})
    with pytest.raises(pytest.fail.Exception, match="Surface fractions sum to"):
        _admissible({_sfr("evetr", "0"): 0.1})


def test_documented_bounds_are_the_numbers_compared():
    """Printed thresholds are exact: whole numbers in full, others round-trip."""
    assert describe_read_when(read_when(gt("a", 1234567.0))) == "a > 1234567"
    assert describe_read_when(read_when(gt("a", 0.0))) == "a > 0"
    assert describe_read_when(read_when(gt("a", f32(0.005)))) == (
        f"a > {float(f32(0.005))!r}"
    )


def test_a_malformed_number_gives_no_answer():
    class Root(BaseModel):
        a: float = 0.0
        x: float = Field(
            default=0.0, json_schema_extra={"read_when": read_when(gt("a", 0.0))}
        )

    graph = _compile(Root)
    assert graph.is_read({"a": 1.0}, "x") is True
    assert graph.is_read({"a": True}, "x") is None
    assert graph.is_read({"a": float("nan")}, "x") is None
    assert graph.is_read({"a": 10**400}, "x") is None  # too large for a float


@pytest.mark.parametrize("operand", ["a", None, ("a",)])
def test_a_malformed_sum_is_refused_naming_the_field(operand):
    class Root(BaseModel):
        a: float = 0.0
        x: float = Field(
            default=0.0,
            json_schema_extra={
                "read_when": {"any_of": [[{"sum": operand, "gt": 0.0}]]}
            },
        )

    with pytest.raises(ReadConditionError, match=r"Root\.x: read_when 'sum'"):
        _compile(Root)


def test_a_mapping_is_read_in_the_shape_the_model_is_built_from():
    """Flattened physics answers as the model does; a condition on a nested switch gives no answer."""
    flat = _baseline()  # the sample with its physics block flattened
    nested = safe_load_yaml(
        (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
            encoding="utf-8"
        )
    )
    config = SUEWSConfig(**deepcopy(flat))
    graph = compile_activation_graph()
    path = "sites[0].properties.land_cover.paved.ohm_coef"
    assert graph.is_read(flat, path) is graph.is_read(config, path) is True
    assert graph.is_read(nested, path) is None


def test_a_sibling_path_resolves_at_the_root():
    class Root(BaseModel):
        on: bool = True
        x: float = Field(
            default=0.0, json_schema_extra={"read_when": read_when(is_in(".on", True))}
        )

    assert _compile(Root).is_read(Root(on=False), "x") is False
