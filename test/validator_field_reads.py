"""Record which configuration fields each validator check reads.

``RuleMetadata.reads`` lists the fields a check reads. This module runs the
checks on recording copies of a configuration and returns the fields they
really asked for, so a test can hold the two lists together (gh#3061).

A field counts as read when its value is asked for, or when a check asks
whether it is there. Copying a block is not a read; reading from the copy is.
A check that calls another check does not take over what that one reads.
"""

from __future__ import annotations

from collections import defaultdict
from collections.abc import Callable, Iterator, Mapping
from contextlib import ExitStack, contextmanager, suppress
from copy import deepcopy
from dataclasses import dataclass
from functools import cache
from importlib.resources import files
from pathlib import Path
import re
import sys
from types import SimpleNamespace
from typing import Any
from unittest import mock

from edited_sample import sample_with
from pydantic import BaseModel
from validator_parity_corpus import RELEASE_DIR, SAMPLE_CASES, sample_case
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_names import spellings_of
from supy.data_model.core.physics_families import public_model_physics_key
from supy.data_model.core.physics_written import respell_options
from supy.data_model.core.read_when import IRRIGATION_WEEKDAYS
from supy.data_model.validation import (
    applicability,
    engine,
    normalise,
    readiness,
    source_values,
)
from supy.data_model.validation.catalogue import other_rules
from supy.data_model.validation.catalogue.rules_core import (
    STATIC_RULE_CATALOGUE,
    RuleMetadata,
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.catalogue.waiting import Need, parts_of
from supy.data_model.validation.core import yaml_helpers
from supy.data_model.validation.pipeline import (
    consistency_checks,
    document,
    patches,
    structure_checks,
)
from supy.data_model.validation.pipeline.report_schema import public_yaml_path
from supy.data_model.validation.read_conditions import (
    ActivationGraph,
    _sources_of,
    compile_activation_graph,
)
from supy.data_model.validation.rules.typed_view import SiteView

#: Helpers that turn every scheme option into a table before a check asks for
#: some of them. What the check then asks the read conditions is recorded.
OPTION_RESOLVERS = (
    applicability.inspect_switches,
    applicability.extract_source_slice,
    applicability.flatten_valid_selectors,
    source_values.source_view,
    structure_checks._phase_a_physics_read_view,
    # Any nested key answers whether ``stebbs`` is written as a block.
    yaml_helpers._is_stebbs_nested_block,
)

#: The two checks that cover the whole file by design.
WHOLE_FILE_CHECKS = frozenset({"schema_completeness", "pydantic_model"})


@cache
def schema_fields() -> frozenset[str]:
    """Return every field that holds a value, ``*`` standing for a list position."""
    nodes = {
        path
        for path in map(_dotted, compile_activation_graph().nodes)
        if "ref" not in path.split(".")
    }
    blocks = {re.sub(r"(\.\*)+$", "", path.rpartition(".")[0]) for path in nodes}
    return frozenset(nodes - blocks)


@cache
def schema_blocks() -> frozenset[str]:
    """Return every position that holds other fields, lists of blocks included."""
    return frozenset(
        ".".join(parts[:depth])
        for parts in (field.split(".") for field in schema_fields())
        for depth in range(1, len(parts))
        if parts[depth - 1] != "*"
    )


def _dotted(path: str) -> str:
    return path.replace("[*]", ".*")


def _field_of(path: str) -> str | None:
    """Return the schema field that *path* names or lies below, if any."""
    while path:
        if path in schema_fields():
            return path
        path = path.rpartition(".")[0]
    return None


class _Recorder:
    """Collects the fields read, under the check that is running."""

    def __init__(self) -> None:
        self.reads: dict[str, set[str]] = defaultdict(set)
        self.blocks: dict[str, set[str]] = defaultdict(set)
        self.ran: set[str] = set()
        self.check: str | None = None

    def add(self, path: str) -> None:
        if self.check is None:
            return
        if path in schema_blocks():
            self.blocks[self.check].add(path)
        elif (field := _field_of(path)) is not None:
            self.reads[self.check].add(field)

    @contextmanager
    def running(self, check: str | None) -> Iterator[None]:
        """Attribute reads to *check*, or to nothing when it is ``None``."""
        outer, self.check = self.check, check
        if check is not None:
            self.ran.add(check)
        try:
            yield
        finally:
            self.check = outer

    def unattributed(self, function: Callable) -> Callable:
        """Wrap *function* so that nothing it reads is recorded."""

        def wrapped(*args, **kwargs):
            with self.running(None):
                return function(*args, **kwargs)

        return wrapped


def _is_block(value: Any) -> bool:
    return isinstance(value, Mapping) and "value" not in value and set(value) != {"ref"}


class _Recorded(dict):
    """A block that records the fields taken from it.

    ``dict(block)`` and ``{**block}`` go through :meth:`__getitem__` because
    :meth:`__iter__` is overridden, so a wholesale copy records every field.
    """

    def __init__(self, raw: Mapping, path: str, recorder: _Recorder) -> None:
        super().__init__(raw)
        self._path, self._recorder = path, recorder

    def _wrap(self, key: Any, value: Any) -> Any:
        path = f"{self._path}.{key}" if self._path else str(key)
        if isinstance(value, _Recorded):
            return value
        self._recorder.add(path)
        if _is_block(value):
            return _Recorded(value, path, self._recorder)
        if isinstance(value, (list, tuple)) and any(map(_is_block, value)):
            return type(value)([
                _Recorded(item, f"{path}.*", self._recorder)
                if _is_block(item)
                else item
                for item in value
            ])
        return value

    def __getitem__(self, key):
        return self._wrap(key, super().__getitem__(key))

    def __contains__(self, key):
        if not super().__contains__(key):
            self._recorder.add(f"{self._path}.{key}" if self._path else str(key))
            return False
        return True

    def __iter__(self):
        return super().__iter__()

    def get(self, key, default=None):
        return self[key] if key in self else default

    def items(self):
        return [(key, self[key]) for key in self]

    def values(self):
        return [self[key] for key in self]

    def read_all(self) -> dict:
        """Record every field below this block and return its plain content."""
        for value in self.values():
            for item in value if isinstance(value, (list, tuple)) else (value,):
                if isinstance(item, _Recorded):
                    item.read_all()
        return {key: dict.__getitem__(self, key) for key in self}

    def copied(self, copy: Callable[[Any], Any]) -> _Recorded:
        """Return *copy* of the content, recording under the same path."""
        content = {key: dict.__getitem__(self, key) for key in self}
        return _Recorded(copy(content), self._path, self._recorder)


@contextmanager
def _everywhere(function: Callable, replacement: Callable) -> Iterator[None]:
    """Replace *function* in every module of the package that imported it."""
    holders = [
        (module, name)
        for key, module in list(sys.modules.items())
        if key.startswith("supy.") and module is not None
        for name, value in list(vars(module).items())
        if value is function
    ]
    for module, name in holders:
        setattr(module, name, replacement)
    try:
        yield
    finally:
        for module, name in holders:
            setattr(module, name, function)


@contextmanager
def _recording(recorder: _Recorder) -> Iterator[None]:
    """Let recorded blocks pass through the package's copying helpers."""
    freeze = document.deep_freeze

    def copying(copy: Callable[[Any], Any]) -> Callable[[Any], Any]:
        def copied(value):
            return value.copied(copy) if isinstance(value, _Recorded) else copy(value)

        return copied

    def freeze_recorded(value):
        return value if isinstance(value, _Recorded) else freeze(value)

    supported = document._reject_unsupported_collection_hooks

    def supported_or_recorded(value):
        if not isinstance(value, _Recorded):
            supported(value)

    nullable_entries = document._collect_nullifiable_token_entries

    def nullable_entries_recorded(node, *args, **kwargs):
        if isinstance(node, _Recorded):
            node = node.read_all()
        return nullable_entries(node, *args, **kwargs)

    normalise_plainly = normalise.normalise_config

    def normalise_recorded(value, **kwargs):
        with recorder.running(None):
            result = normalise_plainly(value, **kwargs)
        return SimpleNamespace(data=_Recorded(result.data, "", recorder))

    is_read = ActivationGraph.is_read

    def is_read_recorded(graph, config, path):
        for source in _sources_of(graph.condition(path)):
            recorder.add(_dotted(source))
        with recorder.running(None):
            return is_read(graph, config, path)

    is_required = ActivationGraph.is_required

    def is_required_recorded(graph, config, path, **left_out):
        for source in _sources_of(graph.ways(path, **left_out)):
            recorder.add(_dotted(source))
        with recorder.running(None):
            return is_required(graph, config, path, **left_out)

    def attributed(rule_id: str, rule: Callable) -> Callable:
        def run(context):
            with recorder.running(rule_id):
                return list(rule(context) or ())

        return run

    rules = {rid: attributed(rid, rule) for rid, rule in RulesRegistry.rules.items()}
    replacements = (
        _everywhere(document.thaw_copy, copying(document.thaw_copy)),
        _everywhere(
            applicability.thaw_for_source_view,
            copying(applicability.thaw_for_source_view),
        ),
        _everywhere(freeze, freeze_recorded),
        _everywhere(supported, supported_or_recorded),
        _everywhere(nullable_entries, nullable_entries_recorded),
        mock.patch.object(RulesRegistry, "rules", rules),
        _everywhere(normalise.normalise_config, normalise_recorded),
        *(_everywhere(f, recorder.unattributed(f)) for f in OPTION_RESOLVERS),
        mock.patch.object(ActivationGraph, "is_read", is_read_recorded),
        mock.patch.object(ActivationGraph, "is_required", is_required_recorded),
        # ``land_cover`` asks whether other checks apply before it runs them.
        mock.patch.object(
            other_rules,
            "inspect_switches",
            recorder.unattributed(other_rules.inspect_switches),
        ),
        mock.patch.object(
            other_rules,
            "decide_rule_applicability",
            recorder.unattributed(other_rules.decide_rule_applicability),
        ),
        # A view for a ``when`` condition takes every section before anything is asked.
        mock.patch.object(
            applicability,
            "_resolve_guard_view",
            recorder.unattributed(applicability._resolve_guard_view),
        ),
    )
    with ExitStack() as stack:
        for replacement in replacements:
            stack.enter_context(replacement)
        yield


# --- configurations ---------------------------------------------------------

#: Options that switch each scheme on, by model code. Together with the corpus
#: they make every check run.
SCHEMES: dict[str, dict[str, int]] = {
    "observed": {
        "net_radiation": 1,
        "emissions": 0,
        "soil_moisture": 1,
        "water_use": 1,
        "laimethod": 0,
        "roughness_length_momentum": 1,
        "roughness_sublayer": 0,
    },
    "spartacus": {
        "net_radiation": 1001,
        "emissions": 4,
        "snow_use": 1,
        "roughness_length_momentum": 2,
    },
    "ehc": {"storage_heat": 5, "emissions": 45, "roughness_length_momentum": 3},
    "ehc_spartacus": {
        "storage_heat": 5,
        "net_radiation": 1001,
        "emissions": 45,
        "snow_use": 1,
        "evapmethod": 1,
    },
    "ehc_spartacus_no_snow": {
        "storage_heat": 5,
        "net_radiation": 1001,
        "emissions": 45,
        "snow_use": 0,
    },
    "dyohm": {
        "storage_heat": 6,
        "roughness_length_momentum": 4,
        "frontal_area_index": 1,
        "roughness_sublayer": 1,
    },
    "dyohm_stebbs": {"storage_heat": 7},
    "vg00_without_buildings": {"roughness_length_heat": 3},
    "stebbs_walls_only": {},
    "stebbs_windows_only": {},
    "envelope": {"storage_heat": 5, "net_radiation": 1001},
    "envelope_slab": {"storage_heat": 5},
}

#: One layer of a building element.
ENVELOPE_LAYER = {
    "thickness": 0.105,
    "conductivity": 0.77,
    "density": 1750.0,
    "specific_heat_capacity": 1000.0,
    "insulation": True,
}


_YAML_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)


def _scheme_config(name: str) -> dict:
    """Return the sample with one row of ``SCHEMES`` and what those options need."""
    config = sample_with({})
    control, physics = config["model"]["control"], config["model"]["physics"]
    properties = config["sites"][0]["properties"]
    for option, code in SCHEMES[name].items():
        physics[public_model_physics_key(option)] = {"value": code}

    # Every surface present, so that each one is read.
    fractions = {"paved": 0.4, "water": 0.1}
    for surface, block in properties["land_cover"].items():
        if isinstance(block, dict) and "sfr" in block:
            block["sfr"] = {"value": fractions.get(surface, 0.1)}
    properties["irrigation"] |= {
        "daywat": dict.fromkeys(IRRIGATION_WEEKDAYS, 1.0),
        "ie_start": {"value": 100},
        "ie_end": {"value": 200},
    }
    properties["spartacus"]["use_sw_direct_albedo"] = {"value": True}
    if name == "observed":
        properties["soil_observation"] = {
            "layer_top": 0.0,
            "layer_depth": {"value": 0.2},
            "bulk_density": {"value": 1250.0},
            "soil_not_rocks": 0.8,
        }
        control["output"] = {
            "format": "parquet",
            "freq": 3600,
            "stream_chunk": 30,
            "timestamp_reference": "daylight",
            "groups": ["SUEWS"],
        }
    if name == "spartacus":
        # With snow on, a store above the capacity makes the snow cover matter.
        for state in config["sites"][0]["initial_states"].values():
            if isinstance(state, dict) and "soilstore" in state:
                state["soilstore"] = {"value": 200.0}
    if name == "vg00_without_buildings":
        properties["land_cover"]["paved"]["sfr"] = {"value": 0.5}
        properties["land_cover"]["bldgs"]["sfr"] = {"value": 0.0}
    if name in {"envelope", "envelope_slab"}:
        elements = ("wall", "roof", "window", "ground_floor")
        properties["building_archetype"]["envelope"] = {
            **{element: [dict(ENVELOPE_LAYER)] for element in elements},
            "internal_mass": {"density": 1750.0, "specific_heat_capacity": 1000.0},
            "wall_by_height": [[dict(ENVELOPE_LAYER)] for _ in range(3)],
            "roof_by_height": [[dict(ENVELOPE_LAYER)] for _ in range(3)],
        }
    if name.startswith("stebbs_"):
        physics["stebbs"] = {"enabled": True, "capacitance": "parameterise"}
        ratio = float(name == "stebbs_windows_only")
        properties["building_archetype"]["ratio_window_to_wall"] = {"value": ratio}
        properties["building_archetype"]["occupants"] = {"value": 0.0}
    if name in {"ehc_spartacus", "dyohm_stebbs"}:
        physics["stebbs"] = {
            "enabled": True,
            "capacitance": "provided",
            "setpoint": "scheduled",
            "same_albedo_roof": "enabled",
            "same_albedo_wall": "enabled",
            "same_emissivity_roof": "enabled",
            "same_emissivity_wall": "enabled",
        }
        properties["stebbs"]["internal_shading"] = {"value": 2}
        properties["stebbs"]["daylight_control"] = {"value": 1}
    respell_options(config)
    return config


def configurations() -> dict[str, dict]:
    """Return the parity corpus and one configuration for each of ``SCHEMES``."""
    configs = {name: _scheme_config(name) for name in SCHEMES}
    configs |= {name: sample_case(name) for name in SAMPLE_CASES}
    for path in sorted(RELEASE_DIR.glob("*.yml")):
        configs[path.stem] = yaml.load(
            path.read_text(encoding="utf-8"), Loader=_YAML_LOADER
        )
    return configs


# --- registered rules -------------------------------------------------------


class _RecordedSite(SiteView):
    """Site view on which asking for the stored name is a read of that field."""

    @property
    def name(self) -> str:
        self.recorder.add("sites.*.name")
        return self.stored_name


def _recorded_context(
    context: ValidationContext, recorder: _Recorder
) -> ValidationContext:
    """Return *context* with every raw mapping of its view recorded."""
    view = context.view
    copy = object.__new__(type(view))

    def part(source, path):
        twin = object.__new__(type(source))
        for name in type(source).__dataclass_fields__:
            object.__setattr__(twin, name, getattr(source, name))
        object.__setattr__(twin, "raw", _Recorded(source.raw, path, recorder))
        return twin

    def recorded_site(source):
        twin = object.__new__(_RecordedSite)
        for name, value in {
            "index": source.index,
            "raw": _Recorded(source.raw, "sites.*", recorder),
            "stored_name": source.name,
            "live": source.live,
            "recorder": recorder,
        }.items():
            object.__setattr__(twin, name, value)
        return twin

    object.__setattr__(copy, "raw", _Recorded(view.raw, "", recorder))
    object.__setattr__(copy, "physics", part(view.physics, "model.physics"))
    object.__setattr__(copy, "control", part(view.control, "model.control"))
    object.__setattr__(copy, "sites", tuple(map(recorded_site, view.sites)))
    object.__setattr__(context, "_cached_view", copy)
    object.__setattr__(context, "yaml_data", copy.raw)
    return context


def plain_context(data: dict) -> ValidationContext:
    start = str(data["model"]["control"].get("start_time") or "2012-01-01")[:10]
    return ValidationContext(
        yaml_data=data, start_date=start, model_year=int(start[:4])
    )


def applying_rules(context: ValidationContext) -> list[RuleMetadata]:
    inspection = applicability.inspect_switches(context.view.raw)
    applying = []
    for rule_id in RulesRegistry.rules:
        meta = RulesRegistry.get_metadata(rule_id)
        decision = applicability.decide_rule_applicability(
            meta, context.view, inspection=inspection
        )
        if decision.value == "applies":
            applying.append(meta)
    return applying


def _run_registered_rules(
    context: ValidationContext, applying: list[RuleMetadata], recorder: _Recorder
) -> None:
    with _recording(recorder):
        for meta in applying:
            if meta.when is not None:
                with recorder.running(meta.rule_id):
                    meta.when(context.view)
            RulesRegistry.rules[meta.rule_id](context)


def reported(data: dict) -> set[tuple[str, str, str]]:
    """Return the rule, the schema path and the code of every registered finding."""
    context = plain_context(data)
    found = set()
    for meta in applying_rules(context):
        for result in RulesRegistry.rules[meta.rule_id](context):
            path = public_yaml_path(
                result.path or result.parameter, site_index=result.site_index
            )
            if result.status != "PASS" and path:
                found.add((
                    meta.rule_id,
                    re.sub(r"\[\d+\]|\.\d+(?=\.|$)", ".*", path),
                    result.code,
                ))
    return found


# --- checks run outside the registry ----------------------------------------


@cache
def _fields_under(path: str) -> frozenset[str]:
    """Return the schema fields that *path* names or holds, ``*`` for any segment."""
    pattern = re.compile(re.escape(path).replace(r"\*", "[^.]+") + r"(\.|$)")
    return frozenset(field for field in schema_fields() if pattern.match(field))


def _is_old_name(path: str) -> bool:
    """Whether *path* ends in the former name of a field in the same block."""
    block, _, name = path.rpartition(".")
    beside = {
        field.removeprefix(f"{block}.").split(".")[0] for field in _fields_under(block)
    }
    return any(name in spellings_of(None, current) for current in beside)


def hold_back_fields(data: dict) -> dict[str, set[str]]:
    """Return, per registered check, the schema fields whose wrong value holds it back."""
    view = plain_context(data).view
    held: dict[str, set[str]] = defaultdict(set)
    for check in RulesRegistry.rules:
        for _, paths in parts_of(RulesRegistry.get_metadata(check), view):
            if isinstance(paths, Need):
                ways = compile_activation_graph().ways(
                    paths.path, apart_from=paths.apart_from
                )
                paths = (*_sources_of(ways), *paths.looks_at)
            for read in paths:
                pattern = re.sub(r"^sites(\[\d+\]|\.\d+)", "sites.*", read)
                fields = _fields_under(pattern)
                assert fields or _is_old_name(pattern), f"{check} waits for {read}"
                held[check] |= fields
    return held


def _seasonal(data):
    patches.plan_seasonal_patches.__wrapped__(data, "2012-07-01", 2012)


def _temperatures(data):
    patches.plan_surface_temperature_patches.__wrapped__(
        data,
        "2012-07-01",
        get_monthly_temp=lambda *_: 15.0,
        get_diffmax_temp=lambda *_: 20.0,
        get_annual_temp=lambda *_: 10.0,
    )


def _layers(data):
    structure_checks._vertical_layers_active_in_phase_a(data)
    structure_checks.validate_nlayer_limit(data)
    nlayer = structure_checks.detect_nlayer_from_yaml_data(data)
    structure_checks.validate_nlayer_dimensions(data, nlayer, per_site=True)


#: Each check run on the raw document, with the function that runs it.
RAW_CHECKS: dict[str, Callable[[dict], Any]] = {
    "experimental_features": engine.check_public_mode_restrictions,
    "critical_physics_nulls": consistency_checks.critical_physics_findings,
    "site_gridiv_unique": structure_checks._evaluate_site_gridiv_unique,
    "vertical_layer_dimensions": _layers,
    "land_cover_fraction_fix": patches.plan_land_cover_fraction_patches.__wrapped__,
    "initial_state_temperatures": _temperatures,
    "seasonal_lai_albedo": _seasonal,
    "soilstore_initialisation": (
        patches.plan_soilstore_initialisation_patches.__wrapped__
    ),
    "rcmethod_capacity_fix": patches.plan_rcmethod_patches.__wrapped__,
    "disabled_scheme_nullification": (
        patches.plan_model_dependent_nullification_patches.__wrapped__
    ),
    "setpoint_cleanup": patches.plan_setpointmethod_patches.__wrapped__,
    "wwr_wall_window_cleanup": patches.plan_stebbsmethod_wwr_patches.__wrapped__,
}


def _run_raw_checks(
    data: dict, context: ValidationContext, recorder: _Recorder
) -> None:
    documents = {check: deepcopy(data) for check in RAW_CHECKS}
    dls_and_timezone = patches._plan_site_dls_and_tz_patches

    def dls_check(*args):
        with recorder.running("dls_timezone_fix"):
            dls_and_timezone(*args)

    with (
        _recording(recorder),
        mock.patch.object(patches, "_plan_site_dls_and_tz_patches", dls_check),
    ):
        for check, function in RAW_CHECKS.items():
            when = STATIC_RULE_CATALOGUE[check].when
            with recorder.running(check):
                if when is not None:
                    when(context.view)
                with suppress(ValueError):
                    function(_Recorded(documents[check], "", recorder))


# --- checks run on the built model ------------------------------------------


def _model_paths(root: BaseModel) -> dict[int, str]:
    """Return the path of every block of *root*, by object identity."""
    paths: dict[int, str] = {}

    def visit(node: Any, path: str) -> None:
        if isinstance(node, (list, tuple)):
            for item in node:
                visit(item, f"{path}.*")
        elif isinstance(node, BaseModel):
            paths[id(node)] = path
            for name, value in vars(node).items():
                visit(value, f"{path}.{name}" if path else name)

    visit(root, "")
    return paths


@contextmanager
def _recording_model(root: BaseModel, recorder: _Recorder) -> Iterator[None]:
    """Record every field taken from a block of *root*."""
    paths = _model_paths(root)
    plain = BaseModel.__getattribute__

    def recorded(self, name):
        if (
            name in type(self).model_fields
            and (path := paths.get(id(self))) is not None
        ):
            recorder.add(f"{path}.{name}" if path else name)
        return plain(self, name)

    BaseModel.__getattribute__ = recorded
    try:
        yield
    finally:
        del BaseModel.__getattribute__


def _run_model_checks(model: SUEWSConfig, recorder: _Recorder) -> None:
    with _recording_model(model, recorder):
        with recorder.running("land_cover_sum_kernel"):
            consistency_checks._collect_land_cover_sum_issues(model, {})
        with recorder.running("restart_readiness"):
            for preflight in (
                readiness._validate_unique_site_gridids,
                readiness._validate_streaming_output_preflight,
            ):
                with suppress(ValueError):
                    preflight(model)


# --- checks that load forcing -----------------------------------------------


def _run_forcing_checks(recorder: _Recorder) -> None:
    """Run the two forcing checks on the sample and its forcing file."""
    config = sample_with({})
    data = normalise.normalise_config(config).data
    model = SUEWSConfig.from_dict(config)
    path = Path(str(files("supy") / "sample_data" / "sample_config.yml"))
    with _recording(recorder), _recording_model(model, recorder):
        document_copy = _Recorded(data, "", recorder)
        with recorder.running("forcing_data"):
            errors, _ = structure_checks.validate_forcing_data(
                str(path),
                physics=document_copy["model"]["physics"],
                _preloaded_user_data=document_copy,
            )
        assert not errors
        # ``run_period`` builds the model and repeats the checks on it. The
        # options those ask a mapping for are recorded above.
        with (
            mock.patch.object(
                readiness,
                "_resolve_forcing_physics_inputs",
                lambda *_, **__: (model.model.physics, None),
            ),
            recorder.running("run_period"),
        ):
            *_, record = readiness._validate_effective_config_forcing_and_period(
                document_copy, path
            )
        assert not record.blocks


@dataclass(frozen=True)
class Observed:
    """What the checks asked for, by check."""

    ran: frozenset[str]
    fields: dict[str, set[str]]
    #: Blocks a check asked for without reading a field in them: it wants to
    #: know whether the block is there.
    blocks: dict[str, set[str]]


def observe(configs: Mapping[str, dict]) -> Observed:
    """Run every check that can run on *configs* and return what it read."""
    recorder = _Recorder()
    for config in configs.values():
        data = normalise.normalise_config(config).data
        context = plain_context(data)
        applying = applying_rules(context)
        context = _recorded_context(context, recorder)
        _run_registered_rules(context, applying, recorder)
        _run_raw_checks(data, context, recorder)
        try:
            model = SUEWSConfig.from_dict(config)
        except ValueError:
            continue
        _run_model_checks(model, recorder)
    _run_forcing_checks(recorder)
    fields = {check: recorder.reads[check] for check in recorder.ran}
    blocks = {
        check: {
            block
            for block in recorder.blocks[check]
            if not any(field.startswith(f"{block}.") for field in fields[check])
        }
        for check in recorder.ran
    }
    return Observed(frozenset(recorder.ran), fields, blocks)
