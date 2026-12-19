"""Configuration admission across YAML, Python, converter and live-model routes."""

from collections import (
    ChainMap,
    OrderedDict,
    UserDict,
    UserList,
    defaultdict,
    deque,
    namedtuple,
)
from collections.abc import Mapping, Sequence
from contextlib import suppress
import copy
from copy import deepcopy
from dataclasses import dataclass, fields, is_dataclass
from enum import Enum
from functools import partial
from hashlib import sha256
from importlib import import_module
from importlib.resources import files
import json
import os
from pathlib import Path
from types import MappingProxyType, MemberDescriptorType, SimpleNamespace
from unittest.mock import patch

from click.testing import CliRunner
from hypothesis import given, settings, strategies as st
import numpy as np
from pydantic import BaseModel, Field, ValidationError
import pytest
import yaml

from supy.cmd.schema_cli import cli as schema_cli
from supy.cmd.table_converter import convert_table_cmd
from supy.cmd.validate_config import cli
from supy.data_model.configuration import (
    CURRENT_SCHEMA_VERSION,
    update_yaml_schema_version,
)
from supy.data_model.configuration.frozen_schema import matching_releases
from supy.data_model.configuration.migration import SchemaMigrator
from supy.data_model.core import (
    _yaml_io,  # ruff: ignore[import-private-name]
    config as cfg_mod,
    field_names,
)
from supy.data_model.core._yaml_io import check_graph, detached_copy  # ruff: ignore[import-private-name]
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.physics_orthogonal import SpellingClashError
from supy.data_model.core.site import Site
from supy.data_model.validation import engine, readiness, validate_config
from supy.data_model.validation.pipeline import style_ledger
from supy.data_model.validation.pipeline.consistency_checks import validate_phase_c
from supy.data_model.validation.pipeline.document import ConfigDocument
from supy.data_model.validation.rules import readonly_model
from supy.util.converter import yaml_upgrade as yu
from supy.util.converter.soil_forcing import convert_soil_observation_files

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-MIGRATE", "C-VALID"),
]

# Parametrise by name only. Pytest must never render an expanded graph.
_GRAPH = {
    "cycle": "recursive alias",
    "selector": "recursive alias",
    "deep": "depth",
    "composer": "depth",
    "deep_cycle": "depth",
    "bomb": "repeated entries",
    "shared_sites": "repeated entries",
    "bad_label_cycle": "recursive alias",
    "snow_cycle": "recursive alias",
    "ohm_cycle": "recursive alias",
    "stebbs_cycle": "recursive alias",
}
_TEXT = (
    "load",
    "bounded",
    "style_text",
    "document_text",
    "path",
    "path_write",
    "direct_path",
    "from_yaml",
    "upgrade",
    "json",
    "table",
    "dev_json",
    "dev_table",
)
_MAPPING = (
    "style",
    "fallback",
    "document",
    "constructor",
    "mapping",
    "direct",
    "from_dict",
    "convert",
    "current",
    "migrate",
    "migrator",
)
_CONTROL = {"output_file": {"path": "old"}, "output": {"dir": "new"}}


def _input(case):
    cycle = {}
    cycle["value"] = cycle
    if case == "cycle":
        return cycle
    if case == "selector":
        return {"model": {"physics": {"soil_moisture": cycle}}}
    if case == "bad_label_cycle":
        return {"schema_version": [], "extra": cycle}
    if case == "shared_sites":
        site = {"properties": dict.fromkeys(range(1000), 0)}
        return {"sites": [site] * 1000}
    physics = {"snow": 0, "snow_use": 1}
    doc = {"schema_version": "2026.5", "model": {"physics": physics}}
    if case in {"composer", "deep", "deep_cycle"}:
        value = cycle if case == "deep_cycle" else []
        for _ in range(130 if case == "deep" else 1100):
            value = [value]
        (physics if case == "deep_cycle" else doc)["extra"] = value
    elif case == "bomb":
        value = [0]
        for _ in range(20):
            value = [value, value]
        doc["extra"] = value
    else:
        if case != "snow_cycle":
            doc["schema_version"] = "2026.6.dev24"
            doc["model"]["control"] = deepcopy(_CONTROL)
            doc["model"]["physics"] = (
                {"stebbs": {"enabled": False}, "stebbs_method": 2}
                if case == "stebbs_cycle"
                else {
                    "storage_heat": {"ohm": {"include_qf": False}},
                    "ohm_inc_qf": True,
                }
            )
        loop = []
        loop.append(loop)
        doc["extra"] = loop
    return doc


def _text(case, data):
    if case == "cycle":
        return "a: &a [*a]"
    if case in {"composer", "deep_cycle"}:
        body = "&loop [*loop]" if case == "deep_cycle" else "0"
        return (
            "model: {physics: {snow: 0, snow_use: 1}}\nextra: "
            + "[" * 1100
            + body
            + "]" * 1100
        )
    return yaml.safe_dump(data)


def _stored_children(node):
    yield vars(node)
    for cls in type(node).__mro__:
        for slot in vars(cls).values():
            if isinstance(slot, MemberDescriptorType):
                with suppress(AttributeError):
                    yield slot.__get__(node)


def _fingerprint(root):
    """Record every edge by identity without recursively comparing unsafe inputs."""
    pending = [root]
    edges = {}
    while pending:
        node = pending.pop()
        if id(node) in edges:
            continue
        if isinstance(node, _ChangingMapping):
            children = [node.sequence]
        elif isinstance(node, _Sequence):
            children = node.items
        elif isinstance(node, readonly_model.ReadOnlyModelProxy):
            children = [readonly_model._PROXY_STATE[id(node)][0]]
        elif isinstance(node, Mapping):
            children = [item for pair in node.items() for item in pair]
            if isinstance(node, defaultdict):
                children.append(node.default_factory)
        elif isinstance(node, (Sequence, set, frozenset)) and not isinstance(
            node, (str, bytes, bytearray)
        ):
            children = node
        elif isinstance(node, slice):
            children = [node.start, node.stop, node.step]
        elif isinstance(node, partial):
            children = [node.func, node.args, node.keywords]
        elif is_dataclass(node):
            children = [getattr(node, field.name) for field in fields(node)]
        elif isinstance(node, (BaseModel, _Box)):
            children = list(_stored_children(node))
        else:
            continue
        edges[id(node)] = tuple(map(id, children))
        pending.extend(children)
    return edges


def _forbid_work(monkeypatch):
    def unexpected(*args, **kwargs):
        pytest.fail("refused graph reached a downstream operation", pytrace=False)

    for module, name in (
        (cfg_mod, "_conversion_refusal"),
        (cfg_mod, "copy_admitted_data"),
        (_yaml_io, "deepcopy"),
        (engine, "_scan_entry"),
        (engine, "find_spelling_clashes"),
        (yu, "scan_entry_clashes"),
        (yu, "_run_migration"),
        (cfg_mod, "_soil_contract_conflicts"),
        (field_names, "nodes"),
        (style_ledger, "_walk_python_data"),
        (style_ledger, "_walk_yaml_node"),
        (yaml.SafeLoader, "construct_document"),
    ):
        monkeypatch.setattr(module, name, unexpected)


def _call(route, data, path, target, text):
    ledger = style_ledger.StyleLedger
    routes = {
        "load": lambda: cfg_mod.load_user_yaml(text),
        "bounded": lambda: yu.load_yaml_bounded(text),
        "standalone": lambda: ledger.from_yaml_text(text),
        "style_text": lambda: ledger.from_yaml_text(text, data={}),
        "style": lambda: ledger.from_mapping(data),
        "fallback": lambda: ledger.from_yaml_text("[", data=data),
        "document_text": lambda: ConfigDocument.from_text(text),
        "document": lambda: ConfigDocument.from_dict(data),
        "constructor": lambda: ConfigDocument(data, style_ledger=ledger.empty()),
        "from_dict": lambda: SUEWSConfig.from_dict(data),
        "from_yaml": lambda: SUEWSConfig.from_yaml(path),
        "convert": lambda: cfg_mod.convert_to_current_schema(data)[0],
        "current": lambda: yu.to_current_schema(data).document,
        "migrate": lambda: yu.migrate_document(data, "2026.6.5"),
        "migrator": lambda: SchemaMigrator().migrate(data),
        "upgrade": lambda: yu.upgrade_yaml(path, target),
        "direct": lambda: validate_phase_c(raw_data=data).issues,
        "direct_path": lambda: validate_phase_c(str(path)).issues,
    }
    if route in routes:
        return routes[route]()
    if route.endswith(("json", "table")):
        mode = "dev" if route.startswith("dev_") else "public"
        fmt = route.split("_")[-1]
        return CliRunner().invoke(cli, ["--mode", mode, "--format", fmt, str(path)])
    source = path if route.startswith("path") else data
    if route == "path_write":
        return validate_config(path, write_outputs=True).issues
    return validate_config(source).issues


def _one_error(issues, phase, reason):
    assert [(i.rule_id, i.yaml_path) for i in issues] == [
        ("invalid_document", None)
    ]
    assert issues[0].code == "document.invalid"
    assert issues[0].phase == phase and issues[0].severity == "ERROR"
    assert reason in issues[0].message
    assert "snow_use" not in issues[0].message


@pytest.mark.timeout(10)
@pytest.mark.parametrize("case", _GRAPH)
@pytest.mark.parametrize("route", _TEXT + _MAPPING)
def test_terminal_graph(route, case, tmp_path, monkeypatch):
    data = _input(case)
    text = _text(case, data) if route in _TEXT else ""
    if route in _MAPPING and case == "bomb":
        data = MappingProxyType(data)
    path, target = tmp_path / "in.yml", tmp_path / "out.yml"
    path.write_text(text, encoding="utf-8")
    before = _fingerprint(data)
    _forbid_work(monkeypatch)
    reason = _GRAPH[case]
    if route.startswith(("path", "mapping", "direct")):
        issues = _call(route, data, path, target, text)
        _one_error(
            issues, "A" if route in {"mapping", "path", "path_write"} else "C", reason
        )
    elif route.endswith(("json", "table")):
        result = _call(route, data, path, target, text)
        assert result.exit_code == 1 and reason in result.output
        assert "snow_use" not in result.output and "SPELLING_CLASH" not in result.output
        if route.endswith("table"):
            assert "invalid_document" in result.output
        if route.endswith("json"):
            errors = json.loads(result.stdout)["errors"]
            assert [(i["rule_id"], i["yaml_path"]) for i in errors] == [
                ("invalid_document", None)
            ]
    else:
        with pytest.raises(yu.GraphError, match=reason) as caught:
            _call(route, data, path, target, text)
        if route in {"bounded", "upgrade", "convert", "current", "migrate", "migrator"}:
            assert isinstance(caught.value, yu.YamlUpgradeError)
            assert isinstance(caught.value.__cause__, yu.GraphError)
    assert before == _fingerprint(data)
    assert path.read_text(encoding="utf-8") == text
    assert not target.exists()


@dataclass
class _Link:
    target: object


class _Box:
    def __init__(self, target):
        self.target = target


_BACK_EDGES = {
    "slice": slice,
    "dataclass": _Link,
    "plain": _Box,
    "frozenset": lambda m: frozenset({_Box(m)}),
    "default_factory": lambda m: defaultdict(partial(len, m)),
    "partial": lambda m: partial(len, m),
}


@pytest.mark.timeout(10)
@pytest.mark.parametrize(
    "route", ["model", "proxy", "freeze", "direct", "unwrap", "readiness"]
)
@pytest.mark.parametrize(
    "case", ["composer", "cycle", "model_cycle", "private", "slot", "nested_proxy", *_BACK_EDGES]
)
def test_live_graph(route, case, monkeypatch):
    class SlottedConfig(SUEWSConfig):
        __slots__ = ("payload",)

    model = (SlottedConfig if case == "slot" else SUEWSConfig).model_construct()
    source = model
    if route in {"proxy", "unwrap"}:
        source = readonly_model.freeze_model(model)
        # Corrupt the stored snapshot to exercise the independent unwrap boundary.
        model = readonly_model._PROXY_STATE[id(source)][0]
    if case in _BACK_EDGES:
        model.__pydantic_extra__ = {"link": _BACK_EDGES[case](model)}
    elif case == "private":
        model.__pydantic_private__ = {"_secret": model}
    elif case == "slot":
        SlottedConfig.payload.__set__(model, model)
    elif case == "nested_proxy":
        proxy = readonly_model.freeze_model(SUEWSConfig.model_construct())
        inner = readonly_model._PROXY_STATE[id(proxy)][0]
        inner.__pydantic_extra__ = {"loop": inner}
        model.__pydantic_extra__ = {"nested": proxy}
    else:
        extra = model if case == "model_cycle" else _input(case)
        model.__pydantic_extra__ = {"extra": extra}
    before = _fingerprint(model)
    _forbid_work(monkeypatch)
    reason = "depth" if case == "composer" else "recursive alias"
    if route == "readiness":

        def forbidden(*args, **kwargs):
            pytest.fail("runtime check after graph refusal")

        monkeypatch.setattr(SUEWSConfig, "validate_for_engine", forbidden)
        for helper in (
            "_check_sim_run_period",
            "_check_sim_forcing",
            "_check_sim_restart",
            "_probe_backend_readiness",
        ):
            monkeypatch.setattr(readiness, helper, forbidden)
        sim = SimpleNamespace(_config=model, _df_forcing=object(), _checkpoint=object())
        report = readiness.assess_simulation_readiness(sim)
        _one_error(report.issues, "A", reason)
        assert [phase.phase for phase in report.phases] == ["A"]
    elif route == "unwrap":
        with pytest.raises(yu.GraphError, match=reason):
            source.unwrap_copy()
    elif route == "freeze":
        with pytest.raises(yu.GraphError, match=reason):
            readonly_model.freeze_model(model)
    elif route == "direct":
        _one_error(validate_phase_c(raw_data=model).issues, "C", reason)
    else:
        _one_error(validate_config(source).issues, "A", reason)
    assert before == _fingerprint(model)


@pytest.mark.timeout(10, method="signal")
def test_selector_terminates():
    data = _input("selector")
    before = _fingerprint(data)
    with pytest.raises(ValidationError):
        SUEWSConfig.model_validate(data)
    assert (
        cfg_mod._soil_selector_code(data["model"]["physics"]["soil_moisture"]) is None
    )
    assert before == _fingerprint(data)


@pytest.mark.parametrize(
    "route", ["convert", "current", "migrate", "migrator", "from_dict"]
)
@pytest.mark.parametrize(
    "case,reason", [("clash", "output_file"), ("tuple", r"sites\[0\]")]
)
def test_frozen_and_plain_refusals_match(route, case, reason, tmp_path):
    path, target = tmp_path / "in.yml", tmp_path / "out.yml"
    plain = {"schema_version": "2026.5"}
    if case == "clash":
        plain["model"] = {"control": deepcopy(_CONTROL)}
    else:
        plain["sites"] = [None]
    before = deepcopy(plain)
    text = yaml.safe_dump(plain)
    path.write_text(text, encoding="utf-8")
    frozen = MappingProxyType(plain) if case == "clash" else {**plain, "sites": (None,)}
    messages = []
    for data in (plain, frozen):
        with pytest.raises((ValueError, yu.YamlUpgradeError), match=reason) as caught:
            _call(route, data, path, target, text)
        messages.append(str(caught.value))
        assert plain == before and not target.exists()
    assert messages[0] == messages[1]


def test_label_before_dispatch(monkeypatch):
    data = {"schema_version": []}
    before = deepcopy(data)
    _forbid_work(monkeypatch)
    with pytest.raises(yu.YamlUpgradeError, match="schema_version"):
        SchemaMigrator().migrate(data)
    assert data == before


def test_independent_sites():
    text = "sites:\n" + "".join(f"- gridiv: {i}\n" for i in range(160))
    assert cfg_mod.load_user_yaml(text, limit=0)["sites"] == [
        {"gridiv": i} for i in range(160)
    ]


_INDEPENDENT_SITE_SCALARS = {
    "lat": 51.5,
    "lng": -0.1,
    "alt": 40.0,
    "timezone": 0,
    "surfacearea": 100.0,
    "z": 40.0,
    "z0m_in": 1.0,
    "zdm_in": 5.0,
    "pipecapacity": 100.0,
    "runofftowater": 0.1,
}


def _admitted_input(case, site_count=12):
    data = {"schema_version": "2026.6.5"}
    if case == "label":
        data["schema_version"] = []
    elif case == "sites":
        data["sites"] = {}
    elif case == "tuple":
        data["sites"] = (None,)
    elif case == "clash":
        data["model"] = {"control": deepcopy(_CONTROL)}
    else:
        data["sites"] = [
            {"gridiv": i, "properties": dict(_INDEPENDENT_SITE_SCALARS)}
            for i in range(site_count)
        ]
    return data


def _assert_capture(route, case, call, text, before):
    result = call()
    if route in {"style", "style_text", "fallback"}:
        paths = {"schema_version"}
        if case == "clash":
            paths.update({
                "model",
                "model.control",
                "model.control.output",
                "model.control.output.dir",
                "model.control.output_file",
                "model.control.output_file.path",
            })
        elif case != "label":
            paths.add("sites")
            if case == "independent":
                for i in range(len(before["sites"])):
                    paths.update({
                        f"sites[{i}]",
                        f"sites[{i}].gridiv",
                        f"sites[{i}].properties",
                        *(
                            f"sites[{i}].properties.{key}"
                            for key in _INDEPENDENT_SITE_SCALARS
                        ),
                    })
        assert set(result.paths()) == paths
    elif route in {"document", "constructor", "document_text"}:
        assert result.data == (
            yaml.safe_load(text) if route == "document_text" else before
        )
    else:
        assert result == yaml.safe_load(text)


def _assert_cli(route, case, call, monkeypatch):
    rendered = []
    if route.endswith("table"):
        command = import_module("supy.cmd.validate_config")
        render = command._render_pipeline_result

        def record(phases, *args, **kwargs):
            rendered.extend((i.rule_id, i.yaml_path) for p in phases for i in p.issues)
            return render(phases, *args, **kwargs)

        monkeypatch.setattr(command, "_render_pipeline_result", record)
    result = call()
    assert result.exit_code == 1
    assert "INVALID_DOCUMENT" not in result.output
    assert "document.invalid" not in result.output
    if route.endswith("json"):
        errors = json.loads(result.stdout)["errors"]
        rendered = [(i["rule_id"], i["yaml_path"]) for i in errors]
    else:
        assert "[X] Validation failed" in result.stdout
        assert "Readiness: cannot_run" in result.stdout
        if case == "clash":
            assert result.stdout.count("spelling_clash") == 1
            assert "output_file" in result.stdout
    assert rendered.count(_expected_issue(case, route)) == 1


def _expected_issue(case, route):
    direct = route.startswith("direct")
    if case == "sites":
        return "pydantic_model", "sites"
    if case == "independent":
        if direct:
            return "default_applied", "name"
        return "schema_completeness", "model.physics.net_radiation"
    if direct:
        return "pydantic_model", None
    if case == "clash":
        return "spelling_clash", "model.control.output_file"
    return "schema_version", "schema_version"


@pytest.mark.parametrize("route", _TEXT + _MAPPING)
@pytest.mark.parametrize("case", ["label", "sites", "tuple", "clash", "independent"])
def test_admitted_inputs(route, case, tmp_path, monkeypatch):
    """Raw capture accepts these graphs. Semantic readers also check their content."""
    _check_admitted_input(route, case, tmp_path, monkeypatch, site_count=12)


@pytest.mark.parametrize(
    "route",
    [
        "from_yaml",
        "from_dict",
        "upgrade",
        "style",
        pytest.param("path", marks=pytest.mark.medium),
    ],
)
def test_admitted_160_independent_sites(route, tmp_path, monkeypatch):
    """Exercise large, non-aliased graphs through each family of readers."""
    _check_admitted_input(route, "independent", tmp_path, monkeypatch, site_count=160)


def _check_admitted_input(route, case, tmp_path, monkeypatch, *, site_count):
    data = _admitted_input(case, site_count)
    path, target = tmp_path / "in.yml", tmp_path / "out.yml"
    before = deepcopy(data)
    text = yaml.safe_dump(data)
    path.write_text(text, encoding="utf-8")
    source = MappingProxyType(data) if case == "clash" else data

    def call():
        return _call(route, source, path, target, text)

    if route in {
        "style",
        "style_text",
        "fallback",
        "document",
        "constructor",
        "document_text",
        "load",
        "bounded",
    }:
        _assert_capture(route, case, call, text, before)
    elif route in {
        "convert",
        "current",
        "migrate",
        "migrator",
        "upgrade",
        "from_yaml",
        "from_dict",
    }:
        if case == "independent" and route in {"from_yaml", "from_dict"}:
            assert [site.gridiv for site in call().sites] == list(range(site_count))
        elif case in {"sites", "independent"} and route not in {
            "from_yaml",
            "from_dict",
        }:
            result = call()
            if route == "upgrade":
                result = cfg_mod.load_user_yaml(target.read_text(encoding="utf-8"))
            assert [s["gridiv"] for s in result["sites"]] == [
                s["gridiv"] for s in before["sites"]
            ]
            if case == "sites":
                assert result["sites"] == {} and result["sites"] is not data["sites"]
        else:
            reason = {
                "sites": "list_type",
                "label": "schema_version",
                "tuple": r"sites\[0\]",
                "clash": "output_file",
            }[case]
            with pytest.raises((ValueError, yu.YamlUpgradeError), match=reason):
                call()
            assert not target.exists()
    elif route.endswith(("json", "table")):
        _assert_cli(route, case, call, monkeypatch)
    else:
        issues = call()
        assert not any(
            i.code in {"document.invalid", "validator.internal_error"} for i in issues
        )
        assert [(i.rule_id, i.yaml_path) for i in issues].count(_expected_issue(case, route)) == 1
        if case not in {"sites", "independent"}:
            key = {
                "label": "schema_version",
                "tuple": "sites[0]",
                "clash": "output_file",
            }[case]
            assert any(key in i.message for i in issues)
    assert data == before and path.read_text(encoding="utf-8") == text


class _Sequence(Sequence):
    def __init__(self, items=()):
        self.items = list(items)
        self.reads = 0

    def __len__(self):
        return len(self.items)

    def __getitem__(self, index):
        return self.items[index]

    def __iter__(self):
        self.reads += 1
        return iter(self.items)

    def append(self, item):
        self.items.append(item)


@pytest.mark.parametrize("factory", [UserList, deque, _Sequence])
@pytest.mark.parametrize("route", ["check", "detach", "style"])
def test_sequence_cycle(route, factory, monkeypatch):
    loop = factory()
    loop.append(loop)
    monkeypatch.setattr(copy, "deepcopy", lambda *_: pytest.fail("premature copy"))
    calls = {
        "check": check_graph,
        "detach": lambda data: detached_copy(data, copy_leaf=copy.deepcopy),
        "style": style_ledger.StyleLedger.from_mapping,
    }
    with pytest.raises(yu.GraphError, match="recursive alias"):
        calls[route]({"extra": loop})


@pytest.mark.parametrize("factory", [UserList, deque, _Sequence])
def test_sequence_limits(factory):
    assert isinstance(factory(), Sequence)
    shared = factory([0])
    with pytest.raises(yu.GraphError, match="repeated entries"):
        detached_copy([shared, shared], limit=1)
    result = detached_copy([shared, shared], limit=2)
    assert result == [[0], [0]] and result[0] is not result[1]
    assert type(result[0]) is list
    value = 0
    for _ in range(129):
        value = factory([value])
    with pytest.raises(yu.GraphError, match="depth"):
        check_graph(value)


class _ChangingMapping(Mapping):
    def __init__(self):
        self.reads = 0
        self.sequence = _Sequence([7])

    def __iter__(self):
        return iter(["extra"])

    def __len__(self):
        return 1

    def __getitem__(self, key):
        assert key == "extra"
        self.reads += 1
        if self.reads > 2:
            pytest.fail("revisited a cyclic mapping")
        return self.sequence if self.reads == 1 else self


class _Once(dict):
    reads = 0

    def items(self):
        self.reads += 1
        if self.reads > 1:
            pytest.fail("second read of caller mapping")
        return super().items()


@pytest.mark.parametrize("route", [
    "detach", "style", "document", "constructor", "convert", "from_dict", "mapping",
    "freeze", "model", "direct", "embedded", "readiness",
])
def test_single_capture(route, monkeypatch):
    if route in {"convert", "from_dict", "mapping"}:
        data = _Once(_admitted_input("clash"))
        refusal = cfg_mod._conversion_refusal
        seen = []

        def record(where, captured, exc):
            assert type(captured) is dict and captured is not data
            seen.append(captured)
            return refusal(where, captured, exc)

        monkeypatch.setattr(cfg_mod, "_conversion_refusal", record)
        if route == "mapping":
            assert [i.rule_id for i in validate_config(data).issues].count(
                "spelling_clash"
            ) == 1
        else:
            with pytest.raises(ValueError, match="output_file"):
                _call(route, data, None, None, "")
            if route == "convert":
                assert seen == [data]
        assert data.reads == 1
        return
    if route in {"freeze", "model", "direct", "embedded", "readiness"}:
        def guard(value, *args, **kwargs):
            assert not isinstance(value, BaseModel)
            return check_graph(value, *args, **kwargs)

        for module in (_yaml_io, readonly_model, engine, import_module(validate_phase_c.__module__)):
            if hasattr(module, "check_graph"):
                monkeypatch.setattr(module, "check_graph", guard)
        stateful = _ChangingMapping()
        model = SUEWSConfig()
        model.__pydantic_private__ = {"_p": MappingProxyType(stateful)}
        if route == "freeze":
            readonly_model.freeze_model(model)
        elif route == "readiness":
            seen = []

            def check(snapshot):
                seen.append(snapshot)
                assert snapshot is not model

            monkeypatch.setattr(SUEWSConfig, "validate_for_engine", check)
            readiness.assess_simulation_readiness(SimpleNamespace(_config=model))
            assert seen and all(item is not model for item in seen)
        elif route == "embedded":
            result = detached_copy({"model": model})
            assert result["model"] is not model
        elif route == "model":
            assert not any(i.rule_id == "invalid_model_state" for i in validate_config(model).issues)
        else:
            assert [i.rule_id for i in validate_phase_c(raw_data=model).issues] == [
                "yaml_not_mapping"
            ]
        assert (stateful.reads, stateful.sequence.reads) == (1, 1)
        return
    _check_shared_mapping(route)


def _check_shared_mapping(route):
    source = _ChangingMapping()
    data = {"a": source, "b": source}
    if route == "style":
        assert style_ledger.StyleLedger.from_mapping(data).paths() == (
            "a",
            "a.extra",
            "b",
            "b.extra",
        )
    else:
        if route == "detach":
            result = detached_copy(data)
        elif route == "constructor":
            result = ConfigDocument(data).data
        else:
            result = ConfigDocument.from_dict(data).data
        assert result == {"a": {"extra": [7]}, "b": {"extra": [7]}}
        assert result["a"]["extra"] is not result["b"]["extra"]
    assert (source.reads, source.sequence.reads) == (1, 1)


@pytest.mark.parametrize("label", ["2026.5", '"2026.5"'])
@pytest.mark.parametrize("sites", ["17", '"invalid"', "{gridiv: 1}"])
@pytest.mark.parametrize(
    "route", ["from_yaml", "from_dict", "direct", "mapping", "path"]
)
def test_malformed_sites(route, label, sites, tmp_path):
    text = f"schema_version: {label}\nsites: {sites}\n"
    path = tmp_path / "in.yml"
    path.write_text(text, encoding="utf-8")
    data = yaml.safe_load(text)
    if route.startswith("from_"):
        with pytest.raises(ValueError, match="list_type") as caught:
            _call(route, data, path, None, text)
        assert "sites" in str(caught.value)
        assert "string_type" not in str(caught.value)
    else:
        issues = _call(route, data, path, None, text)
        quoted = {**data, "schema_version": "2026.5"}
        other = _call("mapping" if route == "path" else route, quoted, path, None, text)
        assert [(i.code, i.yaml_path, i.message) for i in issues] == [
            (i.code, i.yaml_path, i.message) for i in other
        ]
        assert not any(
            i.code == "value.wrong_type" and "valid string" in i.message for i in issues
        )
        expected = (
            [("site_structure", "sites")]
            if route in {"mapping", "path"} and not isinstance(data["sites"], dict)
            else [("pydantic_model", "sites")]
        )
        site_issues = [i for i in issues if i.yaml_path == "sites"]
        assert [(i.rule_id, i.yaml_path) for i in site_issues] == expected
        if expected == [("site_structure", "sites")]:
            assert "pydantic_model" in site_issues[0].also_reported_by
        assert not any(i.code == "validator.internal_error" for i in issues)
    assert data == yaml.safe_load(text)


def test_older_schema_graph(tmp_path):
    path = tmp_path / "in.yml"
    path.write_text("a: &a [*a]", encoding="utf-8")
    result = CliRunner().invoke(
        cli,
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "--format",
            "json",
            str(path),
        ],
    )
    assert result.exit_code == 1
    errors = json.loads(result.stdout)["errors"]
    assert [(i["issue_code"], i["yaml_path"], i["file"], i["code_name"]) for i in errors] == [
        (
            "document.invalid",
            None,
            str(path),
            "VALIDATION_FAILED",
        )
    ]
    assert "recursive alias" in errors[0]["message"]


@pytest.mark.parametrize("merge", ["*model", "[*model]", "[*other, *model]"])
def test_self_merge(merge):
    text = f"other: &other {{k: 1}}\nmodel: &model\n  <<: {merge}\n  name: example"
    expected = {"name": "example"}
    if "*other" in merge:
        expected["k"] = 1
    limit = 5 if "*other" in merge else 2
    assert cfg_mod.load_user_yaml(text, limit=limit) == {
        "other": {"k": 1},
        "model": expected,
    }
    with pytest.raises(yu.GraphError, match="repeated entries"):
        cfg_mod.load_user_yaml(text, limit=limit - 1)


@pytest.mark.parametrize(
    "body",
    [
        "<<: [{nested: *model}]",
        "<<: [&other {<<: *model}]",
        "<<: &sources [*model]\n  ordinary: *sources",
    ],
)
def test_real_merge_cycle(body):
    with pytest.raises(yu.GraphError, match="recursive alias"):
        cfg_mod.load_user_yaml(f"model: &model\n  {body}")


@pytest.mark.parametrize("method", ["revalidate", "to_yaml", "validate_for_engine"])
@pytest.mark.parametrize("case", ["cycle", "deep"])
def test_live_export(method, case, tmp_path, monkeypatch):
    if method == "validate_for_engine":
        # Reach revalidation after the engine's validated-site checks.
        model = SUEWSConfig.from_yaml("test/fixtures/release_configs/2026.6.5.yml")
        model.__pydantic_extra__ = {"link": _input(case)}
    else:
        model = SUEWSConfig()
        model.sites.append(model.sites if case == "cycle" else _input(case))
    if case == "deep":
        def forbidden(*args, **kwargs):
            pytest.fail("over-depth model reached provenance traversal")

        monkeypatch.setattr(cfg_mod.exit_gate, "provenance_dump", forbidden)
    target = tmp_path / "export.yml"
    with pytest.raises(yu.GraphError, match=_GRAPH[case]):
        if method == "to_yaml":
            model.to_yaml(str(target))
        else:
            getattr(model, method)()
    assert not target.exists()


@pytest.mark.parametrize("route", ["engine", "phase_c", "readiness"])
@pytest.mark.parametrize("kind", ["released", "strided"])
def test_unsupported_view(route, kind, monkeypatch):
    model = SUEWSConfig()
    view = memoryview(b"data")[::2]
    if kind == "released":
        view.release()
    model.__pydantic_extra__ = {"view": view}
    if route == "readiness":
        def forbidden(*args, **kwargs):
            pytest.fail("runtime check after invalid model state")

        monkeypatch.setattr(SUEWSConfig, "validate_for_engine", forbidden)
        sim = SimpleNamespace(_config=model, _df_forcing=None, _checkpoint=None)
        report = readiness.assess_simulation_readiness(sim)
    elif route == "engine":
        report = validate_config(model)
    else:
        report = validate_phase_c(raw_data=model)
    phase = "C" if route == "phase_c" else "A"
    _one_error(report.issues, phase, "memoryview")


@pytest.mark.parametrize("route", ["api", "cli"])
@pytest.mark.parametrize("clash", [False, True])
def test_staged_malformed_sites(route, clash, tmp_path):
    path = tmp_path / "in.yml"
    text = "schema_version: 2026.5 # retain this comment\nsites: 17\n"
    if clash:
        text += "model: {control: {output_file: {path: old}, output: {dir: new}}}\n"
    path.write_text(text, encoding="utf-8")
    if route == "api":
        report = validate_config(path, write_outputs=True)
        rule_ids = [i.rule_id for i in report.errors]
        assert any(
            i.code == "value.wrong_type"
            and i.yaml_path == "sites"
            and "pydantic_model" in (i.rule_id, *i.also_reported_by)
            for i in report.errors
        )
        assert not any(
            i.code == "value.wrong_type" and "valid string" in i.message
            for i in report.errors
        )
    else:
        result = CliRunner().invoke(cli, ["--format", "json", str(path)])
        assert result.exit_code == 1
        errs = json.loads(result.stdout)["errors"]
        rule_ids = [i["rule_id"] for i in errs]
        assert any(
            i.get("yaml_path") == "sites" and i.get("rule_id") == "site_structure"
            for i in errs
        ), errs
        assert any(
            i.get("yaml_path") == "sites"
            and (
                i["rule_id"] == "pydantic_model"
                or "pydantic_model" in (i.get("also_reported_by") or ())
            )
            for i in json.loads(result.stdout)["data"]["validation_report"]["findings"]
        )
    assert rule_ids.count("spelling_clash") == int(clash)
    assert path.read_text(encoding="utf-8") == text
    [published] = tmp_path.glob("updated*.yml")
    assert published.read_text(encoding="utf-8").endswith(text)


def test_generic_cycle():
    class Generic(BaseModel):
        link: object = None

    model = Generic()
    model.link = model
    assert cfg_mod.convert_to_current_schema(model)[0] is model
    detached = readonly_model.freeze_model(model).unwrap_copy()
    assert detached is not model and detached.link is detached


@pytest.mark.parametrize("factory", [list, UserList, deque])
def test_conversion_root(factory):
    root = factory()
    assert cfg_mod.convert_to_current_schema(root)[0] is root
    root.append(root)
    with pytest.raises(yu.YamlGraphError, match="recursive alias"):
        cfg_mod.convert_to_current_schema(root)


@pytest.mark.timeout(10)
@pytest.mark.parametrize("route", ["load", "bounded", "style_text", "document_text", "path", "json"])
@pytest.mark.parametrize("kind", ["flat", "sequence", "nested"])
def test_merge_depth(route, kind, tmp_path):
    text = ""
    for index in range(12 if kind == "nested" else 1):
        indent = "  " * index
        ref = f"*m{index}"
        if kind == "sequence":
            ref = f"[{ref}]"
        text += indent + ("<<:" if index else "model:") + f" &m{index}\n"
        text += f"{indent}  <<: {ref}\n" * (100 if kind == "nested" else 1100)
    path = tmp_path / "in.yml"
    path.write_text(text, encoding="utf-8")
    if route == "path":
        _one_error(validate_config(path).issues, "A", "depth")
    elif route == "json":
        result = _call(route, None, path, None, text)
        assert result.exit_code == 1
        errors = json.loads(result.stdout)["errors"]
        assert [(i["rule_id"], i["yaml_path"]) for i in errors] == [
            ("invalid_document", None)
        ]
        assert "depth" in errors[0]["message"]
    else:
        with pytest.raises(yu.GraphError, match="depth"):
            _call(route, None, path, None, text)


@pytest.mark.timeout(10)
def test_merge_width():
    text = "model: &m\n  <<: [" + ", ".join(["*m"] * 3000) + "]"
    assert cfg_mod.load_user_yaml(text) == {"model": {}}


@pytest.mark.timeout(10)
def test_merge_sibling():
    text = "model: &m\n" + "  <<: *m\n" * 100 + "  <<: {k: 1}"
    with pytest.raises(yu.GraphError, match="repeated entries"):
        cfg_mod.load_user_yaml(text)


@pytest.mark.parametrize("route", ["load", "style_text"])
def test_constructed_duplicate(route):
    with pytest.raises(_yaml_io.DuplicateKeyError, match="duplicate key at name"):
        _call(route, None, None, None, "name: first\n? !!str {=: name}\n: second")


@pytest.mark.parametrize("route", ["load", "standalone", "style_text", "document_text", "path", "json"])
@pytest.mark.parametrize("value", [
    "!!bool invalid", '!!int ""', "!!timestamp invalid", "!!int invalid",
    "!!seq invalid", "!!map invalid", "!!binary a", "!!binary 'Y!Q=='",
])
def test_malformed_tag(route, value, tmp_path):
    text = f"name: {value}"
    path = tmp_path / "in.yml"
    path.write_text(text, encoding="utf-8")
    if route == "path":
        [issue] = validate_config(path).issues
        assert issue.rule_id == "yaml_parse_error" and "scalar" in issue.message
    elif route == "json":
        result = _call(route, None, path, None, text)
        assert result.exit_code == 1
        [error] = json.loads(result.stdout)["errors"]
        assert error["code"] == 2004
        assert error["code_name"] == "INVALID_YAML"
        assert error["issue_code"] == "document.yaml_syntax"
        assert "scalar" in error["message"]
    else:
        with pytest.raises(_yaml_io.InvalidScalarError) as caught:
            _call(route, None, path, None, text)
        assert caught.value.problem_mark.column == 6


def test_tuple_key():
    key = ("profile", (1, 2))
    copied = next(iter(detached_copy({key: 1})))
    assert copied == key and copied is not key and copied[1] is not key[1]


def test_sequence_key():
    key = _Sequence([1])
    with pytest.raises(yu.GraphError, match="key"):
        detached_copy({_Sequence([1]): 1})
    _one_error(validate_config({key: 1}).issues, "A", "key")
    assert key.reads == 1


def test_identity_member():
    _one_error(validate_config({"extra": {_Box(1)}}).issues, "A", "key")


def test_older_table(tmp_path):
    path = tmp_path / "in.yml"
    path.write_text("a: &a [*a]", encoding="utf-8")
    result = CliRunner().invoke(
        cli, ["--dry-run", "--schema-version", "2026.5",
              "--format", "table", str(path)], terminal_width=140,
    )
    assert result.exit_code == 1
    assert result.stdout.count("document.invalid") == 1


def test_experimental_table(tmp_path):
    data = _admitted_input("clash")
    data["model"]["physics"] = {"stebbs": {"value": 1}}
    path = tmp_path / "in.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    result = CliRunner().invoke(cli, ["--stop-on-error", "--format", "table", str(path)])
    assert result.exit_code == 1
    assert "Values written in two places" in result.stdout
    assert result.stdout.count("spelling_clash") == 1


@pytest.mark.parametrize("model_first", [True, False])
def test_shared_model_edge(model_first):
    stateful = _ChangingMapping()
    model = SUEWSConfig()
    model.__pydantic_private__ = {"_p": stateful}
    data = [model, stateful] if model_first else [stateful, model]
    copied = detached_copy(data)
    outside = copied[int(model_first)]
    inside = copied[int(not model_first)].__pydantic_private__["_p"]
    assert inside == outside == {"extra": [7]}
    assert inside is not outside
    assert (stateful.reads, stateful.sequence.reads) == (1, 1)


@pytest.mark.parametrize("route", ["raw", "proxy", "embedded", "validator", "dataclass"])
def test_r17_duplicate_mapping(route):
    class MultiValue(dict):
        def items(self):
            return [*super().items(), ("tstep", 600)]

    control = MultiValue(tstep=300)
    data = {"model": {"control": control}}
    reason = "Duplicate mapping key 'tstep'"
    if route == "validator":
        _one_error(validate_config(data).issues, "A", reason)
        return
    if route == "proxy":
        data["model"]["control"] = MappingProxyType(control)
    elif route == "dataclass":
        data["model"]["control"] = dataclass(init=False)(MultiValue)(tstep=300)
    elif route == "embedded":
        model = SUEWSConfig()
        model.__pydantic_private__ = {"_p": control}
        data = {"model": model}
    with pytest.raises(_yaml_io.GraphError, match=reason):
        detached_copy(data)


@pytest.mark.parametrize("model_first", [True, False])
@pytest.mark.parametrize("edge", ["factory", "attribute", "slot", "chain"])
def test_r17_shared_model_edge(model_first, edge):
    class Slotted(dict):
        __slots__ = ("target",)

    data = []
    if edge == "factory":
        stateful = defaultdict(partial(len, data))
    elif edge == "chain":
        # The first entry hides the second from items().
        stateful = ChainMap({"key": 1}, {"key": data})
    else:
        stateful = Slotted() if edge == "slot" else _Once()
        stateful.target = data
    model = SUEWSConfig()
    model.__pydantic_private__ = {"_p": stateful}
    data.extend([model, stateful] if model_first else [stateful, model])
    with pytest.raises(_yaml_io.GraphError, match="recursive alias"):
        detached_copy(data)


@pytest.mark.parametrize("model_first", [True, False])
def test_r17_valid_shared_defaultdict(model_first):
    stateful = defaultdict(list, extra=[7])
    model = SUEWSConfig()
    model.__pydantic_private__ = {"_p": stateful}
    copied = detached_copy([model, stateful] if model_first else [stateful, model])
    outside = copied[int(model_first)]
    inside = copied[int(not model_first)].__pydantic_private__["_p"]
    assert type(outside) is dict
    assert inside.default_factory is list
    assert inside == outside == {"extra": [7]}
    assert inside["extra"] is not outside["extra"]


@pytest.mark.parametrize("route", ["revalidate", "readiness"])
@pytest.mark.parametrize("shape", ["deep", "shared", "bounded"])
def test_r17_live_label(route, shape):
    class Leaf:
        def __repr__(self):
            raise RecursionError("expanded the shared label")

    # Stop an unsafe repr on the first leaf rather than expanding 2**40 paths.
    label = Leaf() if shape == "shared" and route == "revalidate" else None
    for _ in range({"deep": 2000, "shared": 40, "bounded": 12}[shape]):
        label = [label] if shape == "deep" else [label, label]
    model = SUEWSConfig().model_copy(update={"schema_version": label})
    if route == "revalidate":
        with pytest.raises(ValueError, match="valid string, got <list>"):
            model.revalidate()
    else:
        report = readiness.assess_simulation_readiness(SimpleNamespace(_config=model))
        if shape == "bounded":
            [error] = report.errors
            assert error.rule_id == "schema_version"
            assert "valid string, got <list>" in error.message
        else:
            _one_error(report.errors, "A", "depth" if shape == "deep" else "repeated entries")


def test_hashable_single_capture():
    class Key:
        pass

    stateful = _Once(k=1)
    key = Key()
    key.target = MappingProxyType(stateful)
    model = SUEWSConfig()
    model.__pydantic_private__ = {"_keys": {key}}
    readonly_model.freeze_model(model)
    assert stateful.reads == 1


def test_readiness_refuses_live_label(monkeypatch):
    def forbidden(*args, **kwargs):
        pytest.fail("runtime check after live label refusal")

    monkeypatch.setattr(SUEWSConfig, "validate_for_engine", forbidden)
    for helper in (
        "_check_sim_run_period", "_check_sim_forcing",
        "_check_sim_restart", "_probe_backend_readiness",
    ):
        monkeypatch.setattr(readiness, helper, forbidden)
    model = SUEWSConfig().model_copy(update={"schema_version": "2026.5"})
    sim = SimpleNamespace(_config=model, _df_forcing=object(), _checkpoint=object())
    report = readiness.assess_simulation_readiness(sim)
    assert [issue.rule_id for issue in report.errors] == ["schema_version"]


def test_literal_sequence_key():
    block = {"building_name": "old", "archetype_name": "new"}
    data = {"sites": {"[]": {"properties": {"building_archetype": block}}}}
    report = validate_config(data)
    assert any(
        issue.code == "value.wrong_type" and "valid list" in issue.message
        for issue in report.errors
    )
    assert not any(issue.rule_id == "spelling_clash" for issue in report.errors)


def test_compound_duplicate():
    with pytest.raises(_yaml_io.DuplicateKeyError) as caught:
        cfg_mod.load_user_yaml("? !!str {=: name, x: 1, x: 2}\n: second")
    assert caught.value.first_mark.column == 18
    assert caught.value.duplicate_mark.column == 24


@pytest.fixture
def release_matchers(request):
    """Compile every release's input matcher before an unlabelled migrator case.

    ``SchemaMigrator`` given a document with no ``schema_version`` tests it
    against every release, and the first such call in a process compiles all
    of their input schemas (about 10 CPU-s here, 20 on the CI reference
    runner; cached per process afterwards). That cost belongs to the cache,
    not to the case that reaches it first on its xdist worker, so it is paid
    here, in fixture setup. Only those cases ask for it: no other test in
    this file compiles more than one release, and the tests with a short
    ``timeout`` never pay it.
    """
    params = request.node.callspec.params
    if params["route"] == "migrator" and params["label"] is None:
        matching_releases({}, None)


@pytest.mark.usefixtures("release_matchers")
@pytest.mark.parametrize("label", ["2026.5", CURRENT_SCHEMA_VERSION, None])
@pytest.mark.parametrize("output", [None, "x", [], {"dir": "new"}])
@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("route", [
    "from_dict", "from_yaml", "upgrade", "migrate", "current", "migrator", "mapping", "json",
])
def test_output_competitor(route, reverse, output, label, tmp_path, monkeypatch):
    control = {"output_file": {"path": "results"}, "output": output}
    if reverse:
        control = dict(reversed(control.items()))
    data = {"model": {"control": control}}
    if label is not None:
        data["schema_version"] = label
    path, target = tmp_path / "in.yml", tmp_path / "out.yml"
    text = yaml.safe_dump(data, sort_keys=False)
    path.write_text(text, encoding="utf-8")
    target.write_bytes(b"existing\r\n")

    migrate = yu.apply_migration_handler

    def check_ranked(handler, cfg, **kwargs):
        # Validation migrates only the winner, even if its shape is invalid.
        assert route in {"mapping", "json"} and label == "2026.5"
        assert cfg["model"]["control"] == {"output": output}
        return migrate(handler, cfg, **kwargs)

    monkeypatch.setattr(yu, "apply_migration_handler", check_ranked)
    if route == "json":
        result = _call(route, None, path, None, text)
        assert result.exit_code == 1
        errors = json.loads(result.stdout)["errors"]
        assert [i["yaml_path"] for i in errors if i["rule_id"] == "spelling_clash"] == [
            "model.control.output_file"
        ]
    elif route == "mapping":
        issues = validate_config(data).errors
        assert [i.yaml_path for i in issues if i.rule_id == "spelling_clash"] == [
            "model.control.output_file"
        ]
    else:
        with pytest.raises((ValueError, yu.YamlUpgradeError), match="output_file"):
            if route == "migrate":
                yu.migrate_document(data, label or CURRENT_SCHEMA_VERSION)
            else:
                _call(route, data, path, target, text)
    assert target.read_bytes() == b"existing\r\n"
    [clash] = engine.find_spelling_clashes(data, schema=label or "")
    assert (clash.path, clash.keep) == ("model.control.output_file", "model.control.output")
    assert engine._ranked_copy(data, (clash,)).document["model"]["control"] == {"output": output}
    control["output_file"] = "legacy"
    assert not engine.find_spelling_clashes(data, schema=label or "")


def test_export_cache_admission(monkeypatch):
    gate = cfg_mod.exit_gate
    model = SUEWSConfig.from_yaml("test/fixtures/release_configs/2026.6.5.yml")
    expected = gate.provenance_dump(model)

    def unexpected(*args, **kwargs):
        pytest.fail("ordinary export cloned the model tree")

    with monkeypatch.context() as patch:
        patch.setattr(readonly_model, "_safe_snapshot_copy", unexpected)
        model.revalidate()
        model.revalidate()
    cached = gate._PASSED[id(model)]
    assert cached[1] == gate.fingerprint({
        k: v for k, v in expected.items() if not str(k).startswith("_")
    })
    for view in (memoryview(b"abc")[::2], memoryview(b"abc")):
        if view.contiguous:
            view.release()
        model.__pydantic_extra__ = {"view": view}
        with pytest.raises(_yaml_io.GraphError, match="memoryview"):
            model.revalidate()
        assert gate._PASSED[id(model)] is cached


@pytest.mark.parametrize("text, column", [
    ("name: !!seq {}", 6),
    ("? !!bool {=: invalid}\n: second", 2),
    ("name: !!map []", 6),
    ("name: !!pairs [invalid]", 6),
    ("name: !!omap [invalid]", 6),
])
@pytest.mark.parametrize("route", [
    "load", "bounded", "standalone", "style_text", "document_text", "from_yaml",
    "path", "path_write", "json", "dev_json",
])
def test_incompatible_collection_tag(route, text, column, tmp_path, monkeypatch):
    def forbidden(*args, **kwargs):
        pytest.fail("invalid explicit tag reached style extraction")

    monkeypatch.setattr(style_ledger, "_walk_yaml_node", forbidden)
    path = tmp_path / "in.yml"
    path.write_text(text, encoding="utf-8")
    if route in {"json", "dev_json"}:
        result = _call(route, None, path, None, text)
        assert result.exit_code == 1
        [error] = json.loads(result.stdout)["errors"]
        assert error["code"] == 2004
        assert error["code_name"] == "INVALID_YAML"
        assert error["issue_code"] == "document.yaml_syntax"
        assert f"line 1, column {column + 1}" in error["message"]
    elif route.startswith("path"):
        issues = _call(route, None, path, None, text)
        assert [i.rule_id for i in issues] == ["yaml_parse_error"]
    else:
        with pytest.raises(yaml.constructor.ConstructorError) as caught:
            _call(route, None, path, None, text)
        mark = caught.value.problem_mark
        assert (mark.line, mark.column) == (0, column)


@pytest.mark.parametrize("value, expected", [
    ("!!map {a: !!seq [1, 2]}", {"a": [1, 2]}),
    ("!!omap [{a: 1}, {b: 2}]", [("a", 1), ("b", 2)]),
    ("!!pairs [{a: 1}, {a: 2}]", [("a", 1), ("a", 2)]),
    ("!!binary |\n  YWJj\n  ZA==\n", b"abcd"),
])
def test_valid_explicit_tag(value, expected):
    text = f"name: {value}"
    assert cfg_mod.load_user_yaml(text) == {"name": expected}
    style_ledger.StyleLedger.from_yaml_text(text)


@pytest.mark.parametrize("value", ["Y!Q==", "YQ=", "YQ===", "YQ==YQ==", "YQ\u00a0=="])
@pytest.mark.parametrize("route", ["load", "style_text", "document_text"])
def test_strict_binary_tag(route, value):
    with pytest.raises(yaml.constructor.ConstructorError) as caught:
        _call(route, None, None, None, f"name: !!binary '{value}'")
    assert caught.value.problem_mark.column == 6


def test_implicit_date_parse_error(tmp_path):
    path = tmp_path / "date.yml"
    path.write_text("name: 2026-02-30", encoding="utf-8")
    assert [i.rule_id for i in validate_config(path).errors] == ["yaml_parse_error"]


@pytest.mark.parametrize("kind", ["cycle", "deep"])
def test_rejected_sibling_preserves_caches(kind, monkeypatch):
    gate = cfg_mod.exit_gate
    calls = []

    def default():
        calls.append(True)
        return 1

    class Unseen(BaseModel):
        value: int = Field(default_factory=default)

    class Root(BaseModel):
        first: Unseen
        sibling: object

    # Use local caches so unrelated models' weakref callbacks cannot affect this test.
    monkeypatch.setattr(gate, "_PASSED", {})
    monkeypatch.setattr(gate, "_FIELD_DEFAULTS", {})
    sibling = []
    if kind == "cycle":
        sibling.append(sibling)
    else:
        for _ in range(_yaml_io._MAX_DEPTH):
            sibling = [sibling]
    model = Root(first=Unseen(), sibling=sibling)
    calls.clear()
    with pytest.raises(_yaml_io.GraphError, match=r"recursive alias|depth"):
        gate.revalidate(model, Root.model_validate)
    assert gate._PASSED == {}
    assert gate._FIELD_DEFAULTS == {}
    assert not calls


@pytest.mark.parametrize("factory", [set, bytearray])
def test_direct_document_isolates_leaves(factory):
    original = factory([1, 2])
    document = ConfigDocument({"nested": [original]})
    stored = document.data["nested"][0]
    assert stored == original and stored is not original
    original.clear()
    assert stored == factory([1, 2])
    stored.clear()
    assert original == factory()


_RAW_ROUTES = ("mapping", "document", "constructor", "current", "from_dict")


@pytest.mark.parametrize("route", _RAW_ROUTES)
@pytest.mark.parametrize("case", [
    "start", "stop", "step", "depth", "released", "strided", "matrix", "scalar_view",
    "dataclass", "set", "frozenset", "plain", "partial", "proxy", "namedtuple",
])
def test_r16_raw_graph(route, case):
    data = {}
    reason = "recursive alias"
    if case in {"start", "stop", "step"}:
        value = slice(*(data if part == case else None for part in ("start", "stop", "step")))
    elif case == "depth":
        reason = "depth"
        value = None
        for _ in range(130):
            value = slice(value)
    elif case in {"released", "strided", "matrix", "scalar_view"}:
        reason = "memoryview"
        value = memoryview(bytearray(4))
        if case == "released":
            value.release()
        elif case == "strided":
            value = value[::2]
        else:
            value = value.cast("B", (2, 2)) if case == "matrix" else value[:1].cast("B", ())
    elif case == "proxy":
        value = MappingProxyType({"child": data})
    elif case == "namedtuple":
        value = namedtuple("Link", "target")(data)
    elif case == "set":
        value = {_Box(data)}
    else:
        value = _BACK_EDGES[case](data)
    data["extra"] = value
    if route == "mapping":
        _one_error(validate_config(data).issues, "A", reason)
    else:
        with pytest.raises(ValueError, match=reason) as caught:
            _call(route, data, None, None, "")
        assert "operation forbidden" not in str(caught.value)


def test_r16_slice_budget():
    shared = slice(1, 2, 3)
    with pytest.raises(_yaml_io.GraphError, match="repeated entries"):
        detached_copy([shared, shared], limit=3)
    assert detached_copy([shared, shared], limit=4) == [shared, shared]
    child = _Once(k=[1])
    result = detached_copy([child, slice(child), memoryview(b"ab")])
    assert result == [{"k": [1]}, slice({"k": [1]}), [97, 98]]
    assert result[0] is not result[1].stop and child.reads == 1


@pytest.mark.parametrize("route", ["raw", "embedded", "freeze", "snapshot", "revalidate", "readiness"])
@pytest.mark.parametrize("case", ["matrix", "repeated", "released", "strided"])
def test_r18_view_admission(route, case):
    view = memoryview(b"abcd")
    reason = "memoryview"
    if case == "matrix":
        view = view.cast("B", (2, 2))
    elif case == "released":
        view.release()
    elif case == "strided":
        view = view[::2]
    else:
        view = memoryview(bytes(1_000_000))
        reason = "1,000,000 repeated entries"
    state = {"views": [view, view]}
    model = SUEWSConfig()
    model.__pydantic_extra__ = state
    if route == "readiness":
        report = readiness.assess_simulation_readiness(SimpleNamespace(_config=model))
        _one_error(report.errors, "A", reason)
        return
    operations = {
        "raw": lambda: detached_copy(state),
        "embedded": lambda: detached_copy({"config": model}),
        "freeze": lambda: readonly_model.freeze_model(model),
        "snapshot": lambda: readonly_model._safe_snapshot_copy(model, admit=True),
        "revalidate": model.revalidate,
    }
    with pytest.raises(_yaml_io.GraphError, match=reason):
        operations[route]()


def test_r18_view_representation():
    buf = bytearray(b"abcd")
    view = memoryview(buf).cast("H")
    model = SUEWSConfig()
    model.__pydantic_extra__ = {"view": view}
    raw = detached_copy({"config": model})["config"].__pydantic_extra__["view"]
    live = readonly_model._safe_snapshot_copy(model, admit=True).__pydantic_extra__["view"]
    assert isinstance(live, memoryview) and live.readonly and live.format == "H"
    assert raw == live.tolist() == view.tolist()
    buf[0] = 0
    assert raw == live.tolist() != view.tolist()


@pytest.mark.parametrize("dry_run", [False, True])
@pytest.mark.parametrize("route", ["python", "convert", "convert-soil"])
def test_r18_soil_scan_once(tmp_path, route, dry_run):
    legacy = Path("test/fixtures/soil_observation/legacy_method1.yml")
    forcing = legacy.with_suffix(".txt")
    outputs = [tmp_path / name for name in ("out.yml", "out.txt", "manifest.json")]
    with patch.object(yu, "scan_entry_clashes", wraps=yu.scan_entry_clashes) as scan:
        if route == "python":
            report = convert_soil_observation_files(
                legacy, forcing, *outputs, layer_top=0, layer_depth=0.2, dry_run=dry_run
            )
        else:
            command, prefix = (
                (schema_cli, ["convert-soil"]) if route == "convert-soil" else (convert_table_cmd, [])
            )
            args = [
                *prefix, "--json", "-i", str(legacy), "-o", str(outputs[0]),
                "--forcing", str(forcing), "--forcing-output", str(outputs[1]),
                "--manifest", str(outputs[2]), "--layer-top", "0", "--layer-depth", "0.2",
            ]
            if dry_run:
                args.append("--dry-run")
            result = CliRunner().invoke(command, args)
            assert result.exit_code == 0, result.output
            report = json.loads(result.stdout)["data"]
    assert not report["errors"] and report["completed"] is (not dry_run)
    assert all(path.exists() is (not dry_run) for path in outputs)
    assert scan.call_count == 1


@pytest.mark.parametrize("route", ["upgrade", "migrator", "convert", "migrate", "dry-run"])
def test_r18_converter_scan_once(tmp_path, route):
    path = tmp_path / "config.yml"
    path.write_bytes(Path("test/fixtures/release_configs/2026.6.5.yml").read_bytes())
    target = path.with_suffix(".migrated.yml")
    with patch.object(yu, "scan_entry_clashes", wraps=yu.scan_entry_clashes) as scan:
        if route == "upgrade":
            yu.upgrade_yaml(path, target)
        elif route == "migrator":
            data = _yaml_io.load_user_yaml(path.read_text(encoding="utf-8"))
            assert SchemaMigrator().migrate(data)["schema_version"] == CURRENT_SCHEMA_VERSION
        else:
            if route == "convert":
                command, args = convert_table_cmd, ["-i", str(path), "-o", str(target)]
            else:
                command, args = schema_cli, ["migrate", str(path)]
                if route == "dry-run":
                    args.append("--dry-run")
            result = CliRunner().invoke(command, args)
            assert result.exit_code == 0, result.output
    assert target.exists() is (route not in {"migrator", "dry-run"})
    assert scan.call_count == 1


_BAD_YAML = [
    "name: !!seq {}", "? !!bool {=: invalid}\n: second", "name: !!binary 'Y!Q=='",
    "name: !!null invalid", "name: !!set {a: 1}",
]


@pytest.mark.parametrize("dry_run", [False, True])
@pytest.mark.parametrize("flag", [("--json",), ("--format", "json")])
@pytest.mark.parametrize("text", _BAD_YAML)
def test_r16_coordinated_cli(text, dry_run, flag, tmp_path):
    _check_coordinated_cli(convert_table_cmd, [], text, dry_run, flag, tmp_path)


@pytest.mark.parametrize("dry_run", [False, True])
@pytest.mark.parametrize("flag", [("--json",), ("--format", "json")])
@pytest.mark.parametrize("text", ["name: [", *_BAD_YAML])
def test_r17_coordinated_schema_cli(text, dry_run, flag, tmp_path):
    _check_coordinated_cli(schema_cli, ["convert-soil"], text, dry_run, flag, tmp_path)


@pytest.mark.parametrize("dry_run", [False, True])
@pytest.mark.parametrize("flag", [("--json",), ("--format", "json")])
@pytest.mark.parametrize("command, prefix", [(convert_table_cmd, []), (schema_cli, ["convert-soil"])])
def test_r18_duplicate_cli(command, prefix, dry_run, flag, tmp_path):
    text = "name: first\nname: second\n"
    _check_coordinated_cli(command, prefix, text, dry_run, flag, tmp_path)


def _check_coordinated_cli(command, prefix, text, dry_run, flag, tmp_path):
    config, forcing = tmp_path / "in.yml", tmp_path / "in.txt"
    config.write_text(text, encoding="utf-8")
    forcing.write_text("iy id it imin sm\n2026 1 0 0 0.2\n", encoding="utf-8")
    out = tmp_path / "out"
    args = [*flag, "-i", str(config), "-o", str(out / "out.yml"),
            "--forcing", str(forcing), "--forcing-output", str(out / "out.txt"),
            "--manifest", str(out / "manifest.json")]
    if dry_run:
        args.append("--dry-run")
    result = CliRunner().invoke(command, [*prefix, *args])
    assert result.exit_code == 1
    response = json.loads(result.stdout)
    assert response["status"] == "error"
    [error] = response["errors"]
    assert error["code_name"] == "INVALID_YAML"
    assert error["code"] == 2004
    assert "line 1, column" in error["message"]
    if dry_run:
        assert response["data"]["dry_run"] and not response["data"]["completed"]
        assert response["data"]["error_code"] == "INVALID_YAML"
    assert set(tmp_path.iterdir()) == {config, forcing}
    assert config.read_text(encoding="utf-8") == text


@pytest.mark.parametrize("tag", ["omap", "pairs"])
@pytest.mark.parametrize("item", [
    "{a: 1, <<: {}}", "!!map {a: 1, <<: {}}", "!!map {<<: {a: 1}}", "!!map [a]",
])
def test_r17_pair_shape(tag, item, tmp_path):
    _check_invalid_yaml(f"name: !!{tag} [{item}]", tmp_path)


@pytest.mark.parametrize("tag", ["omap", "pairs"])
def test_r17_aliased_pair_shape(tag, tmp_path):
    _check_invalid_yaml(f"first: &item !!map {{a: 1, <<: {{}}}}\nname: !!{tag} [*item]", tmp_path)


def test_r17_value_alias_of_compound_key(tmp_path):
    _check_invalid_yaml("? &field !!str {=: name}\n: first\nother: *field", tmp_path)


def _check_invalid_yaml(text, tmp_path):
    with pytest.raises(_yaml_io.InvalidTagError):
        _yaml_io.load_user_yaml(text)
    path = tmp_path / "in.yml"
    path.write_text(text, encoding="utf-8")
    [error] = validate_config(path).errors
    assert error.rule_id == "yaml_parse_error"


@pytest.mark.parametrize("tag", ["omap", "pairs"])
def test_r17_valid_pairs(tag):
    text = f"name: !!{tag} [!!map {{a: 1}}, !!map {{b: 2}}]"
    assert _yaml_io.load_user_yaml(text) == {"name": [("a", 1), ("b", 2)]}


_COMPOUND_KEY_ALIAS = "? &field !!str {=: name}\n: first\nother: {*field: second}\n"


def test_r17_compound_key_alias():
    assert _yaml_io.load_user_yaml(_COMPOUND_KEY_ALIAS) == {
        "name": "first", "other": {"name": "second"}
    }


def test_r18_compound_key_styles():
    ledger = style_ledger.StyleLedger.from_yaml_text(_COMPOUND_KEY_ALIAS)
    assert ledger.paths() == ("name", "other", "other.name")
    assert (ledger.source_line("name"), ledger.get("name").source_column) == (2, 3)
    assert (ledger.source_line("other.name"), ledger.get("other.name").source_column) == (3, 17)


@pytest.mark.parametrize("text", [
    *_BAD_YAML, "name: !!binary YR==", "name: !!timestamp 2020-01-01T13:01:01+01:65",
    "name: !!null {a: 2026-02-30}", "name: !!set {a: 2026-02-30}", "name: !!str {=: x}",
    "name: !!null {}", "name: !!set {a: 'null'}", "name: !!set [a]",
    "name: !!int 1:99", "name: !!float 2:75.0", "name: !!timestamp 2026-02-30",
    "name: !!str {=: x, other: y}", "name: !!map []", "name: !!bool {=: true}",
    "name: !!pairs [{}]", "name: !!omap [{a: 1}, {a: 2}]",
    "name: {!!merge wrong: {a: 1}}", "name: {!!merge '<<': 1}",
])
@pytest.mark.parametrize("route", ["load", "bounded", "path"])
def test_r16_invalid_tag(route, text, tmp_path):
    if route == "path":
        path = tmp_path / "in.yml"
        path.write_text(text, encoding="utf-8")
        [error] = validate_config(path).errors
        assert error.rule_id == "yaml_parse_error"
        assert "line 1, column" in error.message
        return
    error_type = yu.YamlUpgradeError if route == "bounded" else _yaml_io.InvalidTagError
    with pytest.raises(error_type) as caught:
        _call(route, None, None, None, text)
    original = caught.value.__cause__ if route == "bounded" else caught.value
    assert isinstance(original, _yaml_io.InvalidTagError)
    assert original.problem_mark.column == text.index("!!")


@pytest.mark.parametrize("value, expected", [
    ("!!null ~", None), ('!!null ""', None), ("!!null Null", None),
    ("!!null NULL", None), ("!!null null", None), ("!!set {a: null}", {"a"}),
    ("!!set {a: ~, b: , c: !!null ''}", {"a", "b", "c"}), ("!!set {? a}", {"a"}),
    ("!!str null", "null"), ("!!bool off", False), ("!!int 012", 10),
    ("!!float 1.25", 1.25), ("!!binary YQ==", b"a"),
    ("{!!merge '<<': [{a: 1}, {b: 2}]}", {"a": 1, "b": 2}),
])
def test_r16_valid_tag(value, expected, tmp_path):
    text = f"name: {value}"
    assert cfg_mod.load_user_yaml(text) == {"name": expected}
    path = tmp_path / "in.yml"
    path.write_text(text, encoding="utf-8")
    assert not any(
        issue.rule_id in {"invalid_document", "yaml_parse_error"}
        or issue.code in {"document.invalid", "document.yaml_syntax"}
        for issue in validate_config(path).errors
    )


@pytest.mark.parametrize("route", ["api", "cli"])
@pytest.mark.parametrize("clash", [False, True])
@pytest.mark.parametrize("label", ["2026.5", CURRENT_SCHEMA_VERSION, None])
def test_r16_rejected_comments(route, clash, label, tmp_path):
    path = tmp_path / "in.yml"
    text = "# Survey notes\n# Retain this heading\n\n"
    if label:
        text += f"schema_version: {label}\n"
    text += "sites: 17 # retain inline\n"
    if clash:
        text += "model: {control: {output_file: [], output: {dir: new}}}\n"
    path.write_text(text, encoding="utf-8")
    if route == "api":
        errs = validate_config(path, write_outputs=True).errors
        rule_ids = [i.rule_id for i in errs]
        assert any(
            i.code == "value.wrong_type"
            and i.yaml_path == "sites"
            and "pydantic_model" in (i.rule_id, *i.also_reported_by)
            for i in errs
        )
    else:
        result = CliRunner().invoke(cli, ["--format", "json", str(path)])
        assert result.exit_code == 1
        errs = json.loads(result.stdout)["errors"]
        rule_ids = [i["rule_id"] for i in errs]
        assert any(
            i.get("yaml_path") == "sites" and i.get("rule_id") == "site_structure"
            for i in errs
        ), errs
        assert any(
            i.get("yaml_path") == "sites"
            and (
                i["rule_id"] == "pydantic_model"
                or "pydantic_model" in (i.get("also_reported_by") or ())
            )
            for i in json.loads(result.stdout)["data"]["validation_report"]["findings"]
        )
    assert rule_ids.count("spelling_clash") == int(clash)
    [published] = tmp_path.glob("updated*.yml")
    assert published.read_text(encoding="utf-8").endswith(text)
    assert path.read_text(encoding="utf-8") == text


def test_r16_restamp():
    authored = "# Updated YAML\n# Written by the site team\n\nsites: [] # inline\n"
    stamped = engine.restamp_yaml_header(authored)
    assert stamped.endswith(authored) and stamped.count("SUEWS processor") == 1
    assert engine.restamp_yaml_header(stamped) == stamped


@pytest.mark.parametrize("route", ["api", "cli"])
@pytest.mark.parametrize("clash", [False, True])
def test_r16_migrated_comments(route, clash, tmp_path):
    path = tmp_path / "in.yml"
    heading = "# Survey notes\n# Retain this heading\n\n"
    text = heading + "schema_version: 2026.6.dev24\nmodel:\n  control:\n    tstep: bad # note\n"
    if clash:
        text += "    output_file: []\n    output: {dir: new}\n"
    path.write_text(text, encoding="utf-8")
    if route == "api":
        errs = validate_config(path, write_outputs=True).errors
        rule_ids = [i.rule_id for i in errs]
        assert any(
            i.code == "value.wrong_type" and "valid integer" in i.message for i in errs
        )
    else:
        result = CliRunner().invoke(cli, ["--format", "json", str(path)])
        assert result.exit_code == 1
        errs = json.loads(result.stdout)["errors"]
        rule_ids = [i["rule_id"] for i in errs]
        assert any(
            i["rule_id"] == "pydantic_model"
            and "tstep" in (i.get("yaml_path") or "")
            for i in errs
        )
    assert rule_ids.count("spelling_clash") == int(clash)
    [published] = tmp_path.glob("updated*.yml")
    rendered = published.read_text(encoding="utf-8")
    assert heading in rendered and "tstep: bad # note" in rendered
    data = yaml.safe_load(rendered)
    assert data["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "output_file" not in data["model"]["control"]
    assert path.read_text(encoding="utf-8") == text


@pytest.mark.parametrize("separator", ["\x85", "\u2028", "\u2029", "\r\n", "\n"])
def test_r16_migration_lines(separator):
    text = separator.join(["# Heading", "name: test # inline", "sites: []", ""])
    data = cfg_mod.load_user_yaml(text)
    result = engine.phase_a._dump_yaml_text(data, source_text=text)
    assert result.startswith("# Heading\nname: test # inline\n")
    assert cfg_mod.load_user_yaml(result) == data


@pytest.mark.parametrize("text", ["name: [", *_BAD_YAML])
def test_r16_converter_yaml_diagnostic(text):
    with pytest.raises(yu.YamlUpgradeError) as caught:
        yu.load_yaml_bounded(text)
    assert isinstance(caught.value, yaml.YAMLError)
    assert isinstance(caught.value.__cause__, yaml.YAMLError)
    assert str(caught.value) == str(caught.value.__cause__)
    assert "line 1, column" in str(caught.value)


@pytest.mark.parametrize("route", ["copy", "dict", "normalise", "mapping", "validate"])
@pytest.mark.parametrize("nested", [False, True])
def test_r19_frozen_round_trip(route, nested):
    values = np.array([1.0, 2.0])
    payload = {"a": values, "items": [values, {"b": values}], "s": {1}, "buf": bytearray(b"x")}
    data = {"nested": [payload]} if nested else payload
    frozen = ConfigDocument(data).frozen_data()
    if route == "validate":
        errors = validate_config(frozen).errors
        assert errors and [(i.code, i.yaml_path) for i in errors] == [
            (i.code, i.yaml_path) for i in validate_config(data).errors
        ]
        assert all(
            i.rule_id != "invalid_document" and i.code != "document.invalid"
            for i in errors
        )
        return
    if route == "copy":
        result = detached_copy(frozen)
    elif route == "mapping":
        result = ConfigDocument.from_mapping(frozen).data
    else:
        result = ConfigDocument.from_dict(frozen, normalise=route == "normalise").data
    if nested:
        assert isinstance(result["nested"], list)
        result, frozen = result["nested"][0], frozen["nested"][0]
    assert isinstance(result["items"], list)
    assert result["s"] == frozenset({1}) and result["buf"] == b"x"
    for array in (result["a"], result["items"][0], result["items"][1]["b"]):
        np.testing.assert_array_equal(array, values)
        array[0] = 9
    np.testing.assert_array_equal(frozen["a"], values)


@pytest.mark.parametrize("route", ["raw", "live"])
@pytest.mark.parametrize("kind", ["mapping", "sequence", "proxy"])
def test_r19_frozen_budget(route, kind):
    values = np.arange(4)
    if kind == "sequence":
        node = ConfigDocument({"a": [values]}).frozen_data()["a"]
        size = 6
    else:
        node = ConfigDocument({"a": values}).frozen_data()
        if kind == "proxy":
            node = MappingProxyType({"a": values})
        size = 7
    with pytest.raises(_yaml_io.GraphError, match="repeated entries"):
        _copy_repeated(route, node, size - 1)
    first, _ = _copy_repeated(route, node, size)
    np.testing.assert_array_equal(first[0 if kind == "sequence" else "a"], values)


def _copy_repeated(route, buf, limit):
    state = {"buffers": [buf, buf]}
    if route == "raw":
        return detached_copy(state, limit=limit)["buffers"]
    model = SUEWSConfig()
    model.__pydantic_extra__ = state
    memo = readonly_model._AdmittingMemo(_yaml_io.Admission(limit))
    clone = readonly_model._detach_snapshot_tree(model, memo)
    return clone.__pydantic_extra__["buffers"]


@pytest.mark.parametrize("route", ["raw", "live"])
@pytest.mark.parametrize("kind", ["memoryview", "bytearray", "numeric", "object"])
@pytest.mark.parametrize("limit", [4, 1_000_000])
def test_r19_buffer_budget(route, kind, limit):
    def buffer(count):
        if kind == "memoryview":
            return memoryview(bytes(count))
        if kind == "bytearray":
            return bytearray(count)
        if kind == "object":
            return np.zeros(count, dtype=object)
        return np.zeros((1, count), dtype=np.float64)

    # The repeated node costs one entry in addition to its payload.
    with pytest.raises(_yaml_io.GraphError, match="repeated entries"):
        _copy_repeated(route, buffer(limit), limit)
    source = buffer(limit - 1)
    first, second = _copy_repeated(route, source, limit)
    assert first is not source
    if route == "raw":
        assert first is not second
    if isinstance(source, np.ndarray):
        assert first.shape == source.shape and first.dtype == source.dtype
        assert not np.shares_memory(first, source)
    else:
        assert len(first) == limit - 1


@pytest.mark.parametrize("route", ["raw", "live"])
def test_r19_object_array_children(route):
    array = np.empty(1, dtype=object)
    array[0] = [1, 2]
    with pytest.raises(_yaml_io.GraphError, match="repeated entries"):
        _copy_repeated(route, array, 3)
    first, _ = _copy_repeated(route, array, 4)
    assert first[0] == [1, 2] and first[0] is not array[0]


@pytest.mark.parametrize("label", ["2026.6.5", "2026.6.dev24", CURRENT_SCHEMA_VERSION, None])
@pytest.mark.parametrize("route", ["mapping", "json"])
@pytest.mark.parametrize("reverse", [False, True])
def test_r19_output_competitor(route, label, reverse, tmp_path):
    control = {"output_file": {"path": "results"}, "output": 42, "tstep": "invalid"}
    data = {"model": {"control": dict(reversed(control.items())) if reverse else control}}
    if label is not None:
        data["schema_version"] = label
    if route == "mapping":
        errors = validate_config(data, continue_on_error=True).errors
        issues = {(issue.yaml_path, issue.rule_id) for issue in errors}
        raw_issues = {(issue.yaml_path, issue.code) for issue in errors}
    else:
        path = tmp_path / "in.yml"
        path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
        result = CliRunner().invoke(cli, ["--continue-on-error", "--format", "json", str(path)])
        assert result.exit_code == 1
        errs = json.loads(result.stdout)["errors"]
        issues = {(i["yaml_path"], i["rule_id"]) for i in errs}
        raw_issues = None
    assert {
        ("model.control.output_file", "spelling_clash"),
        ("model.control.output", "pydantic_model"),
        ("model.control.tstep", "pydantic_model"),
    } <= issues
    if raw_issues is not None:
        assert {
            ("model.control.output_file", "field.spelling_clash"),
            ("model.control.output", "value.wrong_type"),
            ("model.control.tstep", "value.wrong_type"),
        } <= raw_issues


def _displaced_config(survivor, key, value, label=None):
    physics = {"storage_heat": survivor, "storage_heat_method": {"ohm": {key: value}}}
    data = {"model": {"control": {"tstep": "bad"}, "physics": physics}}
    if label:
        data["schema_version"] = label
    return data


def _field_errors(errors, prefix):
    return [(i.code, i.yaml_path, i.message) for i in errors if (i.yaml_path or "").startswith(prefix)]


@pytest.mark.parametrize("label", [None, CURRENT_SCHEMA_VERSION, "2026.6.5"])
@pytest.mark.parametrize("survivor", [1, {"value": 1}, {"scheme": 1}, {"ohm": {}}])
@pytest.mark.parametrize("key", ["include_qf", "ohm_inc_qf", "ohmincqf"])
@pytest.mark.parametrize("value", ["bogus", {"value": True}, [1], 2, None, {1: 2}])
def test_r20_displaced_value_is_not_terminal(label, survivor, key, value):
    if key != "include_qf" and value == {"value": True}:
        # The legacy enum accepts a boolean in a RefValue.
        value = {"value": "bogus"}
    data = _displaced_config(survivor, key, value, label)
    errors = validate_config(data, continue_on_error=True).errors
    assert not any(i.rule_id == "invalid_document" for i in errors)
    assert any(i.rule_id == "spelling_clash" for i in errors)
    path = f"model.physics.storage_heat_method.ohm.{key}"
    [invalid] = [i for i in errors if i.yaml_path == path]
    assert invalid.rule_id == "invalid_field_value" and invalid.verdict == "needs_input"
    assert not any("storage_heat.ohm.include_qf" in i.message for i in errors)
    del data["model"]["physics"]["storage_heat_method"]
    control = validate_config(data, continue_on_error=True).errors
    expected = _field_errors(control, "model.control.tstep")
    assert expected and _field_errors(errors, "model.control.tstep") == expected


def test_r20_malformed_survivor_is_not_terminal():
    data = _displaced_config({"scheme": 1, "junk": 2}, "include_qf", True)
    errors = validate_config(data, continue_on_error=True).errors
    assert not any(
        i.rule_id == "invalid_document" or i.code == "document.invalid"
        for i in errors
    )
    del data["model"]["physics"]["storage_heat_method"]
    control = validate_config(data, continue_on_error=True).errors
    for path in ("model.control.tstep", "model.physics.storage_heat"):
        expected = [i for i in _field_errors(control, path) if not i[1].startswith(path + "_")]
        assert expected and all(i in _field_errors(errors, path) for i in expected)


@pytest.mark.parametrize("model", [None, 1, [], {"physics": None}, {"physics": []}])
def test_r20_non_mapping_spine(model):
    if isinstance(model, dict):
        model["control"] = {"output": {}, "output_file": "old"}
    report = validate_config({"model": model}, continue_on_error=True)
    assert report.errors and not any(
        i.rule_id == "invalid_document" or i.code == "document.invalid"
        for i in report.errors
    )


def test_r20_entry_issue_parity_across_routes(tmp_path):
    data = _displaced_config(1, "include_qf", "bogus")
    path = tmp_path / "input.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    _, issues = engine.read_without_spelling_clashes(data, first_phase="A")
    expected = {(i.code, i.yaml_path) for i in issues}
    assert len(expected) == 2
    assert ("scheme.unknown_name", "model.physics.storage_heat_method.ohm.include_qf") in expected
    for source in (data, path):
        assert expected <= {(i.code, i.yaml_path) for i in validate_config(source).errors}
    written = validate_config(path, write_outputs=True)
    assert expected <= {(i.code, i.yaml_path) for i in written.errors}
    result = CliRunner().invoke(cli, ["--format", "json", "--continue-on-error", str(path)])
    assert result.exit_code == 1
    cli_errors = json.loads(result.stdout)["errors"]
    assert all(
        e.get("issue_code") != "validator.internal_error"
        and e.get("rule_id") != "pipeline_exception"
        for e in cli_errors
    ), cli_errors
    assert expected <= {(i["issue_code"], i["yaml_path"]) for i in cli_errors}


def test_r20_graph_refusal_still_terminal(monkeypatch):
    data = _displaced_config(1, "include_qf", "bogus")
    data["loop"] = data
    _forbid_work(monkeypatch)
    _one_error(validate_config(data).errors, "A", "recursive alias")


def test_r20_ranking_fault_is_not_a_graph_error(monkeypatch):
    def broken(*args):
        raise ValueError("ranking fault")

    monkeypatch.setattr(engine, "_ranked_copy", broken)
    with pytest.raises(ValueError, match="ranking fault"):
        validate_config({})


class _LeafEnum(Enum):
    MEMBER = 1


class _WrappedMapping(Mapping):
    def __init__(self, data):
        self.data = data

    def __iter__(self):
        return iter(self.data)

    def __len__(self):
        return len(self.data)

    def __getitem__(self, key):
        return self.data[key]


@pytest.mark.parametrize("factory", [
    dict, OrderedDict, UserDict, partial(defaultdict, list), ChainMap, MappingProxyType, _WrappedMapping,
])
@pytest.mark.parametrize("payload", [
    range(4), tuple(range(4)), list(range(4)), deque(range(4)), UserList(range(4)),
    frozenset(range(4)), memoryview(bytes(4)), slice(0, 1, 2),
])
def test_r20_embedded_mapping_budget_parity(factory, payload):
    mapping = factory({"x": payload})
    size = 6 if isinstance(payload, slice) else 7
    with pytest.raises(_yaml_io.GraphError, match=f"{size - 1} repeated entries"):
        detached_copy([mapping, mapping], limit=size - 1)
    first, second = detached_copy([mapping, mapping], limit=size)
    assert first == second == detached_copy({"x": payload})
    assert type(first) is dict and first is not second
    emitted = second["x"]
    assert 3 + (3 if isinstance(emitted, slice) else len(emitted)) == size
    if isinstance(emitted, list):
        assert first["x"] is not emitted


def test_r20_materialise_creates_no_admission():
    mapping = OrderedDict(x=[(1, 2)], y={1, 2}, z=slice([0], None))
    with patch.object(_yaml_io, "Admission", wraps=_yaml_io.Admission) as create:
        first, second = detached_copy([mapping, mapping], preserve_tuples=True)
    create.assert_called_once()
    assert first == second == mapping and type(first["x"][0]) is tuple
    assert first["z"].start is not second["z"].start


def test_r20_custom_limit_reaches_embedded_containers():
    mapping = OrderedDict(x=list(range(6)))
    with pytest.raises(_yaml_io.GraphError, match="17 repeated entries"):
        detached_copy([mapping] * 3, limit=17)
    assert detached_copy([mapping] * 3, limit=18) == [mapping] * 3


@pytest.mark.parametrize("factory", [dict, OrderedDict])
def test_r20_range_contract(factory, monkeypatch):
    small = factory(x=range(4))
    assert detached_copy(small, limit=2) == {"x": [0, 1, 2, 3]}
    assert ConfigDocument.from_dict(small).data == {"x": [0, 1, 2, 3]}
    for copy_document in (detached_copy, ConfigDocument.from_dict):
        with pytest.raises(_yaml_io.GraphError, match="key"):
            copy_document(factory({range(4): 1}))
    original = _yaml_io._document_children

    def no_enumeration(node):
        if isinstance(node, range):
            pytest.fail("oversized range reached enumeration")
        return original(node)

    monkeypatch.setattr(_yaml_io, "_document_children", no_enumeration)
    for size in (10**12, 10**30):
        with pytest.raises(_yaml_io.GraphError, match="sequence exceeds"):
            detached_copy(factory(x=range(size)))


def test_r20_live_range_budget():
    shared = range(4)
    for limit in (4, 5):
        memo = readonly_model._AdmittingMemo(_yaml_io.Admission(limit))
        if limit == 4:
            with pytest.raises(_yaml_io.GraphError, match="repeated entries"):
                readonly_model._detach_snapshot_tree([shared, shared], memo)
        else:
            result = readonly_model._detach_snapshot_tree([shared, shared], memo)
            assert result[0] is result[1] is shared and memo.admission.repeated == 5


@pytest.mark.parametrize("leaf", [object(), _LeafEnum.MEMBER])
def test_r20_object_and_enum_leaf_parity(leaf):
    for factory in (dict, OrderedDict):
        result = detached_copy(factory(x=[leaf] * 3), limit=0)
        assert len(result["x"]) == 3


def test_r20_plain_tree_hot_path_untouched():
    with patch.object(_yaml_io, "_capture", side_effect=AssertionError):
        assert detached_copy({"a": [1, 2]}) == {"a": [1, 2]}


_R20_YAML_ERRORS = ["? [a, b]\n: 1\n", "a: 1\na: 2\n", "a: !!int x", "a: !!set [1]", "a: *missing"]


@pytest.mark.parametrize("text", _R20_YAML_ERRORS)
def test_r20_style_ledger_construction_errors_propagate(text):
    load = style_ledger.StyleLedger.from_yaml_text
    with pytest.raises(yaml.YAMLError) as error:
        load(text)
    with pytest.raises(type(error.value)):
        load(text, data={})
    assert load("[", data={"a": 1}).entries == style_ledger.StyleLedger.from_mapping({"a": 1}).entries


@pytest.mark.parametrize("text", [*_R20_YAML_ERRORS, "a: [", "a: &a [*a]"])
def test_r20_validate_convert_yaml_code_parity(text, tmp_path):
    _check_yaml_codes(text, tmp_path)


def _check_yaml_codes(text, tmp_path):
    config = tmp_path / "in.yml"
    config.write_text(text, encoding="utf-8")
    forcing = tmp_path / "in.txt"
    forcing.write_text("iy id it imin sm\n", encoding="utf-8")
    ordinary = ["--json", "-i", str(config), "-o", str(tmp_path / "out.yml")]
    paired = [*ordinary, "--forcing", str(forcing), "--forcing-output", str(tmp_path / "out.txt"),
              "--manifest", str(tmp_path / "manifest.json")]
    graph = "*a]" in text
    commands = [
        (convert_table_cmd, ordinary), (convert_table_cmd, paired),
        (convert_table_cmd, [*paired, "--dry-run"]),
        (schema_cli, ["convert-soil", *paired]),
        (schema_cli, ["convert-soil", *paired, "--dry-run"]),
        (schema_cli, ["migrate", "--format", "json", str(config)]),
        (cli, ["--format", "json", "--dry-run", str(config)]),
    ]
    for command, args in commands:
        result = CliRunner().invoke(command, args)
        assert result.exit_code == 1, result.output
        envelope = json.loads(result.stdout)
        [error] = envelope["errors"]
        if graph:
            expected = "document.invalid" if command is cli else "INVALID_DOCUMENT"
            assert error["issue_code"] == expected
            if "--forcing" in args and "--dry-run" in args:
                assert envelope["data"]["issue_code"] == "INVALID_DOCUMENT"
            assert error.get("code") != 2004 and error.get("code_name") != "INVALID_YAML"
            assert "recursive alias" in error["message"]
        else:
            assert error["code"] == 2004 and error["code_name"] == "INVALID_YAML"
            assert "line " in error["message"] and "column " in error["message"]
    result = CliRunner().invoke(cli, ["--format", "json", str(config)])
    assert result.exit_code == 1
    [error] = json.loads(result.stdout)["errors"]
    assert (error.get("code_name") == "INVALID_YAML") is not graph
    [issue] = validate_phase_c(str(config)).issues
    assert issue.rule_id == ("invalid_document" if graph else "yaml_parse_error")


@pytest.mark.parametrize("dry_run", [True, False])
def test_r20_soil_conversion_reads_each_input_once(tmp_path, monkeypatch, dry_run):
    source = Path("test/fixtures/soil_observation/legacy_method1.yml")
    config, forcing = tmp_path / "in.yml", tmp_path / "in.txt"
    inputs = {config: source.read_bytes(), forcing: source.with_suffix(".txt").read_bytes()}
    for path, payload in inputs.items():
        path.write_bytes(payload)
    reads = []
    original = Path.read_bytes
    read_text = Path.read_text

    def track_text(path, *args, **kwargs):
        if path in inputs:
            reads.append(path)
        return read_text(path, *args, **kwargs)

    monkeypatch.setattr(Path, "read_text", track_text)

    def capture(path):
        payload = original(path)
        if path in inputs:
            reads.append(path)
            path.write_bytes(b"changed")
        return payload

    monkeypatch.setattr(Path, "read_bytes", capture)
    outputs = [tmp_path / name for name in ("out.yml", "out.txt", "manifest.json")]
    report = convert_soil_observation_files(
        config, forcing, *outputs, layer_top=0, layer_depth=0.2, dry_run=dry_run
    )
    assert not report["errors"] and report["completed"] is not dry_run
    assert reads == [config, forcing]
    assert report["input_hashes"] == {p.name: sha256(b).hexdigest() for p, b in inputs.items()}


def test_r20_soil_dry_run_reports_unreadable_input(tmp_path, monkeypatch):
    config, forcing = tmp_path / "in.yml", tmp_path / "in.txt"
    config.touch()
    forcing.touch()
    original = Path.read_bytes

    def refuse(path):
        if path == forcing:
            raise OSError("cannot read forcing")
        return original(path)

    monkeypatch.setattr(Path, "read_bytes", refuse)
    outputs = [tmp_path / name for name in ("out.yml", "out.txt", "manifest.json")]
    report = convert_soil_observation_files(config, forcing, *outputs, dry_run=True)
    assert report["errors"] == ["cannot read forcing"] and not report["completed"]
    args = ["--json", "--dry-run", "-i", str(config), "-o", str(outputs[0]),
            "--forcing", str(forcing), "--forcing-output", str(outputs[1]), "--manifest", str(outputs[2])]
    result = CliRunner().invoke(convert_table_cmd, args)
    assert result.exit_code == 1
    assert json.loads(result.stdout)["data"]["errors"] == report["errors"]


@pytest.mark.parametrize("case", ["bomb", "deep"])
def test_r20_graph_refusal_is_not_invalid_yaml(case, tmp_path):
    path = tmp_path / "in.yml"
    path.write_text(_text(case, _input(case)), encoding="utf-8")
    for command, args in (
        (convert_table_cmd, ["--json", "-i", str(path), "-o", str(tmp_path / "out.yml")]),
        (cli, ["--format", "json", str(path)]),
    ):
        result = CliRunner().invoke(command, args)
        assert result.exit_code == 1
        [error] = json.loads(result.stdout)["errors"]
        assert error.get("code") != 2004 and error.get("code_name") != "INVALID_YAML"
        assert ("repeated entries" if case == "bomb" else "depth") in error["message"]


@pytest.mark.parametrize("key", ["ohm_inc_qf", "ohmincqf"])
def test_r20_legacy_wrapped_boolean_is_valid(key):
    data = _displaced_config(1, key, {"value": True})
    ranked, issues = engine.read_without_spelling_clashes(data, first_phase="C")
    assert [issue.rule_id for issue in issues] == ["spelling_clash"]
    assert ranked["model"]["physics"] == {"storage_heat": 1, "ohm_inc_qf": {"value": True}}


def test_r20_policy_stop_retains_displaced_error(tmp_path):
    data = _displaced_config(1, "include_qf", "bogus")
    data["model"]["physics"]["snow"] = 1
    path = tmp_path / "in.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    result = CliRunner().invoke(cli, ["--format", "json", "--stop-on-error", str(path)])
    assert result.exit_code == 1
    errors = json.loads(result.stdout)["errors"]
    assert [i["rule_id"] for i in errors] == [
        "spelling_clash", "invalid_field_value", "experimental_features",
    ]
    assert errors[-1]["issue_code"] == "scheme.experimental"
    assert errors[-1]["code"] == 1005
    assert errors[-1]["code_name"] == "PHYSICS_INCOMPATIBLE"
    assert errors[1]["yaml_path"] == "model.physics.storage_heat_method.ohm.include_qf"


@pytest.mark.parametrize("value", [None, 1, "x", [], {}, {"value": None}, {1: 2}])
@pytest.mark.parametrize("target", ["outer_cap_fraction", "capacitance", "nested"])
def test_r20_three_way_fold(value, target):
    physics = {"outer_cap_fraction": 0, "capacitance": 1, "stebbs": {"capacitance": 2}}
    if target == "nested":
        physics["stebbs"]["capacitance"] = value
    else:
        physics[target] = value
    data = {"model": {"physics": physics, "control": {"tstep": "bad"}}}
    errors = validate_config(data, continue_on_error=True).errors
    assert any(i.rule_id == "spelling_clash" for i in errors)
    assert not any(
        i.rule_id == "invalid_document" or i.code == "validator.internal_error"
        for i in errors
    )
    assert _field_errors(errors, "model.control.tstep")


@pytest.mark.parametrize("route", ["validate", "readiness", "simulation", "document"])
@pytest.mark.parametrize("probe", [range, list, dict, set])
def test_r21_length_overflow(route, probe):
    if probe is range:
        value = range(10**30)
    else:
        class Oversized(probe):
            def __len__(self):
                return 10**30

        value = Oversized()

    cfg = SUEWSConfig.model_construct()
    cfg.__pydantic_extra__ = {"probe": value}
    if route == "document":
        report = validate_config({"probe": value})
    elif route == "validate":
        report = validate_config(cfg)
    elif route == "readiness":
        report = readiness.assess_simulation_readiness(cfg)
    else:
        report = readiness.assess_simulation_readiness(SimpleNamespace(_config=cfg))
    _one_error(report.errors, "A", "sequence exceeds" if probe is range else "length")


@pytest.mark.parametrize("start, stop, step, count", [
    (0, 8, 3, 3), (8, 0, -3, 3), (8, 0, 3, 0), (0, 8, -3, 0),
    (10**30, 0, -(10**29), 10),
])
def test_r21_range_count(start, stop, step, count):
    assert _yaml_io._check_range(range(start, stop, step), 1) == count


@pytest.mark.parametrize("route, invalid", [
    ("validate", "yaml"), ("convert", "yaml"), ("paired", "yaml"), ("dry", "yaml"),
    ("paired", "forcing"), ("dry", "forcing"),
    pytest.param("migrate", "yaml", id="test_r23_migrate_utf8"),
    pytest.param("migrate_dry", "yaml", id="test_r23_migrate_utf8_dry"),
])
def test_r21_utf8_json(tmp_path, route, invalid):
    source = Path("test/fixtures/soil_observation/legacy_method1.yml")
    config, forcing = tmp_path / "in.yml", tmp_path / "in.txt"
    config.write_bytes(b"name: \xff\n" if invalid == "yaml" else source.read_bytes())
    forcing.write_bytes(b"\xff\n" if invalid == "forcing" else source.with_suffix(".txt").read_bytes())
    command = convert_table_cmd
    args = ["--json", "-i", str(config), "-o", str(tmp_path / "out.yml")]
    if route == "validate":
        command = cli
        args = ["--format", "json", "--dry-run", str(config)]
    elif route in {"migrate", "migrate_dry"}:
        command = schema_cli
        args = ["migrate", "--format", "json", str(config)]
        if route == "migrate_dry":
            args.append("--dry-run")
    elif route in {"paired", "dry"}:
        args.extend(["--forcing", str(forcing), "--forcing-output", str(tmp_path / "out.txt"),
                     "--manifest", str(tmp_path / "manifest.json")])
        if route == "dry":
            args.append("--dry-run")
    result = CliRunner().invoke(command, args)
    assert result.exit_code == 1, result.output
    [error] = json.loads(result.stdout)["errors"]
    assert "utf-8" in error["message"]
    if route == "validate" and invalid == "yaml":
        assert error["code"] == 2002 and error["code_name"] == "FILE_READ_ERROR"
        assert error["issue_code"] == "document.unreadable"
    elif invalid == "yaml":
        assert error["code"] == 2004 and error["code_name"] == "INVALID_YAML"
    else:
        assert error.get("code") != 2004 and error.get("code_name") != "INVALID_YAML"


@pytest.mark.parametrize("dry_run", [False, True])
@pytest.mark.parametrize("collision", ["inputs", "outputs", "manifest"])
def test_r21_duplicate_basenames(tmp_path, collision, dry_run):
    source = Path("test/fixtures/soil_observation/legacy_method1.yml")
    config = tmp_path / "config" / "input.dat"
    forcing = tmp_path / "forcing" / ("input.dat" if collision == "inputs" else "forcing.dat")
    for path, original in ((config, source), (forcing, source.with_suffix(".txt"))):
        path.parent.mkdir()
        path.write_bytes(original.read_bytes())
    outputs = [
        tmp_path / "config" / "out.dat",
        tmp_path / "forcing" / ("out.dat" if collision == "outputs" else "forcing-out.dat"),
        tmp_path / ("out.dat" if collision == "manifest" else "manifest.json"),
    ]
    args = (config, forcing, *outputs)
    if dry_run:
        report = convert_soil_observation_files(*args, layer_top=0, layer_depth=0.2, dry_run=True)
        [error] = report["errors"]
        assert "basename" in error and not report["completed"]
        assert report["input_hashes"] == {} and "output_hashes" not in report
    else:
        with pytest.raises(yu.YamlUpgradeError, match="basename"):
            convert_soil_observation_files(*args, layer_top=0, layer_depth=0.2)
    assert not any(path.exists() for path in outputs)


@pytest.mark.parametrize("factory", [UserList, _Sequence])
@pytest.mark.parametrize("nested", [False, True])
@pytest.mark.parametrize("proxy", [False, True])
@pytest.mark.parametrize("check", [validate_config, readiness.assess_simulation_readiness])
def test_r22_live_sequence_shape(check, proxy, nested, factory):
    cfg = SUEWSConfig().model_copy(update={"sites": [Site()]})
    if nested:
        cfg.model.physics.net_radiation = "ldown_ss_air"
        layers = cfg.sites[0].properties.vertical_layers
        original = layers.roofs
        value = factory(original)
        vars(layers)["roofs"] = value
        path = "sites[0].properties.vertical_layers.roofs"
    else:
        original = cfg.sites
        value = factory(original)
        cfg = cfg.model_copy(update={"sites": value})
        path = "sites"
    before = _fingerprint(cfg)
    source = readonly_model.freeze_model(cfg) if proxy else cfg
    [issue] = check(source).errors
    assert issue.rule_id == "invalid_model_state"
    assert issue.code == "config.invalid_state"
    assert issue.message == f"{path}: expected list, got {factory.__name__}"
    if factory is _Sequence:
        assert value.reads == 1
    assert _fingerprint(cfg) == before
    assert len(value) == len(original)
    assert all(value[i] is item for i, item in enumerate(original))


@pytest.mark.parametrize("key", ["schema_version", "version", "config_version"])
@pytest.mark.parametrize("case", ["oversized", "quoted", "inf", "-inf", "nan"])
def test_r22_numeric_signature(key, case):
    if case == "oversized":
        value = 10**5000
    elif case == "quoted":
        value = "9" * 5000
    else:
        value = float(case)
    data = {key: value}
    for report in (
        validate_config(data),
        readiness.assess_simulation_readiness(data),
        readiness.assess_simulation_readiness(SimpleNamespace(_config=data)),
    ):
        [issue] = report.errors
        assert issue.rule_id == "schema_version"
        assert issue.yaml_path == key
        assert key in issue.message
    for convert in (yu.to_current_schema, SchemaMigrator().migrate):
        with pytest.raises(yu.YamlUpgradeError, match=key):
            convert(data)
    with pytest.raises(yu.YamlUpgradeError, match=key):
        yu._detect_signature(data)


@pytest.mark.parametrize("key", ["schema_version", "version", "config_version"])
def test_r22_oversized_yaml_integer(key, tmp_path):
    text = f"{key}: " + "9" * 5000
    with pytest.raises(yu.YamlUpgradeError) as caught:
        yu.load_yaml_bounded(text)
    assert yu.is_invalid_yaml_error(caught.value)
    _check_yaml_codes(text, tmp_path)
    source = tmp_path / "in.yml"
    for report in (
        validate_config(source),
        readiness.assess_simulation_readiness(SimpleNamespace(_config=source)),
    ):
        [issue] = report.errors
        assert issue.rule_id == "yaml_parse_error"


@pytest.mark.parametrize("key", ["schema_version", "version", "config_version"])
@pytest.mark.parametrize("case", ["oversized", "quoted", "inf", "nan"])
def test_r23_authored_version_path(tmp_path, key, case):
    # Hex reaches the label check with the exact integer. An unquoted decimal
    # this long fails earlier, in the YAML constructor (covered above).
    if case == "oversized":
        value = hex(10**5000)
    elif case == "quoted":
        value = '"' + "9" * 5000 + '"'
    else:
        value = "." + case
    path = tmp_path / "input.yml"
    path.write_text(f"{key}: {value}\n", encoding="utf-8")
    [issue] = validate_config(path).errors
    assert issue.rule_id == "schema_version"
    assert issue.yaml_path == key
    for options in (["--dry-run"], []):
        result = CliRunner().invoke(cli, ["--format", "json", *options, str(path)])
        assert result.exit_code == 1, result.output
        [error] = json.loads(result.stdout)["errors"]
        assert error["yaml_path"] == key
        assert "field" not in error and "schema_path" not in error and "hint" not in error


@pytest.mark.parametrize("status", [
    "[OK] Success", "[!] Needs review", "Skipped", "Would migrate", "Error",
])
def test_r23_migrate_ascii(tmp_path, status):
    source = tmp_path / "old.yml"
    text = "schema_version: '2026.6.dev9'\n"
    if status == "Skipped":
        text = f"schema_version: '{CURRENT_SCHEMA_VERSION}'\n"
    elif status == "[!] Needs review":
        text += "sites: []\n"
    elif status == "Error":
        text = "a: &a [*a]\n"
    source.write_text(text, encoding="utf-8")
    options = ["--dry-run"] if status == "Would migrate" else []
    result = CliRunner().invoke(schema_cli, ["migrate", *options, str(source)])
    assert result.exit_code == int(status == "Error"), result.output
    assert result.output.isascii(), result.output
    assert status in result.output
    if status == "Error":
        assert "[X]" in result.output


@pytest.mark.parametrize("out_format", ["json", "text"])
def test_r23_migrate_output_directory_error(tmp_path, out_format):
    source = tmp_path / "old.yml"
    source.write_text("schema_version: '2026.6.dev9'\n", encoding="utf-8")
    target = tmp_path / "existing"
    target.write_bytes(b"keep")
    result = CliRunner().invoke(
        schema_cli, ["migrate", "--format", out_format, "--output-dir", str(target), str(source)]
    )
    assert result.exit_code == 1, result.output
    assert target.read_bytes() == b"keep"
    if out_format == "json":
        envelope = json.loads(result.stdout)
        assert envelope["status"] == "error"
        assert envelope["warnings"] == []
        assert envelope["data"] == {
            "target_version": CURRENT_SCHEMA_VERSION, "dry_run": False, "results": [],
        }
        [error] = envelope["errors"]
        assert error["file"] == str(target) and str(target) in error["message"]
    else:
        assert "Error:" in result.output and str(target) in result.output


def test_r22_graph_envelopes(tmp_path):
    _check_yaml_codes("a: &a [*a]", tmp_path)


@pytest.mark.parametrize("position", ["root", "nested", "model"])
@pytest.mark.parametrize("route", ["validate", "readiness", "document", "current", "migrator"])
def test_r22_proxy_length_overflow(position, route):
    class Oversized(dict):
        def __len__(self):
            return 10**30

    proxy = MappingProxyType(Oversized())
    data = proxy if position == "root" else {"probe": proxy}
    if position == "model":
        cfg = SUEWSConfig.model_construct()
        cfg.__pydantic_extra__ = data
        data = cfg if route in {"validate", "readiness"} else {"model": cfg}
    if route == "validate":
        _one_error(validate_config(data).errors, "A", "length")
    elif route == "readiness":
        for source in (data, SimpleNamespace(_config=data)):
            report = readiness.assess_simulation_readiness(source)
            _one_error(report.errors, "A", "length")
    else:
        with pytest.raises(yu.GraphError, match="length"):
            _call(route, data, None, None, None)


@pytest.mark.parametrize("mixed", [False, True])
def test_r22_schema_migration_results(tmp_path, mixed):
    valid = Path("test/fixtures/release_configs/2026.6.5.yml")
    args = ["migrate", "--format", "json", "--dry-run", str(valid)]
    if mixed:
        bad = tmp_path / "bad.yml"
        bad.write_text("a: &a [*a]", encoding="utf-8")
        args.append(str(bad))
    result = CliRunner().invoke(schema_cli, args)
    assert result.exit_code == int(mixed), result.output
    envelope = json.loads(result.stdout)
    [row] = envelope["data"]["results"]
    assert row["file"] == valid.name and row["status"] == "would_migrate"
    if mixed:
        [error] = envelope["errors"]
        assert error["file"] == bad.name and error["issue_code"] == "INVALID_DOCUMENT"
    else:
        assert not envelope["errors"]


@pytest.mark.parametrize("case", [
    "positive", "negative", "nested", "tuple", "frozen", "proxy", "ordered", "custom", "subclass",
])
@pytest.mark.parametrize("route", [
    "graph", "validate", "readiness", "from_dict", "live", "revalidate",
])
def test_r24_unrenderable_key(case, route):
    class IntegerKey(int):
        pass

    class BadKey(Enum):
        KEY = 1

        def __str__(self):
            raise RuntimeError("cannot render key")

    large = 10**5000
    data = {
        "positive": {large: 1},
        "negative": {-large: 1},
        "nested": {"model": {large: 1}},
        "tuple": {(large,): 1},
        "frozen": {frozenset({large}): 1},
        "proxy": MappingProxyType({large: 1}),
        "ordered": OrderedDict({large: 1}),
        "custom": {BadKey.KEY: 1},
        "subclass": {IntegerKey(large): 1},
    }[case]
    if route in {"live", "revalidate"}:
        model = SUEWSConfig()
        model.__pydantic_extra__ = {"probe": data}
        if route == "live":
            _one_error(validate_config(model).errors, "A", "mapping key")
        else:
            with pytest.raises(_yaml_io.GraphError, match="mapping key"):
                model.revalidate()
    elif route in {"validate", "readiness"}:
        assess = validate_config if route == "validate" else readiness.assess_simulation_readiness
        _one_error(assess(data).errors, "A", "mapping key")
    else:
        with pytest.raises(_yaml_io.GraphError, match="mapping key"):
            (check_graph if route == "graph" else SUEWSConfig.from_dict)(data)


@pytest.mark.parametrize("text", [
    "model:\n  control:\n    !!value tstep: 300",
    "? !!value tstep\n: 300",
    '? !!str {!!value tstep: name}\n: 300',
    '!!value "": 1',
    "!!value [a]: 1",
    "!!value {a: 1}: 1",
    "x: !!value foo",
])
def test_r24_value_tag_refusal(text, tmp_path):
    for load in (yu.load_yaml_bounded, style_ledger.StyleLedger.from_yaml_text):
        with pytest.raises(yaml.constructor.ConstructorError) as caught:
            load(text)
        assert caught.value.problem_mark.index == text.index("!!value")
    source = tmp_path / "bad.yml"
    source.write_text(text, encoding="utf-8")
    [issue] = validate_config(source).errors
    assert issue.rule_id == "yaml_parse_error"
    _check_yaml_codes(text, tmp_path)


@pytest.mark.parametrize("key", ["=", "!!value ="])
def test_r24_default_value_key(key):
    text = f"{key} : 300"
    assert yu.load_yaml_bounded(text) == {"=": 300}
    assert style_ledger.StyleLedger.from_yaml_text(text).paths() == ("=",)
    assert yu.load_yaml_bounded(f"? !!str {{{key} : name}}\n: 300") == {"name": 300}


@pytest.mark.parametrize("failure", ["version", "yaml", "graph", "unreadable"])
def test_r24_migration_source_paths(tmp_path, monkeypatch, failure):
    valid = Path("test/fixtures/release_configs/2026.6.5.yml").read_bytes()
    monkeypatch.chdir(tmp_path)
    good, bad = Path("a/site.yml"), Path("b/site.yml")
    for path in (good, bad):
        path.parent.mkdir()
    good.write_bytes(valid)
    if failure == "unreadable":
        bad.mkdir()
    else:
        bad.write_text({
            "version": "schema_version: '9999.1'",
            "yaml": "x: [",
            "graph": "a: &a [*a]",
        }[failure], encoding="utf-8")
    result = CliRunner().invoke(
        schema_cli, ["migrate", "--format", "json", "--dry-run", str(good), str(bad)]
    )
    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    [row] = envelope["data"]["results"]
    [error] = envelope["errors"]
    assert row["status"] == "would_migrate"
    assert row["file"] == error["file"] == "site.yml"
    assert (row["source_path"], error["source_path"]) == (str(good), str(bad))
    if failure == "version":
        assert "No migration path" in error["message"]


def test_r24_migration_output_error_paths(tmp_path):
    sources = [tmp_path / "first.yml", tmp_path / "second.yml"]
    for source in sources:
        source.touch()
    target = tmp_path / "existing"
    target.touch()
    result = CliRunner().invoke(
        schema_cli,
        ["migrate", "--format", "json", "--output-dir", str(target), *map(str, sources)],
    )
    assert result.exit_code == 1, result.output
    errors = json.loads(result.stdout)["errors"]
    assert [(e["file"], e["source_path"]) for e in errors] == [
        (str(target), str(source)) for source in sources
    ]


def _large_yaml_integer(kind):
    return {
        "hex": "0x1" + "0" * 5000,
        "octal": "01" + "0" * 5000,
        "binary": "0b1" + "0" * 17000,
        "sexagesimal": ":".join(["1"] * 3000),
    }[kind]


def _large_key_yaml(kind, nested):
    prefix = "model:\n  physics:\n" if nested else ""
    indent = "    " if nested else ""
    return f"{prefix}{indent}? {_large_yaml_integer(kind)}\n{indent}: 1\n"


@pytest.mark.parametrize("kind", ["hex", "octal", "binary", "sexagesimal"])
@pytest.mark.parametrize("nested", [False, True])
@pytest.mark.parametrize("load", [
    _yaml_io.load_user_yaml, style_ledger.StyleLedger.from_yaml_text, ConfigDocument.from_text,
])
def test_r25_yaml_key(load, kind, nested):
    with pytest.raises(_yaml_io.GraphError, match="mapping key"):
        load(_large_key_yaml(kind, nested))


def test_r25_unhashable_yaml_key():
    with pytest.raises(yaml.constructor.ConstructorError, match="found unhashable key"):
        _yaml_io.load_user_yaml("? [1, 2]\n: 1\n")


def _validation_error(path, mode, dry_run):
    args = ["--format", "json", "--forcing", "off", "--mode", mode]
    if dry_run:
        args.append("--dry-run")
    result = CliRunner().invoke(cli, [*args, str(path)])
    assert result.exit_code == 1, result.output
    [error] = json.loads(result.stdout)["errors"]
    return error


@pytest.mark.parametrize("nested", [False, True])
@pytest.mark.parametrize("kind", ["hex", "octal", "binary", "sexagesimal", "value"])
def test_r25_yaml_admission(tmp_path, kind, nested):
    path = tmp_path / "input.yml"
    if kind == "value":
        prefix = "model:\n  physics:\n    snow" if nested else "x"
        text = f"{prefix}: {_large_yaml_integer('hex')}\n"
    else:
        text = _large_key_yaml(kind, nested)
    path.write_text(text, encoding="utf-8")
    expected = "document.invalid"
    for mode in ("public", "dev"):
        [issue] = validate_config(path, mode=mode).errors
        assert issue.code == expected
        for dry_run in (False, True):
            error = _validation_error(path, mode, dry_run)
            assert error["issue_code"] == expected
            assert isinstance(error["code"], int)


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_r25_parse_identity(tmp_path, mode):
    path = tmp_path / "broken.yml"
    path.write_text("a: [", encoding="utf-8")
    error = _validation_error(path, mode, False)
    expected = "document.yaml_syntax"
    assert error["code"] == 2004
    assert error["code_name"] == "INVALID_YAML"
    assert error["issue_code"] == expected


_FOLDS = [
    ({"rc_method": 1, "capacitance": 0, "stebbs": {"enabled": True}},
     "capacitance", "capacitance"),
    ({"rcmethod": 1, "rc_method": 2, "outer_cap_fraction": 0, "stebbs": {"enabled": True}},
     "capacitance", "outer_cap_fraction"),
    ({"capacitance": 1, "stebbs": {"rc_method": 0}}, "capacitance", "stebbs.rc_method"),
    ({"stebbs": {"rc_method": 0, "rcmethod": 1}}, "capacitance", "stebbs.rc_method"),
    ({"setpointmethod": 1, "setpoint": 0, "stebbs": {}}, "setpoint", "setpoint"),
    ({"setpoint": 1, "stebbs": {"setpointmethod": 0}}, "setpoint", "stebbs.setpointmethod"),
]


def _prepare_entry(data):
    return engine._prepare_validation_entry(data, data, None, first_phase="A")


@pytest.mark.parametrize(("physics", "leaf", "winner"), _FOLDS)
def test_r25_fold_winner(physics, leaf, winner):
    entry = _prepare_entry({"model": {"physics": physics}})
    assert entry.ranked["model"]["physics"]["stebbs"][leaf] == 0
    assert entry.written_switch_paths[f"model.physics.stebbs.{leaf}"] == f"model.physics.{winner}"


def _scalar_paths(node, prefix="model.physics"):
    if isinstance(node, dict):
        for key, child in node.items():
            yield from _scalar_paths(child, f"{prefix}.{key}")
    else:
        yield prefix


settings.register_profile("suews-folds", derandomize=True, max_examples=50)
_FOLD_VALUES = st.dictionaries(
    st.sampled_from(["capacitance", "rc_method", "rcmethod", "outer_cap_fraction",
                     "setpoint", "setpointmethod", "snow", "snow_use"]),
    st.sampled_from([0, 1, "unknown", None]),
)


@settings.get_profile("suews-folds")
@given(flat=_FOLD_VALUES, nested=_FOLD_VALUES)
def test_r25_ranked_scalar_paths(flat, nested):
    physics = {**flat, "stebbs": nested}
    authored = set(_scalar_paths(physics))
    entry = _prepare_entry({"model": {"physics": physics}})
    ranked = set(_scalar_paths(entry.ranked["model"]["physics"]))
    assert ranked <= authored | entry.written_switch_paths.keys()
    assert set(entry.written_switch_paths.values()) <= authored


@pytest.mark.parametrize(("physics", "leaf", "winner"), [
    *_FOLDS,
    ({"capacitance": 1, "outer_cap_fraction": 0, "stebbs": {"enabled": True}},
     "capacitance", "capacitance"),
])
@pytest.mark.parametrize("staged", [False, True])
def test_r25_fold_diagnostics(physics, leaf, winner, staged, tmp_path):
    physics = deepcopy(physics)
    physics["stebbs"]["enabled"] = True
    parent = physics["stebbs"] if "." in winner else physics
    parent[winner.split(".")[-1]] = "not_a_scheme"
    data = {"model": {"physics": physics}}
    source = tmp_path / "input.yml"
    if staged:
        source.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    report = validate_config(
        source if staged else data, mode="dev", continue_on_error=True, write_outputs=staged
    )
    authored = f"model.physics.{winner}"
    canonical = f"model.physics.stebbs.{leaf}"
    assert [
        (i.code, i.rule_id)
        for i in report.errors
        if i.yaml_path == authored
    ] == [("scheme.unknown_name", "invalid_field_value")]
    blocked = {path for rec in report.rule_evaluations for path in rec.get("blocked_by", [])}
    assert authored in blocked and canonical not in blocked
    assert not any(i.phase in {"B", "C"} and i.yaml_path == canonical for i in report.errors)


@pytest.mark.parametrize("case", [
    "basename", "suffix", "same", "symlink", "hardlink", "cross", "case", "unicode",
])
@pytest.mark.parametrize("out_format", ["text", "json"])
@pytest.mark.parametrize("dry_run", [False, True])
def test_r25_migration_collision(tmp_path, monkeypatch, case, out_format, dry_run):
    monkeypatch.chdir(tmp_path)
    sources = {
        "basename": ["a/config.yml", "b/config.yml"],
        "suffix": ["c.yml", "c.yaml"],
        "cross": ["a/first.yml", "b/second.yml", "b/third.yml"],
        "case": ["a/Test.yml", "b/test.yml"],
        "unicode": ["a/\u00e9.yml", "b/e\u0301.yml"],
    }.get(case, ["d.yml"])
    args = ["migrate", "--format", out_format]
    if case != "suffix":
        args.extend(["-o", "." if case == "same" else "out"])
    if dry_run:
        args.append("--dry-run")
    for source in sources:
        path = Path(source)
        path.parent.mkdir(exist_ok=True)
        path.write_text("schema_version: '2026.6.dev9'\n", encoding="utf-8")
    if case in {"symlink", "hardlink", "cross"}:
        Path("out").mkdir()
        dest = Path("out") / Path(sources[0]).name
        if case == "hardlink":
            dest.hardlink_to(sources[0])
        else:
            dest.symlink_to(Path(sources[-1]).absolute())

    def contents():
        return {p: None if p.is_dir() else p.read_bytes() for p in tmp_path.rglob("*")}

    before = contents()
    result = CliRunner().invoke(schema_cli, [*args, *sources])
    assert result.exit_code == 1, result.output
    assert contents() == before
    if out_format == "json":
        envelope = json.loads(result.stdout)
        assert envelope["data"]["results"] == []
        errors = envelope["errors"]
        assert [e["source_path"] for e in errors] == (sources[:1] if case == "cross" else sources)
        for error in errors:
            assert error["file"] == Path(error["source_path"]).name
            assert error["message"]
    else:
        assert result.output.isascii()
        assert "Error:" in result.output


@pytest.mark.parametrize("dry_run", [False, True])
def test_r25_unchanged_single_input(tmp_path, dry_run):
    source = tmp_path / "current.yml"
    source.write_text(f"schema_version: '{CURRENT_SCHEMA_VERSION}'\n", encoding="utf-8")
    args = ["migrate", "--format", "json", "-o", str(tmp_path), str(source)]
    result = CliRunner().invoke(schema_cli, [*args, "--dry-run"] if dry_run else args)
    assert result.exit_code == 0, result.output
    [row] = json.loads(result.stdout)["data"]["results"]
    assert row["status"] == "skipped"


@pytest.mark.parametrize("target", ["x", "gridiv", "lat", "my_extra", "enabled", "include_qf"])
def test_r25_integer_value(target):
    data = yaml.safe_load((files("supy") / "sample_data" / "sample_config.yml").read_bytes())
    site = data["sites"][0]
    physics = data["model"]["physics"]
    huge = 10**5000
    if target == "x":
        data = {"x": huge}
    elif target == "gridiv":
        site["gridiv"] = huge
    elif target == "lat":
        site["properties"]["lat"]["value"] = huge
    elif target == "enabled":
        physics["stebbs"]["enabled"] = huge
    elif target == "include_qf":
        physics["storage_heat"]["ohm"]["include_qf"] = huge
    else:
        physics[target] = huge
    [issue] = validate_config(data, mode="dev").errors
    assert issue.rule_id == "invalid_document"
    if target == "x":
        _assert_integer_export_refused(huge, [])


@pytest.mark.parametrize("load", [
    SUEWSConfig.from_dict, cfg_mod.convert_to_current_schema, yu.to_current_schema,
    ConfigDocument.from_dict,
], ids=["model", "convert", "upgrade", "document"])
@pytest.mark.parametrize("case", ["historic", "snow", "extra", "nested", "label_container"])
def test_r25_integer_readers(load, case):
    huge = 10**5000
    data = {
        "historic": {"schema_version": "2026.1", "sites": [{"gridiv": huge}]},
        "snow": {"model": {"physics": {"snow": huge}}},
        "extra": {"x": huge},
        "nested": {"x": {"version": -huge}},
        "label_container": {"config_version": [huge]},
    }[case]
    with pytest.raises(_yaml_io.GraphError, match="integer"):
        load(data)


def test_r25_integer_migration(tmp_path):
    source = tmp_path / "old.yml"
    source.write_text("schema_version: '2026.1'\nsites:\n- gridiv: " + hex(10**5000), encoding="utf-8")
    dest = tmp_path / "new.yml"
    with pytest.raises(_yaml_io.GraphError, match="integer"):
        yu.upgrade_yaml(source, dest)
    result = CliRunner().invoke(schema_cli, ["migrate", "--format", "json", str(source)])
    assert result.exit_code == 1
    [error] = json.loads(result.stdout)["errors"]
    assert error["issue_code"] == "INVALID_DOCUMENT"
    assert list(tmp_path.iterdir()) == [source]


def _historic_weekday_clash():
    return {
        "schema_version": "2026.6.dev18",
        "model": {"physics": {"snow": 0, "snow_use": 1}},
        "sites": [{"properties": {"irrigation": {"daywat": {"monday": 10**400}}}}],
    }


def _malformed_mappings():
    for value in (None, 1, "bad", [], [1]):
        yield {"model": value}
        yield {"model": {"physics": value}}
        yield {"model": {"control": value}}
        yield {"sites": value}
    for key in (None, 1, False, ("x",), "stebbs.enabled", "model.physics", 10**5000):
        yield {key: 1}
        yield {"model": {"physics": {key: "x"}}}
    for key in ("schema_version", "version", "config_version"):
        for label in (True, {}, [], "unknown", 10**5000, float("inf")):
            yield {key: label}
    for physics, _, _ in _FOLDS:
        yield {"model": {"physics": physics}}
    for value in (None, [], 1, "bad", {"value": 0}):
        yield {"model": {"physics": {
            "storage_heat": {"ohm": {"include_qf": value, "ohm_inc_qf": 1}},
            "storageheatmethod": 1, "ohm_inc_qf": 0,
        }}}
    for forcing in (None, "file", {"file": "a"}):
        for output in ([], "dir", {"file": "b"}):
            yield {"model": {"control": {"forcing": forcing, "output": output}}}
    for number in (10**5000, float("inf"), float("-inf"), float("nan")):
        yield {"model": {"physics": {"snow": number}}}
        yield {"schema_version": "2026.1", "sites": [{"gridiv": number}]}
        yield {"x": number}
    yield _historic_weekday_clash()


@pytest.mark.parametrize("load", [
    validate_config, _prepare_entry, SUEWSConfig.from_dict, cfg_mod.convert_to_current_schema,
    yu.to_current_schema, ConfigDocument.from_dict,
], ids=["validate", "entry", "model", "convert", "upgrade", "document"])
@pytest.mark.parametrize("data", tuple(_malformed_mappings()))
def test_r25_totality(load, data):
    try:
        load(deepcopy(data))
    except (_yaml_io.GraphError, ValidationError, yu.YamlUpgradeError,
            field_names.SpellingClashError, SpellingClashError):
        return
    except ValueError as exc:
        assert type(exc) is ValueError
        assert str(exc).startswith(("SUEWS Configuration Validation Error", "configuration:"))


def test_r26_historic_weekday_clash():
    errors = validate_config(_historic_weekday_clash()).errors
    [clash] = [i for i in errors if i.rule_id == "spelling_clash"]
    assert clash.yaml_path == "model.physics.snow_use"
    assert "'snow'" in clash.message and "'snow_use'" in clash.message
    # An integer too large for a float is named as the catalogue names it.
    assert any(
        i.code == "value.not_finite"
        and "valid number" in i.message
        and i.yaml_path == "sites[0].properties.irrigation.daywat.monday"
        for i in errors
    )


@pytest.mark.parametrize("stage", ["context", "handler"])
def test_r26_migration_overflow(stage):
    def overflow(document):
        return float(10**400)

    context = overflow if stage == "context" else None
    steps = [] if context else [(("old", "new"), overflow)]
    with pytest.raises(yu.YamlUpgradeError, match="unexpected structure") as caught:
        yu._run_migration({}, steps, migration_context=context)
    assert isinstance(caught.value.__cause__, OverflowError)


@pytest.mark.parametrize("route", ["construct", "unchecked", "legacy", "reentrant"])
def test_r26_live_label_bypass(route):
    gate = cfg_mod.exit_gate
    if route == "construct":
        model = SUEWSConfig.model_construct(schema_version="2026.5")
    else:
        model = SUEWSConfig.from_dict({}, use_conditional_validation=route != "unchecked")
        if route == "legacy":
            gate.set_admission(model, gate.ADMISSION_LEGACY_DF_STATE)
        model.schema_version = "2026.5"
    token = gate.REVALIDATING.set(route == "reentrant")
    try:
        assert model.revalidate() is None
    finally:
        gate.REVALIDATING.reset(token)
    [issue] = validate_config(model).errors
    assert issue.rule_id == "schema_version"


@pytest.mark.parametrize("label", ["2026.5", "unknown", 7])
@pytest.mark.parametrize("method", ["revalidate", "to_yaml", "to_df_state", "validate_for_engine"])
def test_r26_validated_live_label(tmp_path, sample_config_loaded, label, method):
    model = sample_config_loaded.model_copy(deep=True)
    assert cfg_mod.exit_gate.admission(model) == cfg_mod.exit_gate.ADMISSION_VALIDATED
    model.revalidate()
    # Simulate a corrupt live field without triggering assignment validation.
    model.__dict__["schema_version"] = label
    message = "Expected current schema_version" if isinstance(label, str) else "valid string"
    with pytest.raises(ValueError, match=message):
        if method == "to_yaml":
            model.to_yaml(str(tmp_path / "export.yml"))
        else:
            getattr(model, method)()
    assert not list(tmp_path.iterdir())


def test_r26_retired_parameter_comment(tmp_path):
    path = tmp_path / "input.yml"
    path.write_text(
        "schema_version: 2026.6.dev27\n"
        "model:\n"
        "  control:\n"
        "    tstep: bad # keep this note\n"
        "  physics:\n"
        "    stebbs:\n"
        "      parameters:\n"
        "        value: 1 # Parameter source selected by survey\n"
        "      capacitance: {value: 1}\n",
        encoding="utf-8",
    )
    validate_config(path, write_outputs=True)
    [updated] = tmp_path.glob("updated*.yml")
    rendered = updated.read_text(encoding="utf-8")
    stebbs = yaml.safe_load(rendered)["model"]["physics"]["stebbs"]
    assert "parameters" not in stebbs and stebbs["capacitance"] == {"value": 1}
    assert "Parameter source selected by survey" not in rendered
    assert "tstep: bad # keep this note" in rendered


def test_r26_sequence_comments():
    source = "sites:\n- x: 1 # first\n- x: 1 # second\n"
    rendered = engine.phase_a._dump_yaml_text(yaml.safe_load(source), source_text=source)
    assert rendered == source


@pytest.mark.parametrize("source", ["x: [", "x: 1 # a\nx: 1 # b", "x: 2 # changed"])
def test_r26_comment_fallback(source):
    rendered = engine.phase_a._retain_migration_comments("# heading\n" + source, "x: 1\n")
    assert rendered == "# heading\nx: 1\n"


def test_r26_existing_comment():
    rendered = engine.phase_a._retain_migration_comments("x: 1 # old", "x: 1 # kept\n")
    assert rendered == "x: 1 # kept\n"


def test_r26_unquoted_comment_separator():
    source = "x: 'abc'#text\n"
    rendered = engine.phase_a._dump_yaml_text(yaml.safe_load(source), source_text=source)
    assert rendered == "x: abc #text\n"
    assert yaml.safe_load(rendered) == {"x": "abc"}


def _assert_integer_export_refused(value, items):
    class Export(BaseModel):
        value: int
        items: list

    model = Export(value=value, items=items)
    with pytest.raises(_yaml_io.GraphError, match="integer value"):
        cfg_mod.exit_gate.revalidate(model, type(model).model_validate)


@pytest.mark.parametrize("shared", [False, True])
def test_r26_integer_value_export(shared):
    child = []
    _assert_integer_export_refused(10**5000, [child, child] if shared else [])


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_r26_parse_identity(tmp_path, mode):
    path = tmp_path / "invalid.yml"
    path.write_text("broken: [", encoding="utf-8")
    error = _validation_error(path, mode, False)
    assert error["issue_code"] == "document.yaml_syntax"
    assert error["code_name"] == "INVALID_YAML"
    assert error["code"] == 2004


@pytest.mark.parametrize("source", [".", "subdir"])
@pytest.mark.parametrize("out_format", ["json", "text"])
@pytest.mark.parametrize("dry_run", [True, False])
def test_r26_directory_preflight(tmp_path, monkeypatch, source, out_format, dry_run):
    monkeypatch.chdir(tmp_path)
    Path("subdir").mkdir()
    args = ["migrate", "--format", out_format]
    if dry_run:
        args.append("--dry-run")
    else:
        Path("valid.yml").write_text("schema_version: 2026.6.dev27\n", encoding="utf-8")
        args.extend(["-o", "out", "valid.yml"])
    result = CliRunner().invoke(schema_cli, [*args, source])
    assert result.exit_code == 1, result.output
    assert not Path("out").exists()
    if out_format == "json":
        envelope = json.loads(result.stdout)
        assert envelope["data"]["results"] == []
        [error] = envelope["errors"]
        assert error["file"] == error["source_path"] == source
        assert source in error["message"]
    else:
        assert "Error:" in result.output and source in result.output


@pytest.mark.parametrize("kind", ["hex", "octal", "binary", "sexagesimal"])
def test_r27_yaml_integer_value(kind):
    with pytest.raises(_yaml_io.GraphError, match="integer value"):
        _yaml_io.load_user_yaml(f"x: {_large_yaml_integer(kind)}\n")


@pytest.mark.parametrize("as_key", [False, True])
def test_r27_explicit_int_sexagesimal_overflow(as_key):
    raw = _large_yaml_integer("sexagesimal")
    if as_key:
        text = f"? !!int {raw}\n: 1\n"
        pattern = "mapping key"
    else:
        text = f"x: !!int {raw}\n"
        pattern = "integer value"
    with pytest.raises(_yaml_io.GraphError, match=pattern):
        _yaml_io.load_user_yaml(text)


@pytest.mark.parametrize("key", ["x", "schema_version", "version", "config_version"])
@pytest.mark.parametrize("route", ["updater", "--backup", "--no-backup", "migrate"])
def test_r27_integer_write_refusal(tmp_path, key, route):
    path = tmp_path / "input.yml"
    original = f"{key}: 0x{'f' * 4000}\n".encode()
    path.write_bytes(original)
    if route == "updater":
        assert not update_yaml_schema_version(path, auto_current=True)
    else:
        args = ["migrate", "--format", "json"] if route == "migrate" else ["version", "--update", route]
        result = CliRunner().invoke(schema_cli, [*args, str(path)])
        assert result.exit_code == 1, result.output
        assert isinstance(result.exception, SystemExit)
        if route == "migrate":
            [error] = json.loads(result.stdout)["errors"]
            assert error["source_path"] == str(path)
            assert "cannot be represented as text" in error["message"]
    assert list(tmp_path.iterdir()) == [path]
    assert path.read_bytes() == original


@pytest.mark.parametrize("route", ["updater", "--backup", "--no-backup", "migrate"])
def test_r27_dump_failure_preserves_files(tmp_path, route):
    path = tmp_path / "old.yml"
    path.write_bytes(b"schema_version: 2026.6.dev27\n")
    dest = tmp_path / "old.migrated.yml"
    dest.write_bytes(b"previous output\n")
    before = {p: p.read_bytes() for p in tmp_path.iterdir()}
    with patch.object(yaml, "dump", side_effect=ValueError("cannot serialise")) as dump:
        if route == "updater":
            assert not update_yaml_schema_version(path, auto_current=True)
        else:
            args = ["migrate"] if route == "migrate" else ["version", "--update", route]
            result = CliRunner().invoke(schema_cli, [*args, str(path)])
            assert result.exit_code == 1, result.output
        dump.assert_called_once()
    assert {p: p.read_bytes() for p in tmp_path.iterdir()} == before


@pytest.mark.parametrize("file_input", [True, False])
def test_r27_phase_c_integer(tmp_path, file_input):
    if file_input:
        source = tmp_path / "input.yml"
        source.write_text("x: 0x" + "f" * 4000, encoding="utf-8")
        result = validate_phase_c(input_yaml_file=str(source))
    else:
        source = {"x": 10**5000}
        result = validate_phase_c(raw_data=source)
    [issue] = validate_config(source).errors
    assert [i.rule_id for i in result.issues] == [issue.rule_id] == ["invalid_document"]
    assert [(r.rule_id, r.status, r.reason) for r in result.rule_evaluations] == [
        ("pydantic_model", "blocked", "parse_failed"),
        ("critical_physics_nulls", "blocked", "parse_failed"),
        ("land_cover_sum_kernel", "blocked", "parse_failed"),
    ]


def test_r27_live_phase_c_integer():
    model = SUEWSConfig()
    model.__pydantic_extra__ = {"x": 10**5000}
    result = validate_phase_c(raw_data=model)
    assert [i.rule_id for i in result.issues] == ["invalid_document"]
    assert [r.status for r in result.rule_evaluations] == ["blocked"] * 3
    assert [r.reason for r in result.rule_evaluations] == ["parse_failed"] * 3


def test_r27_integer_label():
    data = _yaml_io.load_user_yaml("schema_version: 0x" + "f" * 4000)
    [issue] = validate_config(data).errors
    assert issue.rule_id == "schema_version"
    [standalone] = validate_phase_c(raw_data={"schema_version": 10**5000}).issues
    assert "schema_version cannot be represented as text" in standalone.message


@pytest.mark.parametrize("source", ["missing.yml", "broken.yml", "unreadable.yml"])
@pytest.mark.parametrize("mode", ["dry-run", "json", "text"])
def test_r27_mixed_migration(tmp_path, monkeypatch, source, mode):
    monkeypatch.chdir(tmp_path)
    valid = Path("valid.yml")
    valid.write_bytes(b"schema_version: 2026.6.dev27\n")
    if source == "broken.yml":
        Path(source).symlink_to("missing.yml")
        expected = "Broken symbolic link: broken.yml (target does not exist)"
    elif source == "unreadable.yml":
        Path(source).touch()
        # Permissions alone cannot simulate this when CI runs as root.
        access = os.access

        def can_access(path, flags, **kwargs):
            if Path(path) == Path(source) and flags == os.R_OK:
                return False
            return access(path, flags, **kwargs)

        monkeypatch.setattr(os, "access", can_access)
        expected = "Permission denied: unreadable.yml"
    else:
        expected = "Path 'missing.yml' does not exist."
    before = set(tmp_path.iterdir())
    args = ["migrate", "-o", "out"]
    if mode != "text":
        args.extend(["--format", "json"])
    if mode == "dry-run":
        args.append("--dry-run")
    result = CliRunner().invoke(schema_cli, [*args, str(valid), source])
    assert result.exit_code == 1, result.output
    assert set(tmp_path.iterdir()) == before
    assert valid.read_bytes() == b"schema_version: 2026.6.dev27\n"
    if mode == "text":
        assert expected in result.output
    else:
        envelope = json.loads(result.stdout)
        assert envelope["status"] == "error"
        [error] = envelope["errors"]
        assert error["source_path"] == source and error["message"] == expected
        rows = envelope["data"]["results"]
        if mode == "dry-run":
            [row] = rows
            assert row["source_path"] == str(valid) and row["status"] == "would_migrate"
        else:
            assert not rows


@pytest.mark.parametrize("out_format", ["text", "json"])
def test_r27_missing_input(tmp_path, monkeypatch, out_format):
    monkeypatch.chdir(tmp_path)
    result = CliRunner().invoke(schema_cli, ["migrate", "--format", out_format, "missing.yml"])
    assert result.exit_code == 1, result.output
    assert "Path 'missing.yml' does not exist." in result.output
    if out_format == "json":
        envelope = json.loads(result.stdout)
        assert envelope["status"] == "error" and not envelope["data"]["results"]
        assert envelope["errors"][0]["source_path"] == "missing.yml"


@pytest.mark.parametrize("parent", ["storage_heat", "storageheatmethod"])
@pytest.mark.parametrize("leaf", ["ohm_inc_qf", "ohmincqf"])
def test_r27_nested_ohm_winner(parent, leaf):
    physics = {parent: {"scheme": 1, leaf: "bogus"}, "ohm_inc_qf": 0}
    data = {"schema_version": "2026.6.5", "model": {"physics": physics}}
    errors = validate_config(data, mode="dev", continue_on_error=True).errors
    flat = "model.physics.ohm_inc_qf"
    nested = f"model.physics.{parent}.{leaf}"
    assert [i.rule_id for i in errors if i.yaml_path == flat] == ["spelling_clash"]
    assert [(i.rule_id, i.code) for i in errors if i.yaml_path == nested] == [
        ("invalid_field_value", "scheme.unknown_name"),
    ]


def test_r27_invalid_unicode_escape(tmp_path):
    text = r'name: "\U00110000"'
    with pytest.raises(yaml.scanner.ScannerError):
        _yaml_io.load_user_yaml(text)
    _check_yaml_codes(text, tmp_path)
    source = tmp_path / "in.yml"
    for mode in ("public", "dev"):
        [issue] = validate_config(source, mode=mode).errors
        assert issue.rule_id == "yaml_parse_error"
        error = _validation_error(source, mode, False)
        assert error["issue_code"] == issue.code and error["code_name"] == "INVALID_YAML"
