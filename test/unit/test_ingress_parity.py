"""Configuration admission across YAML, Python, converter and live-model routes."""

from collections import UserList, deque
from collections.abc import Mapping, Sequence
import copy
from copy import deepcopy
from importlib import import_module
import json
from types import MappingProxyType, SimpleNamespace

from click.testing import CliRunner
from pydantic import BaseModel, ValidationError
import pytest
import yaml

from supy.cmd.validate_config import cli
from supy.data_model.configuration.migration import SchemaMigrator
from supy.data_model.core import config as cfg_mod, field_names
from supy.data_model.core._yaml_io import check_graph, detached_copy  # ruff: ignore[import-private-name]
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import engine, readiness, validate_config
from supy.data_model.validation.pipeline import style_ledger
from supy.data_model.validation.pipeline.consistency_checks import validate_phase_c
from supy.data_model.validation.pipeline.document import ConfigDocument
from supy.data_model.validation.rules import readonly_model
from supy.util.converter import yaml_upgrade as yu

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
    "path_c",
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
    "mapping_c",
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


def _fingerprint(root):
    """Record every edge by identity without recursively comparing unsafe inputs."""
    pending = [root]
    edges = {}
    while pending:
        node = pending.pop()
        if id(node) in edges:
            continue
        if isinstance(node, Mapping):
            children = [item for pair in node.items() for item in pair]
        elif isinstance(node, (list, tuple)):
            children = node
        elif isinstance(node, BaseModel):
            children = [vars(node), node.__pydantic_extra__]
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
        (cfg_mod, "deepcopy"),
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
        "migrate": lambda: yu.migrate_document(data, "2026.5"),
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
        return validate_config(path, write_outputs=True).errors
    if route.endswith("_c"):
        return validate_config(source, pipeline="C").errors
    return validate_config(source).errors


def _one_error(issues, phase, reason):
    assert [issue.code for issue in issues] == [f"{phase}.PIPELINE.INVALID_DOCUMENT"]
    assert issues[0].yaml_path is None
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
            assert "A.PIPELINE.INVALID_DOCUMENT" in result.output
        if route.endswith("json"):
            errors = json.loads(result.stdout)["errors"]
            assert [issue["code"] for issue in errors] == [
                "A.PIPELINE.INVALID_DOCUMENT"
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


@pytest.mark.timeout(10)
@pytest.mark.parametrize(
    "route", ["model", "proxy", "freeze", "direct", "unwrap", "readiness"]
)
@pytest.mark.parametrize(
    "case", ["composer", "cycle", "model_cycle", "private", "slot", "nested_proxy"]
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
    if case == "private":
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
        _one_error(report.errors, "A", reason)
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
        _one_error(validate_config(source).errors, "A", reason)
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


def _admitted_input(case):
    data = {"schema_version": "2026.5"}
    if case == "label":
        data["schema_version"] = []
    elif case == "sites":
        data["sites"] = {}
    elif case == "tuple":
        data["sites"] = (None,)
    elif case == "clash":
        data["model"] = {"control": deepcopy(_CONTROL)}
    else:
        data["sites"] = [{"gridiv": i} for i in range(160)]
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
                for i in range(160):
                    paths.update({f"sites[{i}]", f"sites[{i}].gridiv"})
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
            rendered.extend((i.code, i.yaml_path) for p in phases for i in p.issues)
            return render(phases, *args, **kwargs)

        monkeypatch.setattr(command, "_render_pipeline_result", record)
    result = call()
    assert result.exit_code == 1
    assert "INVALID_DOCUMENT" not in result.output
    if route.endswith("json"):
        errors = json.loads(result.stdout)["errors"]
        rendered = [(i["code"], i["yaml_path"]) for i in errors]
    else:
        assert "[X] Validation failed" in result.stdout
        assert "Readiness: cannot_run" in result.stdout
        if case == "clash":
            assert result.stdout.count("A.PIPELINE.SPELLING_CLASH") == 1
            assert "output_file" in result.stdout
    assert _expected_issue(case, route) in rendered


def _expected_issue(case, route):
    direct = route.startswith("direct")
    phase = "C" if route.endswith("_c") else "A"
    if case == "sites":
        return "C.PYDANTIC.LIST_TYPE", "sites"
    if case == "independent":
        if direct:
            return "C.DEFAULT_APPLIED.NAME", "name"
        code = (
            "A.MISSING_PARAM.CRITICAL"
            if phase == "A"
            else "C.MISSING_PARAM.NET_RADIATION"
        )
        return code, "model.physics.net_radiation"
    if direct:
        return "C.PYDANTIC.VALUE_ERROR", None
    if case == "clash":
        return f"{phase}.PIPELINE.SPELLING_CLASH", "model.control.output_file"
    return f"{phase}.PIPELINE.SCHEMA_VERSION", "schema_version"


@pytest.mark.parametrize("route", _TEXT + _MAPPING)
@pytest.mark.parametrize("case", ["label", "sites", "tuple", "clash", "independent"])
def test_admitted_inputs(route, case, tmp_path, monkeypatch):
    """Raw capture accepts these graphs. Semantic readers also check their content."""
    data = _admitted_input(case)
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
            assert [site.gridiv for site in call().sites] == list(range(160))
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
            i.code.endswith(("INVALID_DOCUMENT", "EXCEPTION")) for i in issues
        )
        assert _expected_issue(case, route) in [(i.code, i.yaml_path) for i in issues]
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


@pytest.mark.parametrize("route", ["detach", "style", "document", "constructor"])
def test_single_capture(route):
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
    else:
        issues = _call(route, data, path, None, text)
        expected = [("C.PYDANTIC.LIST_TYPE", "sites")]
        if route in {"mapping", "path"} and not isinstance(data["sites"], dict):
            expected.insert(0, ("STRUCTURE.SITES", "sites"))
        assert [(i.code, i.yaml_path) for i in issues if i.yaml_path == "sites"] == expected
        assert not any(i.code.endswith("EXCEPTION") for i in issues)
    assert data == yaml.safe_load(text)


@pytest.mark.parametrize("pipeline", ["ABC", "C"])
def test_older_schema_graph(pipeline, tmp_path):
    path = tmp_path / "in.yml"
    path.write_text("a: &a [*a]", encoding="utf-8")
    result = CliRunner().invoke(
        cli,
        [
            "--dry-run",
            "--schema-version",
            "2026.5",
            "-p",
            pipeline,
            "--format",
            "json",
            str(path),
        ],
    )
    assert result.exit_code == 1
    errors = json.loads(result.stdout)["errors"]
    assert [(i["issue_code"], i["schema_path"], i["code_name"]) for i in errors] == [
        (
            f"{pipeline[0]}.PIPELINE.INVALID_DOCUMENT",
            f"phase_{pipeline[0].lower()}",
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
