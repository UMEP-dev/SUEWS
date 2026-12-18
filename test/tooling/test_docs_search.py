"""Tests for Sphinx docs search domains, scoring, and selector cross-links."""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import shutil
import subprocess
from types import SimpleNamespace

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
DOCS_EXT_DIR = PROJECT_ROOT / "docs" / "source" / "_ext"
DOCS_STATIC_DIR = PROJECT_ROOT / "docs" / "source" / "_static"
DOCS_CONF_PATH = PROJECT_ROOT / "docs" / "source" / "conf.py"


def _load_module(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _make_domain(domain_cls):
    env = SimpleNamespace(domaindata={})
    return domain_cls(env)


def test_input_domain_exports_searchable_objects_and_handles_duplicates() -> None:
    pytest.importorskip("sphinx")
    mod = _load_module("input_domain_test", DOCS_EXT_DIR / "input_domain.py")
    domain = _make_domain(mod.InputDomain)

    domain.add_option("timezone", "inputs/yaml/config-reference/siteproperties")
    domain.add_option("stebbs", "inputs/yaml/config-reference/modelphysics")
    domain.add_option("stebbs", "inputs/yaml/config-reference/siteproperties")
    domain.add_option(
        "leaf_area_index",
        "inputs/yaml/config-reference/modelphysics",
        "input-option-laimethod",
    )
    domain.add_option("ref", "inputs/yaml/config-reference/modelphysics")
    domain.add_option("ref", "inputs/yaml/config-reference/siteproperties")

    objects = list(domain.get_objects())
    by_name = {obj[0]: obj for obj in objects}

    assert by_name["timezone"] == (
        "timezone",
        "timezone",
        "option",
        "inputs/yaml/config-reference/siteproperties",
        "input-option-timezone",
        0,
    )
    assert by_name["leaf_area_index"] == (
        "leaf_area_index",
        "leaf_area_index",
        "option",
        "inputs/yaml/config-reference/modelphysics",
        "input-option-laimethod",
        0,
    )
    assert by_name["modelphysics.stebbs"] == (
        "modelphysics.stebbs",
        "stebbs",
        "option",
        "inputs/yaml/config-reference/modelphysics",
        "input-option-stebbs",
        0,
    )
    assert by_name["siteproperties.stebbs"] == (
        "siteproperties.stebbs",
        "stebbs",
        "option",
        "inputs/yaml/config-reference/siteproperties",
        "input-option-stebbs",
        0,
    )
    # Ubiquitous `ref` metadata is demoted to priority 2 (unimportant)
    assert by_name["modelphysics.ref"][5] == 2
    assert by_name["siteproperties.ref"][5] == 2


def test_input_domain_clear_and_merge_preserve_other_docs() -> None:
    pytest.importorskip("sphinx")
    mod = _load_module("input_domain_merge_test", DOCS_EXT_DIR / "input_domain.py")
    domain = _make_domain(mod.InputDomain)

    domain.add_option("stebbs", "inputs/yaml/config-reference/modelphysics")
    domain.add_option("stebbs", "inputs/yaml/config-reference/siteproperties")
    domain.clear_doc("inputs/yaml/config-reference/modelphysics")

    assert domain.data["options"]["stebbs"] == [
        ("inputs/yaml/config-reference/siteproperties", "input-option-stebbs")
    ]

    other = _make_domain(mod.InputDomain)
    other.add_option("stebbs", "inputs/yaml/config-reference/modelphysics")
    domain.merge_domaindata(
        {"inputs/yaml/config-reference/modelphysics"}, other.data
    )
    assert sorted(domain.data["options"]["stebbs"]) == [
        ("inputs/yaml/config-reference/modelphysics", "input-option-stebbs"),
        ("inputs/yaml/config-reference/siteproperties", "input-option-stebbs"),
    ]


def test_input_domain_resolve_xref_prefers_same_doc_and_qualified_target(
    monkeypatch,
) -> None:
    pytest.importorskip("sphinx")
    mod = _load_module("input_domain_xref_test", DOCS_EXT_DIR / "input_domain.py")
    domain = _make_domain(mod.InputDomain)

    domain.add_option("stebbs", "inputs/yaml/config-reference/modelphysics")
    domain.add_option("stebbs", "inputs/yaml/config-reference/siteproperties")

    captured: list[tuple[str, str]] = []

    def fake_make_refnode(builder, fromdoc, todoc, targetid, contnode, title):
        captured.append((todoc, targetid))
        return (todoc, targetid)

    monkeypatch.setattr(mod, "make_refnode", fake_make_refnode)

    # Same-page preference
    assert domain.resolve_xref(
        None,
        "inputs/yaml/config-reference/siteproperties",
        None,
        "option",
        "stebbs",
        None,
        None,
    ) == ("inputs/yaml/config-reference/siteproperties", "input-option-stebbs")

    # Qualified lookup from another page
    assert domain.resolve_xref(
        None,
        "inputs/yaml/config-reference/index",
        None,
        "option",
        "modelphysics.stebbs",
        None,
        None,
    ) == ("inputs/yaml/config-reference/modelphysics", "input-option-stebbs")


def test_output_domain_exports_searchable_objects_and_handles_duplicates() -> None:
    pytest.importorskip("sphinx")
    mod = _load_module("output_domain_test", DOCS_EXT_DIR / "output_domain.py")
    domain = _make_domain(mod.OutputDomain)

    domain.add_variable("QH", "outputs/variables/suews")
    domain.add_variable("UStar", "outputs/variables/bl")
    domain.add_variable("UStar", "outputs/variables/suews")

    by_name = {obj[0]: obj for obj in domain.get_objects()}
    assert by_name["QH"] == (
        "QH",
        "QH",
        "variable",
        "outputs/variables/suews",
        "output-variable-QH",
        1,
    )
    assert by_name["bl.UStar"][3] == "outputs/variables/bl"
    assert by_name["suews.UStar"][3] == "outputs/variables/suews"


def test_conf_registers_search_enhance_assets_synchronously() -> None:
    conf_text = DOCS_CONF_PATH.read_text(encoding="utf-8")
    assert '"search-enhance.css"' in conf_text
    assert '"search-enhance.js"' in conf_text
    # Must not be deferred so `window.Scorer` is set before searchtools.js runs.
    assert '("search-enhance.js", {"defer"' not in conf_text


def test_search_enhance_scoring_and_badges() -> None:
    node = shutil.which("node")
    if not node:
        pytest.skip("node not installed")

    script = (
        "const fs = require('fs');\n"
        "const vm = require('vm');\n"
        "const code = fs.readFileSync(process.argv[1], 'utf8');\n"
        "const doc = {\n"
        "  readyState: 'complete',\n"
        "  getElementById: () => null,\n"
        "  createElement: (tag) => ({ tagName: tag, className: '', textContent: '' }),\n"
        "};\n"
        "// Mirror Sphinx 8's documentation_options.js: top-level `const` is a\n"
        "// lexical global and is NOT a property on `window`.\n"
        "const sandbox = { document: doc };\n"
        "sandbox.window = sandbox;\n"
        "sandbox.globalThis = sandbox;\n"
        "const ctx = vm.createContext(sandbox);\n"
        "vm.runInContext('const DOCUMENTATION_OPTIONS = { pagename: \"search\" };', ctx);\n"
        "if ('DOCUMENTATION_OPTIONS' in sandbox) {\n"
        "  throw new Error('Test setup must keep DOCUMENTATION_OPTIONS off window');\n"
        "}\n"
        "vm.runInContext(code, ctx);\n"
        "const mod = sandbox.SUEWSSearch;\n"
        "if (!sandbox.Scorer || typeof sandbox.Scorer.score !== 'function') {\n"
        "  throw new Error('Scorer.score was not installed on search page');\n"
        "}\n"
        "const inserted = [];\n"
        "const fakeDescr = {\n"
        "  tagName: 'SPAN',\n"
        "  innerHTML: ' (Input parameter, in 4.8.45. Site Properties)',\n"
        "};\n"
        "const fakeLink = {\n"
        "  getAttribute: () => 'inputs/yaml/config-reference/siteproperties.html#input-option-timezone',\n"
        "  nextElementSibling: fakeDescr,\n"
        "  insertAdjacentElement: (pos, el) => inserted.push({ pos, el }),\n"
        "};\n"
        "const fakeLi = {\n"
        "  nodeType: 1,\n"
        "  classList: { contains: (c) => c === 'kind-object' },\n"
        "  querySelector: (sel) => (sel === 'a' ? fakeLink : null),\n"
        "};\n"
        "mod.decorateListItem(fakeLi, doc);\n"
        "if (inserted.length !== 1 || inserted[0].el.textContent !== 'Input Parameter') {\n"
        "  throw new Error('decorateListItem did not insert Input Parameter badge');\n"
        "}\n"
        "if (fakeDescr.innerHTML !== ' (in 4.8.45. Site Properties)') {\n"
        "  throw new Error('decorateListItem did not shorten parenthetical: ' + fakeDescr.innerHTML);\n"
        "}\n"
        "const nonSearch = { document: doc };\n"
        "nonSearch.window = nonSearch;\n"
        "nonSearch.globalThis = nonSearch;\n"
        "const nonSearchCtx = vm.createContext(nonSearch);\n"
        "vm.runInContext('const DOCUMENTATION_OPTIONS = { pagename: \"index\" };', nonSearchCtx);\n"
        "vm.runInContext(code, nonSearchCtx);\n"
        "if (nonSearch.Scorer) {\n"
        "  throw new Error('Scorer should not be installed on non-search pages');\n"
        "}\n"
        "const cases = [\n"
        "  ['inputs/yaml/config-reference/siteproperties', 'Site Properties', '', '', 5, 'x.rst', 'text'],\n"
        "  ['inputs/yaml/config-reference/index', 'YAML Config Ref', '', '', 5, 'x.rst', 'text'],\n"
        "  ['inputs/forcing-data', 'Forcing', '', '', 5, 'x.rst', 'text'],\n"
        "  ['parameterisations-and-sub-models', 'Physics', '', '', 5, 'x.rst', 'text'],\n"
        "  ['parameterisations/storage-heat', 'Storage heat', '', '', 5, 'x.rst', 'text'],\n"
        "  ['inputs/transition_guide', 'Transition', '', '', 5, 'x.rst', 'text'],\n"
        "  ['inputs/tables/SUEWS_SiteInfo/Input_Options', 'Legacy', '', '', 5, 'x.rst', 'text'],\n"
        "  ['api/_autosummary/supy.SUEWSSimulation', 'API', '', '', 5, 'x.rst', 'text'],\n"
        "];\n"
        "const out = cases.map(r => ({\n"
        "  doc: r[0],\n"
        "  score: sandbox.Scorer.score(r),\n"
        "  meta: mod.classifyDoc(r[0], r[6]),\n"
        "}));\n"
        "console.log(JSON.stringify(out));\n"
    )
    proc = subprocess.run(
        [node, "-e", script, str(DOCS_STATIC_DIR / "search-enhance.js")],
        check=True,
        capture_output=True,
        text=True,
    )
    rows = {row["doc"]: row for row in json.loads(proc.stdout)}

    # Active YAML param page beats forcing/physics, which beat overview & legacy
    assert (
        rows["inputs/yaml/config-reference/siteproperties"]["score"]
        > rows["inputs/forcing-data"]["score"]
        > rows["inputs/yaml/config-reference/index"]["score"]
        > rows["inputs/transition_guide"]["score"]
        > rows["inputs/tables/SUEWS_SiteInfo/Input_Options"]["score"]
    )
    assert (
        rows["parameterisations-and-sub-models"]["score"]
        > rows["api/_autosummary/supy.SUEWSSimulation"]["score"]
    )
    assert (
        rows["parameterisations/storage-heat"]["score"]
        > rows["api/_autosummary/supy.SUEWSSimulation"]["score"]
    )
    assert rows["parameterisations/storage-heat"]["meta"]["label"] == "Physics"
    assert (
        rows["inputs/yaml/config-reference/siteproperties"]["meta"]["label"]
        == "Input Parameter"
    )
    assert rows["inputs/transition_guide"]["meta"]["label"] == "Migration"
    assert (
        rows["inputs/tables/SUEWS_SiteInfo/Input_Options"]["meta"]["label"]
        == "Legacy"
    )
