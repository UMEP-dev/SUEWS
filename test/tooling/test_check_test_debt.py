"""Tests of the recorded-debt inventory and of the workflow step that checks owners."""

import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys

import pytest
import yaml

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/lint/check_test_debt.py"
SPEC = importlib.util.spec_from_file_location("check_test_debt", SCRIPT)
checker = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(checker)

CONTRACTS = "test/contracts.yml"
READS = "scripts/lint/rust_optional_reads_baseline.json"
UNINIT = "scripts/lint/fortran_uninit_baseline.json"
LOCALS = "scripts/lint/check_saved_fortran_locals.py"


def _link(ledger, issue, classification="defect", **selector):
    return {
        "selector": {"ledger": ledger, **selector},
        "contract": "C-VALID",
        "issue": issue,
        "classification": classification,
    }


# A small tree with one entry in every ledger, and the records it should give.
TREE = {
    CONTRACTS: {"contracts": [{"id": "C-VALID"}]},
    checker.LINKS: {
        "version": 1,
        "mappings": [
            _link("R", 10, function="read_a"),
            _link("L", 10, "accepted_exception"),
            _link("U", 11, "coverage_gap", file="a.f95"),
            _link("S", 12, "accepted_exception"),
            _link("M", 13),
            _link("N", 14),
            *(_link(f"J{n}", 12, "accepted_exception") for n in (1, 2, 3)),
            _link("J0-multi", 12, "accepted_exception"),
            _link("J0-nan", 12, "accepted_exception"),
            _link("O", 12, "accepted_exception"),
            _link("T1", 12, "accepted_exception"),
            _link("T2", 12, "accepted_exception", id_prefix="2018b/"),
            _link("Z", 15),
            _link("X1", 10),
            _link("X", 10, id="test/unit/test_a.py::test_known::1"),
            _link("rust-ignore", 10, id="src/suews_bridge/tests/a.rs::1"),
        ],
    },
    READS: {
        "totals": {"read_numeric": 2},
        "functions": {"read_a": {"read_numeric": 2}},
    },
    "scripts/lint/fortran_literals_baseline.json": {
        "totals": {"pi": 1},
        "files": {"a.f95": {"pi": 1}},
    },
    UNINIT: {
        "entry_count": 1,
        "entries": [{"file": "a.f95", "proc": "p", "var": "x", "kind": "maybe"}],
    },
    "scripts/lint/fortran_snan_expected_failures.json": {
        "entries": [{"node": "test/physics/test_a.py::test_snan", "issue": "#14"}]
    },
    checker.SCHEMA: {
        "groups": {"bounds": {"owner_issue": "#12"}},
        "section": {"category": {"field": "bounds"}},
        "validator_warning_swallows": {},
        "doc_required_when_pending_from_yaml": {"A.b": {"owner_issue": "#12"}},
    },
    checker.MUTATIONS: {
        "entries": [
            {
                "id": "gap",
                "category": "active_gap",
                "owner_issue": "#13",
                "anchors": ["one", "two"],
                "mutations": {"omit": "silent"},
            }
        ]
    },
    checker.JACOBIAN: (
        'const KNOWN_DEAD_KEYS: &[&str] = &["sites[0].dead"]; // reviewed\n'
        'const KNOWN_CLOBBERED_SPARTACUS_LAYERS: &[(&str, usize)] = &[("roof", 1)];\n'
        'const KNOWN_NON_UNIT_DELTAS: &[(&str, &str)] = &[("a", "b"),];\n'
        'const REVIEWED_MULTI_OWNER_SLOTS: &[&str] = &["slot"];\n'
        'const KNOWN_BASELINE_NAN_SLOTS: &[&str] = &["slot"];\n'
    ),
    checker.OBSERVER: (
        'REVIEWED_UNBRIDGED_COMPONENTS = {("heat_state", "a"): "why"}\n'
        'REVIEWED_DRIVER_EXCLUDED_COMPONENTS = {("suews_timer", "b"): "why"}\n'
    ),
    checker.LEGACY_TABLE_ROUNDTRIP: (
        '_SENTINEL_CANONICALISED_COLS = {"fai"}\n'
        '_COMMON = {"hdd"}\n'
        '_MLM_ALLOWED = {"2018b": _COMMON | {"alb"}}\n'
    ),
    LOCALS: ('ALLOWED: dict[tuple[str, str], str] = {("a.f95", "count"): "#15"}\n'),
    checker.OPTION_SWEEP: (
        'OPTION_VALUES_XFAIL = {("snow", 1): "why"}\n'
        "def _sweep_params():\n"
        "    return [pytest.mark.xfail(strict=True)]\n"
    ),
    "test/unit/test_a.py": "@pytest.mark.xfail\ndef test_known(): pass\n",
    "src/suews_bridge/tests/a.rs": '#[test]\n#[ignore = "why"]\nfn known() {}\n',
}
RECORDS = {
    ("R", "read_a/read_numeric"),
    ("L", "a.f95/pi"),
    ("U", "a.f95::p::x::maybe"),
    ("S", "section/category/field"),
    ("S", "doc_required_when_pending_from_yaml/A.b"),
    ("M", "gap"),
    ("N", "test/physics/test_a.py::test_snan"),
    ("J1", "sites[0].dead"),
    ("J2", "roof::1"),
    ("J3", "a::b"),
    ("J0-multi", "slot"),
    ("J0-nan", "slot"),
    ("O", "heat_state.a"),
    ("O", "suews_timer.b"),
    ("T1", "fai"),
    ("T2", "2018b/alb"),
    ("T2", "2018b/hdd"),
    ("Z", "a.f95::count"),
    ("X1", "snow::1"),
    ("X", "test/unit/test_a.py::test_known::1"),
    ("rust-ignore", "src/suews_bridge/tests/a.rs::1"),
}


@pytest.fixture
def tree(tmp_path):
    for name, content in TREE.items():
        target = tmp_path / name
        target.parent.mkdir(parents=True, exist_ok=True)
        # JSON is valid YAML, so one writer serves both kinds of file.
        text = content if isinstance(content, str) else json.dumps(content)
        target.write_text(text, encoding="utf-8")
    return tmp_path


@pytest.mark.core
@pytest.mark.smoke
def test_every_recorded_defect_of_the_repository_has_an_owner(tmp_path):
    output = tmp_path / "report.json"
    result = subprocess.run(
        [sys.executable, str(SCRIPT), "--strict", "--json", str(output)],
        capture_output=True,
        text=True,
        encoding="utf-8",
        check=False,
    )
    assert result.returncode == 0, result.stdout + result.stderr
    summary = json.loads(output.read_text(encoding="utf-8"))["summary"]
    assert summary["records"] == summary["mapped"] > 0


def test_every_ledger_is_read_and_reported(tree, capsys):
    output = tree / "report.json"
    assert checker.main(["--root", str(tree), "--strict", "--json", str(output)]) == 0
    report = json.loads(output.read_text(encoding="utf-8"))
    assert {(r["ledger"], r["id"]) for r in report["records"]} == RECORDS
    weights = {
        g["ledger"]: (g["occurrences"], g["slices"])
        for g in report["groups"]
        if g["occurrences"] or g["slices"]
    }
    assert weights == {"R": (2, 0), "L": (1, 0), "M": (0, 2)}
    # Issue 10 also owns an accepted exception; its defects keep it active.
    assert report["active_issues"] == [10, 11, 13, 14, 15]
    assert report["rationale_issues"] == [12]
    assert report["issues"] == [10, 11, 12, 13, 14, 15]
    printed = capsys.readouterr().out
    assert "Inventory green with 7 recorded defects; 1 coverage gaps; 13" in printed
    assert "| C-VALID | 7 | 1 | 13 |" in printed


@pytest.mark.parametrize(
    ("change", "message"),
    [
        (lambda links: links.pop(0), "R:read_a/read_numeric: unmapped entry"),
        (lambda links: links.append(links[0]), "overlapping selectors"),
        (lambda links: links[2]["selector"].update(file="b.f95"), "stale selector"),
        (
            lambda links: links[3].update(issue=9),
            "S:section/category/field: owner_issue",
        ),
        (lambda links: links[4].update(issue=9), "M:gap: owner_issue disagrees"),
        (lambda links: links[14].update(issue=9), "Z:a.f95::count: owner_issue"),
        (lambda links: links[0].update(issue="10"), "malformed issue reference"),
        (lambda links: links[0].update(contract="C-GONE"), "unknown contract id"),
        (lambda links: links[0].update(classification="x"), "unknown classification"),
        (lambda links: links[0]["selector"].update(regex="x"), "unsupported selector"),
        (lambda links: links[0].pop("contract"), "expected selector, contract"),
    ],
)
def test_a_wrong_link_fails_in_strict_mode(tree, capsys, change, message):
    path = tree / checker.LINKS
    links = json.loads(path.read_text(encoding="utf-8"))
    change(links["mappings"])
    path.write_text(json.dumps(links), encoding="utf-8")
    assert checker.main(["--root", str(tree), "--strict"]) == 1
    printed = capsys.readouterr().out
    assert "Inventory FAILED" in printed
    assert message in printed.split("## Errors")[1]
    assert checker.main(["--root", str(tree), "--report"]) == 0


@pytest.mark.parametrize("issue", [True, 0, "12", "#01", None])
def test_an_issue_is_a_number_or_a_hash_and_a_number(issue):
    assert checker._issue(12) == checker._issue("#12") == 12
    with pytest.raises(ValueError, match="malformed issue reference"):
        checker._issue(issue)


@pytest.mark.parametrize(
    ("source", "sites"),
    [
        ("@pytest.mark.xfail\ndef test_b(): pass", ["test_b::1"]),
        (
            "class TestB:\n    @pytest.mark.xfail(strict=True)\n    def test_c(): pass",
            ["TestB.test_c::1"],
        ),
        ("pytestmark = [pytest.mark.xfail]", ["<module>::1"]),
        ("pytestmark = pytest.mark.xfail.with_args(strict=True)", ["<module>::1"]),
        (
            "CASES = [pytest.param(1, marks=pytest.mark.xfail(strict=True))]",
            ["<module>::1"],
        ),
        (
            "def test_b():\n    if late: pytest.xfail('1')\n    pytest.xfail('2')",
            ["test_b::1", "test_b::2"],
        ),
        ("from pytest import xfail\ndef test_b(): xfail('why')", ["test_b::1"]),
        ("@unittest.expectedFailure\ndef test_b(): pass", ["test_b::1"]),
        (
            "from unittest import expectedFailure\n@expectedFailure\ndef test_b(): pass",
            ["test_b::1"],
        ),
        ("from pytest import xfail as broken", ["<module>::1"]),
        ("from unittest import expectedFailure as broken", ["<module>::1"]),
        ("def test_b(): raise pytest.xfail.Exception('why')", ["test_b::1"]),
        ("def test_b(): raise pytest.xfail.Exception", ["test_b::1"]),
        ("try: run()\nexcept pytest.xfail.Exception: pass", []),
        ("try: run()\nexcept (KeyError, pytest.xfail.Exception): pass", []),
        ("outcomes = {'xfailed': 0}", []),
    ],
)
def test_an_expected_failure_needs_a_record(tree, source, sites):
    name = "test/unit/test_new.py"
    (tree / name).write_text(source + "\n", encoding="utf-8")
    report = checker.check_tree(tree)
    assert report["errors"] == [f"X:{name}::{site}: unmapped entry" for site in sites]
    assert report["summary"]["errors"] == len(sites)


@pytest.mark.parametrize("name", ["test/conftest.py", "benchmark/tests/cases.py"])
def test_an_expected_failure_outside_a_test_file_needs_a_record(tree, name):
    (tree / name).parent.mkdir(parents=True, exist_ok=True)
    (tree / name).write_text("KNOWN = pytest.mark.xfail\n", encoding="utf-8")
    assert checker.check_tree(tree)["errors"] == [
        f"X:{name}::<module>::1: unmapped entry"
    ]


def test_a_conditional_rust_ignore_needs_a_record(tree):
    name = "src/suews_bridge/tests/new.rs"
    source = '// #[ignore]\n#[cfg_attr(feature = "slow", ignore)]\nfn new() {}\n'
    (tree / name).write_text(source, encoding="utf-8")
    assert checker.check_tree(tree)["errors"] == [
        f"rust-ignore:{name}::1: unmapped entry"
    ]


@pytest.mark.parametrize(
    "write",
    [
        'LEDGER["b"] = 1',
        "LEDGER.update(b=1)",
        'LEDGER.setdefault("b", 1)',
        "SHARED.difference_update('a')",
        "LEDGER |= {}",
        "LEDGER = {}",
        'LEDGER["a"].add("d")',
        'SHARED.add("d")',
        'def later():\n    LEDGER.pop("a")',
        "LEDGER.append(1)",
        "LEDGER.extend([1])",
    ],
)
def test_a_ledger_kept_in_python_is_written_once(tmp_path, write):
    path = tmp_path / "ledger.py"
    source = (
        'OTHER = []\nOTHER.append(1)\nSHARED = {"a"}\nLEDGER = {"a": SHARED | {"c"}}\n'
    )
    path.write_text(source + 'print(LEDGER["a"])\n', encoding="utf-8")
    values = checker._python_values(tmp_path, "ledger.py", ("LEDGER",))
    assert values == {"LEDGER": {"a": {"a", "c"}}}
    path.write_text(f"{source}{write}\n", encoding="utf-8")
    with pytest.raises(ValueError, match="written to more than once"):
        checker._python_values(tmp_path, "ledger.py", ("LEDGER",))


@pytest.mark.parametrize(
    ("name", "old", "new", "message"),
    [
        (READS, '"totals": {"read_numeric": 2}', '"totals": {}', "totals disagree"),
        (READS, '"functions": {', '"functions": {}, "functions": {', "duplicate key"),
        (READS, '"read_a": {"read_numeric": 2}', '"read_a": 2', "must be a mapping"),
        (READS, '"read_a": {', '"read_a": {"read_bool": 0, ', "non-positive counter"),
        (UNINIT, '"entry_count": 1', '"entry_count": 2', "entry_count disagrees"),
        (UNINIT, '"entries": [', '"entries": {}, "old": [', "entries must be a list"),
        (checker.JACOBIAN, '&["sites[0].dead"]', "&[dead()]", "unsupported syntax"),
        (checker.JACOBIAN, '&["sites[0].dead"]', "dead()", "expected one literal"),
        (
            checker.JACOBIAN,
            '&["slot"];\nconst',
            '&["slot", "slot"];\nconst',
            "duplicate",
        ),
        (checker.JACOBIAN, '("roof", 1)', '("roof", "1")', "unsupported entry"),
        (LOCALS, '"#15"}', '"#15", ("a.f95", "count"): "#16"}', "duplicate key"),
        (checker.OPTION_SWEEP, "pytest.mark.xfail", "pytest.mark.skip", "expected one"),
        (checker.OPTION_SWEEP, "return [", "return [pytest.xfail, ", "expected one"),
        (checker.LINKS, '"version": 1', '"version": 2', "unsupported link schema"),
        (checker.LINKS, '"version": 1', '"version": 1, "version": 1', "duplicate key"),
        (CONTRACTS, '[{"id": "C-VALID"}]', "[]", "empty contract registry"),
        (CONTRACTS, "[", '[{"id": "C-VALID"}, ', "duplicate contract id"),
    ],
)
def test_a_ledger_that_cannot_be_read_is_an_error(tree, name, old, new, message):
    path = tree / name
    source = path.read_text(encoding="utf-8")
    assert source.count(old) == 1
    path.write_text(source.replace(old, new), encoding="utf-8")
    report = checker.check_tree(tree)
    assert any(message in error for error in report["errors"])
    assert report["summary"]["records"] > 0, "the other ledgers are still read"


def test_a_missing_ledger_is_an_error(tree):
    (tree / checker.MUTATIONS).unlink()
    assert any(
        checker.MUTATIONS in error for error in checker.check_tree(tree)["errors"]
    )


def workflow_step(job, words):
    """Return the step of a job of test-debt.yml that uses or runs ``words``."""
    workflow = yaml.safe_load(
        (ROOT / ".github/workflows/test-debt.yml").read_text(encoding="utf-8")
    )
    (step,) = (
        step
        for step in workflow["jobs"][job]["steps"]
        if words in step.get("uses", "") + step.get("run", "")
    )
    return step


@pytest.mark.skipif(os.name == "nt", reason="the job runs on Linux only")
def test_the_inventory_job_fails_with_the_check(tmp_path):
    script = workflow_step("inventory", "check_test_debt.py")["run"]
    python = tmp_path / "python"  # stands in for a check that finds an error
    python.write_text('#!/bin/sh\necho "$@"\nexit 1\n', encoding="utf-8")
    python.chmod(0o755)
    result = subprocess.run(
        ["bash", "-c", script],
        cwd=tmp_path,
        env={"PATH": f"{tmp_path}:{os.environ['PATH']}"},
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 1
    assert "--strict" in result.stdout.split()


def test_the_owner_check_wants_open_issues_for_active_defects(tmp_path):
    """Run the script of test-debt.yml against stubbed answers from GitHub."""
    node = shutil.which("node")
    if node is None:
        pytest.skip("needs Node.js to run the workflow's script")
    step = workflow_step("owners", "actions/github-script@")
    assert step["with"]["retries"] > 0, "a server error must not fail the audit"
    here = "https://github.com/UMEP-dev/SUEWS"
    answers = {
        1: {"state": "open", "html_url": f"{here}/issues/1"},
        2: {"state": "closed", "html_url": f"{here}/issues/2"},
        3: {"state": "open", "html_url": f"{here}/pull/3"},
        4: {"state": "open", "html_url": f"{here}/issues/40"},
        5: {"state": "open", "html_url": "https://github.com/UMEP-dev/other/issues/5"},
        11: {"state": "open", "html_url": f"{here}/issues/11"},
        12: {"state": "closed", "html_url": f"{here}/issues/12"},
    }
    report = {
        "summary": {"defect": 6, "coverage_gap": 0, "accepted_exception": 3},
        "issues": [1, 2, 3, 4, 5, 6, 11, 12, 13],
        "active_issues": [1, 2, 3, 4, 5, 6],
        "rationale_issues": [11, 12, 13],
    }
    (tmp_path / "inventory").mkdir()
    (tmp_path / "inventory/test-debt.json").write_text(
        json.dumps(report), encoding="utf-8"
    )
    harness = """
const answers = %s;
const summary = {addHeading: () => summary, addRaw: () => summary,
                 addTable: () => summary, write: async () => summary};
const core = {summary, setFailed: message => console.log(message)};
const context = {repo: {owner: 'UMEP-dev', repo: 'SUEWS'}};
const get = async ({issue_number}) => {
  if (!answers[issue_number]) throw Object.assign(new Error(), {status: 404});
  return {data: answers[issue_number]};
};
const github = {rest: {issues: {get}}};
(async () => {%s})();
"""
    (tmp_path / "owners.js").write_text(
        harness % (json.dumps(answers), step["with"]["script"]), encoding="utf-8"
    )
    result = subprocess.run(
        [node, "owners.js"],
        cwd=tmp_path,
        capture_output=True,
        text=True,
        encoding="utf-8",
        timeout=30,
        check=True,
    )
    assert result.stdout.strip().split("; ") == [
        "#2 (active): closed",
        f"#3 (active): not an issue here ({here}/pull/3)",
        f"#4 (active): not an issue here ({here}/issues/40)",
        "#5 (active): not an issue here (https://github.com/UMEP-dev/other/issues/5)",
        "#6 (active): unverified (HTTP 404)",
        "#13 (rationale): unverified (HTTP 404)",
    ]
