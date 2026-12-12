"""Exercise the inventory and historical ratchet through the stdlib CLI."""

from __future__ import annotations

import importlib.util
import json
import os
from pathlib import Path
import subprocess
from textwrap import indent

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]
ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/lint/check_model_validator_delegation.py"
SPEC = importlib.util.spec_from_file_location("delegation", SCRIPT)
assert SPEC is not None and SPEC.loader is not None
checker = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(checker)

BASELINE = Path("scripts/lint/model_validator_delegation_baseline.json")
CORE = Path("src/supy/data_model/core")
KEY = "config.py:SUEWSConfig.check_pair"
CALL = "engine:self.revalidate"
DELEGATED = "delegates:pair_check"
ORCHESTRATION = "out_of_scope:orchestration"
BOUNDARIES = ("validate_for_engine", "_validate_engine_contracts")
VALIDATOR = """\
    @model_validator(mode="after")
    def check_pair(self):
        return self
"""
CONFIG = (
    """\
class SUEWSConfig:
    def validate_for_engine(self):
        self.revalidate()

    def _validate_engine_contracts(self):
        pass

"""
    + VALIDATOR
)


def write_baseline(root, statuses, ceiling=None):
    if ceiling is None:
        ceiling = sum(value == "pending" for value in statuses.values())
    data = {
        "entries": {key: {"status": value} for key, value in statuses.items()},
        "pending_ceiling": ceiling,
    }
    (root / BASELINE).write_text(json.dumps(data), encoding="utf-8")


@pytest.fixture
def repo(tmp_path):
    (tmp_path / CORE).mkdir(parents=True)
    (tmp_path / CORE / "config.py").write_text(CONFIG, encoding="utf-8")
    (tmp_path / BASELINE).parent.mkdir(parents=True)
    write_baseline(tmp_path, {KEY: "pending", CALL: ORCHESTRATION})
    return tmp_path


def check(root, capsys, code=0, message="[OK]", *args):
    result = checker.main(["--repo-root", str(root), *args])
    output = capsys.readouterr()
    assert result == code, output
    if code:
        assert message in output.err
    else:
        assert output.out.startswith("[OK]")
        assert message in output.out
    return result


def test_live_repository_passes(capsys):
    assert check(ROOT, capsys) == 0


def test_conditional_validator(repo, capsys):
    source = "class Example:\n    if not TYPE_CHECKING:\n" + indent(VALIDATOR, "    ")
    (repo / CORE / "example.py").write_text(source, encoding="utf-8")
    check(repo, capsys, 1, "unclassified: example.py:Example.check_pair")


def test_module_validator_is_not_a_method(repo, capsys):
    source = """\
@model_validator(mode="after")
def shared_validator(self):
    return self
"""
    (repo / CORE / "example.py").write_text(source, encoding="utf-8")
    check(repo, capsys)


def test_private_validator(repo, capsys):
    source = "class _Example:\n" + VALIDATOR.replace("check_pair", "__check")
    (repo / CORE / "example.py").write_text(source, encoding="utf-8")
    check(repo, capsys, 1, "unclassified: example.py:_Example._Example__check")


@pytest.mark.parametrize("mode", ["before", "after", "wrap"])
def test_qualified_nested_validator(repo, capsys, mode):
    source = f"""\
class Outer:
    class Inner:
        @pydantic.model_validator(mode="{mode}")
        @classmethod
        def check(cls, value):
            return value
"""
    (repo / CORE / "nested.py").write_text(source, encoding="utf-8")
    check(repo, capsys, 1, "unclassified: nested.py:Outer.Inner.check")


def test_async_validator(repo, capsys):
    source = VALIDATOR.replace("def check_pair", "async def extra")
    (repo / CORE / "config.py").write_text(CONFIG + source, encoding="utf-8")
    check(repo, capsys, 1, "unclassified: config.py:SUEWSConfig.extra")


def test_removed_validator(repo, capsys):
    source = CONFIG.removesuffix(VALIDATOR)
    (repo / CORE / "config.py").write_text(source, encoding="utf-8")
    check(repo, capsys, 1, f"stale baseline: {KEY}")


def test_comments_and_strings(repo, capsys):
    source = '''\
"""@model_validator(mode="wrap")"""
# @model_validator(mode="after")
example = '@model_validator(mode="before")'
'''
    (repo / CORE / "examples.py").write_text(source, encoding="utf-8")
    check(repo, capsys)


def test_alias_is_left_to_runtime_inventory(repo, capsys):
    """See test_alias_and_factory_registrations in the runtime inventory."""
    source = "mv = model_validator\nclass Other:\n" + VALIDATOR.replace(
        "@model_validator", "@mv"
    )
    (repo / CORE / "alias.py").write_text(source, encoding="utf-8")
    check(repo, capsys)


def test_dynamic_access_in_helpers(repo, capsys):
    source = """\
def update(physics, key):
    old = getattr(physics, key, None)
    setattr(physics, key, normalise(old))

def normalise(value):
    return getattr(value, "value", value)
"""
    (repo / CORE / "helpers.py").write_text(source, encoding="utf-8")
    check(repo, capsys)


def insert_statement(repo, method, statement):
    header = f"def {method}(self):\n"
    source = CONFIG.replace(header, header + indent(statement, "        ") + "\n")
    (repo / CORE / "config.py").write_text(source, encoding="utf-8")


@pytest.mark.parametrize("method", BOUNDARIES)
def test_new_call(repo, capsys, method):
    insert_statement(repo, method, "if ready: self.check(extra)")
    check(repo, capsys, 1, "unclassified: engine:self.check")


@pytest.mark.parametrize("method", BOUNDARIES)
def test_inline_raise_and_line_moves(repo, capsys, method):
    statement = "raise ValueError('bad')"
    key = f"engine:inline:{method}:{statement}"
    insert_statement(repo, method, statement)
    check(repo, capsys, 1, f"unclassified: {key}")
    write_baseline(repo, {KEY: "pending", CALL: ORCHESTRATION, key: DELEGATED})
    insert_statement(repo, method, "\n\n" + statement)
    check(repo, capsys)


def test_removed_call(repo, capsys):
    source = CONFIG.replace("self.revalidate()", "pass")
    (repo / CORE / "config.py").write_text(source, encoding="utf-8")
    check(repo, capsys, 1, f"stale baseline: {CALL}")


def test_plumbing_and_signature_are_outside_body_inventory(repo, capsys):
    source = CONFIG.replace(
        "def validate_for_engine(self):",
        "def validate_for_engine(self, value=default()):",
    )
    source = source.replace(
        "pass", "all(isinstance(x, int) for x in getattr(self, key))"
    )
    (repo / CORE / "config.py").write_text(source, encoding="utf-8")
    check(repo, capsys)


def test_duplicate_call_across_boundaries(repo, capsys):
    insert_statement(repo, BOUNDARIES[1], "self.revalidate()")
    check(repo, capsys, 2, f"config.py:6: duplicate {CALL}")


def test_duplicate_validator(repo, capsys):
    (repo / CORE / "config.py").write_text(CONFIG + VALIDATOR, encoding="utf-8")
    check(repo, capsys, 2, f"duplicate {KEY}")


@pytest.mark.parametrize(
    ("source", "error"),
    [
        ("", "expected exactly one SUEWSConfig"),
        (CONFIG * 2, "expected exactly one SUEWSConfig"),
        (
            CONFIG + "if sys.version_info >= (3, 13):\n    class SUEWSConfig: pass",
            "expected exactly one SUEWSConfig, found 2",
        ),
        (
            CONFIG + "    if sys.version_info >= (3, 13):\n"
            "        def _validate_engine_contracts(self): pass",
            "expected exactly one _validate_engine_contracts, found 2",
        ),
        (
            CONFIG.replace(BOUNDARIES[0], "other"),
            "expected exactly one validate_for_engine",
        ),
        (
            CONFIG.replace(BOUNDARIES[1], "other"),
            "expected exactly one _validate_engine_contracts",
        ),
        (CONFIG + "    def validate_for_engine(self): pass", "found 2"),
        (CONFIG.replace("def validate", "async def validate"), "plain synchronous"),
        (
            CONFIG.replace("def validate", "@wrap\n    def validate"),
            "plain synchronous",
        ),
        ("class :", "invalid syntax"),
    ],
)
def test_invalid_boundary_source(repo, capsys, source, error):
    (repo / CORE / "config.py").write_text(source, encoding="utf-8")
    check(repo, capsys, 2, error)


@pytest.mark.parametrize("name", ["SUEWSConfig", *BOUNDARIES])
def test_single_conditional_definition(repo, capsys, name):
    condition = "if sys.version_info >= (3, 13):\n"
    if name == "SUEWSConfig":
        source = condition + indent(CONFIG, "    ")
    else:
        start = CONFIG.index(f"    def {name}(")
        end = CONFIG.index("\n\n", start)
        wrapped = "    " + condition + indent(CONFIG[start:end], "    ")
        source = CONFIG[:start] + wrapped + CONFIG[end:]
    (repo / CORE / "config.py").write_text(source, encoding="utf-8")
    check(repo, capsys, 2, f"expected a direct definition of {name}")


def test_nested_source(repo, capsys):
    nested = repo / CORE / "sub/x.py"
    nested.parent.mkdir()
    nested.touch()
    check(repo, capsys, 2, "nested core Python file")


def test_missing_source(repo, capsys):
    (repo / CORE).rename(repo / "elsewhere")
    check(repo, capsys, 2, "missing source directory")


@pytest.mark.parametrize(
    ("text", "error"),
    [
        ("{", "Expecting property name"),
        ('{"entries":{"key":{}, "key":{}}}', "duplicate JSON key: key"),
        ('{"entries":[]}', "entries mapping"),
        ('{"entries":{}, "pending_ceiling":true}', "non-negative integer"),
    ],
)
def test_invalid_json_or_schema(repo, capsys, text, error):
    (repo / BASELINE).write_text(text, encoding="utf-8")
    check(repo, capsys, 2, error)


@pytest.mark.parametrize("status", ["delegates:", "out_of_scope:other", None])
def test_invalid_status(repo, capsys, status):
    write_baseline(repo, {KEY: status, CALL: ORCHESTRATION})
    check(repo, capsys, 2, f"{KEY}: invalid status")


def test_orchestration_is_terminal(repo, capsys):
    check(
        repo,
        capsys,
        0,
        "[OK] 2 delegation entries; 1 pending; 0 delegated; 1 out of scope\n",
    )


@pytest.mark.parametrize(
    ("ceiling", "message"),
    [(0, "exceeds ceiling 0"), (2, "lower pending_ceiling from 2 to 1")],
)
def test_exact_ceiling(repo, capsys, ceiling, message):
    write_baseline(repo, {KEY: "pending", CALL: ORCHESTRATION}, ceiling)
    check(repo, capsys, 1, message)


def commit_base(repo):
    env = {k: v for k, v in os.environ.items() if not k.startswith("GIT_")}
    env.update(GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull)

    def git(*args):
        subprocess.run(
            ["git", *args], cwd=repo, env=env, check=True, capture_output=True
        )

    git("init", "-q")
    git("add", ".")
    git(
        "-c",
        "user.name=Test",
        "-c",
        "user.email=test@example.org",
        "commit",
        "-qm",
        "base",
    )


def test_delegation_lowers_ceiling(repo, capsys):
    commit_base(repo)
    write_baseline(repo, {KEY: DELEGATED, CALL: ORCHESTRATION})
    check(repo, capsys, 0, "0 pending; 1 delegated", "--base-ref", "HEAD")


def test_increased_ceiling(repo, capsys):
    commit_base(repo)
    write_baseline(repo, {KEY: "pending", CALL: "pending"})
    check(repo, capsys, 1, "pending_ceiling increased", "--base-ref", "HEAD")


def test_new_pending_key_with_unchanged_total(repo, capsys):
    commit_base(repo)
    insert_statement(repo, BOUNDARIES[0], "extra()")
    write_baseline(
        repo, {KEY: DELEGATED, CALL: ORCHESTRATION, "engine:extra": "pending"}
    )
    check(
        repo, capsys, 1, "engine:extra: new or regressed pending", "--base-ref", "HEAD"
    )


@pytest.mark.parametrize("previous", [DELEGATED, "out_of_scope:setter", ORCHESTRATION])
def test_pending_swap(repo, capsys, previous):
    write_baseline(repo, {KEY: "pending", CALL: previous})
    commit_base(repo)
    write_baseline(repo, {KEY: DELEGATED, CALL: "pending"})
    check(repo, capsys, 0, "1 pending")
    check(repo, capsys, 1, f"{CALL}: new or regressed pending", "--base-ref", "HEAD")


def test_first_baseline_ignores_ambient_git(repo, capsys, monkeypatch):
    (repo / BASELINE).unlink()
    commit_base(repo)
    write_baseline(repo, {KEY: "pending", CALL: ORCHESTRATION})
    monkeypatch.setenv("GIT_DIR", str(repo / "missing"))
    check(repo, capsys, 0, "1 pending", "--base-ref", "HEAD")


def test_invalid_base_ref(repo, capsys):
    commit_base(repo)
    check(repo, capsys, 2, "invalid --base-ref", "--base-ref", "missing")


def test_base_ref_requires_exact_root(repo, capsys):
    outer = repo / "outer"
    outer.mkdir()
    inner = outer / "inner"
    inner.mkdir()
    (repo / "scripts").rename(inner / "scripts")
    commit_base(outer)
    check(inner, capsys, 2, "expected Git repository root", "--base-ref", "HEAD")
