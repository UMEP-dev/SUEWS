"""Tests for the generated validation rulebook page."""

from __future__ import annotations

import importlib.util
from pathlib import Path
import re
import subprocess
import sys

import pytest

from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.problem_codes import PROBLEM_CODES

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-VALID", "C-TOOLING")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
GENERATOR = PROJECT_ROOT / "docs/generate_rulebook_rst.py"
REFERENCE = PROJECT_ROOT / "docs/source/inputs/yaml/rulebook.rst"


def _load_generator():
    spec = importlib.util.spec_from_file_location("generate_rulebook_rst", GENERATOR)
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


docs = _load_generator()


def _shipped_catalogue_ids() -> set[str]:
    shipped = {
        rule_id
        for rule_id, fn in RulesRegistry.rules.items()
        if fn.__module__.startswith("supy.data_model.validation.")
    }
    return {
        rule_id
        for rule_id in RulesRegistry.catalogue()
        if rule_id in shipped or rule_id not in RulesRegistry.rules
    }


def test_rulebook_is_catalogue_derived_and_current() -> None:
    """Keep the tracked rulebook equal to its projection of the live catalogue."""
    rendered = docs.render_rulebook()
    assert REFERENCE.read_text(encoding="utf-8") == rendered, (
        "stale rulebook; run python docs/generate_rulebook_rst.py"
    )


@pytest.mark.e2e
def test_check_mode_reports_current_rulebook() -> None:
    """The ``--check`` entry point agrees with the tracked page in a fresh process."""
    result = subprocess.run(
        [sys.executable, str(GENERATOR), "--check"],
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, result.stderr


def test_every_catalogue_rule_has_one_section_and_resolving_dependencies() -> None:
    """Each catalogue rule is documented once and every cross-reference resolves."""
    rendered = docs.render_rulebook()
    rule_ids = _shipped_catalogue_ids()
    labels = re.findall(
        r"^\.\. _(validation-rule-[a-z0-9-]+):$", rendered, re.MULTILINE
    )
    assert sorted(labels) == sorted(docs._label(rule_id) for rule_id in rule_ids)
    assert len(labels) == len(set(labels))
    valid_targets = set(labels) | {"validation-problem-codes"}
    for target in re.findall(r":ref:`[^<`]+<([^>]+)>`", rendered):
        assert target in valid_targets, target
    catalogue = RulesRegistry.catalogue()
    for rule_id in rule_ids:
        for dependency in catalogue[rule_id].depends_on:
            assert dependency in rule_ids, (rule_id, dependency)


def test_every_rule_has_a_description() -> None:
    """A rule without a description or docstring cannot be rendered."""
    functions = docs._shipped_rule_functions()
    for rule_id, meta in docs._catalogue().items():
        text = docs._description(rule_id, meta, functions)
        assert text.strip(), rule_id
        assert "Parameters\n" not in text, rule_id


def test_rulebook_rst_is_sphinx_safe() -> None:
    """The page is ASCII, uses three heading levels and has no single backticks."""
    rendered = docs.render_rulebook()
    rendered.encode("ascii")
    assert rendered.startswith(
        ":doc-source: generated\n:doc-generator: docs/generate_rulebook_rst.py\n:tocdepth: 2\n"
    )
    assert ":orphan:" not in rendered
    without_double = rendered.replace("``", "")
    without_roles = re.sub(r":[a-z]+:`[^`]+`", "", without_double)
    assert "`" not in without_roles
    adornments = set(re.findall(r"^([=~^\"-])\1{2,}$", rendered, re.MULTILINE))
    assert adornments <= {"=", "-", "~"}


def test_rulebook_derives_policy_from_validator() -> None:
    """Blocking and verdict fields follow the validator's own policy functions."""
    rendered = docs.render_rulebook()
    section = rendered.split(".. _validation-rule-experimental-features:", 1)[1]
    section = section.split(".. _validation-rule-", 1)[0]
    assert ":Errors block: yes in ``public``; no in ``dev``" in section
    assert "``needs_input`` in ``public``; ``notice`` in ``dev``" in section
    fix_section = rendered.split(
        ".. _validation-rule-disabled-scheme-nullification:", 1
    )[1]
    fix_section = fix_section.split(".. _validation-rule-", 1)[0]
    assert ":Needs consent: yes" in fix_section
    assert "``suggest`` (all profiles)" in fix_section


def test_rulebook_orders_by_configuration_section_without_phases() -> None:
    """The generated rulebook groups rules by YAML section with no phase metadata."""
    rendered = docs.render_rulebook()
    assert "phase" not in rendered.lower()
    headings = re.findall(r"^([^\n]+)\n-{3,}$", rendered, re.MULTILINE)
    assert headings[:2] == ["Reading the rulebook", "Rule summary"]
    expected_sections = [title for title, _ in docs._grouped(docs._catalogue())]
    assert headings[2:-1] == expected_sections
    assert expected_sections == list(docs._SECTION_ORDER)
    assert headings[-1] == "Problem codes"


def test_rulebook_documents_problem_codes_and_glossary() -> None:
    """Every rule renders its problem codes and the glossary covers PROBLEM_CODES."""
    rendered = docs.render_rulebook()
    assert "without a catalogue entry and are not listed here" not in rendered
    assert rendered.count(":Problem codes: ") == len(docs._catalogue())
    assert rendered.count(":Kind: ") == len(docs._catalogue())
    assert ".. _validation-problem-codes:" in rendered
    glossary = rendered.split(".. _validation-problem-codes:", 1)[1]
    assert "     - none\n" not in glossary
    for code in sorted(PROBLEM_CODES):
        assert f"   * - ``{code}``\n" in glossary, code
    for crash_id in ("apply_patches", "apply_science_suggestions", "fix_loop_fingerprint"):
        label = f".. _{docs._label(crash_id)}:"
        section = rendered.split(label, 1)[1].split(".. _validation-", 1)[0]
        assert ":Verdict on an error: ``incomplete`` (all profiles)" in section, crash_id
