"""Tests for the generated validation rulebook pages."""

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
RULEBOOK_DIR = PROJECT_ROOT / "docs/source/inputs/yaml/rulebook"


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


def _combined_text(pages: dict[Path, str]) -> str:
    return "\n".join(pages.values())


def _rule_section(combined: str, rule_id: str) -> str:
    label = f".. _{docs._label(rule_id)}:"
    section = combined.split(label, 1)[1]
    return section.split("\n.. _validation-", 1)[0]


def test_rulebook_is_catalogue_derived_and_current() -> None:
    """Keep the tracked rulebook pages equal to the live catalogue projection."""
    pages = docs.render_rulebook()
    assert len(pages) == 8
    assert REFERENCE in pages
    for path, content in pages.items():
        assert path.is_file(), (
            f"missing rulebook page {path}; run python docs/generate_rulebook_rst.py"
        )
        assert path.read_text(encoding="utf-8") == content, (
            f"stale rulebook page {path}; run python docs/generate_rulebook_rst.py"
        )
    assert RULEBOOK_DIR.is_dir()
    tracked_subpages = sorted(RULEBOOK_DIR.glob("*.rst"))
    expected_subpages = sorted(p for p in pages if p != REFERENCE)
    assert tracked_subpages == expected_subpages, (
        "unexpected files in rulebook directory; run python docs/generate_rulebook_rst.py"
    )


def test_check_pages_rejects_leftover_files(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    """``--check`` fails when an unexpected stale file remains in ``rulebook/``."""
    sub_dir = tmp_path / "rulebook"
    sub_dir.mkdir()
    landing = tmp_path / "rulebook.rst"
    landing.write_text("ok\n", encoding="utf-8")
    (sub_dir / "stale.rst").write_text("old\n", encoding="utf-8")
    monkeypatch.setattr(docs, "RULEBOOK_DIR", sub_dir)
    assert docs._check_pages({landing: "ok\n"}) == 1
    assert "stale.rst" in capsys.readouterr().err


@pytest.mark.e2e
def test_check_mode_reports_current_rulebook() -> None:
    """The ``--check`` entry point agrees with the tracked pages in a fresh process."""
    result = subprocess.run(
        [sys.executable, str(GENERATOR), "--check"],
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, result.stderr


def test_every_catalogue_rule_has_one_section_and_resolving_dependencies() -> None:
    """Each catalogue rule is documented once and every cross-reference resolves."""
    pages = docs.render_rulebook()
    combined = _combined_text(pages)
    rule_ids = _shipped_catalogue_ids()
    labels = re.findall(
        r"^\.\. _(validation-rule-[a-z0-9-]+):$", combined, re.MULTILINE
    )
    assert sorted(labels) == sorted(docs._label(rule_id) for rule_id in rule_ids)
    assert len(labels) == len(set(labels))

    page_labels = re.findall(
        r"^\.\. _(validation(?:_rulebook|-rulebook-[a-z-]+|-problem-codes)):$",
        combined,
        re.MULTILINE,
    )
    assert sorted(page_labels) == sorted(docs._PAGE_LABELS)
    assert len(page_labels) == len(set(page_labels))

    domain_labels = re.findall(
        r"^\.\. _(validation-codes-[a-z0-9-]+):$", combined, re.MULTILINE
    )
    expected_domain_labels = [
        docs._domain_label(domain)
        for _, domains in docs._PROBLEM_CODE_GROUPS
        for domain in domains
    ]
    assert sorted(domain_labels) == sorted(expected_domain_labels)
    assert len(domain_labels) == len(set(domain_labels))

    valid_targets = set(labels) | set(docs._PAGE_LABELS) | set(domain_labels)
    for target in re.findall(r":ref:`[^<`]+<([^>]+)>`", combined):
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
    """Every page is ASCII, uses at most three heading levels and has no single backticks."""
    pages = docs.render_rulebook()
    expected_header = (
        ":doc-source: generated\n:doc-generator: docs/generate_rulebook_rst.py\n\n"
    )
    for path, content in pages.items():
        content.encode("ascii")
        assert content.startswith(expected_header), path
        assert ":tocdepth:" not in content, path
        assert ":orphan:" not in content, path
        without_double = content.replace("``", "")
        without_roles = re.sub(r":[a-z:-]+:`[^`]+`", "", without_double)
        assert "`" not in without_roles, path
        adornments = set(re.findall(r"^([=~^\"-])\1{2,}$", content, re.MULTILINE))
        assert adornments <= {"=", "-", "~"}, (path, adornments)


def test_rulebook_derives_policy_from_validator() -> None:
    """Badges reflect each rule's blocking level and fix policy from the catalogue."""
    combined = _combined_text(docs.render_rulebook())
    section = _rule_section(combined, "experimental_features")
    assert ":bdg-warning:`Experimental;" in section
    fix_section = _rule_section(combined, "disabled_scheme_nullification")
    assert ":bdg-primary-line:`suggest;" in fix_section
    assert "Unused STEBBS and CO2 inputs" in fix_section


def test_rulebook_structure_and_no_legacy_stage_wording() -> None:
    """Landing page is pure navigation; sub-pages keep expected heading hierarchy."""
    pages = docs.render_rulebook()
    combined = _combined_text(pages)
    assert "phase" not in combined.lower()

    landing = pages[REFERENCE]
    landing_h2 = re.findall(r"^([^\n]+)\n-{3,}$", landing, re.MULTILINE)
    assert landing_h2 == []
    for sub in sorted(p for p in pages if p != REFERENCE):
        assert f"   rulebook/{sub.stem}\n" in landing

    model_h2 = re.findall(r"^([^\n]+)\n-{3,}$", pages[RULEBOOK_DIR / "model.rst"], re.M)
    assert model_h2 == ["Whole configuration", "``model.control``", "``model.physics``"]

    site_h2 = re.findall(r"^([^\n]+)\n-{3,}$", pages[RULEBOOK_DIR / "site.rst"], re.M)
    assert site_h2 == [
        "``properties``",
        "``properties.irrigation``",
        "``properties.vertical_layers``",
        "``initial_states``",
    ]

    known_titles = set(docs._RULE_TITLES.values())
    for slug in ("land-cover", "building"):
        content = pages[RULEBOOK_DIR / f"{slug}.rst"]
        h2s = re.findall(r"^([^\n]+)\n-{3,}$", content, re.M)
        h3s = re.findall(r"^([^\n]+)\n~{3,}$", content, re.M)
        assert h2s and all(h in known_titles for h in h2s), slug
        assert h3s == [], slug

    diag_h2 = re.findall(
        r"^([^\n]+)\n-{3,}$", pages[RULEBOOK_DIR / "diagnostics.rst"], re.M
    )
    assert diag_h2 == [title for title, _ in docs._DIAGNOSTIC_GROUPS]


def test_rulebook_documents_problem_codes_and_glossary() -> None:
    """Every rule renders its problem codes and the glossary covers PROBLEM_CODES."""
    pages = docs.render_rulebook()
    combined = _combined_text(pages)
    assert "without a catalogue entry and are not listed here" not in combined
    assert combined.count("Rule ID: ``") == len(docs._catalogue())
    assert ".. dropdown:: Technical details" not in combined
    assert ":Implementation:" not in combined
    assert ":Category:" not in combined
    assert "*Applies when:* when " not in combined.lower()
    assert "sites.*." not in combined
    reading = pages[RULEBOOK_DIR / "reading-the-rulebook.rst"]
    assert "Catalogue key" not in reading
    used_classes = {meta.blocking_class for meta in docs._catalogue().values()}
    if "inactive_scheme" not in used_classes:
        assert "inactive_scheme" not in reading
    used_fixes = {docs._fix_badge_key(meta) for meta in docs._catalogue().values()}
    if "choose" not in used_fixes:
        assert ":bdg-secondary-line:`choose`" not in reading
    glossary = pages[RULEBOOK_DIR / "problem-codes.rst"]
    assert ".. _validation-problem-codes:" in glossary
    assert "*Reported by:* none\n" not in glossary
    glossary_h2 = re.findall(r"^([^\n]+)\n-{3,}$", glossary, re.MULTILINE)
    assert glossary_h2 == [title for title, _ in docs._PROBLEM_CODE_GROUPS]
    glossary_h3 = re.findall(r"^([^\n]+)\n~{3,}$", glossary, re.MULTILINE)
    assert glossary_h3 == [
        f"``{domain}`` codes"
        for _, domains in docs._PROBLEM_CODE_GROUPS
        for domain in domains
    ]
    for code in sorted(PROBLEM_CODES):
        assert f"\n   {code}\n" in glossary, code
    # Every :term: cross-reference resolves to a known PROBLEM_CODES entry.
    for term in re.findall(r":term:`([^`]+)`", combined):
        assert term in PROBLEM_CODES, term
    # Config-path resolver maps every Reads/Writes path without returning None.
    all_paths = {
        path
        for meta in docs._catalogue().values()
        for path in (*meta.reads, *meta.writes)
    }
    resolved = {path: docs._resolve_config_anchor(path) for path in all_paths}
    exact_count = sum(1 for val in resolved.values() if val and val[2])
    assert exact_count >= 80, f"expected >=80 exact config anchors, got {exact_count}"
    for crash_id in (
        "apply_patches",
        "apply_science_suggestions",
        "fix_loop_fingerprint",
    ):
        section = _rule_section(combined, crash_id)
        assert ":bdg-danger:`Required;" in section, crash_id
