"""Check that the user journeys run what the guides publish, and their interpreter."""

import ast
from pathlib import Path
import re
import textwrap

import pytest
from user_journey_support import journey_interpreter

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

ROOT = Path(__file__).resolve().parents[2]
QUICK_START = "Quick Start: Run the Sample Site"
WATER_ROUTING = ".. _schema_dev12_water_routing:"


def _published(page, start, language):
    """Return the code blocks of one language in the section that a line starts."""
    text = (ROOT / "docs/source" / page).read_text(encoding="utf-8")
    _, found, rest = text.partition(f"\n{start}\n")
    assert found, f"{page} has no line {start!r}: find the section and change this test"
    # The next label, or the next title underlined with dashes, ends the section.
    section = re.split(r"\n\.\. _|\n\S.*\n-{4,}\n", rest, maxsplit=1)[0]
    # A block may stand in a list; its code is indented further than its first line.
    blocks = re.finditer(
        rf"^([ \t]*)\.\. code-block:: {language}\n((?:\1[ \t]+\S.*\n|[ \t]*\n)+)",
        section,
        re.MULTILINE,
    )
    return [textwrap.dedent(block[2]).strip() + "\n" for block in blocks]


def _published_commands(page, start):
    """Return the commands of each shell block in that section, in order."""
    return [
        [line for line in block.splitlines() if line and not line.startswith("#")]
        for block in _published(page, start, "bash")
    ]


def _literal(journey, name):
    """Read a constant with AST; importing a journey must not import a runtime."""
    tree = ast.parse((ROOT / "test/e2e" / journey).read_text(encoding="utf-8"))
    (value,) = (
        node.value
        for node in tree.body
        if isinstance(node, ast.Assign)
        and any(
            isinstance(target, ast.Name) and target.id == name
            for target in node.targets
        )
    )
    return ast.literal_eval(value)


def test_journey_interpreter_preserves_venv_paths_and_bare_commands(tmp_path):
    relative = Path(".venv/bin/python")
    absolute = tmp_path / relative
    assert journey_interpreter(str(relative), tmp_path) == str(absolute)
    assert journey_interpreter(str(absolute), tmp_path) == str(absolute)
    assert journey_interpreter("./python", tmp_path) == str(tmp_path / "python")
    assert journey_interpreter("python", tmp_path) == "python"


def test_executed_python_block_matches_published_quick_start():
    executed = _literal("test_getting_started_journey.py", "QUICK_START_PYTHON")
    assert _published("workflow.rst", QUICK_START, "python") == [executed], (
        "The Quick Start of workflow.rst publishes other Python code than "
        "test_getting_started_journey.py runs: change QUICK_START_PYTHON there too"
    )


def test_executed_cli_steps_match_published_quick_start():
    executed = _literal("test_getting_started_cli_journey.py", "QUICK_START_CLI")
    assert _published_commands("workflow.rst", QUICK_START) == [list(executed)], (
        "The Quick Start of workflow.rst publishes other commands than "
        "test_getting_started_cli_journey.py runs: change QUICK_START_CLI there too"
    )


def test_executed_migration_steps_match_published_guide():
    """The section on water routing has four routes; each is a migration journey."""
    migrate, convert, validate = (
        _literal("test_yaml_migration_journeys.py", name)
        for name in ("MIGRATE", "CONVERT", "VALIDATE")
    )
    migrate_original = migrate.format("site.yml")
    validate_original = validate.format("site.yml")
    validate_copy = validate.format("site.migrated.yml")
    routes = [
        [migrate_original, validate_copy],  # the file says dev11
        [convert, validate_copy],  # the file says no version
        [validate_original],  # the file says dev12, as the installation does
        [migrate_original, validate_copy],  # ... but the installation is newer
    ]
    published = _published_commands("inputs/transition_guide.rst", WATER_ROUTING)
    assert published == routes, (
        "The section on water routing in transition_guide.rst publishes other "
        "commands than test_yaml_migration_journeys.py runs: change its constants "
        "and the routes here, and check that each journey still follows its route"
    )
