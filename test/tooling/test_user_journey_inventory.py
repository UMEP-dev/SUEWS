"""Check that the user journeys run what the guides publish, and their interpreter."""

import ast
from pathlib import Path
import re
import textwrap

import pytest
from user_journey_support import journey_interpreter

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

ROOT = Path(__file__).resolve().parents[2]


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
    text = (ROOT / "docs/source/workflow.rst").read_text(encoding="utf-8")
    lines = text.split(".. code-block:: python\n", 1)[1].splitlines()
    block = []
    for line in lines:
        if line and not line.startswith("   "):
            break
        block.append(line)
    documented = textwrap.dedent("\n".join(block)).strip() + "\n"
    executed = _literal("test_getting_started_journey.py", "QUICK_START_PYTHON")
    assert executed == documented, (
        "The executed Python journey differs from the published block"
    )


def test_executed_cli_steps_match_published_quick_start():
    text = (ROOT / "docs/source/workflow.rst").read_text(encoding="utf-8")
    lines = text.split(".. code-block:: bash\n", 1)[1].splitlines()
    documented = []
    for line in lines:
        if line and not line.startswith("   "):
            break
        command = line.strip()
        if command and not command.startswith("#"):
            documented.append(command)
    executed = _literal("test_getting_started_cli_journey.py", "QUICK_START_CLI")
    assert executed == tuple(documented), (
        "The executed CLI steps differ from the published block"
    )


def test_executed_migration_steps_match_published_guide():
    """The migration journeys follow the section on water routing."""
    guide = ROOT / "docs/source/inputs/transition_guide.rst"
    text = guide.read_text(encoding="utf-8")
    section = text.split(".. _schema_dev12_water_routing:\n", 1)[1]
    section = section.split("\n.. _", 1)[0]
    documented = set(re.findall(r"^ +(suews .+)$", section, re.MULTILINE))
    migrate, convert, validate = (
        _literal("test_yaml_migration_journeys.py", name)
        for name in ("MIGRATE", "CONVERT", "VALIDATE")
    )
    validations = {validate.format(name) for name in ("site.yml", "site.migrated.yml")}
    assert {migrate, convert, *validations} == documented, (
        "The executed migration commands differ from the published ones"
    )
