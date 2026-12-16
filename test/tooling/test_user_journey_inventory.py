"""Check the user journey inventory and interpreter selection."""

import ast
import hashlib
import json
from pathlib import Path
import textwrap

import pytest
from user_journey_support import journey_interpreter

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "test/fixtures/user_journeys/manifest.json"


def test_journey_interpreter_preserves_venv_paths_and_bare_commands(tmp_path):
    relative = Path(".venv/bin/python")
    absolute = tmp_path / relative
    assert journey_interpreter(str(relative), tmp_path) == str(absolute)
    assert journey_interpreter(str(absolute), tmp_path) == str(absolute)
    assert journey_interpreter("./python", tmp_path) == str(tmp_path / "python")
    assert journey_interpreter("python", tmp_path) == "python"


def test_reviewed_guide_sections_are_current():
    """A changed command or routing condition requires a fresh human-facing inventory."""
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    for item in manifest["documents"]:
        text = (ROOT / item["path"]).read_text(encoding="utf-8")
        start = text.index(item["start"])
        end = text.index(item["end"], start)
        actual = hashlib.sha256(text[start:end].encode()).hexdigest()
        assert actual == item["sha256"], (
            f"Stale journey inventory: {item['path']} / {item['start']}. "
            "Review the changed command AND its surrounding conditions before refreshing the hash."
        )


def test_executed_python_block_matches_published_quick_start():
    """Read the literal with AST; importing this test must not import a runtime."""
    text = (ROOT / "docs/source/workflow.rst").read_text(encoding="utf-8")
    lines = text.split(".. code-block:: python\n", 1)[1].splitlines()
    block = []
    for line in lines:
        if line and not line.startswith("   "):
            break
        block.append(line)
    documented = textwrap.dedent("\n".join(block)).strip() + "\n"
    tree = ast.parse(
        (ROOT / "test/e2e/test_getting_started_journey.py").read_text(encoding="utf-8")
    )
    literals = [
        ast.literal_eval(node.value)
        for node in tree.body
        if isinstance(node, ast.Assign)
        and any(
            isinstance(target, ast.Name) and target.id == "QUICK_START_PYTHON"
            for target in node.targets
        )
    ]
    assert literals == [documented], (
        "The executed Python journey differs from the published block"
    )


def test_reviewed_package_resources_match_checkout():
    """The installed-wheel probe and the reviewed source must use the same inputs."""
    manifest = json.loads(MANIFEST.read_text(encoding="utf-8"))
    for path, expected in manifest["package_files"].items():
        data = (ROOT / "src/supy" / path).read_bytes().replace(b"\r\n", b"\n")
        assert hashlib.sha256(data).hexdigest() == expected, (
            f"Review journey coverage after changing supy/{path}"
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
    tree = ast.parse(
        (ROOT / "test/e2e/test_getting_started_cli_journey.py").read_text(
            encoding="utf-8"
        )
    )
    literals = [
        ast.literal_eval(node.value)
        for node in tree.body
        if isinstance(node, ast.Assign)
        and any(
            isinstance(target, ast.Name) and target.id == "QUICK_START_CLI"
            for target in node.targets
        )
    ]
    assert literals == [tuple(documented)], (
        "The executed CLI steps differ from the published block"
    )
