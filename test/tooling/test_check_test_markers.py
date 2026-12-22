"""Tests for scripts/lint/check_test_markers.py (gh#1300, gh#2349)."""

from __future__ import annotations

import ast
import importlib.util
import json
from pathlib import Path
import subprocess
import sys

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-TOOLING")]

SCRIPT = Path(__file__).resolve().parents[2] / "scripts/lint/check_test_markers.py"
SPEC = importlib.util.spec_from_file_location("check_test_markers", SCRIPT)
lint = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(lint)

UNIT = "pytestmark = pytest.mark.unit\n"
E2E = "pytestmark = [pytest.mark.native, pytest.mark.e2e]\n"


@pytest.mark.parametrize(
    ("path", "source"),
    [
        ("test/unit/test_a.py", UNIT),
        ("test/unit/test_a.py", "from pytest import mark\npytestmark = mark.unit\n"),
        (
            "test/unit/test_a.py",
            'pytestmark: list = [pytest.mark.unit, pytest.mark.contract("C")]\n',
        ),
        ("test/unit/test_a.py", f"{UNIT}@pytest.mark.slow\ndef test_x(): pass\n"),
        ("test/unit/test_a.py", f"{UNIT}@pytest.mark.e2e\ndef test_x(): pass\n"),
        ("test/e2e/test_a.py", E2E),
        ("test/native/umep/test_a.py", ""),
    ],
)
def test_one_axis_in_its_own_directory_passes(path: str, source: str) -> None:
    assert lint.axis_error(path, ast.parse(source)) is None


@pytest.mark.parametrize(
    ("path", "source", "message"),
    [
        ("test/unit/test_a.py", "", "names no axis"),
        ("test/unit/test_a.py", f"class TestA:\n    {UNIT}", "names no axis"),
        ("test/unit/test_a.py", "pytestmark = MARKS\n", "names no axis"),
        (
            "test/unit/test_a.py",
            "pytestmark = [pytest.mark.unit, pytest.mark.physics]\n",
            "names physics and unit",
        ),
        (
            "test/unit/test_a.py",
            f"{UNIT}@pytest.mark.physics\ndef test_x(): pass\n",
            "is marked unit but also uses physics",
        ),
        (
            "test/unit/test_a.py",
            f"{UNIT}MODEL = pytest.mark.physics\n",
            "is marked unit but also uses physics",
        ),
        (
            "test/unit/test_a.py",
            "pytestmark = [pytest.mark.unit, pytest.mark.api]\n",
            "is marked unit but also uses api",
        ),
        ("test/physics/test_a.py", UNIT, "belongs in test/unit/"),
        ("test/test_a.py", UNIT, "belongs in test/unit/"),
        ("test/native/test_a.py", E2E, "belongs in test/e2e/"),
    ],
)
def test_other_axis_declarations_are_refused(
    path: str, source: str, message: str
) -> None:
    assert message in lint.axis_error(path, ast.parse(source))


HELPERS = """
def start(config):
    return SUEWSSimulation(config).run()

@pytest.fixture(scope="module")
def output(sample_sim):
    return sample_sim.run()

@pytest.fixture
def run_case():
    return lambda config: SUEWSSimulation(config).run()

"""


@pytest.mark.parametrize(
    ("body", "found"),
    [
        ("simulation.run()", True),
        ("case.sim.run()", True),
        ("SUEWSSimulation(config).run(n_jobs=1)", True),
        ("SUEWSSimulation.from_sample_data()", True),
        ("start(config)", True),
        ("run_case(config)", True),
        ("assert output is not None", False),
        ("subprocess.run(['suews', 'validate'])", False),
        ("config.model_dump()", False),
    ],
)
def test_parametrised_tests_do_not_start_simulations(body: str, found: bool) -> None:
    parametrised = '@pytest.mark.parametrize("x", [1, 2])\n'
    source = (
        f"{HELPERS}{parametrised}def test_function(x):\n    {body}\n"
        f"{parametrised}class TestClass:\n    def test_method(self, x):\n        {body}\n"
        f"def test_once():\n    {body}\n"
        f"{parametrised}def not_a_test(x):\n    {body}\n"
    )
    names = list(
        lint.parametrised_simulations("test/unit/test_a.py", ast.parse(source))
    )
    expected = ["test_function", "TestClass.test_method"] if found else []
    assert names == [f"test/unit/test_a.py::{name}" for name in expected]


@pytest.mark.os_compat
def test_command_names_each_problem_and_accepts_listed_tests(tmp_path: Path) -> None:
    baseline = tmp_path / lint.BASELINE
    baseline.parent.mkdir(parents=True)

    def run(*listed: str) -> tuple[int, str]:
        baseline.write_text(json.dumps(listed), encoding="utf-8")
        command = [sys.executable, str(SCRIPT), str(tmp_path)]
        done = subprocess.run(
            command, capture_output=True, encoding="utf-8", check=False
        )
        return done.returncode, done.stdout

    assert run() == (1, f"[X] there are no test files below {tmp_path / 'test'}\n")

    file = tmp_path / "test/unit/test_a.py"
    file.parent.mkdir(parents=True)
    simulation = (
        '@pytest.mark.parametrize("x", [1, 2])\ndef test_x(x):\n    sim.run()\n'
    )
    file.write_text(UNIT + simulation, encoding="utf-8")
    name = "test/unit/test_a.py::test_x"
    assert run(name) == (
        0,
        "[OK] 1 test files name one axis and lie in its directory\n",
    )

    (tmp_path / "test/unmarked_test.py").write_text("", encoding="utf-8")
    code, text = run("test/unit/test_a.py::test_gone")
    assert code == 1
    assert "[X] test/unmarked_test.py names no axis" in text
    assert f"[X] {name} starts a simulation itself" in text
    assert "[X] test/unit/test_a.py::test_gone starts no simulation" in text
