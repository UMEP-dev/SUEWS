"""Keep portable buffer-only Rust test inputs equal to data-model exports."""

import importlib.util
from pathlib import Path

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-EMIT", "C-TOOLING")]

SCRIPTS = Path(__file__).resolve().parents[2] / "scripts/suews"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / f"{name}.py")
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


generator = _load("gen_bridge_fixtures")
options = _load("gen_written_options")


@pytest.mark.parametrize("name", generator.FIXTURES)
def test_resolved_bridge_fixture_is_current(name):
    path = generator.OUTPUT_DIR / f"{name}_resolved.yml"
    expected = generator.resolved_fixture(name)
    assert path.is_file() and path.read_bytes() == expected, (
        f"{path.name} is missing or stale; with the project venv active, run "
        "python scripts/suews/gen_bridge_fixtures.py"
    )


@pytest.mark.parametrize("path", options.OUTPUTS, ids=lambda path: path.stem)
def test_option_table_of_the_engine_is_current(path):
    """The engine refuses codes from the same table, in the same words."""
    assert (
        path.is_file() and path.read_text(encoding="utf-8") == options.OUTPUTS[path]()
    ), (
        f"{path.name} is missing or stale; with the project venv active, run "
        "python scripts/suews/gen_written_options.py"
    )
