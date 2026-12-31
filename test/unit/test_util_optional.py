"""Packages that only some tools need are named when they are missing."""

from pathlib import Path
import sys
import tomllib

import pytest

from supy.util import _optional

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API")]

PYPROJECT = Path(__file__).resolve().parents[2] / "pyproject.toml"


@pytest.mark.parametrize(
    ("load", "package", "extra"),
    [
        (_optional.import_cdsapi, "cdsapi", "era5"),
        (_optional.import_lmfit, "lmfit", "calibration"),
    ],
)
def test_a_missing_package_is_named_with_the_command_that_installs_it(
    load, package, extra, monkeypatch
):
    monkeypatch.setitem(sys.modules, package, None)
    with pytest.raises(ImportError, match=package) as refused:
        load()
    assert f"pip install 'supy[{extra}]'" in str(refused.value)

    extras = tomllib.loads(PYPROJECT.read_text(encoding="utf-8"))["project"][
        "optional-dependencies"
    ]
    assert any(requirement.startswith(package) for requirement in extras[extra])
