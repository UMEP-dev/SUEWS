"""The window-to-wall cleanup keeps the wall fields that ``capacitance`` reads.

At ``ratio_window_to_wall == 1`` the cleanup proposes clearing the external
wall parameters as unused. Under ``capacitance: parameterise`` the kernel still
passes the wall thickness, density and specific heat capacity to
``calculate_x1`` whatever the ratio, and the typed check demands them, so
clearing them turned a runnable configuration into one that cannot run
(gh#2661).

Verifies, through ``supy.validate_config``:
- with ``capacitance: parameterise``, applying the science fixes keeps the three
  fields and returns the verdict that suggesting them returns;
- the cleanup neither applies nor suggests clearing those three fields, while it
  still clears the wall fields nothing reads;
- with ``capacitance: default`` the cleanup still clears all of them.
"""

from __future__ import annotations

import pytest

import supy
from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.validation.required_fields import (
    STEBBS_PARAMETERISED_WALL_BULK_REQUIRED,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_RULE_ID = "wwr_wall_window_cleanup"
_KEPT_PATHS = frozenset(
    f"building_archetype.{name}" for name in STEBBS_PARAMETERISED_WALL_BULK_REQUIRED
)
# A wall field no capacitance method reads at a ratio of 1.
_UNREAD_WALL_PATH = "building_archetype.conductivity_wall"


def _all_glass_config(capacitance: str) -> dict:
    """Return the bundled sample with STEBBS on and a window-to-wall ratio of 1."""
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    config = safe_load_yaml(sample.read_text(encoding="utf-8"))
    stebbs = config["model"]["physics"]["stebbs"]
    stebbs["enabled"] = True
    stebbs["parameter_source"] = "default"
    stebbs["capacitance"] = capacitance
    archetype = config["sites"][0]["properties"]["building_archetype"]
    archetype["ratio_window_to_wall"] = {"value": 1.0}
    return config


def _cleanup_paths(issues) -> set[str]:
    return {issue.yaml_path for issue in issues if issue.rule_id == _RULE_ID}


@pytest.fixture(scope="module")
def reports() -> dict[tuple[str, str], object]:
    """Validate each capacitance method under ``suggest`` and ``apply`` once."""
    return {
        (capacitance, science_fixes): supy.validate_config(
            _all_glass_config(capacitance),
            mode="dev",
            science_fixes=science_fixes,
        )
        for capacitance in ("parameterise", "default")
        for science_fixes in ("suggest", "apply")
    }


def test_apply_keeps_the_verdict_under_parameterise(reports):
    """Applying the fixes must not make a runnable configuration unrunnable."""
    suggested = reports["parameterise", "suggest"]
    applied = reports["parameterise", "apply"]

    assert suggested.verdict != "cannot_run", [e.message for e in suggested.errors]
    assert applied.verdict == suggested.verdict, [e.message for e in applied.errors]


def test_cleanup_leaves_the_parameterised_wall_fields_alone(reports):
    """Neither mode proposes clearing a field the capacitance method reads."""
    suggested = _cleanup_paths(reports["parameterise", "suggest"].suggestions)
    applied = _cleanup_paths(reports["parameterise", "apply"].applied_fixes)

    assert not suggested & _KEPT_PATHS
    assert not applied & _KEPT_PATHS
    assert _UNREAD_WALL_PATH in suggested
    assert _UNREAD_WALL_PATH in applied


def test_cleanup_still_clears_the_wall_fields_under_default_capacitance(reports):
    """Without the parameterisation nothing reads the fields at a ratio of 1."""
    suggested = _cleanup_paths(reports["default", "suggest"].suggestions)
    applied = _cleanup_paths(reports["default", "apply"].applied_fixes)

    assert suggested >= _KEPT_PATHS
    assert applied >= _KEPT_PATHS
    assert reports["default", "apply"].verdict == reports["default", "suggest"].verdict
