"""The window-to-wall cleanup keeps the wall fields that ``capacitance`` reads.

With STEBBS on and its parameters taken from the defaults, the cleanup proposes
clearing the external wall parameters at ``ratio_window_to_wall == 1``. Under
``capacitance: parameterise`` the kernel still passes the wall thickness,
density and specific heat capacity to ``calculate_x1`` whatever the ratio, and
the typed check demands them, so clearing them turned a runnable configuration
into one that cannot run (gh#2661).

Verifies:
- through ``supy.validate_config``, for every accepted spelling of the selector,
  for a ``SUEWSConfig`` object and for a YAML file: suggesting and applying the
  science fixes both end at ``config_runnable``, and neither proposes clearing
  the three fields, while the cleanup still clears another wall field;
- through ``collect_science_suggestions`` and ``apply_science_suggestions``:
  applying every collected suggestion leaves the three values as they were;
- with ``capacitance: default`` the cleanup still clears all three.
"""

from __future__ import annotations

from copy import deepcopy

import pytest
import yaml

import supy
from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import RCMethod
from supy.data_model.core.type import RefValue
from supy.data_model.validation.pipeline.science_checks import (
    apply_science_suggestions,
    collect_science_suggestions,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    # Every test here builds and validates whole configurations: 18-28 CPU-s
    # each on the Linux reference runner.
    pytest.mark.medium,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]

_RULE_ID = "wwr_wall_window_cleanup"
# Named here, not taken from the source constant, so that dropping a name from
# the constant fails this test instead of moving the expectation with it.
_KEPT_FIELDS = ("thickness_wall", "density_wall", "specific_heat_capacity_wall")
_KEPT_PATHS = frozenset(
    f"sites[0].properties.building_archetype.{name}" for name in _KEPT_FIELDS
)
# A wall field the cleanup clears at a ratio of 1 under either method below.
_CLEARED_WALL_PATH = "sites[0].properties.building_archetype.conductivity_wall"

# Every spelling of ``parameterise`` the configuration accepts, as a mapping
# value: plain, in a ``value`` mapping, and in a ``RefValue`` object.
_PARAMETERISE_FORMS = {
    "name": "parameterise",
    "wrapped_name": {"value": "parameterise"},
    "alias": "parameterize",
    "code": 2,
    "wrapped_code": {"value": 2},
    "enum": RCMethod.PARAMETERISE,
    "wrapped_enum": {"value": RCMethod.PARAMETERISE},
    "ref_value_code": RefValue(value=2),
    "ref_value_enum": RefValue[RCMethod](value=RCMethod.PARAMETERISE),
}


def _all_glass_config(capacitance) -> dict:
    """Return the bundled sample with STEBBS on and a window-to-wall ratio of 1."""
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    config = safe_load_yaml(sample.read_text(encoding="utf-8"))
    stebbs = config["model"]["physics"]["stebbs"]
    stebbs["enabled"] = True
    stebbs["capacitance"] = capacitance
    archetype = config["sites"][0]["properties"]["building_archetype"]
    archetype["ratio_window_to_wall"] = {"value": 1.0}
    return config


def _cleanup_paths(issues) -> set[str]:
    return {issue.yaml_path for issue in issues if issue.rule_id == _RULE_ID}


def _reports(source) -> dict[str, object]:
    return {
        science_fixes: supy.validate_config(
            source() if callable(source) else source,
            mode="dev",
            science_fixes=science_fixes,
        )
        for science_fixes in ("suggest", "apply")
    }


def _assert_runnable_and_kept(reports) -> None:
    for science_fixes, report in reports.items():
        assert report.verdict == "config_runnable", (
            science_fixes,
            [error.message for error in report.errors],
        )
    suggested = _cleanup_paths(reports["suggest"].suggestions)
    applied = _cleanup_paths(reports["apply"].applied_fixes)
    assert not suggested & _KEPT_PATHS
    assert not applied & _KEPT_PATHS
    assert _CLEARED_WALL_PATH in suggested
    assert _CLEARED_WALL_PATH in applied


@pytest.mark.parametrize("form", sorted(_PARAMETERISE_FORMS))
def test_cleanup_keeps_the_wall_fields_for_every_spelling_of_parameterise(form):
    """A mapping input is runnable before and after the fixes, fields kept."""
    capacitance = _PARAMETERISE_FORMS[form]
    _assert_runnable_and_kept(_reports(lambda: _all_glass_config(capacitance)))


def test_cleanup_keeps_the_wall_fields_for_a_config_object():
    """A ``SUEWSConfig`` input takes the same route to the same result."""
    config = SUEWSConfig(**_all_glass_config("parameterise"))
    _assert_runnable_and_kept(_reports(config))


def test_cleanup_keeps_the_wall_fields_for_a_yaml_file(tmp_path):
    """A file on disk, the form a user validates, gives the same result."""
    path = tmp_path / "all_glass.yml"
    path.write_text(
        yaml.safe_dump(_all_glass_config("parameterise"), sort_keys=False),
        encoding="utf-8",
    )
    _assert_runnable_and_kept({
        science_fixes: supy.validate_config(
            path, mode="dev", forcing="off", science_fixes=science_fixes
        )
        for science_fixes in ("suggest", "apply")
    })


@pytest.mark.parametrize("form", ["name", "ref_value_enum"])
def test_applying_every_collected_suggestion_keeps_the_wall_fields(form):
    """Selective application cannot clear a field the planner never proposed."""
    config = _all_glass_config(_PARAMETERISE_FORMS[form])
    before = deepcopy(config["sites"][0]["properties"]["building_archetype"])

    suggestions = collect_science_suggestions(config, "2012-01-01", 2012)
    cleanup = [item for item in suggestions if item.rule_id == _RULE_ID]
    assert cleanup, "the cleanup proposed nothing; the case no longer exercises it"
    targeted = {patch.path for item in cleanup for patch in item.patches}
    for name in _KEPT_FIELDS:
        assert not any(
            path.endswith(f".building_archetype.{name}")
            or f".building_archetype.{name}." in path
            for path in targeted
        ), name

    updated, _ = apply_science_suggestions(config, suggestions, "2012-01-01", 2012)
    after = updated["sites"][0]["properties"]["building_archetype"]
    for name in _KEPT_FIELDS:
        assert after[name] == before[name], name


def test_cleanup_still_clears_the_wall_fields_under_default_capacitance():
    """The exemption is tied to ``parameterise``; ``default`` is unchanged."""
    reports = _reports(lambda: _all_glass_config("default"))
    suggested = _cleanup_paths(reports["suggest"].suggestions)
    applied = _cleanup_paths(reports["apply"].applied_fixes)

    assert suggested >= _KEPT_PATHS
    assert applied >= _KEPT_PATHS
    assert reports["apply"].verdict == reports["suggest"].verdict
