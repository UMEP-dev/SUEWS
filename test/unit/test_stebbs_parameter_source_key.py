"""Raw-mapping STEBBS reader and WWR cleanup apply whenever STEBBS is enabled (gh#2694).

``model.physics.stebbs.parameters`` and its public alias ``parameter_source``
were retired in schema ``2026.6.dev28`` because the kernel runs YAML building
parameters identically regardless of the old switch.

Verifies:
- ``collect_science_suggestions`` proposes ``wwr_wall_window_cleanup`` whenever
  ``stebbs.enabled`` is true (and proposes none when false);
- ``get_stebbsmethod_value`` returns ``1`` when nested ``enabled`` is truthy,
  ``0`` when disabled or omitted, and preserves legacy flat codes ``0/1/2``.
"""

from __future__ import annotations

import pytest

from supy._env import trv_supy_module
from supy.data_model.core._yaml_io import safe_load_yaml
from supy.data_model.validation.core.yaml_helpers import get_stebbsmethod_value
from supy.data_model.validation.pipeline.science_checks import collect_science_suggestions

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_RULE_ID = "wwr_wall_window_cleanup"


def _all_glass_config(*, enabled: bool = True, legacy_flat: int | None = None) -> dict:
    """Return the bundled sample with WWR == 1 and the requested STEBBS switch."""
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    config = safe_load_yaml(sample.read_text(encoding="utf-8"))
    if legacy_flat is not None:
        config["model"]["physics"]["stebbs"] = legacy_flat
    else:
        stebbs = config["model"]["physics"]["stebbs"]
        stebbs["enabled"] = enabled
        stebbs.pop("parameter_source", None)
        stebbs.pop("parameters", None)
    archetype = config["sites"][0]["properties"]["building_archetype"]
    archetype["ratio_window_to_wall"] = {"value": 1.0}
    return config


@pytest.mark.parametrize("legacy_flat", [None, 1, 2])
def test_wwr_cleanup_applies_whenever_stebbs_is_enabled(legacy_flat: int | None):
    """WWR cleanup runs for active nested STEBBS and both legacy active codes."""
    suggestions = collect_science_suggestions(
        _all_glass_config(enabled=True, legacy_flat=legacy_flat), "2012-01-01", 2012
    )
    assert [item for item in suggestions if item.rule_id == _RULE_ID]


def test_wwr_cleanup_skipped_when_stebbs_disabled():
    suggestions = collect_science_suggestions(
        _all_glass_config(enabled=False), "2012-01-01", 2012
    )
    assert not [item for item in suggestions if item.rule_id == _RULE_ID]


def test_stebbsmethod_reader_follows_enabled_and_legacy_codes():
    assert get_stebbsmethod_value({"stebbs": {"enabled": {"value": True}}}) == 1
    assert get_stebbsmethod_value({"stebbs": {"enabled": {"value": False}}}) == 0
    # A legacy nested block omitting enabled defaults to disabled.
    assert get_stebbsmethod_value({"stebbs": {"parameter_source": "provided"}}) == 0
    assert get_stebbsmethod_value({"stebbs": 2}) == 2
    assert get_stebbsmethod_value({"stebbs": 1}) == 1
    assert get_stebbsmethod_value({"stebbs": 0}) == 0
