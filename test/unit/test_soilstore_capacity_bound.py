"""Initial soilstore is bounded by soil_store_capacity, not a fixed 10 mm (gh#2697).

An explicitly supplied initial ``soilstore`` on an active non-water surface
loads anywhere from zero to ``soil_store_capacity``. Below 10 mm on a
positive capacity the soil starts dry: the loader and the validator both
report it, and the supplied value is kept through export. With zero
capacity, zero is the only consistent value.
"""

from __future__ import annotations

from copy import deepcopy
import warnings

import pytest

from supy._env import trv_supy_module  # ruff: ignore[import-private-name]
from supy.data_model import SUEWSConfig
from supy.data_model.core._yaml_io import safe_load_yaml  # ruff: ignore[import-private-name]
from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.patches import (
    plan_soilstore_initialisation_patches,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ROUNDTRIP"),
]

_SAMPLE_CONFIG = trv_supy_module / "sample_data" / "sample_config.yml"
_SOILSTORE_PATH = "initial_states.paved.soilstore"


@pytest.fixture(scope="module")
def sample_dict() -> dict:
    return safe_load_yaml(_SAMPLE_CONFIG.read_text(encoding="utf-8"))


def _paved(sample: dict, capacity: float, soilstore: float | None) -> dict:
    """Return a copy with paved capacity set and soilstore supplied or omitted."""
    data = deepcopy(sample)
    site = data["sites"][0]
    assert site["properties"]["land_cover"]["paved"]["sfr"]["value"] > 0
    site["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": capacity
    }
    paved_state = site["initial_states"]["paved"]
    paved_state.pop("soilstore_id", None)
    if soilstore is None:
        paved_state.pop("soilstore", None)
    else:
        paved_state["soilstore"] = {"value": soilstore}
    return data


def _load(data: dict) -> tuple[SUEWSConfig, list[str]]:
    """Load a config and return the soilstore warnings it raised."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        cfg = SUEWSConfig.from_dict(data)
    messages = [
        str(w.message)
        for w in caught
        if issubclass(w.category, UserWarning) and _SOILSTORE_PATH in str(w.message)
    ]
    return cfg, messages


def _validate(data: dict):
    return validate_config(
        deepcopy(data),
        mode="public",
        forcing="off",
        science_fixes="suggest",
    )


def _paved_issues(issues) -> list:
    return [i for i in issues if "paved.soilstore" in str(i.yaml_path or "")]


@pytest.mark.parametrize("capacity", [5.0, 100.0])
def test_dry_start_loads_keeps_value_and_warns(sample_dict, capacity):
    """2 mm loads for a 5 mm and a 100 mm store, with a dry-start advisory."""
    # ARRANGE
    data = _paved(sample_dict, capacity, 2.0)

    # ACT
    cfg, messages = _load(data)

    # ASSERT
    assert cfg.sites[0].initial_states.paved.soilstore.value == pytest.approx(2.0)
    assert len(messages) == 1, messages
    assert "starts dry" in messages[0]


@pytest.mark.parametrize("capacity", [5.0, 100.0])
def test_dry_start_validates_with_warning_and_no_repair(sample_dict, capacity):
    """The validator reports the dry start as a warning and proposes no change."""
    # ARRANGE
    data = _paved(sample_dict, capacity, 2.0)

    # ACT
    report = _validate(data)
    plan = plan_soilstore_initialisation_patches(deepcopy(data))

    # ASSERT
    assert report.is_valid, report.errors
    assert not _paved_issues(report.errors), report.errors
    assert any("starts dry" in i.message for i in _paved_issues(report.warnings))
    assert not _paved_issues(report.suggestions)
    assert not [p for p in plan.patches if "paved.soilstore" in p.path]


def test_dry_start_survives_export(sample_dict, tmp_path):
    """The supplied 2 mm reaches df_state and a YAML export unchanged."""
    # ARRANGE
    cfg, _ = _load(_paved(sample_dict, 5.0, 2.0))
    path_yaml = tmp_path / "exported.yml"

    # ACT
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", UserWarning)
        df_state = cfg.to_df_state()
        cfg.to_yaml(str(path_yaml))
    reloaded, messages = _load(safe_load_yaml(path_yaml.read_text(encoding="utf-8")))

    # ASSERT
    assert df_state["soilstore_surf", "(0,)"].iloc[0] == pytest.approx(2.0)
    assert reloaded.sites[0].initial_states.paved.soilstore.value == pytest.approx(2.0)
    assert len(messages) == 1


def test_zero_capacity_accepts_zero_silently(sample_dict):
    """With zero capacity, a zero initial store loads and validates without comment."""
    # ARRANGE
    data = _paved(sample_dict, 0.0, 0.0)

    # ACT
    cfg, messages = _load(data)
    report = _validate(data)

    # ASSERT
    assert cfg.sites[0].initial_states.paved.soilstore.value == pytest.approx(0.0)
    assert messages == []
    assert report.is_valid, report.errors
    assert not _paved_issues(report.issues), report.issues


@pytest.mark.parametrize("soilstore", [10.0, None])
def test_zero_capacity_rejects_positive_store_in_validator(sample_dict, soilstore):
    """With zero capacity, a positive store (supplied or the 150 mm default) needs input."""
    # ARRANGE
    data = _paved(sample_dict, 0.0, soilstore)

    # ACT
    cfg, messages = _load(data)
    report = _validate(data)

    # ASSERT
    errors = _paved_issues(report.errors)
    assert not report.is_valid
    assert len(errors) == 1, errors
    assert errors[0].verdict == "needs_input"
    assert "soil_store_capacity=0" in errors[0].message
    if soilstore is None:
        assert "150 mm" in errors[0].message
        assert messages == []
    else:
        assert cfg.sites[0].initial_states.paved.soilstore.value == pytest.approx(
            soilstore
        )
        assert len(messages) == 1
        assert "only initial soilstore" in messages[0]


def test_small_capacity_rejects_store_above_capacity(sample_dict):
    """A 5 mm store with 8 mm initial soilstore needs input and does not warn dry."""
    # ARRANGE
    data = _paved(sample_dict, 5.0, 8.0)

    # ACT
    cfg, messages = _load(data)
    report = _validate(data)

    # ASSERT
    assert cfg.sites[0].initial_states.paved.soilstore.value == pytest.approx(8.0)
    assert messages == [], messages
    errors = _paved_issues(report.errors)
    assert len(errors) == 1, errors
    assert errors[0].verdict == "needs_input"
    assert not any("starts dry" in i.message for i in _paved_issues(report.warnings))


def test_negative_soilstore_does_not_warn_dry_start(sample_dict):
    """A negative initial soilstore is rejected without a contradictory dry-start warning."""
    # ARRANGE
    data = _paved(sample_dict, 100.0, -5.0)

    # ACT
    report = _validate(data)

    # ASSERT
    assert not report.is_valid
    assert not any("starts dry" in i.message for i in _paved_issues(report.warnings))


def test_large_capacity_store_at_or_above_ten_is_unchanged(sample_dict):
    """Capacity of at least 10 mm with a store of at least 10 mm raises no comment."""
    # ARRANGE
    data = _paved(sample_dict, 150.0, 120.0)

    # ACT
    cfg, messages = _load(data)
    report = _validate(data)

    # ASSERT
    assert cfg.sites[0].initial_states.paved.soilstore.value == pytest.approx(120.0)
    assert messages == []
    assert report.is_valid, report.errors
    assert not _paved_issues(report.issues), report.issues
