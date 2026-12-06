"""Exports re-run the loader's validation on a snapshot (``exit_gate``).

A loaded configuration can be changed in place into a state the loader would
refuse, because most sub-models do not validate on assignment. Every export
(``validate_for_engine``, ``to_df_state``, ``to_yaml``, and a component's own
``to_df_state``) therefore re-validates a snapshot that keeps the record of
which fields were given. These tests pin that contract, its bypasses and its
cache.
"""

from __future__ import annotations

import copy
from importlib.resources import files
from pathlib import Path

import numpy as np
import pytest
import yaml

from supy import SUEWSSimulation
from supy.data_model.core import SUEWSConfig, exit_gate
from supy.data_model.core.site import Site

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]


@pytest.fixture(scope="module")
def _sample_raw() -> dict:
    sample = files("supy").joinpath("sample_data", "sample_config.yml")
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


@pytest.fixture
def config(_sample_raw) -> SUEWSConfig:
    return SUEWSConfig.from_dict(copy.deepcopy(_sample_raw))


def _props(cfg: SUEWSConfig):
    return cfg.sites[0].properties


def _exports(cfg: SUEWSConfig, tmp_path: Path):
    """Each exit a caller can reach, as (name, callable)."""
    return (
        ("validate_for_engine", cfg.validate_for_engine),
        ("to_df_state", cfg.to_df_state),
        ("to_yaml", lambda: cfg.to_yaml(str(tmp_path / "out.yml"))),
    )


def _count_snapshot_validations(monkeypatch) -> list:
    calls: list = []
    original = SUEWSConfig._validate_snapshot.__func__

    def counting(cls, data):
        calls.append(data)
        return original(cls, data)

    monkeypatch.setattr(SUEWSConfig, "_validate_snapshot", classmethod(counting))
    return calls


# Post-load changes the loader refuses but no hand-written export check
# catches. Found by setting each numeric leaf of the sample to -999 and to
# 1e9 in turn: 77 of 1388 such changes (68 fields) exported before the gate.
_HOLES = (
    pytest.param(("land_cover", "paved", "alb"), 5.0, id="albedo-above-one"),
    pytest.param(("land_cover", "bldgs", "bldgh"), -5.0, id="negative-height"),
    pytest.param(("lumps", "raincover"), 1e9, id="lumps-raincover"),
    pytest.param(("timezone",), -999.0, id="timezone-sentinel"),
)


def _set_property(cfg: SUEWSConfig, path: tuple[str, ...], value) -> None:
    node = _props(cfg)
    for name in path:
        node = getattr(node, name)
    node.value = value


def _set_paved_albedo(cfg: SUEWSConfig, value) -> None:
    _set_property(cfg, ("land_cover", "paved", "alb"), value)


def _set_building_height(cfg: SUEWSConfig, value) -> None:
    _set_property(cfg, ("land_cover", "bldgs", "bldgh"), value)


@pytest.mark.parametrize(("path", "value"), _HOLES)
def test_post_load_change_refused_at_every_export(config, tmp_path, path, value):
    """A change the loader would refuse is refused by every export."""
    _set_property(config, path, value)
    for exit_name, export in _exports(config, tmp_path):
        with pytest.raises(ValueError, match="SUEWS Configuration Validation Error"):
            export()
        assert not (tmp_path / "out.yml").exists(), exit_name


def test_refusal_carries_the_loaders_message(config, _sample_raw):
    """An export refuses with the message the loader gives for the same input."""
    _set_paved_albedo(config, 5.0)
    raw = copy.deepcopy(_sample_raw)
    raw["sites"][0]["properties"]["land_cover"]["paved"]["alb"] = {"value": 5.0}

    with pytest.raises(ValueError) as at_export:
        config.to_df_state()
    with pytest.raises(ValueError) as at_load:
        SUEWSConfig.from_dict(raw)

    assert str(at_export.value) == str(at_load.value)


def test_update_config_refuses_a_changed_object(config):
    """SUEWSSimulation.update_config does not take an object the loader would refuse."""
    _set_building_height(config, -5.0)
    sim = SUEWSSimulation()
    with pytest.raises(ValueError, match="bldgh"):
        sim.update_config(config, auto_load_forcing=False)
    assert sim.config is None


def test_component_export_is_gated(config):
    """A component's own to_df_state re-validates that component first."""
    _set_paved_albedo(config, 5.0)
    with pytest.raises(ValueError, match="less than or equal to 1"):
        config.sites[0].to_df_state(grid_id=1)


def test_valid_post_load_changes_still_export(config, tmp_path):
    """Changes the loader accepts, NumPy scalars included, pass every export."""
    _set_paved_albedo(config, np.float64(0.2))
    _set_building_height(config, 25.0)
    for _exit_name, export in _exports(config, tmp_path):
        export()
    reloaded = SUEWSConfig.from_yaml(str(tmp_path / "out.yml"))
    assert _props(reloaded).land_cover.paved.alb.value == pytest.approx(0.2)


# Provenance: validators read which fields were given, so the snapshot must
# keep that record rather than turn every default into an explicit value.


def test_sparse_config_exports_unchanged(_sample_raw):
    """A configuration that leaves sub-models to their defaults still exports."""
    raw = copy.deepcopy(_sample_raw)
    del raw["sites"][0]["properties"]["irrigation"]
    cfg = SUEWSConfig.from_dict(raw)

    snapshot = exit_gate.provenance_dump(cfg)

    assert "irrigation" not in snapshot["sites"][0]["properties"]
    cfg.validate_for_engine()
    cfg.to_df_state()


def test_change_to_an_unset_field_is_kept_and_checked(_sample_raw):
    """A field left to its default and then changed is validated, not dropped."""
    raw = copy.deepcopy(_sample_raw)
    del raw["sites"][0]["properties"]["land_cover"]["paved"]["alb"]
    cfg = SUEWSConfig.from_dict(raw)
    paved = _props(cfg).land_cover.paved
    assert "alb" not in paved.model_fields_set
    assert (
        "alb"
        not in exit_gate.provenance_dump(cfg)["sites"][0]["properties"]["land_cover"][
            "paved"
        ]
    )

    paved.alb = 5.0

    snapshot = exit_gate.provenance_dump(cfg)
    assert snapshot["sites"][0]["properties"]["land_cover"]["paved"]["alb"] == (
        pytest.approx(5.0)
    )
    with pytest.raises(ValueError, match="less than or equal to 1"):
        cfg.to_df_state()


# Named bypasses keep their admission level and are not re-validated.


def test_unchecked_object_is_not_revalidated(config):
    """A model_construct object keeps its unchecked admission through its export."""
    paved = _props(config).land_cover.paved
    _set_paved_albedo(config, 5.0)
    with pytest.raises(ValueError, match="less than or equal to 1"):
        paved.to_df_state(grid_id=1)

    unchecked = type(paved).model_construct(**paved.__dict__)

    assert exit_gate.admission(unchecked) == exit_gate.ADMISSION_UNCHECKED
    unchecked.to_df_state(grid_id=1)


def test_model_construct_marks_unchecked():
    """Any model built with model_construct is recorded as unchecked."""
    assert exit_gate.admission(Site.model_construct()) == exit_gate.ADMISSION_UNCHECKED
    assert exit_gate.admission(Site()) == exit_gate.ADMISSION_VALIDATED


def test_legacy_df_state_assembly_is_not_revalidated(config):
    """from_df_state builds a legacy_df_state object; exports keep that."""
    legacy = SUEWSConfig.from_df_state(config.to_df_state())
    assert exit_gate.admission(legacy) == exit_gate.ADMISSION_LEGACY_DF_STATE
    _set_building_height(legacy, -5.0)

    legacy.to_df_state()


# Cache: an unchanged configuration is validated once; any change, including
# one made in place deep inside the object, is validated again.


def test_unchanged_config_is_validated_once(config, tmp_path, monkeypatch):
    calls = _count_snapshot_validations(monkeypatch)
    for _exit_name, export in _exports(config, tmp_path):
        export()
    config.to_df_state()
    assert len(calls) == 1


def test_in_place_change_after_a_pass_is_validated_again(config, monkeypatch):
    calls = _count_snapshot_validations(monkeypatch)
    config.to_df_state()
    _set_paved_albedo(config, 5.0)
    with pytest.raises(ValueError, match="less than or equal to 1"):
        config.to_df_state()
    assert len(calls) == 2


def test_whole_export_does_not_revalidate_each_component(config, monkeypatch):
    """Components exported inside a whole-config export are not checked again."""
    calls: list = []
    original = exit_gate.revalidate

    def counting(model, validate):
        calls.append(type(model).__name__)
        return original(model, validate)

    monkeypatch.setattr(exit_gate, "revalidate", counting)
    config.to_df_state()
    assert calls == ["SUEWSConfig"]
