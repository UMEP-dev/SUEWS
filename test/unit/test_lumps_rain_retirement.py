"""Removal of the LUMPS rain settings that no result used (gh#3517).

Schema ``2026.6.dev35`` drops ``raincover``, ``rainmaxres`` and ``drainrt``.
Older files lose them on upgrade with a log line each, a file labelled current
that still has them is refused, and older saved states and tables that have the
columns still load, with a warning.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
from pathlib import Path

import pandas as pd
import pytest
import yaml

from supy._load import _drop_retired_columns
from supy.data_model import SUEWSConfig
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, SchemaMigrator
from supy.data_model.core.site import LUMPSParams

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-MIGRATE"),
]

FIELDS = ("raincover", "rainmaxres", "drainrt")


def _sample(schema_version: str, **lumps) -> dict:
    text = files("supy").joinpath("sample_data", "sample_config.yml")
    cfg = yaml.safe_load(text.read_text(encoding="utf-8"))
    cfg["schema_version"] = schema_version
    cfg["sites"][0]["properties"]["lumps"].update(lumps)
    return cfg


def _old_sample(schema_version: str) -> dict:
    return _sample(
        schema_version,
        raincover={"value": 1.0},
        rainmaxres=10.0,
        drainrt={"value": 0.25, "ref": {"desc": "local"}},
        veg_type={"value": 2},
    )


def test_only_veg_type_is_left() -> None:
    assert set(LUMPSParams.model_fields) == {"veg_type", "ref"}
    lumps = _sample(CURRENT_SCHEMA_VERSION)["sites"][0]["properties"]["lumps"]
    assert not set(FIELDS) & set(lumps)


@pytest.mark.parametrize("source", ["2026.6.dev33", "2026.6.dev34"])
def test_upgrade_drops_each_setting_with_a_log_line(capsys, source) -> None:
    cfg = _old_sample(source)
    before = deepcopy(cfg)
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)
    err = capsys.readouterr().err

    assert cfg == before
    assert migrated["sites"][0]["properties"]["lumps"]["veg_type"] == {"value": 2}
    assert not set(FIELDS) & set(migrated["sites"][0]["properties"]["lumps"])
    for name in FIELDS:
        assert f"dropped '{name}'" in err
    SUEWSConfig.from_dict(migrated)


def test_release_file_loses_the_settings() -> None:
    """The file of the last release, as shipped, upgrades and loads."""
    path = Path(__file__).parents[1] / "fixtures/release_configs/2026.6.5.yml"
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    assert set(FIELDS) <= set(cfg["sites"][0]["properties"]["lumps"])

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)

    assert not set(FIELDS) & set(migrated["sites"][0]["properties"]["lumps"])
    SUEWSConfig.from_dict(migrated)


def test_dev34_target_keeps_the_settings() -> None:
    migrated = SchemaMigrator().migrate(
        _old_sample("2026.6.dev33"), to_version="2026.6.dev34"
    )
    assert set(FIELDS) <= set(migrated["sites"][0]["properties"]["lumps"])


@pytest.mark.parametrize("name", FIELDS)
def test_current_file_with_a_removed_setting_is_refused(name) -> None:
    with pytest.raises(ValueError, match=rf"lumps\.{name}"):
        SUEWSConfig.from_dict(_sample(CURRENT_SCHEMA_VERSION, **{name: 0.25}))


def test_saved_state_with_the_columns_loads_with_a_warning(caplog) -> None:
    df_state = SUEWSConfig.from_dict(_sample(CURRENT_SCHEMA_VERSION)).to_df_state()
    assert not set(FIELDS) & set(df_state.columns.get_level_values(0))
    old = df_state.copy()
    for name in FIELDS:
        old[name, "0"] = 0.25

    with caplog.at_level("WARNING", logger="SuPy"):
        restored = SUEWSConfig.from_df_state(old).to_df_state()

    assert "ignoring raincover, rainmaxres, drainrt" in caplog.text
    lumps = [c for c in df_state.columns if c[0] == "veg_type"]
    assert lumps
    assert list(restored.columns) == list(df_state.columns)
    pd.testing.assert_frame_equal(restored[lumps], df_state[lumps], check_dtype=False)


def test_old_table_columns_are_dropped_with_a_warning(caplog) -> None:
    table = pd.DataFrame({
        "LUMPS_DrRate": [0.25],
        "LUMPS_Cover": [1.0],
        "LUMPS_MaxRes": [10.0],
        "LUMPS_VegType": [1],
    })
    with caplog.at_level("WARNING", logger="SuPy"):
        kept = _drop_retired_columns(table, "SUEWS_SiteSelect.txt")
    assert list(kept.columns) == ["LUMPS_VegType"]
    assert "ignoring LUMPS_Cover, LUMPS_MaxRes, LUMPS_DrRate" in caplog.text
