"""Retirement of AnOHM, storage-heat method 3 (gh#2907).

Schema ``2026.6.dev30`` removes AnOHM from the kernel and drops its three
land-cover parameters (``ch_anohm``, ``rho_cp_anohm``, ``k_anohm``). These
tests pin the user-facing side: the data model no longer carries the fields,
migrating an older YAML removes them with a log line naming each surface, a
file stamped current that still carries them is refused, an older file that
selects method 3 is warned during the upgrade and then refused by validation,
and legacy DataFrame state and table inputs carrying the AnOHM columns still
load without them, with a warning.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
import logging
from pathlib import Path
import re

import pandas as pd
from pydantic import ValidationError
import pytest
from quick_yaml import read_yaml

from supy import validate_config
from supy._load import load_SUEWS_table
from supy.data_model import SUEWSConfig
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, SchemaMigrator
from supy.data_model.core.df_column_renames import ANOHM_COLUMNS
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.surface import SurfaceProperties
from supy.suews_sim import SUEWSSimulation
from supy.util.converter.df_state import (
    convert_df_state_format,
    load_df_state_file,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-MIGRATE"),
]

ANOHM_FIELDS = ("ch_anohm", "rho_cp_anohm", "k_anohm")
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _load_sample_raw() -> dict:
    text = (
        files("supy")
        .joinpath("sample_data", "sample_config.yml")
        .read_text(encoding="utf-8")
    )
    return read_yaml(text)


def _with_anohm_fields(schema_version: str) -> dict:
    cfg = _load_sample_raw()
    cfg["schema_version"] = schema_version
    for surface in SURFACES:
        lc = cfg["sites"][0]["properties"]["land_cover"][surface]
        lc["ch_anohm"] = {"value": 4.0}
        lc["rho_cp_anohm"] = {"value": 2.0e6}
        lc["k_anohm"] = {"value": 1.2}
    return cfg


def test_surface_properties_no_longer_declare_anohm_fields() -> None:
    for name in ANOHM_FIELDS:
        assert name not in SurfaceProperties.model_fields
    sample_lc = _load_sample_raw()["sites"][0]["properties"]["land_cover"]
    for surface in SURFACES:
        assert not set(ANOHM_FIELDS) & set(sample_lc[surface])


@pytest.mark.parametrize("source", ["2026.6.dev28", "2026.6.dev29"])
def test_migration_drops_anohm_fields_with_a_log_per_surface(capsys, source) -> None:
    cfg = _with_anohm_fields(source)
    before = deepcopy(cfg)
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)
    err = capsys.readouterr().err

    assert cfg == before, "migration must not modify its input in place"
    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION
    for surface in SURFACES:
        lc = migrated["sites"][0]["properties"]["land_cover"][surface]
        assert not set(ANOHM_FIELDS) & set(lc)
        for name in ANOHM_FIELDS:
            assert f"dropped '{name}' (sites[0].properties.land_cover.{surface}:" in err
    assert "#2907" in err
    SUEWSConfig.from_dict(migrated)


def test_current_stamped_file_with_anohm_fields_is_refused() -> None:
    """No dev30 file ever carried them, so they are not schema drift."""
    cfg = _with_anohm_fields(CURRENT_SCHEMA_VERSION)
    with pytest.raises(ValueError, match=r"land_cover\.paved\.ch_anohm"):
        SUEWSConfig.from_dict(cfg)


def test_legacy_fused_spellings_are_dropped_too(capsys) -> None:
    cfg = _load_sample_raw()
    cfg["schema_version"] = "2026.6.dev29"
    paved = cfg["sites"][0]["properties"]["land_cover"]["paved"]
    paved["chanohm"] = {"value": 4.0}
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)

    assert "chanohm" not in migrated["sites"][0]["properties"]["land_cover"]["paved"]
    assert "dropped 'chanohm'" in capsys.readouterr().err


def test_dev29_target_keeps_the_fields() -> None:
    """Only the dev30 step removes them; a dev29 target keeps them."""
    cfg = _with_anohm_fields("2026.6.dev28")
    to_dev29 = SchemaMigrator().migrate(deepcopy(cfg), to_version="2026.6.dev29")
    paved = to_dev29["sites"][0]["properties"]["land_cover"]["paved"]
    assert paved["ch_anohm"] == {"value": 4.0}


def test_upgraded_config_selecting_anohm_is_warned_then_refused(caplog) -> None:
    cfg = _with_anohm_fields("2026.6.dev29")
    cfg["model"]["physics"]["storage_heat"] = {"value": "anohm"}

    with (
        caplog.at_level("WARNING", logger="SuPy"),
        pytest.raises(ValueError, match=r"storage_heat=3 \(AnOHM\) has been retired"),
    ):
        SUEWSConfig.from_dict(cfg)
    # The in-memory upgrade report (logged once) carries the advisory.
    assert "storage heat method 3 (AnOHM)" in caplog.text


def test_legacy_df_state_with_anohm_columns_still_loads(caplog) -> None:
    config = SUEWSConfig.from_dict(_load_sample_raw())
    df_state = config.to_df_state()
    for old in ANOHM_COLUMNS.values():
        assert old not in df_state.columns.get_level_values(0)
    legacy = df_state.copy()
    for old in ANOHM_COLUMNS.values():
        for idx in range(7):
            legacy[old, f"({idx},)"] = 1.0

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        rebuilt = SUEWSConfig.from_df_state(legacy)

    paved = rebuilt.sites[0].properties.land_cover.paved
    assert not hasattr(paved, "ch_anohm")
    warnings = [r.getMessage() for r in caplog.records if "AnOHM" in r.getMessage()]
    assert len(warnings) == 1
    for old in ANOHM_COLUMNS.values():
        assert old in warnings[0]
    assert "gh#2907" in warnings[0]


def test_legacy_table_with_anohm_columns_loads_without_them(tmp_path, caplog) -> None:
    table = tmp_path / "SUEWS_Water.txt"
    table.write_text(
        "1 2 3 4 5\n"
        "Code AlbedoMin AnOHM_Cp AnOHM_Kk AnOHM_Ch\n"
        "1000 0.08 10000 1.2 4\n"
        "-9 -9\n",
        encoding="utf-8",
    )

    load_SUEWS_table.cache_clear()
    with caplog.at_level(logging.WARNING, logger="SuPy"):
        loaded = load_SUEWS_table(table)

    assert list(loaded.columns) == ["AlbedoMin"]
    assert loaded.loc[1000, "AlbedoMin"] == pytest.approx(0.08)
    messages = [r.getMessage() for r in caplog.records if "AnOHM" in r.getMessage()]
    assert len(messages) == 1
    assert "SUEWS_Water.txt" in messages[0]
    assert "AnOHM_Cp, AnOHM_Kk, AnOHM_Ch" in messages[0]


# --- Counter-examples from a blind reviewer given only the issue text --------
#
# Ids C2..C13 follow the reviewer's list quoted in the pull request; C1, C7,
# C8, C11 and C14/C15 are covered above, in TestAnohmRejected
# (test_physics_options.py) and in test_checkpoint.py.

RETIRED = "storage_heat=3 (AnOHM) has been retired"


@pytest.mark.parametrize(
    "value",
    [{"value": "anohm"}, "AnOHM", {"value": "AnOHM"}, "S17", 3.0],
    ids=["refvalue-token", "mixed-case", "refvalue-mixed-case", "s17-upper", "float"],
)
def test_c2_other_spellings_of_method_3_are_refused(value) -> None:
    with pytest.raises(ValidationError, match=re.escape(RETIRED)):
        ModelPhysics(storage_heat=value)


@pytest.mark.parametrize("value", ["3", 30, 13, {"value": 33}])
def test_c2_c3_near_misses_fail_without_the_retirement_message(value) -> None:
    with pytest.raises(ValidationError) as exc:
        ModelPhysics(storage_heat=value)
    assert RETIRED not in str(exc.value)


def test_c5_estm_keeps_its_own_message() -> None:
    with pytest.raises(ValidationError) as exc:
        ModelPhysics(storage_heat=4)
    assert "ESTM" in str(exc.value)
    assert RETIRED not in str(exc.value)


def test_c6_release_2026_6_5_file_loses_its_anohm_fields(capsys) -> None:
    path = (
        Path(__file__).resolve().parents[1]
        / "fixtures"
        / "release_configs"
        / "2026.6.5.yml"
    )
    cfg = read_yaml(path.read_text(encoding="utf-8"))
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)

    err = capsys.readouterr().err
    for surface in SURFACES:
        lc = migrated["sites"][0]["properties"]["land_cover"][surface]
        assert not set(ANOHM_FIELDS) & set(lc)
    assert err.count("#2907") >= len(SURFACES) * len(ANOHM_FIELDS)
    SUEWSConfig.from_dict(migrated)


def test_c9_partial_null_and_bare_fields_are_dropped(capsys) -> None:
    cfg = _load_sample_raw()
    cfg["schema_version"] = "2026.6.dev29"
    land_cover = cfg["sites"][0]["properties"]["land_cover"]
    land_cover["bldgs"]["ch_anohm"] = {"value": None}
    land_cover["water"]["rho_cp_anohm"] = 2.0e6
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)

    err = capsys.readouterr().err
    migrated_lc = migrated["sites"][0]["properties"]["land_cover"]
    assert "ch_anohm" not in migrated_lc["bldgs"]
    assert "rho_cp_anohm" not in migrated_lc["water"]
    assert "dropped 'ch_anohm' (sites[0].properties.land_cover.bldgs:" in err
    assert "dropped 'rho_cp_anohm' (sites[0].properties.land_cover.water:" in err
    SUEWSConfig.from_dict(migrated)


def test_c10_multi_site_file_only_touches_the_site_with_fields(capsys) -> None:
    cfg = _load_sample_raw()
    cfg["schema_version"] = "2026.6.dev29"
    second = deepcopy(cfg["sites"][0])
    second["gridiv"] = 2
    second["name"] = "second"
    second["properties"]["land_cover"]["evetr"].update({
        "ch_anohm": {"value": 4.0},
        "rho_cp_anohm": {"value": 1.0e6},
        "k_anohm": {"value": 1.0},
    })
    cfg["sites"].append(second)
    clean_before = deepcopy(cfg["sites"][0])
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)

    err = capsys.readouterr().err
    assert migrated["sites"][0] == clean_before
    assert not set(ANOHM_FIELDS) & set(
        migrated["sites"][1]["properties"]["land_cover"]["evetr"]
    )
    for name in ANOHM_FIELDS:
        assert f"dropped '{name}' (sites[1].properties.land_cover.evetr:" in err
    SUEWSConfig.from_dict(migrated)


def test_c12_legacy_df_state_selecting_method_3_is_still_refused() -> None:
    config = SUEWSConfig.from_dict(_load_sample_raw())
    legacy = config.to_df_state().copy()
    for old in ANOHM_COLUMNS.values():
        for idx in range(7):
            legacy[old, f"({idx},)"] = 1.0
    legacy["storageheatmethod", "0"] = 3

    with pytest.raises(ValueError, match=re.escape(RETIRED)):
        SUEWSConfig.from_df_state(legacy)


def test_c13_legacy_table_without_anohm_columns_gives_no_warning(
    tmp_path, caplog
) -> None:
    table = tmp_path / "SUEWS_Water.txt"
    table.write_text(
        "1 2\nCode AlbedoMin\n1000 0.08\n-9 -9\n",
        encoding="utf-8",
    )

    load_SUEWS_table.cache_clear()
    with caplog.at_level(logging.WARNING, logger="SuPy"):
        loaded = load_SUEWS_table(table)

    assert list(loaded.columns) == ["AlbedoMin"]
    assert not [r for r in caplog.records if "AnOHM" in r.getMessage()]


def test_suews_convert_of_legacy_df_state_warns_about_anohm_columns(caplog) -> None:
    """The converter drops extra columns before ``from_df_state`` sees them."""
    path = (
        Path(__file__).resolve().parents[1]
        / "fixtures"
        / "legacy_format"
        / "old_df_state.csv"
    )
    legacy = load_df_state_file(path)
    assert set(ANOHM_COLUMNS.values()) <= set(legacy.columns.get_level_values(0))

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        converted = convert_df_state_format(legacy)

    assert not set(ANOHM_COLUMNS.values()) & set(converted.columns.get_level_values(0))
    messages = [r.getMessage() for r in caplog.records if "AnOHM" in r.getMessage()]
    assert len(messages) == 1
    assert "gh#2907" in messages[0]


# -- The rule's own examples, run as ``supy.validate_config`` does by default -
#
# The specification on gh#2907 gives its examples with no settings beside
# them, so they run with validate_config's defaults, passed explicitly here
# (validation-rules.md, "What an example states"). The check has no catalogue
# entry, so its findings are told apart by path and message.

_VALIDATE_DEFAULTS = {"mode": "public", "forcing": "off", "science_fixes": "suggest"}


def _validate_with_storage_heat(value, **physics):
    data = deepcopy(_load_sample_raw())
    data["model"]["physics"]["storage_heat"] = value
    data["model"]["physics"].update(physics)
    return validate_config(data, **_VALIDATE_DEFAULTS)


def _retirement_findings(report):
    return [f for f in report.findings if RETIRED in str(f.get("message", ""))]


@pytest.mark.parametrize(
    "value",
    [{"value": 3}, "anohm", "S17", {"value": "anohm"}, {"value": "s17"}],
    ids=["refvalue-3", "token", "s17-upper", "refvalue-token", "refvalue-s17"],
)
def test_rule_example_method_3_must_fail(value) -> None:
    report = _validate_with_storage_heat(value)
    findings = _retirement_findings(report)
    assert findings, "no retirement finding"
    for finding in findings:
        assert finding["severity"] == "ERROR"
        assert (
            "model.physics.storage_heat"
            in f"{finding.get('yaml_path')} {finding['message']}"
        )
        for text in ("AnOHM", "retired", "ohm", "ehc", "dyohm"):
            assert text in finding["message"]


def test_rule_example_method_1_must_pass() -> None:
    # Verbatim example: only storage_heat is set. The rule's own findings are
    # asserted, not the report's overall verdict (validation-rules.md).
    report = _validate_with_storage_heat({"value": 1})
    assert _retirement_findings(report) == []


def test_legacy_df_state_with_extra_index_level_warns_once(caplog) -> None:
    df_state = SUEWSConfig.from_dict(_load_sample_raw()).to_df_state()
    legacy = df_state.copy()
    for old in ANOHM_COLUMNS.values():
        for idx in range(7):
            legacy[old, f"({idx},)"] = 1.0
    legacy.index = pd.MultiIndex.from_tuples(
        [(grid, None) for grid in legacy.index], names=["grid", None]
    )

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        SUEWSSimulation._reconstruct_config_from_state(legacy)

    warnings = [r.getMessage() for r in caplog.records if "AnOHM" in r.getMessage()]
    assert len(warnings) == 1
