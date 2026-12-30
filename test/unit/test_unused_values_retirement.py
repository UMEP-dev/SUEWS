"""Removal of the fields that no calculation used (gh#3556).

Schema ``2026.6.dev38`` drops 24 fields. Older files lose them on upgrade with a
log line that names the place, a file labelled current that still has one is
refused, fields of the same name stay on the surfaces that use them, and the
state table keeps its layout with a fixed value at the freed positions.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
from pathlib import Path
from typing import Any

import pandas as pd
import pytest
import yaml

from supy.data_model import SUEWSConfig
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, SchemaMigrator
from supy.util.converter.table.table_writer import FREED_POSITIONS

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-MIGRATE"),
]

SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
VEGETATED = ("evetr", "dectr", "grass")
SNOW_STATE = ("snowfrac", "snowpack", "icefrac", "snowwater", "snowdens")
COVER = "sites.0.properties.land_cover"
STATES = "sites.0.initial_states"

#: Address of each removed field -> a value an older file could give.
REMOVED: dict[str, Any] = {
    **{f"{STATES}.walls.0.{name}": 0.25 for name in SNOW_STATE},
    **{
        f"{COVER}.{surface}.ohm_threshold_wet_dry": {"value": 0.7}
        for surface in ("paved", "bldgs", "water")
    },
    "sites.0.properties.snow.ohm_threshold_summer_winter": {"value": 7.0},
    "sites.0.properties.snow.ohm_threshold_wet_dry": 0.7,
    f"{COVER}.water.snowpack_limit": {"value": 50.0, "ref": {"desc": "local"}},
    f"{COVER}.water.irrigation_fraction": 0.5,
    f"{COVER}.water.storage_drain_params.drain_eq": {"value": 2},
    **{
        f"{COVER}.{surface}.storage_drain_params.store_min": {"value": 0.3}
        for surface in SURFACES
    },
    **{f"{COVER}.{surface}.lai.lai_type": {"value": 1} for surface in VEGETATED},
    "model.control.diag_qs": 1,
}

#: Fields of the same name that a calculation does use.
KEPT = (
    *(f"{STATES}.roofs.0.{name}" for name in SNOW_STATE),
    *(f"{STATES}.{surface}.snowpack" for surface in SURFACES),
    *(f"{COVER}.{surface}.ohm_threshold_wet_dry" for surface in (*VEGETATED, "bsoil")),
    *(f"{COVER}.{surface}.ohm_threshold_summer_winter" for surface in SURFACES),
    *(f"{COVER}.{surface}.snowpack_limit" for surface in SURFACES[:-1]),
    *(f"{COVER}.{surface}.irrigation_fraction" for surface in SURFACES[:-1]),
    *(f"{COVER}.{surface}.storage_drain_params.drain_eq" for surface in SURFACES[:-1]),
    *(f"{COVER}.{surface}.storage_drain_params.store_max" for surface in SURFACES),
    *(f"{COVER}.{surface}.storage_drain_params.store_cap" for surface in SURFACES),
)

#: Position of each freed value in the state table, which never held snow on walls.
FREED_COLUMNS = (
    *(("ohm_threshwd", f"({index},)") for index in (0, 1, 6, 7)),
    ("ohm_threshsw", "(7,)"),
    ("snowpacklimit", "(6,)"),
    ("irrfracwater", "0"),
    ("storedrainprm", "(1, 6)"),
    *(("storedrainprm", f"(0, {index})") for index in range(7)),
    *(("laitype", f"({index},)") for index in range(3)),
)


def _parent(data: dict, path: str) -> tuple[Any, str]:
    *steps, last = path.split(".")
    node = data
    for step in steps:
        node = node[int(step)] if step.isdigit() else node[step]
    return node, last


def _has(data: dict, path: str) -> bool:
    node, last = _parent(data, path)
    return last in node


def _sample(schema_version: str = CURRENT_SCHEMA_VERSION, **edits) -> dict:
    text = files("supy").joinpath("sample_data", "sample_config.yml")
    data = yaml.safe_load(text.read_text(encoding="utf-8"))
    data["schema_version"] = schema_version
    for name, value in edits.items():
        node, last = _parent(data, name)
        node[last] = value
    return data


def _full(schema_version: str) -> dict:
    """Return the sample with the removed fields and those of the same name."""
    data = SUEWSConfig.from_dict(_sample()).model_dump(mode="json")
    data["schema_version"] = schema_version
    for path, value in REMOVED.items():
        node, last = _parent(data, path)
        node[last] = deepcopy(value)
    return data


def test_the_sample_configuration_has_none_of_the_fields() -> None:
    assert len(REMOVED) == 24
    data = SUEWSConfig.from_dict(_sample()).model_dump(mode="json")
    assert [path for path in REMOVED if _has(data, path)] == []
    assert [path for path in KEPT if not _has(data, path)] == []


def test_upgrade_drops_each_field_and_names_its_place(capsys) -> None:
    old = _full("2026.6.dev37")
    before = deepcopy(old)
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(old, to_version=CURRENT_SCHEMA_VERSION)
    lines = [line for line in capsys.readouterr().err.splitlines() if "dropped" in line]

    assert old == before
    assert [path for path in REMOVED if _has(migrated, path)] == []
    for path in KEPT:
        node, last = _parent(before, path)
        assert _parent(migrated, path)[0][last] == node[last], path
    assert len(lines) == len(REMOVED)
    for path in REMOVED:
        place, _, name = path.rpartition(".")
        place = place.removeprefix("sites.0.").replace("walls.0", "walls")
        assert any(
            f"'{name}'" in line and place.rsplit(".", 1)[-1] in line for line in lines
        ), path
    SUEWSConfig.from_dict(migrated)


def test_dev37_target_keeps_the_fields() -> None:
    migrated = SchemaMigrator().migrate(
        _full("2026.6.dev36"), to_version="2026.6.dev37"
    )
    assert [path for path in REMOVED if not _has(migrated, path)] == []


def test_the_last_release_file_upgrades_and_loads() -> None:
    path = Path(__file__).parents[1] / "fixtures/release_configs/2026.6.5.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    assert _has(data, f"{COVER}.paved.storage_drain_params.store_min")
    assert _has(data, f"{COVER}.grass.lai.lai_type")

    migrated = SchemaMigrator().migrate(data, to_version=CURRENT_SCHEMA_VERSION)

    assert [path for path in REMOVED if _has(migrated, path)] == []
    SUEWSConfig.from_dict(migrated)


@pytest.mark.parametrize("path", REMOVED)
def test_a_current_file_with_a_removed_field_is_refused(path) -> None:
    data = _sample()
    node, last = _parent(data, path)
    node[last] = REMOVED[path]
    with pytest.raises(ValueError, match=last):
        SUEWSConfig.from_dict(data)


def test_the_writer_of_old_tables_leaves_exactly_the_freed_positions() -> None:
    """A fixed value of the state table must not replace the cell of an old table."""
    assert FREED_POSITIONS == set(FREED_COLUMNS)


def test_the_state_table_keeps_its_layout_and_ignores_the_freed_positions() -> None:
    """A state saved before the removal still loads, with any value there."""
    state = SUEWSConfig.from_dict(_sample()).to_df_state()
    old = state.copy()
    for column in FREED_COLUMNS:
        assert column in state.columns, column
        old[column] = 0.123

    restored = SUEWSConfig.from_df_state(old).to_df_state()

    pd.testing.assert_frame_equal(restored, state, check_dtype=False, check_like=True)
