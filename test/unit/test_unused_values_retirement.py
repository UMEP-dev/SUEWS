"""Removal of the fields that no calculation used (gh#3556).

Schema ``2026.6.dev38`` drops 24 values, ``2026.6.dev39`` another 17
(gh#3561) and ``2026.6.dev40`` the five of snow on roofs (gh#3572).
Older files lose them on upgrade with a log line that names the place, a file
labelled current that still has one is refused, fields of the same name stay on
the surfaces that use them, and the state table keeps its layout with a fixed
value at the freed positions.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
from pathlib import Path
from typing import Any

import pandas as pd
import pytest
from quick_yaml import read_yaml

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

#: Address of each field that dev38 removed -> a value an older file could give.
REMOVED_DEV38: dict[str, Any] = {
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

#: The same for dev39; each of the three OHM sets of snow holds three fields.
REMOVED_DEV39: dict[str, Any] = {
    **{
        f"sites.0.properties.snow.ohm_coef.{season}": {
            "a1": {"value": 0.9},
            "a2": 0.8,
            "a3": {"value": -50.0, "ref": {"desc": "local"}},
        }
        for season in ("summer_dry", "summer_wet", "winter_dry")
    },
    **{
        f"{COVER}.water.storage_drain_params.{name}": {"value": 3.0}
        for name in ("drain_coef_1", "drain_coef_2")
    },
    **{f"{COVER}.{surface}.lai.gdd_full": {"value": 300} for surface in VEGETATED},
    **{f"{COVER}.{surface}.lai.sdd_full": -450.0 for surface in VEGETATED},
}

#: The same for dev40.
REMOVED_DEV40: dict[str, Any] = {
    f"{STATES}.roofs.0.{name}": {"value": 0.25} for name in SNOW_STATE
}
REMOVED = REMOVED_DEV38 | REMOVED_DEV39 | REMOVED_DEV40

#: Fields of the same name that a calculation does use.
KEPT = (
    *(f"{STATES}.{surface}.{name}" for surface in SURFACES for name in SNOW_STATE),
    *(f"{COVER}.{surface}.ohm_threshold_wet_dry" for surface in (*VEGETATED, "bsoil")),
    *(f"{COVER}.{surface}.ohm_threshold_summer_winter" for surface in SURFACES),
    *(f"{COVER}.{surface}.snowpack_limit" for surface in SURFACES[:-1]),
    *(f"{COVER}.{surface}.irrigation_fraction" for surface in SURFACES[:-1]),
    *(
        f"{COVER}.{surface}.storage_drain_params.{name}"
        for surface in SURFACES[:-1]
        for name in ("drain_eq", "drain_coef_1", "drain_coef_2")
    ),
    *(
        f"{COVER}.{surface}.ohm_coef.{season}"
        for surface in SURFACES
        for season in ("summer_dry", "summer_wet", "winter_dry", "winter_wet")
    ),
    "sites.0.properties.snow.ohm_coef.winter_wet",
    *(f"{COVER}.{surface}.lai.gdd_base" for surface in VEGETATED),
    *(f"{COVER}.{surface}.lai.sdd_base" for surface in VEGETATED),
    *(f"{COVER}.{surface}.storage_drain_params.store_max" for surface in SURFACES),
    *(f"{COVER}.{surface}.storage_drain_params.store_cap" for surface in SURFACES),
)

#: Position of each freed value in the state table, which never held snow on roofs
#: or walls.
FREED_COLUMNS = (
    *(("ohm_threshwd", f"({index},)") for index in (0, 1, 6, 7)),
    ("ohm_threshsw", "(7,)"),
    ("snowpacklimit", "(6,)"),
    ("irrfracwater", "0"),
    ("storedrainprm", "(1, 6)"),
    *(("storedrainprm", f"(0, {index})") for index in range(7)),
    *(
        (name, f"({index},)")
        for name in ("laitype", "gddfull", "sddfull")
        for index in range(3)
    ),
    ("storedrainprm", "(2, 6)"),
    ("storedrainprm", "(3, 6)"),
    *(("ohm_coef", f"(7, {row}, {term})") for row in (0, 1, 3) for term in range(3)),
)


def _parent(data: dict, path: str) -> tuple[Any, str]:
    *steps, last = path.split(".")
    node = data
    for step in steps:
        node = node[int(step)] if step.isdigit() else node[step]
    return node, last


def _has(data: dict, path: str) -> bool:
    try:
        node, last = _parent(data, path)
    except KeyError:
        return False
    return last in node


def _sample(schema_version: str = CURRENT_SCHEMA_VERSION, **edits) -> dict:
    text = files("supy").joinpath("sample_data", "sample_config.yml")
    data = read_yaml(text.read_text(encoding="utf-8"))
    data["schema_version"] = schema_version
    for name, value in edits.items():
        node, last = _parent(data, name)
        node[last] = value
    return data


def _full(schema_version: str, removed: dict[str, Any] = REMOVED) -> dict:
    """Return the sample with the *removed* fields and those of the same name."""
    data = SUEWSConfig.from_dict(_sample()).model_dump(mode="json")
    data["schema_version"] = schema_version
    for path, value in removed.items():
        node, last = _parent(data, path)
        node[last] = deepcopy(value)
    return data


def test_the_sample_configuration_has_none_of_the_fields() -> None:
    assert len(REMOVED_DEV38) == 24
    assert len(REMOVED_DEV39) == 3 + 2 + 6
    assert len(REMOVED_DEV40) == 5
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
        place = place.removeprefix("sites.0.").removesuffix(".0")
        assert any(
            f"'{name}'" in line and place.rsplit(".", 1)[-1] in line for line in lines
        ), path
    SUEWSConfig.from_dict(migrated)


@pytest.mark.parametrize(
    ("target", "dropped"),
    [
        ("2026.6.dev37", {}),
        ("2026.6.dev38", REMOVED_DEV38),
        ("2026.6.dev39", REMOVED_DEV38 | REMOVED_DEV39),
    ],
)
def test_an_older_target_keeps_the_fields_it_still_had(target, dropped) -> None:
    migrated = SchemaMigrator().migrate(_full("2026.6.dev36"), to_version=target)
    assert [path for path in REMOVED if not _has(migrated, path)] == [*dropped]


@pytest.mark.parametrize(
    ("version", "held"),
    [
        ("2026.6.dev38", REMOVED_DEV39 | REMOVED_DEV40),
        ("2026.6.dev39", REMOVED_DEV40),
    ],
)
def test_a_file_loses_what_later_versions_removed(version, held) -> None:
    migrated = SchemaMigrator().migrate(
        _full(version, held), to_version=CURRENT_SCHEMA_VERSION
    )
    assert [path for path in REMOVED if _has(migrated, path)] == []
    SUEWSConfig.from_dict(migrated)


def test_a_dev38_file_with_a_field_that_dev38_removed_is_refused() -> None:
    """No file of that version ever carried one, so it is a mistake."""
    path = "model.control.diag_qs"
    with pytest.raises(ValueError, match="diag_qs"):
        SchemaMigrator().migrate(
            _full("2026.6.dev38", {path: 1}), to_version=CURRENT_SCHEMA_VERSION
        )


def test_the_last_release_file_upgrades_and_loads() -> None:
    path = Path(__file__).parents[1] / "fixtures/release_configs/2026.6.5.yml"
    data = read_yaml(path.read_text(encoding="utf-8"))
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
        # The final state of a run carries these positions on, so no gap here.
        assert pd.notna(state[column]).all(), column
        old[column] = 0.123

    restored = SUEWSConfig.from_df_state(old).to_df_state()

    pd.testing.assert_frame_equal(restored, state, check_dtype=False, check_like=True)
