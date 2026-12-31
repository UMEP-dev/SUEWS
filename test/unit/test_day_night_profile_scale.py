"""The day and night profiles of population and human activity.

The anthropogenic emissions kernel reads ``popprof_24hr`` and
``profile_human_activity_24hr`` as they are, on a scale from 1.0 (night) to 2.0
(day). The limits of a configuration file have a row in
``test_validator_rule_limits.py``. Here are the defaults, what the model takes, and
what becomes of these profiles in older files, state tables and legacy tables.
"""

from __future__ import annotations

import json
from math import inf, isnan, nan
from pathlib import Path
import re
import shutil
from typing import Any

from click.testing import CliRunner
from edited_sample import place, sample_with
from jsonschema import Draft202012Validator
import numpy as np
import pandas as pd
from pydantic import ValidationError
import pytest
import yaml

from supy._check import check_state  # ruff: ignore[import-private-name]
from supy._load import (  # ruff: ignore[import-private-name]
    load_InitialCond_grid_df,
)
from supy._run_rust import config_to_engine_yaml  # ruff: ignore[import-private-name]
from supy.cmd.schema_cli import cli
from supy.cmd.suews_cli import cli as suews
from supy.data_model import SUEWSConfig
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, SchemaMigrator
from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.core.human_activity import AnthropogenicHeat, CO2Params
from supy.util.converter.table import convert_table
from supy.util.converter.table.profile_manager import ProfileManager
import supy.util.converter.table.reverse as backward
from supy.util.converter.yaml_upgrade import (
    SoilMigrationContext,
    YamlUpgradeError,
    upgrade_yaml,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.core,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-MIGRATE", "C-EMIT"),
]

EMISSIONS = "sites[0].properties.anthropogenic_emissions"
POPULATION = f"{EMISSIONS}.heat.popprof_24hr"
ACTIVITY = f"{EMISSIONS}.co2.profile_human_activity_24hr"
HEAT = f"{EMISSIONS}.heat.ahprof_24hr"
# The two profiles as columns of a state table.
COLUMNS = ("popprof_24hr", "humactivity_24hr")

OLD, NEW = "2026.6.dev23", "2026.6.dev24"  # The scale is checked since the second.
OFF_SCALE = r"\[1\.0, 2\.0\]"


def _hours(values: list[Any]) -> dict[str, Any]:
    """Return the values of one day, by the hour."""
    assert len(values) == 24
    return {str(hour): value for hour, value in enumerate(values, 1)}


# Profiles of the legacy tables, by their code there. 661 and 662 are for the heat
# of energy use in London; older samples had them in place of the others.
CODE = {
    code: _hours([float(value) for value in values.split()])
    for code, values in {
        "801": "1 1 1 1 1 1.5 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 1.5 1 1",
        "802": "1 1 1 1 1 1 1 1 1.5 2 2 2 2 2 2 2 2 2 2 2 2 2 1.5 1",
        "55663": "1 1 1 1 1 1 1 1.5 2 2 2 2 2 2 2 2 2 2 2 2 2 2 1.5 1",
        "55664": "1 1 1 1 1 1 1 1 1.5 2 2 2 2 2 2 2 2 2 2 2 2 2 1.5 1",
        "661": "0.57 0.45 0.43 0.4 0.4 0.45 0.71 1.2 1.44 1.29 1.28 1.31 "
        "1.3 1.32 1.35 1.44 1.51 1.41 1.14 0.99 0.86 0.85 0.8 0.7",
        "662": "0.65 0.49 0.46 0.47 0.47 0.53 0.7 1.13 1.37 1.37 1.3 1.37 "
        "1.33 1.3 1.27 1.36 1.44 1.3 1.1 0.98 0.84 0.9 0.87 0.74",
    }.items()
}


def _profile(working_day: Any, holiday: Any = None) -> dict[str, dict[str, Any]]:
    """Return a profile of two days, each given by its hours or by one value."""
    days = (working_day, working_day if holiday is None else holiday)
    return {
        name: dict(day) if isinstance(day, dict) else _hours([day] * 24)
        for name, day in zip(("working_day", "holiday"), days, strict=True)
    }


def _get(config: dict[str, Any], path: str) -> Any:
    block, key = place(config, path)
    return block[key]


# ---------------------------------------------------------------------------
# The model
# ---------------------------------------------------------------------------


def test_a_profile_that_is_left_out_is_missing() -> None:
    """No hours are assumed; a run without the heat of people does without them."""
    heat, co2 = AnthropogenicHeat(), CO2Params()
    assert heat.popprof_24hr is co2.profile_human_activity_24hr is None
    assert heat.ahprof_24hr is co2.profile_traffic_24hr is None

    without = {POPULATION: ..., ACTIVITY: ...}
    config = SUEWSConfig.from_dict(sample_with(without))
    emitted = yaml.safe_load(config_to_engine_yaml(config, for_file_output=False))
    for path in (POPULATION, ACTIVITY):
        block, key = place(emitted, path)
        assert block.get(key) is None

    detailed = {"heat": "J11", "co2": {"anthropogenic": "detailed"}}
    with pytest.raises(ValueError, match=r"(?s)popprof_24hr.*human_activity_24hr"):
        SUEWSConfig.from_dict(
            sample_with({"model.physics.emissions": detailed, **without})
        )


def test_the_sample_has_the_profiles_of_the_legacy_tables() -> None:
    sample = sample_with({})
    assert sample["schema_version"] == CURRENT_SCHEMA_VERSION
    for path, working_day, holiday in (
        (POPULATION, "801", "802"),
        (ACTIVITY, "55663", "55664"),
    ):
        profile = _get(sample, path)
        assert profile["working_day"] == CODE[working_day]
        assert profile["holiday"] == CODE[holiday]


@pytest.mark.parametrize(
    ("model", "field"),
    [
        (AnthropogenicHeat, "popprof_24hr"),
        (CO2Params, "profile_human_activity_24hr"),
    ],
)
def test_the_model_takes_values_from_night_to_day(model: type, field: str) -> None:
    profile = _profile(1.0, _hours([1.0, 1.5, 2.0] * 8))
    made = getattr(model(**{field: profile}), field)
    assert {"working_day": made.working_day, "holiday": made.holiday} == profile
    for value in (1 / 24, 0.9999, 0.0, -1.0, 2.0001, 2.5, nan, inf):
        profile["holiday"]["12"] = value
        with pytest.raises(ValidationError, match=rf"(?s){field}.*{OFF_SCALE}"):
            model(**{field: profile})
    for value in (True, False):
        profile["holiday"]["12"] = value
        with pytest.raises(ValidationError, match="not bool"):
            model(**{field: profile})


def test_a_value_that_is_set_later_is_checked_too() -> None:
    detailed = {"heat": "J11", "co2": {"anthropogenic": "detailed"}}
    config = SUEWSConfig.from_dict(sample_with({"model.physics.emissions": detailed}))
    emissions = config.sites[0].properties.anthropogenic_emissions
    population = emissions.heat.popprof_24hr.working_day
    activity = emissions.co2.profile_human_activity_24hr.holiday
    population["8"], activity["12"] = np.float32(1.5), np.int64(2)
    state = config.to_df_state()
    assert state["popprof_24hr", "(7, 0)"].tolist() == [1.5]
    assert state["humactivity_24hr", "(11, 1)"].tolist() == [2.0]
    for day, hour, name in (
        (population, "8", "popprof_24hr"),
        (activity, "12", "profile_human_activity_24hr"),
    ):
        good = day[hour]
        for value in (np.float32(0.5), 2.2, True, np.bool_(True)):
            day[hour] = value
            with pytest.raises(ValueError, match=rf"{name}.*{OFF_SCALE}"):
                config.to_df_state()
        day[hour] = good


# ---------------------------------------------------------------------------
# Older files
# ---------------------------------------------------------------------------


DAYS = (
    "heat.popprof_24hr.working_day",
    "heat.popprof_24hr.holiday",
    "co2.profile_human_activity_24hr.working_day",
    "co2.profile_human_activity_24hr.holiday",
)


def _replaced(working_day: str, holiday: str) -> tuple[Any, Any, list[str]]:
    """Return the row for two profiles of the old sample: the day picks the new one."""
    old, new = (working_day, holiday) * 2, ("801", "802", "55663", "55664")
    return (
        _profile(CODE[working_day], CODE[holiday]),
        (
            _profile(CODE["801"], CODE["802"]),
            _profile(CODE["55663"], CODE["55664"]),
        ),
        [
            f"({before}) in anthropogenic_emissions.{day} "
            f"with canonical [1.0, 2.0] legacy profile {after} "
            for before, day, after in zip(old, DAYS, new, strict=True)
        ],
    )


# What an older file holds as each profile -> what the upgrade makes of the
# population profile and of the activity profile, and what it says about it.
UPGRADED = {
    "on the scale": (
        _profile(1.5, 1.25),
        (_profile(1.5, 1.25), _profile(1.5, 1.25)),
        [],
    ),
    "written as text": (
        _profile("1.5", "1.25"),
        (_profile("1.5", "1.25"), _profile("1.5", "1.25")),
        [],
    ),
    "the old default": (
        _profile(1 / 24),
        (_profile(1.0), _profile(1.0)),
        [
            f"upgraded anthropogenic_emissions.{day} "
            "from legacy uniform 1/24 default to uniform 1.0"
            for day in DAYS
        ],
    ),
    "the profiles of the old sample": _replaced("661", "662"),
    "the same two on the other days": _replaced("662", "661"),
}


def _older(profile: object, version: str = OLD) -> dict[str, Any]:
    """Return an older file of two sites that holds one profile, as one object, six times."""
    raw = sample_with({"schema_version": version})
    for path in (HEAT, POPULATION, ACTIVITY):
        block, key = place(raw, path)
        block[key] = profile
    raw["sites"].append({**raw["sites"][0], "name": "two", "gridiv": 2})
    return raw


@pytest.mark.parametrize(
    ("profile", "upgraded", "said"), UPGRADED.values(), ids=UPGRADED
)
def test_an_older_profile_is_brought_onto_the_scale(
    capsys: pytest.CaptureFixture[str],
    profile: dict[str, Any],
    upgraded: tuple[dict[str, Any], dict[str, Any]],
    said: list[str],
) -> None:
    """Each by itself, and the heat profile beside them stays as it is."""
    before = _profile(**profile)
    migrator = SchemaMigrator()
    kept = migrator.migrate(_older(profile), to_version=OLD)
    assert [_get(kept, path) for path in (HEAT, POPULATION, ACTIVITY)] == [before] * 3
    capsys.readouterr()

    raised = migrator.migrate(_older(profile), to_version=NEW)
    printed = [line for line in capsys.readouterr().err.splitlines() if "_24hr" in line]
    sites = ("sites[0]", "sites[1]")
    for site in sites:
        heat, *others = (
            _get(raised, path.replace("sites[0]", site))
            for path in (HEAT, POPULATION, ACTIVITY)
        )
        assert heat == before
        assert tuple(others) == upgraded
    expected = [(site, text) for site in sites for text in said]
    assert len(printed) == len(expected)
    for (site, text), line in zip(expected, printed, strict=True):
        assert site in line
        assert text in line
    SUEWSConfig.from_dict(raised)

    assert migrator.migrate(raised, to_version=NEW) == raised
    assert "_24hr" not in capsys.readouterr().err


@pytest.mark.parametrize(
    ("change", "message"),
    [
        ({"4": 0.5}, rf"contains .*{OFF_SCALE} transition scale \(4=0\.5\)"),
        ({"4": 2.5}, rf"contains .*{OFF_SCALE} transition scale \(4=2\.5\)"),
        ({"4": nan}, rf"contains .*{OFF_SCALE} transition scale \(4=nan\)"),
        (_hours([0.5] * 24), r"\(1=0\.5, .*, 6=0\.5, \.\.\. \(24 total\)\)"),
        ({"01": 0.5}, "has invalid or colliding hour keys: .*01"),
    ],
    ids=["too low", "too high", "no number", "a whole day", "an hour given twice"],
)
@pytest.mark.parametrize("day", [DAYS[0], DAYS[-1]])
def test_an_older_profile_of_the_user_is_not_changed_but_refused(
    day: str, change: dict[str, float], message: str
) -> None:
    raw = sample_with({"schema_version": OLD})
    _get(raw, f"{EMISSIONS}.{day}").update(change)
    named = rf"sites\[0\].*: anthropogenic_emissions\.{re.escape(day)} .*"
    with pytest.raises(YamlUpgradeError, match=named + message):
        SchemaMigrator().migrate(raw, to_version=NEW)


def test_the_commands_check_the_scale_too(tmp_path: Path) -> None:
    """``upgrade_yaml`` writes a file that loads; ``suews schema migrate`` refuses."""
    old, new = tmp_path / "old.yml", tmp_path / "new.yml"
    profile = _profile(CODE["661"], CODE["662"])
    old.write_text(yaml.safe_dump(_older(profile)), encoding="utf-8")
    upgrade_yaml(old, new)
    heat = SUEWSConfig.from_yaml(new).sites[0].properties.anthropogenic_emissions.heat
    assert heat.popprof_24hr.working_day == CODE["801"]

    # This one has the current version already, so no step of the upgrade applies.
    raw = sample_with({f"{POPULATION}.working_day.1": 0.5})
    old.write_text(yaml.safe_dump(raw), encoding="utf-8")
    options = ["--target-version", CURRENT_SCHEMA_VERSION, "--dry-run"]
    result = CliRunner().invoke(cli, ["--quiet", "migrate", str(old), *options])
    assert result.exit_code != 0
    assert "outside the kernel's [1.0, 2.0]" in result.output


@pytest.mark.parametrize("command", ["convert", "migrate"])
@pytest.mark.parametrize(
    "case", ["on the scale", "the old default", "the profiles of the old sample"]
)
def test_json_reports_each_hourly_profile_rewrite(
    cli_runner: CliRunner, tmp_path: Path, command: str, case: str
) -> None:
    """Even unused profiles change in the saved YAML when emissions are observed."""
    profile, upgraded, said = UPGRADED[case]
    raw = sample_with(
        {"model.physics.emissions": "observed", POPULATION: profile, ACTIVITY: profile}
    )
    source = tmp_path / "site.yml"
    source.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")
    before = source.read_bytes()
    output = source.with_suffix(".migrated.yml")
    args = (
        ["convert", "-i", str(source), "-o", str(output)]
        if command == "convert"
        else ["schema", "migrate", str(source)]
    )
    result = cli_runner.invoke(suews, [*args, "--format", "json"])
    assert result.exit_code == 0, result.output
    report = json.loads(result.stdout)
    assert report["status"] == ("warning" if said else "success")
    assert source.read_bytes() == before
    if not said:
        assert report["warnings"] == []
        return

    saved = yaml.safe_load(output.read_text(encoding="utf-8"))
    assert (_get(saved, POPULATION), _get(saved, ACTIVITY)) == upgraded
    text = cli_runner.invoke(suews, args)
    assert text.exit_code == 0, text.output
    stderr_count = 1 if command == "migrate" else 0
    for notice, expected in zip(report["warnings"], said, strict=True):
        assert "sites[0]" in notice and expected in notice
        assert "night" in notice and "[1.0, 2.0]" in notice
        assert text.stderr.splitlines().count(notice) == 1
        assert result.stderr.splitlines().count(notice) == stderr_count


def test_mixed_batch_only_reports_profiles_written(
    cli_runner: CliRunner, tmp_path: Path
) -> None:
    """Two identical sites need distinct paths. The middle file fails after a rewrite."""
    first, bad, last = [tmp_path / folder / "site.yml" for folder in ("a", "bad", "b")]
    for source in (first, bad, last):
        source.parent.mkdir()
        raw = sample_with({f"{POPULATION}.working_day": _hours([1 / 24] * 24)})
        if source == bad:
            _get(raw, ACTIVITY)["holiday"]["1"] = 0.5
        source.write_text(yaml.safe_dump(raw), encoding="utf-8")

    args = ["schema", "migrate", "--format", "json", str(first), str(bad), str(last)]
    result = cli_runner.invoke(suews, args)
    report = json.loads(result.stdout)
    assert (result.exit_code, report["status"]) == (1, "error")
    [error] = report["errors"]
    assert error["source_path"] == str(bad) and DAYS[-1] in error["message"]
    assert not bad.with_suffix(".migrated.yml").exists()
    for source, notice in zip((first, last), report["warnings"], strict=True):
        assert source.with_suffix(".migrated.yml").is_file()
        assert notice.startswith(f"{source}: ") and DAYS[0] in notice


def test_refused_overwrite_reports_no_profile_change(
    cli_runner: CliRunner, tmp_path: Path
) -> None:
    """The single-file overwrite check comes after migration in memory."""
    source = tmp_path / "site.yml"
    raw = sample_with({f"{POPULATION}.working_day": _hours([1 / 24] * 24)})
    source.write_text(yaml.safe_dump(raw), encoding="utf-8")
    before = source.read_bytes()
    args = ["schema", "migrate", str(source), "-o", str(tmp_path), "--format", "json"]
    result = cli_runner.invoke(suews, args)
    report = json.loads(result.stdout)
    assert (result.exit_code, report["status"], report["warnings"]) == (1, "error", [])
    assert "overwrite" in report["errors"][0]["message"]
    assert source.read_bytes() == before


@pytest.mark.parametrize("target", [OLD, NEW])
def test_dry_run_reports_only_profile_changes_at_the_target(
    cli_runner: CliRunner, tmp_path: Path, target: str
) -> None:
    """Keep the historical target warning and leave the LAI advice on stderr."""
    raw = sample_with(
        {"schema_version": "2026.6.dev22", f"{ACTIVITY}.holiday": CODE["662"]}
    )
    source = tmp_path / "site.yml"
    source.write_text(yaml.safe_dump(raw), encoding="utf-8")
    args = ["schema", "migrate", str(source), "--dry-run", "--target-version", target]
    result = cli_runner.invoke(suews, [*args, "--format", "json"])
    report = json.loads(result.stdout)
    assert (result.exit_code, report["status"]) == (0, "warning")
    assert report["data"]["results"][0]["status"] == "would_migrate"
    assert not source.with_suffix(".migrated.yml").exists()
    assert "modelled LAI" in result.stderr
    older, *notices = report["warnings"]
    assert target in older and "older" in older
    if target == OLD:
        assert notices == []
    else:
        [notice] = notices
        assert DAYS[-1] in notice and "662" in notice and "55664" in notice


def test_a_file_with_observed_soil_moisture_keeps_its_profiles_until_then() -> None:
    """Its own upgrade tries the file with the current model, which has the scale."""
    surfaces = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
    soil = {
        "soil_depth": 200.0,
        "soil_store_capacity": 80.0,
        "soil_field_capacity": 0.6,
    }
    properties = "sites[0].properties"
    raw = sample_with(
        {
            "schema_version": "2026.6.dev8",
            "model.physics.soil_moisture": ...,
            "model.physics.soil_moisture_deficit": 1,
            f"{properties}.soil_observation": {
                "depth": 200.0,
                "bulk_density": 1.25,
                "soil_not_rocks": 0.8,
            },
            POPULATION: _profile(CODE["661"], CODE["662"]),
            ACTIVITY: _profile(1 / 24),
        }
        | {
            f"{properties}.land_cover.{surface}.{name}": value
            for surface in surfaces
            for name, value in soil.items()
        }
    )

    def migrate(version: str) -> tuple[object, object]:
        context = SoilMigrationContext(
            layer_bounds={0: (0.0, 0.2)},
            original_method=1,
            forcing_manifest={
                "completed": True,
                "original_method": 1,
                "source_unit": "m3 m-3",
                "input_sha256": "a" * 64,
                "output_sha256": "b" * 64,
            },
        )
        done = SchemaMigrator().migrate(
            raw, to_version=version, migration_context=context
        )
        return _get(done, POPULATION), _get(done, ACTIVITY)

    assert migrate(OLD) == (_profile(CODE["661"], CODE["662"]), _profile(1 / 24))
    assert migrate(NEW) == (_profile(CODE["801"], CODE["802"]), _profile(1.0))
    _get(raw, POPULATION)["working_day"]["1"] = 0.25
    assert migrate(OLD)[0] == _get(raw, POPULATION)
    with pytest.raises(YamlUpgradeError, match=OFF_SCALE):
        migrate(NEW)


# ---------------------------------------------------------------------------
# State tables
# ---------------------------------------------------------------------------


@pytest.fixture(scope="module")
def state() -> pd.DataFrame:
    """Return the state table of the sample: read it, never change it."""
    return SUEWSConfig.from_dict(sample_with({})).to_df_state()


@pytest.mark.parametrize("column", COLUMNS)
def test_the_check_of_a_state_names_a_value_off_the_scale(
    state: pd.DataFrame, column: str
) -> None:
    """Without the heat of people a value may be missing, but not wrong."""

    def named(value: float, emissions: int) -> bool:
        changed = state.copy()
        changed[column, "(0, 0)"] = value
        changed["emissionsmethod", "0"] = emissions
        return any(column in issue for issue in check_state(changed, fix=False) or [])

    assert not named(1.5, emissions=2)
    for value in (0.5, 2.5, inf, -inf):
        for emissions in (0, 2, 4, 12):
            assert named(value, emissions)
    for value in (-999.0, nan):
        for emissions in (4, 12):
            assert named(value, emissions)
        for emissions in (0, 2):
            assert not named(value, emissions)


@pytest.mark.parametrize("value", [inf, -inf])
def test_the_check_of_a_state_names_an_infinite_emissions_method(
    state: pd.DataFrame, value: float
) -> None:
    changed = state.copy()
    changed["emissionsmethod", "0"] = value
    issues = check_state(changed, fix=False)
    assert any("emissionsmethod" in issue for issue in issues)


def test_a_state_without_emissions_may_lack_values(state: pd.DataFrame) -> None:
    """They become null; with emissions the state is refused."""
    lacking = state.copy()
    for column in COLUMNS:
        for hour, value in ((0, -999.0), (1, nan)):
            changed = state.copy()
            changed[column, f"({hour}, 0)"] = value
            lacking[column, f"({hour}, 0)"] = value
            with pytest.raises(ValidationError, match=OFF_SCALE):
                SUEWSConfig.from_df_state(changed)
    lacking["emissionsmethod", "0"] = 0
    config = SUEWSConfig.from_df_state(lacking)
    emissions = config.sites[0].properties.anthropogenic_emissions
    for profile in (
        emissions.heat.popprof_24hr,
        emissions.co2.profile_human_activity_24hr,
    ):
        hours = list(profile.working_day.values())
        assert hours[:2] == [None, None]
        assert None not in hours[2:]


# ---------------------------------------------------------------------------
# Legacy tables
# ---------------------------------------------------------------------------

TABLES = Path(__file__).resolve().parents[1] / "fixtures/legacy_tables/2016a"


def _add_rows(folder: Path, *rows: tuple[str, str]) -> None:
    """Add profiles, each with one value for all hours, to the table of a folder."""
    table = folder / "SUEWS_Profiles.txt"
    lines = table.read_text(encoding="utf-8").splitlines(keepends=True)
    end = next(
        (number for number, line in enumerate(lines) if line.split()[:1] == ["-9"]),
        len(lines),
    )
    lines[end:end] = ["\t".join([code, *[value] * 24]) + "\n" for code, value in rows]
    table.write_text("".join(lines), encoding="utf-8")


def _rows(folder: Path) -> dict[str, list[float]]:
    """Return the profiles in a folder by their code, as it is written there."""
    _, rows = backward._read_table(next(folder.rglob("SUEWS_Profiles.txt")))
    return {row[0]: [float(value) for value in row[1:25]] for row in rows if row}


class _Tables:
    """A 2016a set of tables, converted to the current version and back."""

    def __init__(self, folder: Path, *rows: tuple[str, str]) -> None:
        self.folder = folder
        self.source = Path(shutil.copytree(TABLES, folder / "source"))
        _add_rows(self.source, *rows)
        self.extras = backward.capture_legacy_extras(self.source, "2016a")

    def convert(self, *, validate_profiles: bool = False) -> dict[str, list[float]]:
        converted = self.folder / "converted"
        convert_table(
            str(self.source),
            str(converted),
            "2016a",
            "2025a",
            validate_profiles=validate_profiles,
        )
        self.flat = self.folder / "flat"
        self.flat.mkdir()
        for pattern in ("SUEWS_*.txt", "*.nml"):
            for path in converted.rglob(pattern):
                shutil.copyfile(path, self.flat / path.name)
        return _rows(converted)

    def use_for_population(self, code: str) -> None:
        """Refer to a profile as the one of the population on working days."""
        table = self.flat / "SUEWS_AnthropogenicEmission.txt"
        header, rows = backward._read_table(table)
        for row in rows:
            row[header.index("PopProfWD")] = code
        backward._write_table(table, header, rows)

    def convert_back(self) -> dict[str, list[float]]:
        back = self.folder / "back"
        backward.reverse_convert_table(self.flat, back, "2016a", self.extras)
        return _rows(back)


def _is_night_all_day(converted: Path) -> None:
    """Load converted tables, which know no profiles of the people."""
    state = load_InitialCond_grid_df(converted / "RunControl.nml")
    for column in COLUMNS:
        assert set(state[column].to_numpy(dtype=float).ravel()) == {1.0}
    SUEWSConfig.from_df_state(state)


# A profile of the user with the number that the conversion would take -> whether the
# conversion also checks all profiles, and the number that it takes instead. A
# profile with the same values is used as it is.
TAKEN = {
    "no such profile": (None, False, "99901"),
    "no such profile, checked": (None, True, "99901"),
    "one with other values": (("99901", "2.000"), False, "99902"),
    "one with other values, checked": (("99901", "2.000"), True, "99902"),
    "one off the scale": (("99901", "0.500"), False, "99902"),
    "one that is nearly the same": (("99901", "0.9999995"), False, "99902"),
    "one with a leading zero": (("099901", "1.700"), True, "99902"),
    "one with a decimal point": (("99901.0", "1.750"), False, "99902"),
    "one with a decimal point, checked": (("99901.0", "1.750"), True, "99902"),
    "the same one": (("99901", "1.000"), False, None),
}


@pytest.mark.parametrize(("own", "checked", "added"), TAKEN.values(), ids=TAKEN)
def test_old_tables_get_a_profile_that_is_night_all_day(
    tmp_path: Path, own: tuple[str, str] | None, checked: bool, added: str | None
) -> None:
    """The user's own profile stays, and the way back takes only the new one out."""
    tables = _Tables(tmp_path, *([own] if own else []))
    converted = tables.convert(validate_profiles=checked)
    if added:
        assert converted[added] == [1.0] * 24
    _is_night_all_day(tmp_path / "converted")

    back = {int(float(code)): hours for code, hours in tables.convert_back().items()}
    if own:
        assert back[99901] == pytest.approx([float(own[1])] * 24)
    if added:
        assert int(added) not in back


@pytest.mark.parametrize("checked", [False, True])
def test_tables_in_an_input_folder_get_it_too(tmp_path: Path, checked: bool) -> None:
    source = TABLES.parents[1] / "legacy_format/2016a"
    converted = tmp_path / "converted"
    convert_table(
        str(source), str(converted), "2016a", "2025a", validate_profiles=checked
    )
    rows = _rows(converted)
    assert rows["99901"] == [1.0] * 24
    assert not any(isnan(value) for hours in rows.values() for value in hours)
    _is_night_all_day(converted)


@pytest.mark.parametrize("own", [None, ("99901", "1.000")], ids=["added", "own"])
def test_profiles_that_the_user_adds_later_stay(
    tmp_path: Path, own: tuple[str, str] | None
) -> None:
    """Whether they are used or not; only the one that the conversion added goes."""
    tables = _Tables(tmp_path, *([own] if own else []))
    tables.convert()
    later = {"99902": "1.000", "99903": "1.000", "100000": "1.700"}
    _add_rows(tables.flat, *later.items())
    tables.use_for_population("99902")
    back = tables.convert_back()
    assert ("99901" in back) == bool(own)
    for code, value in later.items():
        assert back[code] == [float(value)] * 24


def test_the_added_profile_stays_once_the_user_changed_it(tmp_path: Path) -> None:
    tables = _Tables(tmp_path)
    tables.convert()
    table = tables.flat / "SUEWS_Profiles.txt"
    header, rows = backward._read_table(table)
    for row in rows:
        if row[0] == "99901":
            row[1:25] = ["1.500"] * 24
    backward._write_table(table, header, rows)
    assert tables.convert_back()["99901"] == [1.5] * 24


@pytest.mark.parametrize("checked", [False, True])
def test_a_table_of_profiles_that_cannot_be_read_is_left_alone(
    tmp_path: Path, checked: bool
) -> None:
    tables = _Tables(tmp_path, ("99901", "1.600"), ("BADCODE", "1.000"))
    table = tables.source / "SUEWS_Profiles.txt"
    before = table.read_bytes()
    manager = ProfileManager(table)
    with pytest.raises(ValueError, match="failed"):
        manager.resolve_day_night_default_code(tables.source)
    with pytest.raises(ValueError, match="failed"):
        manager.ensure_profile_codes(tables.source, [99901])
    with pytest.raises(ValueError, match="failed"):
        tables.convert(validate_profiles=checked)
    assert table.read_bytes() == before


# ---------------------------------------------------------------------------
# The JSON Schema
# ---------------------------------------------------------------------------


@pytest.mark.parametrize(
    ("block", "field", "may_be_null"),
    [
        ("AnthropogenicHeat", "popprof_24hr", {CURRENT_SCHEMA_VERSION}),
        ("CO2Params", "profile_human_activity_24hr", {OLD, CURRENT_SCHEMA_VERSION}),
    ],
)
def test_the_json_schema_has_the_scale_since_it_is_checked(
    block: str, field: str, may_be_null: set[str]
) -> None:
    """Older ones take any number; so do the profiles that share out a total."""
    schemas = {
        version: generate_json_schema(version)
        for version in (OLD, CURRENT_SCHEMA_VERSION)
    }
    assert "DayNightHourlyProfile" not in schemas[OLD]["$defs"]

    def takes(version: str, name: str, value: Any) -> bool:
        schema = {"$ref": f"#/$defs/{block}", "$defs": schemas[version]["$defs"]}
        return Draft202012Validator(schema).is_valid({name: value})

    other = "ahprof_24hr" if block == "AnthropogenicHeat" else "profile_traffic_24hr"
    for version in schemas:
        assert takes(version, field, _profile(1.0, 2.0))
        assert takes(version, field, None) is (version in may_be_null)
        assert not takes(version, field, 1.0)
        for value in (0.5, 2.5):
            for days in ((value, 1.5), (1.5, value)):
                profile = _profile(*days)
                assert takes(version, field, profile) is (version == OLD)
                assert takes(version, other, profile)
