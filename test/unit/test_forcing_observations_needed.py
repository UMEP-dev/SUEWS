"""The Python check of the observations that a chosen method needs."""

from __future__ import annotations

from collections.abc import Iterable
from importlib.resources import files
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
import pytest
import yaml

from supy._check import check_forcing  # ruff: ignore[import-private-name]
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_names import bridge_columns, spellings_of
from supy.data_model.core.model import ModelPhysics
from supy.data_model.core.physics_families import read_physics_key
from supy.data_model.forcing import FORCING_REGISTRY
from supy.data_model.validation.engine import validate_config
from supy.suews_forcing import SUEWSForcing

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SAMPLE = files("supy") / "sample_data"
#: For each column the option that needs it, as a configuration names it and as a
#: field, the value of it, the number for that, and a good value for the column.
NEEDS = {
    "qn": ("net_radiation", "net_radiation", "observed", 0, 8.5),
    "qf": ("emissions", "emissions", "observed", 0, 8.0),
    "qs": ("storage_heat", "storage_heat", "observed", 0, 8.0),
    "ldown": (
        "net_radiation",
        "net_radiation",
        {"narp": {"ldown": "observed"}},
        1,
        300.0,
    ),
    "fcld": (
        "net_radiation",
        "net_radiation",
        {"narp": {"ldown": "cloud"}},
        2,
        0.5,
    ),
    "lai": ("leaf_area_index", "laimethod", "observed", 0, 2.0),
    "Wuh": ("water_use", "water_use", "observed", 1, 0.0),
}


@pytest.fixture(scope="module")
def config() -> SUEWSConfig:
    """Return the sample configuration."""
    return SUEWSConfig.from_yaml(str(SAMPLE / "sample_config.yml"))


@pytest.fixture(scope="module")
def weather() -> SUEWSForcing:
    """Return the hourly weather of the sample."""
    return SUEWSForcing.from_file(SAMPLE / "Kc_2012_data_60.txt", tstep_mod=3600)


@pytest.fixture
def frame(weather: SUEWSForcing) -> pd.DataFrame:
    """Return the first two days of it."""
    return weather.to_dataframe(include_extras=True).iloc[:48].copy()


def _forms(name: str, field: str, value: Any, code: int) -> dict[str, Any]:
    """Return one choice of a method in each form that it may come in."""
    old = bridge_columns("ModelPhysics").get(field, field)
    model = ModelPhysics(**{name: value})
    return {
        "model": model,
        "numbers": model.model_dump(mode="python"),
        "json": model.model_dump(mode="json"),
        "written": {name: value},
        "with a source": {name: {"value": code, "ref": {"desc": "a note"}}},
        "old name": {old: code},
        "old name, written form": {old: value},
        "old name, two grids": {old: [99, code]},
        **{
            f"retired name {other}": {other: value}
            for other in spellings_of("ModelPhysics", field)
            if other not in {name, field, old}
        },
    }


@pytest.mark.parametrize("column", NEEDS)
def test_each_form_of_a_method_asks_for_its_column(
    frame: pd.DataFrame, column: str
) -> None:
    """The name and the form of the choice do not decide what it needs."""
    name, field, value, code, good = NEEDS[column]
    whole = frame.assign(**{column: good})
    gap = whole.copy()
    gap.iloc[3, gap.columns.get_loc(column)] = -999.0
    for form, physics in _forms(name, field, value, code).items():
        assert check_forcing(whole, physics=physics) is None, form
        for lacking in (frame, gap):
            (said,) = check_forcing(lacking, physics=physics)
            assert f"'{column}'" in said, form
        if not form.startswith("old") or column == "lai":
            assert f"model.physics.{name}: " in said, form


def test_observed_soil_moisture_asks_for_its_column(frame: pd.DataFrame) -> None:
    """Apart from the others, as a file needs more than the column for it."""
    physics = {"soil_moisture": "observed"}
    (said,) = check_forcing(frame, physics=physics)
    assert "'sm'" in said
    assert check_forcing(frame.assign(sm=0.2), physics=physics) is None


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("chosen", [0, 1])
def test_of_two_names_the_one_counts_that_every_reader_takes(
    frame: pd.DataFrame, chosen: int, reverse: bool
) -> None:
    """The old column name stands before the one that a file gives today."""
    frame["qn"] = 8.5
    frame["snow"] = -999.0
    given = [("netradiationmethod", 0), ("snowuse", chosen), ("snow", 1 - chosen)]
    physics = dict(reversed(given) if reverse else given)
    assert read_physics_key(physics, "snow_use") == chosen
    said = check_forcing(frame, physics=physics) or []
    assert len(said) == chosen
    assert all("snowuse=1" in text and "'snow'" in text for text in said)


def test_an_option_that_names_no_method_asks_for_nothing(frame: pd.DataFrame) -> None:
    """Loading refuses it, so that the check of the weather need not."""
    for name in ("net_radiation", "net_radiation_method", "netradiationmethod"):
        assert check_forcing(frame, physics={name: "a word"}) is None


def test_the_sample_is_refused_only_for_what_its_methods_need(
    config: SUEWSConfig, weather: SUEWSForcing
) -> None:
    """Both checks take the physics of a loaded configuration."""
    physics = config.model.physics
    assert weather.validate(physics=physics, raise_on_error=True).is_valid
    changed = physics.model_copy(deep=True)
    changed.net_radiation = ModelPhysics(net_radiation="observed").net_radiation
    with pytest.raises(ValueError, match="'qn'"):
        weather.validate(physics=changed, raise_on_error=True)
    assert "'qn'" in str(
        check_forcing(
            weather.to_dataframe(include_extras=True),
            physics=changed.model_dump(mode="python"),
        )
    )


@pytest.mark.parametrize("name", ["net_radiation", "netradiationmethod"])
def test_a_scheme_that_builds_on_narp_needs_the_same(
    frame: pd.DataFrame, name: str
) -> None:
    """SPARTACUS with observed longwave radiation reads it too."""
    (said,) = check_forcing(frame, physics={name: 1001})
    assert "'ldown'" in said


def test_water_use_is_taken_from_the_surface_first(frame: pd.DataFrame) -> None:
    """The column for all surfaces is needed only where one has none of its own."""
    physics = ModelPhysics(water_use="observed")
    surfaces = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    each = frame.assign(**{f"wuh_{surface}": 0.0 for surface in surfaces})
    assert check_forcing(each, physics=physics) is None
    (said,) = check_forcing(each.drop(columns="wuh_water"), physics=physics)
    assert "'Wuh'" in said
    (said,) = check_forcing(each.assign(wuh_grass=-999.0), physics=physics)
    assert "'wuh_grass'" in said


def test_a_value_that_every_run_needs_is_told_once(frame: pd.DataFrame) -> None:
    """The limits speak of it already, whatever the methods are."""
    frame.iloc[3, frame.columns.get_loc("kdown")] = -999.0
    (said,) = check_forcing(frame, physics=ModelPhysics())
    assert "`kdown`" in said


@pytest.mark.parametrize("column", sorted(NEEDS.keys() - {"lai"}))
def test_an_infinite_value_is_told_once(frame: pd.DataFrame, column: str) -> None:
    """The limits speak of it, and the check of what is missing does not."""
    name, _, value, _, good = NEEDS[column]
    physics = ModelPhysics(**{name: value})
    frame[column] = good
    frame.iloc[3, frame.columns.get_loc(column)] = np.inf
    (said,) = check_forcing(frame, physics=physics)
    assert f"`{column.lower()}` should be between" in said
    assert said.endswith("[3]")
    frame.iloc[4, frame.columns.get_loc(column)] = -999.0
    limits, missing = check_forcing(frame, physics=physics)
    assert limits == said
    assert "but 1 row(s) contain" in missing


def test_every_column_that_a_method_needs_has_limits() -> None:
    """Without them nobody would speak of an infinite value."""
    needed = {
        name
        for rule in FORCING_REGISTRY.requirement_rules
        for name in rule.alternatives[0]
    }
    assert needed <= FORCING_REGISTRY.runtime_validation_ranges.keys()


def _write_case(path: Path, column: str, *empty: int) -> Path:
    """Write a run of two days on three of weather, with no value in *empty* rows.

    The rows are numbered from 0. Nothing is filled in on the way, as the weather has
    the time step of the model.
    """
    name, _, value, _, good = NEEDS[column]
    given = yaml.safe_load((SAMPLE / "sample_config.yml").read_text(encoding="utf-8"))
    given["model"]["physics"][name] = value
    given["model"]["control"].update(
        tstep=3600, start_time="2012-01-01", end_time="2012-01-02"
    )
    text = (SAMPLE / "Kc_2012_data_60.txt").read_text(encoding="utf-8")
    header, *rows = (line.split() for line in text.splitlines()[:73])
    at = [title.casefold() for title in header].index(column.casefold())
    for number, row in enumerate(rows):
        row[at] = "-999" if number in empty else str(good)
    (path / "Kc_2012_data_60.txt").write_text(
        "\n".join(" ".join(row) for row in [header, *rows]) + "\n", encoding="utf-8"
    )
    config = path / "config.yml"
    config.write_text(yaml.safe_dump(given, sort_keys=False), encoding="utf-8")
    return config


@pytest.mark.parametrize("setting", ["functions", "graph"])
@pytest.mark.parametrize("column", NEEDS)
@pytest.mark.parametrize("empty", [(30,), range(72)], ids=["one-row", "every-row"])
def test_the_command_tells_it_once(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    empty: Iterable[int],
    column: str,
    setting: str,
) -> None:
    """A row of the run without a value is told by the check of the run alone."""
    monkeypatch.setenv("SUEWS_VALIDATOR", setting)
    name = NEEDS[column][0]
    (issue,) = validate_config(
        _write_case(tmp_path, column, *empty), forcing="on"
    ).errors
    assert f"'{column.casefold()}'" in issue.message.casefold()
    assert f"model.physics.{name}: " in issue.message
    # The whole file is still held against observed leaf area first.
    assert issue.code == (
        "forcing.invalid" if column == "lai" else "forcing.run_period"
    )


@pytest.mark.parametrize("setting", ["functions", "graph"])
@pytest.mark.parametrize("column", sorted(NEEDS.keys() - {"lai"}))
def test_the_command_leaves_out_what_lies_outside_the_run(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, column: str, setting: str
) -> None:
    """The run does not read a row after its end, so that it may lack a value."""
    monkeypatch.setenv("SUEWS_VALIDATOR", setting)
    report = validate_config(_write_case(tmp_path, column, 60), forcing="on")
    assert not report.errors
