"""Retired output column names point users to the name to request instead (gh#2816)."""

import importlib.resources
import json

import pandas as pd
import pytest

from supy.data_model.output import OUTPUT_REGISTRY
from supy.data_model.output.former_names import (
    FORMER_OUTPUT_NAMES,
    FormerOutputName,
    former_name_hint,
)
from supy.data_model.output.version import OUTPUT_VERSIONS
from supy.suews_output import SUEWSOutput

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-OUTPUT")]

CURRENT_NAMES = {(v.group, v.name) for v in OUTPUT_REGISTRY.variables}


def _catalogue_names(version: str) -> set[tuple[str, str]]:
    artefacts = importlib.resources.files("supy.data_model.output").joinpath(
        "artefacts"
    )
    catalogue = json.loads(
        artefacts.joinpath(f"{version}/catalogue.json").read_text(encoding="utf-8")
    )
    return {(v["group"], v["name"]) for v in catalogue["variables"]}


def _previous_version(version: str) -> str:
    versions = list(OUTPUT_VERSIONS)
    return versions[versions.index(version) - 1]


@pytest.mark.parametrize(
    "entry", FORMER_OUTPUT_NAMES, ids=lambda entry: f"{entry.group}.{entry.name}"
)
def test_former_name_entry_matches_published_contracts(entry):
    """The old name left the registry in ``contract``; its replacement is current."""
    assert entry.contract in OUTPUT_VERSIONS
    assert (entry.group, entry.name) in _catalogue_names(
        _previous_version(entry.contract)
    )
    assert (entry.group, entry.name) not in _catalogue_names(entry.contract)
    assert (entry.group, entry.name) not in CURRENT_NAMES
    assert (entry.group, entry.replacement) in CURRENT_NAMES


def test_former_names_are_unique():
    keys = [(entry.group, entry.name.lower()) for entry in FORMER_OUTPUT_NAMES]
    assert len(keys) == len(set(keys))


@pytest.mark.parametrize(
    ("old", "new"),
    [
        ("HDD3_Tmean", "Tmean"),
        ("HDD4_T5d", "Tmean_5d"),
        ("P_day", "Rain_daily"),
        ("DaysSR", "DaysSinceRain"),
    ],
)
def test_hint_names_the_replacement(old, new):
    hint = former_name_hint(old)
    assert hint is not None
    assert f"renamed to '{new}'" in hint
    assert "5.0.0" in hint
    # Case-insensitive, and filtered by group when one is given.
    assert former_name_hint(old.lower(), "dailystate") == hint
    assert former_name_hint(old, "SUEWS") is None


@pytest.mark.parametrize(
    ("old", "new"),
    [
        ("WU_EveTr1", "WU_EveTr_total"),
        ("WU_DecTr2", "WU_DecTr_auto"),
        ("WU_Grass3", "WU_Grass_manual"),
    ],
)
def test_hint_for_removed_column_names_the_column_with_the_same_values(old, new):
    hint = former_name_hint(old, "DailyState")
    assert hint is not None
    assert "removed in output contract 6.0.0" in hint
    assert f"request '{new}', which holds the same values" in hint


def test_hint_for_qhinit_names_qh():
    hint = former_name_hint("QHinit")
    assert hint is not None
    assert "removed in output contract 7.0.0" in hint
    assert "request 'QH', which holds the same values" in hint


@pytest.mark.parametrize(
    ("old", "new"),
    [
        ("HDD1_h", "HDD_daily"),
        ("HDD2_c", "CDD_daily"),
    ],
)
def test_hint_for_replaced_degree_days_explains_semantic_change(old, new):
    hint = former_name_hint(old, "DailyState")
    assert hint is not None
    assert f"replaced by '{new}' in output contract 8.0.0-dev.1" in hint
    assert "K d" in hint
    assert "LAST aggregation" in hint
    assert "sums across days" in hint
    assert "verified covered duration" in hint
    assert "original emissions configuration" in hint
    assert former_name_hint(old.lower(), "dailystate") == hint
    assert former_name_hint(old, "SUEWS") is None


def test_replaced_entry_requires_semantic_note():
    with pytest.raises(ValueError, match="non-empty semantic-change note"):
        FormerOutputName("DailyState", "old", "new", "8.0.0-dev.1", "replaced")
    with pytest.raises(ValueError, match="non-empty semantic-change note"):
        FormerOutputName("DailyState", "old", "new", "8.0.0-dev.1", "replaced", "   ")


def test_hint_is_none_for_current_and_unknown_names():
    assert former_name_hint("Tmean") is None
    assert former_name_hint("QH") is None
    assert former_name_hint("no_such_column") is None


def _dailystate_output(names):
    columns = pd.MultiIndex.from_tuples(
        [("DailyState", name) for name in names], names=["group", "var"]
    )
    index = pd.MultiIndex.from_product(
        [[1], pd.date_range("2012-01-02", periods=2, freq="D")],
        names=["grid", "datetime"],
    )
    df_output = pd.DataFrame(1.0, index=index, columns=columns)
    df_state = pd.DataFrame({("tstep", "0"): [300]}, index=[1])
    return SUEWSOutput(df_output, df_state, metadata={"tstep_s": 300})


def test_output_lookup_of_old_name_names_replacement():
    """New output has no P_day: every lookup route says to ask for Rain_daily."""
    output = _dailystate_output(["Tmean", "Rain_daily"])
    with pytest.raises(ValueError, match="renamed to 'Rain_daily'"):
        output.get_variable("P_day")
    with pytest.raises(ValueError, match="renamed to 'Rain_daily'"):
        output.get_variable("P_day", group="DailyState")
    with pytest.raises(AttributeError, match="renamed to 'Rain_daily'"):
        _ = output.P_day


def test_output_lookup_of_removed_name_names_column_with_same_values():
    """New output has no WU_Grass1: every lookup route says to ask for WU_Grass_total."""
    output = _dailystate_output(["WU_Grass_total", "WU_Grass_auto"])
    with pytest.raises(ValueError, match="request 'WU_Grass_total'"):
        output.get_variable("WU_Grass1")
    with pytest.raises(ValueError, match="request 'WU_Grass_total'"):
        output.get_variable("WU_Grass1", group="DailyState")
    with pytest.raises(AttributeError, match="request 'WU_Grass_total'"):
        _ = output.WU_Grass1


def test_output_lookup_of_unknown_name_keeps_listing():
    output = _dailystate_output(["Tmean", "Rain_daily"])
    with pytest.raises(ValueError, match="Available variables"):
        output.get_variable("no_such_column")


def test_output_lookup_of_replaced_degree_day_explains_semantic_change():
    """New output has no HDD1_h/HDD2_c: every lookup route including to_units explains K d replacement."""
    output = _dailystate_output(["HDD_daily", "CDD_daily"])
    pattern = r"replaced by 'HDD_daily'.*K d.*verified covered duration"
    with pytest.raises(ValueError, match=pattern):
        output.get_variable("HDD1_h")
    with pytest.raises(ValueError, match=pattern):
        output.get_variable("HDD1_h", group="DailyState")
    with pytest.raises(AttributeError, match=pattern):
        _ = output.HDD1_h
    with pytest.raises(ValueError, match=pattern):
        output.to_units({("DailyState", "HDD1_h"): "K d"})


def test_output_written_under_old_contract_still_reads():
    """Data that still carries the old column name is returned as it is."""
    output = _dailystate_output(["HDD3_Tmean", "P_day"])
    assert output.get_variable("P_day").shape == (2, 1)
