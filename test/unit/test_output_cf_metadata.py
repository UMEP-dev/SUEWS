"""CF metadata contracts across the complete output registry."""

import importlib.resources
import json
import re

from pydantic import ValidationError
import pytest

from supy.data_model.output import OUTPUT_REGISTRY, get_output_contract_catalogue
from supy.data_model.output.variables import OutputLevel, OutputVariable
from supy.units import parse_unit

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-OUTPUT")]


@pytest.mark.parametrize(
    "variable",
    OUTPUT_REGISTRY.variables,
    ids=lambda variable: f"{variable.group}.{variable.name}",
)
def test_registry_cf_metadata(variable):
    """Every output has a recognised time method and appropriate temperature kind."""
    assert variable.cell_methods in {
        "",
        "time: point",
        "time: mean",
        "time: sum",
        "time: minimum",
        "time: maximum",
    }
    assert (not variable.cell_methods) == (variable.aggregation == "T")
    unit = parse_unit(variable.unit)
    if unit.dimension[3]:
        assert variable.units_metadata in {
            "temperature: on_scale",
            "temperature: difference",
        }
    else:
        assert variable.units_metadata is None


def test_only_water_flux_fields_change_from_previous_contract():
    """Keep stores, names and layouts unchanged across 1.1.9 -> 2.0.0, append only EHC diagnostics in 2.1.0, and change only the Tsurf/Ts description and Tsurf level in 3.0.0 (published bundles)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    v119 = json.loads(artefacts.joinpath("1.1.9/catalogue.json").read_text(encoding="utf-8"))
    v200 = json.loads(artefacts.joinpath("2.0.0/catalogue.json").read_text(encoding="utf-8"))
    v300 = json.loads(artefacts.joinpath("3.0.0/catalogue.json").read_text(encoding="utf-8"))
    for before, after in zip(v119["variables"], v200["variables"]):
        if before["unit"] == "mm" and before["group"] == "DailyState":
            assert after == dict(before, aggregation="S", interval_water_flux=False)
        elif before["unit"] == "mm":
            assert after["unit"] == "kg m-2 s-1"
            assert after["cell_methods"] == "time: mean"
            expected = dict(before, unit="kg m-2 s-1", cell_methods="time: mean", interval_water_flux=True)
            if expected["aggregation"] == "A":
                expected["aggregation"] = "S"
            assert after == expected
        else:
            assert after == dict(before, interval_water_flux=False)
    assert len(v200["variables"]) == len(v119["variables"])

    v200_by_key = {(v["group"], v["name"]): v for v in v200["variables"]}
    current_by_key = {(v["group"], v["name"]): v for v in v300["variables"]}
    # 3.0.0 deprecates Tsurf (moved to OutputLevel.EXTENDED) and rewrites the
    # Ts description; nothing else about either column may change.
    dict_changed = {
        ("SUEWS", "Tsurf"): {"description", "level"},
        ("SUEWS", "Ts"): {"description"},
    }
    for key, before in v200_by_key.items():
        after = current_by_key[key]
        if key in dict_changed:
            assert {k for k in before if before[k] != after[k]} == dict_changed[key]
        else:
            assert after == before
    assert v200_by_key["SUEWS", "Tsurf"]["level"] == OutputLevel.DEFAULT
    assert current_by_key["SUEWS", "Tsurf"]["level"] == OutputLevel.EXTENDED
    added = set(current_by_key) - set(v200_by_key)
    assert added == {
        ("EHC", "dUdt_EHC"),
        ("EHC", "QBot_EHC"),
        ("EHC", "QIndoor_EHC"),
        ("EHC", "QF_Bldg"),
        ("EHC", "QF_Air"),
        ("EHC", "T_Indoor_EHC"),
        ("EHC", "T_Deep_EHC"),
    }


def test_only_explicit_water_use_columns_change_from_3_0_0():
    """Append the explicitly named DailyState water use in 3.1.0 and deprecate the numbered columns, leaving everything else unchanged (gh#2626)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    v300 = json.loads(artefacts.joinpath("3.0.0/catalogue.json").read_text(encoding="utf-8"))
    current = json.loads(artefacts.joinpath("3.1.0/catalogue.json").read_text(encoding="utf-8"))
    v300_by_key = {(v["group"], v["name"]): v for v in v300["variables"]}
    current_by_key = {(v["group"], v["name"]): v for v in current["variables"]}
    vegs = ("EveTr", "DecTr", "Grass")
    kinds = (("1", "total"), ("2", "auto"), ("3", "manual"))
    numbered = {("DailyState", f"WU_{veg}{digit}") for veg in vegs for digit, _ in kinds}

    for key, before in v300_by_key.items():
        after = current_by_key[key]
        if key in numbered:
            assert {k for k in before if before[k] != after[k]} == {"description"}
            assert after["description"].startswith("Deprecated")
        else:
            assert after == before

    added = set(current_by_key) - set(v300_by_key)
    assert added == {("DailyState", f"WU_{veg}_{kind}") for veg in vegs for _, kind in kinds}
    # The new columns follow every 3.0.0 column, so existing ordinals hold.
    names = [v["name"] for v in current["variables"] if v["group"] == "DailyState"]
    assert names[-9:] == [f"WU_{veg}_{kind}" for veg in vegs for _, kind in kinds]
    for veg in vegs:
        for digit, kind in kinds:
            old = current_by_key["DailyState", f"WU_{veg}{digit}"]
            new = current_by_key["DailyState", f"WU_{veg}_{kind}"]
            assert f"use WU_{veg}_{kind}" in old["description"]
            for field in ("unit", "aggregation", "cell_methods", "level", "units_metadata", "interval_water_flux"):
                assert new[field] == old[field], field


def test_only_qec_bldg_description_changes_from_3_1_0():
    """3.1.1 says QEC_bldg_FA holds sensible metabolism only; nothing else changes (gh#1881)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    v310 = json.loads(artefacts.joinpath("3.1.0/catalogue.json").read_text(encoding="utf-8"))
    v311 = json.loads(artefacts.joinpath("3.1.1/catalogue.json").read_text(encoding="utf-8"))
    assert [(v["group"], v["name"]) for v in v311["variables"]] == [
        (v["group"], v["name"]) for v in v310["variables"]
    ]
    v311_by_key = {(v["group"], v["name"]): v for v in v311["variables"]}
    for before in v310["variables"]:
        key = (before["group"], before["name"])
        after = v311_by_key[key]
        if key == ("STEBBS", "QEC_bldg_FA"):
            assert {k for k in before if before[k] != after[k]} == {"description"}
        else:
            assert after == before
    description = v311_by_key["STEBBS", "QEC_bldg_FA"]["description"]
    assert description.startswith("Energy consumption")
    assert "per building footprint area" in description
    assert "sensible occupant metabolism" in description
    assert "latent metabolism is not included" in description
    # Nothing outside the variables (group scopes, representation) changes either.
    restored = json.loads(json.dumps(v311))
    old_description = next(
        v["description"] for v in v310["variables"]
        if (v["group"], v["name"]) == ("STEBBS", "QEC_bldg_FA")
    )
    for variable in restored["variables"]:
        if (variable["group"], variable["name"]) == ("STEBBS", "QEC_bldg_FA"):
            variable["description"] = old_description
    assert restored == v310


def test_only_tsurf_is_removed_from_3_1_1():
    """4.0.0 removes SUEWS/Tsurf and shifts subsequent SUEWS ordinals by one; nothing else changes (gh#2448)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    v311 = json.loads(artefacts.joinpath("3.1.1/catalogue.json").read_text(encoding="utf-8"))
    current = json.loads(artefacts.joinpath("4.0.0/catalogue.json").read_text(encoding="utf-8"))

    v311_tsurf = next(
        v for v in v311["variables"] if (v["group"], v["name"]) == ("SUEWS", "Tsurf")
    )
    tsurf_ordinal = v311_tsurf["ordinal"]

    expected_vars = []
    for before in v311["variables"]:
        if (before["group"], before["name"]) == ("SUEWS", "Tsurf"):
            continue
        entry = dict(before)
        if entry["group"] == "SUEWS" and entry["ordinal"] > tsurf_ordinal:
            entry["ordinal"] -= 1
        expected_vars.append(entry)

    assert current["variables"] == expected_vars
    assert {k: v for k, v in current.items() if k != "variables"} == {
        k: v for k, v in v311.items() if k != "variables"
    }


def test_only_stebbs_footprint_basis_descriptions_change_from_4_0_0():
    """4.0.1 states the footprint basis on every STEBBS _FA description; nothing else changes (gh#2817)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    v400 = json.loads(artefacts.joinpath("4.0.0/catalogue.json").read_text(encoding="utf-8"))
    current = json.loads(artefacts.joinpath("4.0.1/catalogue.json").read_text(encoding="utf-8"))
    assert [(v["group"], v["name"]) for v in current["variables"]] == [
        (v["group"], v["name"]) for v in v400["variables"]
    ]
    restored = json.loads(json.dumps(current))
    changed = 0
    for before, after, variable in zip(v400["variables"], current["variables"], restored["variables"]):
        is_stebbs_fa = before["group"] == "STEBBS" and before["name"].endswith("_FA")
        if is_stebbs_fa:
            assert "per building footprint area" in after["description"]
        if before == after:
            continue
        assert is_stebbs_fa
        assert "footprint" not in before["description"]
        assert {k for k in before if before[k] != after[k]} == {"description"}
        # Only the basis is added: dropping its words gives back the 4.0.0 words.
        words = re.findall(r"[\w()-]+", after["description"])
        basis = ["per", "building", "footprint", "area"]
        start = next(i for i in range(len(words)) if words[i:i + len(basis)] == basis)
        del words[start:start + len(basis)]
        assert words == re.findall(r"[\w()-]+", before["description"])
        variable["description"] = before["description"]
        changed += 1
    assert changed
    # Nothing outside the variables (group scopes, representation) changes either.
    assert restored == v400


DAILYSTATE_RENAMES_5_0_0 = {
    "HDD3_Tmean": "Tmean",
    "HDD4_T5d": "Tmean_5d",
    "P_day": "Rain_daily",
    "DaysSR": "DaysSinceRain",
}


def test_only_dailystate_renames_change_from_4_0_1():
    """5.0.0 renames four DailyState columns in place and rewrites their descriptions; nothing else changes (gh#2816)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    v401 = json.loads(artefacts.joinpath("4.0.1/catalogue.json").read_text(encoding="utf-8"))
    current = json.loads(artefacts.joinpath("5.0.0/catalogue.json").read_text(encoding="utf-8"))

    assert {k: v for k, v in current.items() if k != "variables"} == {
        k: v for k, v in v401.items() if k != "variables"
    }
    assert len(current["variables"]) == len(v401["variables"])
    for before, after in zip(v401["variables"], current["variables"]):
        if before["group"] == "DailyState" and before["name"] in DAILYSTATE_RENAMES_5_0_0:
            assert after["name"] == DAILYSTATE_RENAMES_5_0_0[before["name"]]
            assert {k for k in before if before[k] != after[k]} == {"name", "description"}
            assert f"formerly {before['name']}" in after["description"]
        else:
            assert after == before


def test_only_numbered_water_use_is_removed_from_5_0_0():
    """6.0.0 removes the nine numbered DailyState water-use copies and shifts later DailyState ordinals; nothing else changes (gh#2818)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    v500 = json.loads(artefacts.joinpath("5.0.0/catalogue.json").read_text(encoding="utf-8"))
    current = json.loads(artefacts.joinpath("6.0.0/catalogue.json").read_text(encoding="utf-8"))
    numbered = {f"WU_{veg}{digit}" for veg in ("EveTr", "DecTr", "Grass") for digit in "123"}

    removed_ordinals = sorted(
        v["ordinal"] for v in v500["variables"]
        if v["group"] == "DailyState" and v["name"] in numbered
    )
    assert len(removed_ordinals) == len(numbered)
    expected_vars = []
    for before in v500["variables"]:
        if before["group"] == "DailyState" and before["name"] in numbered:
            continue
        entry = dict(before)
        if entry["group"] == "DailyState":
            entry["ordinal"] -= sum(o < entry["ordinal"] for o in removed_ordinals)
        expected_vars.append(entry)

    assert current["variables"] == expected_vars
    assert {k: v for k, v in current.items() if k != "variables"} == {
        k: v for k, v in v500.items() if k != "variables"
    }


def test_only_qhinit_is_removed_from_6_0_0():
    """7.0.0 removes SUEWS/QHinit and shifts later SUEWS ordinals by one; nothing else changes (gh#2819)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    v600 = json.loads(artefacts.joinpath("6.0.0/catalogue.json").read_text(encoding="utf-8"))
    current = json.loads(artefacts.joinpath("7.0.0/catalogue.json").read_text(encoding="utf-8"))

    qhinit_ordinal = next(
        v["ordinal"] for v in v600["variables"] if (v["group"], v["name"]) == ("SUEWS", "QHinit")
    )
    expected_vars = []
    for before in v600["variables"]:
        if (before["group"], before["name"]) == ("SUEWS", "QHinit"):
            continue
        entry = dict(before)
        if entry["group"] == "SUEWS" and entry["ordinal"] > qhinit_ordinal:
            entry["ordinal"] -= 1
        expected_vars.append(entry)

    assert current["variables"] == expected_vars
    assert {k: v for k, v in current.items() if k != "variables"} == {
        k: v for k, v in v600.items() if k != "variables"
    }


def test_only_two_daily_departures_change_from_7_0_0():
    """8.0.0-dev.1 replaces DailyState HDD1_h/HDD2_c in place with HDD_daily/CDD_daily; nothing else changes (gh#2814)."""
    artefacts = importlib.resources.files("supy.data_model.output").joinpath("artefacts")
    before = json.loads(artefacts.joinpath("7.0.0/catalogue.json").read_text(encoding="utf-8"))
    after = get_output_contract_catalogue().model_dump(mode="json")
    assert len(after["variables"]) == len(before["variables"])
    renamed = {"HDD1_h": "HDD_daily", "HDD2_c": "CDD_daily"}
    for old, new in zip(before["variables"], after["variables"]):
        if old["group"] == "DailyState" and old["name"] in renamed:
            assert new["name"] == renamed[old["name"]]
            assert new["unit"] == "K d"
            assert new["aggregation"] == "S"
            assert new["cell_methods"] == "time: sum"
            assert new["units_metadata"] == "temperature: difference"
            assert not new["interval_water_flux"]
            changed = {"name", "unit", "aggregation", "cell_methods", "description"}
            assert {k: v for k, v in new.items() if k not in changed} == {
                k: v for k, v in old.items() if k not in changed
            }
        else:
            assert new == old
    assert {k: v for k, v in after.items() if k != "variables"} == {
        k: v for k, v in before.items() if k != "variables"
    }


@pytest.mark.parametrize("name", ["Tg", "Tw"])
def test_beers_surface_temperature_excess_is_a_difference(name):
    """BEERS reports surface excess above air temperature, not surface temperature."""
    variable = next(v for v in OUTPUT_REGISTRY.variables
                    if v.group == "BEERS" and v.name == name)
    assert variable.units_metadata == "temperature: difference"


@pytest.mark.parametrize(
    ("aggregation", "expected"),
    [("A", "time: mean"), ("S", "time: sum"), ("L", "time: point"), ("T", "")],
)
def test_metadata_defaults_and_explicit_overrides(aggregation, expected):
    """The public model derives defaults and preserves supplied producer metadata."""
    data = {
        "name": "example",
        "unit": "K",
        "description": "Example",
        "aggregation": aggregation,
        "group": "SUEWS",
        "level": 0,
    }
    variable = OutputVariable(**data)
    assert variable.cell_methods == expected
    assert variable.units_metadata == "temperature: on_scale"
    override = OutputVariable(
        **data, cell_methods="time: sum", units_metadata="temperature: difference"
    )
    assert override.cell_methods == "time: sum"
    assert override.units_metadata == "temperature: difference"


@pytest.mark.parametrize(
    "invalid",
    [
        {"cell_methods": "time: last"},
        {"units_metadata": "temperature: unknown"},
    ],
)
def test_unknown_cf_metadata_is_rejected(invalid):
    """Reject unsupported metadata instead of publishing unrecognised strings."""
    with pytest.raises(ValidationError):
        OutputVariable(
            name="example",
            unit="K",
            description="Example",
            aggregation="A",
            group="SUEWS",
            level=0,
            **invalid,
        )


@pytest.mark.parametrize(
    ("name", "method", "temperature"),
    [
        ("HDD_daily", "time: sum", "temperature: difference"),
        ("CDD_daily", "time: sum", "temperature: difference"),
        ("Tmean", "time: mean", "temperature: on_scale"),
        ("Rain_daily", "time: sum", None),
        ("DLHrs", "time: sum", None),
        ("Tmin", "time: minimum", "temperature: on_scale"),
        ("Tmax", "time: maximum", "temperature: on_scale"),
    ],
)
def test_daily_statistics_describe_the_producer(name, method, temperature):
    """Daily statistics retain their kernel meaning despite last-row selection."""
    variable = next(
        v
        for v in OUTPUT_REGISTRY.variables
        if v.group == "DailyState" and v.name == name
    )
    assert variable.aggregation == (
        "S" if name in {"Rain_daily", "HDD_daily", "CDD_daily"} else "L"
    )
    if name in {"HDD_daily", "CDD_daily"}:
        assert variable.unit == "K d"
    assert variable.cell_methods == method
    assert variable.units_metadata == temperature


@pytest.mark.parametrize("declared,expected", [(False, "time: sum"), (True, "time: mean")])
def test_written_rate_metadata_requires_explicit_declaration(declared, expected):
    """The unit spelling alone does not change an amount's time operation."""
    variable = OutputVariable(
        name="example", unit="kg m-2 s-1", description="Example",
        aggregation="S", group="SUEWS", level=0, interval_water_flux=declared,
    )
    assert variable.cell_methods == expected
