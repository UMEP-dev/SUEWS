"""A drainage coefficient that is not given is a gap, and no way through the package fills it.

The gap stays one in the loaded configuration, in the file and in the state table, and the
migration to schema 2026.6.dev15, the first that asks for the coefficients, names it. When a
gap is refused is the matter of the rules ``drainage_coefficients`` and
``drainage_blocks_present`` in ``test_validator_rule_catalogue.py``. What a zero and a gap
do to a run is tested in ``test/physics/test_drainage_coefficient_contract.py``.
"""

import copy
import math
from pathlib import Path
import re

from edited_sample import sample_with
import numpy as np
import pytest
import yaml

from supy import SUEWSSimulation, validate_config
from supy._run_rust import config_to_engine_yaml  # ruff: ignore[import-private-name]
from supy.data_model.configuration import SchemaMigrator
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.hydro import StorageDrainParams
from supy.data_model.core.type import RefValue
from supy.util.converter.yaml_upgrade import YamlUpgradeError, upgrade_yaml

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-STRICT", "C-MIGRATE", "C-ROUNDTRIP"),
]

COVER = "sites[0].properties.land_cover"
PAVED, EVERGREEN = f"{COVER}.paved", f"{COVER}.evetr"
STATE = "sites[0].initial_states"
DRAIN = "storage_drain_params"
SURVEY = {"desc": "survey"}
RELEASES = Path(__file__).parents[1] / "fixtures" / "release_configs"


def _drainage(config, surface="paved"):
    return getattr(config.sites[0].properties.land_cover, surface).storage_drain_params


def _loaded_again(config, tmp_path):
    """The configuration, and what a file and the state table make of it."""
    config.to_yaml(tmp_path / "config.yml")
    return {
        "loaded": config,
        "from the file": SUEWSConfig.from_yaml(tmp_path / "config.yml"),
        "from the state table": SUEWSConfig.from_df_state(config.to_df_state()),
    }


@pytest.mark.parametrize(
    ("gap", "zero", "zero_of_paved"),
    [
        ("drain_coef_1", "drain_coef_2", ("storedrainprm", "(3, 0)")),
        ("drain_coef_2", "drain_coef_1", ("storedrainprm", "(2, 0)")),
    ],
)
def test_a_missing_coefficient_stays_missing_and_a_zero_stays_zero(
    gap, zero, zero_of_paved, tmp_path
):
    """The evergreen trees of the sample have no area, so nothing asks for the gap yet."""
    edits = {
        f"{PAVED}.{DRAIN}.{zero}": 0.0,
        f"{EVERGREEN}.{DRAIN}.{gap}": ...,
        f"{EVERGREEN}.{DRAIN}.{zero}": {"value": 0.0},
    }
    config = SUEWSConfig.from_dict(sample_with(edits))
    for way, again in _loaded_again(config, tmp_path).items():
        params = _drainage(again, "evetr")
        assert [getattr(params, gap), getattr(params, zero).value] == [None, 0.0], way
        assert again.to_df_state()[zero_of_paved].tolist() == [0.0], way
        again.validate_for_engine()

        cover = again.sites[0].properties.land_cover
        cover.paved.sfr.value = round(cover.paved.sfr.value - 0.1, 6)
        cover.evetr.sfr.value = 0.1
        with pytest.raises(ValueError, match=f"evetr.{DRAIN}.{gap}"):
            again.validate_for_engine()


def test_a_gap_in_the_state_table_is_named():
    table = SUEWSConfig.from_dict(sample_with({})).to_df_state()
    table.loc[1, [("storedrainprm", "(2, 0)"), ("storedrainprm", "(3, 0)")]] = math.nan
    config = SUEWSConfig.from_df_state(table)
    params = _drainage(config)
    assert [params.drain_coef_1, params.drain_coef_2] == [None, None]
    for way_out in (config.validate_for_engine, config.to_df_state):
        with pytest.raises(ValueError, match=r"(?s)paved\S+coef_1.*paved\S+coef_2"):
            way_out()


def test_the_annotated_copy_says_what_to_supply(tmp_path):
    source = tmp_path / "config.yml"
    data = sample_with({f"{PAVED}.{DRAIN}.drain_coef_1": ...})
    source.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match=rf"{re.escape(PAVED)}\.{DRAIN}\.drain_coef_1"):
        SUEWSConfig.from_yaml(source, auto_generate_annotated=True)
    copy_of_it = (tmp_path / "config_annotated.yml").read_text(encoding="utf-8")
    assert re.search(r"MISSING: .*A finite drainage coefficient is req", copy_of_it)
    assert "drain_coef_1: TODO  # Supply the identified input" in copy_of_it


@pytest.mark.parametrize(
    ("name", "value", "words"),
    [
        ("drain_eq", 1.0000000001, "Drainage selector must be an exact 32-bit integer"),
        ("drain_coef_1", math.inf, "A finite drainage coefficient is required"),
    ],
)
def test_a_number_that_is_set_later_is_checked_before_a_run(name, value, words):
    config = SUEWSConfig.from_dict(sample_with({}))
    setattr(_drainage(config), name, value)
    with pytest.raises(ValueError, match=rf"{DRAIN}\.{name}: {words}"):
        config.validate_for_engine()


# A block of drainage parameters without any number, and what is saved of it.
TO_BE_MEASURED = {"value": None, "ref": SURVEY}
WITHOUT_NUMBERS = [
    (..., {}),
    ({}, {}),
    ({"store_cap": None}, {}),
    ({"ref": SURVEY}, {"ref": SURVEY}),
    ({"store_cap": TO_BE_MEASURED}, {"store_cap": TO_BE_MEASURED}),
    ({"drain_coef_1": TO_BE_MEASURED}, {"drain_coef_1": TO_BE_MEASURED}),
]


@pytest.mark.parametrize(("given", "saved"), WITHOUT_NUMBERS)
def test_a_block_without_numbers_gets_none(given, saved, tmp_path):
    config = SUEWSConfig.from_dict(sample_with({f"{PAVED}.{DRAIN}": given}))
    assert _drainage(config).to_df_state(1, 0).isna().all(axis=None)
    for way, again in _loaded_again(config, tmp_path).items():
        params = _drainage(again)
        assert params.is_placeholder(), way
        if way != "from the state table":  # It has no place for a reference.
            assert params.model_dump(mode="json", exclude_none=True) == saved, way
        with pytest.raises(ValueError, match=rf"{re.escape(PAVED)}\.{DRAIN}"):
            again.validate_for_engine()


@pytest.mark.parametrize("equation", [0, 4])
def test_the_number_of_an_equation_is_a_number(equation):
    params = StorageDrainParams()
    params.drain_eq = equation
    assert not params.is_placeholder()
    assert params.model_dump(mode="json")["drain_eq"] == equation
    assert params.to_df_state(1, 0).loc[1, ("storedrainprm", "(1, 0)")] == equation


def test_the_loader_refuses_a_boolean_equation_even_on_water(tmp_path):
    path = tmp_path / "config.yml"
    data = sample_with({f"{COVER}.water.{DRAIN}.drain_eq.value": False})
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    field = r"water\.storage_drain_params\.drain_eq"
    with pytest.raises(ValueError, match=field) as error:
        SUEWSConfig.from_yaml(path)
    assert "whole number" in str(error.value)
    assert "boolean False" in str(error.value)


def test_a_boolean_cannot_replace_an_equation_after_loading():
    data = sample_with({f"{PAVED}.{DRAIN}.drain_eq.value": "3"})
    config = SUEWSConfig.from_dict(data)
    params = _drainage(config)
    assert params.drain_eq.value == 3
    params.drain_eq.value = 3.0
    for switch in (True, False, np.bool_(True)):
        with pytest.raises(ValueError, match=r"drain_eq.*whole number.*boolean"):
            params.drain_eq.value = switch
        with pytest.raises(ValueError, match=r"drain_eq.*whole number.*boolean"):
            params.drain_eq = switch
        assert params.drain_eq.value == 3
    params.drain_eq = RefValue(2)
    with pytest.raises(ValueError, match=r"drain_eq.*whole number.*boolean"):
        params.drain_eq.value = False
    assert params.drain_eq.value == 2


def test_boolean_equations_neither_disable_drainage_nor_require_coefficients():
    """False must not warn about equation 0, nor True trigger equation 1 checks."""
    first = f"{PAVED}.{DRAIN}"
    second = first.replace("sites[0]", "sites[1]")
    data = sample_with({f"{first}.drain_eq": False})
    other = copy.deepcopy(data["sites"][0])
    other.update(name="KCL2", gridiv=2)
    params = other["properties"]["land_cover"]["paved"][DRAIN]
    params["drain_eq"] = {"value": True}
    params["drain_coef_1"] = -999
    del params["drain_coef_2"]
    data["sites"].append(other)
    report = validate_config(data, mode="public", forcing="off", science_fixes="suggest")
    # Completeness can still warn about an absent value whose need is unknown.
    findings = [
        (i.yaml_path, i.rule_id, i.severity)
        for i in report.issues
        if DRAIN in (i.yaml_path or "")
    ]
    assert sorted(findings) == [
        (f"{first}.drain_eq", "pydantic_model", "ERROR"),
        (f"{second}.drain_coef_2", "schema_completeness", "WARNING"),
        (f"{second}.drain_eq", "pydantic_model", "ERROR"),
    ]
    assert all(
        i.code == "value.wrong_type" for i in report.errors if DRAIN in (i.yaml_path or "")
    )


@pytest.mark.parametrize("given", [None, {"value": None}, -999.0, ...])
def test_the_report_asks_for_the_two_numbers_only_where_the_surface_drains(given):
    """With another equation than 1, 2 or 3 it says that and nothing of the numbers."""
    numbers = {f"{PAVED}.{DRAIN}.drain_coef_{i}": given for i in (1, 2)}
    findings = {}
    for equation in (0, 1, 2, 3, 4):
        data = sample_with({**numbers, f"{PAVED}.{DRAIN}.drain_eq": equation})
        report = validate_config(data, forcing="off")
        findings[equation] = {
            (issue.severity, issue.yaml_path)
            for issue in report.issues
            if DRAIN in (issue.yaml_path or "")
        }

    asked = {("ERROR", path) for path in numbers}
    warned = {("WARNING", f"{PAVED}.{DRAIN}.drain_eq")}
    assert findings == {0: warned, 1: asked, 2: asked, 3: asked, 4: warned}


def test_a_configuration_without_surfaces_can_be_worked_on():
    """It is no more than a place so far; only the way to the engine asks for the rest."""
    place = {
        "lat": 51.5,
        "lng": 0.1,
        "alt": 40.0,
        "timezone": 0,
        "surfacearea": 100.0,
        "z": 49.0,
        "z0m_in": 1.9,
        "zdm_in": 14.2,
        "pipecapacity": 100.0,
        "runofftowater": 0.1,
    }
    simulation = SUEWSSimulation({"sites": [{"properties": place}]})
    for tstep in (600, {"ref": SURVEY}):
        simulation.update_config(
            {"model": {"control": {"tstep": tstep}}}, auto_load_forcing=False
        )
    tstep = simulation.config.model.control.tstep
    assert (tstep.value, tstep.ref.desc) == (600, "survey")

    table = simulation.config.to_df_state()
    assert table["storedrainprm"].isna().all(axis=None)
    for config in (simulation.config, SUEWSConfig.from_df_state(table)):
        with pytest.raises(ValueError, match=rf"{re.escape(PAVED)}\.{DRAIN}"):
            config_to_engine_yaml(config)


def _of_version(version, edits):
    return {**sample_with(edits), "schema_version": version}


def _migrated(data, version):
    """*data* brought to *version*, which must not change what it is given."""
    given = copy.deepcopy(data)
    migrated = SchemaMigrator().migrate(data, to_version=version)
    assert data == given
    return migrated


@pytest.mark.parametrize("block", [DRAIN, "storedrainprm"])
def test_the_migration_names_every_missing_coefficient(block):
    data = _of_version(
        "2026.6.dev14",
        {
            f"{PAVED}.{DRAIN}.drain_coef_1": ...,
            f"{COVER}.bldgs.{DRAIN}.drain_coef_2": None,
        },
    )
    data["sites"].append(copy.deepcopy(data["sites"][0]))
    surfaces = data["sites"][1]["properties"]["land_cover"]
    surfaces["grass"][DRAIN]["drain_coef_1"] = {"value": None}
    for site in data["sites"]:
        paved = site["properties"]["land_cover"]["paved"]
        paved[block] = paved.pop(DRAIN)

    given = copy.deepcopy(data)
    with pytest.raises(YamlUpgradeError) as error:
        SchemaMigrator().migrate(data, to_version="2026.6.dev15")
    assert data == given
    named = re.findall(r"(sites\[\d\])\S+cover\.(\w+)\.(\w+\.\w+)", str(error.value))
    assert named == [
        ("sites[0]", "paved", f"{DRAIN}.drain_coef_1"),
        ("sites[0]", "bldgs", f"{DRAIN}.drain_coef_2"),
        ("sites[1]", "paved", f"{DRAIN}.drain_coef_1"),
        ("sites[1]", "bldgs", f"{DRAIN}.drain_coef_2"),
        ("sites[1]", "grass", f"{DRAIN}.drain_coef_1"),
    ]


@pytest.mark.parametrize(
    "release", ["2025.10.15", "2025.11.20", "2026.1.28", "2026.4.3", "2026.6.5"]
)
def test_a_gap_in_a_released_file_is_named_too(release, tmp_path):
    """Released files reach that version by ways of their own."""
    data = yaml.safe_load((RELEASES / f"{release}.yml").read_text(encoding="utf-8"))
    paved = data["sites"][0]["properties"]["land_cover"]["paved"]
    del paved[DRAIN if DRAIN in paved else "storedrainprm"]["drain_coef_2"]
    source, target = tmp_path / "source.yml", tmp_path / "target.yml"
    source.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(YamlUpgradeError, match=rf"cover\.paved\.{DRAIN}\.drain_coef_2"):
        upgrade_yaml(source, target, from_ver=release)
    assert not target.exists()


@pytest.mark.parametrize(
    "edits",
    [
        {f"{PAVED}.{DRAIN}.drain_coef_1": {"value": 0.0, "ref": SURVEY}},
        {f"{EVERGREEN}.{DRAIN}.drain_coef_1": ...},
        {f"{COVER}.water.{DRAIN}.drain_coef_1": ...},
        {f"{PAVED}.{DRAIN}": ...},
        {f"{PAVED}.{DRAIN}": {"drain_eq": 4}},
    ],
    ids=["zero", "no area", "water", "no block", "other equation"],
)
def test_the_migration_lets_everything_else_pass(edits):
    data = _of_version("2026.6.dev14", edits)
    assert _migrated(data, "2026.6.dev15") == {**data, "schema_version": "2026.6.dev15"}


# Schema version -> the placeholder that a file loses on its way to that version.
STEPS = {
    "2026.6.dev12": f"{PAVED}.waterdist.to_soilstore",
    "2026.6.dev13": f"{STATE}.qn_surfs",
    "2026.6.dev14": f"{STATE}.dt_since_start",
}


def test_each_version_brings_its_own_change_only():
    """The versions before 2026.6.dev15 leave a missing coefficient alone."""
    old = dict(zip(STEPS.values(), (0.0, [0.0] * 7, 0.0), strict=True))
    gap = {f"{PAVED}.{DRAIN}.drain_coef_1": ...}
    before = ("2026.6.dev9", "2026.6.dev10", "2026.6.dev11")
    stages = [_of_version(version, {**old, **gap}) for version in before]
    for version, path in STEPS.items():
        del old[path]
        expected = _of_version(version, {**old, **gap})
        for stage in stages:
            assert _migrated(stage, version) == expected
        stages.append(expected)
    for stage in stages:
        with pytest.raises(YamlUpgradeError, match=r"2026\.6\.dev15.*drain_coef_1"):
            _migrated(stage, "2026.6.dev15")


@pytest.mark.parametrize("surface", ["grass", "water"])
def test_a_block_set_to_null_is_refused_by_name(surface, tmp_path):
    """Writing the configuration out ended in an ``AttributeError`` before (gh#3385)."""
    config = SUEWSConfig.from_dict(sample_with({}))
    setattr(getattr(config.sites[0].properties.land_cover, surface), DRAIN, None)
    for way_out in (
        config.validate_for_engine,
        config.to_df_state,
        lambda: config.to_yaml(tmp_path / "config.yml"),
    ):
        with pytest.raises(ValueError, match=rf"land_cover\.{surface}\.{DRAIN}\b"):
            way_out()
