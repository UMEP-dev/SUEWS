"""Tests for the ``morphology`` Phase B rule: sfr, height and FAI consistency (#753).

The kernel combines the plan fraction, height and frontal area index (FAI) of
buildings and trees into the roughness-element height zH and the total FAI
(``SUEWS_cal_RoughnessParameters`` in ``suews_phys_resist.f95``). The rule
rejects contradictions between them and warns when a supplied building FAI is
far from the value the plan geometry implies. It never changes a value.
"""

from __future__ import annotations

import copy
from functools import lru_cache
from importlib.resources import files
import math

from click.testing import CliRunner
import numpy as np
import pytest
import yaml

import supy
from supy.cmd.suews_cli import cli as suews_cli
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.type import RefValue
from supy.data_model.validation.rules.advisory import (
    BUILDING_FAI_GEOMETRY_FACTOR,
    check_building_fai_geometry_advisory,
    estimate_building_fai,
)
from supy.data_model.validation.rules.hard_invariants import (
    ROUGHNESS_ELEMENT_FIELDS,
    check_roughness_element_morphology,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

RULE_ID = "morphology"
# Findings name a field by its full path from the document root (gh#2871).
_LC = "sites[0].properties.land_cover."


@lru_cache(maxsize=1)
def _sample_text() -> str:
    return (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )


def _sample() -> dict:
    return copy.deepcopy(yaml.safe_load(_sample_text()))


def _land_cover(data: dict) -> dict:
    return data["sites"][0]["properties"]["land_cover"]


def _with_active_evergreen_trees(data: dict) -> dict:
    """Give the sample's absent evergreen trees a plan fraction, taken from paved."""
    land_cover = _land_cover(data)
    land_cover["evetr"]["sfr"]["value"] = 0.02
    land_cover["paved"]["sfr"]["value"] = 0.41
    return data


def _rule_issues(data: dict) -> list:
    report = supy.validate_config(data, mode="dev", science_fixes="suggest")
    return report, [i for i in report.issues if i.rule_id == RULE_ID]


def test_measurements_refuse_switches_before_assignment() -> None:
    """Check loaded wrappers, direct replacements and their subsequent edits."""
    data = _sample()
    data["model"]["physics"]["frontal_area_index"] = "modelled"
    cover = SUEWSConfig.from_dict(data).sites[0].properties.land_cover
    for surface, height, index, _ in ROUGHNESS_ELEMENT_FIELDS:
        block = getattr(cover, surface)
        for name in (height, index):
            measurement = getattr(block, name)
            original = measurement.value
            for switch in (True, False, np.bool_(True)):
                with pytest.raises(ValueError, match=rf"{name}.*boolean"):
                    measurement.value = switch
                assert measurement.value == pytest.approx(original)
            with pytest.raises(ValueError, match=name):
                setattr(block, name, True)
            assert getattr(block, name) is measurement
            setattr(block, name, RefValue(1.0))
            with pytest.raises(ValueError, match=name):
                getattr(block, name).value = False
            assert getattr(block, name).value == pytest.approx(1.0)


def test_numeric_text_and_unused_tree_values_keep_their_meaning() -> None:
    data = _sample()
    cover = _land_cover(data)
    cover["bldgs"]["bldgh"]["value"] = "22.0"
    cover["evetr"]["height_evergreen_tree"]["value"] = -999
    cover["evetr"]["fai_evergreen_tree"] = None

    loaded = SUEWSConfig.from_dict(data).sites[0].properties.land_cover

    assert loaded.bldgs.bldgh.value == pytest.approx(22.0)
    assert loaded.evetr.height_evergreen_tree.value == pytest.approx(-999)
    assert loaded.evetr.fai_evergreen_tree is None
    loaded.evetr.height_evergreen_tree.value = math.nan
    assert math.isnan(loaded.evetr.height_evergreen_tree.value)
    loaded.evetr.height_evergreen_tree.value = None
    assert loaded.evetr.height_evergreen_tree.value is None


def test_modelled_frontal_area_still_refuses_a_boolean_on_a_later_site() -> None:
    data = _sample()
    data["model"]["physics"]["frontal_area_index"] = "modelled"
    second = {**copy.deepcopy(data["sites"][0]), "gridiv": 2, "name": "KCL2"}
    second["properties"]["land_cover"]["dectr"]["fai_deciduous_tree"] = True
    data["sites"].append(second)

    with pytest.raises(ValueError, match=r"fai_deciduous_tree.*boolean"):
        SUEWSConfig.from_dict(data)
    report = supy.validate_config(
        data, mode="public", forcing="off", science_fixes="suggest"
    )
    (error,) = report.errors
    assert error.rule_id == "pydantic_model"
    assert error.yaml_path == "sites[1].properties.land_cover.dectr.fai_deciduous_tree"


def test_boolean_height_is_neither_missing_nor_a_one_metre_building(tmp_path) -> None:
    data = _sample()
    data["model"]["physics"].update(
        net_radiation={"spartacus": {"ldown": "air"}}, storage_heat="ehc"
    )
    _land_cover(data)["bldgs"]["bldgh"]["value"] = True
    path = tmp_path / "height.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    with pytest.raises(ValueError, match=r"bldgs\.bldgh\.value"):
        SUEWSConfig.from_yaml(path)
    result = CliRunner().invoke(
        suews_cli, ["validate", "--dry-run", "--format", "json", str(path)]
    )
    assert result.exit_code != 0, result.output
    assert _LC + "bldgs.bldgh.value" in result.output
    report = supy.validate_config(
        path, mode="public", forcing="off", science_fixes="suggest"
    )

    (error,) = report.errors
    assert error.yaml_path == _LC + "bldgs.bldgh.value"
    assert not any(
        issue.rule_id in {"forcing_height", "building_tree_heights_agree", "morphology"}
        for issue in report.issues
    )


def _morphology(surface: str, **kwargs) -> list:
    _, height_field, fai_field, label = next(
        row for row in ROUGHNESS_ELEMENT_FIELDS if row[0] == surface
    )
    params = {
        "sfr": 0.3,
        "height": 10.0,
        "fai": 0.3,
        "fai_is_read": True,
        "height_field": height_field,
        "fai_field": fai_field,
        "label": label,
        "site_name": "s",
    }
    params.update(kwargs)
    return check_roughness_element_morphology(surface, **params)


# ---------------------------------------------------------------------------
# Hard contradictions (kernel)
# ---------------------------------------------------------------------------


@pytest.mark.parametrize("surface", ["bldgs", "evetr", "dectr"])
def test_present_element_with_zero_height_is_a_violation(surface: str) -> None:
    """An element covering part of the site must stand above the ground."""
    violations = _morphology(surface, height=0.0)

    assert [v.code for v in violations] == ["value.out_of_range"]
    assert violations[0].parameter.startswith(f"{surface}.")


@pytest.mark.parametrize("surface", ["bldgs", "evetr", "dectr"])
def test_present_element_with_zero_fai_is_a_violation_when_fai_is_read(
    surface: str,
) -> None:
    """Under ``frontal_area_index: observed`` a zero FAI contradicts sfr > 0."""
    violations = _morphology(surface, fai=0.0)

    assert [v.code for v in violations] == ["value.out_of_range"]


def test_zero_fai_is_not_a_violation_when_the_model_derives_fai() -> None:
    """Under ``frontal_area_index: modelled`` the supplied FAI is not read."""
    assert _morphology("bldgs", fai=0.0, fai_is_read=False) == []


@pytest.mark.parametrize("sfr", [0.0, None])
def test_absent_element_is_not_checked(sfr: float | None) -> None:
    """The kernel ignores height and FAI of a surface with sfr = 0."""
    assert _morphology("evetr", sfr=sfr, height=0.0, fai=0.0) == []


def test_a_very_small_positive_fraction_counts_as_present() -> None:
    """The kernel keeps an element's FAI whenever sfr > 0, so no tolerance applies."""
    assert _morphology("evetr", sfr=1e-7) == []
    assert [v.code for v in _morphology("evetr", sfr=1e-7, height=0.0)] == [
        "value.out_of_range"
    ]


def test_fai_on_an_absent_element_is_left_to_the_land_cover_rule() -> None:
    """The kernel drops the FAI of a surface with sfr = 0; the land_cover rule notes it is unused."""
    assert _morphology("evetr", sfr=0.0, height=0.0, fai=0.3) == []


def test_missing_height_and_fai_are_left_to_the_land_cover_rule() -> None:
    """``None`` values are reported elsewhere, not twice."""
    assert _morphology("dectr", height=None, fai=None) == []


def test_consistent_element_passes() -> None:
    assert _morphology("bldgs") == []


# ---------------------------------------------------------------------------
# Geometry estimate and advisory (kernel)
# ---------------------------------------------------------------------------


def test_single_building_estimate_matches_the_modelled_fai_scheme() -> None:
    """n = 1 reproduces ``SQRT(sfr_surf(BldgSurf)/surfaceArea)*bldgH``."""
    height, sfr, area = 22.0, 0.38, 785000.0

    assert estimate_building_fai(height, sfr, area) == pytest.approx(
        math.sqrt(sfr / area) * height, rel=1e-15
    )


def test_estimate_for_n_square_buildings() -> None:
    """n equal squares of side L give FAI = sfr * H / L with L = sqrt(sfr * A / n)."""
    height, sfr, area, n = 22.0, 0.38, 785000.0, 150
    side = math.sqrt(sfr * area / n)

    assert estimate_building_fai(height, sfr, area, n) == pytest.approx(
        sfr * height / side, rel=1e-12
    )


def _advisory(fai: float | None, n_buildings: float | None = 150.0, **kwargs) -> list:
    params = {
        "fai": fai,
        "height": 22.0,
        "sfr": 0.38,
        "surface_area": 785000.0,
        "n_buildings": n_buildings,
        "site_name": "s",
    }
    params.update(kwargs)
    return check_building_fai_geometry_advisory(**params)


def test_fai_within_the_geometry_range_is_quiet() -> None:
    estimate = estimate_building_fai(22.0, 0.38, 785000.0, 150.0)

    assert _advisory(estimate) == []
    assert _advisory(estimate / BUILDING_FAI_GEOMETRY_FACTOR * 1.001) == []
    assert _advisory(estimate * BUILDING_FAI_GEOMETRY_FACTOR * 0.999) == []


@pytest.mark.parametrize("factor", [0.5, 2.0])
def test_fai_outside_the_geometry_range_warns_and_reports_the_estimate(
    factor: float,
) -> None:
    estimate = estimate_building_fai(22.0, 0.38, 785000.0, 150.0)

    findings = _advisory(estimate * factor)

    assert len(findings) == 1
    assert findings[0].status == "WARNING"
    assert findings[0].parameter == "bldgs.faibldg"
    assert f"{estimate:.3f}" in findings[0].message
    assert f"{estimate:.3f}" in findings[0].suggested_value


@pytest.mark.parametrize("n_buildings", [1.0, None])
def test_without_a_building_count_only_the_single_building_bound_applies(
    n_buildings: float | None,
) -> None:
    """More buildings raise the estimate, so with n unknown only a floor holds."""
    floor = estimate_building_fai(22.0, 0.38, 785000.0)

    assert _advisory(floor * 0.9, n_buildings=n_buildings)
    assert _advisory(floor * 1.1, n_buildings=n_buildings) == []
    assert _advisory(0.9, n_buildings=n_buildings) == []


def test_range_never_drops_below_the_single_building_floor() -> None:
    """With two buildings estimate / factor is under the floor; the floor wins."""
    floor = estimate_building_fai(22.0, 0.38, 785000.0)
    estimate = estimate_building_fai(22.0, 0.38, 785000.0, 2.0)
    assert estimate / BUILDING_FAI_GEOMETRY_FACTOR < floor

    assert _advisory(floor * 0.99, n_buildings=2.0)
    assert _advisory(floor * 1.01, n_buildings=2.0) == []


@pytest.mark.parametrize("missing", ["fai", "height", "sfr", "surface_area"])
def test_advisory_skips_when_geometry_is_incomplete(missing: str) -> None:
    params = {"fai": 0.01, missing: None}

    assert _advisory(**params) == []


# ---------------------------------------------------------------------------
# The rule through the public entry point
# ---------------------------------------------------------------------------


def test_sample_building_fai_warns_against_its_geometry_and_is_unchanged() -> None:
    """The bundled sample's faibldg (0.11) sits below 0.187 / 1.5."""
    data = _sample()

    report, issues = _rule_issues(data)

    assert [(i.severity, i.yaml_path) for i in issues] == [
        ("WARNING", _LC + "bldgs.faibldg")
    ]
    assert "0.187" in issues[0].message
    assert report.verdict == "config_runnable"
    assert not issues[0].applied_fix
    assert _land_cover(data)["bldgs"]["faibldg"]["value"] == pytest.approx(0.11)


@pytest.mark.parametrize(
    ("surface", "field", "code"),
    [
        ("bldgs", "bldgh", "value.out_of_range"),
        ("evetr", "height_evergreen_tree", "value.out_of_range"),
        ("dectr", "height_deciduous_tree", "value.out_of_range"),
        ("bldgs", "faibldg", "value.out_of_range"),
        ("evetr", "fai_evergreen_tree", "value.out_of_range"),
        ("dectr", "fai_deciduous_tree", "value.out_of_range"),
    ],
)
def test_zero_height_or_fai_on_an_active_surface_blocks(
    surface: str, field: str, code: str
) -> None:
    data = _with_active_evergreen_trees(_sample())
    _land_cover(data)[surface][field]["value"] = 0.0

    report, issues = _rule_issues(data)

    errors = [i for i in issues if i.severity == "ERROR"]
    assert [(i.rule_id, i.yaml_path) for i in errors] == [
        (RULE_ID, f"{_LC}{surface}.{field}")
    ]
    assert any(e.rule_id == RULE_ID for e in report.errors)
    # A zero bldgh or faibldg suppresses the building geometry warning; a
    # contradiction on the trees leaves it in place.
    warnings = [i.yaml_path for i in issues if i.severity == "WARNING"]
    assert warnings == ([] if surface == "bldgs" else [_LC + "bldgs.faibldg"])


def test_sample_absent_evergreen_trees_are_quiet() -> None:
    """evetr.sfr = 0 in the sample; its FAI of 0.3 and its height are not checked."""
    data = _sample()
    evetr = _land_cover(data)["evetr"]
    assert evetr["sfr"]["value"] == pytest.approx(0.0)
    assert evetr["fai_evergreen_tree"]["value"] == pytest.approx(0.3)
    evetr["height_evergreen_tree"]["value"] = 0.0

    _, issues = _rule_issues(data)

    assert not [i for i in issues if (i.yaml_path or "").startswith(_LC + "evetr.")]


def test_modelled_fai_skips_the_fai_checks_but_not_the_height_check() -> None:
    data = _sample()
    data["model"]["physics"]["frontal_area_index"] = "modelled"
    bldgs = _land_cover(data)["bldgs"]
    bldgs["faibldg"]["value"] = 0.0
    bldgs["bldgh"]["value"] = 0.0

    _, issues = _rule_issues(data)

    assert [(i.severity, i.yaml_path) for i in issues] == [
        ("ERROR", _LC + "bldgs.bldgh")
    ]


@pytest.mark.parametrize(
    ("surface", "field"),
    [
        ("bldgs", "bldgh"),
        ("evetr", "height_evergreen_tree"),
        ("dectr", "height_deciduous_tree"),
    ],
)
def test_negative_height_on_an_active_surface_blocks(surface: str, field: str) -> None:
    data = _with_active_evergreen_trees(_sample())
    _land_cover(data)[surface][field]["value"] = -5.0

    _, issues = _rule_issues(data)

    errors = [(i.rule_id, i.yaml_path) for i in issues if i.severity == "ERROR"]
    assert errors == [(RULE_ID, f"{_LC}{surface}.{field}")]


def test_contradiction_blocks_through_the_cli_and_apply_changes_nothing(
    tmp_path,
) -> None:
    """The public CLI reports the error; ``--science-fixes apply`` leaves the file alone."""
    data = _sample()
    _land_cover(data)["dectr"]["height_deciduous_tree"]["value"] = 0.0
    path = tmp_path / "zero_height.yml"
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    before = path.read_bytes()

    result = CliRunner().invoke(
        suews_cli, ["validate", "--dry-run", "--format", "json", str(path)]
    )
    report = supy.validate_config(path, forcing="off", science_fixes="apply")

    assert result.exit_code != 0, result.output
    assert "dectr.height_deciduous_tree" in result.output
    assert RULE_ID in result.output
    morphology = [i for i in report.issues if i.rule_id == RULE_ID]
    assert [(i.severity, i.yaml_path) for i in morphology if i.severity == "ERROR"] == [
        ("ERROR", _LC + "dectr.height_deciduous_tree")
    ]
    assert not any(i.applied_fix for i in morphology)
    assert path.read_bytes() == before


def test_config_object_input_is_checked_and_the_constructor_bypass_holds() -> None:
    """A ``SUEWSConfig`` built from the YAML loads; ``validate_config`` on it still blocks.

    The constructor does not run Phase B rules, so the contradiction is only
    reported when the validator runs (the documented bypass).
    """
    data = _sample()
    _land_cover(data)["bldgs"]["bldgh"]["value"] = 0.0

    config = SUEWSConfig.from_dict(data)
    report = supy.validate_config(config, mode="dev")

    errors = [
        (i.rule_id, i.yaml_path)
        for i in report.issues
        if i.rule_id == RULE_ID and i.severity == "ERROR"
    ]
    assert errors == [(RULE_ID, _LC + "bldgs.bldgh")]
