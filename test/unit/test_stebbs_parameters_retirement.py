"""Retirement of ``model.physics.stebbs.parameters`` / ``parameter_source`` (gh#2694).

The kernel executes YAML building parameters identically regardless of whether
``default`` or ``provided`` was selected, so schema ``2026.6.dev28`` retires
``model.physics.stebbs.parameters`` (and its public alias ``parameter_source``):

- ``StebbsPhysics`` no longer declares ``parameters``, and ``sample_config.yml``
  omits both spellings.
- Migration to ``2026.6.dev28`` drops either spelling with a log line (including
  same-version cleanup), preserves it when targeting ``<= 2026.6.dev27``, and
  rejects simultaneous ``parameters`` + ``parameter_source`` clashes.
- Loading an older-labelled YAML converts it in memory with a notice; unlabelled
  and current-labelled configs reject both retired keys strictly.
- Legacy ``df_state`` ``stebbsmethod`` codes ``1`` and ``2`` both map to
  ``stebbs.enabled = True`` (and export back as ``1``).
- All eight STEBBS checks run whenever STEBBS is enabled (including legacy flat
  ``stebbs: 2``), and finite scheduled setpoint bounds (heating >= 30 degC,
  cooling <= 15 degC) warn instead of blocking while invalid/non-numeric/missing
  entries stay ``ERROR``.
"""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files
import json
import logging
from pathlib import Path

from click.testing import CliRunner
import jsonschema
from pydantic import ValidationError
import pytest
import yaml

import supy
from supy.cmd.schema_cli import validate_file_against_schema
from supy.cmd.suews_cli import cli
from supy.data_model import SUEWSConfig
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, SchemaMigrator
from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.core.model import ModelPhysics, StebbsPhysics
from supy.data_model.validation.catalogue.rules_core import ValidationContext
from supy.data_model.validation.catalogue.stebbs_rules import (
    check_archetype_properties,
    check_daylight_control,
    check_internal_shading,
    check_occupants_metabolism,
    check_profiles,
    check_stebbs_properties,
    validate_model_option_setpoint,
)
from supy.data_model.validation.pipeline.patches import (
    detect_wwr_same_surface_contradictions,
    plan_stebbsmethod_wwr_patches,
)
from supy.util.converter.yaml_upgrade import YamlUpgradeError, upgrade_yaml

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-MIGRATE", "C-SCHEMA"),
]


def _load_sample_raw() -> dict:
    text = (
        files("supy")
        .joinpath("sample_data", "sample_config.yml")
        .read_text(encoding="utf-8")
    )
    return yaml.safe_load(text)


def _dev27_with_key(key: str = "parameter_source", value: object = "provided") -> dict:
    cfg = _load_sample_raw()
    cfg["schema_version"] = "2026.6.dev27"
    cfg["model"]["physics"]["stebbs"][key] = value
    return cfg


def _full_144_profile(value: object) -> dict[str, dict[str, object]]:
    day = {str(i): value for i in range(1, 145)}
    return {"working_day": dict(day), "holiday": dict(day)}


def test_stebbs_physics_and_sample_no_longer_declare_parameters() -> None:
    assert "parameters" not in StebbsPhysics.model_fields
    stebbs = _load_sample_raw()["model"]["physics"]["stebbs"]
    assert "parameters" not in stebbs
    assert "parameter_source" not in stebbs


@pytest.mark.parametrize(
    ("key", "value"),
    [
        ("parameters", "default"),
        ("parameters", "provided"),
        ("parameters", {"value": 2}),
        ("parameter_source", "default"),
        ("parameter_source", "provided"),
    ],
)
def test_dev27_to_current_migration_drops_retired_key_with_log(
    key: str, value: object, capsys
) -> None:
    migrator = SchemaMigrator()
    capsys.readouterr()

    migrated = migrator.migrate(
        deepcopy(_dev27_with_key(key, value)), to_version=CURRENT_SCHEMA_VERSION
    )
    err = capsys.readouterr().err

    assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION
    stebbs = migrated["model"]["physics"]["stebbs"]
    assert "parameters" not in stebbs
    assert "parameter_source" not in stebbs
    assert f"dropped {key!r}" in err
    assert "gh#2694" in err
    SUEWSConfig.from_dict(migrated)

    # Re-migrating an already-current file is a silent no-op.
    capsys.readouterr()
    remigrated = migrator.migrate(deepcopy(migrated), to_version=CURRENT_SCHEMA_VERSION)
    assert remigrated == migrated
    assert "gh#2694" not in capsys.readouterr().err


def test_older_source_keeps_parameters_for_dev27_and_drops_for_current() -> None:
    cfg = _dev27_with_key("parameters", "provided")
    cfg["schema_version"] = "2026.6.dev26"

    to_dev27 = SchemaMigrator().migrate(deepcopy(cfg), to_version="2026.6.dev27")
    to_current = SchemaMigrator().migrate(
        deepcopy(cfg), to_version=CURRENT_SCHEMA_VERSION
    )

    assert to_dev27["schema_version"] == "2026.6.dev27"
    assert to_dev27["model"]["physics"]["stebbs"]["parameters"] == "provided"
    assert to_current["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "parameters" not in to_current["model"]["physics"]["stebbs"]


def test_dev24_flat_stebbs_provided_preserves_dev27_and_drops_at_current() -> None:
    cfg = _load_sample_raw()
    cfg["schema_version"] = "2026.6.dev24"
    cfg["model"]["physics"]["stebbs"] = 2

    to_dev27 = SchemaMigrator().migrate(deepcopy(cfg), to_version="2026.6.dev27")
    to_current = SchemaMigrator().migrate(
        deepcopy(cfg), to_version=CURRENT_SCHEMA_VERSION
    )

    assert to_dev27["model"]["physics"]["stebbs"]["enabled"] == {"value": True}
    assert to_dev27["model"]["physics"]["stebbs"]["parameters"] == {"value": 2}
    assert to_current["model"]["physics"]["stebbs"]["enabled"] == {"value": True}
    assert "parameters" not in to_current["model"]["physics"]["stebbs"]


def test_simultaneous_parameters_and_parameter_source_rejected() -> None:
    cfg = _dev27_with_key("parameters", "default")
    cfg["model"]["physics"]["stebbs"]["parameter_source"] = "provided"

    with pytest.raises(YamlUpgradeError):
        SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)


def test_same_version_migration_and_cli_drop_retired_key(
    tmp_path: Path, capsys
) -> None:
    cfg = _load_sample_raw()
    cfg["model"]["physics"]["stebbs"]["parameter_source"] = "default"
    before = deepcopy(cfg)
    capsys.readouterr()

    migrated = SchemaMigrator().migrate(cfg, to_version=CURRENT_SCHEMA_VERSION)
    assert cfg == before
    assert "parameter_source" not in migrated["model"]["physics"]["stebbs"]
    assert "dropped 'parameter_source'" in capsys.readouterr().err

    source = tmp_path / "site.yml"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    result = CliRunner().invoke(
        cli, ["schema", "--quiet", "migrate", str(source)], terminal_width=240
    )
    assert result.exit_code == 0, result.output
    target = source.with_suffix(".migrated.yml")
    assert target.is_file(), result.output
    written = yaml.safe_load(target.read_text(encoding="utf-8"))
    assert written["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "parameter_source" not in written["model"]["physics"]["stebbs"]

    upgraded = tmp_path / "upgraded.yml"
    upgrade_yaml(source, upgraded)
    upgraded_data = yaml.safe_load(upgraded.read_text(encoding="utf-8"))
    assert "parameter_source" not in upgraded_data["model"]["physics"]["stebbs"]


@pytest.mark.parametrize("key", ["parameters", "parameter_source"])
def test_loading_older_labelled_config_converts_and_drops_key(
    key: str, caplog, monkeypatch
) -> None:
    cfg = _dev27_with_key(key, "provided")
    supy_logger = logging.getLogger("SuPy")
    monkeypatch.setattr(supy_logger, "propagate", True)

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        config = SUEWSConfig.from_dict(cfg)

    assert "converted in memory" in caplog.text
    assert key in caplog.text
    stebbs_dump = config.model.physics.stebbs.model_dump()
    assert "parameters" not in stebbs_dump
    assert not hasattr(config.model.physics.stebbs, "parameters")


@pytest.mark.parametrize("label", [None, pytest.param(CURRENT_SCHEMA_VERSION, id="current")])
@pytest.mark.parametrize("key", ["parameters", "parameter_source"])
def test_strict_loader_rejects_retired_key_without_older_label(
    label: str | None, key: str
) -> None:
    cfg = _load_sample_raw()
    if label is None:
        cfg.pop("schema_version")
    cfg["model"]["physics"]["stebbs"][key] = "default"

    with pytest.raises(ValueError, match=key):
        SUEWSConfig.from_dict(cfg)


@pytest.mark.parametrize(
    ("flat", "named"),
    [
        ({"stebbsmethod": 0, "rcmethod": "TBD"}, "stebbsmethod"),
        ({"stebbs": "none", "rcmethod": {"value": "TBD"}}, "rcmethod"),
        ({"stebbs": {"value": 0}, "outer_cap_fraction": -999}, "outer_cap_fraction"),
    ],
)
def test_strict_loader_names_a_flat_stebbs_switch(flat: dict, named: str) -> None:
    cfg = _load_sample_raw()
    del cfg["model"]["physics"]["stebbs"]
    cfg["model"]["physics"].update(flat)

    with pytest.raises(ValueError, match=named):
        SUEWSConfig.from_dict(cfg)


def test_validate_dry_run_converts_older_file_with_retired_key(
    tmp_path: Path,
) -> None:
    clean = _load_sample_raw()
    stale = _dev27_with_key("parameter_source", "default")
    clean_path = tmp_path / "clean.yml"
    stale_path = tmp_path / "stale.yml"
    clean_path.write_text(yaml.safe_dump(clean, sort_keys=False), encoding="utf-8")
    stale_path.write_text(yaml.safe_dump(stale, sort_keys=False), encoding="utf-8")

    runner = CliRunner()
    clean_res = runner.invoke(
        cli,
        [
            "validate",
            "--dry-run",
            "--format",
            "json",
            str(clean_path),
        ],
    )
    stale_res = runner.invoke(
        cli,
        [
            "validate",
            "--dry-run",
            "--format",
            "json",
            str(stale_path),
        ],
    )

    assert stale_res.exit_code == clean_res.exit_code
    clean_env = json.loads(clean_res.stdout)
    stale_env = json.loads(stale_res.stdout)
    assert stale_env["errors"] == clean_env["errors"]
    assert stale_env["data"]["is_valid"] == clean_env["data"]["is_valid"]


def test_schema_exports_keep_parameters_before_dev28_only(tmp_path: Path) -> None:
    dev27 = generate_json_schema("2026.6.dev27")
    current = generate_json_schema(CURRENT_SCHEMA_VERSION)

    assert "parameters" in dev27["$defs"]["StebbsPhysics"]["properties"]
    assert "parameters" not in current["$defs"]["StebbsPhysics"]["properties"]

    field_schema = {
        "$defs": dev27["$defs"],
        **dev27["$defs"]["StebbsPhysics"]["properties"]["parameters"],
    }
    for value in (1, 2, {"value": 1}, {"value": 2}):
        jsonschema.Draft202012Validator(field_schema).validate(value)

    dev27_cfg = _dev27_with_key("parameters", 1)
    without_key = deepcopy(dev27_cfg)
    del without_key["model"]["physics"]["stebbs"]["parameters"]
    diagnostics = []
    for name, payload in (("with.yml", dev27_cfg), ("without.yml", without_key)):
        path = tmp_path / name
        path.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")
        diagnostics.append(
            validate_file_against_schema(path, schema_version="2026.6.dev27")
        )
    assert diagnostics[0] == diagnostics[1]

    assert "StebbsParameterSource" in dev27["$defs"]
    assert "RefValue_StebbsParameterSource_" in dev27["$defs"]
    assert "parameter_source" not in current["$defs"]["StebbsPhysics"]["properties"]
    assert "StebbsParameterSource" not in current["$defs"]
    assert "RefValue_StebbsParameterSource_" not in current["$defs"]

    for retired in ("parameters", "parameter_source"):
        with pytest.raises(ValidationError, match=retired):
            StebbsPhysics.model_validate({"enabled": True, retired: 1})


@pytest.mark.parametrize(
    ("legacy_code", "expected_enabled", "expected_exported"),
    [
        (0, False, 0),
        (1, True, 1),
        (2, True, 1),
    ],
)
def test_legacy_table_stebbsmethod_maps_1_and_2_to_enabled(
    legacy_code: int, expected_enabled: bool, expected_exported: int
) -> None:
    base_df = ModelPhysics().to_df_state(1)
    base_df.loc[1, ("stebbsmethod", "0")] = legacy_code

    reconstructed = ModelPhysics.from_df_state(base_df, 1)
    assert reconstructed.stebbs.enabled.value is expected_enabled
    assert not hasattr(reconstructed.stebbs, "parameters")

    exported = reconstructed.to_df_state(1)
    assert int(exported.loc[1, ("stebbsmethod", "0")]) == expected_exported


@pytest.mark.parametrize(
    "stebbs_block",
    [
        {"enabled": True, "capacitance": "default", "setpoint": "constant"},
        2,
    ],
    ids=["nested_enabled", "legacy_flat_code_2"],
)
def test_all_eight_stebbs_checks_apply_whenever_stebbs_enabled(
    stebbs_block: object,
) -> None:
    cfg = _load_sample_raw()
    cfg["model"]["physics"]["net_radiation"] = {"spartacus": {"ldown": "air"}}
    cfg["model"]["physics"]["stebbs"] = deepcopy(stebbs_block)

    props = cfg["sites"][0]["properties"]
    arch = props["building_archetype"]
    stebbs_props = props["stebbs"]

    # 1. archetype_properties: SW sum != 1
    c1 = deepcopy(cfg)
    c1["sites"][0]["properties"]["building_archetype"]["reflectivity_wall_external"] = (
        0.5
    )
    c1["sites"][0]["properties"]["building_archetype"]["absorptivity_wall_external"] = (
        0.5
    )
    c1["sites"][0]["properties"]["building_archetype"][
        "transmissivity_wall_external"
    ] = 0.5
    assert any(
        r.status == "ERROR"
        for r in check_archetype_properties(ValidationContext(yaml_data=c1))
    )

    # 2. occupants_metabolism: occupants == 0 with nonzero metabolism
    c2 = deepcopy(cfg)
    c2["sites"][0]["properties"]["building_archetype"]["occupants"] = 0.0
    c2["sites"][0]["properties"]["building_archetype"]["profile_metabolism"] = {
        "working_day": {"1": 100.0},
        "holiday": {"1": 0.0},
    }
    assert any(
        r.status == "ERROR"
        for r in check_occupants_metabolism(ValidationContext(yaml_data=c2))
    )

    # 3. daylight_control: invalid flag
    c3 = deepcopy(cfg)
    c3["sites"][0]["properties"]["stebbs"]["daylight_control"] = 9
    assert any(
        r.status == "ERROR"
        for r in check_daylight_control(ValidationContext(yaml_data=c3))
    )

    # 4. internal_shading: invalid mode
    c4 = deepcopy(cfg)
    c4["sites"][0]["properties"]["stebbs"]["internal_shading"] = 9
    assert any(
        r.status == "ERROR"
        for r in check_internal_shading(ValidationContext(yaml_data=c4))
    )

    # 5. stebbs_props: profile_flow_hot_water above 1
    c5 = deepcopy(cfg)
    c5["sites"][0]["properties"]["stebbs"]["profile_flow_hot_water"] = {
        "working_day": {"1": 2.0},
        "holiday": {"1": 0.0},
    }
    assert any(
        r.status == "ERROR"
        for r in check_stebbs_properties(ValidationContext(yaml_data=c5))
    )

    # 6. setpoint: missing scalar heating setpoint when setpoint == 0
    if isinstance(stebbs_block, dict):
        c6 = deepcopy(cfg)
        c6["sites"][0]["properties"]["building_archetype"][
            "setpoint_temperature_heating_air"
        ] = None
        assert any(
            r.status == "ERROR"
            for r in validate_model_option_setpoint(ValidationContext(yaml_data=c6))
        )

    # 7. wwr_wall_window_cleanup + contradiction detection
    c7 = deepcopy(cfg)
    c7["sites"][0]["properties"]["building_archetype"]["ratio_window_to_wall"] = 1.0
    assert plan_stebbsmethod_wwr_patches(c7).patches
    if isinstance(c7["model"]["physics"]["stebbs"], dict):
        c7["model"]["physics"]["stebbs"]["same_albedo_wall"] = "enabled"
        assert detect_wwr_same_surface_contradictions(c7)

    # 8. SPARTACUS building height (nested enabled config)
    if isinstance(stebbs_block, dict):
        c8 = deepcopy(cfg)
        c8["model"]["physics"]["storage_heat"] = "stebbs"
        c8["sites"][0]["properties"]["land_cover"]["bldgs"]["bldgh"] = 15.0
        c8["sites"][0]["properties"]["vertical_layers"]["nlayer"] = 2
        c8["sites"][0]["properties"]["vertical_layers"]["height"] = [0.0, 10.0, 20.0]
        c8["sites"][0]["properties"]["building_archetype"]["archetype_height"] = 50.0
        with pytest.raises(
            ValueError, match=r"archetype_height=50\.0 exceeding SPARTACUS domain top"
        ):
            SUEWSConfig.from_dict(c8)

    # Control: disabled STEBBS triggers none of the catalogue rules or WWR patches.
    off = deepcopy(c1)
    off["model"]["physics"]["stebbs"] = {
        "enabled": False,
        "capacitance": 0,
        "setpoint": 0,
    }
    off["sites"][0]["properties"]["building_archetype"]["ratio_window_to_wall"] = 1.0
    assert check_archetype_properties(ValidationContext(yaml_data=off)) == []
    assert plan_stebbsmethod_wwr_patches(off).patches == []
    _ = arch, stebbs_props


def test_setpoint_scheduled_bounds_warn_while_invalid_values_error() -> None:
    cfg = _load_sample_raw()
    cfg["model"]["physics"]["stebbs"] = {"enabled": True, "setpoint": 2}
    arch = cfg["sites"][0]["properties"]["building_archetype"]

    # Finite unusual temperatures (>= 30 heating, <= 15 cooling) -> WARNING only.
    arch["profile_setpoint_temperature_heating_air"] = _full_144_profile(32.5)
    arch["profile_setpoint_temperature_cooling_air"] = _full_144_profile(12.0)
    results = validate_model_option_setpoint(ValidationContext(yaml_data=cfg))
    assert results
    assert all(r.status == "WARNING" for r in results)
    params = {r.parameter for r in results}
    assert params == {
        "profile_setpoint_temperature_heating_air",
        "profile_setpoint_temperature_cooling_air",
    }

    # Exact boundary values (30.0 heating, 15.0 cooling) also warn.
    arch["profile_setpoint_temperature_heating_air"] = _full_144_profile(30.0)
    arch["profile_setpoint_temperature_cooling_air"] = _full_144_profile(15.0)
    boundary_results = validate_model_option_setpoint(ValidationContext(yaml_data=cfg))
    assert len(boundary_results) == 2
    assert all(r.status == "WARNING" for r in boundary_results)

    # Non-numeric, boolean, and non-finite entries remain ERROR.
    for bad_val in ("hot", True, float("nan"), float("inf")):
        bad_cfg = deepcopy(cfg)
        bad_arch = bad_cfg["sites"][0]["properties"]["building_archetype"]
        bad_arch["profile_setpoint_temperature_heating_air"] = _full_144_profile(20.0)
        bad_arch["profile_setpoint_temperature_cooling_air"] = _full_144_profile(25.0)
        bad_arch["profile_setpoint_temperature_heating_air"]["working_day"]["1"] = (
            bad_val
        )
        bad_arch["profile_setpoint_temperature_cooling_air"]["holiday"]["144"] = bad_val
        context = ValidationContext(yaml_data=bad_cfg)
        assert not validate_model_option_setpoint(context)
        bad_results = check_profiles(context)
        assert len(bad_results) == 2
        assert {r.parameter for r in bad_results} == {
            "building_archetype.profile_setpoint_temperature_heating_air.working_day.1",
            "building_archetype.profile_setpoint_temperature_cooling_air.holiday.144",
        }
        assert all(r.status == "ERROR" for r in bad_results)


def _load_stebbs_fixture_raw() -> dict:
    fixture = (
        Path(__file__).resolve().parents[1]
        / "fixtures"
        / "data_test"
        / "stebbs_test"
        / "sample_config.yml"
    )
    return yaml.safe_load(fixture.read_text(encoding="utf-8"))


def test_validate_config_scheduled_setpoint_bounds_warn_without_blocking(
    tmp_path: Path,
) -> None:
    """Public validate_config witness for scheduled setpoint warnings vs errors."""
    base = _load_stebbs_fixture_raw()
    base["model"]["physics"]["stebbs"]["setpoint"] = {"value": "scheduled"}

    # Finite boundary temperatures (30.0 degC heating, 15.0 degC cooling) warn
    # without blocking config_runnable readiness.
    warn_cfg = deepcopy(base)
    warn_arch = warn_cfg["sites"][0]["properties"]["building_archetype"]
    warn_arch["profile_setpoint_temperature_heating_air"] = _full_144_profile(30.0)
    warn_arch["profile_setpoint_temperature_cooling_air"] = _full_144_profile(15.0)
    warn_path = tmp_path / "scheduled_warn.yml"
    warn_path.write_text(yaml.safe_dump(warn_cfg, sort_keys=False), encoding="utf-8")

    warn_report = supy.validate_config(warn_path, mode="dev", forcing="off")
    assert warn_report.is_valid, warn_report.to_text()
    assert warn_report.is_config_runnable, warn_report.to_text()
    assert warn_report.verdict == "config_runnable"
    assert not warn_report.has_errors
    warning_issues = [i for i in warn_report.issues if i.severity == "WARNING"]
    assert any(
        "profile_setpoint_temperature_heating_air"
        in f"{i.yaml_path or ''} {i.code} {i.message}"
        for i in warning_issues
    ), warning_issues
    assert any(
        "profile_setpoint_temperature_cooling_air"
        in f"{i.yaml_path or ''} {i.code} {i.message}"
        for i in warning_issues
    ), warning_issues

    # Boolean, non-finite, and missing profile slices remain blocking errors.
    bad_cases: list[tuple[str, object]] = [
        ("bool", True),
        ("nan", float("nan")),
        ("missing_slice", None),
    ]
    for label, mutation in bad_cases:
        bad_cfg = deepcopy(base)
        bad_arch = bad_cfg["sites"][0]["properties"]["building_archetype"]
        bad_arch["profile_setpoint_temperature_heating_air"] = _full_144_profile(20.0)
        bad_arch["profile_setpoint_temperature_cooling_air"] = _full_144_profile(25.0)
        if label == "missing_slice":
            del bad_arch["profile_setpoint_temperature_heating_air"]["working_day"][
                "144"
            ]
        else:
            bad_arch["profile_setpoint_temperature_heating_air"]["working_day"]["1"] = (
                mutation
            )
        bad_path = tmp_path / f"scheduled_bad_{label}.yml"
        bad_path.write_text(yaml.safe_dump(bad_cfg, sort_keys=False), encoding="utf-8")

        bad_report = supy.validate_config(bad_path, mode="dev", forcing="off")
        assert not bad_report.is_valid, (label, bad_report.to_text())
        assert bad_report.verdict == "cannot_run", (label, bad_report.verdict)
        assert any(i.severity == "ERROR" for i in bad_report.issues), (
            label,
            bad_report.issues,
        )

    # Active STEBBS physically inconsistent input stays a blocking ERROR.
    inconsistent_cfg = deepcopy(base)
    inconsistent_cfg["model"]["physics"]["stebbs"]["setpoint"] = {"value": "constant"}
    inconsistent_cfg["sites"][0]["properties"]["building_archetype"][
        "ratio_building_footprint"
    ] = {"value": 1.5}
    inconsistent_path = tmp_path / "stebbs_inconsistent.yml"
    inconsistent_path.write_text(
        yaml.safe_dump(inconsistent_cfg, sort_keys=False), encoding="utf-8"
    )
    inconsistent_report = supy.validate_config(
        inconsistent_path, mode="dev", forcing="off"
    )
    assert not inconsistent_report.is_valid, inconsistent_report.to_text()
    assert inconsistent_report.verdict == "cannot_run"
    assert any(i.severity == "ERROR" for i in inconsistent_report.issues)
