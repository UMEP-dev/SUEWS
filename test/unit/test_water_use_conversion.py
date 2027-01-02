"""Observed water use from releases that read ``Wuh`` in m3 (``suews convert``)."""

from copy import deepcopy
import json
from pathlib import Path
import re
import shutil

import click
from click.testing import CliRunner
import pandas as pd
import pytest
from quick_yaml import read_yaml
import yaml

from supy._env import trv_supy_module
from supy.cmd.suews_cli import cli
from supy.cmd.table_converter import convert_table_cmd
from supy.data_model.core.config import SUEWSConfig
from supy.util.converter.df_state import load_df_state_file
from supy.util.converter.soil_forcing import convert_soil_observation_files
from supy.util.converter.water_use_forcing import depths_from_state
from supy.util.converter.yaml import convert_to_yaml
from supy.util.converter.yaml_upgrade import (
    YamlUpgradeError,
    capture_upgrade_log,
    migrate_document,
    upgrade_yaml,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-ERROR", "C-MIGRATE"),
]
FIXTURES = Path(__file__).parents[1] / "fixtures"
SAMPLE = trv_supy_module / "sample_data" / "sample_config.yml"
RELEASE = FIXTURES / "release_configs" / "2026.6.5.yml"
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
HEADER = (
    "iy id it imin qn qh qe qs qf U RH Tair pres rain kdown snow ldown fcld "
    "Wuh xsmd lai kdiff kdir wdir"
)
FILL = "-999 -999 -999 -999 -999 2 65 20 101.3 0 500 -999 -999 -999"
VOLUMES = ("0", "1000", "-999", "250.5")


def _forcing(volumes=VOLUMES, header=HEADER):
    rows = [
        f"2012 182 {hour} 0 {FILL} {volume} -999 -999 -999 -999 -999"
        for hour, volume in enumerate(volumes, start=1)
    ]
    return "\n".join([header, *rows] if header else rows) + "\n"


@pytest.fixture(scope="module")
def release_config():
    return read_yaml(RELEASE.read_text(encoding="utf-8"))


@pytest.fixture
def observed(release_config):
    """A 2026.6.5 site of 50,000 m2 that irrigates grass fully and water by half."""
    cfg = deepcopy(release_config)
    cfg["model"]["physics"]["water_use"] = {"value": 1}
    properties = cfg["sites"][0]["properties"]
    properties["surfacearea"] = {"value": 50000.0}
    fractions = dict(zip(SURFACES, (0.3, 0.2, 0.0, 0.1, 0.2, 0.0, 0.2)))
    for name, fraction in fractions.items():
        surface = properties["land_cover"][name]
        surface["sfr"] = {"value": fraction}
        surface["irrigation_fraction"] = {
            "value": {"grass": 1.0, "water": 0.5}.get(name, 0.0)
        }
    return cfg


def _convert(folder, cfg, forcing=None, **options):
    source, table = folder / "old.yml", folder / "old.txt"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    table.write_text(_forcing() if forcing is None else forcing, encoding="utf-8")
    new = folder / "new"
    report = convert_soil_observation_files(
        source,
        table,
        new / "config.yml",
        new / "forcing.txt",
        new / "manifest.json",
        **options,
    )
    return report, new


def _read_text_without(text, name):
    rows = [line.split() for line in text.splitlines()]
    drop = rows[0].index(name)
    return "\n".join(" ".join(r[:drop] + r[drop + 1 :]) for r in rows) + "\n"


def _new(folder, name):
    (folder / name).mkdir()
    return folder / name


def _read(path):
    return pd.read_csv(path, sep=r"\s+")


def test_configuration_alone_is_refused(tmp_path, observed):
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    source.write_text(yaml.safe_dump(observed), encoding="utf-8")
    with pytest.raises(YamlUpgradeError, match=r"Wuh in m3.*--forcing forcing\.txt"):
        upgrade_yaml(source, target)
    assert not target.exists()
    with pytest.raises(YamlUpgradeError, match="Wuh in m3"):
        migrate_document(observed, "2026.6.5")


@pytest.mark.parametrize(
    "selector", [1, {"value": 1}, "observed", "1", True, {"value": True}]
)
@pytest.mark.parametrize("name", ["water_use", "waterusemethod"])
def test_every_spelling_of_the_selector_is_refused(observed, name, selector):
    physics = observed["model"]["physics"]
    del physics["water_use"]
    physics[name] = selector
    with pytest.raises(YamlUpgradeError, match="Wuh in m3"):
        migrate_document(observed, "2026.6.5")


def test_loading_an_old_file_is_refused(observed):
    with pytest.raises(ValueError, match="Wuh in m3"):
        SUEWSConfig.model_validate(observed)


def test_modelled_water_use_still_converts_alone(tmp_path, observed):
    observed["model"]["physics"]["water_use"] = {"value": 0}
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    source.write_text(yaml.safe_dump(observed), encoding="utf-8")
    upgrade_yaml(source, target)
    assert target.exists()


@pytest.mark.parametrize(
    "schema, warned", [("2026.6.dev2", True), ("2026.6.dev3", False)]
)
def test_only_the_schema_of_the_change_is_uncertain(observed, schema, warned):
    with capture_upgrade_log(warnings_only=True) as messages:
        migrate_document(observed, schema)
    assert any("unit of Wuh changed" in message for message in messages) is warned


def test_pair_keeps_the_depth_of_every_surface(tmp_path, observed):
    report, new = _convert(tmp_path, observed)
    table = _read(new / "forcing.txt")
    # Grass 0.2 and half of water 0.2 share the water: 0.3 * 50000 = 15000 m2.
    # 1000 m3 is then 66.67 mm there, all of it on grass and half on water.
    row = table.iloc[1]
    assert row["Wuh"] == pytest.approx(20.0)
    assert row["wuh_grass"] == pytest.approx(200 / 3)
    assert row["wuh_water"] == pytest.approx(100 / 3)
    others = [f"wuh_{name}" for name in SURFACES if name not in {"grass", "water"}]
    assert (row[others] == 0).all()
    wuh = [name for name in table if name.lower().startswith("wuh")]
    assert (table.loc[0, wuh] == 0).all()
    assert (table.loc[2, wuh] == -999).all()
    assert table.loc[3, "Wuh"] == pytest.approx(5.01)

    converted = yaml.safe_load((new / "config.yml").read_text(encoding="utf-8"))
    assert converted["model"]["physics"]["water_use"] == "observed"
    manifest = json.loads((new / "manifest.json").read_text(encoding="utf-8"))
    assert manifest["water_use"]["mm_per_m3"]["Wuh"] == pytest.approx(0.02)
    assert report["completed"] is True
    SUEWSConfig.from_yaml(new / "config.yml")


def test_manifest_records_the_uncertain_unit(tmp_path, observed):
    observed["schema_version"] = "2026.6.dev2"
    report, _ = _convert(tmp_path, observed)
    assert any("unit of Wuh changed" in message for message in report["warnings"])


def test_pair_keeps_every_other_column(tmp_path, observed):
    _, new = _convert(tmp_path, observed)
    before, after = _read(tmp_path / "old.txt"), _read(new / "forcing.txt")
    after = after.rename(columns={"sm": "xsmd"})
    kept = [name for name in before if name != "Wuh"]
    pd.testing.assert_frame_equal(before[kept], after[kept])


def test_forcing_without_a_soil_column_converts(tmp_path, observed):
    table = _read_text_without(_forcing(), "xsmd")
    _, new = _convert(tmp_path, observed, table)
    after = _read(new / "forcing.txt")
    assert after["Wuh"].iloc[1] == pytest.approx(20.0)
    assert "sm" not in after


def test_forcing_without_a_header_gets_one(tmp_path, observed):
    _, new = _convert(
        tmp_path, observed, _forcing(header=None), source_contract="1.0.0"
    )
    after = _read(new / "forcing.txt")
    assert len(after) == len(VOLUMES)
    assert after["wuh_grass"].iloc[1] == pytest.approx(200 / 3)


def test_soil_moisture_and_water_use_convert_in_one_run(tmp_path):
    folder = FIXTURES / "soil_observation"
    cfg = read_yaml((folder / "legacy_method1.yml").read_text(encoding="utf-8"))
    text = (folder / "legacy_method1.txt").read_text(encoding="utf-8")
    options = {"layer_top": 0, "layer_depth": 0.2}
    _, alone = _convert(_new(tmp_path, "soil"), cfg, text, **options)
    # The soil fixture is from after the change of unit; give it the older label.
    release = read_yaml(RELEASE.read_text(encoding="utf-8"))
    physics = release["model"]["physics"]
    physics["water_use"] = {"value": 1}
    physics["soil_moisture_deficit"] = {"value": 1}
    site, old = release["sites"][0]["properties"], cfg["sites"][0]["properties"]
    site["soil_observation"] = deepcopy(old["soil_observation"])
    for name in SURFACES[:-1]:
        site["land_cover"][name].update(
            soil_depth={"value": 200.0},
            soil_store_capacity={"value": 80.0},
            soil_field_capacity={"value": 0.6},
        )
    site["land_cover"]["grass"]["irrigation_fraction"] = {"value": 1.0}
    _, both = _convert(
        _new(tmp_path, "both"), release, text, from_ver="2026.6.5", **options
    )
    assert _read(both / "forcing.txt")["sm"].equals(_read(alone / "forcing.txt")["sm"])
    assert "wuh_grass" in _read(both / "forcing.txt")
    assert "wuh_grass" not in _read(alone / "forcing.txt")


def test_no_irrigated_area_gives_no_water_and_says_so(tmp_path, observed):
    for surface in observed["sites"][0]["properties"]["land_cover"].values():
        if isinstance(surface, dict):
            surface.pop("irrigation_fraction", None)
    report, new = _convert(tmp_path, observed)
    after = _read(new / "forcing.txt")
    assert (after.loc[[0, 1, 3], ["Wuh", "wuh_grass"]] == 0).all(axis=None)
    assert any("applied no water" in message for message in report["warnings"])


@pytest.mark.parametrize(
    "forcing, message",
    [
        (_forcing(header=HEADER.replace("Wuh", "other")), "no Wuh column"),
        (_forcing(header=HEADER.replace("qn", "wuh_grass")), "already has wuh_grass"),
        (_forcing(("0", "-5")), "non-negative volumes"),
        (_forcing(("0", "wet")), "must be numeric"),
    ],
)
def test_forcing_that_cannot_be_read_as_volumes_is_refused(
    tmp_path, observed, forcing, message
):
    with pytest.raises(YamlUpgradeError, match=message):
        _convert(tmp_path, observed, forcing)
    assert not (tmp_path / "new").exists()


def test_sites_that_need_different_depths_are_refused(tmp_path, observed):
    second = deepcopy(observed["sites"][0])
    second["gridiv"] = 2
    second["properties"]["surfacearea"] = {"value": 20000.0}
    observed["sites"].append(second)
    with pytest.raises(YamlUpgradeError, match="Convert each site separately"):
        _convert(tmp_path, observed)


def test_several_forcing_files_are_reported(tmp_path, observed):
    observed["model"]["control"]["forcing"]["file"] = {"value": ["a.txt", "b.txt"]}
    report, _ = _convert(tmp_path, observed)
    assert any("lists 2 forcing files" in message for message in report["warnings"])


def test_converted_schema_keeps_wuh(tmp_path, observed):
    observed["schema_version"] = "2026.6.dev3"
    report, new = _convert(tmp_path, observed)
    after = _read(new / "forcing.txt")
    assert after["Wuh"].tolist() == [0, 1000, -999, 250.5]
    assert "water_use" not in report


@pytest.fixture(scope="module")
def observed_tables(tmp_path_factory):
    """Legacy tables with ``WaterUseMethod=1``."""
    folder = tmp_path_factory.mktemp("tables") / "2025a"
    shutil.copytree(FIXTURES / "legacy_format" / "2025a", folder)
    (control,) = folder.glob("RunControl.nml")
    lines = control.read_text(encoding="utf-8").splitlines()
    lines = [
        "WaterUseMethod=1"
        if line.strip().lower().startswith("waterusemethod")
        else line
        for line in lines
    ]
    assert "WaterUseMethod=1" in lines
    control.write_text("\n".join(lines) + "\n", encoding="utf-8")
    return control


def test_tables_convert_only_with_their_forcing(tmp_path, observed_tables):
    target, forcing = tmp_path / "config.yml", tmp_path / "old.txt"
    forcing.write_text(_forcing(), encoding="utf-8")
    command = ["-i", str(observed_tables), "-o", str(target)]
    alone = CliRunner().invoke(convert_table_cmd, command)
    assert alone.exit_code == 1
    assert "Wuh in m3" in alone.output
    assert not target.exists()

    pair = CliRunner().invoke(
        convert_table_cmd,
        [
            *command,
            "--forcing",
            str(forcing),
            "--forcing-output",
            str(tmp_path / "new.txt"),
            "--manifest",
            str(tmp_path / "manifest.json"),
        ],
    )
    assert pair.exit_code == 0, pair.output
    manifest = json.loads((tmp_path / "manifest.json").read_text(encoding="utf-8"))
    factors = manifest["water_use"]["mm_per_m3"]
    after = _read(tmp_path / "new.txt")
    assert after["wuh_grass"].iloc[1] == pytest.approx(1000 * factors["wuh_grass"])
    assert manifest["source_schema"] == "tables 2025a"


def test_state_depths_follow_the_irrigated_area():
    row = {("surfacearea", "0"): 50000.0}
    for index, name in enumerate(SURFACES):
        row["sfr_surf", f"({index},)"] = {"grass": 0.2, "water": 0.8}.get(name, 0.0)
        row[f"irrfrac{name}", "0"] = {"grass": 1.0, "water": 0.5}.get(name, 0.0)
    depths = depths_from_state(pd.DataFrame([row], index=[1]))
    assert depths.site_mean == pytest.approx(0.02)
    assert dict(zip(SURFACES, depths.surfaces))["grass"] == pytest.approx(1000 / 30000)
    assert dict(zip(SURFACES, depths.surfaces))["water"] == pytest.approx(500 / 30000)


def _snapshot(folder, *, release):
    """Save a df_state with observed water use, as a release or as today's model."""
    if release:
        state = load_df_state_file(FIXTURES / "legacy_format" / "old_df_state.csv")
    else:
        cfg = read_yaml(SAMPLE.read_text(encoding="utf-8"))
        state = SUEWSConfig.model_validate(cfg).to_df_state()
        # A final state holds more columns than the packaged sample.
        state["added_by_a_run", "0"] = 1.0
    state["waterusemethod", "0"] = 1
    path = folder / "state.csv"
    state.to_csv(path)
    return path


def test_snapshot_of_a_release_is_refused(tmp_path):
    target = tmp_path / "config.yml"
    with pytest.raises(YamlUpgradeError, match="Wuh in m3"):
        convert_to_yaml(str(_snapshot(tmp_path, release=True)), str(target))
    assert not target.exists()


def test_snapshot_of_the_current_model_keeps_its_depths(tmp_path):
    source, target = _snapshot(tmp_path, release=False), tmp_path / "config.yml"
    convert_to_yaml(str(source), str(target))
    assert target.exists()
    forcing = tmp_path / "old.txt"
    forcing.write_text(_forcing(), encoding="utf-8")
    with pytest.raises(YamlUpgradeError, match="needs no conversion"):
        convert_soil_observation_files(
            source,
            forcing,
            *(tmp_path / name for name in ("new.yml", "new.txt", "new.json")),
        )


def test_tables_with_observed_soil_moisture_say_so(tmp_path, observed_tables):
    folder = tmp_path / "tables"
    shutil.copytree(observed_tables.parent, folder)
    control = folder / observed_tables.name
    text = re.sub(
        r"(?im)^\s*SMDMethod\s*=.*$", "SMDMethod=1", control.read_text(encoding="utf-8")
    )
    assert "SMDMethod=1" in text
    control.write_text(text, encoding="utf-8")
    with pytest.raises(click.ClickException, match="observed soil moisture"):
        convert_to_yaml(str(control), str(tmp_path / "config.yml"), "2025a")


@pytest.mark.parametrize("command", [["validate"], ["schema", "migrate"]])
def test_other_commands_give_the_same_instruction(tmp_path, observed, command):
    source = tmp_path / "old.yml"
    source.write_text(yaml.safe_dump(observed), encoding="utf-8")
    result = CliRunner().invoke(cli, [*command, str(source)])
    assert result.exit_code != 0
    assert "Wuh in m3" in result.output


def test_missing_volumes_are_counted(tmp_path, observed):
    report, _ = _convert(tmp_path, observed)
    assert any("missing in 1 of 4 rows" in message for message in report["warnings"])
