"""Roof and wall values of table sets converted without a layout file (gh#3263)."""

from pathlib import Path
import shutil
from typing import Any

import f90nml
import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.resolution import resolve_for_export
from supy.util.converter import convert_table, convert_to_yaml
from supy.util.converter.table.table import PLACEHOLDER_GRIDLAYOUT

pytestmark = [
    pytest.mark.unit,
    pytest.mark.contract("C-MIGRATE"),
]

_FIXTURE_ROOT = Path(__file__).resolve().parents[1] / "fixtures" / "legacy_format"
_WATER_LIMITS = ("state_limit", "wet_threshold")


def _copy_tables(ver: str, path_run: Path, **runcontrol: Any) -> Path:
    """Copy a table set, set *runcontrol* entries and return its control file."""
    shutil.copytree(_FIXTURE_ROOT / ver, path_run)
    path_runcontrol = path_run / "RunControl.nml"
    if runcontrol:
        nml = f90nml.read(str(path_runcontrol))
        nml["runcontrol"].update(runcontrol)
        nml.write(str(path_runcontrol), force=True)
    return path_runcontrol


def _convert(path_runcontrol: Path, path_yaml: Path) -> tuple[dict, list[str]]:
    """Convert a table set; return its site and the layout warnings."""
    list_warnings = convert_to_yaml(str(path_runcontrol), str(path_yaml))
    site = yaml.safe_load(path_yaml.read_text(encoding="utf-8"))["sites"][0]
    return site, [w for w in list_warnings if "placeholder" in w]


def _facets(site: dict) -> list[tuple[dict, dict]]:
    """Return each roof and wall layer with its initial state."""
    layers = site["properties"]["vertical_layers"]
    return [
        pair
        for kind in ("roofs", "walls")
        for pair in zip(layers[kind], site["initial_states"][kind], strict=True)
    ]


# 2020a gets its layout at the 2023a -> 2024a step, 2025a when the converted
# tables are written out.
@pytest.mark.parametrize("ver", ["2020a", "2025a"])
def test_missing_layout_file_leaves_water_limits_out(tmp_path, ver):
    """The building values apply, the soil stores are empty, and a warning says why."""
    path_runcontrol = _copy_tables(ver, tmp_path / "run")
    for layout in path_runcontrol.parent.rglob("GridLayout*.nml"):
        layout.unlink()

    site, list_warnings = _convert(path_runcontrol, tmp_path / "site.yml")

    facets = _facets(site)
    assert len(facets) == 6
    for layer, state in facets:
        assert not set(_WATER_LIMITS) & set(layer)
        assert layer["soil_store_capacity"]["value"] == 0
        assert state["soilstore"]["value"] == 0
    bldgs = site["properties"]["land_cover"]["bldgs"]
    assert [bldgs[field]["value"] for field in _WATER_LIMITS] == [0.25, 0.6]
    assert len(list_warnings) == 1
    assert "GridLayoutKc.nml is the placeholder" in list_warnings[0]
    assert "thermal_layers of every land cover" in list_warnings[0]


def test_building_values_apply_once_layers_carry_the_water(tmp_path):
    """Switching the converted file to EHC and SPARTACUS uses the building values."""
    path_runcontrol = _copy_tables("2025a", tmp_path / "run")
    (path_runcontrol.parent / "Input" / "GridLayoutKc.nml").unlink()
    path_yaml = tmp_path / "site.yml"
    _convert(path_runcontrol, path_yaml)
    document = yaml.safe_load(path_yaml.read_text(encoding="utf-8"))
    document["model"]["physics"].update(
        storage_heat="ehc", net_radiation={"spartacus": {"ldown": "air"}}
    )
    # The placeholder has vegetation above the 13.1 m trees of these tables,
    # which SPARTACUS refuses.
    layers = document["sites"][0]["properties"]["vertical_layers"]
    for field in ("veg_frac", "veg_scale"):
        layers[field]["value"][2] = 0.0

    config, _ = resolve_for_export(SUEWSConfig.from_dict(document))

    properties = config.sites[0].properties
    layers = properties.vertical_layers
    for surface in (properties.land_cover.bldgs, *layers.roofs, *layers.walls):
        assert surface.state_limit.value == pytest.approx(0.25)
        assert surface.wet_threshold.value == pytest.approx(0.6)


@pytest.mark.parametrize("ver", ["2024a", "2025a"])
def test_own_layout_file_keeps_its_values(tmp_path, ver):
    """A layout file that came with the tables is the user's, whatever it holds."""
    path_runcontrol = _copy_tables(ver, tmp_path / "run")

    site, list_warnings = _convert(path_runcontrol, tmp_path / "site.yml")

    for layer, state in _facets(site):
        assert [layer[field]["value"] for field in _WATER_LIMITS] == [5, 5]
        assert layer["soil_store_capacity"]["value"] == 120
        assert state["soilstore"]["value"] == 20
    assert not list_warnings


@pytest.mark.parametrize("edited", [False, True])
def test_generated_layout_file_is_a_placeholder_until_edited(tmp_path, edited):
    """Tables converted earlier warn as well; a file the user filled in is kept."""
    path_runcontrol = _copy_tables("2025a", tmp_path / "source")
    (path_runcontrol.parent / "Input" / "GridLayoutKc.nml").unlink()
    path_run = tmp_path / "run"
    convert_table(
        str(path_runcontrol.parent),
        str(path_run),
        "2025a",
        "2025a",
        validate_profiles=False,
    )
    if edited:
        path_layout = path_run / "Input" / "GridLayoutKc.nml"
        text = path_layout.read_text(encoding="utf-8")
        assert "statelimit_roof   = 5,   5,   5" in text
        path_layout.write_text(
            text.replace(
                "statelimit_roof   = 5,   5,   5", "statelimit_roof   = 1,   1,   1"
            ),
            encoding="utf-8",
        )

    site, list_warnings = _convert(path_run / "RunControl.nml", tmp_path / "site.yml")

    roof = site["properties"]["vertical_layers"]["roofs"][0]
    if edited:
        assert roof["state_limit"]["value"] == 1
        assert "started as a generated placeholder" in list_warnings[0]
    else:
        assert "state_limit" not in roof
        assert "is the placeholder" in list_warnings[0]
    assert len(list_warnings) == 1


def test_layout_file_of_another_filecode_is_not_used(tmp_path):
    """The placeholder replaces a layout file the run would not read."""
    path_runcontrol = _copy_tables("2020a", tmp_path / "run", filecode="Test")
    path_input = path_runcontrol.parent / "Input"
    for path in path_input.glob("InitialConditionsKc_*.nml"):
        path.rename(path.with_name(path.name.replace("Kc", "Test")))

    site, list_warnings = _convert(path_runcontrol, tmp_path / "site.yml")

    assert "state_limit" not in site["properties"]["vertical_layers"]["roofs"][0]
    assert len(list_warnings) == 1
    assert "GridLayoutTest.nml" in list_warnings[0]


@pytest.mark.parametrize("own", [True, False])
def test_layout_file_per_grid(tmp_path, own):
    """With ``MultipleInitFiles = 1`` the file named after the grid decides."""
    path_runcontrol = _copy_tables("2025a", tmp_path / "run", multipleinitfiles=1)
    path_input = path_runcontrol.parent / "Input"
    for path in path_input.glob("InitialConditionsKc_*.nml"):
        path.rename(path.with_name(path.name.replace("Kc_", "Kc1_")))
    path_own = path_input / "GridLayoutKc.nml"
    path_grid = path_input / "GridLayoutKc1.nml"
    if own:
        path_own.rename(path_grid)
    else:
        path_grid.write_text(PLACEHOLDER_GRIDLAYOUT, encoding="utf-8")

    site, list_warnings = _convert(path_runcontrol, tmp_path / "site.yml")

    roof = site["properties"]["vertical_layers"]["roofs"][0]
    assert ("state_limit" in roof) is own
    assert len(list_warnings) == (0 if own else 1)
