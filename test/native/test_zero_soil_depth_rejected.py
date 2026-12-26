"""A soil depth of zero is refused at each place that decides about it by itself.

Water that moves between two soil stores is divided by ``soil_depth`` (#2077, #2080),
so zero is no depth for a surface that has an area and a soil store. A row of the rule
table shows that validation reports it (``soil_depth_capacity``). A row cannot show
what three other places do, which read the value themselves: the model when it is
built or changed, the converter before it writes a file, and the engine when it gets
a file that no Python code has checked.
"""

import copy
import re

from click.testing import CliRunner
import pytest
import yaml

from supy._run_rust import (  # ruff: ignore[import-private-name]
    _check_rust_available,
    _prepare_forcing_block,
    _run_grid_into,
    config_to_engine_yaml,
)
from supy.cmd.suews_cli import cli
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION, SchemaMigrator
from supy.data_model.core import SUEWSConfig
from supy.data_model.validation.required_fields import NON_WATER_SURFACES
from supy.util.converter.yaml_upgrade import YamlUpgradeError

pytestmark = [
    pytest.mark.native,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-STRICT", "C-MIGRATE"),
]

ALL_SURFACES = (*NON_WATER_SURFACES, "water")
ZEROS = (
    0,
    0.0,
    -0.0,
    {"value": 0},
    {"value": 0.0},
    {"value": 0.0, "ref": {"desc": "a"}},
)


def _surfaces(data, site=0):
    return data["sites"][site]["properties"]["land_cover"]


def _named(message, site=0):
    """The surfaces whose depth *message* objects to at *site*, in order."""
    return re.findall(
        rf"sites\[{site}\] \([^)]*, gridiv=\d+\),? "
        r"properties\.land_cover\.(\w+)\.soil_depth (?:must not be|is) 0",
        message,
    )


@pytest.fixture
def document(sample_yaml_path):
    """The sample, with an area, a soil store and a depth on all seven surfaces."""
    data = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    for name in ALL_SURFACES:
        _surfaces(data)[name].update(
            sfr=1 / 7, soil_store_capacity=150.0, soil_depth=350.0
        )
    return data


@pytest.fixture
def admitted(document):
    """Zero where nothing is divided by it: no store, no area, and water."""
    surfaces = _surfaces(document)
    surfaces["paved"].update(soil_store_capacity=0.0, soil_depth=0.0)
    document["sites"][0]["initial_states"]["paved"]["soilstore"] = 0.0
    surfaces["evetr"].update(sfr=0.0, soil_depth=0.0)
    surfaces["grass"].update(sfr=2 / 7)
    surfaces["water"].update(soil_depth=0.0)
    return document


def _depths(cfg, site=0):
    surfaces = cfg.sites[site].properties.land_cover
    depths = [getattr(surfaces, name).soil_depth for name in ALL_SURFACES]
    return [getattr(depth, "value", depth) for depth in depths]


def test_the_model_names_every_surface_but_water(document):
    for surface, zero in zip(NON_WATER_SURFACES, ZEROS, strict=True):
        _surfaces(document)[surface]["soil_depth"] = zero
    _surfaces(document)["water"]["soil_depth"] = 0.0
    with pytest.raises(ValueError, match="soil_depth") as error:
        SUEWSConfig.from_dict(document)
    assert _named(str(error.value)) == list(NON_WATER_SURFACES)


@pytest.mark.parametrize(
    ("options", "judged"),
    [
        ({"snow": "enabled"}, []),
        (
            {
                "storage_heat": "ehc",
                "net_radiation": {"spartacus": {"ldown": "air"}},
            },
            [name for name in NON_WATER_SURFACES if name != "bldgs"],
        ),
    ],
    ids=["snow on", "water in the roof and wall layers"],
)
def test_zero_is_accepted_where_the_run_does_not_use_the_depth(
    document, options, judged
):
    document["model"]["physics"].update(options)
    for surface in NON_WATER_SURFACES:
        _surfaces(document)[surface]["soil_depth"] = 0.0
    if judged:
        with pytest.raises(ValueError, match="soil_depth") as error:
            SUEWSConfig.from_dict(document)
        assert _named(str(error.value)) == judged
    for surface in judged:
        _surfaces(document)[surface]["soil_depth"] = 350.0
    SUEWSConfig.from_dict(document).validate_for_engine()


def test_the_model_looks_again_when_it_is_built_by_hand_or_changed(admitted):
    cfg = SUEWSConfig.from_dict(admitted)
    assert _depths(cfg) == [0.0, 350.0, 0.0, 350.0, 350.0, 350.0, 0.0]
    cfg.validate_for_engine()
    surfaces = cfg.sites[0].properties.land_cover
    surfaces.paved.soil_store_capacity = 150.0
    surfaces.evetr.sfr, surfaces.grass.sfr = 1 / 7, 1 / 7
    with pytest.raises(ValueError, match="soil_depth") as error:
        cfg.validate_for_engine()
    assert _named(str(error.value)) == ["paved", "evetr"]
    with pytest.raises(ValueError, match="soil_depth") as error:
        SUEWSConfig(model=cfg.model, sites=cfg.sites)
    assert _named(str(error.value)) == ["paved", "evetr"]


@pytest.mark.parametrize(
    ("schema", "depth", "store", "refusal"),
    [
        (
            "2026.6.dev10",
            "soildepth",
            "soilstorecap",
            "Cannot migrate configuration to schema 2026.6.dev11: ",
        ),
        (
            CURRENT_SCHEMA_VERSION,
            "soil_depth",
            "soil_store_capacity",
            "Cannot migrate configuration: ",
        ),
    ],
)
def test_the_converter_refuses_before_it_writes(
    admitted, schema, depth, store, refusal, tmp_path
):
    """An older file and a current one are read by a function each, all sites at once.

    The model would refuse the converted file as well, so the words matter.
    """
    admitted["schema_version"] = schema
    admitted["sites"].append(copy.deepcopy(admitted["sites"][0]))
    admitted["sites"][1]["gridiv"] = 42
    surfaces = _surfaces(admitted, site=1)
    surfaces["bldgs"][store] = surfaces["bldgs"].pop("soil_store_capacity")
    del surfaces["bldgs"]["soil_depth"]
    surfaces["bldgs"][depth] = 0
    surfaces["grass"]["soil_depth"] = {"value": 0.0}
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    target.write_text("kept", encoding="utf-8")

    def convert():
        source.write_text(yaml.safe_dump(admitted), encoding="utf-8")
        command = ["convert", "-i", str(source), "-o", str(target)]
        result = CliRunner().invoke(cli, command, terminal_width=250, color=False)
        return result.exit_code, " ".join(result.output.split())

    code, output = convert()
    assert code == 1, output
    assert refusal in output
    assert _named(output, site=1) == ["bldgs", "grass"]
    assert _named(output, site=0) == []
    assert target.read_text(encoding="utf-8") == "kept"
    with pytest.raises(YamlUpgradeError) as error:
        SchemaMigrator().migrate(copy.deepcopy(admitted))
    assert _named(str(error.value), site=1) == ["bldgs", "grass"]

    surfaces["grass"]["soil_depth"] = surfaces["bldgs"][depth] = 380.0
    code, output = convert()
    assert code == 0, output
    cfg = SUEWSConfig.from_yaml(str(target))
    assert _depths(cfg) == [0.0, 350.0, 0.0, 350.0, 350.0, 350.0, 0.0]
    assert _depths(cfg, site=1) == [0.0, 380.0, 0.0, 350.0, 380.0, 350.0, 0.0]


def test_the_engine_refuses_a_file_that_nothing_has_checked(
    admitted, sample_forcing_parsed
):
    """Its own tests in Rust go through the surfaces and the spellings."""
    cfg = SUEWSConfig.from_dict(admitted)
    module = _check_rust_available()
    forcing = sample_forcing_parsed(2)[1]
    method = int(cfg.model.physics.soil_moisture.value.value)
    block = _prepare_forcing_block(forcing.copy(), soil_moisture_method=method)
    resolved = yaml.safe_load(config_to_engine_yaml(cfg))

    def run():
        return _run_grid_into(module, yaml.safe_dump(resolved), block, 2, grid_id=1)[0]

    assert not run().empty
    _surfaces(resolved)["grass"]["soil_depth"] = {"value": 0.0}
    place = r"sites\[gridiv=1\]\.properties\.land_cover\.grass\.soil_depth"
    with pytest.raises(RuntimeError, match=f"{place}.*must not be 0"):
        run()
