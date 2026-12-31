"""A run continued from a saved state is judged on the saved values (gh#3113).

A row in the rule table (``test/unit/test_validator_rule_catalogue.py``) is not
enough here: these cases need a saved state, which only the compiled model can
write and read.
"""

import copy
from importlib import import_module
from importlib.resources import files
import json
import math

import pandas as pd
import pytest
import yaml

from supy import SUEWSSimulation, validate_config
from supy.data_model import SUEWSConfig
from supy.data_model.validation.rules import hard_invariants
from supy.data_model.validation.readiness import (
    clear_simulation_validation_cache,
    validate_simulation_config_catalogue,
)
from supy.suews_checkpoint import SUEWSCheckpoint

pytestmark = [
    pytest.mark.native,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-RESTART"),
]

SAMPLE = yaml.safe_load(
    files("supy").joinpath("sample_data/sample_config.yml").read_text(encoding="utf-8")
)
FORCING = str(files("supy") / "sample_data" / "Kc_2012_data_60.txt")
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil")
COVER = "properties.land_cover."
START = "initial_states."
SNOW = {"model.physics.snow": "enabled"}

#: Case 2 of the issue: a site whose roughness depends on its deciduous trees.
TREES = {
    COVER + "dectr.sfr": 0.45,
    COVER + "bldgs.sfr": 0.05,
    COVER + "paved.sfr": 0.33,
    "model.physics.roughness_length_momentum": "macdonald",
    "model.physics.roughness_sublayer": "most",
    COVER + "bldgs.bldgh": 8.0,
    COVER + "bldgs.faibldg": 0.05,
    COVER + "dectr.height_deciduous_tree": 30.0,
    COVER + "dectr.fai_deciduous_tree": 1.0,
    COVER + "dectr.lai.lai_min": 1.0,
    COVER + "dectr.lai.lai_max": 1.0,
}
#: Case 3 of the issue: SPARTACUS with a direct albedo of its own.
DIRECT = {
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
    "model.physics.storage_heat": "ehc",
    "properties.spartacus.use_sw_direct_albedo": True,
    COVER + "grass.sfr": 0.16,
    COVER + "paved.sfr": 0.30,
}


def _all(prefix, field, value, surfaces=SURFACES):
    return {f"{prefix}{surface}.{field}": value for surface in surfaces}


def _trees(porosity, z):
    return {**TREES, START + "dectr.porosity_id": porosity, "properties.z": z}


def _grass(factor, low, high, start):
    return {
        **DIRECT,
        "properties.spartacus.ground_albedo_dir_mult_fact": factor,
        COVER + "grass.alb_min": low,
        COVER + "grass.alb_max": high,
        START + "grass.alb_id": start,
    }


def _config(*changes):
    """Return the sample with one site for each mapping of *changes*."""
    data = copy.deepcopy(SAMPLE)
    data["model"]["control"]["forcing"]["file"] = {"value": FORCING}
    first = data["sites"][0]
    data["sites"] = []
    for number, change in enumerate(changes, start=1):
        site = copy.deepcopy(first)
        site["gridiv"] = number
        if number > 1:
            site["name"] = f"{first['name']}{number}"
        data["sites"].append(site)
        for path, value in change.items():
            node = data if path.startswith("model.") else site
            *parents, last = path.split(".")
            for key in parents:
                node = node.setdefault(key, {})
            whole = isinstance(value, (dict, str)) or path.startswith("model.")
            node[last] = value if whole else {"value": value}
    return data


def _first_run(tmp_path, change, start="2012-01-02"):
    """Run the model for a few steps and return the state it saves."""
    path = tmp_path / "first.yml"
    path.write_text(yaml.safe_dump(_config(change)), encoding="utf-8")
    simulation = SUEWSSimulation(str(path))
    simulation.update_forcing(FORCING)
    begin = pd.Timestamp(start)
    return simulation.run(
        start_date=str(begin + pd.Timedelta("5min")),
        end_date=str(begin + pd.Timedelta("1h")),
    ).checkpoint


@pytest.fixture(scope="module")
def sample_state(tmp_path_factory):
    """Return the state the packaged sample saves."""
    return _first_run(tmp_path_factory.mktemp("sample"), {})


MEMBERS = {
    "hydro_state": "HydroState",
    "phenology_state": "PhenologyState",
    "snow_state": "SnowState",
}
SAVED_NAMES = {
    "decidcap": ("phenology_state", "decidcap_id"),
    "porosity": ("phenology_state", "porosity_id"),
    **{
        f"{surface}_albedo": ("phenology_state", f"alb_{surface}_id")
        for surface in ("evetr", "dectr", "grass")
    },
    "evetr_lai": ("phenology_state", "lai_id.evetr"),
    "grass_lai": ("phenology_state", "lai_id.grass"),
    **{
        f"{surface}_store": (
            "hydro_state",
            f"soilstore_surf.{'bldg' if surface == 'bldgs' else surface}",
        )
        for surface in SURFACES
    },
}


def _state(sample_state, *grids):
    """Return a saved state with one grid for each mapping of *grids*."""
    suews_bridge = import_module("supy.suews_bridge")
    text = next(iter(sample_state.grid_states.values()))
    states = {}
    for number, values in enumerate(grids, start=1):
        payload = json.loads(text)
        members = payload.get("state", payload)["members"]
        for name, value in values.items():
            member, field = SAVED_NAMES[name]
            bridge_class = getattr(suews_bridge, MEMBERS[member])
            assert field in bridge_class.default().to_dict()
            decoded = bridge_class.from_values_payload(*_arguments(members[member]))
            decoded.set_field_value(field, value)
            members[member]["values"] = [
                None if math.isnan(v) else v for v in decoded.to_values()
            ]
        states[number] = json.dumps(payload)
    record = sample_state.to_dict()
    record["grid_states"] = states
    return SUEWSCheckpoint.from_dict(record)


def _arguments(member):
    values = [math.nan if v is None else v for v in member["values"]]
    return [
        member["schema_version"],
        values,
        *([member["dims"]] if "dims" in member else []),
    ]


def _stores(value, **others):
    return {f"{s}_store": others.get(s, value) for s in SURFACES}


def _report(data, checkpoint, mode="public"):
    return validate_config(
        data,
        mode=mode,
        forcing="off",
        science_fixes="suggest",
        checkpoint=checkpoint,
    )


def _errors(data, checkpoint, mode="public"):
    report = _report(data, checkpoint, mode)
    return {
        finding["yaml_path"]: finding["message"]
        for finding in report.findings
        if finding["severity"] == "ERROR"
    }


CAPACITY = "sites[0]." + COVER + "{}.soil_store_capacity"
STORE = "sites[0]." + START + "{}.soilstore"
LAI_ID = "sites[0]." + START + "grass.lai_id"
FACTOR = "sites[0].properties.spartacus.ground_albedo_dir_mult_fact"


# --- the issue's examples ----------------------------------------------------


def test_sample_continued_from_its_own_state_passes(sample_state):
    assert _errors(_config({}), sample_state) == {}


def test_configured_store_above_capacity_is_not_judged(tmp_path):
    second = _config({**SNOW, START + "paved.soilstore": 200.0})
    assert _errors(second, _first_run(tmp_path, SNOW), mode="dev") == {}
    # Without the saved state the same value is refused.
    assert list(_errors(second, None, mode="dev")) == [
        "sites[0].initial_states.paved.soilstore"
    ]


def test_saved_soil_store_above_capacity(tmp_path):
    state = _first_run(tmp_path, {**SNOW, **_all(START, "soilstore", 150.0)})
    second = _config({
        **SNOW,
        **_all(COVER, "soil_store_capacity", 100.0),
        **_all(START, "soilstore", 90.0),
    })
    found = _errors(second, state, mode="dev")
    assert CAPACITY.format("paved") in found
    assert CAPACITY.format("bldgs") in found
    message = found[CAPACITY.format("paved")]
    for fact in ("'paved'", "150", "100", "saved state"):
        assert fact in message


def test_saved_porosity_puts_z_too_low(tmp_path):
    state = _first_run(tmp_path, _trees(0.2, 60.0))
    second = _config(_trees(0.6, 17.2))
    assert _errors(second, None) == {}
    message = _errors(second, state)["sites[0].properties.z"]
    for fact in ("17.2", "z must exceed 21.8", "in the saved state, 0.2;"):
        assert fact in message


def test_saved_albedo_times_multiplier_above_one(tmp_path):
    state = _first_run(tmp_path, _grass(1.0, 0.6, 0.6, 0.6), start="2012-07-02")
    second = _config(_grass(3.0, 0.18, 0.21, 0.2))
    assert _errors(second, None) == {}
    message = _errors(second, state)[FACTOR]
    for fact in ("saved grass.alb_id: 0.6", "(3)", "1.8"):
        assert fact in message


def test_paved_surface_without_a_soil_store(tmp_path, sample_state):
    """The examples of #3316, part 4: the run stops on water that nothing can hold."""
    second = _config({
        COVER + "paved.soil_store_capacity": 0.0,
        START + "paved.soilstore": 0.0,
    })
    message = _errors(second, sample_state)[CAPACITY.format("paved")]
    for fact in ("'paved'", "soil_store_capacity=0 mm", "saved state"):
        assert fact in message
    assert _errors(second, None) == {}

    path = tmp_path / "first.yml"
    path.write_text(yaml.safe_dump(second), encoding="utf-8")
    simulation = SUEWSSimulation(str(path))
    simulation.update_forcing(FORCING)
    own = simulation.run(
        start_date="2012-01-02 00:05", end_date="2012-01-02 01:00"
    ).checkpoint
    assert _errors(second, own) == {}
    unknown = _config({COVER + "paved.soil_store_capacity": None})
    assert "saved state" not in str(_errors(unknown, sample_state))
    small = _config({
        COVER + "paved.soil_store_capacity": 5.0,
        START + "paved.soilstore": 0.0,
    })
    # #3316 let this one pass; #3356 does not.
    found = _errors(small, _state(sample_state, _stores(150.0)))
    assert list(found) == [CAPACITY.format("paved")]


def test_building_without_a_soil_store_under_green_roofs(tmp_path):
    """The roofs hold the water that the state records for the building (#3316)."""
    config = _config({
        **DIRECT,
        "properties.spartacus.use_sw_direct_albedo": False,
        COVER + "bldgs.soil_store_capacity": 0.0,
        START + "bldgs.soilstore": 0.0,
    })
    site = config["sites"][0]
    for roof in site["properties"]["vertical_layers"]["roofs"]:
        roof["soil_store_capacity"] = {"value": 20.0}
    for roof in site["initial_states"]["roofs"]:
        roof["soilstore"] = {"value": 10.0}
    path = tmp_path / "roofs.yml"
    path.write_text(yaml.safe_dump(config), encoding="utf-8")

    first = SUEWSSimulation(str(path))
    first.update_forcing(FORCING)
    saved = first.run(
        start_date="2012-01-02 00:05", end_date="2012-01-02 01:00"
    ).checkpoint
    assert _errors(config, saved) == {}

    second = SUEWSSimulation(str(path))
    second.update_forcing(FORCING)
    second.continue_from(saved)
    # A stop would raise here.
    assert second.run(
        start_date="2012-01-02 01:05", end_date="2012-01-02 02:00"
    ).checkpoint


# --- independent counter-examples, and the edge cases ------------------------

CAPACITY_100 = {**SNOW, **_all(COVER, "soil_store_capacity", 100.0)}
CAPACITY_100_START_90 = {**CAPACITY_100, **_all(START, "soilstore", 90.0)}


@pytest.mark.parametrize(
    ("change", "saved"),
    [
        pytest.param(
            {
                **SNOW,
                COVER + "paved.soil_store_capacity": 200.0,
                COVER + "bldgs.soil_store_capacity": 100.0,
            },
            {**_stores(50.0), "paved_store": 150.0, "bldgs_store": 100.0},
            id="each-surface-on-its-own-capacity",
        ),
        pytest.param(CAPACITY_100, _stores(90.0), id="stores-within-capacity"),
        pytest.param(
            {
                **CAPACITY_100_START_90,
                "model.physics.snow": "disabled",
            },
            _stores(120.0, paved=100.0, bldgs=100.0),
            id="snow-off",
        ),
        # The model moves an excess to runoff here, but not on paved and buildings.
        pytest.param(
            _all(COVER, "soil_store_capacity", 0.0, ("grass",)),
            _stores(5.0),
            id="snow-off-no-capacity",
        ),
        pytest.param(
            _all(COVER, "soil_store_capacity", 0.0, ("paved",)),
            _stores(120.0, paved=0.0),
            id="no-capacity-and-no-water",
        ),
        pytest.param(
            {
                **_all(COVER, "soil_store_capacity", 0.0, ("paved",)),
                COVER + "paved.sfr": 0.0,
                COVER + "grass.sfr": 0.46,
            },
            _stores(120.0),
            id="no-capacity-without-area",
        ),
        pytest.param(
            _all(COVER, "soil_store_capacity", 5.0),
            _stores(0.0),
            id="empty-stores",
        ),
        pytest.param(_trees(0.2, 17.2), {"porosity": 0.6}, id="porosity-reversed"),
        pytest.param(
            {
                **_grass(3.0, 0.18, 0.21, 0.2),
                "properties.spartacus.use_sw_direct_albedo": False,
                COVER + "grass.alb_max": 0.6,
            },
            {"grass_albedo": 0.6},
            id="direct-albedo-off",
        ),
        pytest.param(
            _grass(2.0, 0.18, 0.5, 0.2), {"grass_albedo": 0.5}, id="product-just-one"
        ),
        pytest.param(
            {
                **_trees(0.6, 17.2),
                "model.physics.roughness_length_momentum": "fixed",
                COVER + "dectr.height_deciduous_tree": 5.0,
            },
            {"porosity": 0.2},
            id="roughness-not-computed",
        ),
        # Without area it does not reach the deficit of the site (#3385).
        pytest.param(
            _all(COVER, "sfr", 0.0, ("evetr", "bsoil")),
            {"evetr_store": -5.0, "bsoil_store": -5.0},
            id="negative-store-without-area",
        ),
        # The limits of ``lai_id`` are for what a user writes (#3342). The model
        # lowers a larger leaf area to ``lai_max``, and none of these stops a run
        # where leaf area is observed or the surface has no cover.
        pytest.param({}, {"grass_lai": 25.0}, id="leaf-area-above-the-limit"),
        pytest.param(DIRECT, {"grass_lai": 25.0}, id="leaf-area-above-with-direct"),
        *(
            pytest.param(
                {**DIRECT, "model.physics.leaf_area_index": "observed"},
                {"grass_lai": lai},
                id=f"observed-leaf-area-saved-{lai:g}",
            )
            for lai in (25.0, -1.0)
        ),
        pytest.param(
            {**DIRECT, COVER + "evetr.sfr": 0.0},
            {"evetr_lai": -1.0},
            id="leaf-area-without-cover",
        ),
    ],
)
def test_saved_values_that_pass(sample_state, change, saved):
    report = _report(_config(change), _state(sample_state, saved), mode="dev")
    # A rule that is held back without an error would make it "partial".
    assert report.verdict == "config_runnable", report.findings


@pytest.mark.parametrize(
    ("change", "saved", "expected"),
    [
        pytest.param(
            {**CAPACITY_100, COVER + "paved.soil_store_capacity": 100.0},
            _stores(50.0, paved=150.0),
            {CAPACITY.format("paved"): ("'paved'", "150", "100")},
            id="one-surface",
        ),
        pytest.param(
            {**CAPACITY_100, **_all(START, "soilstore", 90.0, ("paved",))},
            _stores(50.0, paved=150.0, bldgs=100.5),
            {
                CAPACITY.format("paved"): ("150", "100"),
                CAPACITY.format("bldgs"): ("100.5", "100"),
            },
            id="both-surfaces-named",
        ),
        pytest.param(
            {**CAPACITY_100, START + "paved.soilstore": 120.0},
            _stores(50.0, paved=150.0),
            {CAPACITY.format("paved"): ("150", "100")},
            id="message-gives-the-saved-store",
        ),
        # Roofs and walls hold the water of the building, not that of paved.
        pytest.param(
            {
                **DIRECT,
                "properties.spartacus.use_sw_direct_albedo": False,
                **_all(COVER, "soil_store_capacity", 0.0, ("paved", "bldgs")),
            },
            _stores(5.0),
            {CAPACITY.format("paved"): ("'paved'", "5 mm")},
            id="snow-off-no-capacity-water-on-roofs",
        ),
        pytest.param(
            _all(COVER, "soil_store_capacity", 0.0, ("paved", "bldgs", "grass")),
            _stores(5.0),
            {
                CAPACITY.format("paved"): ("'paved'", "5 mm", "soil_store_capacity=0"),
                CAPACITY.format("bldgs"): ("'bldgs'", "5 mm", "soil_store_capacity=0"),
            },
            id="snow-off-no-capacity",
        ),
        # Another surface does not help (#3356).
        pytest.param(
            {
                **_all(COVER, "sfr", 0.0, (*SURFACES, "water")),
                **_all(COVER, "sfr", 0.5, ("paved", "grass")),
                COVER + "paved.soil_store_capacity": 100.0,
                START + "paved.soilstore": 100.0,
            },
            _stores(100.0, paved=150.0),
            {CAPACITY.format("paved"): ("'paved'", "150 mm", "=100 mm")},
            id="snow-off-beside-grass",
        ),
        pytest.param(
            {**CAPACITY_100_START_90, "model.physics.snow": "disabled"},
            _stores(120.0),
            {
                CAPACITY.format(surface): (f"'{surface}'", "120 mm", "=100 mm")
                for surface in ("paved", "bldgs")
            },
            id="snow-off-all-above",
        ),
        # No limit of the data model holds back the rules that read these.
        pytest.param(
            _trees(0.2, 17.2),
            {"porosity": -0.5},
            {
                "sites[0].properties.z": ("porosity", "-0.5"),
                "sites[0].initial_states.dectr.porosity_id": ("-0.5", "outside 0 to 1"),
            },
            id="porosity-below-zero",
        ),
        pytest.param(
            DIRECT,
            {"grass_albedo": 1.5},
            {
                "sites[0]." + COVER + "grass.alb_max": ("1.5",),
                "sites[0].properties.spartacus.ground_albedo_dir_mult_fact": ("1.5",),
            },
            id="albedo-above-one-with-direct",
        ),
        # Paving or buildings alone (#3342).
        *(
            pytest.param(
                {
                    **_all(COVER, "sfr", 0.0, (*SURFACES, "water")),
                    COVER + f"{surface}.sfr": 1.0,
                    COVER + f"{surface}.soil_store_capacity": 100.0,
                    START + f"{surface}.soilstore": 100.0,
                },
                _stores(150.0),
                {CAPACITY.format(surface): (f"'{surface}'", "150 mm", "=100 mm")},
                id=f"snow-off-{surface}-alone",
            )
            for surface in ("paved", "bldgs")
        ),
        # The model writes no such value. On paved and buildings it gives a wrong soil
        # moisture deficit, and on the others it stops the run with code 62 (#3385).
        pytest.param(
            {},
            _stores(-5.0),
            {
                STORE.format(surface): (f"saved {surface}.soilstore", "-5 mm")
                for surface in SURFACES
                if surface not in {"evetr", "bsoil"}  # no area in the sample
            },
            id="negative-stores",
        ),
        pytest.param(
            {COVER + "paved.soil_store_capacity": 0.0},
            {"paved_store": -5.0},
            {STORE.format("paved"): ("-5 mm", "the smallest value is 0 mm")},
            id="negative-store-without-capacity",
        ),
        # The deficit of the site is NaN, also for a land cover without area.
        pytest.param(
            _all(COVER, "soil_store_capacity", 5.0),
            _stores(math.nan),
            {
                STORE.format(surface): (f"saved {surface}.soilstore", "NaN")
                for surface in SURFACES
            },
            id="stores-not-a-number",
        ),
        # With observed leaf area the run uses the saved one until the first day ends.
        *(
            pytest.param(
                {"model.physics.leaf_area_index": method},
                {"evetr_lai": math.nan, "grass_lai": math.nan},
                {
                    LAI_ID: ("saved grass.lai_id", "NaN"),
                    LAI_ID.replace("grass", "evetr"): ("saved evetr.lai_id", "NaN"),
                },
                id=f"leaf-areas-not-a-number-{method}",
            )
            for method in ("modelled", "observed")
        ),
        # A negative leaf area stops the run whatever the exponents are (#3342).
        *(
            pytest.param(
                {COVER + "grass.lai.lai_power.senescence_lai": exponent},
                {"grass_lai": lai},
                {LAI_ID: (f"({lai:g})", "must not be negative")},
                id=f"leaf-area-{lai:g}-exponent-{exponent:g}",
            )
            for lai, exponent in ((-1.0, 0.03), (-0.1, -1.5))
        ),
        pytest.param(
            {COVER + "grass.lai.lai_power.senescence_lai": -1.5},
            {"grass_lai": 0.0},
            {"sites[0]." + COVER + "grass.lai.lai_power": ("(0)", "at least 0.001")},
            id="no-leaf-area-with-a-negative-exponent",
        ),
        pytest.param(
            _trees(0.1, 17.2),
            {"porosity": 0.2},
            {"sites[0].properties.z": ("saved state, 0.2;", "21.8")},
            id="message-gives-the-saved-porosity",
        ),
        pytest.param(
            _grass(3.0, 0.18, 0.6, 0.5),
            {"grass_albedo": 0.6},
            {FACTOR: ("0.6", "(3)", "1.8")},
            id="message-gives-the-saved-albedo",
        ),
        pytest.param(
            _grass(3.0, 0.18, 0.5, 0.2),
            {"grass_albedo": 0.6},
            {
                FACTOR: ("0.6", "(3)", "1.8"),
                "sites[0]." + COVER + "grass.alb_max": ("0.6", "0.5"),
            },
            id="outside-the-second-limits-too",
        ),
    ],
)
def test_saved_values_that_fail(sample_state, change, saved, expected):
    found = _errors(_config(change), _state(sample_state, saved), mode="dev")
    assert set(found) == set(expected)
    for path, facts in expected.items():
        assert "saved" in found[path]
        for fact in facts:
            assert fact in found[path]


@pytest.mark.parametrize("above", [True, False])
def test_z_beside_the_limit_at_the_saved_porosity(sample_state, above):
    state = _state(sample_state, {"porosity": 0.2})
    message = _errors(_config(_trees(0.6, 17.2)), state)["sites[0].properties.z"]
    limit = float(message.split("z must exceed ")[1].split()[0].rstrip("."))
    z = limit + (0.05 if above else -0.05)
    found = _errors(_config(_trees(0.6, z)), state)
    assert list(found) == ([] if above else ["sites[0].properties.z"])


def test_each_grid_is_judged_on_its_own_state(sample_state):
    small, large = (
        CAPACITY_100,
        {
            **SNOW,
            **_all(COVER, "soil_store_capacity", 200.0),
        },
    )
    data = _config(small, large)
    fits = _state(sample_state, _stores(90.0), _stores(150.0))
    swapped = _state(sample_state, _stores(150.0), _stores(90.0))
    assert _errors(data, fits, mode="dev") == {}
    assert set(_errors(data, swapped, mode="dev")) == {
        CAPACITY.format("paved"),
        CAPACITY.format("bldgs"),
    }


def test_state_that_does_not_fit_is_left_to_the_restart_check(sample_state):
    state = _state(sample_state, _stores(150.0), _stores(150.0))
    report = validate_config(
        _config(CAPACITY_100_START_90),
        mode="dev",
        forcing="off",
        science_fixes="suggest",
        checkpoint=state,
    )
    errors = [f["message"] for f in report.findings if f["severity"] == "ERROR"]
    assert len(errors) == 1
    assert "Checkpoint grids [1, 2] do not match" in errors[0]


def test_run_refuses_what_validate_refuses(sample_state, tmp_path):
    path = tmp_path / "second.yml"
    path.write_text(yaml.safe_dump(_config(CAPACITY_100_START_90)), encoding="utf-8")
    clear_simulation_validation_cache()
    config = SUEWSSimulation(str(path)).config
    # The answer for one state, or for none, must not be given for another.
    for checkpoint, refused in (
        (None, False),
        (_state(sample_state, _stores(150.0)), True),
        (_state(sample_state, _stores(90.0)), False),
        (None, False),
    ):
        if refused:
            with pytest.raises(ValueError, match="initial soilstore 150 mm"):
                validate_simulation_config_catalogue(config, checkpoint=checkpoint)
        else:
            validate_simulation_config_catalogue(config, checkpoint=checkpoint)

    simulation = SUEWSSimulation.from_checkpoint(
        str(path), _state(sample_state, _stores(150.0))
    )
    simulation.update_forcing(FORCING)
    with pytest.raises(ValueError, match="initial soilstore 150 mm"):
        simulation.run(end_date="2012-01-02 03:00:00")


@pytest.mark.parametrize("fixes", ["suggest", "apply"])
def test_no_advice_on_starting_values_that_are_not_used(sample_state, fixes):
    """Neither a warning, nor a note, nor a fix is about ``initial_states``."""
    data = _config({**SNOW, START + "paved.soilstore": 200.0})

    def about(checkpoint):
        report = validate_config(
            data,
            mode="dev",
            forcing="off",
            science_fixes=fixes,
            checkpoint=checkpoint,
        )
        return [
            finding
            for finding in report.findings
            if "initial_states" in str(finding["yaml_path"])
            and finding["rule_id"] != "default_applied"
        ]

    assert about(None)
    assert about(_state(sample_state, _stores(5.0))) == []


def test_configured_value_in_a_message_is_not_called_saved(sample_state):
    """A run does not take ``tin`` from the state for the check of the material."""
    data = _config({"model.physics.storage_heat": "ehc"})
    data["sites"][0]["initial_states"]["paved"]["tin"] = None
    assert not any("saved paved.tin" in m for m in _errors(data, sample_state).values())


def test_explicit_ehc_still_needs_the_configured_boundary_on_restart(sample_state):
    data = _config({
        "model.physics.storage_heat": "ehc",
        "model.physics.ehc_surface_coupling": "explicit",
        START + "paved.tin": -999,
    })
    (issue,) = [
        error
        for error in _report(data, sample_state).errors
        if error.rule_id == "ehc_facet_inputs_present"
    ]
    assert issue.yaml_path == "sites[0].initial_states.paved.tin"
    assert "-999" in issue.message
    assert "saved" not in issue.message


def test_saved_albedo_below_the_range_names_the_lower_limit(sample_state):
    state = _state(sample_state, {"grass_albedo": 0.1})
    assert list(_errors(_config({}), state)) == ["sites[0]." + COVER + "grass.alb_min"]


def test_porosity_is_named_only_where_it_matters(sample_state):
    message = _errors(_config({"properties.z": 5.0}), sample_state)
    assert not any("porosity" in text for text in message.values())


def test_damaged_state_does_not_hide_the_errors_of_the_configuration(sample_state):
    record = _state(sample_state, {}).to_dict()
    payload = json.loads(json.dumps(record["grid_states"]))
    state = json.loads(payload["1"]) if isinstance(payload["1"], str) else payload["1"]
    del state.get("state", state)["members"]["snow_state"]
    record["grid_states"] = {"1": state}
    damaged = SUEWSCheckpoint.from_dict(record)
    data = _config({START + "grass.alb_id": 0.9, "properties.z": -1.0})
    assert "sites[0].properties.z" in _errors(data, damaged)


@pytest.mark.parametrize(
    "change",
    [
        pytest.param({**SNOW, START + "paved.soilstore": 200.0}, id="soil-store"),
        pytest.param(_trees(0.2, 17.2), id="porosity"),
        pytest.param(_grass(3.0, 0.18, 0.6, 0.6), id="albedo"),
    ],
)
def test_configured_starting_values_are_not_judged_beside_an_unfit_state(
    sample_state, change
):
    state = _state(sample_state, {}, {})
    assert list(_errors(_config(change), state, mode="dev")) == [None]


# --- saved albedo and porosity (#3518) -------------------------

VEGETATED = ("evetr", "dectr", "grass")
ALBEDOS = {f"{surface}_albedo": math.nan for surface in VEGETATED}
NO_POROSITY = {"porosity": math.nan}
OBSERVED = {"model.physics.net_radiation": "observed"}


def _of_the_rule(data, checkpoint, mode="public", *, status="completed"):
    """Return what ``saved_state_values`` reports, by path."""
    report = _report(data, checkpoint, mode)
    found = [i for i in report.issues if i.rule_id == "saved_state_values"]
    for issue in found:
        assert issue in report.errors
        assert issue.suggested_value is None and not issue.changes
    if found:
        (record,) = [
            r for r in report.rule_evaluations if r["rule_id"] == "saved_state_values"
        ]
        assert record["status"] == status
    return {issue.yaml_path: issue for issue in found}


@pytest.mark.parametrize(
    ("change", "saved", "named", "mode"),
    [
        *(
            pytest.param(
                {},
                {f"{surface}_albedo": math.nan},
                [f"{surface}.alb_id"],
                "public",
                id=f"{number}-{surface}-albedo",
            )
            for number, surface in enumerate(reversed(VEGETATED), start=3)
        ),
        pytest.param(
            {},
            {**ALBEDOS, **NO_POROSITY},
            [*(f"{surface}.alb_id" for surface in VEGETATED), "dectr.porosity_id"],
            "public",
            id="6-all-named",
        ),
        pytest.param(
            DIRECT, {"grass_albedo": math.nan}, ["grass.alb_id"], "dev", id="7-direct"
        ),
        # With snow on, the model works out the reflected radiation as well.
        pytest.param(
            {**OBSERVED, **SNOW},
            {"grass_albedo": math.nan},
            ["grass.alb_id"],
            "dev",
            id="8-observed-radiation-with-snow",
        ),
        pytest.param({}, NO_POROSITY, ["dectr.porosity_id"], "public", id="9-porosity"),
        pytest.param(
            {"model.physics.roughness_sublayer": "most"},
            NO_POROSITY,
            ["dectr.porosity_id"],
            "public",
            id="10-porosity-with-most",
        ),
        pytest.param(
            {COVER + "dectr.sfr": 0.0, COVER + "paved.sfr": 0.45},
            NO_POROSITY,
            ["dectr.porosity_id"],
            "public",
            id="11-porosity-without-trees",
        ),
        *(
            pytest.param(
                {f"model.physics.{key}": value},
                NO_POROSITY,
                ["dectr.porosity_id"],
                "public",
                id=f"{number}-{value}",
            )
            for number, key, value in (
                (12, "roughness_length_momentum", "macdonald"),
                (13, "roughness_length_momentum", "variable"),
                (14, "roughness_length_momentum", "lambdap_dependent"),
                (15, "roughness_sublayer", "HF08"),
            )
        ),
    ],
)
def test_saved_albedo_or_porosity_not_a_number_is_named(
    sample_state, change, saved, named, mode
):
    found = _of_the_rule(_config(change), _state(sample_state, saved), mode)
    assert set(found) == {f"sites[0].{START}{name}" for name in named}
    for name in named:
        finding = found[f"sites[0].{START}{name}"]
        assert finding.severity == "ERROR"
        assert finding.code == "value.not_finite"
        for fact in (f"saved {name}", "not a number", "continues from a saved state"):
            assert fact in finding.message


@pytest.mark.parametrize(
    ("change", "saved"),
    [
        pytest.param(OBSERVED, ALBEDOS, id="20-albedo-with-observed-radiation"),
        pytest.param(
            {},
            {**dict.fromkeys(ALBEDOS, 0.12), "grass_albedo": 0.19, "porosity": 0.2},
            id="1-numbers",
        ),
        pytest.param({}, {"porosity": 0.95}, id="2-above-seasonal-maximum"),
        pytest.param({}, {"porosity": 0.0}, id="lower-limit"),
        pytest.param({}, {"porosity": 1.0}, id="upper-limit"),
        pytest.param({}, {"decidcap": math.nan}, id="storage-capacity"),
    ],
)
def test_saved_albedo_or_porosity_that_the_rule_leaves_alone(
    sample_state, change, saved
):
    report = _report(_config(change), _state(sample_state, saved))
    (record,) = [
        r for r in report.rule_evaluations if r["rule_id"] == "saved_state_values"
    ]
    assert record["status"] == "completed"
    assert not [f for f in report.findings if f["rule_id"] == "saved_state_values"]


def test_configured_albedo_without_a_number_is_not_the_rules_business():
    """Example 21. Without a saved state, the model works out the starting albedo itself."""
    data = _config({})
    data["sites"][0]["initial_states"]["grass"]["alb_id"] = None
    assert _of_the_rule(data, None) == {}


def test_each_site_is_judged_on_its_own_saved_albedo_and_porosity(sample_state):
    state = _state(sample_state, NO_POROSITY, {"grass_albedo": math.nan})
    assert set(_of_the_rule(_config({}, {}), state)) == {
        f"sites[0].{START}dectr.porosity_id",
        f"sites[1].{START}grass.alb_id",
    }


@pytest.mark.parametrize(
    "change",
    [
        {"model.physics.net_radiation": "no_such_scheme"},
        {"model.physics.snow": "no_such_scheme"},
        {**OBSERVED, "model.physics.snow": "no_such_scheme"},
    ],
)
def test_misspelt_scheme_does_not_hide_other_damage(sample_state, change):
    """Only the albedo waits for the radiation and snow options."""
    data = _config(change)
    state = _state(
        sample_state,
        {**ALBEDOS, **NO_POROSITY, "paved_store": math.nan, "grass_lai": math.nan},
    )
    assert set(_of_the_rule(data, state, status="blocked")) == {
        STORE.format("paved"),
        LAI_ID,
        "sites[0].initial_states.dectr.porosity_id",
    }


@pytest.mark.parametrize(
    ("change", "value"),
    [
        pytest.param({}, -5, id="16-negative"),
        pytest.param({}, -999, id="17-sentinel"),
        pytest.param({}, 1.5, id="18-above-one"),
        pytest.param(
            {"model.physics.roughness_length_momentum": "macdonald"},
            -5,
            id="19-computed",
        ),
        pytest.param(
            {COVER + "dectr.sfr": 0.0, COVER + "paved.sfr": 0.45},
            1.5,
            id="outside-without-trees",
        ),
    ],
)
def test_saved_porosity_outside_physical_limits(sample_state, change, value):
    state = _state(sample_state, {"porosity": value})
    found = _of_the_rule(_config(change), state)
    path = "sites[0].initial_states.dectr.porosity_id"
    assert list(found) == [path]
    assert found[path].severity == "ERROR"
    assert found[path].code == "value.out_of_range"
    for fact in (
        "saved dectr.porosity_id",
        f"{value:g}",
        "outside 0 to 1",
        "continues from a saved state",
    ):
        assert fact in found[path].message


@pytest.mark.parametrize(
    "change",
    [
        {"model.physics.roughness_length_momentum": "macdonald"},
        {"model.physics.roughness_sublayer": "HF08"},
    ],
)
def test_other_error_does_not_hide_porosity(sample_state, change):
    state = _state(sample_state, {**NO_POROSITY, "paved_store": math.nan})
    assert set(_of_the_rule(_config(change), state)) == {
        STORE.format("paved"),
        "sites[0].initial_states.dectr.porosity_id",
    }


@pytest.mark.parametrize(("surface", "value"), [("grass", 0.9), ("evetr", 1.5)])
def test_numeric_albedo_is_left_to_the_range_rule(sample_state, surface, value):
    state = _state(sample_state, {f"{surface}_albedo": value})
    data = _config({})
    report = _report(data, state)
    assert not any(f["rule_id"] == "saved_state_values" for f in report.findings)
    assert any(
        f["rule_id"] == "vegetation_albedo_range" and f["severity"] == "ERROR"
        for f in report.findings
    )
    data["strict_initial_state_bounds"] = False
    assert _of_the_rule(data, state) == {}


@pytest.mark.parametrize("sites", [1, 2])
@pytest.mark.parametrize(
    ("surface", "fraction"),
    [
        ("dectr", "abc"),
        ("dectr", 1.5),
        ("grass", -0.1),
        ("paved", 1.5),
        ("paved", 0.431),
    ],
)
def test_bad_fraction_does_not_hide_saved_values(
    sample_state, sites, surface, fraction
):
    data = _config({COVER + surface + ".sfr": fraction}, *([{}] * (sites - 1)))
    damaged = {
        **NO_POROSITY,
        "grass_albedo": math.nan,
        "grass_lai": math.nan,
        "paved_store": math.nan,
        "dectr_store": -1.0,
    }
    state = _state(sample_state, *([damaged] * sites))
    report = _report(data, state)
    assert any(i.rule_id != "saved_state_values" for i in report.errors)
    assert not any(i.rule_id == "restart_readiness" for i in report.errors)
    if isinstance(fraction, float) and 0 < fraction < 1:  # Sum is 1.001.
        _assert_upstream_block(report, "restart_readiness")
    expected = {
        f"sites[{index}].initial_states.{field}"
        for index in range(sites)
        for field in (
            "dectr.porosity_id",
            "grass.alb_id",
            "grass.lai_id",
            "paved.soilstore",
        )
    }
    # Only a negative store needs the area of its own surface.
    for index in range(sites):
        if index or surface != "dectr":
            expected.add(f"sites[{index}].initial_states.dectr.soilstore")
    assert {
        i.yaml_path for i in report.errors if i.rule_id == "saved_state_values"
    } == expected


# Independent examples for #3518. Each positional field after the saved
# values is an expected error. An empty list of fields means silence.
GRASS = "grass.alb_id"
POROSITY = "dectr.porosity_id"
ALBEDO_FIELDS = ("evetr.alb_id", "dectr.alb_id", GRASS)
RADIATION = "model.physics.net_radiation"
SNOW_OPTION = "model.physics.snow"
ALL_FOUR = {**ALBEDOS, **NO_POROSITY}
DAMAGED = {**ALL_FOUR, "paved_store": math.nan, "grass_lai": math.nan}
BOTH = {"grass_albedo": math.nan, **NO_POROSITY}


def _case(number, saved, *fields, change=None, outside=False, **settings):
    grids = saved if isinstance(saved, tuple) else (saved,)
    changes = change if isinstance(change, tuple) else (change or {},) * len(grids)
    expected = {
        field
        if field.startswith("sites[")
        else f"sites[0].{START}{field}": "value.out_of_range"
        if outside and field.endswith(POROSITY)
        else "value.not_finite"
        for field in fields
    }
    return pytest.param(changes, grids, expected, settings, id=number)


# Keep one row per independent example.
# fmt: off
INDEPENDENT_CASES = [
    _case("B01", {"porosity": 0.0}),
    _case("B02", {"porosity": 1.0}),
    _case("B03", {"porosity": 1.0000000000000002}, POROSITY, outside=True),
    _case("B04", {"porosity": -1e-12}, POROSITY, outside=True),
    _case("B05", {"porosity": 0.9999999999999999}),
    _case("B06", {"porosity": 1e-12}),
    _case("B07", {"porosity": 0.05}),
    _case("B10", {"porosity": 60.0}, POROSITY, outside=True),
    _case("B13", {"grass_albedo": 0.5}),
    _case("B14", {"dectr_albedo": -0.1}),
    _case("B15", {"grass_albedo": 0.5}, top={"strict_initial_state_bounds": False}),
    _case("B16", {"evetr_albedo": 0.9}),
    _case("B17", {"evetr_albedo": 1.1}),
    _case("B18", {"grass_albedo": 0.21}),
    _case("B19", {"grass_albedo": math.nan}, GRASS, top={"strict_initial_state_bounds": False}),
    _case("B20", {"porosity": 1.5}, POROSITY, top={"strict_initial_state_bounds": False}, outside=True),
    _case("B21", {"grass_albedo": math.nan}, GRASS, change={COVER + "grass.sfr": 0.0, COVER + "paved.sfr": 0.46}),
    _case("B22", {"dectr_albedo": math.nan}, "dectr.alb_id", change={COVER + "dectr.sfr": 0.0, COVER + "paved.sfr": 0.45}),
    _case("B23", ALL_FOUR, *ALBEDO_FIELDS, POROSITY, change={COVER + "dectr.sfr": 0.0, COVER + "grass.sfr": 0.0, COVER + "paved.sfr": 0.48}),
    _case("B24", {"porosity": 1.5}, POROSITY, change={COVER + "dectr.sfr": 0.0, COVER + "paved.sfr": 0.45}, outside=True),
    _case("B25", {"porosity": 0.95}, change={COVER + "dectr.sfr": 0.0, COVER + "paved.sfr": 0.45}),
    _case("B26", {"evetr_albedo": math.nan}, "evetr.alb_id", change={COVER + "evetr.sfr": 0.02, COVER + "paved.sfr": 0.41}),
    _case("B27", ALL_FOUR, POROSITY, change={RADIATION: 0}),
    _case("B28", ALL_FOUR, POROSITY, change={RADIATION: {"value": 0}}),
    _case("B29", ALL_FOUR, POROSITY, change={RADIATION: {"value": "observed"}}),
    _case("B30", ALL_FOUR, POROSITY, change={RADIATION: "OBSERVED"}),
    _case("B31", ALL_FOUR, POROSITY, change={RADIATION: "forcing"}),
    _case("B32", ALL_FOUR, POROSITY, change={RADIATION: {"forcing": None}}),
    _case("B33", ALL_FOUR, POROSITY, change={RADIATION: "0"}),
    _case("B34", ALBEDOS, change={RADIATION: "observed", SNOW_OPTION: 0}),
    _case("B35", ALBEDOS, change={RADIATION: "observed", SNOW_OPTION: {"value": "disabled"}}),
    _case("B36", ALBEDOS, change={RADIATION: "observed", SNOW_OPTION: False}),
    _case("B37", ALBEDOS, change={RADIATION: "observed"}, drop=[SNOW_OPTION]),
    _case("B38", {"porosity": 1.5}, POROSITY, change={RADIATION: "observed"}, outside=True),
    _case("B39", {"grass_albedo": 5.0}, change={RADIATION: "observed"}),
    _case("B40", ALBEDOS, *ALBEDO_FIELDS, change={RADIATION: {"narp": {"ldown": "observed"}}}, mode="public"),
    _case("B41", ALBEDOS, *ALBEDO_FIELDS, change={RADIATION: "ldown_observed"}, mode="public"),
    _case("B42", ALBEDOS, *ALBEDO_FIELDS, change={RADIATION: 1}, mode="public"),
    _case("B43", ALBEDOS, *ALBEDO_FIELDS, change={RADIATION: {"narp": {"ldown": "cloud"}}}, mode="public"),
    _case("B44", ALBEDOS, *ALBEDO_FIELDS, change={RADIATION: {"value": 3}}, mode="public"),
    _case("B45", ALBEDOS, *ALBEDO_FIELDS, change={RADIATION: {"spartacus": {"ldown": "observed"}}}, mode="dev"),
    _case("B46", BOTH, GRASS, POROSITY, drop=[RADIATION]),
    _case("B47", ALBEDOS, *ALBEDO_FIELDS, change={RADIATION: "observed", SNOW_OPTION: 1}, mode="dev"),
    _case("B48", {"evetr_albedo": math.nan}, "evetr.alb_id", change={RADIATION: "observed", SNOW_OPTION: {"value": "enabled"}}, mode="dev"),
    _case("B49", {"grass_albedo": math.nan}, GRASS, change={RADIATION: "observed", SNOW_OPTION: "enabled"}),
    _case("B50", {"dectr_albedo": math.nan}, "dectr.alb_id", change={SNOW_OPTION: "enabled"}, mode="dev"),
    _case("B51", BOTH, GRASS, POROSITY, drop=[SNOW_OPTION]),
    _case("B52", DAMAGED, POROSITY, "paved.soilstore", "grass.lai_id", change={RADIATION: "nonsense"}, mode="dev"),
    _case("B53", DAMAGED, POROSITY, "paved.soilstore", "grass.lai_id", change={RADIATION: 999}, mode="dev"),
    _case("B54", DAMAGED, POROSITY, "paved.soilstore", "grass.lai_id", change={RADIATION: ["observed"]}, mode="dev"),
    _case("B55", DAMAGED, POROSITY, "paved.soilstore", "grass.lai_id", change={SNOW_OPTION: "maybe"}, mode="dev"),
    _case("B56", DAMAGED, POROSITY, "paved.soilstore", "grass.lai_id", change={SNOW_OPTION: 7}, mode="dev"),
    _case("B57", DAMAGED, POROSITY, "paved.soilstore", "grass.lai_id", change={RADIATION: "nonsense", SNOW_OPTION: "enabled"}, mode="dev"),
    _case("B58", ALL_FOUR, POROSITY, change={RADIATION: None}),
    _case("B59", ALL_FOUR, *ALBEDO_FIELDS, POROSITY, change={"model.physics.roughness_length_momentum": "nonsense"}),
    _case("B60", ALL_FOUR, *ALBEDO_FIELDS, POROSITY, change={"model.physics.roughness_sublayer": 42}),
    _case("B61", NO_POROSITY, POROSITY, change={"model.physics.roughness_length_momentum": 3}),
    _case("B62", {"porosity": 1.5}, POROSITY, change={"model.physics.roughness_sublayer": 1}, outside=True),
    _case("B63", {"porosity": -999.0}, POROSITY, change={"model.physics.roughness_sublayer": "HF08", "model.physics.roughness_length_momentum": "macdonald"}, outside=True),
    _case("B64", NO_POROSITY, POROSITY, drop=["model.physics.roughness_length_momentum", "model.physics.roughness_sublayer"]),
    _case("B65", {"porosity": 1.5}, POROSITY, change={"initial_states.dectr.porosity_id": 0.3}, outside=True),
    _case("B66", {"porosity": 0.4}, change={"initial_states.dectr.porosity_id": None}),
    _case("B67", {"porosity": 0.4}, change={"initial_states.dectr.porosity_id": 1.5}),
    _case("B68", {"grass_albedo": math.nan}, GRASS, change={"initial_states.grass.alb_id": None}),
    _case("B69", {}, change={"initial_states.grass.alb_id": 0.19}),
    _case("B70", BOTH, GRASS, POROSITY, drop_site=["initial_states.grass.alb_id", "initial_states.dectr.porosity_id"]),
    _case("B71", {"grass_albedo": math.nan, "porosity": 1.5, "paved_store": math.nan, "evetr_lai": math.nan}, GRASS, POROSITY, "paved.soilstore", "evetr.lai_id", outside=True),
    _case("B72", {"grass_albedo": math.nan, "dectr_albedo": 0.5}, GRASS),
    _case("B73", {"decidcap": math.nan}),
    _case("B74", BOTH, GRASS, POROSITY, change={COVER + "paved.sfr": 0.8}),
    _case("B75", {"porosity": 1.5}, POROSITY, change={COVER + "dectr.porosity_min_decidous": 0.1}, outside=True),
    _case("B76", NO_POROSITY, POROSITY, change={COVER + "dectr.sfr": {"value": "much"}, "model.physics.roughness_length_momentum": "macdonald"}),
    _case("B77", {"porosity": 1.5}, POROSITY, change={"properties.z": {"value": "high"}, "model.physics.roughness_sublayer": "HF08"}, outside=True),
    _case("B78", {"grass_albedo": math.nan}, GRASS, change={COVER + "grass.alb_min": 0.5}),
    _case("B79", ({}, {"porosity": 1.5, "grass_albedo": math.nan}), "sites[1].initial_states.dectr.porosity_id", "sites[1].initial_states.grass.alb_id", outside=True),
    _case("B80", ({"dectr_albedo": math.nan}, NO_POROSITY), "dectr.alb_id", "sites[1].initial_states.dectr.porosity_id"),
    _case("B81", ({}, {"porosity": 1.5}), POROSITY, swap=True, outside=True),
    _case("B82", ({"porosity": 1.0}, {"porosity": 0.0}), change=({"initial_states.dectr.porosity_id": 0.3}, {"initial_states.dectr.porosity_id": 0.7})),
    _case("B83", {"porosity": 1.5}, POROSITY, mode="dev", outside=True),
    _case("B84", ALL_FOUR, *ALBEDO_FIELDS, POROSITY, source="file"),
    _case("B85", ALL_FOUR, *ALBEDO_FIELDS, POROSITY, source="config"),
    _case("B86", ALBEDOS, change={RADIATION: "observed"}, source="config"),
    _case("B88", {}, source="file"),
    _case("B89", {"grass_albedo": math.nan, "porosity": 1.5}, GRASS, POROSITY, opts={"science_fixes": "apply"}, outside=True),
    _case("B90", NO_POROSITY, POROSITY, opts={"science_fixes": "off"}),
    _case("B91", {"grass_albedo": math.nan, "porosity": 1.5}, GRASS, POROSITY, opts={"continue_on_error": False}, outside=True),
    _case("B92", None, change={"initial_states.dectr.porosity_id": None}),
    _case("B93", None, change={"initial_states.dectr.porosity_id": 1.5}),
    _case("B94", None, change={"initial_states.grass.alb_id": math.nan}),
    _case("B95", BOTH, GRASS, POROSITY, change={COVER + "paved.sfr": 0.8, "model.physics.roughness_length_momentum": "macdonald"}),
    _case("B96", BOTH, GRASS, POROSITY, change={COVER + "paved.sfr": 0.431}),
    _case("B97", BOTH, GRASS, POROSITY, change={COVER + "paved.sfr": {"value": "much"}}),
    _case("B98", BOTH, GRASS, POROSITY, change={COVER + "grass.sfr": {"value": "much"}}),
    _case("B99", BOTH, GRASS, POROSITY, change={COVER + "evetr.sfr": -0.1, COVER + "paved.sfr": 0.53}),
    _case("B100", BOTH, GRASS, POROSITY, change={COVER + "paved.soil_store_capacity": {"value": "deep"}}),
    _case("B101", BOTH, GRASS, POROSITY, change={COVER + "dectr.porosity_min_deciduous": {"value": "low"}}),
    _case("B102", BOTH, GRASS, POROSITY, change={COVER + "grass.alb_max": {"value": "bright"}}),
    _case("B103", BOTH, GRASS, POROSITY, change={"initial_states.dectr.porosity_id": {"value": "open"}}),
    _case("B104", BOTH, GRASS, POROSITY, change={"initial_states.grass.alb_id": {"value": "green"}}),
    _case("B105", BOTH, GRASS, POROSITY, change={"initial_states.paved.soilstore": {"value": "wet"}}),
    _case("B106", BOTH, GRASS, POROSITY, change={"properties.lat": {"value": "north"}}),
    _case("B107", BOTH, GRASS, POROSITY, change={"properties.surfacearea": {"value": "large"}}),
    _case("B108", BOTH, GRASS, POROSITY, change={"properties.vertical_layers.nlayer": {"value": "three"}}),
    _case("B109", BOTH, GRASS, POROSITY, change={"model.physics.storage_heat": "nonsense"}),
    _case("B110", BOTH, GRASS, POROSITY, change={"model.control.tstep": "five"}),
    _case("B111", BOTH, GRASS, POROSITY, drop_site=[COVER + "dectr"]),
    _case("B112", BOTH, GRASS, POROSITY, drop_site=["initial_states.grass"]),
    _case("B113", ({}, BOTH), "sites[1].initial_states.grass.alb_id", "sites[1].initial_states.dectr.porosity_id", change=({COVER + "paved.sfr": 0.8}, {})),
    _case("B114", {"paved_store": math.nan}, "paved.soilstore", change={COVER + "paved.sfr": 0.8}),
    _case("B115", {"grass_albedo": math.nan, "paved_store": math.nan}, GRASS, "paved.soilstore", change={COVER + "dectr.sfr": {"value": "much"}}),
]
# fmt: on


@pytest.mark.parametrize(
    ("changes", "grids", "expected", "settings"), INDEPENDENT_CASES
)
def test_independent_saved_values(
    sample_state, tmp_path, changes, grids, expected, settings
):
    data = _config(*changes)
    data.update(settings.get("top", {}))
    for key, root in (("drop", data), ("drop_site", data["sites"][0])):
        for path in settings.get(key, ()):
            parent = root
            *parts, leaf = path.split(".")
            for part in parts:
                parent = parent[part]
            del parent[leaf]
    if settings.get("swap"):
        data["sites"].reverse()
    by_site = [grids[site["gridiv"] - 1] for site in data["sites"]]
    state = None if grids == (None,) else _state(sample_state, *grids)
    source = settings.get("source")
    if source:
        path = tmp_path / "config.yml"
        path.write_text(yaml.safe_dump(data), encoding="utf-8")
        data = path if source == "file" else SUEWSConfig.from_yaml(str(path))
        if source == "file":
            state = state.to_file(tmp_path / "state.json")

    options = {"science_fixes": "suggest", **settings.get("opts", {})}
    report = validate_config(
        data,
        checkpoint=state,
        mode=settings.get("mode", "public"),
        forcing="off",
        **options,
    )
    found = [i for i in report.issues if i.rule_id == "saved_state_values"]
    assert len(found) == len(expected)
    assert {i.yaml_path: i.code for i in found} == expected
    for issue in found:
        assert issue in report.errors
        assert issue.suggested_value is None and not issue.changes
        field = issue.yaml_path.split(START)[1]
        assert f"saved {field}" in issue.message
        assert "continues from a saved state" in issue.message
        if issue.code == "value.out_of_range":
            assert str(by_site[issue.site_index]["porosity"]) in issue.message
            assert "outside 0 to 1" in issue.message
            if START + POROSITY in changes[issue.site_index]:
                assert (
                    str(changes[issue.site_index][START + POROSITY])
                    not in issue.message
                )
        else:
            assert "not a number" in issue.message


def _assert_upstream_block(report, rule):
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule]
    assert record["status"] == "blocked"
    assert record["reason"] == "upstream_failed"


def _assert_export_block(report, index):
    _assert_upstream_block(report, "restart_readiness")
    assert not any(i.rule_id == "restart_readiness" for i in report.errors)
    assert any(i.rule_id != "saved_state_values" for i in report.errors)
    assert {
        i.yaml_path for i in report.errors if i.rule_id == "saved_state_values"
    } == {f"sites[{index}].initial_states.{field}" for field in (GRASS, POROSITY)}


def _forced_report(tmp_path, data, state):
    data["model"]["control"].update(
        start_time="2012-01-02 01:05:00", end_time="2012-01-02 02:00:00"
    )
    path = tmp_path / "restart.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    return validate_config(path, forcing="on", checkpoint=state)


def _config_errors(report):
    return [
        (i.rule_id, i.yaml_path)
        for i in report.errors
        if i.rule_id != "saved_state_values"
    ]


def test_native_preflight_distinguishes_configuration_and_state(sample_state):
    bridge = import_module("supy.suews_bridge")
    runner = import_module("supy._run_rust")
    config = SUEWSConfig.from_dict(_config({}))
    _, (document,) = runner._grid_config_jsons(config)
    preflight = bridge.validate_checkpoint_preflight
    preflight(document, sample_state.grid_states[1])
    with pytest.raises(RuntimeError) as state_error:
        preflight(document, "{}")
    assert type(state_error.value) is RuntimeError

    bad = json.loads(document)
    bad["sites"][0]["properties"]["land_cover"]["paved"]["soil_depth"] = None
    with pytest.raises(bridge.PreflightConfigError) as error:
        preflight(json.dumps(bad), "{}")
    assert isinstance(error.value, RuntimeError)
    assert error.value.field == "sites[gridiv=1].properties.land_cover.paved.soil_depth"
    assert str(error.value) == (
        f"simulation failed (code -1): `{error.value.field}` is null; it must be a number"
    )
    with pytest.raises(bridge.PreflightConfigError) as malformed:
        preflight("[", "{}")
    assert malformed.value.field is None


@pytest.mark.parametrize("forcing", ["off", "on"])
@pytest.mark.parametrize("index", [0, 1])
def test_native_config_error_in_file(sample_state, tmp_path, forcing, index):
    data = _config({COVER + "paved.soil_depth": math.nan}, *([{}] * index))
    state = _state(sample_state, *([{}] * index), BOTH)
    path = tmp_path / "restart.yml"
    if forcing == "on":
        report = _forced_report(tmp_path, data, state)
    else:
        path.write_text(yaml.safe_dump(data), encoding="utf-8")
        report = _report(path, state)
    _assert_export_block(report, index)
    assert _config_errors(report) == [
        ("invalid_field_value", f"sites[0].{COVER}paved.soil_depth")
    ]


@pytest.fixture
def only_the_engine_misses_the_albedo(monkeypatch):
    """Hand over a starting albedo of None, which the export otherwise fills in."""
    monkeypatch.setattr(SUEWSConfig, "_fill_vegetation_albedo", lambda self: None)


@pytest.mark.usefixtures("only_the_engine_misses_the_albedo")
@pytest.mark.parametrize("field", ["soil_depth", "alb_id"])
def test_native_config_error_live(sample_state, field):
    sim = SUEWSSimulation.from_checkpoint(_config({}), _state(sample_state, BOTH))
    sim.update_forcing(FORCING)
    site = sim.config.sites[0]
    if field == "soil_depth":
        site.properties.land_cover.paved.soil_depth.value = math.nan
    else:
        site.initial_states.grass.alb_id = None
    report = sim.check_readiness(
        start_date="2012-01-02 01:05:00", end_date="2012-01-02 02:00:00"
    )
    _assert_export_block(report, 0)
    if field == "soil_depth":
        assert _config_errors(report) == [
            ("invalid_field_value", f"sites[0].{COVER}paved.soil_depth")
        ]
    else:
        assert _config_errors(report) == [("pydantic_model", None)]
        assert any("grass.alb_id` is missing" in i.message for i in report.errors)


@pytest.mark.usefixtures("only_the_engine_misses_the_albedo")
def test_run_preserves_native_config_refusal(sample_state):
    sim = SUEWSSimulation.from_checkpoint(_config({}), _state(sample_state, BOTH))
    sim.update_forcing(FORCING)
    sim.config.sites[0].initial_states.grass.alb_id = None
    with pytest.raises(RuntimeError) as exc:
        sim.run(start_date="2012-01-02 01:05:00", end_date="2012-01-02 02:00:00")
    assert str(exc.value) == (
        "grid 1: simulation failed (code -1): "
        "`sites[gridiv=1].initial_states.grass.alb_id` is missing; "
        "the bridge does not fill in a value, give it in the YAML"
    )


@pytest.fixture
def only_the_engine_adds_fractions(monkeypatch):
    """Make the sum of the fractions a fault that no Python check reports."""
    monkeypatch.setattr(hard_invariants, "LAND_COVER_SUM_PASS_TOL", 1.0)


@pytest.mark.usefixtures("only_the_engine_adds_fractions")
@pytest.mark.parametrize("other_error", [False, True])
def test_native_fraction_refusal_preserves_message(sample_state, other_error):
    second = {COVER + "paved.soil_depth": math.nan} if other_error else {}
    data = _config({COVER + "paved.sfr": 0.4301}, second)
    report = _report(data, _state(sample_state, {}, BOTH))
    _assert_export_block(report, 1)
    expected = [("pydantic_model", None)]
    if other_error:
        expected.append(("invalid_field_value", f"sites[1].{COVER}paved.soil_depth"))
    assert sorted(_config_errors(report)) == sorted(expected)
    assert any("sum to 1.000100" in i.message for i in report.errors)


@pytest.mark.parametrize("name", ["dz", "rho_cp", "k"])
@pytest.mark.parametrize("live", [False, True])
def test_dyohm_layer_error_keeps_saved_values(sample_state, tmp_path, name, live):
    # The engine finds this fault after it has read the saved state.
    data = _config({}, {})
    data["model"]["physics"]["storage_heat"] = "dyohm"
    for site in data["sites"]:
        site["properties"]["lambda_c"] = 1.5
    state = _state(sample_state, {}, BOTH)
    field = COVER + "paved.thermal_layers." + name
    if live:
        sim = SUEWSSimulation.from_checkpoint(data, state)
        sim.update_forcing(FORCING)
        layers = sim.config.sites[1].properties.land_cover.paved.thermal_layers
        getattr(layers, name).value[0] = 0.0
        report = sim.check_readiness(
            start_date="2012-01-02 01:05:00", end_date="2012-01-02 02:00:00"
        )
    else:
        land_cover = data["sites"][1]["properties"]["land_cover"]
        land_cover["paved"]["thermal_layers"][name]["value"][0] = 0.0
        report = _forced_report(tmp_path, data, state)
    _assert_export_block(report, 1)
    assert _config_errors(report) == [("thermal_layers_positive", f"sites[1].{field}")]


@pytest.mark.usefixtures("only_the_engine_adds_fractions")
@pytest.mark.parametrize("bad_first", [False, True])
def test_unfit_state_beside_a_refused_configuration(sample_state, bad_first):
    # Only the engine finds either fault, each at a site of its own.
    changes = [
        {COVER + "paved.sfr": 0.4301},
        {"properties.vertical_layers.nlayer": 2},
    ]
    if not bad_first:
        changes.reverse()
    report = _report(_config(*changes), _state(sample_state, BOTH, BOTH))
    _assert_upstream_block(report, "saved_state_values")
    messages = {i.rule_id: i.message for i in report.errors}
    assert sorted(i.rule_id for i in report.errors) == [
        "pydantic_model",
        "restart_readiness",
    ]
    assert "sum to 1.000100" in messages["pydantic_model"]
    assert "nlayer" in messages["restart_readiness"]


@pytest.mark.usefixtures("only_the_engine_adds_fractions")
def test_every_site_the_engine_refuses_is_reported(sample_state):
    change = {COVER + "paved.sfr": 0.4301}
    report = _report(_config(change, change), _state(sample_state, {}, BOTH))
    _assert_export_block(report, 1)
    messages = [i.message for i in report.errors if i.rule_id == "pydantic_model"]
    assert len(messages) == 2
    for number, message in enumerate(messages, start=1):
        assert f"sites[gridiv={number}]" in message
        assert "sum to 1.000100" in message


@pytest.mark.usefixtures("only_the_engine_adds_fractions")
def test_native_layer_check_waits_for_accepted_configuration(sample_state):
    data = _config({
        "properties.vertical_layers.nlayer": 2,
        COVER + "paved.sfr": 0.4301,
    })
    state = _state(sample_state, BOTH)
    _assert_export_block(_report(data, state), 0)
    data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] = 0.43
    report = _report(data, state)
    _assert_upstream_block(report, "saved_state_values")
    assert not any(i.rule_id == "saved_state_values" for i in report.issues)
    assert any(
        i.rule_id == "restart_readiness" and "nlayer" in i.message
        for i in report.errors
    )


@pytest.mark.parametrize("forcing", ["off", "on"])
@pytest.mark.parametrize("index", [0, 1])
@pytest.mark.parametrize(
    ("missing", "rule"),
    [
        ("lambda_c", "dyohm_storage_inputs"),
        ("storage_drain_params", "drainage_blocks_present"),
        ("ohm_coef", "ohm_coefficients_present"),
    ],
)
def test_export_error_keeps_saved_values(
    sample_state, tmp_path, index, missing, rule, forcing
):
    data = _config(*([{}] * (index + 1)))
    props = data["sites"][0]["properties"]
    if missing == "lambda_c":
        data["model"]["physics"]["storage_heat"] = "dyohm"
        del props[missing]
    else:
        del props["land_cover"]["paved"][missing]
    state = _state(sample_state, *([{}] * index), BOTH)
    report = (
        _forced_report(tmp_path, data, state)
        if forcing == "on"
        else _report(data, state)
    )
    _assert_export_block(report, index)
    field = missing if missing == "lambda_c" else f"land_cover.paved.{missing}"
    assert _config_errors(report) == [(rule, f"sites[0].properties.{field}")]


@pytest.mark.parametrize(
    ("field", "rule"),
    [
        ("soil_depth", "soil_depth_capacity"),
        ("alb_max", "pydantic_model"),
        ("sfr", "land_cover"),
    ],
)
def test_live_export_error_keeps_saved_values(sample_state, field, rule):
    sim = SUEWSSimulation.from_checkpoint(_config({}), _state(sample_state, BOTH))
    sim.update_forcing(FORCING)
    cover = sim.config.sites[0].properties.land_cover
    if field == "soil_depth":
        cover.paved.soil_depth.value = 0.0
    elif field == "alb_max":
        cover.grass.alb_max.value = 2.0
    else:
        cover.paved.sfr.value = 0.8
    period = {"start_date": "2012-01-02 01:05:00", "end_date": "2012-01-02 02:00:00"}
    report = sim.check_readiness(**period)
    _assert_export_block(report, 0)
    surface = "grass" if field == "alb_max" else "paved"
    assert _config_errors(report) == [(rule, f"sites[0].{COVER}{surface}.{field}")]


def test_run_names_the_export_error_of_an_edited_configuration(sample_state):
    sim = SUEWSSimulation.from_checkpoint(_config({}), _state(sample_state, BOTH))
    sim.update_forcing(FORCING)
    cover = sim.config.sites[0].properties.land_cover
    cover.paved.soil_depth.value = 0.0
    cover.grass.alb_max.value = 2.0
    cover.paved.sfr.value = 0.8
    with pytest.raises(ValueError) as refusal:
        sim.config.validate_for_engine()
    with pytest.raises(ValueError) as run:
        sim.run(start_date="2012-01-02 01:05:00", end_date="2012-01-02 02:00:00")
    assert str(run.value) == str(refusal.value)


def test_grid_mismatch_beside_export_error(sample_state):
    data = _config({})
    del data["sites"][0]["properties"]["land_cover"]["paved"]["ohm_coef"]
    report = _report(data, _state(sample_state, BOTH, {}))
    assert any(i.code == "runtime.restart_grid_mismatch" for i in report.errors)
    assert any(i.rule_id == "ohm_coefficients_present" for i in report.errors)
    assert not any(i.rule_id == "saved_state_values" for i in report.issues)
    _assert_upstream_block(report, "saved_state_values")


def test_member_fit_waits_for_export(sample_state):
    record = _state(sample_state, BOTH).to_dict()
    payload = json.loads(json.dumps(record["grid_states"]))["1"]
    if isinstance(payload, str):
        payload = json.loads(payload)
    del payload.get("state", payload)["members"]["heat_state"]
    record["grid_states"] = {"1": payload}
    state = SUEWSCheckpoint.from_dict(record)
    data = _config({})
    report = _report(data, state)
    assert any(i.rule_id == "restart_readiness" for i in report.errors)
    assert not any(i.rule_id == "saved_state_values" for i in report.issues)
    _assert_upstream_block(report, "saved_state_values")
    del data["sites"][0]["properties"]["land_cover"]["paved"]["ohm_coef"]
    _assert_export_block(_report(data, state), 0)


@pytest.mark.parametrize("route", ["off", "on", "live"])
def test_export_error_without_a_catalogue_finding(
    sample_state, tmp_path, monkeypatch, route
):
    def refuse_export(config):
        raise ValueError("cannot serialise the configuration")

    state = _state(sample_state, BOTH)
    data = _config({})
    if route == "live":
        sim = SUEWSSimulation.from_checkpoint(data, state)
    monkeypatch.setattr("supy._run_rust._grid_config_jsons", refuse_export)
    if route == "live":
        report = sim.check_readiness(
            start_date="2012-01-02 01:05:00", end_date="2012-01-02 02:00:00"
        )
    elif route == "on":
        report = _forced_report(tmp_path, data, state)
    else:
        report = _report(data, state)
    _assert_export_block(report, 0)
    assert _config_errors(report) == [("pydantic_model", None)]
    assert any("cannot serialise" in i.message for i in report.errors)


def test_run_preserves_export_error(sample_state, monkeypatch):
    sim = SUEWSSimulation.from_checkpoint(_config({}), _state(sample_state, BOTH))
    sim.update_forcing(FORCING)

    def refuse_export(config):
        raise ValueError("cannot serialise the configuration")

    monkeypatch.setattr("supy._run_rust._grid_config_jsons", refuse_export)
    with pytest.raises(ValueError, match=r"^cannot serialise the configuration$"):
        sim.run(start_date="2012-01-02 01:05:00", end_date="2012-01-02 02:00:00")


def test_run_refuses_a_saved_albedo_before_the_kernel_does(tmp_path):
    """The run stopped inside the model, with code 109, before this was checked."""
    checkpoint = _first_run(tmp_path, DIRECT)
    simulation = SUEWSSimulation.from_checkpoint(
        _config(DIRECT), _state(checkpoint, {"grass_albedo": math.nan})
    )
    simulation.update_forcing(FORCING)
    with pytest.raises(ValueError, match=r"saved grass\.alb_id is not a number"):
        simulation.run(start_date="2012-01-02 01:05:00", end_date="2012-01-02 02:00:00")


def test_run_names_missing_checkpoint_porosity(tmp_path):
    """A valid configured porosity cannot replace the missing saved value."""
    change = {"model.physics.roughness_length_momentum": "macdonald"}
    checkpoint = _first_run(tmp_path, change)
    period = {"start_date": "2012-01-02 01:05:00", "end_date": "2012-01-02 02:00:00"}

    def restart(state):
        simulation = SUEWSSimulation.from_checkpoint(_config(change), state)
        simulation.update_forcing(FORCING)
        return simulation

    assert len(restart(checkpoint).run(**period).df) == 12  # One hour at five minutes.
    simulation = restart(_state(checkpoint, {"porosity": math.nan}))
    field = "sites[0].initial_states.dectr.porosity_id"
    report = simulation.check_readiness(**period)
    assert any(field in rec.get("blocked_by", ()) for rec in report.rule_evaluations)

    assert report.verdict == "cannot_run"
    with pytest.raises(ValueError, match=r"saved dectr\.porosity_id") as exc:
        simulation.run(**period)
    message = str(exc.value)
    assert message.count(field) == 1
    assert "saved state" in message
    assert "not a number" in message


def test_run_names_only_the_site_with_missing_porosity(sample_state):
    site = _trees(0.6, 60.0)
    data = _config(site, site)
    data["sites"].reverse()  # Grid 2 is the first site.
    checkpoint = _state(sample_state, {}, {"porosity": math.nan})
    simulation = SUEWSSimulation.from_checkpoint(data, checkpoint)
    simulation.update_forcing(FORCING)

    with pytest.raises(ValueError, match="saved state") as exc:
        simulation.run(start_date="2012-01-02 01:05:00", end_date="2012-01-02 02:00:00")
    assert "sites[0].initial_states.dectr.porosity_id" in str(exc.value)
    assert "sites[1]" not in str(exc.value)


def test_run_names_the_reason_an_unfit_state_is_refused(sample_state, tmp_path):
    path = tmp_path / "second.yml"
    path.write_text(yaml.safe_dump(_config(_trees(0.2, 17.2))), encoding="utf-8")
    simulation = SUEWSSimulation.from_checkpoint(
        str(path), _state(sample_state, {}, {})
    )
    simulation.update_forcing(FORCING)
    with pytest.raises(ValueError, match="Checkpoint grid IDs do not match"):
        simulation.run(start_date="2012-01-02 01:05:00", end_date="2012-01-02 03:00:00")


def test_nothing_is_judged_where_the_state_cannot_be_read(sample_state, monkeypatch):
    """Without the compiled model the saved values are unknown, not the configured."""

    def unavailable():
        raise RuntimeError("no compiled model")

    monkeypatch.setattr("supy._run_rust._check_rust_available", unavailable)
    state = _state(sample_state, {"porosity": 0.6})
    assert _errors(_config(_trees(0.2, 17.2)), state) == {}


def test_sites_written_as_a_mapping_keep_their_findings(sample_state):
    data = _config({"properties.z": -1.0})
    data["sites"] = {"KCL": data["sites"][0]}
    assert "sites[0].properties.z" in _errors(data, _state(sample_state, {}))
