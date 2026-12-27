"""Run random valid configurations and check their budgets and near-surface output.

Ordinary tests use the sample site and a few variations of it, so a fault that
needs an unusual combination of options, land cover and weather can stay silent.
This script draws such combinations and checks four things for each run:

1. the radiation, heat and water budgets close;
2. near-surface output is plausible, unless SUEWS itself calls that step doubtful;
3. no value in the main output group is missing or infinite;
4. the run does not stop.

It looks for errors that SUEWS does not report. Values that SUEWS does call
doubtful are no fault here, but a run with many of them gets a line of its own.

Run it from a checkout with SuPy installed::

    python scripts/suews/random_configuration_check.py              # today's seeds
    python scripts/suews/random_configuration_check.py --seed 20261223007 --count 1

Every seed gives one configuration, so a failure is repeated with the seed that
the script prints. ``KNOWN_FAULTS`` lists what is already reported, each entry
with its issue: remove an entry when its issue is closed.
"""

from __future__ import annotations

import argparse
from collections.abc import Callable, Iterable, Iterator
from concurrent.futures import ProcessPoolExecutor
from concurrent.futures.process import BrokenProcessPool
import copy
from dataclasses import dataclass
from datetime import UTC, datetime
import logging
import multiprocessing
from pathlib import Path
import random
import sys
import warnings

import numpy as np
import pandas as pd
import yaml

SURFACES = ["paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"]
OUTPUT_NAMES = ["Paved", "Bldgs", "EveTr", "DecTr", "Grass", "BSoil", "Water"]
VEGETATION = ["evetr", "dectr", "grass"]
STEPS_PER_DAY = 288
SECONDS_PER_STEP = 86400 / STEPS_PER_DAY
RUN_DAYS = 4

# Largest closure errors that count as closed.
FLUX_TOLERANCE = 0.05  # W m-2
WATER_TOLERANCE = 1e-6  # mm per timestep
# The snow module drops up to 6e-5 mm in a step in which a thin store runs dry.
SNOW_WATER_TOLERANCE = 1e-4  # mm per timestep ...
WATER_DRIFT = 5e-3  # ... and mm over the run, so that small errors cannot add up
# Near-surface limits: wide enough for any weather this script draws.
T2_DEPARTURE = 20.0  # K from the forcing air temperature
T2_COLD_MARGIN = 4.0  # K below it, up to which SUEWS never warns
WIND_RATIO = 3.0  # 10 m wind over forcing wind ...
WIND_FLOOR = 1.5  # ... plus this much, because calm runs keep a convective wind [m s-1]
# More than the gust speed adds in calm unstable air. With the limits above, only
# a forcing wind below 1.2 m s-1 leaves room for a gust.
GUST_U10 = 5.0  # m s-1
LATENT_HEAT = 2.5e6  # J kg-1, of condensing vapour
VAPOUR_GAS_CONSTANT = 461.5  # J kg-1 K-1
DRYNESS_MARGIN = 1.5  # RH2 below zero over what the dew alone explains
TURBULENT_FLUX = 3000.0  # W m-2; wet walls and trees reach 1700 in a dry gale
STORAGE_FLUX = 1361.0  # W m-2, the sun above the atmosphere
# Running mean of the wind between the buildings. Among the 1400 DyOHM sites with at
# least 30 % buildings that follow seeds 600000 and 700000, storage heat ran away
# below 0.019 m s-1, and otherwise only above 5 m s-1.
STILL_AIR = 0.03  # m s-1
# Missing by design: cloud cover that was not used, the leaf area of a site without
# plants, and the temperatures of DyOHM where another scheme runs.
MAY_BE_MISSING = ("Fcld", "LAI", "Ts_")
LOWEST_T2_WITH_RH2 = -200.0  # degC
SPIN_UP_STEPS = 72  # six hours for the initial temperatures to settle
MAX_ITERATIONS = 60  # passes for the surface temperature
# The kernel's own statements that a step is doubtful. Other entries of its
# warning log, such as notes on interpolation, say nothing about the results.
NOT_CONVERGED = "surface temperature iteration did not converge"
T2_WARNING = "T2 is further from the forcing air temperature"
UNCONVERGED_SHARE = 0.1  # of the steps, from which a run is worth a line
WARNING_LOG_SIZE = 512  # entries the kernel keeps per run


@dataclass(frozen=True)
class Configuration:
    """One drawn configuration, its forcing, and the options that name it."""

    seed: int
    config: dict
    forcing: pd.DataFrame
    options: dict

    @property
    def fractions(self) -> np.ndarray:
        """Land cover fractions in the order of ``SURFACES``."""
        return np.array(self.options["fractions"])


@dataclass(frozen=True)
class KnownFault:
    """A reported fault: the failing check, the configurations it affects, its issue."""

    check: str
    issue: int
    applies: Callable[[dict], bool]
    detail: str = ""  # text that the failure must contain

    def explains(self, options: dict, check: str, detail: str) -> bool:
        """Tell whether this fault accounts for a failure."""
        return check == self.check and self.detail in detail and self.applies(options)


KNOWN_FAULTS = (
    # The snow module drops irrigation where there is snow or freezing water.
    KnownFault(
        "irrigation with snow",
        3162,
        lambda options: options["snow"] and options["irrigated"],
    ),
    # With the snow module on, evaporation does not leave an open water body.
    KnownFault(
        "evaporation of open water with snow",
        1927,
        lambda options: options["snow"] and options["fractions"][6] > 0,
    ),
    # DyOHM coefficients have no limit above the wind speeds they were fitted for.
    KnownFault(
        "building QS within range",
        3194,
        lambda options: (
            options["storage"].startswith("dyohm")
            and options["weather"] == "windy"
            and options["fractions"][1] > 0
        ),
    ),
    # The same coefficients divide by the wind between the buildings. The check
    # itself finds out whether that wind was almost zero, in any weather.
    KnownFault(
        "building QS in still air",
        3194,
        lambda options: options["storage"].startswith("dyohm"),
    ),
    # The modelled frontal area of buildings is far too low, and the macdonald
    # roughness length of a dense site then falls to almost zero.
    KnownFault(
        "run stopped",
        3165,
        lambda options: (
            options["roughness"] == "macdonald"
            and options["frontal_area"] == "modelled"
            and options["fractions"][1] >= 0.6
        ),
        "cal_Stab",
    ),
    # The storage heat of STEBBS grows without bound where a site exchanges little
    # heat with the air: in a calm, or in light wind over a dense, smooth site.
    KnownFault(
        "run stopped",
        3230,
        lambda options: (
            options["storage"] == "stebbs"
            and options["fractions"][1] > 0
            and (
                options["lowest_wind"] <= 0.5
                or (
                    options["lowest_wind"] <= 1.5
                    and options["roughness"] == "macdonald"
                    and options["fractions"][1] >= 0.7
                )
            )
        ),
        "cal_Stab",
    ),
    # For the next two the check itself tells the steps from others, so every
    # configuration qualifies: the sample year has calm hours of its own.
    # The wind profile keeps a gust speed in calm unstable air.
    KnownFault("U10 in unstable air", 3195, lambda options: True),
    # Strongly cooled surfaces take more dew than the air can supply.
    KnownFault("RH2 with too much dew", 3216, lambda options: True),
)


def _value(value):
    return {"value": value}


def _strip_references(node):
    if isinstance(node, dict):
        return {
            key: _strip_references(item) for key, item in node.items() if key != "ref"
        }
    if isinstance(node, list):
        return [_strip_references(item) for item in node]
    return node


def _sample_inputs() -> tuple[dict, pd.DataFrame]:
    import supy

    sample = Path(supy.__file__).parent / "sample_data" / "sample_config.yml"
    config = _strip_references(yaml.safe_load(sample.read_text(encoding="utf-8")))
    return config, supy.SUEWSSimulation.from_sample_data().forcing.df


def _draw_physics(rng: random.Random, physics: dict) -> dict:
    """Choose a combination of physics options that the validator accepts."""
    options = {
        "radiation": rng.choice(["narp"] * 5 + ["spartacus"] * 3),
        "ldown": rng.choice(["air", "air", "cloud", "observed"]),
    }
    if options["radiation"] == "narp":
        options["storage"] = rng.choice([
            "ohm",
            "ohm",
            "dyohm",
            "dyohm_building",
            "ehc",
            "ehc",
        ])
    else:
        options["storage"] = rng.choice(["ehc", "ehc", "stebbs"])
    storage = options["storage"]
    physics["net_radiation"] = {options["radiation"]: {"ldown": options["ldown"]}}
    physics["storage_heat"] = (
        {"ohm": {"include_qf": False}} if storage == "ohm" else storage
    )
    if storage in {"dyohm", "dyohm_building", "stebbs"}:
        physics["ohm_inc_qf"] = "exclude"
    physics["stebbs"]["enabled"] = storage == "stebbs"

    options["coupling"] = rng.choice(["implicit", "implicit", "explicit"])
    physics["ehc_surface_coupling"] = options["coupling"]
    physics["control_ehc_stability"] = (
        rng.choice(["off", "relax", "secant"])
        if options["coupling"] == "implicit"
        else "off"
    )

    options["emissions"] = rng.choice(["J11", "L11", "J11", "observed"])
    if options["emissions"] == "observed":
        physics["emissions"] = "observed"
    else:
        biogenic = rng.choice([
            "none",
            "none",
            "rectangular",
            "bellucco_local",
            "bellucco_general",
            "conductance",
        ])
        anthropogenic = (
            "none" if biogenic == "none" else rng.choice(["qf_linked", "detailed"])
        )
        physics["emissions"] = {
            "heat": options["emissions"],
            "co2": {"anthropogenic": anthropogenic, "biogenic": biogenic},
        }

    options["roughness"] = rng.choice([
        "fixed",
        "variable",
        "macdonald",
        "lambdap_dependent",
    ])
    physics["roughness_length_momentum"] = options["roughness"]
    physics["roughness_length_heat"] = _value(rng.choice([1, 2, 3, 4, 5]))
    options["sublayer"] = rng.choice([0, 1, 2, 2])
    physics["roughness_sublayer"] = _value(options["sublayer"])
    physics["stability"] = _value(
        rng.choice([3, 4] if options["sublayer"] else [2, 3, 4])
    )
    physics["roughness_sublayer_level"] = _value(rng.choice([0, 1, 2]))
    options["frontal_area"] = rng.choice(["observed", "modelled"])
    physics["frontal_area_index"] = options["frontal_area"]
    physics["surface_conductance"] = _value(rng.choice([1, 2]))
    options["snow"] = (
        options["radiation"] == "narp" and storage == "ohm" and rng.random() < 0.5
    )
    physics["snow"] = "enabled" if options["snow"] else "disabled"
    split = rng.choice(["perez", "reindl", "constant"])
    physics["kdown_split_method"] = (
        {"constant": {"sw_dn_direct_frac": round(rng.random(), 4)}}
        if split == "constant"
        else split
    )
    return options


def _draw_fractions(rng: random.Random, options: dict) -> list[float]:
    """Land cover fractions: any number of surfaces, buildings up to 0.8."""
    present = set(rng.sample(range(7), rng.choice([1, 2, 3, 4, 5, 6, 7, 7, 7])))
    share = np.array([
        rng.gammavariate(1, 1) if index in present else 0.0 for index in range(7)
    ])
    share /= share.sum()
    buildings = share[1]
    # STEBBS needs buildings; SPARTACUS mostly gets them.
    if buildings == 0 and (
        options["storage"] == "stebbs"
        or (options["radiation"] == "spartacus" and rng.random() < 0.8)
    ):
        buildings = 0.2
    buildings = min(buildings, 0.8)
    others = share.copy()
    others[1] = 0.0
    if others.sum() == 0:
        others[0] = 1.0
    share = others * (1 - buildings) / others.sum()
    share[1] = buildings
    share = np.round(share, 3)
    largest = int(np.argmax(np.where(np.arange(7) == 1, 0.0, share)))
    share[largest] += 1 - share.sum()
    return [round(float(value), 3) for value in share]


def _draw_heights(
    rng: random.Random, fractions: list[float], properties: dict, options: dict
) -> dict:
    """Roughness element heights, and the measurement height above them."""
    heights = [
        round(rng.uniform(low, high), 1) for low, high in ((3, 50), (2, 20), (2, 20))
    ]
    present = [
        height
        for height, share in zip(heights, fractions[1:4], strict=True)
        if share > 0
    ]
    # A surface that is absent takes a height that does not decide the canopy height.
    filler = min(present, default=1.0)
    heights = [
        height if share > 0 else min(height, filler)
        for height, share in zip(heights, fractions[1:4], strict=True)
    ]
    if fractions[1] == 0:
        heights[0] = min(heights[0], 2.5)
    canopy = max(present, default=0.0)
    if not present:
        properties["n_buildings"] = _value(0)
        if options["sublayer"] == 1:  # needs roughness elements
            options["sublayer"] = 2
    measurement = round(max(canopy * rng.uniform(1.3, 3), 5.0) + 2, 1)
    properties["z"] = _value(measurement)
    properties["zdm_in"] = _value(round(max(0.01, canopy * rng.uniform(0.4, 0.75)), 3))
    properties["z0m_in"] = _value(
        round(max(0.005, canopy * rng.uniform(0.05, 0.13)), 4)
    )
    if options["storage"] == "stebbs":
        properties["building_archetype"]["archetype_height"] = _value(heights[0])
    cover = properties["land_cover"]
    for name, height_key, fai_key, index in (
        ("bldgs", "bldgh", "faibldg", 0),
        ("evetr", "height_evergreen_tree", "fai_evergreen_tree", 1),
        ("dectr", "height_deciduous_tree", "fai_deciduous_tree", 2),
    ):
        cover[name][height_key] = _value(heights[index])
        cover[name][fai_key] = _value(
            round(fractions[index + 1] * rng.uniform(0.2, 1.5), 4)
        )
    properties["lambda_c"] = _value(round(rng.uniform(1.05, 2.5), 4))
    properties["h_std"] = _value(round(rng.uniform(0, 10), 4))
    area = rng.choice([1e4, 2.5e5, 1e6])
    properties["surfacearea"] = _value(area)
    if canopy > 0:
        properties["n_buildings"] = _value(
            max(1, int(area * fractions[1] / rng.choice([80.0, 200.0, 900.0])))
        )
    return {"heights": heights, "canopy": canopy}


def _draw_surface(
    rng: random.Random, name: str, fractions: list[float], surface: dict, state: dict
) -> None:
    """Radiative, thermal and water parameters of one surface."""
    surface["sfr"] = _value(fractions[SURFACES.index(name)])
    surface["emis"] = _value(round(rng.uniform(0.85, 0.99), 4))
    if "alb" in surface:
        surface["alb"] = _value(round(rng.uniform(0.06, 0.35), 4))
    for season in surface.get("ohm_coef", {}).values():
        season["a1"] = _value(round(rng.uniform(0.1, 0.8), 4))
        season["a2"] = _value(round(rng.uniform(0, 0.5), 4))
        season["a3"] = _value(round(rng.uniform(-40, 15), 4))
    layers = surface.get("thermal_layers")
    if layers:
        layers["dz"] = _value([round(rng.uniform(0.01, 0.2), 3) for _ in range(5)])
        layers["k"] = _value([round(rng.uniform(0.1, 2), 3) for _ in range(5)])
        layers["rho_cp"] = _value([round(rng.uniform(0.5e6, 3e6)) for _ in range(5)])
    if name == "water":
        surface["state_limit"] = _value(rng.choice([30000.0, 2000.0]))
        state["state"] = _value(rng.choice([500.0, 1000.0, 1999.0]))
        return

    capacity = round(rng.uniform(30, 250), 1)
    surface["soil_store_capacity"] = _value(capacity)
    state["soilstore"] = _value(round(capacity * rng.uniform(0.1, 1), 1))
    store_max = round(rng.uniform(0.2, 3), 2)
    store_min = (
        round(store_max * rng.uniform(0.3, 1), 2) if name == "dectr" else store_max
    )
    drainage = surface["storage_drain_params"]
    drainage["store_min"], drainage["store_max"] = _value(store_min), _value(store_max)
    drainage["store_cap"] = _value(store_min)
    equation = rng.choice([1, 2, 3])
    drainage["drain_eq"] = _value(equation)
    drainage["drain_coef_1"] = _value(0.013 if equation == 2 else 10.0)
    drainage["drain_coef_2"] = _value(1.71 if equation == 2 else 3.0)
    surface["state_limit"] = _value(round(store_max * rng.choice([1, 1, 2]), 2))
    surface["wet_threshold"] = _value(round(store_max * rng.uniform(0.3, 1), 2))
    state["state"] = _value(round(store_max * rng.random(), 3))
    if name == "dectr":
        surface["capacity_max_deciduous"], surface["capacity_min_deciduous"] = (
            _value(store_max),
            _value(store_min),
        )
        state["decidcap_id"] = _value(store_min)

    # Pass part of the drainage on to other surfaces that are present.
    transfer = surface["waterdist"]
    targets = [key for key in transfer if key not in {"to_runoff", "to_soilstore"}]
    for key in targets:
        transfer[key] = _value(0.0)
    present = [
        key for key in targets if fractions[SURFACES.index(key.removeprefix("to_"))] > 0
    ]
    passed = 0.0
    for key in rng.sample(present, min(len(present), rng.choice([0, 1, 2, 3]))):
        share = round(rng.uniform(0, 0.3), 2)
        transfer[key] = _value(share)
        passed += share
    transfer["to_runoff" if "to_runoff" in transfer else "to_soilstore"] = _value(
        round(1 - passed, 4)
    )

    if name in VEGETATION:
        low, high = sorted(round(rng.uniform(0.08, 0.3), 4) for _ in range(2))
        surface["alb_min"], surface["alb_max"] = _value(low), _value(high)
        state["alb_id"] = _value(low)
        lai_min = round(rng.uniform(0.5, 3), 2)
        lai_max = round(lai_min + rng.uniform(0.5, 4), 2)
        surface["lai"]["lai_min"], surface["lai"]["lai_max"] = (
            _value(lai_min),
            _value(lai_max),
        )
        surface["lai"]["lai_type"] = _value(rng.choice([0, 1]))
        state["lai_id"] = _value(round(rng.uniform(lai_min, lai_max), 2))
        surface["max_conductance"] = _value(round(rng.uniform(3, 40), 1))


def _draw_irrigation(rng: random.Random, properties: dict) -> None:
    irrigation, cover = properties["irrigation"], properties["land_cover"]
    irrigation["faut"] = _value(round(rng.random(), 2))
    irrigation["internalwateruse_h"] = _value(round(rng.uniform(0, 0.1), 3))
    irrigation["ie_start"], irrigation["ie_end"] = _value(1), _value(366)
    for day in irrigation["daywat"]:
        irrigation["daywat"][day] = 1.0
        irrigation["daywatper"][day] = round(rng.random(), 2)
    for name in VEGETATION:
        cover[name]["irrigation_fraction"] = _value(round(rng.random(), 2))
        cover[name]["ie_a"] = _value(round(rng.uniform(0, 10), 1))
        cover[name]["ie_m"] = _value(round(rng.uniform(0, 10), 1))


def _draw_vertical_layers(
    rng: random.Random, fractions: list[float], geometry: dict, properties: dict
) -> None:
    """Three SPARTACUS layers that agree with the plan areas and heights."""
    building_height, *tree_heights = geometry["heights"]
    building, trees = fractions[1], round(fractions[2] + fractions[3], 4)
    top = max(geometry["canopy"], 3.0)
    levels = [0.0, round(top / 3, 3), round(2 * top / 3, 3), top]
    building_layers = [building, round(building * rng.uniform(0.2, 1), 4), 0.0]
    building_layers[2] = round(building_layers[1] * rng.uniform(0.1, 1), 4)
    building_layers = [
        share if building_height >= level else 0.0
        for share, level in zip(building_layers, levels[:3], strict=True)
    ]
    tree_height = max(
        (h for h, share in zip(tree_heights, fractions[2:4], strict=True) if share > 0),
        default=0.0,
    )
    tree_layers = [trees] + [
        round(min(trees, 1 - building_layers[index]) * rng.uniform(0.2, 1), 4)
        if tree_height > levels[index]
        else 0.0
        for index in (1, 2)
    ]
    layers, spartacus = properties["vertical_layers"], properties["spartacus"]
    layers["height"] = _value(levels)
    layers["building_frac"], layers["veg_frac"] = (
        _value(building_layers),
        _value(tree_layers),
    )
    layers["building_scale"] = _value([rng.choice([10.0, 30.0, 50.0])] * 3)
    layers["veg_scale"] = _value([
        rng.choice([5.0, 10.0, 30.0]) if share > 0 else 0.0 for share in tree_layers
    ])
    layers["veg_ext"] = _value([
        rng.choice([-999.0, 0.1, 0.6]) if share > 0 else -999.0 for share in tree_layers
    ])
    for facet in (*layers["roofs"], *layers["walls"]):
        facet["alb"] = _value(round(rng.uniform(0.08, 0.6), 4))
        facet["emis"] = _value(round(rng.uniform(0.85, 0.97), 4))
    spartacus["n_vegetation_region_urban"] = _value(rng.choice([1, 1, 1, 2]))
    spartacus["veg_contact_fraction_const"] = _value(rng.choice([0.0, 0.5]))
    spartacus["n_stream_sw_urban"] = _value(rng.choice([1, 2, 4]))
    spartacus["n_stream_lw_urban"] = _value(rng.choice([1, 2, 4]))


def _draw_forcing(
    rng: random.Random, seed: int, options: dict, sample: pd.DataFrame
) -> pd.DataFrame:
    """Take a window of the sample year with shifted temperature and altered weather."""
    options["day"] = (
        rng.choice([10, 30, 60, 340]) if options["snow"] else rng.randrange(5, 350)
    )
    shift = (
        rng.choice([-15, -12, -6])
        if options["snow"]
        else rng.choice([0, 0, 0, -12, 10])
    )
    options["weather"] = rng.choice(["as is", "as is", "wet", "calm", "dry", "windy"])
    start = STEPS_PER_DAY * options["day"]
    forcing = sample.iloc[start : start + STEPS_PER_DAY * RUN_DAYS].copy()
    forcing["Tair"] += shift
    if options["weather"] == "wet":
        generator = np.random.default_rng(seed)
        showers = generator.choice(len(forcing), 40, replace=False)
        forcing["rain"] *= 5
        forcing.iloc[showers, forcing.columns.get_loc("rain")] += generator.gamma(
            1, 1.5, 40
        )
    elif options["weather"] == "calm":
        forcing["U"] = np.maximum(forcing["U"] * 0.12, 0.1)
    elif options["weather"] == "windy":
        forcing["U"] *= 2.5
    elif options["weather"] == "dry":
        forcing["rain"] = 0.0
        forcing["RH"] = np.clip(forcing["RH"] * 0.5, 5, 100)
    if options["ldown"] == "observed":
        forcing["ldown"] = 0.85 * 5.670374e-8 * (forcing["Tair"] + 273.15) ** 4
    elif options["ldown"] == "cloud":
        forcing["fcld"] = np.resize([0.2, 0.5, 0.8, 0.4], len(forcing))
    if options["emissions"] == "observed":
        forcing["qf"] = 25.0
    options["lowest_wind"] = round(float(forcing["U"].min()), 2)
    return forcing


def draw_configuration(
    seed: int, sample: tuple[dict, pd.DataFrame] | None = None
) -> Configuration:
    """Draw the configuration and forcing that belong to one seed."""
    sample_config, sample_forcing = sample or _sample_inputs()
    rng = random.Random(seed)
    config = copy.deepcopy(sample_config)
    control, physics = config["model"]["control"], config["model"]["physics"]
    site = config["sites"][0]
    properties, states = site["properties"], site["initial_states"]
    options = _draw_physics(rng, physics)
    fractions = _draw_fractions(rng, options)
    options["fractions"] = fractions
    geometry = _draw_heights(rng, fractions, properties, options)
    physics["roughness_sublayer"] = _value(options["sublayer"])
    for name in SURFACES:
        _draw_surface(
            rng, name, fractions, properties["land_cover"][name], states[name]
        )
    options["irrigated"] = rng.random() < 0.4
    if options["irrigated"]:
        _draw_irrigation(rng, properties)
    properties["pipecapacity"] = _value(rng.choice([1000.0, 10.0, 0.5]))
    properties["runofftowater"] = _value(0.0)
    if options["radiation"] == "spartacus":
        _draw_vertical_layers(rng, fractions, geometry, properties)

    forcing = _draw_forcing(rng, seed, options, sample_forcing)
    start_temperature = round(float(forcing["Tair"].iloc[0]), 1)
    for group in (*SURFACES, "roofs", "walls"):
        members = states[group] if isinstance(states[group], list) else [states[group]]
        for member in members:
            member["tsfc"] = _value(start_temperature)
            member["tin"] = _value(start_temperature if group in SURFACES else 20.0)
            member["temperature"] = _value([start_temperature] * 5)
    first_day = pd.Timestamp("2012-01-01") + pd.Timedelta(days=options["day"])
    control["start_time"] = str(first_day.date())
    control["end_time"] = str((first_day + pd.Timedelta(days=RUN_DAYS - 1)).date())
    return Configuration(seed, config, forcing, options)


def run_configuration(drawn: Configuration) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Run one configuration; return its output for grid 1 and the kernel warnings."""
    from supy import SUEWSSimulation
    from supy.data_model import SUEWSConfig

    simulation = SUEWSSimulation()
    simulation.update_config(
        SUEWSConfig.model_validate(copy.deepcopy(drawn.config)), auto_load_forcing=False
    )
    simulation.update_forcing(drawn.forcing)
    result = simulation.run(n_jobs=1)
    return result.df.loc[1].astype(float), result.kernel_warnings


@dataclass(frozen=True)
class DoubtfulSteps:
    """The steps in which each kind of output counts, by what SUEWS says of them."""

    converged: np.ndarray  # the surface temperature did, spin-up included
    judged: np.ndarray  # ... after spin-up: all output counts
    t2_judged: np.ndarray  # ... and SUEWS stands by T2 too

    @classmethod
    def find(
        cls,
        times: pd.DatetimeIndex,
        iterations: pd.Series,
        departure: pd.Series,
        kernel_warnings: pd.DataFrame,
    ) -> DoubtfulSteps:
        """Read them from the warning log and from the number of passes.

        ``departure`` is that of T2 from the forcing air temperature [K].
        """
        logged = pd.DatetimeIndex(kernel_warnings["datetime"])
        messages = kernel_warnings["message"].str

        def warned(message: str) -> np.ndarray:
            return times.isin(logged[messages.startswith(message).to_numpy(dtype=bool)])

        # A missing number of passes excuses nothing.
        stopped_early = ~(iterations >= MAX_ITERATIONS).to_numpy()
        converged = stopped_early & ~warned(NOT_CONVERGED)
        judged = converged & (np.arange(len(times)) >= SPIN_UP_STEPS)
        t2_judged = judged & ~warned(T2_WARNING)
        if len(logged) >= WARNING_LOG_SIZE:
            # Later warnings are missing: leave out where T2 could have got one.
            candidate = (departure < -T2_COLD_MARGIN) | (departure > T2_DEPARTURE)
            t2_judged &= np.asarray(times < logged.max()) | ~candidate.to_numpy()
        return cls(converged, judged, t2_judged)


def _vapour_pressure(temperature: pd.Series, humidity: pd.Series) -> pd.Series:
    """Vapour pressure [Pa] of air at a temperature [degC] and humidity [%]."""
    saturation = 611.2 * np.exp(17.502 * temperature / (temperature + 240.97))
    return humidity / 100.0 * saturation


def _too_much_dew(values: pd.DataFrame, weather: pd.DataFrame) -> pd.Series:
    """Find the steps whose RH2 below zero follows from more dew than the air can supply.

    The energy balance limits the dew but the vapour in the air does not (#3216).
    The fault can explain a humidity as low as that dew leaves behind at the
    surface, in steps where the dew keeps to the energy balance.
    """
    vapour = _vapour_pressure(weather["Tair"], weather["RH"])
    density = vapour / (VAPOUR_GAS_CONSTANT * (weather["Tair"] + 273.15))  # kg m-3
    supply = LATENT_HEAT * density / values["RA"]  # W m-2, all the vapour condensing
    left = vapour * (1 + values["QE"] / supply)  # Pa, below zero beyond the supply
    lowest = 100.0 * left / _vapour_pressure(values["T2"], pd.Series(100.0, left.index))
    available = values["QN"] + values["QF"] - values["QS"]
    return (
        (left < 0)
        & (values["QE"] >= available - FLUX_TOLERANCE)
        & (values["RH2"] < 0)
        & (values["RH2"] >= DRYNESS_MARGIN * lowest)
    )


def _in_still_air(wind: pd.Series) -> pd.Series:
    """Find the steps for which DyOHM worked with almost no wind between buildings.

    At midnight it sets its coefficients for the day from a running mean of
    ``wind`` [m s-1] over about a day, which this repeats (#3194). Before the first
    midnight there are none. DyOHM replaces a mean of zero or less by 0.1 m s-1.
    """
    means = np.empty(len(wind))
    mean = 0.0
    for step, value in enumerate(wind):
        mean += (value - mean) / min(step + 1, STEPS_PER_DAY)
        means[step] = mean
    midnight = wind.index == wind.index.normalize()
    used = pd.Series(means, wind.index).where(midnight).ffill()
    return (used > 0) & (used < STILL_AIR)


def _check_near_surface(
    drawn: Configuration,
    output: pd.DataFrame,
    steps: DoubtfulSteps,
    record: Callable[[str, pd.Series, float, str], None],
) -> None:
    """Judge near-surface output in the steps that SUEWS does not call doubtful."""
    fluxes, debug = output["SUEWS"], output["debug"]
    weather = drawn.forcing.set_index(fluxes.index)
    # A storage heat flux beyond anything the sun can supply (#3194) is a fault of
    # its own. What follows from it counts no more, except for a missing value.
    storage = debug["QS_Bldgs"] if drawn.fractions[1] > 0 else 0.0 * fluxes["QS"]
    if drawn.options["radiation"] == "spartacus":
        # Walls take part here, and those of a tall building can store more per
        # unit of its plan area than the sun gives. The grid as a whole cannot.
        storage = storage * drawn.fractions[1]
    runaway = (storage.abs() > STORAGE_FLUX) & steps.judged
    follows = runaway.cummax()
    # DyOHM reads the wind at level 10 of the profile.
    still = runaway & np.isfinite(storage) & _in_still_air(output["RSL"]["U_10"])
    for name, error in (
        ("building QS in still air", storage.where(still, 0.0)),
        ("building QS within range", storage.mask(still, 0.0)),
    ):
        record(name, error[steps.judged], STORAGE_FLUX, "W m-2")

    def record_unless_runaway(
        name: str, error: pd.Series, limit: float, unit: str
    ) -> None:
        excused = follows[error.index] & error.notna()
        record(name, error.where(~excused, 0.0), limit, unit)

    values = fluxes[steps.judged]
    ceiling = WIND_RATIO * weather["U"][steps.judged] + WIND_FLOOR
    excess = values["U10"] - values["U10"].clip(0.0, ceiling)
    # A gust speed (#3195) can account for this part and for no other: not for a
    # value in stable air, below zero, missing, or stronger than a gust.
    gust = (excess > 0) & (values["zL"] < 0) & (values["U10"] <= GUST_U10)
    unit = "m s-1 beyond the limit"
    record("U10 in unstable air", excess.where(gust, 0.0), 1e-6, unit)
    record("U10 near forcing wind", excess.where(~gust, 0.0), 1e-6, unit)
    for flux in ("QH", "QE"):
        record_unless_runaway(
            f"{flux} within range", values[flux], TURBULENT_FLUX, "W m-2"
        )
    # RH2 follows from T2, so a warning about T2 covers both. SUEWS warns beyond
    # the same limit: this check fails when that warning is missing.
    values = fluxes[steps.t2_judged]
    record_unless_runaway(
        "T2 near air temperature",
        values["T2"] - weather["Tair"][steps.t2_judged],
        T2_DEPARTURE,
        "K",
    )
    excess = values["RH2"] - values["RH2"].clip(0.0, 100.0)
    dew = _too_much_dew(values, weather[steps.t2_judged])
    record("RH2 with too much dew", excess.where(dew, 0.0), 1e-6, "%")
    record_unless_runaway("RH2 within 0-100 %", excess.where(~dew, 0.0), 1e-6, "%")


def describe_doubtful(
    drawn: Configuration, output: pd.DataFrame, kernel_warnings: pd.DataFrame
) -> str:
    """Say how much of a run SUEWS calls doubtful, or nothing if it is little."""
    fluxes = output["SUEWS"]
    departure = fluxes["T2"] - drawn.forcing["Tair"].to_numpy()
    steps = DoubtfulSteps.find(
        fluxes.index, output["debug"]["iter"], departure, kernel_warnings
    )
    settled = len(fluxes) - SPIN_UP_STEPS
    parts = []
    unconverged = settled - int(steps.judged.sum())
    if unconverged > UNCONVERGED_SHARE * settled:
        parts.append(f"{unconverged} of {settled} steps did not converge")
    doubted = departure[steps.judged & ~steps.t2_judged]
    if len(doubted):
        largest = doubted[doubted.abs().idxmax()]
        parts.append(
            f"T2 as far as {largest:.1f} K from the air temperature, "
            f"not judged in {len(doubted)} steps"
        )
    return "; ".join(parts)


def _open_water_evaporation(output: pd.DataFrame) -> pd.Series:
    """Evaporation [mm] of a water body without snow, by the Penman equation.

    With the snow module on, no output holds it. A water body has no surface
    resistance and takes part only while no snow lies on it.
    """
    fluxes, debug = output["SUEWS"], output["debug"]
    available = fluxes["QNSnowFr"] + fluxes["QF"] - fluxes["QS"]
    aerodynamic = debug["vpd_hPa"] * debug["avdens"] * debug["avcp"] / debug["RA"]
    flux = (debug["s_hPa"] * available + aerodynamic) / (
        debug["s_hPa"] + debug["psyc_hPa"]
    )
    bare = output["snow"]["SWE_Water"].shift(fill_value=0.0) == 0
    return (flux * SECONDS_PER_STEP / debug["lv_J_kg"]).where(bare, 0.0)


def _check_water(
    drawn: Configuration,
    output: pd.DataFrame,
    present: list[tuple[str, float]],
    record: Callable[[str, pd.Series, float, str], None],
) -> None:
    """Compare the change of the stored water with what comes in and goes out."""
    fluxes, debug, snow = output["SUEWS"], output["debug"], drawn.options["snow"]
    fractions = drawn.fractions
    water_use = sum(debug[f"wu_{name}"] * share for name, share in present)
    record("reported irrigation", water_use - fluxes["Irr"], WATER_TOLERANCE, "mm")
    stored = sum(fluxes[f"St{name}"] * share for name, share in present)
    # A water body has no soil below it.
    stored += sum(
        debug[f"ss_{name}_next"] * share for name, share in present if name != "Water"
    )
    if snow:
        # Snow and meltwater are depths on the covered part of a surface. Land
        # holds its surface water on the rest; a water body keeps its depth.
        pack = output["snow"]
        for name, share in present:
            packed = pack[f"SWE_{name}"] + pack[f"MwStore_{name}"]
            if name == "Water":
                stored += share * packed
            else:
                stored += share * pack[f"fr_{name}"] * (packed - fluxes[f"St{name}"])
    # ROSoil is per unit of land, the other terms are per unit of the grid.
    supplied = (
        fluxes["Rain"]
        + water_use
        - fluxes["Evap"]
        - fluxes["RO"]
        - fluxes["ROSoil"] * (1 - fractions[6])
    )
    # The first step has no earlier output to compare with.
    error = (stored.diff() - supplied).iloc[1:]
    tolerance = WATER_TOLERANCE
    if snow:
        tolerance = SNOW_WATER_TOLERANCE
        # Two known faults: evaporated water stays in an open water body (#1927)
        # and irrigation gets lost (#3162). What they account for is reported
        # apart from every other error.
        lost = water_use.iloc[1:]
        kept = (_open_water_evaporation(output) * fractions[6]).iloc[1:]
        unexplained = (error - kept) - (error - kept).clip(-lost, 0.0)
        kept = kept.where(
            unexplained.abs() < (error - error.clip(-lost, 0.0)).abs(), 0.0
        )
        irrigation = (error - kept).clip(-lost, 0.0)
        record("evaporation of open water with snow", kept, tolerance, "mm")
        record("irrigation with snow", irrigation, tolerance, "mm")
        error -= kept + irrigation
    record("water budget", error.cumsum(), WATER_DRIFT, "mm since the start")
    record("water budget", error, tolerance, "mm")
    record("runoff is not negative", fluxes["RO"].clip(upper=0.0), 1e-9, "mm")


def check_output(
    drawn: Configuration, output: pd.DataFrame, kernel_warnings: pd.DataFrame
) -> dict[str, str]:
    """Return the checks that fail, each with its worst value."""
    if len(output) != len(drawn.forcing):
        return {"run stopped": f"{len(output)} of {len(drawn.forcing)} steps in output"}
    fluxes, debug, snow = output["SUEWS"], output["debug"], drawn.options["snow"]
    fractions = drawn.fractions
    present = [
        (name, share)
        for name, share in zip(OUTPUT_NAMES, fractions, strict=True)
        if share > 0
    ]
    failures: dict[str, str] = {}
    departure = fluxes["T2"] - drawn.forcing["Tair"].to_numpy()
    steps = DoubtfulSteps.find(fluxes.index, debug["iter"], departure, kernel_warnings)

    def record(name: str, error: pd.Series, limit: float, unit: str) -> None:
        # A missing value fails too: ~(x <= limit) is true for NaN.
        bad = ~(error.abs() <= limit)
        if bad.any():
            worst = error.abs().where(error.notna(), np.inf).idxmax()
            failures[name] = (
                f"{error[worst]:.4g} {unit} at {worst} ({int(bad.sum())} steps, limit {limit:g})"
            )

    numbers = fluxes[[name for name in fluxes if not name.startswith(MAY_BE_MISSING)]]
    unknown = ~np.isfinite(numbers)
    # Air this cold has no RH2. That T2 is wrong is for the check of T2 to say.
    unknown["RH2"] &= ~(fluxes["T2"] < LOWEST_T2_WITH_RH2)
    missing = unknown.sum(axis=1).astype(float)
    record("no value is missing", missing, 0.0, "missing values")

    # SUEWS keeps QN above -600 W m-2, which opens the radiation budget where the
    # surface temperature has run away. It says so: the step did not converge.
    radiation = fluxes["Kdown"] - fluxes["Kup"] + fluxes["Ldown"] - fluxes["Lup"]
    record(
        "radiation budget",
        (fluxes["QN"] - radiation)[steps.converged],
        FLUX_TOLERANCE,
        "W m-2",
    )
    # Rain on snow brings heat in; melting takes it and refreezing gives it back.
    melt = fluxes["QM"] + fluxes["QMFreeze"] - fluxes["QMRain"] if snow else 0.0
    record(
        "heat budget",
        fluxes["QN"] + fluxes["QF"] - fluxes["QS"] - fluxes["QE"] - fluxes["QH"] - melt,
        FLUX_TOLERANCE,
        "W m-2",
    )
    if not snow:  # with snow the surface values describe the snow-free part only
        for flux in ("QN", "QS", "QE"):
            total = sum(debug[f"{flux}_{name}"] * share for name, share in present)
            error = fluxes[flux] - total
            if flux == "QN":
                error = error[steps.converged]
            record(f"surfaces sum to {flux}", error, FLUX_TOLERANCE, "W m-2")

    _check_water(drawn, output, present, record)
    _check_near_surface(drawn, output, steps, record)
    return failures


@dataclass(frozen=True)
class SeedResult:
    """What the check found out about one seed."""

    seed: int
    options: dict
    failures: dict[str, str]
    doubtful: str = ""


def describe_error(error: BaseException) -> str:
    """Return an error as one line of limited length."""
    return " ".join(f"{type(error).__name__}: {error}".split())[:400]


def check_seed(seed: int) -> SeedResult:
    """Draw, run and check one seed; no error of one seed ends the sweep."""
    options: dict = {}
    try:
        drawn = draw_configuration(seed, worker_sample())
        options = drawn.options
        try:
            output, kernel_warnings = run_configuration(drawn)
        except KeyboardInterrupt:
            raise
        except BaseException as error:  # any stop is a finding, a Rust panic too
            return SeedResult(seed, options, {"run stopped": describe_error(error)})
        failures = check_output(drawn, output, kernel_warnings)
        if "run stopped" in failures:
            return SeedResult(seed, options, failures)
        doubtful = describe_doubtful(drawn, output, kernel_warnings)
        return SeedResult(seed, options, failures, doubtful)
    except Exception as error:  # an error of this script, not of the run
        return SeedResult(seed, options, {"check stopped": describe_error(error)})


_SAMPLE: tuple = ()


def _initialise_worker() -> None:
    """Quiet only the sweep process, since callers can also check a seed directly."""
    global _SAMPLE  # read the sample files once per worker
    warnings.filterwarnings("ignore")
    logging.disable(logging.CRITICAL)
    _SAMPLE = _sample_inputs()


def worker_sample() -> tuple | None:
    """Return the sample inputs that this worker has read, if it has."""
    return _SAMPLE or None


def check_seeds(
    seeds: Iterable[int],
    jobs: int,
    check: Callable[[int], SeedResult] | None = None,
) -> Iterator[SeedResult]:
    """Check the seeds in parallel; a run that kills its process counts as stopped.

    ``check`` is what each process does with a seed (default: ``check_seed``).
    """
    check = check or check_seed
    # Each worker imports SuPy itself, so that no kernel state is inherited.
    context = multiprocessing.get_context("spawn")

    def pool(workers: int) -> ProcessPoolExecutor:
        return ProcessPoolExecutor(
            workers, mp_context=context, initializer=_initialise_worker
        )

    unfinished = []
    with pool(jobs) as workers:
        for seed, result in [(seed, workers.submit(check, seed)) for seed in seeds]:
            try:
                yield result.result()
            except BrokenProcessPool:
                unfinished.append(seed)
    # One dead process ends the whole pool: repeat the rest one by one.
    repeated = False
    for seed in unfinished:
        with pool(1) as worker:
            try:
                yield worker.submit(check, seed).result()
            except BrokenProcessPool:
                repeated = True
                options = draw_configuration(seed).options
                died = {"run stopped": "the process of this run died"}
                yield SeedResult(seed, options, died)
    if unfinished and not repeated:
        first, last = unfinished[0], unfinished[-1]
        died = f"a process died in one of the seeds {first} to {last}, but in none run alone"
        yield SeedResult(first, {}, {"run stopped": died})


def known_issues(options: dict, check: str, detail: str = "") -> list[int]:
    """Issues that already report this failure for this kind of configuration."""
    return [
        fault.issue for fault in KNOWN_FAULTS if fault.explains(options, check, detail)
    ]


def parse_arguments(
    description: str, arguments: list[str] | None, count: int
) -> argparse.Namespace:
    """Read the seeds and the number of processes; ``count`` is the default number."""
    parser = argparse.ArgumentParser(description=description)
    parser.add_argument(
        "--seed",
        type=int,
        help="first seed (default: today's UTC date as YYYYMMDD, followed by three zeros)",
    )
    parser.add_argument(
        "--count", type=int, default=count, help="number of consecutive seeds"
    )
    parser.add_argument("--jobs", type=int, default=4, help="processes")
    options = parser.parse_args(arguments)
    if options.seed is None:
        options.seed = int(f"{datetime.now(UTC):%Y%m%d}000")
    return options


def main(arguments: list[str] | None = None) -> int:
    """Check a range of seeds; return 1 when any shows a fault that is not known."""
    options = parse_arguments(__doc__.splitlines()[0], arguments, count=60)
    seeds = range(options.seed, options.seed + options.count)
    print(f"Seeds {seeds[0]} to {seeds[-1]}")

    new = known = 0
    for result in check_seeds(seeds, options.jobs):
        seed, unknown = result.seed, {}
        if result.doubtful:
            print(f"[doubtful] seed {seed}: {result.doubtful}", flush=True)
        for check, detail in result.failures.items():
            issues = known_issues(result.options, check, detail)
            if issues:
                known += 1
                numbers = ", ".join(f"#{issue}" for issue in issues)
                print(f"[known] seed {seed}: {check}: {detail} ({numbers})", flush=True)
            else:
                unknown[check] = detail
        if unknown:
            new += 1
            print(f"[X] seed {seed}: {result.options}")
            for check, detail in unknown.items():
                print(f"    {check}: {detail}")
            print(
                f"    repeat: python scripts/suews/random_configuration_check.py --seed {seed} --count 1",
                flush=True,
            )
    print(
        f"{options.count} configurations: {new} with a new fault, {known} known faults"
    )
    return 1 if new else 0


if __name__ == "__main__":
    sys.exit(main())
