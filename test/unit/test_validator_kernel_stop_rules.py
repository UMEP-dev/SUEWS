"""Specification examples of the rules that mirror kernel stops (#3002).

Each rule is specified on its own issue. The cases below are that issue's
examples, followed by counter-examples a separate reviewer wrote from the
issue text alone. A case edits the packaged sample configuration and states
the outcome for that one rule; what other rules say is not asserted.
"""

from __future__ import annotations

import copy
from functools import lru_cache
from importlib.resources import files
import re
from typing import Any, NamedTuple

import pytest
import yaml

import supy

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SITE = "sites[0].properties."
_SITE_2 = {"sites[1].name": "second", "sites[1].gridiv": 2}


class Case(NamedTuple):
    """One example: edits to the sample and the outcome for one rule."""

    name: str
    edits: dict[str, Any]
    # Paths the rule must report, exactly; empty when it must stay quiet.
    paths: tuple[str, ...] = ()
    mode: str = "public"
    # How the rule was evaluated: "completed", "not_applicable" or "blocked".
    status: str = "completed"
    # Paths deleted before the edits are applied.
    remove: tuple[str, ...] = ()


@lru_cache(maxsize=1)
def _sample() -> dict[str, Any]:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.load(text, Loader=getattr(yaml, "CSafeLoader", yaml.SafeLoader))


def _edited(edits: dict[str, Any], remove: tuple[str, ...] = ()) -> dict[str, Any]:
    """Apply path edits to a copy of the sample, adding a second site if named."""
    config = copy.deepcopy(_sample())
    if any(path.startswith("sites[1]") for path in edits):
        config["sites"].append(copy.deepcopy(config["sites"][0]))

    def parent(path: str) -> tuple[Any, Any]:
        *parents, last = [
            int(token) if token.isdigit() else token
            for token in re.findall(r"[^.\[\]]+", path)
        ]
        node: Any = config
        for key in parents:
            node = node.setdefault(key, {}) if isinstance(node, dict) else node[key]
        return node, last

    for path in remove:
        node, last = parent(path)
        del node[last]
    for path, value in edits.items():
        node, last = parent(path)
        node[last] = value
    return config


def _params(rule_id: str, *cases: Case) -> list[Any]:
    return [pytest.param(rule_id, case, id=f"{rule_id}-{case.name}") for case in cases]


_TRAFFIC = _SITE + "anthropogenic_emissions.co2.type_traffic_rate"
_DETAILED = {"model.physics.emissions": "l11_updated_detailed"}

_TRAFFIC_CASES = _params(
    "traffic_rate_basis",
    # Issue examples (#2998).
    Case("per-capita", {**_DETAILED, f"{_TRAFFIC}.value": 2}),
    Case("three", {**_DETAILED, f"{_TRAFFIC}.value": 3}, (_TRAFFIC,)),
    Case("zero", {**_DETAILED, f"{_TRAFFIC}.value": 0}, (_TRAFFIC,)),
    Case("j11-does-not-read-it", {f"{_TRAFFIC}.value": 3}, status="not_applicable"),
    # Independent counter-examples.
    Case(
        "code-45", {"model.physics.emissions": 45, f"{_TRAFFIC}.value": 3}, (_TRAFFIC,)
    ),
    Case(
        "code-43-not-detailed",
        {"model.physics.emissions": 43, f"{_TRAFFIC}.value": 3},
        status="not_applicable",
    ),
    Case(
        "code-6-one-and-a-half",
        {"model.physics.emissions": 6, f"{_TRAFFIC}.value": 1.5},
        (_TRAFFIC,),
    ),
    Case("code-14-float", {"model.physics.emissions": 14, f"{_TRAFFIC}.value": 2.0}),
    Case("null-left-to-presence", {**_DETAILED, f"{_TRAFFIC}.value": None}),
    Case("quoted-number", {**_DETAILED, f"{_TRAFFIC}.value": "2"}),
    # Beyond both: text that reads as a number no scheme accepts.
    Case("quoted-infinity", {**_DETAILED, f"{_TRAFFIC}.value": "inf"}, (_TRAFFIC,)),
    Case(
        "second-site",
        {
            **_SITE_2,
            **_DETAILED,
            "sites[1].properties.anthropogenic_emissions.co2.type_traffic_rate.value": 0,
        },
        ("sites[1].properties.anthropogenic_emissions.co2.type_traffic_rate",),
    ),
    # Beyond both: infinity is a number other than 1 or 2.
    Case("infinite", {**_DETAILED, f"{_TRAFFIC}.value": float("inf")}, (_TRAFFIC,)),
)

_STEBBS = {
    "model.physics.storage_heat": "stebbs",
    "model.physics.ohm_inc_qf": "exclude",
    "model.physics.net_radiation": "ldown_ss_air",
    "model.physics.stebbs.enabled": True,
}
_DIRECT_ON = {_SITE + "spartacus.use_sw_direct_albedo.value": 1.0}
_GROUND = _SITE + "spartacus.ground_albedo_dir_mult_fact"
_GRASS_ALBEDO = "sites[0].initial_states.grass.alb_id"
_ROOF = _SITE + "vertical_layers.roofs[{}].roof_albedo_dir_mult_fact"

_NO_GRASS = {
    _SITE + "land_cover.grass.sfr.value": 0.0,
    _SITE + "land_cover.paved.sfr.value": 0.46,
}
_NO_GROUND = {
    **{
        _SITE + f"land_cover.{name}.sfr.value": 0.0
        for name in ("paved", "grass", "water")
    },
    _SITE + "land_cover.dectr.sfr.value": 0.62,
}

_ALBEDO_CASES = _params(
    "spartacus_direct_albedo",
    # Issue examples (#3000).
    Case("default-multipliers", {**_STEBBS, **_DIRECT_ON}, mode="dev"),
    Case(
        "roof-five",
        {**_STEBBS, **_DIRECT_ON, f"{_ROOF.format(0)}.value": 5.0},
        (_ROOF.format(0),),
        "dev",
    ),
    Case(
        "ground-twelve",
        {**_STEBBS, **_DIRECT_ON, f"{_GROUND}.value": 12.0},
        (_GROUND,),
        "dev",
    ),
    Case(
        "direct-albedo-off",
        {**_STEBBS, f"{_ROOF.format(0)}.value": 5.0},
        mode="dev",
        status="not_applicable",
    ),
    # Independent counter-examples.
    Case(
        "roof-products-of-one",
        {
            **_STEBBS,
            **_DIRECT_ON,
            f"{_ROOF.format(0)}.value": 2.0,
            f"{_ROOF.format(1)}.value": 2.0,
            f"{_ROOF.format(2)}.value": 5.0,
        },
        mode="dev",
    ),
    Case(
        "third-roof-just-above-one",
        {
            **_STEBBS,
            **_DIRECT_ON,
            "model.physics.net_radiation": 1002,
            f"{_ROOF.format(2)}.value": 5.1,
        },
        (_ROOF.format(2),),
        "dev",
    ),
    Case(
        "top-layer-without-roof",
        {
            **_STEBBS,
            **_DIRECT_ON,
            _SITE + "vertical_layers.building_frac.value": [0.38, 0.269, 0.0],
            f"{_ROOF.format(2)}.value": 10.0,
        },
        mode="dev",
    ),
    Case(
        "absent-and-exempt-surfaces",
        {
            **_STEBBS,
            **_DIRECT_ON,
            f"{_GROUND}.value": 4.0,
            _SITE + "land_cover.bsoil.alb.value": 0.9,
            _SITE + "land_cover.bldgs.alb.value": 0.9,
            _SITE + "land_cover.dectr.alb_max.value": 0.9,
            "sites[0].initial_states.dectr.alb_id.value": 0.9,
        },
        mode="dev",
    ),
    Case(
        "water",
        {
            **_STEBBS,
            **_DIRECT_ON,
            f"{_GROUND}.value": 4.0,
            _SITE + "land_cover.water.alb.value": 0.3,
        },
        (_GROUND,),
        "dev",
    ),
    Case(
        "narp",
        {
            **_DIRECT_ON,
            f"{_GROUND}.value": 12.0,
            f"{_ROOF.format(0)}.value": 5.0,
        },
        status="not_applicable",
    ),
    # Grass starts at 0.18 (x 5 = 0.9) and reaches alb_max 0.21 (x 5 = 1.05)
    # with its leaves (#3067).
    Case(
        "grass-highest-albedo",
        {**_STEBBS, **_DIRECT_ON, f"{_GROUND}.value": 5.0},
        (_GROUND,),
        "dev",
    ),
    Case(
        "grass-highest-albedo-within-range",
        {**_STEBBS, **_DIRECT_ON, f"{_GROUND}.value": 4.7},
        mode="dev",
    ),
    Case(
        "grass-with-constant-leaf-area",
        {
            **_STEBBS,
            **_DIRECT_ON,
            f"{_GROUND}.value": 5.0,
            _SITE + "land_cover.grass.lai.lai_max.value": 1.6,
        },
        mode="dev",
    ),
    Case(
        "no-grass",
        {**_STEBBS, **_DIRECT_ON, **_NO_GRASS, f"{_GROUND}.value": 5.0},
        mode="dev",
    ),
    # Buildings (0.12) and deciduous trees (up to 0.18) only: mean 0.1572.
    Case(
        "no-ground-mean-above-one",
        {**_STEBBS, **_DIRECT_ON, **_NO_GROUND, f"{_GROUND}.value": 6.4},
        (_GROUND,),
        "dev",
    ),
    Case(
        "no-ground-mean-within-range",
        {**_STEBBS, **_DIRECT_ON, **_NO_GROUND, f"{_GROUND}.value": 6.3},
        mode="dev",
    ),
    # Without alb_id the model derives 0.21 from the winter LAI.
    Case(
        "grass-albedo-omitted",
        {**_STEBBS, **_DIRECT_ON, f"{_GROUND}.value": 5.0},
        (_GROUND,),
        "dev",
        remove=(_GRASS_ALBEDO,),
    ),
    Case(
        "grass-albedo-null",
        {**_STEBBS, **_DIRECT_ON, f"{_GROUND}.value": 5.0, _GRASS_ALBEDO: None},
        (_GROUND,),
        "dev",
    ),
    Case(
        "grass-albedo-omitted-within-range",
        {**_STEBBS, **_DIRECT_ON, f"{_GROUND}.value": 4.7},
        mode="dev",
        remove=(_GRASS_ALBEDO,),
    ),
    Case(
        "direct-albedo-off-ground",
        {
            **_STEBBS,
            _SITE + "spartacus.use_sw_direct_albedo.value": 0.0,
            f"{_GROUND}.value": 12.0,
        },
        mode="dev",
        status="not_applicable",
    ),
    # Independent counter-examples (#3067).
    *(
        Case(
            name,
            {**_STEBBS, **_DIRECT_ON, **edits, f"{_GROUND}.value": multiplier},
            (_GROUND,) if refused else (),
            "dev",
        )
        for name, edits, multiplier, refused in (
            ("alb-id-above-alb-max", {f"{_GRASS_ALBEDO}.value": 0.25}, 4.5, True),
            (
                "constant-leaf-area-too-high",
                {_SITE + "land_cover.grass.lai.lai_max.value": 1.6},
                5.6,
                True,
            ),
            (
                "product-of-exactly-one",
                {_SITE + "land_cover.grass.alb_max.value": 0.2},
                5.0,
                False,
            ),
            ("roofs-and-trees-are-not-ground", _NO_GRASS, 9.0, False),
            (
                "sliver-of-grass",
                {
                    _SITE + "land_cover.grass.sfr.value": 0.001,
                    _SITE + "land_cover.paved.sfr.value": 0.459,
                },
                5.0,
                True,
            ),
            (
                "sliver-of-paved-stops-the-mean",
                {
                    **_NO_GROUND,
                    _SITE + "land_cover.paved.sfr.value": 0.01,
                    _SITE + "land_cover.dectr.sfr.value": 0.61,
                },
                6.4,
                False,
            ),
            (
                "evergreen-mean-at-highest-albedo",
                {
                    **_NO_GROUND,
                    _SITE + "land_cover.dectr.sfr.value": 0.0,
                    _SITE + "land_cover.evetr.sfr.value": 0.62,
                    _SITE + "land_cover.evetr.alb_max.value": 0.3,
                },
                4.4,
                True,
            ),
            ("winter-only", {"model.control.end_time": "2012-01-31"}, 5.0, True),
        )
    ),
    # Without the highest albedo the one that the run starts with still counts.
    Case(
        "null-grass-albedo",
        {
            **_STEBBS,
            **_DIRECT_ON,
            _SITE + "land_cover.grass.alb_max.value": None,
            f"{_GROUND}.value": 10.5,
        },
        (_GROUND,),
        mode="dev",
    ),
    Case(
        "second-site-plain-multiplier",
        {
            **_STEBBS,
            **_DIRECT_ON,
            **_SITE_2,
            "sites[1].properties.spartacus.use_sw_direct_albedo.value": 1.0,
            "sites[1].properties.spartacus.ground_albedo_dir_mult_fact": 5.0,
        },
        (_GROUND.replace("sites[0]", "sites[1]"),),
        "dev",
    ),
)

_LAI_MIN = _SITE + "land_cover.{}.lai.lai_min"
_LAI_ID = "sites[0].initial_states.{}.lai_id"
_POWER = _SITE + "land_cover.{}.lai.lai_power.{}.value"

_TREES_AND_GRASS = ("evetr", "dectr", "grass")


def _fractions(**fractions: float) -> dict[str, Any]:
    """Change the named land covers and leave the others as they are."""
    return {
        f"{_SITE}land_cover.{name}.sfr.value": value
        for name, value in fractions.items()
    }


def _exponents(surface: str, growth: Any, senescence: Any) -> dict[str, Any]:
    return {
        _POWER.format(surface, "growth_lai"): growth,
        _POWER.format(surface, "senescence_lai"): senescence,
    }


_TINY_GRASS = {
    f"{_LAI_MIN.format('grass')}.value": 0.0001,
    f"{_LAI_ID.format('grass')}.value": 0.0001,
}
_LAI_CASES = _params(
    "vegetation_lai_min_positive",
    # Issue examples (#2997).
    Case("sample", {}),
    Case(
        "lai-min-zero",
        {f"{_LAI_MIN.format('dectr')}.value": 0.0},
        (_LAI_MIN.format("dectr"),),
    ),
    Case(
        "lai-min-and-lai-id-zero",
        {
            f"{_LAI_MIN.format('dectr')}.value": 0.0,
            f"{_LAI_ID.format('dectr')}.value": 0.0,
        },
        (_LAI_MIN.format("dectr"), _LAI_ID.format("dectr")),
    ),
    Case(
        "observed-lai",
        {
            "model.physics.leaf_area_index": "observed",
            f"{_LAI_MIN.format('dectr')}.value": 0.0,
        },
        status="not_applicable",
    ),
    # Issue examples (#3316), part 1: a tiny leaf area is too small as well.
    Case(
        "lai-of-one-thousandth",
        {
            f"{_LAI_MIN.format('grass')}.value": 0.001,
            f"{_LAI_ID.format('grass')}.value": 0.001,
        },
    ),
    *(
        Case(f"tiny-lai{name}", {**_TINY_GRASS, **change}, expected, status=status)
        for name, change, expected, status in (
            (
                "",
                {},
                (_LAI_MIN.format("grass"), _LAI_ID.format("grass")),
                "completed",
            ),
            (
                "-observed",
                {"model.physics.leaf_area_index": "observed"},
                (),
                "not_applicable",
            ),
            ("-positive-exponents", _exponents("grass", 0.02, 0.02), (), "completed"),
            # Counter-examples of a reader who had only the text of the issue.
            ("-zero-exponents", _exponents("grass", 0, 0), (), "completed"),
            (
                "-min-only",
                {
                    f"{_LAI_MIN.format('grass')}.value": 0.0005,
                    f"{_LAI_ID.format('grass')}.value": 1.6,
                },
                (_LAI_MIN.format("grass"),),
                "completed",
            ),
            (
                "-start-only",
                {f"{_LAI_MIN.format('grass')}.value": 0.001},
                (_LAI_ID.format("grass"),),
                "completed",
            ),
        )
    ),
    # The missing minimum is asked for; the start is too small whatever it is.
    Case(
        "tiny-lai-start-with-null-minimum",
        {**_TINY_GRASS, f"{_LAI_MIN.format('grass')}.value": None},
        (_LAI_ID.format("grass"),),
    ),
    Case(
        "tiny-lai-without-cover",
        {
            f"{_LAI_MIN.format('evetr')}.value": 0.0001,
            f"{_LAI_ID.format('evetr')}.value": 0.0001,
        },
    ),
    Case(
        "tiny-lai-one-negative-exponent",
        {
            f"{_LAI_MIN.format('dectr')}.value": 0.0001,
            f"{_LAI_ID.format('dectr')}.value": 0.0001,
            **_exponents("dectr", 0.02, -1.5),
        },
        (_LAI_MIN.format("dectr"), _LAI_ID.format("dectr")),
    ),
    # Issue examples (#3114), part 2: a positive lai_min does not lift lai_id.
    Case(
        "lai-id-zero",
        {f"{_LAI_ID.format('grass')}.value": 0},
        (_LAI_ID.format("grass"),),
    ),
    Case(
        "lai-id-zero-positive-exponents",
        {
            f"{_LAI_ID.format('grass')}.value": 0,
            **_exponents("grass", 0.02, 0.02),
        },
    ),
    Case(
        "lai-id-zero-observed-lai",
        {
            "model.physics.leaf_area_index": "observed",
            f"{_LAI_ID.format('grass')}.value": 0,
        },
        status="not_applicable",
    ),
    Case("lai-id-zero-without-cover", {f"{_LAI_ID.format('evetr')}.value": 0}),
    # Independent counter-examples (#3114).
    Case(
        "lai-id-zero-growth-exponent-zero",
        {f"{_LAI_ID.format('grass')}.value": 0, **_exponents("grass", 0, 0.02)},
    ),
    Case(
        "lai-id-tiny-below-lai-min",
        {f"{_LAI_ID.format('grass')}.value": 0.001, **_exponents("grass", 0.02, -1.5)},
    ),
    # The limits of the field refuse it since #3342 (test_field_limits.py).
    Case(
        "lai-id-negative",
        {f"{_LAI_ID.format('grass')}.value": -0.1, **_exponents("grass", 0.02, -1.5)},
        status="blocked",
    ),
    Case(
        "lai-id-zero-on-two-of-three-surfaces",
        {
            **_fractions(paved=0.4, evetr=0.03),
            **{f"{_LAI_ID.format(name)}.value": 0 for name in _TREES_AND_GRASS},
            **_exponents("evetr", -0.5, 0.02),
            **_exponents("dectr", 0.02, -1.5),
            **_exponents("grass", 0.02, 0.02),
        },
        (_LAI_ID.format("evetr"), _LAI_ID.format("dectr")),
    ),
    *(
        Case(
            f"lai-id-zero-other-exponent-{name}",
            {
                f"{_LAI_ID.format('grass')}.value": 0,
                **_exponents("grass", unusable, -1.5),
            },
            paths,
            status=status,
        )
        for name, unusable, paths, status in (
            ("null", None, (_LAI_ID.format("grass"),), "completed"),
            # The type check refuses the text, and the rule waits for a number.
            ("text", "fast", (), "blocked"),
        )
    ),
    Case(
        "lai-id-zero-other-exponent-omitted",
        {
            f"{_LAI_ID.format('grass')}.value": 0,
            _POWER.format("grass", "senescence_lai"): -1.5,
        },
        (_LAI_ID.format("grass"),),
        remove=(_POWER.format("grass", "growth_lai").removesuffix(".value"),),
    ),
    Case(
        "lai-id-null",
        {f"{_LAI_ID.format('grass')}.value": None, **_exponents("grass", 0.02, -1.5)},
        status="blocked",
    ),
    Case(
        "lai-id-text",
        {f"{_LAI_ID.format('grass')}.value": "none", **_exponents("grass", 0.02, -1.5)},
        status="blocked",
    ),
    # The default of an omitted lai_id is above zero.
    Case(
        "lai-id-omitted",
        _exponents("grass", 0.02, -1.5),
        remove=(_LAI_ID.format("grass"),),
    ),
    Case(
        "lai-id-zero-january-start",
        {
            f"{_LAI_ID.format('grass')}.value": 0,
            f"{_LAI_MIN.format('grass')}.value": 1.6,
            "model.control.start_time": "2012-01-01",
            **_exponents("grass", 0.02, -1.5),
        },
        (_LAI_ID.format("grass"),),
    ),
    # Independent counter-examples (#2997).
    Case(
        "absent-surface",
        {
            f"{_LAI_MIN.format('evetr')}.value": 0.0,
            f"{_LAI_ID.format('evetr')}.value": 0.0,
        },
    ),
    Case(
        "only-senescence-negative",
        {
            f"{_LAI_MIN.format('grass')}.value": 0,
            _POWER.format("grass", "growth_lai"): 0.03,
        },
        (_LAI_MIN.format("grass"),),
    ),
    Case(
        "zero-exponents",
        {
            f"{_LAI_MIN.format('dectr')}.value": 0.0,
            _POWER.format("dectr", "growth_lai"): 0.0,
            _POWER.format("dectr", "senescence_lai"): 0.0,
        },
    ),
    Case(
        "null-exponent-left-to-presence",
        {
            f"{_LAI_MIN.format('dectr')}.value": 0.0,
            _POWER.format("dectr", "growth_lai"): None,
            _POWER.format("dectr", "senescence_lai"): 0.5,
        },
    ),
    Case(
        "null-lai-min-left-to-presence",
        {
            f"{_LAI_MIN.format('dectr')}.value": None,
            f"{_LAI_ID.format('dectr')}.value": 0.0,
        },
        (_LAI_ID.format("dectr"),),
    ),
    Case(
        "second-site",
        {
            **_SITE_2,
            "sites[1].properties.land_cover.evetr.sfr.value": 0.02,
            "sites[1].properties.land_cover.dectr.sfr.value": 0.0,
            "sites[1].properties.land_cover.evetr.lai.lai_min.value": 0.0,
            "sites[1].initial_states.evetr.lai_id.value": 0.0,
            "sites[1].properties.land_cover.dectr.lai.lai_min.value": 0.0,
        },
        (
            "sites[1].properties.land_cover.evetr.lai.lai_min",
            "sites[1].initial_states.evetr.lai_id",
        ),
    ),
)

_LAYERS = _SITE + "land_cover.{}.thermal_layers.{}"
_FACET = _SITE + "vertical_layers.{}[{}].thermal_layers.{}"


def _storage(scheme: str) -> dict[str, Any]:
    return {
        "model.physics.storage_heat": scheme,
        "model.physics.ohm_inc_qf": "exclude",
    }


_PAVED_GAP = {f"{_LAYERS.format('paved', 'dz')}.value": [0.2, 0.0, 0.01, 0.01, 0.01]}

_FIRST_ABSENT = [-999.0, 0.1, 0.1, 0.5, 1.6]
_LAYER_CASES = _params(
    "thermal_layers_positive",
    # Issue examples (#3001).
    Case("ehc-sample", _storage("ehc")),
    Case(
        "ehc-inner-layer",
        {**_storage("ehc"), **_PAVED_GAP},
        (_LAYERS.format("paved", "dz"),),
    ),
    Case(
        "dyohm-outermost-layer",
        {
            **_storage("dyohm"),
            f"{_LAYERS.format('bldgs', 'dz')}.value": [0.0, 0.1, 0.1, 0.1, 0.1],
        },
        (_LAYERS.format("bldgs", "dz"),),
    ),
    Case("ohm-does-not-read-layers", _PAVED_GAP, status="not_applicable"),
    # Independent counter-examples.
    Case(
        "ehc-absent-surface-placeholder",
        {
            **_storage("ehc"),
            f"{_LAYERS.format('evetr', 'rho_cp')}.value": [
                3.2e6,
                1.1e6,
                1.1e6,
                1.5e6,
                -999.0,
            ],
        },
        (_LAYERS.format("evetr", "rho_cp"),),
    ),
    Case(
        "ehc-without-spartacus-skips-facets",
        {
            **_storage("ehc"),
            f"{_FACET.format('roofs', 1, 'dz')}.value": [0.0, 0.1, 0.1, 0.01, 0.01],
        },
    ),
    Case(
        "ehc-spartacus-wall",
        {
            **_storage("ehc"),
            "model.physics.net_radiation": "ldown_ss_air",
            f"{_FACET.format('walls', 2, 'k')}.value": [1.2, 1.2, 1.2, -1.2, 1.2],
        },
        (_FACET.format("walls", 2, "k"),),
        "dev",
    ),
    Case(
        "ehc-spartacus-skips-bldgs",
        {
            **_storage("ehc"),
            "model.physics.net_radiation": "ldown_ss_air",
            f"{_LAYERS.format('bldgs', 'dz')}.value": [0.0, 0.1, 0.1, 0.5, 1.6],
        },
        mode="dev",
    ),
    # Beyond both: EHC treats a column without any usable layer as absent.
    Case(
        "ehc-column-without-heat-capacity",
        {**_storage("ehc"), f"{_LAYERS.format('bldgs', 'rho_cp')}.value": [0.0] * 5},
    ),
    Case(
        "ehc-column-of-placeholders",
        {**_storage("ehc"), f"{_LAYERS.format('water', 'dz')}.value": [-999.0] * 5},
    ),
    Case(
        "ehc-implicit-first-layer-placeholder",
        {**_storage("ehc"), f"{_LAYERS.format('water', 'dz')}.value": _FIRST_ABSENT},
        (_LAYERS.format("water", "dz"),),
    ),
    Case(
        "ehc-explicit-first-layer-placeholder",
        {
            **_storage("ehc"),
            "model.physics.ehc_surface_coupling": "explicit",
            f"{_LAYERS.format('water', 'dz')}.value": _FIRST_ABSENT,
        },
    ),
    Case(
        "ehc-explicit-inner-layer",
        {
            **_storage("ehc"),
            "model.physics.ehc_surface_coupling": "explicit",
            **_PAVED_GAP,
        },
        (_LAYERS.format("paved", "dz"),),
    ),
    # Explicit coupling with SPARTACUS solves water apart, and never ends here.
    Case(
        "ehc-explicit-spartacus-water-without-heat-capacity",
        {
            **_storage("ehc"),
            "model.physics.net_radiation": "ldown_ss_air",
            "model.physics.ehc_surface_coupling": "explicit",
            f"{_LAYERS.format('water', 'rho_cp')}.value": [0.0] * 5,
        },
        (_LAYERS.format("water", "rho_cp"),),
        "dev",
    ),
    Case(
        "ehc-explicit-spartacus-paved-without-heat-capacity",
        {
            **_storage("ehc"),
            "model.physics.net_radiation": "ldown_ss_air",
            "model.physics.ehc_surface_coupling": "explicit",
            f"{_LAYERS.format('paved', 'rho_cp')}.value": [0.0] * 5,
        },
        mode="dev",
    ),
    Case(
        "dyohm-column-of-placeholders",
        {
            **_storage("dyohm"),
            f"{_LAYERS.format('water', 'dz')}.value": [-999.0] * 5,
        },
        (_LAYERS.format("water", "dz"),),
    ),
    Case(
        "dyohm-skips-inner-layers",
        {
            **_storage("dyohm"),
            f"{_LAYERS.format('bldgs', 'dz')}.value": [0.2, 0.0, 0.1, 0.5, 1.6],
            f"{_LAYERS.format('grass', 'k')}.value": [1.2, 1.1, 1.1, 1.5, -999.0],
        },
    ),
    Case(
        "dyohm-building-skips-paved",
        {
            **_storage("dyohm_building"),
            f"{_LAYERS.format('paved', 'dz')}.value": [0.0, 0.15, 0.01, 0.01, 0.01],
        },
    ),
    Case(
        "stebbs-reads-water-not-bldgs",
        {
            **_storage("stebbs"),
            "model.physics.stebbs.enabled": True,
            f"{_LAYERS.format('water', 'k')}.value": [0, 1.1, 1.1, 1.5, 1.6],
            f"{_LAYERS.format('bldgs', 'k')}.value": [0.0, 1.1, 1.1, 1.5, 1.6],
        },
        (_LAYERS.format("water", "k"),),
        "dev",
    ),
)


def _cover(site: str = _SITE, **fractions: Any) -> dict[str, Any]:
    """Give a site exactly these land covers, on roughness that suits a low canopy."""
    names = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    return {
        f"{site}zdm_in.value": 0.2,
        f"{site}z0m_in.value": 0.05,
        **{
            f"{site}land_cover.{name}.sfr.value": fractions.get(name, 0.0)
            for name in names
        },
    }


def _porosity(initial: float, low: float, high: float) -> dict[str, float]:
    dectr = _SITE + "land_cover.dectr."
    return {
        "sites[0].initial_states.dectr.porosity_id.value": initial,
        f"{dectr}porosity_min_deciduous.value": low,
        f"{dectr}porosity_max_deciduous.value": high,
    }


_Z = _SITE + "z"
_ZDM = _SITE + "zdm_in"
_Z0M = _SITE + "z0m_in"

_HEIGHT_CASES = _params(
    "forcing_height_above_roughness",
    # Issue examples (#2995).
    Case("sample", {}),
    Case("below-displacement", {f"{_Z}.value": 23.0, f"{_ZDM}.value": 24.0}, (_Z,)),
    Case(
        "gap-below-roughness",
        {f"{_Z}.value": 23.0, f"{_ZDM}.value": 21.0, f"{_Z0M}.value": 2.5},
        (_Z,),
    ),
    Case(
        "macdonald-computes-both",
        {
            "model.physics.roughness_length_momentum": "macdonald",
            f"{_ZDM}.value": 39.5,
        },
        status="not_applicable",
    ),
    # Independent counter-examples.
    Case(
        "gap-equals-roughness",
        {f"{_Z}.value": 23.0, f"{_ZDM}.value": 21.0, f"{_Z0M}.value": 2.0},
        (_Z,),
    ),
    Case(
        "gap-inside-margin",
        {f"{_Z}.value": 23.001, f"{_ZDM}.value": 21.0, f"{_Z0M}.value": 2.0},
        (_Z,),
    ),
    Case(
        "gap-just-above-margin",
        {f"{_Z}.value": 23.003, f"{_ZDM}.value": 21.0, f"{_Z0M}.value": 2.0},
    ),
    Case(
        "variable-computes-both",
        {
            "model.physics.roughness_length_momentum": "variable",
            f"{_ZDM}.value": 39.5,
        },
        status="not_applicable",
    ),
    Case("roughness-omitted", {f"{_ZDM}.value": 39.5}, remove=(_Z0M,)),
    Case(
        "second-site",
        {**_SITE_2, "sites[1].properties.zdm_in.value": 38.5},
        ("sites[1].properties.z",),
    ),
)

_MOMENTUM = "model.physics.roughness_length_momentum"
_LAND = _SITE + "land_cover."

# Few low buildings among many tall trees: the mean height of the buildings
# alone says little about the displacement height.
_TALL_EVERGREENS = {
    **_cover(paved=0.11, bldgs=0.1, evetr=0.6, grass=0.19),
    f"{_LAND}bldgs.bldgh.value": 5.0,
    f"{_LAND}evetr.height_evergreen_tree.value": 25.0,
    "model.physics.roughness_sublayer": "most",
    f"{_Z}.value": 6.0,
}
_TALL_DECIDUOUS = {
    **_cover(paved=0.2, bldgs=0.1, dectr=0.7),
    f"{_LAND}bldgs.bldgh.value": 3.0,
    f"{_LAND}dectr.height_deciduous_tree.value": 30.0,
    **_porosity(0.6, 0.1, 0.6),
    "model.physics.roughness_sublayer": "most",
    _MOMENTUM: "variable",
    f"{_Z}.value": 20.0,
}
# The RSL branch is chosen from these fractions and frontal areas.
_RSL_DECIDUOUS = {
    **_cover(paved=0.4, bldgs=0.3, dectr=0.3),
    f"{_LAND}bldgs.bldgh.value": 5.0,
    f"{_LAND}bldgs.faibldg.value": 0.2,
    f"{_LAND}dectr.height_deciduous_tree.value": 25.0,
    **_porosity(0.6, 0.1, 0.6),
    "model.physics.roughness_sublayer": "variable",
    f"{_Z}.value": 11.5,
}

_EVERGREEN_HALF = {
    **_cover(paved=0.2, bldgs=0.1, evetr=0.5, grass=0.2),
    f"{_LAND}bldgs.bldgh.value": 4.0,
    f"{_LAND}evetr.height_evergreen_tree.value": 20.0,
    "model.physics.roughness_sublayer": "most",
    _MOMENTUM: "variable",
}
_MACDONALD = {
    **_cover(paved=0.1, bldgs=0.4, evetr=0.5),
    f"{_LAND}bldgs.bldgh.value": 6.0,
    f"{_LAND}bldgs.faibldg.value": 0.1,
    f"{_LAND}evetr.height_evergreen_tree.value": 30.0,
    f"{_LAND}evetr.fai_evergreen_tree.value": 0.05,
    _SITE + "surfacearea.value": 100.0,
    "model.physics.roughness_sublayer": "most",
    _MOMENTUM: "macdonald",
}
_POROSITY_ID = "sites[0].initial_states.dectr.porosity_id"


def _leaf_area(low: float, high: float, initial: float) -> dict[str, float]:
    """Return the limits and the initial value of the deciduous leaf area."""
    return {
        f"{_LAND}dectr.lai.lai_min.value": low,
        f"{_LAND}dectr.lai.lai_max.value": high,
        "sites[0].initial_states.dectr.lai_id.value": initial,
    }


# Low deciduous trees under tall evergreens: the limit is about 8.4 m with the
# trees bare or in full leaf, and 11.8 m between the two (#3077).
_MIXED_TREES = {
    **_cover(evetr=0.15, dectr=0.45, grass=0.4),
    f"{_LAND}evetr.height_evergreen_tree.value": 35.0,
    f"{_LAND}dectr.height_deciduous_tree.value": 3.0,
    **_porosity(0.9, 0.1, 0.9),
    "model.physics.roughness_sublayer": "most",
    _MOMENTUM: "lambdap_dependent",
}

_DEFAULT_POROSITY = {
    path: value
    for path, value in _TALL_DECIDUOUS.items()
    if not path.startswith(_POROSITY_ID)
}

_COMPUTED_HEIGHT_CASES = _params(
    "forcing_height_above_computed_roughness",
    # Issue examples (#3040).
    Case("sample-is-fixed", {}, status="not_applicable"),
    Case(
        "sample-macdonald-ignores-zdm-in",
        {_MOMENTUM: "macdonald", f"{_ZDM}.value": 39.5},
    ),
    Case(
        "sample-variable-ignores-zdm-in", {_MOMENTUM: "variable", f"{_ZDM}.value": 39.5}
    ),
    Case("variable-below-computed", {**_TALL_EVERGREENS, _MOMENTUM: "variable"}, (_Z,)),
    Case(
        "lambdap-below-computed",
        {**_TALL_EVERGREENS, _MOMENTUM: "lambdap_dependent"},
        (_Z,),
    ),
    # The model counted buildings only in the plan area until #3089, and this passed.
    Case(
        "macdonald-below-computed",
        {**_TALL_EVERGREENS, _MOMENTUM: "macdonald"},
        (_Z,),
    ),
    Case(
        "variable-high-enough",
        {**_TALL_EVERGREENS, _MOMENTUM: "variable", f"{_Z}.value": 17.0},
    ),
    Case("too-low-partly-in-leaf", {**_MIXED_TREES, f"{_Z}.value": 10.0}, (_Z,)),
    Case("high-enough-partly-in-leaf", {**_MIXED_TREES, f"{_Z}.value": 12.0}),
    # With the default method the limit peaks at 9.87 m, where the plan area index
    # passes 0.35 (#3090).
    Case(
        "variable-too-low-partly-in-leaf",
        {**_MIXED_TREES, _MOMENTUM: "variable", f"{_Z}.value": 9.8},
        (_Z,),
    ),
    Case(
        "variable-high-enough-partly-in-leaf",
        {**_MIXED_TREES, _MOMENTUM: "variable", f"{_Z}.value": 9.9},
    ),
    # Less than 1 mm below the limit, which lies between two steps of a coarse search.
    Case(
        "just-too-low-partly-in-leaf",
        {
            **_MIXED_TREES,
            **_cover(evetr=0.1, dectr=0.63, grass=0.27),
            f"{_LAND}evetr.height_evergreen_tree.value": 37.9,
            f"{_LAND}dectr.height_deciduous_tree.value": 5.1,
            f"{_Z}.value": 10.2245,
        },
        (_Z,),
    ),
    Case("too-low-in-leaf", _TALL_DECIDUOUS, (_Z,)),
    Case("high-enough-in-leaf", {**_TALL_DECIDUOUS, f"{_Z}.value": 21.1}),
    Case(
        "porosity-hardly-changes",
        {**_TALL_DECIDUOUS, **_porosity(0.6, 0.55, 0.6)},
    ),
    # Issue examples (#3046): constant leaf area, so the porosity never moves.
    Case("constant-leaf-area", {**_TALL_DECIDUOUS, **_leaf_area(4.0, 4.0, 4.0)}),
    Case(
        "constant-leaf-area-dense-from-the-start",
        {**_TALL_DECIDUOUS, **_leaf_area(4.0, 4.0, 4.0), _POROSITY_ID + ".value": 0.1},
        (_Z,),
    ),
    # Independent counter-examples to #3046.
    Case(
        "leaf-area-limits-swapped",
        {
            **_TALL_DECIDUOUS,
            f"{_LAND}dectr.lai.lai_min": 5.0,
            f"{_LAND}dectr.lai.lai_max": 4.0,
            "sites[0].initial_states.dectr.lai_id": 4.0,
        },
    ),
    Case(
        "leaf-area-hardly-changes",
        {
            **_TALL_DECIDUOUS,
            **_leaf_area(4.0, 4.001, 4.0),
            f"{_LAND}evetr.lai.lai_min.value": 4.0,
            f"{_LAND}evetr.lai.lai_max.value": 4.0,
        },
        (_Z,),
    ),
    Case(
        "constant-leaf-area-kept-below-the-start",
        {**_TALL_DECIDUOUS, **_leaf_area(4.0, 4.0, 4.0), **_porosity(0.6, 0.1, 0.12)},
        (_Z,),
    ),
    Case(
        "constant-leaf-area-kept-above-the-start",
        {**_TALL_DECIDUOUS, **_leaf_area(4.0, 4.0, 4.0), **_porosity(0.1, 0.55, 0.6)},
        (_Z,),
    ),
    # Independent counter-examples; z lies close to the height it must exceed.
    Case(
        "evergreens-just-above-uncovered-trees-ignored",
        {
            **_EVERGREEN_HALF,
            f"{_Z}.value": 13.1,
            f"{_LAND}dectr.height_deciduous_tree.value": 500.0,
            f"{_LAND}dectr.fai_deciduous_tree.value": 10.0,
        },
    ),
    Case("evergreens-just-below", {**_EVERGREEN_HALF, f"{_Z}.value": 13.09}, (_Z,)),
    Case(
        "lambdap-plain-scalars",
        {
            _MOMENTUM: "lambdap_dependent",
            "model.physics.roughness_sublayer": "most",
            **{
                path.removesuffix(".value"): value
                for path, value in {
                    **_cover(paved=0.05, bldgs=0.1, dectr=0.85),
                    f"{_LAND}bldgs.bldgh.value": 3.0,
                    f"{_LAND}dectr.height_deciduous_tree.value": 20.0,
                    **_porosity(0.7, 0.2, 0.7),
                    f"{_Z}.value": 13.2,
                }.items()
            },
        },
        (_Z,),
    ),
    Case(
        "modelled-frontal-area-uses-surfacearea",
        {
            **_MACDONALD,
            "model.physics.frontal_area_index": "modelled",
            f"{_Z}.value": 15.79,
        },
        (_Z,),
    ),
    Case(
        "observed-frontal-area-just-above",
        {
            **_MACDONALD,
            "model.physics.frontal_area_index": "observed",
            f"{_Z}.value": 15.6,
        },
    ),
    Case(
        "null-height-of-uncovered-trees",
        {
            **_TALL_DECIDUOUS,
            f"{_LAND}evetr.height_evergreen_tree.value": None,
            f"{_Z}.value": 20.0,
        },
        (_Z,),
    ),
    Case(
        "starts-at-lowest-porosity",
        {**_TALL_DECIDUOUS, **_porosity(0.1, 0.1, 0.6), f"{_Z}.value": 21.0},
        (_Z,),
    ),
    Case(
        "default-porosity-at-the-start",
        {**_DEFAULT_POROSITY, f"{_Z}.value": 20.7},
        (_Z,),
        remove=(_POROSITY_ID,),
    ),
    Case(
        "default-porosity-in-leaf",
        {**_DEFAULT_POROSITY, f"{_Z}.value": 20.9},
        (_Z,),
        remove=(_POROSITY_ID,),
    ),
    Case(
        "second-site-in-leaf",
        {
            **{
                path.replace("sites[0]", "sites[1]"): value
                for path, value in _TALL_DECIDUOUS.items()
            },
            **_SITE_2,
        },
        ("sites[1].properties.z",),
    ),
    # Beyond both: the method does not read the frontal areas.
    Case(
        "null-frontal-area-not-read",
        {
            **_TALL_DECIDUOUS,
            f"{_LAND}bldgs.faibldg.value": None,
            f"{_Z}.value": 20.0,
        },
        (_Z,),
    ),
)

_DENSE = {
    **_RSL_DECIDUOUS,
    **_cover(paved=0.05, bldgs=0.25, dectr=0.7),
    f"{_LAND}bldgs.bldgh.value": 4.0,
    f"{_LAND}bldgs.faibldg.value": 0.3,
    f"{_LAND}dectr.height_deciduous_tree.value": 20.0,
    f"{_Z}.value": 14.3,
}

_SWITCH = {
    **_RSL_DECIDUOUS,
    **_cover(paved=0.794, evetr=0.1, dectr=0.106),
    f"{_LAND}evetr.height_evergreen_tree.value": 30.0,
    f"{_LAND}dectr.height_deciduous_tree.value": 3.0,
    **_porosity(0.9, 0.1, 0.9),
}

_CANOPY_HEIGHT_CASES = _params(
    "forcing_height",
    # Issue examples (#3040).
    Case("rsl-canopy-in-leaf", _RSL_DECIDUOUS, (_Z,)),
    Case("rsl-canopy-cleared", {**_RSL_DECIDUOUS, f"{_Z}.value": 14.6}),
    Case(
        "rsl-canopy-at-the-start",
        {**_RSL_DECIDUOUS, **_porosity(0.1, 0.1, 0.6)},
        (_Z,),
    ),
    # Independent counter-examples.
    Case(
        "canopy-rises-as-low-trees-thin",
        {
            **_RSL_DECIDUOUS,
            **_cover(paved=0.2, bldgs=0.1, evetr=0.3, dectr=0.4),
            f"{_LAND}evetr.height_evergreen_tree.value": 25.0,
            f"{_LAND}dectr.height_deciduous_tree.value": 5.0,
            **_porosity(0.2, 0.1, 0.9),
            f"{_Z}.value": 14.0,
        },
        (_Z,),
    ),
    Case(
        "rsl-only-in-leaf",
        {
            **_RSL_DECIDUOUS,
            **_cover(paved=0.65, bldgs=0.05, dectr=0.3),
            f"{_LAND}bldgs.bldgh.value": 3.0,
            f"{_LAND}dectr.height_deciduous_tree.value": 20.0,
            **_porosity(0.9, 0.1, 0.9),
            f"{_Z}.value": 8.0,
        },
        (_Z,),
    ),
    Case("rsl-not-in-dense-leaf", _DENSE),
    # Independent counter-examples to #3046.
    Case(
        "constant-leaf-area-on-one-site",
        {
            **_RSL_DECIDUOUS,
            **{
                path.replace("sites[0]", "sites[1]"): value
                for path, value in _RSL_DECIDUOUS.items()
            },
            **_SITE_2,
            **_leaf_area(4.0, 4.0, 4.0),
        },
        ("sites[1].properties.z",),
    ),
    Case(
        "constant-leaf-area-dense-canopy",
        {
            **_RSL_DECIDUOUS,
            **_leaf_area(4.0, 4.0, 4.0),
            f"{_POROSITY_ID}.value": 0.1,
        },
        (_Z,),
    ),
    # Beyond both: the canopy is highest where the RSL profile switches on, at a
    # plan area index of 0.1; z lies just below and just above 21.36 m.
    Case("rsl-switches-on-below", {**_SWITCH, f"{_Z}.value": 21.3}, (_Z,)),
    Case("rsl-switches-on-above", {**_SWITCH, f"{_Z}.value": 21.4}),
    # Beyond both: the RSL profile is active only between the limits.
    Case(
        "rsl-only-between-limits",
        {**_DENSE, **_porosity(0.9, 0.1, 0.9), f"{_Z}.value": 13.5},
        (_Z,),
    ),
)

_STABILITY = "model.physics.stability"
_RSL = "model.physics.roughness_sublayer"

_PAIRING_CASES = _params(
    "option_dependencies",
    # Issue examples (#2996).
    Case("campbell-norman-hf08", {_STABILITY: "campbell_norman", _RSL: "hf08"}),
    Case("hoegstrom-hf08", {_STABILITY: "hoegstrom", _RSL: "hf08"}, (_STABILITY,)),
    Case(
        "hoegstrom-variable",
        {_STABILITY: "hoegstrom", _RSL: "variable"},
        (_STABILITY,),
    ),
    Case("hoegstrom-most", {_STABILITY: "hoegstrom", _RSL: "most"}),
    # Independent counter-examples.
    Case(
        "businger-hoegstrom-variable",
        {_STABILITY: "businger_hoegstrom", _RSL: "variable"},
    ),
    Case("businger-hoegstrom-hf08", {_STABILITY: "businger_hoegstrom", _RSL: "hf08"}),
    Case("codes-2-and-1", {_STABILITY: 2, _RSL: 1}, (_STABILITY,)),
    Case("codes-2-and-0", {_STABILITY: 2, _RSL: 0}),
    # The check for missing values refuses this one (#3378).
    Case("stability-null", {_STABILITY: None, _RSL: "variable"}),
    Case(
        "canopy-outside-rsl-range",
        {
            _STABILITY: "hoegstrom",
            _SITE + "land_cover.bldgs.sfr.value": 0.7,
            _SITE + "land_cover.paved.sfr.value": 0.11,
        },
        (_STABILITY,),
    ),
)


_MACDONALD_CASES = _params(
    "macdonald_roughness_length",
    # Issue examples (#3069).
    Case("buildings-only", {_MOMENTUM: "macdonald", **_cover(bldgs=1.0)}, (_MOMENTUM,)),
    Case(
        "one-hundredth-paved",
        {_MOMENTUM: "macdonald", **_cover(bldgs=0.99, paved=0.01)},
    ),
    Case(
        "variable",
        {_MOMENTUM: "variable", **_cover(bldgs=1.0)},
        status="not_applicable",
    ),
    Case("fixed", {**_cover(bldgs=1.0)}, status="not_applicable"),
    Case(
        "modelled-frontal-area",
        {
            _MOMENTUM: "macdonald",
            "model.physics.frontal_area_index": "modelled",
            **_cover(bldgs=1.0),
        },
        (_MOMENTUM,),
    ),
    # Within the tolerance of the cover sum, but no ground is left to add roughness.
    Case(
        "buildings-and-a-sliver-of-paved",
        {_MOMENTUM: "macdonald", **_cover(bldgs=1.0, paved=5e-7)},
        (_MOMENTUM,),
    ),
    # Trees add no roughness of their own: the computed length is 2.6e-131 m,
    # which runs, and zero, which stops.
    Case(
        "a-few-trees",
        {_MOMENTUM: "macdonald", **_cover(bldgs=0.9999, dectr=1e-4)},
    ),
    Case(
        "hardly-any-trees",
        {_MOMENTUM: "macdonald", **_cover(bldgs=0.99999, dectr=1e-5)},
        (_MOMENTUM,),
    ),
    Case("trees-only", {_MOMENTUM: "macdonald", **_cover(dectr=1.0)}),
    # Independent counter-examples.
    Case(
        "second-site-only",
        {
            _MOMENTUM: "macdonald",
            **_SITE_2,
            **_cover("sites[1].properties.", bldgs=1.0),
        },
        (_MOMENTUM,),
    ),
    Case(
        "other-schemes-do-not-matter",
        {
            _MOMENTUM: "macdonald",
            **_cover(bldgs=1.0),
            "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
            "model.physics.storage_heat": "ehc",
            "model.physics.ohm_inc_qf": "exclude",
            _RSL: "most",
        },
        (_MOMENTUM,),
    ),
    Case(
        "hair-of-real-ground",
        {_MOMENTUM: "macdonald", **_cover(bldgs=0.99999, paved=1e-5)},
    ),
    Case(
        "no-ground-usual-frontal-area",
        {_MOMENTUM: "macdonald", **_cover(bldgs=0.38, dectr=0.62)},
    ),
    # The model takes a frontal area index of at least 1e-5. That is too little
    # where the trees in leaf leave a twentieth of the plan area open; the
    # morphology rule refuses the zeros.
    Case(
        "no-ground-no-frontal-area",
        {
            _MOMENTUM: "macdonald",
            **_cover(bldgs=0.5, dectr=0.5),
            f"{_LAND}bldgs.faibldg.value": 0.0,
            f"{_LAND}dectr.fai_deciduous_tree.value": 0.0,
        },
        (_MOMENTUM,),
    ),
    Case(
        "nearly-full-cover-small-frontal-area",
        {
            _MOMENTUM: "macdonald",
            **_cover(bldgs=0.9, dectr=0.1),
            f"{_LAND}bldgs.faibldg.value": 1e-6,
            f"{_LAND}dectr.fai_deciduous_tree.value": 1e-6,
        },
        (_MOMENTUM,),
    ),
    Case(
        "no-frontal-area-with-ground",
        {
            _MOMENTUM: "macdonald",
            f"{_LAND}bldgs.faibldg.value": 0.0,
            f"{_LAND}dectr.fai_deciduous_tree.value": 0.0,
        },
    ),
    Case(
        "no-buildings-or-trees",
        {_MOMENTUM: "macdonald", **_cover(paved=0.86, water=0.14)},
    ),
    # A fraction that is not given is reported by surface_inputs_present.
    Case(
        "null-building-fraction",
        {_MOMENTUM: "macdonald", **_cover(bldgs=None)},
    ),
)

# Rules whose findings let the run go ahead.
_WARNING_RULES = {"macdonald_tree_frontal_area"}
_DECIDUOUS_FRONT = f"{_LAND}dectr.fai_deciduous_tree"
_EVERGREEN_FRONT = f"{_LAND}evetr.fai_evergreen_tree"

_TREE_FRONT_CASES = _params(
    "macdonald_tree_frontal_area",
    # Issue examples (#3089).
    Case("sample", {_MOMENTUM: "macdonald"}, (_DECIDUOUS_FRONT,)),
    Case(
        "within-the-limit",
        {_MOMENTUM: "macdonald", f"{_DECIDUOUS_FRONT}.value": 0.09},
    ),
    Case("lambdap", {_MOMENTUM: "lambdap_dependent"}, status="not_applicable"),
    Case(
        "modelled-frontal-area",
        {_MOMENTUM: "macdonald", "model.physics.frontal_area_index": "modelled"},
        status="not_applicable",
    ),
    Case(
        "just-above-the-limit",
        {_MOMENTUM: "macdonald", f"{_DECIDUOUS_FRONT}.value": 0.0994},
        (_DECIDUOUS_FRONT,),
    ),
    Case(
        "just-below-the-limit",
        {_MOMENTUM: "macdonald", f"{_DECIDUOUS_FRONT}.value": 0.0993},
    ),
    Case(
        "both-tree-types",
        {_MOMENTUM: "macdonald", **_cover(evetr=0.01, dectr=0.01, grass=0.98)},
        (_DECIDUOUS_FRONT, _EVERGREEN_FRONT),
    ),
    Case(
        "null-frontal-area",
        {_MOMENTUM: "macdonald", f"{_DECIDUOUS_FRONT}.value": None},
    ),
    # Independent counter-examples.
    Case(
        "both-within-the-limit",
        {
            _MOMENTUM: "macdonald",
            f"{_LAND}paved.sfr.value": 0.25,
            f"{_LAND}dectr.sfr.value": 0.10,
            f"{_LAND}evetr.sfr.value": 0.10,
            f"{_DECIDUOUS_FRONT}.value": 0.49,
            f"{_EVERGREEN_FRONT}.value": 0.001,
        },
    ),
    Case(
        "porosity-and-height-do-not-count",
        {
            _MOMENTUM: "macdonald",
            f"{_DECIDUOUS_FRONT}.value": 0.0994,
            f"{_LAND}dectr.height_deciduous_tree.value": 20.0,
            f"{_POROSITY_ID}.value": 0.9,
        },
        (_DECIDUOUS_FRONT,),
    ),
    Case(
        "one-type-over-but-not-the-sum",
        {
            _MOMENTUM: "macdonald",
            f"{_LAND}paved.sfr.value": 0.33,
            f"{_LAND}evetr.sfr.value": 0.10,
            f"{_EVERGREEN_FRONT}.value": 0.40,
            f"{_DECIDUOUS_FRONT}.value": 0.11,
        },
        (_DECIDUOUS_FRONT,),
    ),
    Case(
        "both-types-just-over",
        {
            _MOMENTUM: "macdonald",
            f"{_LAND}paved.sfr.value": 0.33,
            f"{_LAND}evetr.sfr.value": 0.10,
            f"{_EVERGREEN_FRONT}.value": 0.50,
            f"{_DECIDUOUS_FRONT}.value": 0.10,
        },
        (_DECIDUOUS_FRONT, _EVERGREEN_FRONT),
    ),
    Case(
        "null-deciduous-does-not-hide-evergreen",
        {
            _MOMENTUM: "macdonald",
            f"{_LAND}grass.sfr.value": 0.0,
            f"{_LAND}evetr.sfr.value": 0.03,
            f"{_EVERGREEN_FRONT}.value": 0.15,
            f"{_DECIDUOUS_FRONT}.value": None,
        },
        (_EVERGREEN_FRONT,),
    ),
    Case(
        "second-site-only",
        {
            _MOMENTUM: "macdonald",
            **_SITE_2,
            f"{_LAND}dectr.sfr.value": 0.0,
            f"{_LAND}grass.sfr.value": 0.05,
        },
        (_DECIDUOUS_FRONT.replace("sites[0]", "sites[1]"),),
    ),
    Case(
        "plain-numbers",
        {
            _MOMENTUM: "macdonald",
            f"{_LAND}dectr.sfr": 0.04,
            f"{_LAND}grass.sfr": 0.01,
            _DECIDUOUS_FRONT: 0.20,
        },
        (_DECIDUOUS_FRONT,),
    ),
    Case(
        "null-fraction",
        {
            _MOMENTUM: "macdonald",
            f"{_LAND}dectr.sfr.value": None,
            f"{_LAND}grass.sfr.value": 0.05,
        },
    ),
    Case(
        "fixed-with-excessive-values",
        {f"{_LAND}grass.sfr.value": 0.02, f"{_LAND}evetr.sfr.value": 0.01},
        status="not_applicable",
    ),
)

_NO_CANOPY = _cover(paved=0.5, grass=0.5)

_CANOPY_CASES = _params(
    "forced_rsl_canopy",
    # Issue examples (#2901).
    Case("sample-land-cover", {_RSL: "hf08"}),
    Case("no-canopy", {_RSL: "hf08", **_NO_CANOPY}, (_RSL,)),
    Case(
        "variable-keeps-most",
        {_RSL: "variable", **_NO_CANOPY},
        status="not_applicable",
    ),
    # Independent counter-examples.
    Case(
        "code-1-grass-only", {_RSL: {"value": 1}, **_cover(grass=1, water=0)}, (_RSL,)
    ),
    Case("most", {_RSL: "most", **_NO_CANOPY}, status="not_applicable"),
    Case(
        "bare-soil-and-water", {_RSL: "hf08", **_cover(bsoil=0.5, water=0.5)}, (_RSL,)
    ),
    Case(
        "tiny-building-fraction",
        {_RSL: "hf08", **_cover(paved=0.5, bldgs=1e-6, grass=0.499999)},
    ),
    Case("evergreen-only", {_RSL: "hf08", **_cover(paved=0.5, evetr=0.01, grass=0.49)}),
    Case(
        "deciduous-nearly-porous",
        {
            _RSL: "hf08",
            **_cover(paved=0.5, dectr=0.02, grass=0.48),
            **_porosity(0.95, 0.9, 0.99),
        },
    ),
    Case(
        "deciduous-fully-porous",
        {
            _RSL: "hf08",
            **_cover(paved=0.5, dectr=0.02, grass=0.48),
            **_porosity(1.0, 1.0, 1.0),
        },
        (_RSL,),
    ),
    Case(
        "second-site",
        {
            _RSL: "hf08",
            **_SITE_2,
            **_cover("sites[1].properties.", paved=0.5, grass=0.5),
        },
        (_RSL,),
    ),
    # A fraction that is not given is reported by surface_inputs_present.
    Case(
        "null-building-fraction",
        {_RSL: "hf08", **_cover(paved=0.5, bldgs=None, grass=0.5)},
    ),
    # Unsettled in the text of #2901; the check does what the model reads.
    Case(
        "null-paved-fraction",
        {_RSL: "hf08", **_cover(paved=None, grass=0.5)},
        (_RSL,),
    ),
    Case(
        "initial-porosity-one",
        {
            _RSL: "hf08",
            **_cover(paved=0.5, dectr=0.02, grass=0.48),
            **_porosity(1.0, 0.1, 0.9),
        },
        (_RSL,),
    ),
    Case(
        "selector-omitted",
        _NO_CANOPY,
        remove=(_RSL,),
        status="not_applicable",
    ),
)


@pytest.mark.parametrize(
    ("rule_id", "case"),
    [
        *_TRAFFIC_CASES,
        *_ALBEDO_CASES,
        *_LAI_CASES,
        *_LAYER_CASES,
        *_HEIGHT_CASES,
        *_COMPUTED_HEIGHT_CASES,
        *_CANOPY_HEIGHT_CASES,
        *_PAIRING_CASES,
        *_MACDONALD_CASES,
        *_CANOPY_CASES,
        *_TREE_FRONT_CASES,
    ],
)
def test_rule_gives_each_example_its_stated_outcome(rule_id: str, case: Case) -> None:
    """The rule reports exactly the stated paths; an error stops the run."""
    report = supy.validate_config(
        _edited(case.edits, case.remove),
        mode=case.mode,
        forcing="off",
        science_fixes="suggest",
    )
    hits = [i for i in report.issues if rule_id in {i.rule_id, *i.also_reported_by}]

    assert {i.yaml_path for i in hits} == set(case.paths), hits
    severity = "WARNING" if rule_id in _WARNING_RULES else "ERROR"
    assert all(i.severity == severity for i in hits)
    if case.paths and severity == "ERROR":
        assert report.verdict == "cannot_run"
    (record,) = [r for r in report.rule_evaluations if r["rule_id"] == rule_id]
    assert record["status"] == case.status


def test_layer_message_names_the_position() -> None:
    """The list is the path; the message says which layer is refused."""
    report = supy.validate_config(
        _edited({**_storage("ehc"), **_PAVED_GAP}), mode="public", forcing="off"
    )
    (message,) = [
        i.message for i in report.errors if i.rule_id == "thermal_layers_positive"
    ]
    assert "paved.thermal_layers.dz" in message
    assert "dz[1] (0)" in message
    assert "dz[0]" not in message


def test_messages_name_the_facts_the_issues_ask_for() -> None:
    """The allowed traffic bases, and the surfaces and products over one."""
    traffic = supy.validate_config(
        _edited({**_DETAILED, f"{_TRAFFIC}.value": 3}), mode="public", forcing="off"
    )
    (message,) = [
        i.message for i in traffic.errors if i.rule_id == "traffic_rate_basis"
    ]
    assert "1 (traffic rate per area)" in message
    assert "2 (traffic rate per capita)" in message

    albedo = supy.validate_config(
        _edited({**_STEBBS, **_DIRECT_ON, f"{_GROUND}.value": 5.0}),
        mode="dev",
        forcing="off",
    )
    (message,) = [
        i.message for i in albedo.errors if i.rule_id == "spartacus_direct_albedo"
    ]
    assert "1.05 for grass (land_cover.grass.alb_max: 0.21)" in message
    assert "paved" not in message
    assert "ground_albedo_dir_mult_fact (5)" in message

    bare = supy.validate_config(
        _edited({**_STEBBS, **_DIRECT_ON, **_NO_GROUND, f"{_GROUND}.value": 6.4}),
        mode="dev",
        forcing="off",
    )
    (message,) = [
        i.message for i in bare.errors if i.rule_id == "spartacus_direct_albedo"
    ]
    assert "1.00608 for the mean of buildings and trees" in message
    assert (
        "(0.1572 from land_cover.bldgs.alb: 0.12, land_cover.dectr.alb_max: 0.18)"
        in message
    )


@pytest.mark.parametrize(
    ("rule_id", "edits", "facts"),
    [
        pytest.param(
            "forcing_height_above_computed_roughness",
            _TALL_DECIDUOUS,
            ("(20)", "displacement height (18.41 m)", "roughness length (2.631 m)")
            + ("must exceed 21.05", "deciduous trees reaches 0.1"),
            id="roughness",
        ),
        pytest.param(
            "forcing_height",
            _RSL_DECIDUOUS,
            ("z=11.5", "zH_RSL=14.47", "deciduous trees reaches 0.1"),
            id="rsl-canopy",
        ),
    ],
)
def test_message_says_when_the_trees_make_z_too_low(
    rule_id: str, edits: dict[str, Any], facts: tuple[str, ...]
) -> None:
    """The heights of #3040, and that they are reached as the leaves change."""
    report = supy.validate_config(_edited(edits), mode="public", forcing="off")
    (message,) = [i.message for i in report.errors if i.rule_id == rule_id]
    for fact in facts:
        assert fact in message

    start = {**edits, **_porosity(0.1, 0.1, 0.6)}
    report = supy.validate_config(_edited(start), mode="public", forcing="off")
    (message,) = [i.message for i in report.errors if i.rule_id == rule_id]
    assert "porosity" not in message


def test_messages_name_the_heights_and_the_missing_canopy() -> None:
    """The three values of #2995, and the site and the ways out of #2901."""
    heights = supy.validate_config(
        _edited({f"{_Z}.value": 22.5, f"{_ZDM}.value": 21.0, f"{_Z0M}.value": 2.0}),
        mode="public",
        forcing="off",
    )
    (message,) = [
        i.message
        for i in heights.errors
        if i.rule_id == "forcing_height_above_roughness"
    ]
    assert message == (
        "KCL: forcing height z (22.5) must lie above the displacement height "
        "zdm_in (21.0) by more than the roughness length z0m_in (2.0); "
        "z - zdm_in is 1.5 and must exceed 2.002"
    )

    canopy = _edited({_RSL: "hf08", **_NO_CANOPY})
    report = supy.validate_config(canopy, mode="public", forcing="off")
    (message,) = [i.message for i in report.errors if i.rule_id == "forced_rsl_canopy"]
    assert canopy["sites"][0]["name"] in message
    assert "plan area index 0" in message
    assert "roughness_sublayer: variable or most" in message

    built = _edited({_MOMENTUM: "macdonald", **_cover(bldgs=1.0)})
    report = supy.validate_config(built, mode="public", forcing="off")
    (message,) = [
        i.message for i in report.errors if i.rule_id == "macdonald_roughness_length"
    ]
    assert built["sites"][0]["name"] in message
    assert "land_cover.bldgs.sfr 1)" in message
    assert "roughness_length_momentum: variable or fixed" in message


_CAPACITY = _LAND + "{}.soil_store_capacity"
_STORE = "sites[0].initial_states.{}.soilstore"
_SNOW_ON = {"model.physics.snow": "enabled"}
_SNOW_STATE = "sites[0].initial_states.{}."


def _covered(
    surface: str, store: Any, snowfrac: Any = 1, snowpack: Any = 20
) -> dict[str, Any]:
    """Start *surface* under snow of 200 kg m-3 with a soil store of *store* mm."""
    state = _SNOW_STATE.format(surface)
    return {
        f"{state}snowfrac.value": snowfrac,
        f"{state}snowpack.value": snowpack,
        f"{state}snowdens.value": 200,
        f"{state}soilstore.value": store,
    }


def _soil_params(*cases: Case) -> list[Any]:
    return [pytest.param(case, id=case.name) for case in cases]


@pytest.mark.parametrize(
    "case",
    _soil_params(
        # Issue examples (#3046), part 1.
        Case(
            "no-soil-store",
            {
                f"{_CAPACITY.format('grass')}.value": 0.0,
                f"{_STORE.format('grass')}.value": 0.0,
            },
        ),
        Case("negative-without-cover", {f"{_CAPACITY.format('bsoil')}.value": -10.0}),
        Case("negative-on-water", {f"{_CAPACITY.format('water')}.value": -10.0}),
        *(
            Case(
                f"negative-{surface}",
                {f"{_CAPACITY.format(surface)}.value": -10.0},
                # The store of paving and buildings is above it as well (#3356).
                (_CAPACITY.format(surface), *stores),
            )
            for surface, stores in (
                ("paved", (_STORE.format("paved"),)),
                ("bldgs", (_STORE.format("bldgs"),)),
                ("dectr", ()),
                ("grass", ()),
            )
        ),
        Case(
            "just-below-zero",
            {f"{_CAPACITY.format('grass')}.value": -0.001},
            (_CAPACITY.format("grass"),),
        ),
        # Part 2.
        Case(
            "snow-store-equals-capacity",
            {**_SNOW_ON, f"{_STORE.format('paved')}.value": 150.0},
            mode="dev",
        ),
        Case(
            "snow-grass-above-capacity",
            {**_SNOW_ON, f"{_STORE.format('grass')}.value": 200.0},
            mode="dev",
        ),
        *(
            Case(
                f"snow-{surface}-above-capacity",
                {**_SNOW_ON, f"{_STORE.format(surface)}.value": 200.0},
                (_STORE.format(surface),),
                "dev",
            )
            for surface in ("paved", "bldgs")
        ),
        Case(
            "snow-default-store-above-capacity",
            {**_SNOW_ON, f"{_CAPACITY.format('paved')}.value": 100.0},
            (_STORE.format("paved"),),
            "dev",
            remove=(_STORE.format("paved"),),
        ),
        # YAML reads ``snow: on`` as true, and the model takes it as enabled.
        Case(
            "snow-written-as-on",
            {"model.physics.snow": True, f"{_STORE.format('paved')}.value": 200.0},
            (_STORE.format("paved"),),
            "dev",
        ),
        # #3046 let it pass; #3356 does not.
        Case(
            "no-snow-above-capacity",
            {f"{_STORE.format('paved')}.value": 200.0},
            (_STORE.format("paved"),),
        ),
        # Issue examples (#3114), part 1.
        Case(
            "covered-store-equals-capacity",
            {**_SNOW_ON, **_covered("grass", 150)},
            mode="dev",
        ),
        Case(
            "nearly-covered-store-above-capacity",
            {**_SNOW_ON, **_covered("grass", 250, snowfrac=0.99)},
            mode="dev",
        ),
        Case(
            "covered-store-above-capacity",
            {**_SNOW_ON, **_covered("grass", 250)},
            (_STORE.format("grass"),),
            "dev",
        ),
        Case("covered-with-snow-off", _covered("grass", 250), mode="dev"),
        Case(
            "covered-without-cover-fraction",
            {**_SNOW_ON, **_covered("grass", 250), **_fractions(paved=0.46, grass=0.0)},
            mode="dev",
        ),
        # Independent counter-examples (#3114).
        Case(
            "covered-just-over",
            {**_SNOW_ON, **_covered("grass", 150.1)},
            (_STORE.format("grass"),),
            "dev",
        ),
        Case(
            "covered-bare-soil",
            {**_SNOW_ON, **_fractions(paved=0.33, bsoil=0.1), **_covered("bsoil", 250)},
            (_STORE.format("bsoil"),),
            "dev",
        ),
        Case(
            "covered-two-of-three-surfaces",
            {
                **_SNOW_ON,
                **_fractions(paved=0.4, evetr=0.03),
                **_covered("evetr", 200),
                **_covered("dectr", 250),
                **_covered("grass", 150),
            },
            (_STORE.format("evetr"), _STORE.format("dectr")),
            "dev",
        ),
        Case(
            "covered-smaller-capacity",
            {
                **_SNOW_ON,
                f"{_CAPACITY.format('grass')}.value": 100.0,
                **_covered("grass", 150),
            },
            (_STORE.format("grass"),),
            "dev",
        ),
        Case(
            "covered-larger-own-capacity",
            {
                **_SNOW_ON,
                f"{_CAPACITY.format('grass')}.value": 300.0,
                **_covered("grass", 250),
            },
            mode="dev",
        ),
        Case(
            "covered-thin-snow-tiny-cover",
            {
                **_SNOW_ON,
                **_fractions(paved=0.429, evetr=0.001),
                **_covered("evetr", 250, snowpack=0.01),
            },
            (_STORE.format("evetr"),),
            "dev",
        ),
        Case(
            "covered-by-no-snowpack",
            {**_SNOW_ON, **_covered("grass", 250, snowpack=0)},
            (_STORE.format("grass"),),
            "dev",
        ),
        Case(
            "snowpack-on-no-fraction",
            {**_SNOW_ON, **_covered("grass", 250, snowfrac=0)},
            mode="dev",
        ),
        Case(
            "half-covered-buildings-and-grass",
            {
                **_SNOW_ON,
                **_covered("bldgs", 250, snowfrac=0.5),
                **_covered("grass", 250, snowfrac=0.5),
            },
            (_STORE.format("bldgs"),),
            "dev",
        ),
        Case(
            "covered-water",
            {**_SNOW_ON, **_covered("water", 250)},
            mode="dev",
        ),
        Case(
            "covered-on-second-site",
            {
                **_SITE_2,
                **_SNOW_ON,
                **_covered("grass", 150),
                **{
                    path.replace("sites[0]", "sites[1]"): value
                    for path, value in _covered("grass", 250).items()
                },
            },
            ("sites[1].initial_states.grass.soilstore",),
            "dev",
        ),
        # The model's defaults of an omitted snowfrac and snowpack are zero, and a
        # full cover needs no snowpack (#3316).
        *(
            Case(
                f"covered-{name}-omitted",
                {**_SNOW_ON, f"{_STORE.format('grass')}.value": 250, **left},
                expected,
                "dev",
                remove=(f"{_SNOW_STATE.format('grass')}{name}",),
            )
            for name, left, expected in (
                ("snowfrac", {f"{_SNOW_STATE.format('grass')}snowpack.value": 20}, ()),
                (
                    "snowpack",
                    {f"{_SNOW_STATE.format('grass')}snowfrac.value": 1},
                    (_STORE.format("grass"),),
                ),
            )
        ),
        # Issue examples (#3316), part 3: water on a covered surface, no snowpack yet.
        *(
            Case(
                f"wet-cover-without-pack-{name}",
                {
                    **snow,
                    **_covered("grass", store, snowfrac=cover, snowpack=0),
                    f"{_SNOW_STATE.format('grass')}state.value": water,
                    **others,
                },
                (_STORE.format("grass"),) if refused else (),
                "dev",
            )
            for name, snow, store, cover, water, others, refused in (
                ("at-capacity", _SNOW_ON, 150, 1, 1, {}, False),
                ("cover-below-1", _SNOW_ON, 160, 0.99, 1, {}, False),
                ("above-capacity", _SNOW_ON, 160, 1, 1, {}, True),
                ("snow-off", {}, 160, 1, 1, {}, False),
                # Counter-examples of a reader who had only the text of the issue.
                ("dry-surface", _SNOW_ON, 160, 1, 0, {}, True),
                (
                    "other-stores-empty",
                    _SNOW_ON,
                    160,
                    1,
                    1,
                    {
                        f"{_STORE.format(name)}.value": 0
                        for name in ("paved", "bldgs", "evetr", "dectr", "bsoil")
                    },
                    True,
                ),
            )
        ),
        Case(
            "bare-soil-just-above-capacity",
            {
                **_SNOW_ON,
                **_covered("bsoil", 160, snowpack=0),
                f"{_LAND}bsoil.sfr.value": 0.01,
                f"{_LAND}paved.sfr.value": 0.42,
            },
            (_STORE.format("bsoil"),),
            "dev",
        ),
        Case(
            "covered-without-area",
            {**_SNOW_ON, **_covered("evetr", 160, snowpack=0)},
            mode="dev",
        ),
        # Beyond both: a covered surface with the default store.
        Case(
            "covered-default-store-above-capacity",
            {
                **_SNOW_ON,
                f"{_CAPACITY.format('grass')}.value": 100.0,
                f"{_SNOW_STATE.format('grass')}snowfrac.value": 1,
                f"{_SNOW_STATE.format('grass')}snowpack.value": 20,
            },
            (_STORE.format("grass"),),
            "dev",
            remove=(_STORE.format("grass"),),
        ),
        # Independent counter-examples (#3046).
        Case(
            "negative-plain-value-tiny-cover",
            {
                f"{_LAND}paved.sfr.value": 0.4299,
                f"{_LAND}evetr.sfr.value": 0.0001,
                _CAPACITY.format("evetr"): -10.0,
            },
            (_CAPACITY.format("evetr"),),
        ),
        Case(
            "negative-on-two-sites",
            {
                **_SITE_2,
                f"{_CAPACITY.format('bsoil')}.value": -10.0,
                "sites[1].properties.land_cover.grass.sfr.value": 0.0,
                "sites[1].properties.land_cover.grass.soil_store_capacity.value": -10.0,
                "sites[1].properties.land_cover.bsoil.sfr.value": 0.03,
                "sites[1].properties.land_cover.bsoil.soil_store_capacity.value": -10.0,
            },
            ("sites[1].properties.land_cover.bsoil.soil_store_capacity",),
        ),
        Case(
            "snow-negative-capacity",
            {**_SNOW_ON, f"{_CAPACITY.format('paved')}.value": -10.0},
            (_CAPACITY.format("paved"), _STORE.format("paved")),
            "dev",
        ),
        Case(
            "snow-plain-equal-other-surfaces-above",
            {
                **_SNOW_ON,
                _CAPACITY.format("bldgs"): 120.0,
                _STORE.format("bldgs"): 120.0,
                f"{_CAPACITY.format('dectr')}.value": 100.0,
                f"{_STORE.format('water')}.value": 200.0,
            },
            mode="dev",
        ),
        Case(
            "snow-default-store-equals-one-capacity",
            {**_SNOW_ON, f"{_CAPACITY.format('bldgs')}.value": 149.0},
            (_STORE.format("bldgs"),),
            "dev",
            remove=(_STORE.format("paved"), _STORE.format("bldgs")),
        ),
        Case(
            "snow-without-cover-and-second-site",
            {
                **_SITE_2,
                **_SNOW_ON,
                f"{_LAND}paved.sfr.value": 0.0,
                f"{_LAND}grass.sfr.value": 0.46,
                f"{_STORE.format('paved')}.value": 200.0,
                "sites[1].initial_states.bldgs.soilstore.value": 150.5,
            },
            ("sites[1].initial_states.bldgs.soilstore",),
            "dev",
        ),
        Case(
            "snow-off-in-a-wrapper",
            {
                "model.physics.snow": {"value": "disabled"},
                f"{_CAPACITY.format('grass')}.value": 100.0,
                **_covered("dectr", 200),
            },
        ),
    ),
)
def test_soil_store_examples(case: Case) -> None:
    """The soil store errors of #3046 and #3114, each on the field to change."""
    report = supy.validate_config(
        _edited(case.edits, case.remove),
        mode=case.mode,
        forcing="off",
        science_fixes="suggest",
    )
    errors = [i for i in report.errors if "soil" in i.yaml_path]

    assert {i.yaml_path for i in errors} == set(case.paths), errors
    assert all(i.rule_id == "land_cover" for i in errors)
    assert (report.verdict == "cannot_run") is bool(case.paths)


def _soil(*, frozen: bool = False, layers: bool = False, **surfaces: tuple) -> dict:
    """Edits that leave a site only *surfaces*: cover, capacity and store of each."""
    covers = _sample()["sites"][0]["properties"]["land_cover"].keys() - {"ref"}
    edits = _fractions(**dict.fromkeys(covers, 0.0))
    for name, (cover, *water) in surfaces.items():
        edits.update(_fractions(**{name: cover}))
        for path, value in zip((_CAPACITY, _STORE), water):
            edits[f"{path.format(name)}.value"] = value
    if frozen:
        edits.update(_SNOW_ON)
    if layers:
        edits["model.physics.storage_heat"] = "ehc"
        edits["model.physics.net_radiation"] = {"spartacus": {"ldown": "air"}}
    return edits


_PAVED, _BLDGS = _STORE.format("paved"), _STORE.format("bldgs")


@pytest.mark.parametrize(
    "case",
    _soil_params(
        # Issue examples (#3342), part 1.
        Case("alone-at-capacity", _soil(paved=(1.0, 100.0, 100.0))),
        Case("alone", _soil(paved=(1.0, 100.0, 150.0)), (_PAVED,)),
        Case(
            "beside-a-little-grass",
            _soil(paved=(0.9, 100.0, 150.0), grass=(0.1, 150.0)),
            (_PAVED,),
        ),
        *(
            Case(
                f"beside-water-of-capacity-{capacity:g}",
                _soil(paved=(0.5, 100.0, 150.0), water=(0.5, capacity)),
                (_PAVED,),
            )
            for capacity in (0.0, 150.0)
        ),
        Case(
            "beside-a-building-without-a-store",
            _soil(paved=(0.5, 100.0, 150.0), bldgs=(0.5, 0.0, 0.0)),
            (_PAVED,),
        ),
        # Counter-examples of a reader who had only the text of the issue.
        Case("just-above", _soil(paved=(1.0, 100.0, 100.5)), (_PAVED,)),
        Case("building-on-its-layers", _soil(layers=True, bldgs=(1.0, 100.0, 150.0))),
        Case(
            "building-with-ehc-only",
            {
                **_soil(bldgs=(1.0, 100.0, 150.0)),
                "model.physics.storage_heat": "ehc",
            },
            (_BLDGS,),
        ),
        Case(
            "beside-a-building-on-its-layers",
            _soil(layers=True, paved=(0.62, 100.0, 150.0), bldgs=(0.38, 100.0, 50.0)),
            (_PAVED,),
        ),
        Case(
            "only-the-building-on-its-layers-above",
            _soil(layers=True, paved=(0.62, 100.0, 100.0), bldgs=(0.38, 100.0, 150.0)),
        ),
        Case(
            "two-surfaces-above",
            _soil(paved=(0.5, 100.0, 150.0), bldgs=(0.5, 100.0, 150.0)),
            (_PAVED, _BLDGS),
        ),
        Case(
            "beside-grass-without-a-store",
            _soil(paved=(0.4, 100.0, 150.0), grass=(0.3, 0.0, 0.0), water=(0.3,)),
            (_PAVED,),
        ),
        Case(
            "with-snow",
            _soil(frozen=True, paved=(1.0, 100.0, 150.0)),
            (_PAVED,),
            "dev",
        ),
        *(
            Case(
                f"store-left-out-capacity-{capacity:g}",
                _soil(paved=(1.0, capacity)),
                (_PAVED,) if capacity < 150.0 else (),
                remove=(_PAVED,),
            )
            for capacity in (150.0, 149.0)
        ),
        Case(
            "each-site-alone",
            {
                **_SITE_2,
                **_soil(paved=(1.0, 100.0, 150.0)),
                "sites[1].properties.land_cover.paved.soil_store_capacity.value": 100.0,
                "sites[1].initial_states.paved.soilstore.value": 150.0,
            },
            (_PAVED, "sites[1].initial_states.paved.soilstore"),
        ),
        # Grass on its own passes its excess to runoff.
        Case("grass-alone", _soil(grass=(1.0, 100.0, 150.0))),
        # Issue examples (#3356): another surface does not help.
        Case(
            "beside-grass-at-capacity",
            _soil(paved=(0.5, 100.0, 100.0), grass=(0.5, 150.0, 100.0)),
        ),
        Case(
            "beside-grass-above",
            _soil(paved=(0.5, 100.0, 100.0), grass=(0.5, 150.0, 200.0)),
        ),
        *(
            Case(
                f"beside-grass-with-{store:g}",
                _soil(paved=(0.5, 100.0, store), grass=(0.5, 150.0, 100.0)),
                (_PAVED,),
            )
            for store in (150.0, 100.5)
        ),
        Case(
            "without-cover",
            _soil(paved=(0.0, 100.0, 150.0), grass=(1.0, 150.0, 100.0)),
        ),
        # Counter-examples of a reader who had only the text of #3356.
        Case(
            "building-beside-grass",
            _soil(bldgs=(0.4, 80.0, 81.0), grass=(0.6, 150.0, 100.0)),
            (_BLDGS,),
        ),
        Case(
            "two-above-beside-grass",
            _soil(
                paved=(0.3, 100.0, 130.0),
                bldgs=(0.3, 60.0, 90.0),
                grass=(0.4, 150.0, 100.0),
            ),
            (_PAVED, _BLDGS),
        ),
        Case(
            "building-with-ehc-only-beside-grass",
            {
                **_soil(bldgs=(0.5, 100.0, 140.0), grass=(0.5, 150.0, 100.0)),
                "model.physics.storage_heat": "ehc",
            },
            (_BLDGS,),
        ),
        Case(
            "both-above-building-on-its-layers",
            _soil(layers=True, paved=(0.62, 100.0, 140.0), bldgs=(0.38, 100.0, 140.0)),
            (_PAVED,),
        ),
        Case(
            "building-store-left-out",
            _soil(bldgs=(0.5, 149.0), grass=(0.5, 150.0, 100.0)),
            (_BLDGS,),
            remove=(_BLDGS,),
        ),
        Case(
            "no-capacity-beside-grass",
            _soil(paved=(0.5, 0.0, 0.1), grass=(0.5, 150.0, 100.0)),
            (_PAVED,),
        ),
        Case(
            "negative-capacity-and-empty-store",
            _soil(bldgs=(0.5, -10.0, 0.0), grass=(0.5, 150.0, 100.0)),
            (_CAPACITY.format("bldgs"), _BLDGS),
        ),
        Case(
            "second-site-only",
            {
                **_SITE_2,
                **_soil(paved=(0.5, 200.0, 150.0), grass=(0.5, 150.0, 100.0)),
                "sites[1].properties.land_cover.paved.soil_store_capacity.value": 100.0,
                "sites[1].initial_states.paved.soilstore.value": 150.0,
            },
            ("sites[1].initial_states.paved.soilstore",),
        ),
        Case(
            "both-equal-one-left-out",
            _soil(paved=(0.5, 150.0), bldgs=(0.5, 0.0, 0.0)),
            remove=(_PAVED,),
        ),
        Case(
            "only-the-others-above",
            _soil(
                paved=(0.4, 100.0, 99.9), grass=(0.3, 100.0), bsoil=(0.3, 100.0, 180.0)
            ),
            remove=(_STORE.format("grass"),),
        ),
    ),
)
def test_soil_water_above_the_capacity(case: Case) -> None:
    """Paving and buildings must not start above their capacity (#3342, #3356)."""
    report = supy.validate_config(
        _edited(case.edits, case.remove), mode=case.mode, forcing="off"
    )

    assert {i.yaml_path for i in report.errors} == set(case.paths), report.errors
    assert all(i.rule_id == "land_cover" for i in report.errors)


def test_soil_store_can_be_lowered() -> None:
    """The message gives surface, store and capacity; the capacity is suggested."""
    config = _edited(_soil(paved=(1.0, 100.0, 150.0)))
    report = supy.validate_config(config, forcing="off")
    (issue,) = [i for i in report.errors if i.yaml_path == _PAVED]
    for fact in ("'paved'", "150 mm", "soil_store_capacity=100 mm", "exchange"):
        assert fact in issue.message
    assert issue.suggested_value == 100.0


def test_soil_store_messages_name_the_values() -> None:
    """The capacity and its smallest value; the store and its capacity."""
    capacity = supy.validate_config(
        _edited({f"{_CAPACITY.format('grass')}.value": -0.001}), forcing="off"
    )
    (issue,) = capacity.errors
    assert "soil_store_capacity=-0.001 mm" in issue.message
    assert "smallest value is 0 mm" in issue.message

    store = supy.validate_config(
        _edited({**_SNOW_ON, f"{_STORE.format('paved')}.value": 200.0}),
        mode="dev",
        forcing="off",
    )
    (issue,) = store.errors
    assert "200 mm" in issue.message
    assert "soil_store_capacity=150 mm" in issue.message


def test_starting_value_messages_name_the_values() -> None:
    """The store and its capacity; the leaf area, its exponents and lai_min (#3114)."""
    config = _edited({
        **_SNOW_ON,
        **_covered("grass", 250),
        f"{_LAI_ID.format('grass')}.value": 0,
        f"{_LAI_ID.format('dectr')}.value": 0,
        **_exponents("grass", -0.5, 0.02),
        **_exponents("dectr", -0.5, -1.5),
    })
    report = supy.validate_config(config, mode="dev", forcing="off")
    found = {i.yaml_path: i for i in report.errors}
    leaf_areas = {_LAI_ID.format("grass"), _LAI_ID.format("dectr")}
    assert set(found) == {_STORE.format("grass"), *leaf_areas}
    assert "250 mm" in found[_STORE.format("grass")].message
    assert "fully covered by snow (snowfrac 1)" in found[_STORE.format("grass")].message
    assert "soil_store_capacity=150 mm" in found[_STORE.format("grass")].message

    grass = found[_LAI_ID.format("grass")]
    assert "must be at least 0.001 m2 m-2" in grass.message
    assert "growth_lai=-0.5" in grass.message
    assert "senescence_lai" not in grass.message
    lai = _sample()["sites"][0]["properties"]["land_cover"]["grass"]["lai"]
    assert grass.suggested_value == lai["lai_min"]["value"]
    both = found[_LAI_ID.format("dectr")]
    assert "growth_lai=-0.5, senescence_lai=-1.5" in both.message

    assert found[_LAI_ID.format("dectr")].suggested_value == 1.0

    applied = supy.validate_config(
        config, mode="dev", forcing="off", science_fixes="apply"
    )
    assert {i.yaml_path for i in applied.errors} == {_LAI_ID.format("grass")}


@pytest.mark.parametrize("lai_min", [0, 0.0005])
def test_no_leaf_area_is_suggested_without_a_large_enough_minimum(
    lai_min: float,
) -> None:
    """Neither field gets a value where lai_min is too small as well (#3114, #3316)."""
    report = supy.validate_config(
        _edited({
            f"{_LAI_MIN.format('grass')}.value": lai_min,
            f"{_LAI_ID.format('grass')}.value": 0,
        }),
        forcing="off",
    )
    found = {i.yaml_path: i.suggested_value for i in report.errors}
    assert found == {_LAI_MIN.format("grass"): None, _LAI_ID.format("grass"): None}
    (record,) = [
        r
        for r in report.rule_evaluations
        if r["rule_id"] == "vegetation_lai_min_positive"
    ]
    assert record["verdict"] == "needs_input"


@pytest.mark.parametrize(
    ("start", "expected"), [("2012-01-01", 1.0), ("2012-07-01", 5.5)]
)
def test_seasonal_fix_still_replaces_a_zero_leaf_area(
    start: str, expected: float
) -> None:
    """Applying the fixes sets the deciduous lai_id, so the run may go ahead."""
    path = _LAI_ID.format("dectr")
    result = supy.validate_config(
        _edited({f"{path}.value": 0, "model.control.start_time": start}),
        forcing="off",
        science_fixes="apply",
    )
    assert result.is_valid, result.errors
    fixes = {i.yaml_path: i for i in result.issues if i.severity == "APPLIED_FIX"}
    assert float(fixes[path].suggested_value) == expected


@pytest.mark.parametrize(
    "remove",
    [
        _LAI_MIN.format("dectr"),
        _LAI_MIN.format("dectr").replace("lai_min", "lai_max"),
        _SITE + "lat",
        "model.control.start_time",
    ],
)
def test_zero_leaf_area_is_refused_where_the_season_cannot_set_it(remove: str) -> None:
    """Without what the seasonal value needs, applying the fixes is no way out."""
    report = supy.validate_config(
        _edited({f"{_LAI_ID.format('dectr')}.value": 0}, (remove,)),
        forcing="off",
        science_fixes="apply",
    )
    assert not report.is_valid


def test_soil_store_nulls_are_left_to_their_checks() -> None:
    """A null capacity or store is reported as missing, never compared."""
    report = supy.validate_config(
        _edited({
            **_SNOW_ON,
            f"{_CAPACITY.format('paved')}.value": 100.0,
            f"{_STORE.format('paved')}.value": None,
            f"{_CAPACITY.format('bldgs')}.value": None,
            f"{_STORE.format('bldgs')}.value": 200.0,
        }),
        mode="dev",
        forcing="off",
    )
    assert {(i.code, i.yaml_path) for i in report.errors} == {
        ("field.missing", _STORE.format("paved")),
        ("field.needed_by_scheme", _CAPACITY.format("bldgs")),
    }


@pytest.mark.parametrize(
    ("edits", "remove"),
    [
        pytest.param({f"{_STORE.format('grass')}.value": None}, (), id="store-null"),
        pytest.param({f"{_STORE.format('grass')}.value": "wet"}, (), id="store-text"),
        pytest.param({}, (_CAPACITY.format("grass"),), id="capacity-omitted"),
    ],
)
def test_unusable_values_on_a_covered_surface_are_not_compared(
    edits: dict[str, Any], remove: tuple[str, ...]
) -> None:
    """Counter-examples of #3114: these are left to their own checks."""
    report = supy.validate_config(
        _edited({**_SNOW_ON, **_covered("grass", 250), **edits}, remove),
        mode="dev",
        forcing="off",
    )
    assert not [i for i in report.errors if "above soil_store" in i.message]
    assert not [
        i
        for i in report.errors
        if i.rule_id == "land_cover" and i.code == "value.out_of_range"
    ]


@pytest.mark.parametrize(
    ("switch", "path"),
    [
        ({"model.physics.leaf_area_index": "observed"}, _STORE.format("grass")),
        ({"model.physics.snow": "disabled"}, _LAI_ID.format("grass")),
    ],
)
def test_starting_value_rules_follow_their_own_switch(
    switch: dict[str, Any], path: str
) -> None:
    """Counter-example of #3114: one switch off leaves the other rule's error."""
    report = supy.validate_config(
        _edited({
            **_SNOW_ON,
            **_covered("grass", 250),
            f"{_LAI_ID.format('grass')}.value": 0,
            **_exponents("grass", 0.02, -1.5),
            **switch,
        }),
        mode="dev",
        forcing="off",
    )
    rules = {"land_cover", "vegetation_lai_min_positive"}
    assert {i.yaml_path for i in report.errors if i.rule_id in rules} == {path}


def test_full_cover_counts_with_an_unknown_snowpack() -> None:
    """The store is refused whether or not there is a snowpack (#3316)."""
    report = supy.validate_config(
        _edited({**_SNOW_ON, **_covered("grass", 250, snowpack=None)}),
        mode="dev",
        forcing="off",
    )
    paths = [i.yaml_path for i in report.errors if i.rule_id == "land_cover"]
    assert _STORE.format("grass") in paths


def test_almost_full_snow_cover_is_not_full_cover() -> None:
    """The model stops at snowfrac 1 only; an unknown fraction is not judged (#3114)."""
    for fraction in (0.9999999, None):
        report = supy.validate_config(
            _edited({
                **_SNOW_ON,
                **_covered("grass", 250),
                f"{_SNOW_STATE.format('grass')}snowfrac.value": fraction,
            }),
            mode="dev",
            forcing="off",
        )
        assert not [i for i in report.errors if i.yaml_path == _STORE.format("grass")]


def test_snow_soil_store_can_be_lowered_on_request() -> None:
    """The error offers the capacity, and applying the fixes sets it (#3046)."""
    excess = _edited({
        **_SNOW_ON,
        f"{_STORE.format('paved')}.value": 200.0,
        **_covered("grass", 250),
    })
    suggested = supy.validate_config(excess, mode="dev", forcing="off")
    assert {(i.yaml_path, float(i.suggested_value)) for i in suggested.errors} == {
        (_STORE.format("paved"), 150.0),
        (_STORE.format("grass"), 150.0),
    }

    applied = supy.validate_config(
        excess, mode="dev", forcing="off", science_fixes="apply"
    )
    assert applied.is_valid, applied.errors
    fixed = {i.yaml_path for i in applied.issues if i.severity == "APPLIED_FIX"}
    assert {_STORE.format("paved"), _STORE.format("grass")} <= fixed


_VL = _SITE + "vertical_layers"
_UNUSABLE_LAYERS = {
    "nlayer-zero": {f"{_VL}.nlayer": 0},
    "nlayer-negative": {f"{_VL}.nlayer": -1},
    "nlayer-not-the-array-length": {f"{_VL}.nlayer": 2},
    "nlayer-above-the-limit": {f"{_VL}.nlayer": 16},
    "nlayer-null": {f"{_VL}.nlayer": None},
    # Its arrays would not fit in memory.
    "nlayer-huge": {f"{_VL}.nlayer": 10**12},
    "ndepth-not-five": {f"{_VL}.ndepth": 4},
    "height-too-long": {f"{_VL}.height": [0, 1, 2, 3, 4, 5]},
    # Independent counter-example: unusable in several ways, on both sites.
    "both-sites": {
        **_SITE_2,
        f"{_VL}.nlayer": None,
        f"{_VL}.ndepth": 4,
        f"{_VL}.height": [35.0, 0.0],
        f"{_VL}.building_frac": [],
        f"{_VL}.roofs": [],
        "sites[1].properties.vertical_layers.nlayer": -1,
        "sites[1].properties.vertical_layers.height": [0, 1, 2, 3, 4, 5],
    },
}


@pytest.mark.parametrize("name", _UNUSABLE_LAYERS)
def test_unread_layer_block_loads_and_is_kept(name: str, tmp_path) -> None:
    """A block no scheme reads passes, loads for a run and is written back (#3046).

    An explicit export still refuses what ``df_state`` cannot represent.
    """
    document = _edited(_UNUSABLE_LAYERS[name])
    given = copy.deepcopy(document)
    assert supy.validate_config(document, forcing="off").is_valid

    config = supy.SUEWSSimulation(document).config

    config.to_yaml(str(tmp_path / "kept.yml"))
    kept = yaml.safe_load((tmp_path / "kept.yml").read_text(encoding="utf-8"))
    for path in _UNUSABLE_LAYERS[name]:
        site, _, field = path.partition(".properties.vertical_layers.")
        if field:
            index = int(site[len("sites[") : -1])
            blocks = [
                doc["sites"][index]["properties"]["vertical_layers"]
                for doc in (given, kept)
            ]
            assert blocks[1].get(field) == blocks[0][field], path
    # The blocks of the configuration still answer to it, not to a copy.
    assert config.sites[0].properties.snow._parent_config_ref.get() is config
    if name != "nlayer-huge":
        with pytest.raises(ValueError, match="Cannot export vertical_layers"):
            config.to_df_state()


@pytest.mark.parametrize(
    "scheme",
    [
        pytest.param(_storage("ehc"), id="ehc"),
        pytest.param({"model.physics.net_radiation": "ldown_ss_air"}, id="spartacus"),
    ],
)
@pytest.mark.parametrize("nlayer", [0, 2, None])
def test_layer_block_a_scheme_reads_is_still_checked(
    scheme: dict[str, Any], nlayer: int | None
) -> None:
    """One scheme that reads the layers is enough to keep the block enforced."""
    report = supy.validate_config(
        _edited({**scheme, f"{_VL}.nlayer": nlayer}), mode="dev", forcing="off"
    )
    assert any(i.yaml_path.startswith(_VL) for i in report.errors), report.errors


_SPARTACUS = {
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
    "model.physics.storage_heat": "ehc",
    "model.physics.ohm_inc_qf": "exclude",
}
_EHC_ONLY = {k: v for k, v in _SPARTACUS.items() if not k.endswith("net_radiation")}
_HEIGHT, _VEG = f"{_VL}.height", f"{_VL}.veg_frac"
_NO_TREES = _fractions(dectr=0.0, evetr=0.0, grass=0.05)
# Two covers and a layer together, so the warning names no single path.
_TREE_WARNING = None


def _layered(heights: list[float], buildings: list[float]) -> dict[str, Any]:
    """The packaged layers cut or extended to the layers of *buildings*."""
    count = len(buildings)
    packaged = _sample()["sites"][0]["properties"]["vertical_layers"]
    rest = [0.0] * (count - 1)
    return {
        **_SPARTACUS,
        f"{_VL}.nlayer.value": count,
        f"{_HEIGHT}.value": heights,
        f"{_VL}.building_frac.value": buildings,
        f"{_VL}.building_scale.value": [45.0] * count,
        f"{_VEG}.value": [0.02, *rest],
        f"{_VL}.veg_scale.value": [10.0, *rest],
        f"{_VL}.veg_ext.value": [-999.0] * count,
        **{
            f"{_VL}.{kind}": (packaged[kind] * count)[:count]
            for kind in ("roofs", "walls")
        },
    }


def _heights(*values: Any) -> dict[str, Any]:
    return {**_SPARTACUS, f"{_HEIGHT}.value": list(values)}


def _vegetation(*values: Any) -> dict[str, Any]:
    return {**_SPARTACUS, f"{_VEG}.value": list(values)}


_FIVE = [0.38, 0.30, 0.22, 0.08, 0.02]


@pytest.mark.parametrize(
    ("edits", "remove", "expected"),
    [
        # Issue examples (#3081).
        pytest.param(_SPARTACUS, (), [], id="packaged"),
        pytest.param({**_SPARTACUS, **_NO_TREES}, (_VEG,), [], id="no-trees-omitted"),
        pytest.param(
            _heights(0.0, -999.0, 24.0, 35.0),
            (),
            [(_HEIGHT, "height[1] (-999.0)")],
            id="height-absent-entry",
        ),
        pytest.param(
            _heights(-999.0, 13.1, 24.0, 35.0),
            (),
            [(_HEIGHT, "height[0] (-999.0) must be 0")],
            id="height-absent-ground",
        ),
        pytest.param(
            _heights(0.0, 24.0, 13.1, 35.0),
            (),
            [(_HEIGHT, "height[2] (13.1)")],
            id="height-falls",
        ),
        pytest.param(
            _heights(5.0, 13.1, 24.0, 35.0),
            (),
            [(_HEIGHT, "height[0] (5.0) must be 0")],
            id="height-starts-above-ground",
        ),
        pytest.param(
            {
                **_vegetation(0.02, -999.0, 0.0),
                f"{_LAND}dectr.height_deciduous_tree.value": 20.0,
            },
            (),
            [(_VEG, "veg_frac[1] (-999.0)")],
            id="vegetation-absent-entry",
        ),
        pytest.param(
            _SPARTACUS,
            (_VEG,),
            [(_TREE_WARNING, "veg_frac is the schema default, not set")],
            id="trees-omitted",
        ),
        pytest.param(
            {
                **_EHC_ONLY,
                f"{_HEIGHT}.value": [0.0, -999.0, 24.0, 35.0],
                f"{_VL}.building_frac.value": [0.38, -999.0, 0.0409],
            },
            (),
            [],
            id="not-read-by-ehc",
        ),
        # Independent counter-examples (#3081): nothing to report.
        pytest.param(
            {**_heights(0, 14, 24, 35), f"{_VEG}.value": [0.02, 0, 0]},
            (),
            [],
            id="integers",
        ),
        pytest.param(_heights(0.0, 13.1, 24.0, 24.001), (), [], id="thin-layer"),
        pytest.param(_layered([0.0, 22.0], [0.38]), (), [], id="one-layer"),
        pytest.param(
            _layered([0.0, 13.1, 18.0, 24.0, 30.0, 35.0], _FIVE),
            (),
            [],
            id="five-layers",
        ),
        pytest.param(_SPARTACUS, (_HEIGHT,), [], id="height-omitted"),
        pytest.param(
            {**_SPARTACUS, **_NO_TREES}, (_VL,), [], id="no-trees-block-omitted"
        ),
        pytest.param(_heights("0", "9", "24", "35"), (), [], id="numbers-as-text"),
        # Findings.
        pytest.param(
            _heights(0.0, 13.1, 13.1, 35.0),
            (),
            [(_HEIGHT, "height[2] (13.1)")],
            id="equal-boundaries",
        ),
        pytest.param(
            _heights(0.0, 0.0, 24.0, 35.0),
            (),
            [(_HEIGHT, "height[1] (0.0)")],
            id="equal-at-ground",
        ),
        pytest.param(
            _heights(0.0, 13.1, 24.0, -999.0),
            (),
            [(_HEIGHT, "height[3] (-999.0)")],
            id="last-entry",
        ),
        pytest.param(
            _heights(-0.5, 13.1, 24.0, 35.0),
            (),
            [(_HEIGHT, "height[0] (-0.5)")],
            id="small-negative-ground",
        ),
        pytest.param(
            _heights(-999.0, -998.0, -997.0, -996.0),
            (),
            [(_HEIGHT, "height[0] (-999.0)")],
            id="rising-but-negative",
        ),
        pytest.param(
            _heights(0.0, 40.0, 24.0, 35.0),
            (),
            [(_HEIGHT, "height[2] (24.0)")],
            id="compared-with-the-one-before",
        ),
        pytest.param(
            _vegetation(0.02, -0.001, 0.0),
            (),
            [(_VEG, "veg_frac[1] (-0.001)")],
            id="small-negative-fraction",
        ),
        pytest.param(
            {**_vegetation(0.0, 0.0, -999.0), **_NO_TREES},
            (),
            [(_VEG, "veg_frac[2] (-999.0)")],
            id="no-trees-negative-fraction",
        ),
        pytest.param(
            {
                **_heights(0.0, 24.0, 13.1, 35.0),
                f"{_VEG}.value": [0.02, -999.0, 0.0],
            },
            (),
            [(_HEIGHT, "height[2] (13.1)"), (_VEG, "veg_frac[1] (-999.0)")],
            id="both-arrays",
        ),
        pytest.param(
            _heights(5.0, 13.1, 24.0, 35.0),
            (_VEG,),
            [
                (_HEIGHT, "height[0] (5.0)"),
                (_TREE_WARNING, "veg_frac is the schema default, not set"),
            ],
            id="error-and-warning",
        ),
        pytest.param(
            {**_SPARTACUS, **_fractions(dectr=0.0, evetr=0.02)},
            (_VEG,),
            [(_TREE_WARNING, "= 0.0200)")],
            id="evergreen-only-omitted",
        ),
        pytest.param(
            _SPARTACUS,
            (_VL,),
            [(_TREE_WARNING, "veg_frac is the schema default, not set")],
            id="block-omitted",
        ),
        pytest.param(
            _vegetation(0.0, 0.0, 0.0),
            (),
            [(_TREE_WARNING, "changing either land cover fractions")],
            id="zeros-written",
        ),
        pytest.param(
            {
                "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
                f"{_HEIGHT}.value": [0.0, 24.0, 13.1, 35.0],
            },
            (),
            [(_HEIGHT, "height[2] (13.1)")],
            id="spartacus-without-ehc",
        ),
        pytest.param(
            _layered([0.0, 0.0], [0.38]),
            (),
            [(_HEIGHT, "height[1] (0.0)")],
            id="one-flat-layer",
        ),
        pytest.param(
            _layered([0.0, 13.1, 18.0, 24.0, 20.0, 35.0], _FIVE),
            (),
            [(_HEIGHT, "height[4] (20.0)")],
            id="above-third-layer",
        ),
        pytest.param(
            {
                **_SITE_2,
                **_SPARTACUS,
                f"{_HEIGHT.replace('[0]', '[1]')}.value": [0.0, 24.0, 13.1, 35.0],
            },
            (),
            [(_HEIGHT.replace("[0]", "[1]"), "height[2] (13.1)")],
            id="second-site",
        ),
        # Not for this rule.
        pytest.param(_EHC_ONLY, (_VEG,), [], id="ehc-omitted"),
        pytest.param(
            {
                f"{_HEIGHT}.value": [5.0, 24.0, 13.1, 13.1],
                f"{_VEG}.value": [-0.02, -999.0, 0.0],
            },
            (),
            [],
            id="packaged-physics",
        ),
        pytest.param(_heights(0.0, None, 24.0, 35.0), (), [], id="null-height"),
        pytest.param(_vegetation(0.02, "abc", 0.0), (), [], id="text-fraction"),
        pytest.param(
            {**_heights(), f"{_VL}.nlayer.value": -1}, (), [], id="no-boundaries"
        ),
        pytest.param(_heights(0.0, 24.0, 13.1), (), [], id="wrong-length"),
        pytest.param(
            _vegetation(1.2, 0.0, 0.0),
            (),
            [(_TREE_WARNING, "veg_frac[0] = 1.2000)")],
            id="fraction-above-one",
        ),
        # Beyond both: each faulty entry has its own finding, and a negative
        # share at the ground is reported once.
        pytest.param(
            _heights(5.0, 24.0, 13.1, 13.1),
            (),
            [
                (_HEIGHT, "height[0] (5.0)"),
                (_HEIGHT, "height[2] (13.1) must"),
                (_HEIGHT, "height[3] (13.1) must"),
            ],
            id="three-entries",
        ),
        pytest.param(
            _vegetation(-0.02, 0.0, 0.0),
            (),
            [(_VEG, "veg_frac[0] (-0.02)")],
            id="negative-at-ground",
        ),
        pytest.param(
            _vegetation(-999.0, 0.0), (), [], id="wrong-length-negative-fraction"
        ),
    ],
)
def test_vertical_layer_value_examples(
    edits: dict[str, Any],
    remove: tuple[str, ...],
    expected: list[tuple[str | None, str]],
) -> None:
    """Boundaries that do not rise, negative shares, and an omitted veg_frac."""
    report = supy.validate_config(
        _edited(edits, remove), mode="public", forcing="off", science_fixes="suggest"
    )
    found = [
        i
        for i in report.issues
        if (
            i.rule_id == "spartacus_geometry"
            and i.code in {"value.wrong_order", "value.out_of_range"}
        )
        or (
            i.code == "spartacus.lowest_layer_mismatch"
            and "Tree land-cover" in i.message
        )
    ]
    assert sorted(str(i.yaml_path) for i in found) == sorted(
        str(path) for path, _ in expected
    ), found
    for path, fact in expected:
        (issue,) = [i for i in found if i.yaml_path == path and fact in i.message]
        warned = path == _TREE_WARNING
        assert issue.severity == ("WARNING" if warned else "ERROR")
        if not warned:
            assert report.verdict == "cannot_run"


@pytest.mark.parametrize(
    "edits",
    [
        _heights(0.0, 13.1, 24.0, -999.0),
        _heights(-999.0, -998.0, -997.0, -996.0),
        {**_vegetation(-0.02, 0.1, 0.0), f"{_VL}.veg_scale.value": [10.0, 10.0, 0.0]},
    ],
)
def test_a_faulty_layer_value_is_the_only_error(edits: dict[str, Any]) -> None:
    """No second error blames bldgh, the trees or another layer for it (#3081)."""
    edits = {**edits, f"{_LAND}dectr.height_deciduous_tree.value": 20.0}
    report = supy.validate_config(_edited(edits), forcing="off")
    (issue,) = report.errors
    assert issue.yaml_path in {_HEIGHT, _VEG}


def test_a_written_zero_fraction_is_not_called_a_default() -> None:
    """The message names the default only where veg_frac is left out (#3081)."""
    report = supy.validate_config(_edited(_vegetation(0.0, 0.0, 0.0)), forcing="off")
    (message,) = [
        i.message for i in report.issues if "Tree land-cover" in i.message
    ]
    assert "default" not in message


def test_each_site_is_compared_with_its_own_trees() -> None:
    """Of two sites without veg_frac, only the one with trees is warned (#3081)."""
    report = supy.validate_config(
        _edited(
            {**_SITE_2, **_SPARTACUS, **_NO_TREES},
            (_VEG, _VEG.replace("[0]", "[1]")),
        ),
        forcing="off",
    )
    (issue,) = [i for i in report.issues if "Tree land-cover" in i.message]
    assert issue.site_index == 1
    assert report.verdict == "config_runnable"


@pytest.mark.parametrize(
    ("edits", "fact"),
    [
        (_heights(0.0, 24.0, 13.1, 35.0), "height[2] (13.1)"),
        (_vegetation(0.02, -999.0, 0.0), "veg_frac[1] (-999.0)"),
        # One entry too many: no layer to name, and refused as before.
        (_vegetation(0.02, -999.0, 0.0, 0.0), "veg_frac[1] should be zero"),
        (_vegetation(-0.02, 0.1, 0.0, 0.0), "veg_frac[0] must be greater than 0"),
    ],
)
def test_faulty_layer_values_are_refused_on_loading(
    edits: dict[str, Any], fact: str
) -> None:
    """Loading a configuration refuses what the check refuses (#3081)."""
    with pytest.raises(ValueError, match=re.escape(fact)):
        supy.SUEWSSimulation(_edited(edits))


def test_a_loaded_configuration_gets_the_same_layer_findings() -> None:
    """An omitted veg_frac stays a default after loading; an edit is judged (#3081)."""
    config = supy.SUEWSSimulation(_edited(_SPARTACUS, (_VEG,))).config
    report = supy.validate_config(config, forcing="off")
    (message,) = [i.message for i in report.issues if "Tree land-cover" in i.message]
    assert "veg_frac is the schema default" in message

    layers = config.sites[0].properties.vertical_layers
    layers.height = [0.0, 24.0, 13.1, 35.0]
    report = supy.validate_config(config, forcing="off")
    assert [i.yaml_path for i in report.errors] == [_HEIGHT]


def _scales(**lists: list[Any]) -> dict[str, Any]:
    """Set ``building_scale``, ``veg_scale`` or the fractions, with SPARTACUS on."""
    return {**_SPARTACUS, **{f"{_VL}.{k}.value": v for k, v in lists.items()}}


@pytest.mark.parametrize(
    ("edits", "remove", "expected"),
    [
        # Issue examples (#3148).
        pytest.param(_SPARTACUS, (), [], id="packaged"),
        pytest.param(
            _scales(veg_frac=[0.0, 0.0, 0.0], veg_scale=[0.0, 0.0, 0.0]),
            (),
            [],
            id="no-vegetation",
        ),
        pytest.param(
            _scales(veg_scale=[0.0, 0.0, 0.0]), (), [("veg", 1)], id="vegetation-zero"
        ),
        pytest.param(
            _scales(building_scale=[0.0, 45.0, 45.0]),
            (),
            [("building", 1)],
            id="building-zero",
        ),
        pytest.param(
            {f"{_VL}.building_scale.value": [0.0, 45.0, 45.0]},
            (),
            [],
            id="spartacus-off",
        ),
        # Independent counter-examples (#3148): scales that are refused.
        pytest.param(
            _scales(building_scale=[45.0, 45.0, 0.0]), (), [("building", 3)], id="top"
        ),
        pytest.param(
            _scales(building_scale=[45.0, -45.0, 45.0]),
            (),
            [("building", 2)],
            id="middle-negative",
        ),
        pytest.param(
            _scales(building_scale=[0.0, -1.0, 0]),
            (),
            [("building", 1), ("building", 2), ("building", 3)],
            id="three-layers",
        ),
        pytest.param(
            _scales(building_scale=[0.0, 45.0, -0.5]),
            (),
            [("building", 1), ("building", 3)],
            id="first-and-third",
        ),
        pytest.param(
            _scales(building_scale=[0, 45, 45], veg_scale=[-0.0, 0.0, 0.0]),
            (),
            [("building", 1), ("veg", 1)],
            id="both-in-one-layer",
        ),
        pytest.param(
            _scales(building_scale=[45.0, 45.0, 0.0], veg_scale=[-10.0, 0.0, 0.0]),
            (),
            [("building", 3), ("veg", 1)],
            id="different-layers",
        ),
        pytest.param(
            _scales(veg_frac=[0.0, 0.02, 0.0], veg_scale=[0.0, 0.0, 0.0]),
            (),
            [("veg", 2)],
            id="vegetation-in-layer-2-only",
        ),
        pytest.param(
            _scales(veg_frac=[0.02, 0.02, 0.0], veg_scale=[10.0, 0.0, 0.0]),
            (),
            [("veg", 2)],
            id="scale-in-another-layer",
        ),
        pytest.param(
            _scales(veg_frac=[0.02, 1e-9, 0.0]), (), [("veg", 2)], id="tiny-fraction"
        ),
        pytest.param(
            _scales(building_scale=[45.0, -1e-9, 45.0]),
            (),
            [("building", 2)],
            id="tiny-negative-scale",
        ),
        pytest.param(
            {
                **_scales(veg_scale=[0.0, 0.0, 0.0]),
                f"{_LAND}dectr.sfr.value": 0.0,
                f"{_LAND}grass.sfr.value": 0.05,
            },
            (),
            [("veg", 1)],
            id="layer-fraction-decides-not-land-cover",
        ),
        pytest.param(
            {
                "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
                f"{_VL}.building_scale.value": [0.0, 45.0, 45.0],
                f"{_VL}.veg_scale.value": [0.0, 0.0, 0.0],
            },
            (),
            [("building", 1), ("veg", 1)],
            id="ohm-storage-heat",
        ),
        pytest.param(
            {
                **_scales(building_scale=[45.0, 0.0, 45.0]),
                "model.physics.net_radiation": {"spartacus": {"ldown": "cloud"}},
            },
            (),
            [("building", 2)],
            id="ldown-cloud",
        ),
        pytest.param(
            {
                **_scales(building_scale=[45.0, 0.0, 45.0]),
                "model.physics.net_radiation": {"value": 1003},
            },
            (),
            [("building", 2)],
            id="numeric-code",
        ),
        pytest.param(
            {
                **_SPARTACUS,
                f"{_VL}.building_frac": [0.38, 0.269, 0.0409],
                f"{_VL}.building_scale": [45.0, 0.0, 45.0],
                f"{_VL}.veg_frac": [0.02, 0.0, 0.0],
                f"{_VL}.veg_scale": [0.0, 0.0, 0.0],
            },
            (),
            [("building", 2), ("veg", 1)],
            id="plain-lists",
        ),
        pytest.param(
            _scales(building_scale=[0.0, 45.0]), (), [("building", 1)], id="short-list"
        ),
        pytest.param(
            {
                **_layered([0.0, 35.0], [0.38]),
                f"{_VL}.building_scale.value": [0.0],
                f"{_VL}.veg_scale.value": [0.0],
            },
            (),
            [("building", 1), ("veg", 1)],
            id="one-layer",
        ),
        pytest.param(
            {
                **_layered([0.0, 13.1, 20.0, 27.0, 35.0], _FIVE[:4]),
                f"{_VL}.building_scale.value": [45.0, 45.0, 45.0, 0.0],
            },
            (),
            [("building", 4)],
            id="four-layers",
        ),
        # Independent counter-examples (#3148): nothing to report.
        pytest.param(
            _scales(veg_frac=[0.0, 0.02, 0.0], veg_scale=[0.0, 10.0, 0.0]),
            (),
            [],
            id="sound-in-layer-2-only",
        ),
        pytest.param(
            _scales(building_scale=[1e-6] * 3, veg_scale=[1e-6, 0.0, 0.0]),
            (),
            [],
            id="tiny-scales",
        ),
        pytest.param(
            _scales(building_scale=[45, 45, 1], veg_scale=[10, 0, 0]),
            (),
            [],
            id="integers",
        ),
        pytest.param(
            _scales(veg_scale=[10.0, -5.0, -999.0]),
            (),
            [],
            id="negative-without-vegetation",
        ),
        pytest.param(
            _scales(building_frac=[0.38, 0.269, 0.0], building_scale=[45.0, 45.0, 0.0]),
            (),
            [],
            id="empty-top-layer",
        ),
        pytest.param(
            _scales(building_frac=[0.0] * 3, building_scale=[0.0] * 3),
            (),
            [],
            id="no-buildings",
        ),
        pytest.param(
            _SPARTACUS, (f"{_VL}.building_scale",), [], id="building-scale-left-out"
        ),
        pytest.param(
            {**_SPARTACUS, f"{_VL}.veg_scale.value": None}, (), [], id="null-list"
        ),
        pytest.param(
            {
                **_EHC_ONLY,
                f"{_VL}.building_scale.value": [0.0, -1.0, 0.0],
                f"{_VL}.veg_scale.value": [-10.0, 0.0, 0.0],
            },
            (),
            [],
            id="not-read-by-ehc",
        ),
        pytest.param(
            {
                "model.physics.net_radiation": "observed",
                f"{_VL}.building_scale.value": [0.0, 45.0, 45.0],
            },
            (),
            [],
            id="observed-net-radiation",
        ),
        # Entries above ``nlayer`` belong to no layer.
        pytest.param(
            _scales(building_scale=[45.0, 45.0, 45.0, 0.0], building_frac=[0.1] * 4),
            (),
            [],
            id="surplus-entry",
        ),
    ],
)
def test_layer_scale_examples(
    edits: dict[str, Any], remove: tuple[str, ...], expected: list[tuple[str, int]]
) -> None:
    """A layer that holds buildings, or vegetation, needs a scale above 0 (#3148)."""
    report = supy.validate_config(
        _edited(edits, remove), mode="public", forcing="off", science_fixes="suggest"
    )
    found = [
        i
        for i in report.issues
        if i.rule_id == "spartacus_geometry" and "must be above 0, because" in i.message
    ]
    assert len(found) == len(expected), found
    for kind, layer in expected:
        (issue,) = [
            i
            for i in found
            if f"{kind}_scale[{layer - 1}] (" in i.message
            and f"because layer {layer} holds" in i.message
            and f"{kind}_frac[{layer - 1}] is " in i.message
        ]
        assert issue.yaml_path == f"{_VL}.{kind}_scale"
        assert issue.severity == "ERROR"
        assert issue.code == "value.out_of_range"
        assert report.verdict == "cannot_run"


@pytest.mark.parametrize(
    "edits",
    [
        {**_scales(building_scale=[0.0, 45.0, 45.0]), f"{_VL}.veg_scale": None},
        _scales(building_scale=[None, 45.0, 0.0]),
    ],
)
def test_layer_scales_wait_for_a_missing_value(edits: dict[str, Any]) -> None:
    """A null is reported first; the rule is recorded as not yet judged (#3148)."""
    report = supy.validate_config(_edited(edits), forcing="off")
    assert report.verdict == "cannot_run"
    assert not any("must be above 0, because" in i.message for i in report.issues)
    (record,) = [
        r for r in report.rule_evaluations if r["rule_id"] == "spartacus_geometry"
    ]
    assert record["status"] == "blocked"
    assert record["blocked_by"]


@pytest.mark.parametrize(
    ("first", "second"),
    [
        ([45.0, 45.0, 45.0], [0.0, 45.0, 45.0]),
        ([0.0, 45.0, 45.0], [45.0, 45.0, 0.0]),
    ],
)
def test_layer_scales_are_judged_site_by_site(
    first: list[float], second: list[float]
) -> None:
    """Each site is judged on its own fractions and scales (#3148)."""
    path = f"{_VL}.building_scale"
    report = supy.validate_config(
        _edited({
            **_SITE_2,
            **_SPARTACUS,
            f"{path}.value": first,
            f"{path.replace('[0]', '[1]')}.value": second,
        }),
        forcing="off",
    )
    assert [i.yaml_path for i in report.errors] == [
        site_path
        for site_path, values in (
            (path, first),
            (path.replace("[0]", "[1]"), second),
        )
        if 0.0 in values
    ]


def test_a_scale_above_the_trees_gets_no_opposite_advice() -> None:
    """One entry is not told to be zero and to be above zero (#3148)."""
    edits = _scales(veg_frac=[0.02, 0.02, 0.0], veg_scale=[10.0, -5.0, 0.0])
    messages = [i.message for i in supy.validate_config(_edited(edits), forcing="off").errors]
    assert ["veg_scale[1]" in m for m in messages].count(True) == 1
    assert any("veg_frac[1] should be zero" in m for m in messages)


@pytest.mark.parametrize("kind", ["building", "veg"])
def test_a_layer_scale_of_zero_is_refused_on_loading_and_after_an_edit(
    kind: str,
) -> None:
    """Loading refuses what the check refuses, and so does the engine check (#3148)."""
    fact = f"vertical_layers.{kind}_scale[0] (0.0) must be above 0"
    with pytest.raises(ValueError, match=re.escape(fact)):
        supy.SUEWSSimulation(_edited(_scales(**{f"{kind}_scale": [0.0, 0.0, 0.0]})))

    config = supy.SUEWSSimulation(_edited(_SPARTACUS)).config
    setattr(config.sites[0].properties.vertical_layers, f"{kind}_scale", [0.0] * 3)
    assert fact in " ".join(
        i.message for i in supy.validate_config(config, forcing="off").errors
    )
    with pytest.raises(ValueError, match=re.escape(fact)):
        config.validate_for_engine()
