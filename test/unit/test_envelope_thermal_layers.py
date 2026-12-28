"""The five thermal layers that EHC solves, from the building envelope.

Of every roof and wall with SPARTACUS radiation (#3319), and of one slab for the
whole building without it (#3320).
"""

from __future__ import annotations

from copy import deepcopy
from itertools import accumulate, groupby
import math

from edited_sample import edit, sample_with
import numpy as np
import pytest
import yaml

from supy import validate_config
from supy.data_model import SUEWSConfig
from supy.data_model.core.building_envelope import BuildingEnvelope
from supy.data_model.core.envelope_thermal_layers import ENVELOPE_BUILDING_SLAB
from supy.data_model.core.resolution import resolve_for_export
from supy.data_model.validation.rules.envelope_kernels import Slab, five_sublayers

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

DAY = 2 * np.pi / 86400
PLACE = "sites[0].properties.building_archetype.envelope"
LAYERS = "sites[0].properties.vertical_layers"
EHC = {"model.physics.storage_heat": "ehc"}
SOLVED = {
    **EHC,
    "model.physics.net_radiation": {"spartacus": {"ldown": "air"}},
}

WOOL = Slab(0.05, 0.042, 12 * 1030.0)
AIR = Slab(0.05, 0.05 / 0.18, 1200.0)
BOARD = Slab(0.0125, 0.21, 7e5)


def _brick(thickness: float) -> Slab:
    return Slab(thickness, 0.77, 1.75e6)


#: The walls B1 to B3 of Liu et al. (2026, https://doi.org/10.1029/2026MS005834,
#: Table 2), from outside to inside.
PAPER_WALLS = {
    "B1": (_brick(0.22), WOOL, Slab(0.012, 0.21, 7e5)),
    "B2": (_brick(0.105), WOOL, _brick(0.105), Slab(0.013, 0.57, 1.3e6)),
    "B3": (Slab(0.019, 0.8, 1.6e6), WOOL, _brick(0.22), Slab(0.013, 0.57, 1.3e6)),
}
LONG_WALLS = {
    "cavity": (_brick(0.102), AIR, WOOL, Slab(0.1, 0.18, 6e5), AIR, BOARD),
    "timber": (
        _brick(0.102),
        AIR,
        Slab(0.009, 0.13, 1.1e6),
        Slab(0.14, 0.036, 3.5e4),
        Slab(0.0002, 0.33, 2e6),
        BOARD,
    ),
    "one material": (_brick(0.022),) * 10,
}


def _exact(slabs) -> complex:
    """Daily flux into the outer face per kelvin there, the inner face held constant.

    The product of the transfer matrices of the slabs.
    """
    matrix = np.eye(2, dtype=complex)
    for dz, k, rho_cp in slabs:
        g = np.sqrt(1j * DAY * rho_cp / k)
        s, c = np.sinh(g * dz), np.cosh(g * dz)
        matrix @= np.array([[c, s / (k * g)], [k * g * s, c]])
    return matrix[1, 1] / matrix[0, 1]


def _solved(slabs) -> complex:
    """Return the same from the balance of five temperatures, one in each slab."""
    dz, k, rho_cp = np.array(slabs).T
    half = dz / k / 2
    g = 1 / np.r_[half[0], half[:-1] + half[1:], half[-1]]
    balance = (
        np.diag(1j * DAY * dz * rho_cp + g[:-1] + g[1:])
        - np.diag(g[1:-1], 1)
        - np.diag(g[1:-1], -1)
    )
    outer = np.linalg.solve(balance, np.r_[g[0], np.zeros(len(dz) - 1)])[0]
    return g[0] * (1 - outer)


@pytest.mark.parametrize("name", [*PAPER_WALLS, *LONG_WALLS])
def test_daily_heat_flux_is_within_ten_per_cent_of_the_exact_one(name) -> None:
    wall = (PAPER_WALLS | LONG_WALLS)[name]
    exact = _exact(wall)

    assert abs(_solved(five_sublayers(wall)) - exact) < 0.1 * abs(exact)


@pytest.mark.parametrize("name", [*PAPER_WALLS, *LONG_WALLS])
def test_thickness_resistance_and_heat_capacity_are_kept(name) -> None:
    wall = (PAPER_WALLS | LONG_WALLS)[name]
    layers = five_sublayers(wall)

    def totals(slabs):
        return [
            sum(s.dz for s in slabs),
            sum(s.dz / s.k for s in slabs),
            sum(s.dz * s.rho_cp for s in slabs),
        ]

    assert len(layers) == 5
    assert totals(layers) == pytest.approx(totals(wall), rel=1e-12)


@pytest.mark.parametrize("count", [1, 2, 3, 4, 5])
def test_up_to_five_layers_keep_every_boundary(count) -> None:
    wall = (_brick(0.1), WOOL, _brick(0.2), BOARD, Slab(0.01, 0.8, 1.6e6))[:count]
    layers = five_sublayers(wall)

    reached = list(accumulate(s.dz for s in layers))
    for depth in accumulate(s.dz for s in wall):
        assert min(abs(depth - r) for r in reached) < 1e-12
    materials = [material for material, _ in groupby(s[1:] for s in layers)]
    assert materials == [s[1:] for s in wall]


def _layer(slab: Slab) -> dict[str, float]:
    dz, k, rho_cp = slab
    return {
        "thickness": dz,
        "conductivity": k,
        "density": rho_cp / 1000,
        "specific_heat_capacity": 1000,
    }


def _used(config: SUEWSConfig, kind: str, site: int = 0) -> list[list[list[float]]]:
    facets = getattr(config.sites[site].properties.vertical_layers, kind)
    lists = [
        [getattr(f.thermal_layers, name) for name in ("dz", "k", "rho_cp")]
        for f in facets
    ]
    return [[getattr(x, "value", x) for x in facet] for facet in lists]


def _expected(*walls) -> list[list[list[float]]]:
    return [[pytest.approx(x) for x in zip(*five_sublayers(w))] for w in walls]


def test_each_height_takes_its_own_layers_and_the_input_stays_as_it_is() -> None:
    b1, b2, b3 = PAPER_WALLS.values()
    envelope = {
        "wall": [_layer(s) for s in b1],
        "roof": [_layer(s) for s in b1],
        "roof_by_height": [[_layer(s) for s in w] for w in (b2, b3, b2)],
    }
    left_out = {f"{LAYERS}.walls[1].thermal_layers": ...}
    config = SUEWSConfig.from_dict(sample_with({**SOLVED, PLACE: envelope, **left_out}))
    before = config.model_dump()

    resolved, report = resolve_for_export(config)

    assert _used(resolved, "walls") == _expected(b1, b1, b1)
    assert _used(resolved, "roofs") == _expected(b2, b3, b2)
    assert config.model_dump() == before
    given = {
        d.target_path: d.was_user_set
        for d in report.derived
        if d.relation_id == "envelope_facet_layers"
    }
    assert len(given) == 18
    assert {path for path, user in given.items() if not user} == {
        f"{LAYERS}.walls[1].thermal_layers.{name}" for name in ("dz", "k", "rho_cp")
    }


def test_roofs_and_walls_that_share_an_object_keep_their_own_layers() -> None:
    """In Python one object can stand for all heights, and one block for two sites."""
    b1, b2, b3 = ([_layer(s) for s in wall] for wall in PAPER_WALLS.values())
    config = SUEWSConfig.from_dict(sample_with(SOLVED))
    first = config.sites[0]
    second = first.model_copy(deep=True)
    second.gridiv = 2
    config.sites.append(second)
    layers = first.properties.vertical_layers
    layers.walls = [layers.walls[0]] * 3
    second.properties.vertical_layers = layers
    first.properties.building_archetype.envelope = BuildingEnvelope(
        wall_by_height=[b1, b2, b3]
    )
    second.properties.building_archetype.envelope = BuildingEnvelope(wall=b3)

    resolved, _ = resolve_for_export(config)

    walls = PAPER_WALLS
    assert _used(resolved, "walls") == _expected(*walls.values())
    assert _used(resolved, "walls", site=1) == _expected(*[walls["B3"]] * 3)


@pytest.mark.parametrize("given", [("wall", "roof"), ("wall",)], ids=" and ".join)
def test_layers_that_the_envelope_gives_are_not_called_missing(given) -> None:
    """No finding of any kind names them; the others are errors as before."""
    changes = {
        **SOLVED,
        PLACE: {element: [_layer(WOOL)] for element in given},
        **{
            f"{LAYERS}.{kind}[{number}].thermal_layers": ...
            for kind in ("walls", "roofs")
            for number in range(3)
        },
    }

    report = validate_config(sample_with(changes), mode="public", forcing="off")

    named = [str(i.yaml_path) for i in report.issues if "thermal_layers" in str(i)]
    assert not [path for path in named if "walls" in path]
    assert bool(named) is ("roof" not in given)
    assert report.is_valid is ("roof" in given)


@pytest.mark.parametrize(
    "changes",
    [
        SOLVED,
        {PLACE: {"wall": [_layer(WOOL)]}},
        {**SOLVED, PLACE: {"window": [_layer(WOOL)]}},
    ],
    ids=["no envelope", "options of the sample", "window only"],
)
def test_other_configurations_keep_their_layers(changes) -> None:
    config = SUEWSConfig.from_dict(sample_with(changes))

    resolved, report = resolve_for_export(config)

    assert "envelope_facet_layers" not in {d.relation_id for d in report.derived}
    for kind in ("roofs", "walls"):
        assert _used(resolved, kind) == _used(config, kind)


@pytest.mark.parametrize(
    "envelope",
    [
        *(
            {"wall": wall}
            for wall in (
                [],
                "brick",
                [None],
                [{**_layer(WOOL), "conductivity": None}],
                [{**_layer(WOOL), "conductivity": 0.0}],
                [{**_layer(WOOL), "conductivity": -1.0}],
                [{**_layer(WOOL), "conductivity": math.nan}],
                [_layer(WOOL), {**_layer(WOOL), "thickness": math.inf}],
                [{"thickness": 0.1}],
            )
        ),
        {"wall_by_height": "brick"},
        {"wall_by_height": []},
        {"wall_by_height": [[_layer(WOOL)]] * 2},
        {"wall_by_height": [[_layer(WOOL)]] * 2, "wall": [_layer(WOOL)]},
        {"wall_by_height": [None, *[[_layer(WOOL)]] * 2], "wall": [_layer(WOOL)]},
        "brick",
        [],
    ],
    ids=str,
)
def test_a_wrong_envelope_is_the_only_error(envelope) -> None:
    """The layers that the user left out for it are not asked for as well."""
    document = sample_with({
        **SOLVED,
        PLACE: envelope,
        **{f"{LAYERS}.walls[{number}].thermal_layers": ... for number in range(3)},
    })

    report = validate_config(document, mode="public", forcing="off")

    places = {str(i.yaml_path) for i in report.errors}
    assert places
    assert all(place.startswith(PLACE) for place in places), places
    with pytest.raises(ValueError, match="envelope") as refused:
        SUEWSConfig.from_dict(document)
    assert "thermal_layers" not in str(refused.value)


ABSURD_WALLS = {
    "heat capacity": [
        {**_layer(WOOL), "density": 1e200, "specific_heat_capacity": 1e200}
    ],
    "resistance": [{**_layer(WOOL), "thickness": 1e300, "conductivity": 1e-300}] * 8,
}


@pytest.mark.parametrize("left_out", [True, False])
@pytest.mark.parametrize("wall", ABSURD_WALLS.values(), ids=ABSURD_WALLS)
@pytest.mark.parametrize(
    ("by_height", "place", "facets"),
    [
        (False, "wall", r"walls\[0\], walls\[1\], walls\[2\]"),
        (True, "wall_by_height[1]", r"for walls\[1\] from"),
    ],
)
def test_a_wall_too_extreme_to_compute_stops_the_run(
    by_height, place, facets, wall, left_out
) -> None:
    """Each number is allowed, but nothing can be computed with them together."""
    lists = {f"{LAYERS}.walls[{number}].thermal_layers": ... for number in range(3)}
    heights = [[_layer(WOOL)], wall, [_layer(WOOL)]]
    document = sample_with({
        **SOLVED,
        PLACE: {"wall_by_height": heights} if by_height else {"wall": wall},
        **(lists if left_out else {}),
    })

    report = validate_config(document, mode="public", forcing="off")

    assert {(i.yaml_path, i.rule_id) for i in report.errors} == {
        (f"{PLACE}.{place}", "building_envelope_layers")
    }
    with pytest.raises(ValueError, match=facets):
        resolve_for_export(SUEWSConfig.from_dict(document))


@pytest.mark.parametrize("write", [str, lambda number: {"value": number}])
def test_layers_assigned_as_mappings_are_read_as_from_a_file(write) -> None:
    """Assigning does not check them, so the run meets text and value mappings."""
    config = SUEWSConfig.from_dict(sample_with(SOLVED))
    envelope = BuildingEnvelope()
    config.sites[0].properties.building_archetype.envelope = envelope
    envelope.wall = [
        {name: write(number) for name, number in _layer(slab).items()}
        for slab in PAPER_WALLS["B1"]
    ]

    resolved, _ = resolve_for_export(config)

    assert _used(resolved, "walls") == _expected(*[PAPER_WALLS["B1"]] * 3)


@pytest.mark.parametrize("radiation", ["with SPARTACUS", "without"])
def test_a_null_archetype_is_still_accepted(radiation) -> None:
    """Only STEBBS needs the block; EHC can do without the envelope in it."""
    options = SOLVED if radiation == "with SPARTACUS" else EHC
    changes = {**options, "sites[0].properties.building_archetype": None}

    document = sample_with(changes)

    # The run judges the loaded configuration.
    for config in (document, SUEWSConfig.from_dict(document)):
        report = validate_config(
            config, mode="public", forcing="off", science_fixes="suggest"
        )
        assert report.is_valid, [i.message for i in report.errors]


ARCHETYPE = "sites[0].properties.building_archetype"
SLAB = "sites[0].properties.land_cover.bldgs.thermal_layers"
AREAS = {f"{ARCHETYPE}.area_wall_external": 200.0, f"{ARCHETYPE}.area_footprint": 100.0}
COVER = "sites[0].properties.land_cover"
NO_BUILDINGS = {f"{COVER}.bldgs.sfr": 0.0, f"{COVER}.paved.sfr": 0.81}
#: Metal sheet, wool and board: the sheet carries heat past any layer beside it.
METAL_ROOF = (Slab(0.001, 50.0, 3.9e6), WOOL, BOARD)
CONCRETE_ROOF = (Slab(0.02, 0.8, 1.6e6), WOOL, Slab(0.15, 1.7, 2.1e6))


def _building(wall, roof) -> dict[str, list[dict[str, float]]]:
    return {"wall": [_layer(s) for s in wall], "roof": [_layer(s) for s in roof]}


def _slab_of(config: SUEWSConfig) -> list[Slab]:
    """Return the slab that the run solves, from outside to inside."""
    layers = resolve_for_export(config)[0].sites[0].properties.land_cover.bldgs
    columns = [getattr(layers.thermal_layers, name) for name in ("dz", "k", "rho_cp")]
    return [Slab(*x) for x in zip(*(getattr(c, "value", c) for c in columns))]


def _slab_used(changes) -> list[Slab]:
    return _slab_of(SUEWSConfig.from_dict(sample_with({**EHC, **changes})))


@pytest.mark.parametrize("wall", [*PAPER_WALLS, "timber"])
@pytest.mark.parametrize("roof", [METAL_ROOF, CONCRETE_ROOF], ids=["metal", "concrete"])
def test_the_slab_stores_the_heat_of_wall_and_roof(wall, roof) -> None:
    """Two square metres of wall and one of roof for each of building plan area."""
    wall = (PAPER_WALLS | LONG_WALLS)[wall]
    slab = _slab_used({PLACE: _building(wall, roof), **AREAS, SLAB: ...})

    def heat_capacity(slabs) -> float:
        return sum(s.dz * s.rho_cp for s in slabs)

    def steady(slabs) -> float:
        return 1 / sum(s.dz / s.k for s in slabs)

    assert len(slab) == 5
    assert heat_capacity(slab) == pytest.approx(
        2 * heat_capacity(wall) + heat_capacity(roof)
    )
    exact = 2 * _exact(wall) + _exact(roof)
    assert abs(_solved(slab) - exact) < 0.1 * abs(exact)
    assert steady(slab) == pytest.approx(2 * steady(wall) + steady(roof), abs=1.0)


def test_two_sites_that_share_a_land_cover_keep_their_own_slab() -> None:
    config = SUEWSConfig.from_dict(sample_with({**EHC, **AREAS}))
    first = config.sites[0]
    second = first.model_copy(deep=True)
    second.gridiv = 2
    second.properties.land_cover = first.properties.land_cover
    config.sites.append(second)
    for site, wall in ((first, WOOL), (second, BOARD)):
        envelope = BuildingEnvelope(**_building([wall], CONCRETE_ROOF))
        site.properties.building_archetype.envelope = envelope

    resolved, _ = resolve_for_export(config)

    slabs = [s.properties.land_cover.bldgs.thermal_layers.k for s in resolved.sites]
    assert slabs[0] != slabs[1]


@pytest.mark.parametrize("given", [("wall", "roof"), ("wall",)], ids=" and ".join)
def test_a_slab_that_the_envelope_gives_is_not_called_missing(given) -> None:
    """No finding of any kind names it; without the roof it is an error as before."""
    envelope = {element: [_layer(WOOL)] for element in given}
    changes = {**EHC, **AREAS, PLACE: envelope, SLAB: ...}

    report = validate_config(sample_with(changes), mode="public", forcing="off")

    named = [i for i in report.issues if str(i.yaml_path).startswith(SLAB)]
    assert bool(named) is ("roof" not in given)
    assert report.is_valid is ("roof" in given)


@pytest.mark.parametrize("conductivity", [None, -1.0, math.nan])
def test_a_wrong_construction_is_the_only_error_without_a_slab(conductivity) -> None:
    wall = {**_layer(WOOL), "conductivity": conductivity}
    envelope = {"wall": [wall], "roof": [_layer(WOOL)]}

    errors = _errors({**EHC, **AREAS, PLACE: envelope, SLAB: ...})

    assert {path for path, _ in errors} == {f"{PLACE}.wall[0].conductivity"}


@pytest.mark.parametrize("slab", [{}, {SLAB: ...}], ids=["with a slab", "without"])
def test_a_wall_too_extreme_for_a_slab_stops_the_run(slab) -> None:
    wall = {**_layer(WOOL), "density": 1e200, "specific_heat_capacity": 1e200}
    envelope = {"wall": [wall], "roof": [_layer(WOOL)]}
    changes = {**EHC, **AREAS, PLACE: envelope, **slab}

    assert _errors(changes) == [(PLACE, "envelope_building_slab")]
    with pytest.raises(ValueError, match=r"computed for land_cover\.bldgs"):
        resolve_for_export(SUEWSConfig.from_dict(sample_with(changes)))


def test_a_slab_from_layers_assigned_as_mappings_is_the_same() -> None:
    building = _building(PAPER_WALLS["B1"], METAL_ROOF)
    config = SUEWSConfig.from_dict(sample_with({**EHC, **AREAS}))
    envelope = BuildingEnvelope()
    config.sites[0].properties.building_archetype.envelope = envelope
    for element, layers in building.items():
        texts = [{name: str(x) for name, x in layer.items()} for layer in layers]
        setattr(envelope, element, texts)

    assert _slab_of(config) == _slab_used({**AREAS, PLACE: building})


def test_the_slab_leaves_the_input_as_it_is() -> None:
    walls = PAPER_WALLS["B1"]
    changes = {**EHC, PLACE: _building(walls, METAL_ROOF), **AREAS}
    config = SUEWSConfig.from_dict(sample_with(changes))
    before = config.model_dump()

    _, report = resolve_for_export(config)

    assert config.model_dump() == before
    derived = [d for d in report.derived if d.relation_id == "envelope_building_slab"]
    assert {d.target_path: d.was_user_set for d in derived} == {
        f"{SLAB}.{name}": True for name in ("dz", "k", "rho_cp")
    }
    assert {d.source_paths for d in derived} == {(PLACE, *AREAS)}


def test_slab_reads_the_building_fraction() -> None:
    """Moving the building cover to paving stops derivation from the envelope."""
    changes = {**EHC, **AREAS, PLACE: _building([WOOL], [WOOL])}

    def derives_slab(fractions: dict) -> bool:
        config = SUEWSConfig.from_dict(sample_with({**changes, **fractions}))
        _, report = resolve_for_export(config)
        return any(
            d.relation_id == ENVELOPE_BUILDING_SLAB.relation_id for d in report.derived
        )

    assert derives_slab({})
    assert not derives_slab(NO_BUILDINGS)
    assert "sites.*.properties.land_cover.bldgs.sfr" in ENVELOPE_BUILDING_SLAB.reads


@pytest.mark.parametrize(
    "changes",
    [
        {PLACE: {"wall": [_layer(WOOL)]}},
        {PLACE: {"roof": [_layer(WOOL)]}},
        {PLACE: {"wall_by_height": [[_layer(WOOL)]] * 3}},
        {**SOLVED, PLACE: _building([WOOL], [WOOL])},
        {"model.physics.storage_heat": "ohm", PLACE: _building([WOOL], [WOOL])},
        {**NO_BUILDINGS, **AREAS, PLACE: _building([WOOL], [WOOL])},
    ],
    ids=["wall only", "roof only", "by height", "SPARTACUS", "ohm", "no buildings"],
)
def test_other_configurations_keep_their_slab(changes) -> None:
    assert _slab_used(changes) == _slab_used({})


def _errors(changes, second_site=None) -> list[tuple[str, str]]:
    config = sample_with(changes)
    if second_site is not None:
        config["sites"].append({**deepcopy(config["sites"][0]), "name": "B"})
        config["sites"][1]["gridiv"] = 2
        config = edit(config, second_site)
    report = validate_config(
        config, mode="public", forcing="off", science_fixes="suggest"
    )
    return [(i.yaml_path, i.rule_id) for i in report.errors]


@pytest.mark.parametrize("areas", [AREAS, dict.fromkeys(AREAS, ...)])
def test_a_site_without_buildings_still_gives_its_slab(areas) -> None:
    """The run reads the lists there as well, and takes none from the envelope."""
    changes = {**EHC, **NO_BUILDINGS, **areas, PLACE: _building([WOOL], [WOOL])}

    assert _errors(changes) == []
    assert {path for path, _ in _errors({**changes, SLAB: ...})} == {
        f"{SLAB}.{name}" for name in ("dz", "k", "rho_cp")
    }


@pytest.mark.parametrize("value", [..., None, 0.0, -100.0, "100 m2"])
@pytest.mark.parametrize("area", ["area_wall_external", "area_footprint"])
def test_an_area_that_is_no_area_stops_the_run(area, value) -> None:
    """The default of the schema is not used, with or without a slab beside it."""
    changes = {**EHC, PLACE: _building([WOOL], [WOOL]), f"{ARCHETYPE}.{area}": value}
    expected = [(f"{ARCHETYPE}.{area}", "envelope_building_slab")]

    for slab in ({}, {SLAB: ...}):
        assert _errors({**changes, **slab}) == expected
        config = SUEWSConfig.from_dict(sample_with({**changes, **slab}))
        with pytest.raises(ValueError, match=area):
            config.to_df_state()


@pytest.mark.parametrize("area", AREAS)
def test_an_area_left_out_is_still_left_out_of_a_saved_file(area, tmp_path) -> None:
    """Its default would count as given when the file is loaded again."""
    changes = {**EHC, PLACE: _building([WOOL], [WOOL]), **AREAS, area: ...}
    SUEWSConfig.from_dict(sample_with(changes)).to_yaml(str(tmp_path / "saved.yml"))
    saved = yaml.safe_load((tmp_path / "saved.yml").read_text(encoding="utf-8"))

    report = validate_config(saved, mode="public", forcing="off")

    assert [i.yaml_path for i in report.errors] == [area]


def test_each_site_needs_both_areas_of_its_own() -> None:
    changes = {**EHC, PLACE: _building([WOOL], [WOOL]), SLAB: ...}
    rule = "envelope_building_slab"

    assert _errors({**changes, **dict.fromkeys(AREAS, ...)}) == [
        (path, rule) for path in AREAS
    ]
    second = f"{ARCHETYPE}.area_footprint".replace("[0]", "[1]")
    assert _errors(changes, {second: 0.0}) == [(second, rule)]


def test_the_fix_for_unused_stebbs_values_keeps_what_the_slab_needs() -> None:
    """The sample has STEBBS off, so its other archetype values are set to null."""
    changes = {**EHC, **AREAS, PLACE: _building([WOOL], [WOOL]), SLAB: ...}

    report = validate_config(
        sample_with(changes), mode="public", forcing="off", accept=[ARCHETYPE]
    )

    assert report.is_valid, [i.message for i in report.errors]
    assert ARCHETYPE in {fix.yaml_path for fix in report.applied_fixes}
