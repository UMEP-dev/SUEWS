"""The heights declared on the model against the checks that use them today.

``SiteProperties.value_uses`` declares what the forcing height is held against. The
registered checks give a verdict only. So the forcing height is put just below and
just above each declared value, where the verdict has to change.

Both work the roughness out with ``computed_roughness_heights``. That it agrees with
the model is tested in ``test/physics/test_*_roughness.py``, not here.
"""

from __future__ import annotations

from collections.abc import Iterator
from copy import deepcopy
import itertools
import math
from typing import Any

from edited_sample import edit, in_plain_numbers, sample_with
import pytest
from validator_field_reads import plain_context

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.catalogue.rules_core import RulesRegistry
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.rules.site_kernels import (
    SMALLEST_ROUGHNESS_LENGTH,
    computed_roughness_heights,
)
from supy.data_model.validation.saved_state import saved_facts, with_saved_states
from supy.data_model.validation.value_uses import Outcome, RunValues

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"
_TREE_HEIGHT = f"{COVER}.dectr.height_deciduous_tree"
_TREE_START = "sites[0].initial_states.dectr.porosity_id"
Z = f"{SITE}.z"
PHYSICS = "model.physics"
SURFACES = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")


def _cover(**fractions: float) -> dict[str, float]:
    return {f"{COVER}.{name}.sfr": fractions.get(name, 0.0) for name in SURFACES}


def _heights(bldgs: float, evetr: float, dectr: float) -> dict[str, float]:
    return {
        f"{COVER}.bldgs.bldgh": bldgs,
        f"{COVER}.bldgs.faibldg": 0.02 * bldgs,
        f"{COVER}.evetr.height_evergreen_tree": evetr,
        f"{COVER}.evetr.fai_evergreen_tree": 0.3,
        f"{COVER}.dectr.height_deciduous_tree": dectr,
        f"{COVER}.dectr.fai_deciduous_tree": 0.2,
    }


def _porosity(
    start: float, lowest: float, highest: float, lai_max: float = 5.5
) -> dict[str, float]:
    return {
        "sites[0].initial_states.dectr.porosity_id": start,
        f"{COVER}.dectr.porosity_min_deciduous": lowest,
        f"{COVER}.dectr.porosity_max_deciduous": highest,
        f"{COVER}.dectr.lai.lai_min": 1.0,
        f"{COVER}.dectr.lai.lai_max": lai_max,
    }


COVERS = {
    "sample": {},
    "city": _cover(paved=0.4, bldgs=0.4, evetr=0.05, dectr=0.05, grass=0.1),
    "buildings_only": _cover(paved=0.3, bldgs=0.7),
    "all_buildings": _cover(bldgs=1.0),
    "trees_only": _cover(evetr=0.15, dectr=0.45, grass=0.4),
    # The profile in the roughness sublayer starts at a porosity in between.
    "few_trees": _cover(paved=0.794, evetr=0.1, dectr=0.106),
    "dense": _cover(paved=0.05, bldgs=0.25, dectr=0.7),
    # The plan area reaches the upper limit of the profile at a porosity in between.
    "denser": _cover(paved=0.1, bldgs=0.3, dectr=0.6),
    "deciduous_only": _cover(dectr=1.0),
    "open": _cover(paved=0.2, grass=0.5, water=0.3),
}
HEIGHTS = {
    "tall_buildings": _heights(30.0, 12.0, 8.0),
    "low_deciduous": _heights(5.0, 30.0, 3.0),
    "low": _heights(1.5, 1.0, 1.2),
    "tall_trees": _heights(5.0, 30.0, 30.0),
}
POROSITIES = {
    "wide": _porosity(0.9, 0.1, 0.9),
    "narrow": _porosity(0.3, 0.5, 0.6),
    "constant_leaves": _porosity(0.7, 0.2, 0.6, lai_max=1.0),
    # The run itself stays within 0.1 to 0.9.
    "beyond_the_run": _porosity(0.0, 0.0, 1.0),
    # Only the lower limit makes the roughness length zero without other surfaces.
    "dense_in_leaf": _porosity(0.0, 0.2, 0.6),
}


def _documents(cover: str, **options: str) -> Iterator[tuple[str, dict[str, Any]]]:
    """Yield a configuration for each kind of buildings and trees on a land cover."""
    physics = {f"{PHYSICS}.{name}": value for name, value in options.items()}
    base = normalise_config(sample_with(COVERS[cover] | physics)).data
    plain = in_plain_numbers(base["sites"])
    trees = plain[0]["properties"]["land_cover"]["dectr"]["sfr"] > 0.0
    for heights, porosity in itertools.product(
        HEIGHTS, POROSITIES if trees else ["wide"]
    ):
        document = base | {"sites": deepcopy(plain)}
        yield (
            f"{heights} {porosity}",
            edit(document, HEIGHTS[heights] | POROSITIES[porosity]),
        )


def _declared(document: Any, result: str, saved: Any = None) -> Outcome:
    return RunValues(document, files=saved_facts(saved, None)).outcome(
        f"{SITE}@{result}"
    )


def _findings(
    rule: str, document: dict[str, Any], z: float | None = None
) -> list[tuple[str, str]]:
    """Return the severity and message of what a registered check finds."""
    if z is not None:
        site, *others = document["sites"]
        properties = site["properties"] | {"z": z}
        sites = [site | {"properties": properties}, *others]
        document = {**document, "sites": sites}
    found = RulesRegistry.rules[rule](plain_context(document))
    return [(finding.status, finding.message) for finding in found]


def _around(limit: float) -> tuple[float, float]:
    return limit * (1.0 - 1e-6), limit * (1.0 + 1e-6)


# --- the same values as the present checks -----------------------------------


@pytest.fixture
def where_the_run_stops(monkeypatch):
    """Ask no more of the forcing height than the run does, as the present checks do."""
    ratio = "supy.data_model.validation.rules.canopy_kernels.LOWEST_HEIGHT_RATIO"
    monkeypatch.setattr(ratio, math.exp(0.001))


@pytest.mark.parametrize("cover", COVERS)
@pytest.mark.parametrize(
    ("method", "frontal"),
    [
        ("variable", "observed"),
        ("macdonald", "observed"),
        ("macdonald", "modelled"),
        ("lambdap_dependent", "observed"),
    ],
)
@pytest.mark.usefixtures("where_the_run_stops")
def test_the_computed_limit_is_where_the_check_changes(cover, method, frontal):
    rule = "forcing_height_above_computed_roughness"
    options = {"roughness_length_momentum": method, "frontal_area_index": frontal}
    for name, document in _documents(cover, **options):
        below, above = _around(_declared(document, "computed_forcing_height").value)
        found = _findings(rule, document, below)
        assert [status for status, _ in found] == ["ERROR"], name
        assert _findings(rule, document, above) == [], name


def test_the_roughness_length_is_zero_where_the_check_refuses():
    refused = {}
    for cover in COVERS:
        for name, document in _documents(cover, roughness_length_momentum="macdonald"):
            smallest = _declared(document, "smallest_roughness_length").value
            found = _findings("macdonald_roughness_length", document)
            refused[cover, name] = bool(found)
            assert bool(found) == (smallest < SMALLEST_ROUGHNESS_LENGTH), (cover, name)
    assert set(refused.values()) == {True, False}


@pytest.mark.parametrize("heights", HEIGHTS)
def test_the_roughness_length_is_the_smallest_the_trees_can_reach(heights):
    trees = _cover(dectr=1.0) | HEIGHTS[heights] | POROSITIES["dense_in_leaf"]
    options = {f"{PHYSICS}.roughness_length_momentum": "macdonald"}
    document = normalise_config(sample_with(trees | options)).data
    at_each = [
        computed_roughness_heights(
            3,
            {name: float(name == "dectr") for name in SURFACES},
            dict.fromkeys(("bldgs", "evetr", "dectr"), trees[_TREE_HEIGHT]),
            dict.fromkeys(("bldgs", "evetr", "dectr"), 0.2),
            {"bldgs": 1.0, "evetr": 1.0, "dectr": 1.0 - porosity},
        )[1]
        for porosity in (0.0, 0.2, 0.6)
    ]
    # Zero at the start only, so neither the largest nor a later one will do.
    assert at_each[0] < SMALLEST_ROUGHNESS_LENGTH < min(at_each[1:])
    smallest = _declared(document, "smallest_roughness_length").value
    assert smallest < SMALLEST_ROUGHNESS_LENGTH
    later = edit(document, {_TREE_START: 0.3})
    found = _declared(later, "smallest_roughness_length").value
    assert found == pytest.approx(at_each[1])


def test_the_roughness_length_of_a_sparse_site_is_smallest_without_leaves():
    site = _cover(paved=0.9, dectr=0.1) | _heights(10.0, 10.0, 10.0)
    options = {f"{PHYSICS}.roughness_length_momentum": "macdonald"}
    found = [
        _declared(
            normalise_config(sample_with(site | options | porosity)).data,
            "smallest_roughness_length",
        ).value
        for porosity in (
            _porosity(0.5, 0.2, 0.8),
            _porosity(0.8, 0.2, 0.8, lai_max=1.0),
            _porosity(0.5, 0.2, 0.8, lai_max=1.0),
        )
    ]
    assert found[0] == pytest.approx(found[1])
    assert found[1] < found[2]


@pytest.mark.parametrize(
    ("start", "lowest", "highest", "lai_max", "reached"),
    [
        (0.3, 0.2, 0.6, 5.5, (0.2, 0.6)),
        (0.3, 0.0, 1.0, 5.5, (0.1, 0.9)),
        # The upper limit counts where the two are the wrong way round.
        (0.4, 0.8, 0.3, 5.5, (0.3, 0.3)),
        # Leaves that do not change only bring the start within the limits.
        (0.3, 0.2, 0.6, 1.0, (0.3, 0.3)),
        (0.7, 0.2, 0.6, 1.0, (0.6, 0.6)),
        (0.0, 0.0, 1.0, 1.0, (0.1, 0.1)),
        (0.3, 0.2, 0.6, 0.5, (0.3, 0.3)),
    ],
)
def test_the_porosity_reaches_what_the_run_allows(
    start, lowest, highest, lai_max, reached
):
    document = normalise_config(
        sample_with(_porosity(start, lowest, highest, lai_max))
    ).data
    values = RunValues(document)
    assert reached == tuple(
        values.outcome(f"{COVER}.dectr@porosity.{end}").value
        for end in ("lowest", "highest")
    )


@pytest.mark.parametrize("cover", COVERS)
@pytest.mark.parametrize("method", ["hf08", "variable", "most"])
def test_the_canopy_height_is_where_the_check_changes(cover, method):
    for name, document in _documents(cover, roughness_sublayer=method):
        canopy = _declared(document, "canopy_height")
        assert method != "most" or canopy.state == "off", name
        # Today the check also refuses a height below the mean building height.
        mean = RunValues(document).outcome(f"{COVER}.bldgs@height")
        limits = [found.value for found in (canopy, mean) if found.state == "value"]
        for z, expected in zip(_around(max(limits, default=0.0)), (1, 0), strict=True):
            found = _findings("forcing_height", document, z or 0.01)
            errors = [message for status, message in found if status == "ERROR"]
            assert len(errors) == (expected if limits else 0), name


STEBBS = {f"{PHYSICS}.stebbs.enabled": True}
NET_RADIATION = f"{PHYSICS}.net_radiation"
SPARTACUS = {NET_RADIATION: "ldown_ss_air"}
FACETS = {NET_RADIATION: "ldown_air", f"{PHYSICS}.storage_heat": "ehc"}
ARCHETYPE = f"{SITE}.building_archetype.archetype_height"
LAYERS = f"{SITE}.vertical_layers.height"


@pytest.mark.parametrize("fraction", [0.2, 0.349, 0.35, 0.5])
@pytest.mark.parametrize(
    ("edits", "tallest"),
    [
        ({}, None),
        # Not read without STEBBS and SPARTACUS.
        ({ARCHETYPE: 40.0, LAYERS: [0.0, 15.0, 50.0]}, None),
        (STEBBS | {ARCHETYPE: 40.0}, 40.0),
        (STEBBS | {ARCHETYPE: 10.0}, None),
        # The storage heat of the facets reads the layers, but not for the wind.
        (FACETS | {LAYERS: [0.0, 15.0, 90.0]}, None),
        (SPARTACUS | {LAYERS: [0.0, 15.0, 50.0]}, 50.0),
        (SPARTACUS | {LAYERS: [0.0, 15.0, 50.0, 0.0]}, 50.0),
        ({NET_RADIATION: "ldown_ss_observed", LAYERS: [0.0, 50.0]}, 50.0),
        ({NET_RADIATION: "ldown_ss_cloud", LAYERS: [0.0, 50.0]}, 50.0),
        (STEBBS | SPARTACUS | {ARCHETYPE: 60.0, LAYERS: [0.0, 50.0]}, 60.0),
    ],
)
def test_the_usual_heights_are_where_the_check_warns(edits, tallest, fraction):
    base = {f"{PHYSICS}.roughness_sublayer": "most", f"{COVER}.bldgs.bldgh": 20.0}
    cover = _cover(paved=1.0 - fraction, bldgs=fraction)
    document = normalise_config(sample_with(base | cover | edits)).data
    assert _declared(document, "taller_building").value == tallest
    for name, height, text in (("mean", 20.0, "mean"), ("tallest", tallest, "max")):
        for end, side in (("lowest", 0), ("highest", 1)):
            if (name, end) == ("tallest", "highest"):
                continue
            usual = _declared(document, f"usual_height.above_{name}.{end}")
            if height is None:
                assert usual.state == "off"
                continue
            sides = _around(usual.value)
            warned = [
                any(
                    status == "WARNING" and f"* {text} building height" in message
                    for status, message in _findings("forcing_height", document, z)
                )
                for z in sides
            ]
            assert warned == [side == 0, side == 1]


@pytest.mark.usefixtures("where_the_run_stops")
def test_the_limit_with_given_roughness_is_where_the_check_changes():
    document = normalise_config(sample_with({})).data
    below, above = _around(_declared(document, "forcing_height_limit").value)
    rule = "forcing_height_above_roughness"
    assert len(_findings(rule, document, below)) == 1
    assert _findings(rule, document, above) == []
    assert _declared(document, "computed_forcing_height").state == "off"


@pytest.mark.parametrize(
    ("method", "limit", "porosities"),
    [
        ("fixed", "forcing_height_limit", ()),
        ("lambdap_dependent", "computed_forcing_height", (0.2, 0.4, 0.8)),
    ],
)
def test_the_friction_velocity_is_at_most_0_3_of_the_wind(method, limit, porosities):
    edits = {f"{PHYSICS}.roughness_length_momentum": method}
    edits |= COVERS["dense"] | HEIGHTS["tall_buildings"] | _porosity(0.4, 0.2, 0.8)
    lowest = _declared(normalise_config(sample_with(edits)).data, limit).value
    roughness = [
        computed_roughness_heights(
            4,
            {name: COVERS["dense"][f"{COVER}.{name}.sfr"] for name in SURFACES},
            {"bldgs": 30.0, "evetr": 12.0, "dectr": 8.0},
            dict.fromkeys(("bldgs", "evetr", "dectr"), 0.0),
            {"bldgs": 1.0, "evetr": 1.0, "dectr": 1.0 - porosity},
        )
        for porosity in porosities
    ] or [(14.2, 1.9)]
    neutral = [0.4 / math.log((lowest - zdm) / z0m) for zdm, z0m in roughness]
    assert max(neutral) == pytest.approx(0.3, abs=0.001)


@pytest.mark.parametrize(
    ("method", "worked_out"),
    [
        ("fixed", {"forcing_height_limit"}),
        ("variable", {"computed_forcing_height"}),
        ("macdonald", {"computed_forcing_height", "smallest_roughness_length"}),
        ("lambdap_dependent", {"computed_forcing_height"}),
    ],
)
def test_each_method_works_out_its_own_limits(method, worked_out):
    options = {f"{PHYSICS}.roughness_length_momentum": method}
    document = normalise_config(sample_with(options)).data
    limits = (
        "forcing_height_limit",
        "computed_forcing_height",
        "smallest_roughness_length",
    )
    states = {name: _declared(document, name).state for name in limits}
    assert states == {name: "value" if name in worked_out else "off" for name in limits}


# --- where values come from, and what is missing -----------------------------


@pytest.mark.usefixtures("where_the_run_stops")
def test_a_continued_run_starts_from_the_saved_porosity():
    documents = dict(_documents("dense", roughness_length_momentum="variable"))
    document = documents["tall_buildings constant_leaves"]
    grid = document["sites"][0]["gridiv"]
    saved = {grid: {"dectr": {"porosity_id": 0.3}}}
    limit = _declared(document, "computed_forcing_height", saved).value
    assert limit != _declared(document, "computed_forcing_height").value
    rule = "forcing_height_above_computed_roughness"
    below, above = _around(limit)
    judged = with_saved_states(document, saved)
    assert len(_findings(rule, judged, below)) == 1
    assert _findings(rule, judged, above) == []
    missing = _declared(document, "computed_forcing_height", {grid: {}})
    assert missing.blocked_by == ("sites[0].initial_states.dectr.porosity_id",)


@pytest.mark.parametrize(
    ("result", "edits", "blocked_by"),
    [
        ("canopy_height", {f"{COVER}.bldgs.bldgh": None}, f"{COVER}.bldgs.bldgh"),
        (
            "computed_forcing_height",
            {f"{COVER}.dectr.fai_deciduous_tree": None},
            f"{COVER}.dectr.fai_deciduous_tree",
        ),
        (
            "taller_building",
            SPARTACUS | {LAYERS: [0.0, None]},
            LAYERS,
        ),
        (
            "computed_forcing_height",
            {f"{COVER}.paved.sfr": None},
            f"{COVER}.paved.sfr",
        ),
    ],
)
def test_what_is_missing_is_named(result, edits, blocked_by):
    base = {f"{PHYSICS}.roughness_length_momentum": "macdonald"}
    document = normalise_config(sample_with(base | edits)).data
    found = _declared(document, result)
    assert (found.state, found.blocked_by) == ("blocked", (blocked_by,))


def test_what_covers_no_ground_is_not_missing():
    edits = _heights(30.0, 12.0, 8.0) | _cover(paved=0.6, bldgs=0.4)
    trees = {
        f"{COVER}.evetr.height_evergreen_tree": None,
        f"{COVER}.dectr.height_deciduous_tree": None,
        f"{COVER}.dectr.porosity_max_deciduous": None,
    }
    document = normalise_config(sample_with(edits | trees)).data
    assert _declared(document, "canopy_height").value == pytest.approx(30.0)


def test_a_frontal_area_the_method_does_not_use_is_not_missing():
    edits = {
        f"{PHYSICS}.roughness_length_momentum": "variable",
        f"{COVER}.bldgs.faibldg": None,
        f"{COVER}.dectr.fai_deciduous_tree": None,
    }
    document = normalise_config(sample_with(edits)).data
    assert _declared(document, "computed_forcing_height").state == "value"


def test_a_loaded_configuration_gives_what_its_document_gives():
    for method in ("macdonald", "fixed"):
        document = sample_with({f"{PHYSICS}.roughness_length_momentum": method})
        written = RunValues(normalise_config(document).data)
        loaded = RunValues(SUEWSConfig(**document))
        for pattern in written.graph.uses:
            address = pattern.replace(".*", "[0]")
            assert loaded.outcome(address) == written.outcome(address), address
