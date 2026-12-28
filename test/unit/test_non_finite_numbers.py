"""A NaN or an infinity is refused where an empty value is.

A YAML file may write ``.nan`` and ``.inf``, and a number field takes both. JSON has
neither, so the engine is given a null for each. ``suews validate`` used to pass such a
file, and the run then stopped.
"""

from __future__ import annotations

import json

from edited_sample import sample_with
import pytest

from supy._run_rust import _grid_config_jsons  # ruff: ignore[import-private-name]
from supy.data_model import SUEWSConfig
from supy.data_model.validation import validate_config

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

NAN = float("nan")
INFINITY = float("inf")
SITE = "sites[0].properties"
COVER = f"{SITE}.land_cover"


def _errors(changes):
    report = validate_config(sample_with(changes), forcing="off")
    return [(issue.yaml_path, issue.code) for issue in report.errors]


@pytest.mark.parametrize("value", [NAN, INFINITY, -INFINITY])
@pytest.mark.parametrize(
    "path",
    [
        pytest.param(f"{SITE}.conductance.g_max", id="conductance"),
        pytest.param(f"{COVER}.paved.ohm_coef.summer_dry.a2", id="storage heat"),
        pytest.param(f"{COVER}.bldgs.wet_threshold", id="field with a default"),
        pytest.param(f"{COVER}.bsoil.state_limit", id="never null, no bare soil"),
        pytest.param(f"{SITE}.anthropogenic_emissions.heat.qf_a.holiday", id="day"),
        pytest.param("sites[0].initial_states.dectr.tsfc", id="initial state"),
        # A rule of its own refuses this one.
        pytest.param(f"{SITE}.z", id="height"),
    ],
)
def test_a_number_that_the_run_needs_is_finite(path, value):
    assert _errors({path: value}) == [(path, "value.not_finite")]
    assert _errors({path: {"value": value}}) == [(path, "value.not_finite")]


def test_each_such_number_is_reported():
    paths = [f"{SITE}.conductance.g_max", f"{COVER}.bldgs.wet_threshold"]
    assert _errors(dict.fromkeys(paths, NAN)) == [
        (path, "value.not_finite") for path in paths
    ]


@pytest.mark.parametrize("value", [NAN, INFINITY, -INFINITY])
def test_irrigation_coefficients_need_finite_numbers_only_when_read(value):
    paths = [
        f"{COVER}.{surface}.{field}"
        for surface in ("evetr", "dectr", "grass")
        for field in ("ie_a", "ie_m")
    ]
    changes = dict.fromkeys(paths, value)
    assert _errors(changes) == []
    changes[f"{SITE}.irrigation.daywat.monday"] = 1.0
    assert sorted(_errors(changes)) == sorted(
        (path, "value.not_finite") for path in paths
    )
    changes["model.physics.water_use"] = "observed"
    assert _errors(changes) == []


@pytest.mark.parametrize("null", [None, {"value": None}])
def test_irrigation_coefficient_refuses_explicit_null(null):
    path = f"{COVER}.evetr.ie_a"
    for schedule in ({}, {f"{SITE}.irrigation.daywat.monday": 1}):
        assert (path, "field.needed_by_scheme") in _errors({**schedule, path: null})


@pytest.mark.parametrize(
    "path",
    [
        pytest.param(f"{SITE}.irrigation.ie_end", id="no irrigation"),
        pytest.param(f"{COVER}.evetr.soil_depth", id="no evergreen trees"),
        pytest.param(f"{SITE}.anthropogenic_emissions.heat.ah_min.holiday", id="method"),
        pytest.param(
            f"{SITE}.vertical_layers.walls[0].wall_specular_frac", id="no SPARTACUS"
        ),
    ],
)
def test_a_number_that_the_run_does_without_is_left_alone(path):
    assert _errors({path: None}) == []
    assert _errors({path: NAN}) == []
    assert _errors({path: INFINITY}) == []


@pytest.mark.parametrize("number", [NAN, INFINITY])
def test_the_engine_is_given_a_null_for_it(number):
    """JSON would spell a plain NaN as a text, which the engine refuses."""
    path = f"{COVER}.evetr.soil_depth"
    for written in (number, {"value": number}):
        config = SUEWSConfig.from_dict(sample_with({path: written}))
        [text] = _grid_config_jsons(config)[1]
        assert "NaN" not in text
        assert "Infinity" not in text
        given = json.loads(text)["sites"][0]["properties"]["land_cover"]["evetr"]
        assert given["soil_depth"] in (None, {"value": None}, {})
        assert not validate_config(config, forcing="off").errors


@pytest.mark.parametrize("number", [NAN, INFINITY])
@pytest.mark.parametrize(
    "path",
    [
        f"{SITE}.conductance.g_max",
        f"{COVER}.paved.state_limit",
        f"{COVER}.paved.ohm_coef.summer_dry.a2",
    ],
)
def test_a_loaded_model_is_reported_too(path, number):
    for written in (number, {"value": number}):
        config = SUEWSConfig.from_dict(sample_with({path: written}))
        errors = validate_config(config, forcing="off").errors
        assert [(issue.yaml_path, issue.code) for issue in errors] == [
            (path, "value.not_finite")
        ]
