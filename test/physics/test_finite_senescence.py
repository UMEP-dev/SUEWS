"""Senescence degree days (``sdd_id``) are finite numbers wherever they come in or go out.

A row of the rule table shows that validation refuses such a value. It cannot show
that a changed configuration is refused before anything is written or run, that a
good value arrives as it was given, or that the model reads it for the right surface
and grid. Values and surfaces take turns: the same function checks all three.
"""

import copy
import json

from conftest import TIMESTEPS_PER_DAY
import numpy as np
import pandas as pd
import pytest
import yaml

from supy import SUEWSSimulation
from supy._run_rust import (  # ruff: ignore[import-private-name]
    _grid_config_jsons,
    config_to_engine_yaml,
    run_suews_rust,
    run_suews_rust_multi,
)
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.type import Reference, RefValue

pytestmark = [
    pytest.mark.physics,
    pytest.mark.cfg,
    pytest.mark.contract(
        "C-VALID", "C-STRICT", "C-ERROR", "C-BIND", "C-ROUNDTRIP", "C-ISOLATION"
    ),
]

SURFACES = ("evetr", "dectr", "grass")
NAN, INF = float("nan"), float("inf")
REF = {"desc": "Finite senescence regression input"}
DAILY_SDD = {"evetr": "SDD_EveTr", "dectr": "SDD_DecTr", "grass": "SDD_Grass"}
_YAML_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


@pytest.fixture(scope="module")
def sample_dict(sample_yaml_path):
    """The raw sample mapping. READ-ONLY: tests deep-copy before editing."""
    return _yaml_load(sample_yaml_path.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def day_forcing(short_sample_sim):
    """One sample day of forcing. READ-ONLY: tests take ``.copy()`` slices."""
    return short_sample_sim().forcing.df.iloc[:TIMESTEPS_PER_DAY].copy()


def _yaml_load(text):
    return yaml.load(text, Loader=_YAML_LOADER)


def _field(data, surface, site=0):
    return data["sites"][site]["initial_states"][surface]["sdd_id"]


def _column(surface):
    return ("sdd_id", f"({SURFACES.index(surface)},)")


def _load(data, route, tmp_path):
    if route == "dict":
        return SUEWSConfig.from_dict(data)
    if route == "constructor":
        return SUEWSConfig(**data)
    path = tmp_path / "senescence.yml"
    path.write_text(yaml.dump(data, Dumper=_YAML_DUMPER), encoding="utf-8")
    return SUEWSConfig.from_yaml(str(path))


def _mutate(cfg, surface, value, mutation, site=0):
    """Change a loaded configuration, as a script can, with and without checks."""
    states = cfg.sites[site].initial_states
    state = getattr(states, surface)
    if mutation == "nested":
        state.sdd_id.value = value
    elif mutation == "typed":
        state.sdd_id = RefValue[float](value=value, ref=Reference(**REF))
    elif mutation == "scalar":
        state.sdd_id = value
    elif mutation == "mapping":
        state.sdd_id = {"value": value, "ref": REF.copy()}
    elif mutation == "copy":
        setattr(states, surface, state.model_copy(update={"sdd_id": value}))
    elif mutation == "construct":
        unchecked = RefValue[float].model_construct(value=value)
        state.__dict__["sdd_id"] = unchecked
    elif mutation == "unchecked":
        state.__dict__["sdd_id"] = value
    else:
        raise AssertionError(mutation)


@pytest.mark.parametrize(
    ("route", "wrapped", "surface", "value", "reason"),
    [
        ("dict", False, "evetr", NAN, "finite"),
        ("dict", True, "dectr", INF, "finite"),
        ("yaml", False, "grass", -INF, "finite"),
        ("yaml", True, "evetr", INF, "finite"),
        ("constructor", False, "dectr", -INF, "finite"),
        ("constructor", True, "grass", NAN, "finite"),
        ("dict", False, "dectr", True, "boolean"),
        ("dict", True, "grass", np.bool_(False), "boolean"),
        ("yaml", False, "evetr", False, "boolean"),
        ("yaml", True, "dectr", True, "boolean"),
        ("constructor", False, "grass", np.bool_(True), "boolean"),
        ("constructor", True, "evetr", False, "boolean"),
    ],
)
def test_a_value_that_is_no_finite_number_does_not_load(
    sample_dict, route, wrapped, surface, value, reason, tmp_path
):
    data = copy.deepcopy(sample_dict)
    given = {"value": value, "ref": REF.copy()} if wrapped else value
    data["sites"][0]["initial_states"][surface]["sdd_id"] = given
    with pytest.raises(ValueError, match=reason) as error:
        _load(data, route, tmp_path)
    assert f"initial_states.{surface}.sdd_id" in str(error.value)


@pytest.mark.parametrize(
    ("route", "bare"), [("dict", "evetr"), ("yaml", "dectr"), ("yaml", "grass")]
)
def test_a_finite_value_keeps_its_reference_and_its_form(
    sample_dict, route, bare, tmp_path
):
    """In all that is written, for a negative number, zero and a positive one."""
    start = SURFACES.index(bare)
    given = {
        surface: value
        if surface == bare
        else {"value": value, "ref": {"desc": f"Input for {surface}"}}
        for surface, value in zip(
            SURFACES[start:] + SURFACES[:start], (-450.0, 0.0, 12.5), strict=True
        )
    }
    data = copy.deepcopy(sample_dict)
    for surface, value in given.items():
        data["sites"][0]["initial_states"][surface]["sdd_id"] = copy.deepcopy(value)
    cfg = _load(data, route, tmp_path)
    path = tmp_path / "export.yml"
    cfg.to_yaml(str(path))
    written = [
        _yaml_load(config_to_engine_yaml(cfg)),
        json.loads(_grid_config_jsons(cfg)[1][0]),
        _yaml_load(path.read_text(encoding="utf-8")),
        _yaml_load(config_to_engine_yaml(SUEWSConfig.from_yaml(str(path)))),
    ]
    frame = cfg.to_df_state()
    for surface, value in given.items():
        assert [_field(document, surface) for document in written] == [value] * 4
        number = value if surface == bare else value["value"]
        assert frame.iloc[0][_column(surface)] == number


def test_a_value_left_out_is_zero(sample_dict):
    data = copy.deepcopy(sample_dict)
    for surface in SURFACES:
        data["sites"][0]["initial_states"][surface].pop("sdd_id", None)
    frame = SUEWSConfig.from_dict(data).to_df_state()
    assert [frame.iloc[0][_column(surface)] for surface in SURFACES] == [0.0] * 3


@pytest.mark.parametrize(
    ("surface", "value"), [("evetr", INF), ("dectr", -INF), ("grass", NAN)]
)
def test_a_state_table_with_such_a_value_is_refused(
    sample_config_loaded, surface, value
):
    """The message names the grid."""
    frame = sample_config_loaded.to_df_state()
    grid = frame.index[0]
    frame.loc[grid, _column(surface)] = value
    place = rf"gridiv={grid}\S*\.initial_states\.{surface}\.sdd_id"
    with pytest.raises(ValueError, match=f"{place}.*finite"):
        SUEWSConfig.from_df_state(frame)


@pytest.mark.parametrize(
    ("mutation", "surface", "value"),
    [
        ("nested", "evetr", NAN),
        ("typed", "dectr", INF),
        ("scalar", "grass", -INF),
        ("mapping", "evetr", INF),
        ("copy", "dectr", -INF),
        ("construct", "grass", NAN),
        ("unchecked", "evetr", None),
        ("unchecked", "dectr", {"bad": "number"}),
        ("unchecked", "grass", "not a number"),
    ],
)
def test_a_changed_configuration_is_refused_wherever_it_leaves(
    sample_config_loaded, mutation, surface, value, tmp_path
):
    cfg = sample_config_loaded.model_copy(deep=True)
    _mutate(cfg, surface, value, mutation)
    path = tmp_path / "must_not_write.yml"
    calls = {
        "dataframe": cfg.to_df_state,
        "engine_yaml": lambda: config_to_engine_yaml(cfg),
        "grid_json": lambda: _grid_config_jsons(cfg),
        "yaml_file": lambda: cfg.to_yaml(str(path)),
        "update_config": lambda: SUEWSSimulation().update_config(
            cfg, auto_load_forcing=False
        ),
    }
    for handoff, call in calls.items():
        with pytest.raises(ValueError, match=r"finite|needs a number") as error:
            call()
        message = str(error.value)
        assert "sites[0]" in message, handoff
        assert f"initial_states.{surface}.sdd_id" in message, handoff
    assert not path.exists()


def test_a_run_refuses_such_a_value_first(sample_config_loaded, day_forcing):
    """From a state table, and in a configuration changed after it was handed over."""
    forcing = day_forcing.iloc[:2].copy()
    cfg = sample_config_loaded.model_copy(deep=True)
    frame = cfg.to_df_state()
    frame.loc[frame.index[0], _column("grass")] = INF
    from_table, changed = SUEWSSimulation.from_state(frame), SUEWSSimulation()
    changed.update_config(cfg, auto_load_forcing=False)
    for sim in (from_table, changed):
        sim.update_forcing(forcing)
    _mutate(cfg, "grass", NAN, "nested")
    calls = {
        "state_table": lambda: from_table.run(n_jobs=1),
        "simulation": lambda: changed.run(end_date=forcing.index[-1], n_jobs=1),
        "single_runner": lambda: run_suews_rust(
            cfg, forcing, grid_id=cfg.sites[0].gridiv
        ),
        "multi_runner": lambda: run_suews_rust_multi(cfg, forcing),
    }
    for runner, call in calls.items():
        with pytest.raises(ValueError, match="finite") as error:
            call()
        assert "initial_states.grass.sdd_id" in str(error.value), runner


@pytest.mark.parametrize(
    ("surface", "value"), [("evetr", True), ("dectr", False), ("grass", np.bool_(True))]
)
def test_a_wrapped_value_refuses_a_boolean(sample_config_loaded, surface, value):
    """At once, as a number it would be 1 or 0, and also in a wrapper put in later."""
    cfg = sample_config_loaded.model_copy(deep=True)
    state = getattr(cfg.sites[0].initial_states, surface)
    for number in (state.sdd_id.value, -17.0):
        with pytest.raises(ValueError, match="boolean"):
            state.sdd_id.value = value
        assert state.sdd_id.value == number
        state.sdd_id = RefValue[float](value=-17.0, ref=Reference(**REF))
    state.sdd_id.value = 12.5
    assert state.sdd_id.value == pytest.approx(12.5)


@pytest.mark.parametrize("mutation", ["typed", "scalar", "nested", "mapping"])
def test_a_changed_value_is_written_and_read_back(sample_config_loaded, mutation):
    cfg = sample_config_loaded.model_copy(deep=True)
    values = dict(zip(SURFACES, (-450.0, 0.0, 12.5), strict=True))
    for surface, value in values.items():
        _mutate(cfg, surface, value, mutation)
    rebuilt = SUEWSConfig.from_df_state(cfg.to_df_state())
    for candidate in (cfg, rebuilt):
        data = _yaml_load(config_to_engine_yaml(candidate))
        for surface, value in values.items():
            field = _field(data, surface)
            assert (field["value"] if isinstance(field, dict) else field) == value
            if mutation in {"typed", "mapping"} and candidate is cfg:
                assert field["ref"] == REF


@pytest.fixture
def two_sites(sample_config_loaded):
    """The sample twice, as grids 71 and 19, in this order."""
    cfg = sample_config_loaded.model_copy(deep=True)
    second = cfg.sites[0].model_copy(deep=True)
    cfg.sites[0].gridiv, second.gridiv = 71, 19
    cfg.sites.append(second)
    return cfg


def test_each_site_keeps_its_own_values(two_sites):
    expected = {71: [-17.0, 0.0, 12.5], 19: [23.0, -21.0, 5.5]}
    for index, numbers in enumerate(expected.values()):
        for surface, value in zip(SURFACES, numbers, strict=True):
            _mutate(two_sites, surface, value, "mapping", site=index)
    # An export takes the number out of a mapping and leaves the mapping alone.
    dectr = two_sites.sites[1].initial_states.dectr
    exported = dectr.to_df_state(19).loc[19, _column("dectr")]
    assert exported == pytest.approx(-21.0)
    assert dectr.sdd_id == {"value": -21.0, "ref": REF}

    grids, documents = _grid_config_jsons(two_sites)
    rebuilt = SUEWSConfig.from_df_state(two_sites.to_df_state())
    assert grids == [site.gridiv for site in rebuilt.sites] == [71, 19]
    for document, site in zip(documents, rebuilt.sites, strict=True):
        for surface, value in zip(SURFACES, expected[site.gridiv], strict=True):
            assert _field(json.loads(document), surface)["value"] == value
            assert getattr(site.initial_states, surface).sdd_id.value == value

    _mutate(two_sites, "grass", NAN, "typed", site=1)
    for call in (
        two_sites.to_df_state,
        lambda: config_to_engine_yaml(two_sites),
        lambda: _grid_config_jsons(two_sites),
    ):
        with pytest.raises(ValueError, match=r"sites\[1\].*\.grass\.sdd_id"):
            call()


def test_the_model_starts_each_surface_from_its_own_value(
    sample_config_loaded, day_forcing
):
    """The first day of the sample leaves a negative start value apart from zero.

    A positive one is admitted too; the phenology may set it back on that day.
    """

    def daily(**values):
        cfg = sample_config_loaded.model_copy(deep=True)
        for surface in SURFACES:
            _mutate(cfg, surface, values.get(surface, 0.0), "nested")
        sim = SUEWSSimulation()
        sim.update_config(cfg, auto_load_forcing=False)
        sim.update_forcing(day_forcing.copy())
        output = sim.run(end_date=day_forcing.index[-1], n_jobs=1).df
        assert np.isfinite(output["SUEWS"][["QN", "QH", "QE", "QS"]].to_numpy()).all()
        return {
            surface: output["DailyState", DAILY_SDD[surface]] for surface in SURFACES
        }

    zero = daily()
    for changed in SURFACES:
        found = daily(**{changed: -17.0})
        differ = {
            surface for surface in SURFACES if not found[surface].equals(zero[surface])
        }
        assert differ == {changed}
    daily(evetr=12.5, dectr=12.5, grass=12.5)


def test_two_grids_run_together_as_each_does_alone(two_sites, day_forcing):
    for index, site in enumerate(two_sites.sites):
        for column, surface in enumerate(SURFACES):
            getattr(site.initial_states, surface).sdd_id.value = (
                -17.0 - 11 * index - column
            )
    combined, _, _ = run_suews_rust_multi(
        two_sites, day_forcing.copy(), serial_mode=True
    )
    assert set(combined.index.get_level_values("grid")) == {71, 19}
    for site in two_sites.sites:
        single = two_sites.model_copy(deep=True)
        single.sites = [site.model_copy(deep=True)]
        alone, _, _ = run_suews_rust_multi(single, day_forcing.copy(), serial_mode=True)
        pd.testing.assert_frame_equal(
            combined.xs(site.gridiv, level="grid"),
            alone.xs(site.gridiv, level="grid"),
            check_exact=True,
        )
