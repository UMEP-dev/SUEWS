"""Building and STEBBS values without a default: report, loader and state table."""

import copy

from edited_sample import sample_with
import pytest

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.site import ArchetypeProperties, StebbsProperties
from supy.data_model.validation.required_fields import DOC_REQUIRED_WHEN

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

STEBBS = "model.physics.stebbs"
ARCHETYPE = "sites[0].properties.building_archetype"
BLOCK = "sites[0].properties.stebbs"
BLOCKS = {"ArchetypeProperties": ARCHETYPE, "StebbsProperties": BLOCK}
PATHS = [
    f"{block}.{name}"
    for model, block in BLOCKS.items()
    for name in DOC_REQUIRED_WHEN[model]
]
#: Every choice with which STEBBS reads more.
EVERYTHING = {
    f"{STEBBS}.enabled": True,
    f"{STEBBS}.capacitance": "parameterise",
    f"{BLOCK}.internal_shading": 2,
    f"{BLOCK}.reduction_factor_shading": 0.4,
    f"{BLOCK}.temperature_threshold_shading": 24.0,
    f"{BLOCK}.radiation_threshold_shading": 200.0,
}
#: These follow from each other, so another one is asked for only once they are given.
DECIDING = {
    f"{ARCHETYPE}.ratio_window_to_wall",
    f"{ARCHETYPE}.max_power_heating_system_air",
    f"{ARCHETYPE}.max_power_heating_system_water",
    f"{BLOCK}.max_power_cooling_system_air",
}


def _errors(data):
    report = validate_config(copy.deepcopy(data), mode="dev", forcing="off")
    return [issue.message for issue in report.errors]


def _refusal(data):
    with pytest.raises(ValueError) as refused:
        SUEWSConfig.from_dict(copy.deepcopy(data))
    return str(refused.value)


def _names(path):
    return path.rpartition(".")[2]


def _is_named(name, text):
    """``thickness_wall`` is not named by ``thickness_wall_outer``."""
    return name in text.replace(",", " ").replace(".", " ").split()


def _elements(*elements):
    kinds = ("thickness", "conductivity", "density", "specific_heat_capacity")
    return [f"{ARCHETYPE}.{kind}_{element}" for element in elements for kind in kinds]


def test_no_field_that_describes_a_building_has_a_default():
    assert len(PATHS) == 70
    for model in (ArchetypeProperties, StebbsProperties):
        empty = model()
        for name in DOC_REQUIRED_WHEN[model.__name__]:
            assert getattr(empty, name) is None, name


@pytest.mark.parametrize("path", PATHS, ids=_names)
def test_a_value_that_stebbs_reads_is_asked_for_by_name(path):
    data = sample_with({**EVERYTHING, path: ...})
    errors = [text for text in _errors(data) if _is_named(_names(path), text)]
    assert errors
    # Nothing else is reported: rules that compare the value wait for it.
    assert len(errors) == len(_errors(data))
    assert _is_named(_names(path), _refusal(data))


@pytest.mark.parametrize("written", [..., None, {"value": None}])
def test_values_are_asked_for_together_and_only_with_stebbs(written):
    missing = dict.fromkeys(set(PATHS) - DECIDING, written)
    data = sample_with({**EVERYTHING, **missing})
    report, refusal = "\n".join(_errors(data)), _refusal(data)
    for path in missing:
        # Loading stops at the first block with a fault in its own values.
        assert _is_named(_names(path), report), path
    assert any(_is_named(_names(path), refusal) for path in missing)

    without = {**dict.fromkeys(PATHS, written), f"{STEBBS}.enabled": False}
    data = sample_with({**EVERYTHING, **without})
    assert _errors(data) == []
    SUEWSConfig.from_dict(data).validate_for_engine()


NOT_READ = {
    "a building without windows": (
        {f"{ARCHETYPE}.ratio_window_to_wall": 0.0},
        [
            *_elements("window"),
            f"{ARCHETYPE}.emissivity_window_external",
            f"{ARCHETYPE}.absorptivity_window_external",
            f"{ARCHETYPE}.transmissivity_window_external",
        ],
    ),
    "a building without walls": (
        {f"{ARCHETYPE}.ratio_window_to_wall": 1.0, f"{STEBBS}.capacitance": "default"},
        [
            *_elements("wall"),
            f"{ARCHETYPE}.emissivity_wall_external",
            f"{ARCHETYPE}.absorptivity_wall_external",
        ],
    ),
    "a given split of the heat capacity": (
        {f"{STEBBS}.capacitance": "provided"},
        _elements("wall_outer", "roof_outer"),
    ),
    "no power": (
        dict.fromkeys(DECIDING - {f"{ARCHETYPE}.ratio_window_to_wall"}, 0.0),
        [
            f"{ARCHETYPE}.setpoint_temperature_heating_air",
            f"{ARCHETYPE}.setpoint_temperature_cooling_air",
            f"{BLOCK}.efficiency_heating_system_air",
            f"{BLOCK}.efficiency_cooling_system_air",
            f"{BLOCK}.efficiency_heating_system_water",
        ],
    ),
    "setpoints from profiles": (
        {f"{STEBBS}.setpoint": "scheduled"},
        [
            f"{ARCHETYPE}.setpoint_temperature_heating_air",
            f"{ARCHETYPE}.setpoint_temperature_cooling_air",
        ],
    ),
    "no shading": (
        {f"{BLOCK}.internal_shading": 0},
        [
            f"{BLOCK}.reduction_factor_shading",
            f"{BLOCK}.temperature_threshold_shading",
            f"{BLOCK}.radiation_threshold_shading",
        ],
    ),
    "shading that is always on": (
        {f"{BLOCK}.internal_shading": 1},
        [
            f"{BLOCK}.temperature_threshold_shading",
            f"{BLOCK}.radiation_threshold_shading",
        ],
    ),
}


@pytest.mark.parametrize("written", [..., None, {"value": None}])
@pytest.mark.parametrize(("choice", "unread"), NOT_READ.values(), ids=NOT_READ)
def test_a_value_that_this_run_does_not_read_may_be_missing(choice, unread, written):
    data = sample_with({**EVERYTHING, **choice, **dict.fromkeys(unread, written)})
    assert _errors(data) == []
    SUEWSConfig.from_dict(data).validate_for_engine()


@pytest.mark.parametrize("model", [ArchetypeProperties, StebbsProperties])
def test_a_missing_value_stays_missing_through_the_state_table(model):
    """The table holds NaN for it, and reading it back finds no number either."""
    state = model().to_df_state(1)
    assert state.isna().to_numpy().sum() >= len(DOC_REQUIRED_WHEN[model.__name__])
    after = model.from_df_state(state, 1)
    for name in DOC_REQUIRED_WHEN[model.__name__]:
        assert getattr(after, name) is None, name
