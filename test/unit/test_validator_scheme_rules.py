"""Building layers and combinations of schemes: one judge everywhere.

The report, the loader and the engine handoff ask the same catalogue rules, so
each fault below is refused by all three, with the words and place of the rule.
"""

from edited_sample import sample_with
import pytest

from supy import validate_config
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.type import RefValue

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

SITE = "sites[0].properties"
LAYERS = f"{SITE}.vertical_layers"
PHYSICS = "model.physics"
SPARTACUS = {f"{PHYSICS}.net_radiation": {"spartacus": {"ldown": "air"}}}
EHC = {f"{PHYSICS}.storage_heat": "ehc"}
NO_BUILDINGS = {
    f"{SITE}.land_cover.paved.sfr": 0.81,
    f"{SITE}.land_cover.bldgs.sfr": 0.0,
    f"{LAYERS}.building_frac": [0.0, 0.0, 0.0],
    f"{LAYERS}.building_scale": [0.0, 0.0, 0.0],
}

DYOHM = {
    f"{PHYSICS}.storage_heat": "dyohm_building",
    f"{PHYSICS}.ohm_inc_qf": "exclude",
    f"{SITE}.lambda_c": 1.2,
}

# schemes, faults, rule, and a part of its message
REFUSED = {
    "observed storage heat under SPARTACUS": (
        {**SPARTACUS, **EHC},
        {f"{PHYSICS}.storage_heat": "observed"},
        "option_dependencies",
        "storage_heat: observed",
    ),
    "STEBBS heat without STEBBS storage heat": (
        {f"{PHYSICS}.stebbs.enabled": True, **SPARTACUS, **EHC},
        {f"{PHYSICS}.emissions": "stebbs"},
        "option_dependencies",
        "storage_heat",
    ),
    "no frontal area for the chosen roughness sublayer": (
        {f"{PHYSICS}.roughness_sublayer": "variable"},
        {f"{SITE}.land_cover.bldgs.faibldg": None},
        "rsl_building_frontal_area",
        "faibldg",
    ),
    "no material layers for DyOHM": (
        DYOHM,
        {f"{SITE}.land_cover.bldgs.thermal_layers.k": None},
        "dyohm_storage_inputs",
        "thermal_layers.k",
    ),
    "buildings above the layers": (
        {**SPARTACUS, **EHC},
        {f"{LAYERS}.height": [0.0, 10.0, 15.0, 20.0]},
        "spartacus_geometry",
        "bldgh",
    ),
    "too few layer fractions": (
        {**SPARTACUS, **EHC},
        {f"{LAYERS}.veg_ext": [0.5, 0.5]},
        "vertical_layer_dimensions",
        "veg_ext",
    ),
    "NaN in the layer fractions": (
        {**SPARTACUS, **EHC},
        {f"{LAYERS}.building_frac": [0.3, 0.3, float("nan")]},
        "vertical_layer_dimensions",
        "must be a finite number",
    ),
    "SPARTACUS streams": (
        {**SPARTACUS, **EHC},
        {f"{SITE}.spartacus.n_stream_lw_urban": 0},
        "spartacus_inputs_present",
        "n_stream_lw_urban",
    ),
    "material layers of a roof": (
        {**SPARTACUS, **EHC},
        {f"{LAYERS}.roofs[0].thermal_layers.k": None},
        "ehc_facet_inputs_present",
        "roofs[0].thermal_layers.k",
    ),
    "missing boundary temperature of a wall": (
        {**SPARTACUS, **EHC, f"{PHYSICS}.ehc_surface_coupling": "explicit"},
        {"sites[0].initial_states.walls[0].tin": -999},
        "ehc_facet_inputs_present",
        "walls[0].tin",
    ),
}


def _set(config, path, value):
    """Give the built *config* the value of *path*, past the checks of assignment."""
    *way, name = path.replace("[", ".").replace("]", "").split(".")
    owner = config
    for step in way:
        owner = owner[int(step)] if step.isdigit() else getattr(owner, step)
    vars(owner)[name] = value


@pytest.mark.parametrize("name", REFUSED)
def test_report_loader_and_handoff_refuse_with_the_words_of_one_rule(name):
    schemes, faults, rule, words = REFUSED[name]
    errors = validate_config(sample_with({**schemes, **faults}), mode="dev").errors
    assert [e.rule_id for e in errors] == [rule]
    assert words in errors[0].message

    with pytest.raises(ValueError) as refused:
        SUEWSConfig.from_dict(sample_with({**schemes, **faults}))
    assert words in str(refused.value)

    config = SUEWSConfig.from_dict(sample_with(schemes))
    config.validate_for_engine()
    for path, value in faults.items():
        _set(config, path, value)
    with pytest.raises(ValueError) as refused:
        config.validate_for_engine()
    assert words in str(refused.value)


@pytest.mark.parametrize(
    ("schemes", "field", "value", "choice"),
    [
        (
            {f"{PHYSICS}.storage_heat": "dyohm"},
            "bldgs.thermal_layers.dz",
            [0.1, None],
            "dyohm",
        ),
        ({}, "paved.ohm_coef", None, "ohm"),
        (EHC, "paved.thermal_layers", ..., "ehc"),
    ],
)
def test_storage_input_errors_name_the_yaml_choice(schemes, field, value, choice):
    data = sample_with({**schemes, f"{SITE}.land_cover.{field}": value})
    report = validate_config(data, mode="public", forcing="off", science_fixes="suggest")
    messages = "\n".join(e.message for e in report.errors if field in e.message)
    assert f"model.physics.storage_heat: {choice} " in messages
    assert "storage_heat_method" not in messages
    assert "storage heat method" not in messages


@pytest.mark.parametrize(
    "edits",
    [
        {
            f"{PHYSICS}.roughness_sublayer": "variable",
            f"{PHYSICS}.stability": "hoegstrom",
        },
        SPARTACUS
        | NO_BUILDINGS
        | {f"{PHYSICS}.storage_heat": "stebbs", f"{PHYSICS}.stebbs.enabled": False},
    ],
    ids=["stability", "STEBBS heat of absent buildings"],
)
def test_schemes_that_do_not_fit_can_be_corrected_after_loading(edits):
    """Opening the file for a simulation asks for the state; `run` asks the report."""
    data = sample_with(edits)
    assert [e.rule_id for e in validate_config(data, mode="dev").errors] == [
        "option_dependencies"
    ]
    config = SUEWSConfig.from_dict(data)
    config.validate_for_engine()
    config.to_df_state()


@pytest.mark.parametrize("value", [float("nan"), float("inf"), None])
@pytest.mark.parametrize(
    ("schemes", "names"),
    [
        (
            {},
            (
                "height",
                "building_frac",
                "building_scale",
                "veg_frac",
                "veg_scale",
                "veg_ext",
            ),
        ),
        (EHC, ("veg_frac", "veg_scale", "veg_ext")),
    ],
    ids=["no scheme reads the layers", "EHC reads no vegetation"],
)
def test_an_empty_entry_in_a_list_that_no_scheme_reads_is_accepted(
    schemes, names, value
):
    lists = {
        f"{LAYERS}.{name}": [0.1, value, 0.1] + [0.1] * (name == "height")
        for name in names
    }
    data = sample_with({**schemes, **lists})
    assert not validate_config(data, mode="public").errors
    config = SUEWSConfig.from_dict(data)
    config.validate_for_engine()
    config.to_df_state()


@pytest.mark.parametrize("name", ["roofs", "walls"])
def test_a_tuple_of_layers_is_refused_at_the_handoff(name):
    """The state table takes a list only."""
    config = SUEWSConfig.from_dict(sample_with({**SPARTACUS, **EHC}))
    layers = config.sites[0].properties.vertical_layers
    vars(layers)[name] = tuple(getattr(layers, name))
    with pytest.raises(ValueError, match=f"{name} must be a list, got a tuple"):
        config.validate_for_engine()


def test_a_block_that_two_groups_of_rules_miss_is_named_once():
    config = SUEWSConfig.from_dict(sample_with({}))
    del vars(config.sites[0].properties.land_cover)["bldgs"]
    with pytest.raises(ValueError, match="was removed") as refused:
        config.validate_for_engine()
    assert str(refused.value).count("land_cover.bldgs") == 1


@pytest.mark.parametrize(
    ("value", "words"), [(..., "is missing"), ({"value": None}, "has no value")]
)
def test_loading_tells_a_null_from_a_missing_field(value, words):
    """As the report does, for a field that every site needs."""
    data = sample_with({f"{SITE}.pipecapacity": value})
    assert words in validate_config(data, mode="dev").errors[0].message
    with pytest.raises(ValueError, match=f"'pipecapacity' {words}"):
        SUEWSConfig.from_dict(data)


def test_an_empty_value_does_not_stand_in_for_a_block():
    config = SUEWSConfig.from_dict(sample_with({}))
    vars(config.sites[0].properties)["lumps"] = RefValue(None)
    with pytest.raises(ValueError, match="'lumps' is missing"):
        config.validate_for_engine()
