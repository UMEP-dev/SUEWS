"""Document, model and kernel contracts for SPARTACUS and EHC."""

from copy import deepcopy
from importlib.resources import files

from edited_sample import edit
import pytest
import yaml

from supy import validate_config
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.type import RefValue
from supy.data_model.validation.catalogue import RulesRegistry, ValidationContext
from supy.data_model.validation.rules import spartacus_ehc_kernels as checks

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

DIM = "vertical_layer_dimensions"
SP = "spartacus_inputs_present"
GEO = "spartacus_geometry"
EHC = "ehc_facet_inputs_present"
RULES = (DIM, SP, GEO, EHC)


@pytest.fixture(scope="module")
def active():
    data = yaml.safe_load(
        (files("supy") / "sample_data/sample_config.yml").read_text(encoding="utf-8")
    )
    data["model"]["physics"].update(
        net_radiation={"spartacus": {"ldown": "air"}}, storage_heat="ehc", ohm_inc_qf="exclude"
    )
    return data


def _run(rule, data):
    context = ValidationContext(data)
    assert RulesRegistry.get_metadata(rule).applies(context.view)
    return RulesRegistry.rules[rule](context)


@pytest.mark.parametrize("rule", RULES)
def test_applies_quiet(active, rule):
    assert not _run(rule, active)


@pytest.mark.parametrize("physics", [{}, {"net_radiation": 3, "storage_heat": 1}])
def test_not_applicable(physics):
    site = {
        "properties": {
            "spartacus": {"air_ext_sw": "TBD"},
            "vertical_layers": {"nlayer": "TBD", "roofs": [{"thermal_layers": "TBD"}]},
        },
        "initial_states": {"grass": {"temperature": "TBD"}},
    }
    context = ValidationContext({"model": {"physics": physics}, "sites": [site]})
    for rule in RULES:
        # Every storage heat method starts from the surface temperatures.
        assert RulesRegistry.get_metadata(rule).applies(context.view) == (rule == EHC)
        assert not RulesRegistry.rules[rule](context)


@pytest.mark.parametrize(
    ("rule", "field", "bad"),
    [
        (DIM, "properties.vertical_layers.ndepth", 4),
        (DIM, "properties.vertical_layers.building_frac", [0.3, 0.4, 0.1]),
        (DIM, "properties.vertical_layers.veg_ext", [0.0]),
        (SP, "properties.spartacus.n_stream_lw_urban", 0),
        (GEO, "properties.land_cover.bldgs.bldgh", "50.0"),
        (GEO, "properties.vertical_layers.veg_scale", [1.0, 1.0, 0.0]),
        (EHC, "initial_states.paved.temperature", [12.0]),
        (EHC, "initial_states.walls.0.temperature", [12.0]),
        (EHC, "properties.vertical_layers.roofs.0.soil_store_capacity", None),
        (EHC, "properties.vertical_layers.walls.1.thermal_layers.k", [1.0, 2.0]),
        (EHC, "initial_states.grass.tin", None),
    ],
)
def test_applies_reports_matches_model(active, rule, field, bad):
    data = deepcopy(active)
    if field.endswith(".tin"):
        data["model"]["physics"]["ehc_surface_coupling"] = "explicit"
    parent = data["sites"][0]
    *parts, leaf = field.split(".")
    for part in parts:
        parent = parent[int(part)] if isinstance(parent, list) else parent[part]
    parent[leaf] = bad
    (result,) = _run(rule, data)
    if leaf in {"ndepth", "temperature"}:
        # Field constraints intercept these before the root adapter on load.
        # Exercise the same adapter at handoff after a live edit.
        loaded = SUEWSConfig.from_dict(deepcopy(active))
        owner = loaded.sites[0]
        for part in parts:
            owner = (
                owner[int(part)] if isinstance(owner, list) else getattr(owner, part)
            )
        owner.__dict__[leaf] = bad
        with pytest.raises(ValueError) as exc:
            loaded.validate_scheme_gated_parameters()
    else:
        with pytest.raises(ValueError) as exc:
            SUEWSConfig.from_dict(data)
    assert result.message in str(exc.value)
    report = validate_config(data, mode="dev")
    messages = [i.message for i in report.errors if i.rule_id == rule]
    if field.endswith("veg_ext"):
        # The repair diagnostic keeps the original and expected counts.
        assert any(
            i.rule_id == DIM and "expected" in i.message.lower()
            for i in report.errors
        )
    else:
        assert messages == [result.message]
        assert all(
            result.message not in issue.message
            for issue in report.errors
            if issue.rule_id not in {rule, "pydantic_model"}
        )


@pytest.mark.parametrize(
    ("props", "facets"),
    [
        ({}, 0),
        ({"spartacus": {}, "vertical_layers": {}}, 0),
        ({"vertical_layers": {"roofs": [{}, {}, {}], "walls": [{}, {}, {}]}}, 6),
    ],
)
def test_missing_layers_and_empty_blocks(props, facets):
    data = {
        "model": {"physics": {"net_radiation": 1003, "storage_heat": 5}},
        "sites": [{"name": "test site", "properties": props}],
    }
    for rule in (SP, GEO, DIM):
        assert not _run(rule, data)
    assert checks.LayerSite(0, "test site", props, {}).count == 3
    # Thermal layers of 7 surfaces, the roofs and the walls; soil stores of the last two.
    found = [result.path for result in _run(EHC, data)]
    assert len(found) == (7 + facets) * 3 + facets
    assert sum("soil_store_capacity" in path for path in found) == facets


STORAGE = "model.physics.storage_heat"
NET = "model.physics.net_radiation"
COUPLING = "model.physics.ehc_surface_coupling"
GRASS = "sites[0].properties.land_cover.grass.sfr"


@pytest.mark.parametrize(
    ("changes", "asked"),
    [
        ({COUPLING: "explicit"}, {"roofs[0]", "grass"}),
        ({COUPLING: "implicit"}, set()),
        ({COUPLING: "explicit", NET: {"narp": {"ldown": "air"}}}, {"bldgs", "grass"}),
        ({COUPLING: "implicit", NET: {"narp": {"ldown": "air"}}}, set()),
        ({COUPLING: "explicit", STORAGE: "dyohm"}, set()),
        ({COUPLING: "explicit", GRASS: 0.0}, {"roofs[0]"}),
        # A wrong option leaves open what it alone decides about, and no more.
        ({COUPLING: "unknown"}, set()),
        ({COUPLING: "explicit", NET: "unknown"}, {"grass"}),
        ({COUPLING: "explicit", STORAGE: "unknown"}, set()),
        ({COUPLING: "explicit", GRASS: 1.4}, {"roofs[0]"}),
    ],
)
def test_the_inner_temperature_is_asked_for_where_its_field_needs_it(
    active, changes, asked
):
    inner = "sites[0].initial_states.{}.tin".format
    null = dict.fromkeys(map(inner, ("roofs[0]", "bldgs", "grass")))
    config = edit(deepcopy(active), {**null, **changes})
    found = {
        issue.yaml_path
        for issue in validate_config(config, forcing="off").errors
        if issue.rule_id == EHC
    }
    assert found == {inner(place) for place in asked}


def test_a_wrong_value_does_not_hide_a_missing_one_of_another_surface(active):
    layers = "sites[0].properties.land_cover.{}.thermal_layers.k"
    config = edit(
        deepcopy(active), {layers.format("paved"): None, layers.format("grass"): "abc"}
    )
    issues = validate_config(config, forcing="off").errors
    assert layers.format("paved") in {i.yaml_path for i in issues if i.rule_id == EHC}


@pytest.mark.parametrize(
    ("field", "rule"), [("vertical_layers", DIM), ("spartacus", SP)]
)
def test_null_block_is_not_defaulted(field, rule):
    site = {"gridiv": "07", "properties": {field: None}}
    data = {"model": {"physics": {"net_radiation": 1003}}, "sites": [site]}
    (result,) = _run(rule, data)
    assert result.message.startswith("test site:")
    assert result.site_gridid == 7
    assert result.path == f"sites[0].properties.{field}"


@pytest.mark.parametrize(
    "field", ["nlayer", "height", "veg_frac", "roofs", "walls", "building_scale"]
)
def test_explicit_null_layer_input(field):
    """A null list is missing, which ``layer_inputs_present`` reports."""
    site = checks.LayerSite(0, "site", {"vertical_layers": {field: None}}, {})
    found = checks.layer_inputs(site, spartacus=True)
    paths = [f"properties.vertical_layers.{field}"] if field == "nlayer" else []
    assert [f.path for f in found] == paths


@pytest.mark.parametrize("bad", [None, "NaN", "inf", "TBD"])
def test_temperature_entries_and_null_lists(active, bad):
    data = deepcopy(active)
    data["sites"][0]["initial_states"]["roofs"][0]["temperature"] = [bad, 1, 2, 3, 4]
    (finding,) = _run(EHC, data)
    assert "roofs[0].temperature[0]" in finding.message
    data["sites"][0]["initial_states"]["roofs"][0]["temperature"] = None
    assert "must be a list" in _run(EHC, data)[0].message
    data["model"]["physics"]["net_radiation"] = {"narp": {"ldown": "air"}}
    assert not _run(EHC, data)


def test_string_coercion_and_tree_fraction(active):
    data = deepcopy(active)
    site = data["sites"][0]
    props = site["properties"]
    props["vertical_layers"].update(
        nlayer={"value": "3.0"}, ndepth="5", height=["0", "13.1", "24", "35"]
    )
    props["spartacus"]["n_stream_lw_urban"] = "2.0"
    props["vertical_layers"]["walls"][0]["soil_store_capacity"] = "0.1"
    site["initial_states"]["paved"]["temperature"] = ["15"] * 5
    for rule in RULES:
        assert not _run(rule, data)
    props["land_cover"] = {"dectr": {"sfr": "0.1"}, "evetr": {"sfr": "0"}}
    props["spartacus"]["n_vegetation_region_urban"] = 3
    assert "must be 1 or 2" in _run(SP, data)[0].message
    props["land_cover"]["dectr"]["sfr"] = "0"
    assert not _run(SP, data)


def test_nonfinite_inactive_parameter():
    data = {"sites": [{"properties": {"spartacus": {"air_ext_sw": "Inf"}}}]}
    assert "must be finite" in _run(SP, data)[0].message


def test_combined_repair_and_independent_error(active):
    data = deepcopy(active)
    data["sites"][0]["properties"]["vertical_layers"].update(ndepth=4, veg_scale=[1.0])
    report = validate_config(data, mode="dev")
    records = [r for r in report.rule_evaluations if r["rule_id"] == DIM]
    assert len(records) == 1
    assert records[0]["issue_count"] == 2
    dim_errors = [i for i in report.errors if i.rule_id == DIM]
    assert len(dim_errors) == 2
    assert any("ndepth" in (i.yaml_path or "") or "ndepth" in i.message for i in dim_errors)
    assert any("veg_scale" in (i.yaml_path or "") or "veg_scale" in i.message for i in dim_errors)


@pytest.mark.parametrize("layers", [None, {}, {"k": None}, {"k": []}])
def test_missing_material_data(active, layers):
    data = deepcopy(active)
    data["sites"][0]["properties"]["vertical_layers"]["walls"][0]["thermal_layers"] = (
        layers
    )
    findings = _run(EHC, data)
    assert any("walls[0].thermal_layers" in f.message for f in findings)


def test_geometry_and_soil_use_numeric_strings_and_model_identity():
    site = {
        "gridiv": "09",
        "properties": {
            "vertical_layers": {
                "height": ["0", "10", "20", "30"],
                "building_frac": ["0.9", "0.1", "0"],
                "veg_frac": ["0.3", "0", "0"],
            },
            "building_archetype": {"archetype_height": "40"},
        },
    }
    data = {
        "sites": [site],
        "model": {"physics": {"net_radiation": 1003, "stebbs": {"enabled": "yes"}}},
    }
    results = _run(GEO, data)
    assert len(results) == 2
    assert all(r.site_gridid == 9 and "test site" in r.message for r in results)
    assert any("archetype_height=40.0" in r.message for r in results)
    assert any("exceeds 1.0" in r.message for r in results)


def test_repair_keeps_fraction_error_at_same_path(active):
    data = deepcopy(active)
    data["sites"][0]["properties"]["vertical_layers"]["building_frac"] = [0.1, 0.2]
    report = validate_config(data, mode="dev")
    errors = [i for i in report.errors if i.rule_id == DIM]
    assert len(errors) == 2
    assert any("cannot increase" in i.message for i in errors)
    assert any("expected" in i.message.lower() for i in errors)


def test_null_initial_states_and_omitted_states(active):
    data = deepcopy(active)
    data["sites"][0].pop("initial_states")
    assert not _run(EHC, data)
    data["sites"][0]["initial_states"] = None
    (result,) = _run(EHC, data)
    assert result.path == "sites[0].initial_states"


@pytest.mark.parametrize("field", ["ndepth", "temperature"])
@pytest.mark.parametrize("handoff", ["validate_for_serialisation", "to_df_state"])
def test_live_numeric_string(active, field, handoff):
    cfg = SUEWSConfig.model_validate(deepcopy(active))
    site = cfg.sites[0]
    if field == "ndepth":
        site.properties.vertical_layers.__dict__[field] = "5"
    else:
        site.initial_states.grass.__dict__[field] = ["15", 1, 2, 3, 4]
    with pytest.raises(ValueError, match=field):
        getattr(cfg, handoff)()


@pytest.mark.parametrize(
    "field,rule",
    [
        ("n_stream_sw_urban", SP),
        ("air_ext_sw", SP),
        ("temperature", EHC),
        ("alb", DIM),
        ("soil_store_capacity", EHC),
        ("height", DIM),
    ],
)
def test_layer_boolean_contract(active, field, rule):
    data = deepcopy(active)
    site = data["sites"][0]
    layers = site["properties"]["vertical_layers"]
    if field == "temperature":
        site["initial_states"]["grass"][field] = [True] * 5
    elif field == "height":
        layers[field] = [False, 13.1, 24, 35]
    elif field in {"alb", "soil_store_capacity"}:
        layers["roofs"][0][field] = True
    else:
        site["properties"]["spartacus"][field] = True
    SUEWSConfig.model_validate(deepcopy(data))
    assert not _run(rule, data)


def test_material_boolean_contract(active):
    data = deepcopy(active)
    roof = data["sites"][0]["properties"]["vertical_layers"]["roofs"][0]
    roof["thermal_layers"]["k"] = [True] * 5
    with pytest.raises(ValueError, match="boolean"):
        SUEWSConfig.model_validate(deepcopy(data))
    assert any("thermal_layers" in i.message for i in _run(EHC, data))


@pytest.mark.parametrize("handoff", ["validate_for_serialisation", "to_df_state"])
def test_layer_count_set_to_a_float_is_refused_on_export(active, handoff):
    data = deepcopy(active)
    data["sites"][0]["properties"]["vertical_layers"]["nlayer"] = 3.0
    assert not _run(DIM, data)
    cfg = SUEWSConfig.model_validate(data)
    layers = cfg.sites[0].properties.vertical_layers
    layers.__dict__["nlayer"] = 3.0
    with pytest.raises(ValueError, match="nlayer"):
        getattr(cfg, handoff)()


@pytest.mark.parametrize("handoff", ["validate_for_serialisation", "to_df_state"])
@pytest.mark.parametrize(
    "field,value",
    [
        ("nlayer", {"value": 3}),
        ("nlayer", "5"),
        ("nlayer", 3.0),
        ("nlayer", True),
        ("ndepth", {"value": 5}),
    ],
)
def test_unusable_layer_count_is_refused_on_export(active, handoff, field, value):
    cfg = SUEWSConfig.model_validate(deepcopy(active))
    cfg.sites[0].properties.vertical_layers.__dict__[field] = value
    with pytest.raises(ValueError, match=field):
        getattr(cfg, handoff)()


@pytest.mark.parametrize("handoff", ["validate_for_serialisation", "to_df_state"])
def test_layer_count_given_as_a_model_value_is_exported(active, handoff):
    cfg = SUEWSConfig.model_validate(deepcopy(active))
    cfg.sites[0].properties.vertical_layers.__dict__["nlayer"] = RefValue[int](value=3)
    getattr(cfg, handoff)()


@pytest.mark.parametrize("last,expected", [(0.2, 1), (0.6, 2)])
def test_missing_building_fraction_is_reported_with_its_index(active, last, expected):
    data = deepcopy(active)
    layers = data["sites"][0]["properties"]["vertical_layers"]
    layers["building_frac"] = [0.4, None, last]
    findings = _run(DIM, data)
    assert len(findings) == expected
    assert sum("building_frac[1]" in f.message for f in findings) == 1
    if last > 0.4:
        assert any("cannot increase" in f.message for f in findings)


@pytest.mark.parametrize("kind", ["veg_frac", "roofs", "walls"])
def test_wrong_layer_dimension_is_reported_once(active, kind):
    data = deepcopy(active)
    if kind == "veg_frac":
        data["sites"][0]["properties"]["vertical_layers"]["veg_frac"] = [0.1] * 4
        expected_path = "sites[0].properties.vertical_layers.veg_frac"
    else:
        data["sites"][0]["initial_states"][kind] = [{}]
        expected_path = f"sites[0].initial_states.{kind}"
    rep_abc = validate_config(deepcopy(data), mode="dev")
    abc_hits = [
        i
        for i in rep_abc.errors
        if i.rule_id == DIM and i.yaml_path == expected_path
    ]
    assert len(abc_hits) == 1
    assert "expected" in abc_hits[0].message.lower() or "length" in abc_hits[0].message.lower()


MODEL = "pydantic_model"
NARP = {NET: {"narp": {"ldown": "air"}}}
SOIL = "sites[0].properties.vertical_layers.roofs[{}].soil_store_capacity"
COUNT = "sites[0].properties.vertical_layers.nlayer"
GRASS_K = "sites[0].properties.land_cover.grass.thermal_layers.k"
GRASS_T = "sites[0].initial_states.grass.temperature"
ROOF_T = "sites[0].initial_states.roofs[1].temperature"


@pytest.mark.parametrize(
    ("changes", "reported"),
    [
        # A value that the model check refuses is left to it.
        ({GRASS_K: "x"}, {(MODEL, GRASS_K)}),
        ({GRASS_T: [1.0, 2.0, "x", 4.0, 5.0]}, {(MODEL, f"{GRASS_T}[2]")}),
        # The same value missing from another roof is still named.
        (
            {SOIL.format(0): "x", SOIL.format(1): None},
            {(MODEL, SOIL.format(0)), (EHC, SOIL.format(1))},
        ),
        # Without a layer count nothing says how many soil stores a roof needs.
        ({COUNT: "x", SOIL.format(0): None}, {(DIM, COUNT)}),
        # EHC checks a supplied list of a roof that it does not resolve.
        ({**NARP, ROOF_T: "x"}, {(EHC, ROOF_T)}),
    ],
    ids=["layers", "one_temperature", "soil", "count", "unresolved_roof"],
)
def test_which_check_reports_a_wrong_thermal_input(active, changes, reported):
    issues = validate_config(edit(deepcopy(active), changes), forcing="off").errors
    assert {(issue.rule_id, issue.yaml_path) for issue in issues} == reported


@pytest.mark.parametrize("sites", [1, 2])
def test_an_unused_inner_temperature_left_empty_survives_the_state_table(active, sites):
    # The second site keeps its value, so the column of the first one holds NaN.
    data = deepcopy(active)
    data["sites"] = [{**deepcopy(data["sites"][0]), "gridiv": n + 1} for n in range(sites)]
    empty = ("sites[0].initial_states.grass.tin", "sites[0].initial_states.roofs[0].tin")
    edit(data, {**dict.fromkeys(empty), COUPLING: "implicit", GRASS: 0.0})
    edit(data, {"sites[0].properties.land_cover.paved.sfr": 0.46})
    back = SUEWSConfig.from_df_state(SUEWSConfig(**data).to_df_state())
    states = back.sites[0].initial_states
    assert states.grass.tin is None
    assert states.roofs[0].tin is None
    assert states.paved.tin.value == 2.0
