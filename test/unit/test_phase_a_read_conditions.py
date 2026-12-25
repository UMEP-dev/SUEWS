"""The pre-check asks only for fields the schema says the model reads.

Since gh#2686 the pre-check decides whether a field is read from the read
conditions declared on the schema (``read_when``), not from hand-written field
names. Each case below is a change in what the pre-check reports, checked
through the public validator (``validate_config``) with a positive control
beside it, so a test passes only while the gate holds in both directions:

- a biogenic CO2 parameter omitted on a vegetated surface whose fraction is
  zero (also written ``"0.0"``) is not reported; on the same surface with a
  positive fraction it is;
- with STEBBS off, in any spelling the model accepts (``false``, ``0``,
  ``"false"``), its switches are not required; a legacy ``stebbs`` toggle the
  model cannot read leaves presence unknown;
- with STEBBS on, the four ``same_*`` switches the model never reads are not
  reported when omitted; ``capacitance`` also has a non-null model default;
- an irrigation day written as ``false``, ``0.0`` or ``"0"`` is read as no
  irrigation that day, as the model reads it, and ``1`` or ``true`` as
  irrigation; a day the model refuses (``2``, ``"2"``) is unknown, so the
  fields it governs are not reported as missing;
- a snow parameter omitted while ``snow_use`` is omitted (its default is off)
  is not reported; with ``snow_use`` on it is;
- a roof or wall entry beyond its site's ``nlayer`` is a list-length error
  only: a field omitted there is not reported, while the same field omitted
  inside ``nlayer`` is (two sites with different ``nlayer``); an ``nlayer``
  the model refuses bounds nothing, and one it accepts in another spelling
  (``true``, which it holds as 1) bounds the lists at the value it holds.

Presence is read AND required by the schema AND null after model defaults.
The thermal cases keep diagnostic reads separate from material requirements.
Each source value is read as the model reads it by one reader
(``supy.data_model.validation.source_values``), which
``test_source_values.py`` compares with the built model.
"""

from __future__ import annotations

import copy
from pathlib import Path

from pydantic import BaseModel, Field
import pytest
from validator_parity_corpus import write_case

from supy._env import trv_supy_module
from supy.data_model.core import _yaml_io
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import (
    REQUIRED_PHYSICS_OPTIONS,
    REQUIRED_STEBBS_SWITCHES,
)
from supy.data_model.core.physics_families import flatten_physics_in_config
from supy.data_model.core.read_when import is_in, never, read_when
from supy.data_model.validation.engine import ValidationEngine, validate_config
from supy.data_model.validation.pipeline.report_schema import ValidationReport
from supy.data_model.validation.pipeline.structure_checks import (
    find_missing_parameters_from_schema,
)
from supy.data_model.validation.problem_codes import FIELD_MISSING
from supy.data_model.validation.read_conditions import (
    ReadConditionError,
    absent_field_code,
    compile_activation_graph,
)
from supy.data_model.validation.source_values import source_view
from supy.data_model.core.physics_written import respell_options

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SAMPLE = trv_supy_module / "sample_data" / "sample_config.yml"
_STEBBS_SAMPLE = (
    Path(__file__).parents[1] / "fixtures/data_test/stebbs_test/sample_config.yml"
)
_DAYS = ("monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday")


def _load(path: Path) -> dict:
    mapping = _yaml_io.safe_load_yaml(path.read_text(encoding="utf-8"))
    flatten_physics_in_config(mapping)
    return mapping


@pytest.fixture(scope="module")
def sample() -> dict:
    return _load(_SAMPLE)


@pytest.fixture(scope="module")
def stebbs_sample() -> dict:
    """A setting with STEBBS on that the model accepts."""
    return _load(_STEBBS_SAMPLE)


def _set(node: dict, key: str, value) -> None:
    if isinstance(node.get(key), dict) and "value" in node[key]:
        node[key]["value"] = value
    else:
        node[key] = value


def _properties(mapping: dict) -> dict:
    return mapping["sites"][0]["properties"]


def _report(mapping: dict):
    mapping = copy.deepcopy(mapping)
    respell_options(mapping)  # the cases set codes; a file gives names (gh#2913)
    return validate_config(mapping, mode="dev", science_fixes="off")


def _absent_code(issue) -> bool:
    """Whether *issue* carries the absent-field code its read condition gives."""
    return issue.code == absent_field_code(
        str(issue.yaml_path), unresolved=FIELD_MISSING
    )


def _missing(report) -> set[str]:
    """Paths reported absent, each coded by its own read condition (gh#2870)."""
    return {
        issue.yaml_path
        for issue in [*report.errors, *report.warnings]
        if "schema_completeness" in (issue.rule_id, *issue.also_reported_by)
        and _absent_code(issue)
    }


def test_precheck_returns_report_when_model_defaults_raise_arithmetic_error(sample):
    """A zero timestep must not crash best-effort model-default resolution."""
    mapping = copy.deepcopy(sample)
    mapping["model"]["control"]["tstep"] = 0
    mapping["model"]["control"]["output"]["freq"] = 3600

    report = validate_config(mapping, forcing="off")

    assert isinstance(report, ValidationReport)
    assert report.phases


@pytest.mark.parametrize(
    ("dectr_sfr", "reported"), [(0.0, False), ("0.0", False), (0.02, True)]
)
def test_biogenic_co2_parameter_reported_only_on_a_present_surface(
    sample, dectr_sfr, reported
):
    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "emissions", 11)
    land_cover = _properties(mapping)["land_cover"]
    # The sample holds dectr at 0.02: move it to paved so the fractions sum to one.
    _set(land_cover["dectr"], "sfr", dectr_sfr)
    _set(land_cover["paved"], "sfr", 0.45 - float(dectr_sfr))
    del land_cover["dectr"]["beta_bio_co2"]

    report = _report(mapping)

    path = "sites[0].properties.land_cover.dectr.beta_bio_co2"
    assert (path in _missing(report)) is reported
    if not reported:
        assert report.is_config_runnable, [i.message for i in report.errors]


@pytest.mark.parametrize("enabled", [False, 0, "false"])
def test_stebbs_switches_not_required_when_stebbs_is_off(sample, enabled):
    """Every spelling the model accepts for STEBBS off is read as off."""
    mapping = copy.deepcopy(sample)
    stebbs = mapping["model"]["physics"]["stebbs"]
    stebbs["enabled"] = enabled
    del stebbs["capacitance"]
    del stebbs["setpoint"]

    report = _report(mapping)

    missing = _missing(report)
    assert "model.physics.stebbs.capacitance" not in missing
    assert "model.physics.stebbs.setpoint" not in missing
    assert report.is_config_runnable, [i.message for i in report.errors]


@pytest.mark.parametrize(
    ("stebbs", "reported"),
    [({"value": 99}, False), ({"value": 0}, False), (None, False)],
)
def test_legacy_stebbs_toggle_leaves_presence_unknown(sample, stebbs, reported):
    """A legacy flat ``stebbs`` toggle is not read in a current file (the
    converter owns that form, gh#2671), so it answers unknown and the switches
    are not reported missing; malformed input is still refused by type checks."""
    mapping = copy.deepcopy(sample)
    if stebbs is None:
        del mapping["model"]["physics"]["stebbs"]
    else:
        mapping["model"]["physics"]["stebbs"] = stebbs

    missing = _missing(_report(mapping))

    assert ("model.physics.stebbs.capacitance" in missing) is reported
    assert ("model.physics.stebbs.setpoint" in missing) is reported


@pytest.mark.parametrize(
    ("field", "reported"),
    [
        ("same_albedo_roof", False),
        ("same_albedo_wall", False),
        ("same_emissivity_roof", False),
        ("same_emissivity_wall", False),
        ("capacitance", True),
    ],
)
def test_stebbs_on_reports_only_switches_the_model_reads(
    stebbs_sample, field, reported
):
    mapping = copy.deepcopy(stebbs_sample)
    assert mapping["model"]["physics"]["stebbs"]["enabled"] in (True, {"value": True})
    del mapping["model"]["physics"]["stebbs"][field]

    missing = _missing(_report(mapping))

    assert (f"model.physics.stebbs.{field}" in missing) is reported


@pytest.mark.parametrize(
    ("monday", "reported"),
    [
        (False, False),
        (0.0, False),
        ("0", False),
        (1, True),
        (True, True),
        (2, False),
        ("2", False),
    ],
)
def test_irrigation_day_read_as_the_model_reads_it(sample, monday, reported):
    """With water use modelled, the irrigation start is read only when some day
    irrigates; every other day is written ``0.0``."""
    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "water_use", 0)
    irrigation = _properties(mapping)["irrigation"]
    for day in _DAYS:
        _set(irrigation["daywat"], day, 0.0)
    _set(irrigation["daywat"], "monday", monday)
    del irrigation["ie_start"]

    report = _report(mapping)

    assert ("sites[0].properties.irrigation.ie_start" in _missing(report)) is reported
    if not reported and monday not in {2, "2"}:
        assert report.is_config_runnable, [i.message for i in report.errors]


@pytest.mark.parametrize(("snow_use", "reported"), [(None, False), (1, True)])
def test_snow_parameter_reported_only_with_snow_on(sample, snow_use, reported):
    mapping = copy.deepcopy(sample)
    if snow_use is None:
        del mapping["model"]["physics"]["snow_use"]
    else:
        _set(mapping["model"]["physics"], "snow_use", snow_use)
    del _properties(mapping)["snow"]["snow_density_max"]

    missing = _missing(_report(mapping))

    assert ("sites[0].properties.snow.snow_density_max" in missing) is reported


def _two_sites(sample: dict) -> dict:
    """SPARTACUS with EHC (each roof and wall layer's soil store is read) on two
    sites: the sample (``nlayer`` 3) and a copy cut to ``nlayer`` 2."""
    mapping = copy.deepcopy(sample)
    physics = mapping["model"]["physics"]
    _set(physics, "net_radiation", 1003)
    _set(physics, "storage_heat", 5)
    second = copy.deepcopy(mapping["sites"][0])
    second["name"] = f"{second['name']}_two_layers"
    second["gridiv"] += 1
    layers = second["properties"]["vertical_layers"]
    _set(layers, "nlayer", 2)
    for key, value in layers.items():
        keep = 3 if key == "height" else 2  # height holds nlayer + 1 levels
        if isinstance(value, dict) and isinstance(value.get("value"), list):
            value["value"] = value["value"][:keep]
        elif isinstance(value, list):
            layers[key] = value[:keep]
    for facet in ("roofs", "walls"):
        second["initial_states"][facet] = second["initial_states"][facet][:2]
    mapping["sites"].append(second)
    return mapping


def test_two_site_setting_is_accepted(sample):
    """The setting the layer cases start from is one the model accepts."""
    report = _report(_two_sites(sample))
    assert report.is_config_runnable, [i.message for i in report.errors]


@pytest.mark.parametrize("facet", ["roofs", "walls"])
@pytest.mark.parametrize(("site", "reported"), [(0, True), (1, False)])
def test_layer_field_reported_only_below_its_site_nlayer(sample, facet, site, reported):
    """Index 2 is inside ``nlayer`` 3 on the first site and beyond ``nlayer`` 2 on
    the second, where the entry is added for the test."""
    mapping = _two_sites(sample)
    entries = mapping["sites"][site]["properties"]["vertical_layers"][facet]
    if len(entries) == 2:
        entries.append(copy.deepcopy(entries[-1]))
    del entries[2]["soil_store_capacity"]

    report = _report(mapping)

    facet_path = f"sites[{site}].properties.vertical_layers.{facet}"
    assert (f"{facet_path}[2].soil_store_capacity" in _missing(report)) is reported
    if not reported:
        # The extra entry is refused for its count, at its own list, not for
        # its content.
        dimension = {
            issue.yaml_path
            for issue in report.errors
            if issue.rule_id == "vertical_layer_dimensions"
            and issue.code == "vertical_layers.dimension_mismatch"
        }
        assert dimension == {facet_path}


@pytest.mark.parametrize("nlayer", [2.5, -1, 0])
def test_refused_nlayer_bounds_no_layer(sample, nlayer):
    """An ``nlayer`` the model refuses does not hide an entry: the omission at
    index 2 is reported as it is under ``nlayer`` 3."""
    mapping = copy.deepcopy(sample)
    physics = mapping["model"]["physics"]
    _set(physics, "net_radiation", 1003)
    _set(physics, "storage_heat", 5)
    layers = _properties(mapping)["vertical_layers"]
    _set(layers, "nlayer", nlayer)
    del layers["roofs"][2]["soil_store_capacity"]

    missing = _missing(_report(mapping))

    assert "sites[0].properties.vertical_layers.roofs[2].soil_store_capacity" in missing


@pytest.mark.parametrize("nlayer", [True, {"value": True}])
@pytest.mark.parametrize(("index", "reported"), [(0, True), (1, False)])
def test_nlayer_in_another_spelling_bounds_layers_at_the_value_the_model_holds(
    sample, nlayer, index, reported
):
    """The model holds ``nlayer: true`` as 1, so only the first roof is read:
    an omission there is reported, one in the second roof is not, and the
    extra entries are refused for their count at the list."""
    from supy.data_model.validation.source_values import NLAYER, read_source

    assert read_source(NLAYER, nlayer) == 1
    mapping = copy.deepcopy(sample)
    physics = mapping["model"]["physics"]
    _set(physics, "net_radiation", 1003)
    _set(physics, "storage_heat", 5)
    layers = _properties(mapping)["vertical_layers"]
    layers["nlayer"] = nlayer
    del layers["roofs"][index]["soil_store_capacity"]

    report = _report(mapping)

    roofs = "sites[0].properties.vertical_layers.roofs"
    assert (f"{roofs}[{index}].soil_store_capacity" in _missing(report)) is reported
    assert roofs in {
        issue.yaml_path
        for issue in report.errors
        if issue.rule_id == "vertical_layer_dimensions"
        and issue.code == "vertical_layers.dimension_mismatch"
    }


@pytest.mark.parametrize("surface", ["paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"])
# 3 (AnOHM) is no longer a storage-heat method (gh#2907).
@pytest.mark.parametrize("storage_heat", [0, 1, "ehc", "dyohm", "stebbs", "dyohm_building"])
@pytest.mark.parametrize("absent", ["omitted", "null", "wrapped_null"])
def test_presence_thermal_materials(sample, surface, storage_heat, absent):
    """Diagnostic reads stay honest while presence requires material schemes only."""

    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "storage_heat", storage_heat)
    material = "dyohm_building" if surface == "bldgs" else "stebbs"
    unread = "stebbs" if surface == "bldgs" else "dyohm_building"
    layers = _properties(mapping)["land_cover"][surface]["thermal_layers"]
    for name in ("k", "rho_cp"):
        if absent == "omitted":
            layers.pop(name, None)
        else:
            layers[name] = None if absent == "null" else {"value": None}
    view = source_view(mapping)
    graph = compile_activation_graph()
    missing = {p for p, _, _ in find_missing_parameters_from_schema(mapping)}
    for name in ("k", "rho_cp"):
        path = f"sites[0].properties.land_cover.{surface}.thermal_layers.{name}"
        assert graph.is_read(view, path) is (storage_heat != unread)
        required = storage_heat in {"ehc", "dyohm", material}
        assert graph.is_required(view, path) is required
        assert (path in missing) is required


@pytest.mark.parametrize("absent", ["omitted", "null", "wrapped_null"])
def test_presence_public_boundary(sample, absent, tmp_path):
    """Mapping and YAML entry points preserve the optional diagnostic inputs."""

    mapping = copy.deepcopy(sample)
    layers = _properties(mapping)["land_cover"]["paved"]["thermal_layers"]
    for name in ("k", "rho_cp"):
        if absent == "omitted":
            layers.pop(name)
        else:
            layers[name] = None if absent == "null" else {"value": None}
    config = SUEWSConfig.model_validate(copy.deepcopy(mapping))
    path = tmp_path / "presence.yml"
    path.write_text(_yaml_io.safe_dump_yaml(mapping), encoding="utf-8")
    for source in (mapping, path, config):
        missing = _missing(validate_config(source, mode="dev", science_fixes="off"))
        assert not any(p.endswith(("thermal_layers.k", "thermal_layers.rho_cp")) for p in missing)


def test_presence_compiler_narrows_reads_and_inherits():

    class Child(BaseModel):
        value: float | None = None

    class Root(BaseModel):
        on: bool = True
        required: bool = False
        child: Child = Field(default_factory=Child, json_schema_extra={
            "read_when": read_when(is_in("on", True)),
            "required_when_fields": {"value": read_when(is_in("required", True))},
        })
        optional: float | None = Field(default=None, json_schema_extra={"required_when": never()})

    graph = compile_activation_graph(Root)
    for on in (False, True):
        for required in (False, True):
            config = Root(on=on, required=required)
            assert graph.is_read(config, "child.value") is on
            assert graph.is_required(config, "child.value") is (on and required)
            assert graph.is_required(config, "optional") is False
    assert graph.is_required({"on": True, "required": "invalid"}, "child.value") is None


def test_presence_legacy_activation_helper_is_absent():
    root = Path(__file__).parents[2] / "src"
    assert not [p for p in root.rglob("*.py") if "_is_phase_a_field_inactive" in p.read_text(encoding="utf-8")]


@pytest.mark.parametrize("absent", ["omitted", "null"])
def test_presence_uses_defaults_but_preserves_explicit_null(sample, absent):

    mapping = copy.deepcopy(sample)
    if absent == "omitted":
        mapping["model"]["physics"].pop("storage_heat")
        _properties(mapping)["land_cover"]["paved"].pop("emis")
    else:
        mapping["model"]["physics"]["storage_heat"] = None
        _properties(mapping)["land_cover"]["paved"]["emis"] = None
    missing = {p for p, _, _ in find_missing_parameters_from_schema(mapping)}
    assert "model.physics.storage_heat" in missing
    assert ("sites[0].properties.land_cover.paved.emis" in missing) is (absent == "null")


@pytest.mark.parametrize("soil_moisture", [0, 1])
def test_presence_observed_soil_requirements(sample, soil_moisture):

    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "soil_moisture", soil_moisture)
    props = _properties(mapping)
    props.pop("soil_observation", None)
    props["land_cover"]["paved"].pop("soil_field_capacity", None)
    missing = {p for p, _, _ in find_missing_parameters_from_schema(mapping)}
    assert ("sites[0].properties.soil_observation" in missing) is (soil_moisture == 1)
    assert ("sites[0].properties.land_cover.paved.soil_field_capacity" in missing) is (soil_moisture == 1)


def test_presence_uses_config_derived_defaults(sample):

    mapping = copy.deepcopy(sample)
    mapping["sites"][0]["initial_states"]["dectr"].pop("alb_id")
    config = SUEWSConfig.model_validate(copy.deepcopy(mapping))
    assert config.sites[0].initial_states.dectr.alb_id is not None
    missing = {p for p, _, _ in find_missing_parameters_from_schema(mapping)}
    assert "sites[0].initial_states.dectr.alb_id" not in missing


@pytest.mark.parametrize("declaration", [
    {"required_when": {"bad": []}},
    {"required_when": {"any_of": [[{"path": "missing", "in": [True]}]]}},
    {"required_when_fields": {"missing": {"any_of": [[]]}}},
])
def test_presence_compiler_rejects_invalid_declarations(declaration):

    class Child(BaseModel):
        value: float | None = None

    class Root(BaseModel):
        child: Child = Field(default_factory=Child, json_schema_extra=declaration)

    with pytest.raises(ReadConditionError):
        compile_activation_graph(Root)


def test_presence_compiler_rejects_dropped_inheritance():

    class Parent(BaseModel):
        value: float | None = Field(default=None, json_schema_extra={"required_when": never()})

    class Child(Parent):
        value: float | None = None

    with pytest.raises(ReadConditionError, match="required_when"):
        compile_activation_graph(Child)


@pytest.mark.parametrize("absent", ["omitted", "null"])
def test_presence_runtime_defaults_are_optional(sample, absent):
    mapping = copy.deepcopy(sample)
    control = mapping["model"]["control"]
    paths = [(control, name, f"model.control.{name}") for name in ("start_time", "end_time", "kdownzen")]
    paths += [(control["output"], name, f"model.control.output.{name}") for name in ("freq", "dir", "groups", "stream_chunk")]
    paths += [(control["forcing"], "file", "model.control.forcing.file")]
    for node, name, _ in paths:
        if absent == "omitted":
            node.pop(name, None)
        else:
            node[name] = None
    missing = {p for p, _, _ in find_missing_parameters_from_schema(mapping)}
    assert missing.isdisjoint(path for _, _, path in paths)


@pytest.mark.parametrize("absent", ["omitted", "null"])
def test_presence_soil_conversion_metadata_is_optional(sample, absent):
    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "soil_moisture", 1)
    observation = {"layer_depth": 0.5}
    if absent == "null":
        observation["bulk_density"] = None
    _properties(mapping)["soil_observation"] = observation
    missing = {p for p, _, _ in find_missing_parameters_from_schema(mapping)}
    assert "sites[0].properties.soil_observation.bulk_density" not in missing
    observation.pop("layer_depth")
    missing = {p for p, _, _ in find_missing_parameters_from_schema(mapping)}
    assert "sites[0].properties.soil_observation.layer_depth" in missing


@pytest.mark.parametrize("root", ["model", "sites"])
@pytest.mark.parametrize("absent", ["omitted", "null"])
def test_presence_authored_roots(sample, root, absent):
    mapping = copy.deepcopy(sample)
    if absent == "omitted":
        del mapping[root]
    else:
        mapping[root] = None
    report = validate_config(mapping, mode="dev", science_fixes="apply")
    assert root in _missing(report)
    assert report.has_errors
    assert report.applied_fixes == []


@pytest.mark.parametrize("container", ["physics", "model"])
def test_presence_omitted_physics_containers_report_authored_switches(sample, container):
    mapping = copy.deepcopy(sample)
    if container == "physics":
        del mapping["model"]["physics"]
    else:
        del mapping["model"]
    critical = {
        i.yaml_path
        for i in _report(mapping).errors
        if "schema_completeness" in (i.rule_id, *i.also_reported_by)
        and _absent_code(i)
        and i.severity == "ERROR"
    }
    # storage_heat is itself missing, so ohm_inc_qf is not asked for (gh#3159).
    required = {f"model.physics.{name}" for name in REQUIRED_PHYSICS_OPTIONS}
    assert required - critical == {"model.physics.ohm_inc_qf"}


@pytest.mark.parametrize("enabled", [True, False])
def test_presence_authored_stebbs_switches(stebbs_sample, enabled):
    mapping = copy.deepcopy(stebbs_sample)
    stebbs = mapping["model"]["physics"]["stebbs"]
    _set(stebbs, "enabled", enabled)
    for name in REQUIRED_STEBBS_SWITCHES:
        stebbs.pop(name)
    critical = {
        i.yaml_path
        for i in _report(mapping).errors
        if "schema_completeness" in (i.rule_id, *i.also_reported_by)
        and _absent_code(i)
        and i.severity == "ERROR"
    }
    for name in REQUIRED_STEBBS_SWITCHES:
        assert (f"model.physics.stebbs.{name}" in critical) is enabled


@pytest.mark.parametrize("surface", ["paved", "bldgs", "evetr", "dectr", "grass", "bsoil"])
def test_presence_waterdist_unread_at_zero_fraction(sample, surface):
    mapping = copy.deepcopy(sample)
    cover = _properties(mapping)["land_cover"]
    _set(cover[surface], "sfr", 0)
    cover[surface].pop("waterdist", None)
    missing = {p for p, _, _ in find_missing_parameters_from_schema(mapping)}
    assert not any(p.startswith(f"sites[0].properties.land_cover.{surface}.waterdist") for p in missing)


@pytest.mark.parametrize("surface", ["paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water"])
def test_presence_initial_temperature_outside_ehc(sample, surface):
    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "storage_heat", 1)
    mapping["sites"][0]["initial_states"][surface].pop("temperature", None)
    assert f"sites[0].initial_states.{surface}.temperature" not in _missing(_report(mapping))


@pytest.mark.parametrize("storage_heat", [0, 1, 5])
def test_presence_core_switches_are_authored_even_when_unread(sample, storage_heat):
    """``ohm_inc_qf`` is the exception: it is asked for only where it is read (#3054)."""
    for name in REQUIRED_PHYSICS_OPTIONS:
        mapping = copy.deepcopy(sample)
        _set(mapping["model"]["physics"], "storage_heat", storage_heat)
        mapping["model"]["physics"].pop(name)
        missing = {p: critical for p, _, critical in find_missing_parameters_from_schema(mapping)}
        if name == "ohm_inc_qf" and storage_heat != 1:
            assert f"model.physics.{name}" not in missing
        else:
            assert missing[f"model.physics.{name}"] is True


def test_presence_authored_compiler_rejects_unknown_source_and_dropped_metadata():
    class Bad(BaseModel):
        value: int = Field(default=1, json_schema_extra={"authored_when": read_when(is_in("missing", True))})

    with pytest.raises(ReadConditionError, match="missing"):
        compile_activation_graph(Bad)

    class Parent(BaseModel):
        value: int = Field(default=1, json_schema_extra={"authored_when": {"any_of": [[]]}})

    class Child(Parent):
        value: int = 1

    with pytest.raises(ReadConditionError, match="authored_when"):
        compile_activation_graph(Child)


def test_presence_null_daylight_saving_counterpart(sample):
    """The dls_half corpus now reports the explicitly null, read end date."""
    mapping = copy.deepcopy(sample)
    _properties(mapping)["anthropogenic_emissions"]["enddls"] = None
    assert "sites[0].properties.anthropogenic_emissions.enddls" in _missing(_report(mapping))


def test_presence_omitted_building_reports_null_default_leaves(sample):
    """All 21 missing_bldgs additions are null leaves of its default model."""
    mapping = copy.deepcopy(sample)
    del _properties(mapping)["land_cover"]["bldgs"]
    prefix = "sites[0].properties.land_cover.bldgs."
    expected = {
        "bldgh", "faibldg", "saturated_hydraulic_conductivity", "soil_depth",
        "soil_store_capacity",
        *(f"storage_drain_params.{name}" for name in ("drain_coef_1", "drain_coef_2", "store_cap", "store_max")),
        *(f"ohm_coef.{season}.{name}" for season in ("summer_dry", "summer_wet", "winter_dry", "winter_wet") for name in ("a1", "a2", "a3")),
    }
    missing = _missing(_report(mapping))
    assert {path.removeprefix(prefix) for path in missing if path.startswith(prefix)} == expected


@pytest.mark.parametrize("case", [
    "release_2025.10.15", "release_2025.11.20", "release_2026.1.28", "release_2026.4.3",
])
def test_presence_historical_reports_and_scientific_fix_boundary(case, tmp_path):
    """Every historical delta follows default-created submodels; criticals stay.

    Evergreen trees and bare soil have no area in these files, and water does not
    drain, so nothing is asked for them.
    """
    path = write_case(case, tmp_path)
    pre_merge: list[tuple[str, dict]] = []
    report = ValidationEngine().validate(
        path, mode="public", science_fixes="apply", _pre_merge_findings=pre_merge
    )
    missing = _missing(report)
    prefix = "sites[0].properties.land_cover."
    expected = {
        *(f"{prefix}{surface}.storage_drain_params.{name}"
          for surface in ("paved", "bldgs", "dectr", "grass")
          for name in ("drain_coef_1", "drain_coef_2", "store_cap", "store_max")),
        *(f"{prefix}{surface}.lai.lai_power.{name}"
          for surface in ("dectr", "grass")
          for name in ("growth_gdd", "growth_lai", "senescence_lai", "senescence_sdd")),
    }
    observed = {p for p in missing if ".storage_drain_params." in p or ".lai_power." in p}
    assert observed == expected
    assert "sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr" not in missing
    pre_critical = {
        finding["yaml_path"]
        for route, finding in pre_merge
        if route == "phase_a"
        and finding.get("rule_id") == "schema_completeness"
        and finding.get("severity") == "ERROR"
        and finding.get("yaml_path") is not None
        and finding.get("code")
        == absent_field_code(str(finding["yaml_path"]), unresolved=FIELD_MISSING)
    }
    # storage_heat is itself missing, so whether ohm_inc_qf is needed is still
    # open and only storage_heat is asked for (gh#3159).
    expected_critical = {
        f"model.physics.{name}" for name in REQUIRED_PHYSICS_OPTIONS if name != "ohm_inc_qf"
    }
    assert pre_critical == expected_critical
    final_critical = {
        i.yaml_path
        for i in report.errors
        if "schema_completeness" in (i.rule_id, *i.also_reported_by)
        and _absent_code(i)
    }
    assert expected_critical <= final_critical
    assert report.applied_fixes == []


def test_presence_legacy_spellings_keep_critical_errors_and_block_fixes(tmp_path):
    path = write_case("legacy_spellings", tmp_path)
    report = validate_config(path, mode="public", science_fixes="apply")
    critical = {
        i.yaml_path
        for i in report.errors
        if "schema_completeness" in (i.rule_id, *i.also_reported_by)
        and _absent_code(i)
        and i.severity == "ERROR"
    }
    assert critical == {"model.physics.net_radiation", "model.physics.roughness_sublayer"}
    assert report.applied_fixes == []


@pytest.mark.parametrize("submodel, leaves", [
    ("storage_drain_params", ("drain_coef_1", "drain_coef_2", "store_cap", "store_max")),
    ("lai.lai_power", ("growth_gdd", "growth_lai", "senescence_lai", "senescence_sdd")),
])
def test_presence_omitted_submodel_checks_default_leaf_values(sample, submodel, leaves):
    mapping = copy.deepcopy(sample)
    node = _properties(mapping)["land_cover"]["grass"]
    parts = submodel.split(".")
    for part in parts[:-1]:
        node = node[part]
    node.pop(parts[-1])
    missing = _missing(_report(mapping))
    assert {f"sites[0].properties.land_cover.grass.{submodel}.{leaf}" for leaf in leaves} <= missing


def test_presence_traffic_profile_uses_model_default(sample):
    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "emissions", 11)
    _properties(mapping)["anthropogenic_emissions"]["co2"].pop("profile_traffic_24hr", None)
    path = "sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr"
    assert compile_activation_graph().is_read(source_view(mapping), path) is True
    assert path not in _missing(_report(mapping))


@pytest.mark.parametrize(
    "case, count, status, verdict",
    [
        ("dls_half", 1, "WARNING", "notice"),
        ("missing_bldgs", 21, "WARNING", "notice"),
        # Each release file also carries the 21 AnOHM land-cover keys retired in
        # gh#2907, now reported as not in the current schema (+21 each).
        # None names storage_heat, so ohm_inc_qf is not asked for yet (gh#3159).
        # Values that the run does not use are not asked for (-40 each, gh#3284): 18 of
        # the evergreen trees and 7 of the bare soil, which have no area, 7 for soil and
        # drainage of water, and 8 for CO2, which the emissions method leaves out.
        ("release_2025.10.15", 380, "FAILED", "needs_input"),
        ("release_2025.11.20", 381, "FAILED", "needs_input"),
        ("release_2026.1.28", 384, "FAILED", "needs_input"),
        ("release_2026.4.3", 389, "FAILED", "needs_input"),
    ],
)
@pytest.mark.parametrize("mode, science_fixes", [
    ("public", "suggest"), ("dev", "suggest"), ("public", "apply"),
])
def test_presence_parity_report_status_and_counts(
    case, count, status, verdict, mode, science_fixes, tmp_path
):
    """Cover the full-report metadata changes behind all 18 changed digests."""
    report = validate_config(write_case(case, tmp_path), mode=mode, science_fixes=science_fixes)
    phase = report.phases[0]
    assert phase.phase == "A"
    assert phase.status == status
    schema = next(row for row in phase.rule_evaluations if row["rule_id"] == "schema_completeness")
    all_schema = [
        i
        for i in report.issues
        if "schema_completeness" in (i.rule_id, *i.also_reported_by)
    ]
    owned_schema = [i for i in phase.issues if i.rule_id == "schema_completeness"]
    assert len(all_schema) == count
    assert schema["issue_count"] == len(owned_schema)
    assert schema["verdict"] == verdict
    assert schema["blocks"] is (verdict == "needs_input")


@pytest.mark.parametrize("storage_heat", [0, 5])
def test_presence_authored_unread_switch_is_checked_before_model_stashing(sample, storage_heat):
    mapping = copy.deepcopy(sample)
    _set(mapping["model"]["physics"], "storage_heat", storage_heat)
    _set(mapping["model"]["physics"], "ohm_inc_qf", 0)
    assert "model.physics.ohm_inc_qf" not in _missing(_report(mapping))


@pytest.mark.parametrize("storage_heat, asked", [
    ("ohm", True), ("dyohm_building", True),
    ("dyohm", False), ("stebbs", False), ("ehc", False), ("observed", False),
])
def test_presence_ohm_inc_qf_is_asked_for_only_where_it_is_read(sample, storage_heat, asked):
    """DyOHM and STEBBS use the net radiation of each surface, without QF (#3054)."""
    mapping = copy.deepcopy(sample)
    physics = mapping["model"]["physics"]
    physics["storage_heat"] = storage_heat
    physics.pop("ohm_inc_qf", None)
    path = "model.physics.ohm_inc_qf"
    report = _report(mapping)
    assert (path in _missing(report)) is asked
    asking = [i for i in report.issues if i.yaml_path == path and i.severity != "INFO"]
    assert bool(asking) is asked


@pytest.mark.parametrize("empty", [None, [], ""])
def test_presence_non_mapping_documents_still_lack_authored_roots(empty):
    assert find_missing_parameters_from_schema(empty) == [
        ("model", None, False), ("sites", None, False),
    ]
