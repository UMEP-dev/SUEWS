"""Systematic ``{value: null}`` rejection on non-optional RefValue fields.

gh#2087 (part of gh#2083): ``RefValue.value`` stays ``Optional[T]`` so
genuinely ``Optional[FlexibleRefValue(T)]`` fields can carry ``{value: null}``
when their governing physics block is inactive. Non-optional
``FlexibleRefValue(T)`` fields inherit ``DataModelBase`` and reject both bare
``null`` and ``{value: null}`` automatically; active biogenic CO2 methods also
reject explicit null on ``min_res_bioco2``; and ``suews validate`` leaves
omitted defaulted fields out of the updated YAML instead of writing null
placeholders over them.
"""

from __future__ import annotations

import copy
import importlib
from importlib.resources import files

from pydantic import BaseModel
import pytest
import yaml

from supy._run_rust import config_to_engine_yaml  # noqa: PLC2701
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.surface import PavedProperties
from supy.data_model.core.type import (
    NULL_REJECTED_FIELDS,
    DataModelBase,
    Reference,
    RefValue,
)
from supy.data_model.validation import validate_config
from supy.data_model.validation.pipeline.structure_checks import (
    create_clean_missing_param_annotation,
)
from supy.suews_sim import SUEWSSimulation

pytestmark = [
    pytest.mark.native,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-EMIT"),
]


@pytest.fixture(scope="module")
def sample_dict():
    text = (
        files("supy")
        .joinpath("sample_data", "sample_config.yml")
        .read_text(encoding="utf-8")
    )
    return yaml.safe_load(text)


def _is_core_config_model(attr: object, module_name: str) -> bool:
    if not isinstance(attr, type) or not issubclass(attr, BaseModel):
        return False
    if attr in {BaseModel, DataModelBase, Reference, RefValue}:
        return False
    return not issubclass(attr, RefValue) and attr.__module__ == module_name


def _block(data: dict, path: tuple[str, ...]) -> dict:
    block = data["sites"][0]
    for key in path:
        block = block[key]
    return block


def _unwrap(value):
    if isinstance(value, RefValue):
        return value.value
    return value["value"] if isinstance(value, dict) else value


def test_all_core_models_inherit_data_model_base():
    """Every config BaseModel in ``supy.data_model.core`` inherits ``DataModelBase``."""
    # ARRANGE
    core_modules = (
        "config",
        "human_activity",
        "hydro",
        "model",
        "ohm",
        "profile",
        "site",
        "state",
        "surface",
    )

    # ACT
    non_conforming = []
    for mod_name in core_modules:
        module = importlib.import_module(f"supy.data_model.core.{mod_name}")
        for attr_name in dir(module):
            attr = getattr(module, attr_name)
            if _is_core_config_model(attr, module.__name__) and not issubclass(
                attr, DataModelBase
            ):
                non_conforming.append(f"{mod_name}.{attr_name}")

    # ASSERT
    assert non_conforming == []


# (path inside sites[0], field_name, documented_default)
_NON_OPTIONAL_CASES = [
    (("properties", "land_cover", "paved"), "wet_threshold", 0.5),
    (("properties", "land_cover", "paved"), "state_limit", 10.0),
    (("properties", "land_cover", "grass"), "max_conductance", 0.5),
    (("properties", "land_cover", "water"), "flowchange", 0.0),
    (("initial_states", "grass"), "sdd_id", 0.0),
    (("initial_states",), "snowalb", 0.5),
]


@pytest.mark.parametrize(("path", "field", "default"), _NON_OPTIONAL_CASES)
@pytest.mark.parametrize("null_payload", [{"value": None}, None])
def test_non_optional_ref_fields_reject_wrapped_and_bare_null(
    sample_dict, path, field, default, null_payload
):
    """Non-optional FlexibleRefValue fields reject both ``{value: null}`` and ``null``."""
    # ARRANGE
    data = copy.deepcopy(sample_dict)
    _block(data, path)[field] = null_payload

    # ACT / ASSERT
    with pytest.raises(ValueError):
        SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(("path", "field", "default"), _NON_OPTIONAL_CASES)
def test_non_optional_ref_fields_emit_default_when_omitted(
    sample_dict, path, field, default
):
    """Omitting a defaulted non-optional field emits its model default and registers it."""
    # ARRANGE
    data = copy.deepcopy(sample_dict)
    del _block(data, path)[field]

    # ACT
    dump = SUEWSConfig.from_dict(data).model_dump(exclude_none=True, mode="json")

    # ASSERT
    assert field in NULL_REJECTED_FIELDS
    assert _unwrap(_block(dump, path)[field]) == pytest.approx(default)


def test_min_res_bioco2_rejects_explicit_null_under_active_biogenic_co2(sample_dict):
    """Under emissions method 22, omitting ``min_res_bioco2`` gives 0.1 while null fails."""
    # ARRANGE: omit gives 0.1 default
    omitted = copy.deepcopy(sample_dict)
    omitted["model"]["physics"]["emissions"] = {"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_local"}}
    del omitted["sites"][0]["properties"]["land_cover"]["grass"]["min_res_bioco2"]

    # ACT
    cfg = SUEWSConfig.from_dict(omitted)
    dump = cfg.model_dump(exclude_none=True, mode="json")

    # ASSERT
    assert _unwrap(
        dump["sites"][0]["properties"]["land_cover"]["grass"]["min_res_bioco2"]
    ) == pytest.approx(0.1)

    # ARRANGE / ACT / ASSERT: explicit null or {value: null} rejected when active
    for bad_val in (None, {"value": None}):
        bad = copy.deepcopy(sample_dict)
        bad["model"]["physics"]["emissions"] = {"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_local"}}
        bad["sites"][0]["properties"]["land_cover"]["grass"]["min_res_bioco2"] = bad_val
        with pytest.raises(ValueError, match="min_res_bioco2"):
            SUEWSConfig.from_dict(bad)


def test_min_res_bioco2_allows_null_when_biogenic_co2_is_disabled(sample_dict):
    """Under non-biogenic emissions (method 2), inactive ``min_res_bioco2`` stays nullable."""
    # ARRANGE
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = {"heat": "J11"}
    data["sites"][0]["properties"]["land_cover"]["grass"]["min_res_bioco2"] = {
        "value": None
    }

    # ACT
    cfg = SUEWSConfig.from_dict(data)

    # ASSERT
    assert cfg.sites[0].properties.land_cover.grass.min_res_bioco2.value is None


def test_updated_yaml_omits_defaulted_non_optional_fields_and_empty_blocks(
    sample_dict, tmp_path
):
    """The updated YAML holds no ``{value: null}`` for omitted defaulted core fields."""
    # ARRANGE: remove core defaulted fields and entire LUMPS block (all defaulted)
    sparse = copy.deepcopy(sample_dict)
    paved = sparse["sites"][0]["properties"]["land_cover"]["paved"]
    for key in ("wet_threshold", "state_limit"):
        del paved[key]
    del sparse["sites"][0]["properties"]["lumps"]

    user_yaml = tmp_path / "sparse.yml"
    uptodate_yaml = tmp_path / "updated_sparse.yml"
    user_yaml.write_text(yaml.safe_dump(sparse, sort_keys=False), encoding="utf-8")

    # ACT
    validate_config(user_yaml, forcing="off", write_outputs=True)
    updated_data = yaml.safe_load(uptodate_yaml.read_text(encoding="utf-8"))
    reloaded = SUEWSConfig.from_yaml(str(uptodate_yaml))

    # ASSERT: omitted defaulted fields were NOT overwritten with null placeholders
    updated_paved = updated_data["sites"][0]["properties"]["land_cover"]["paved"]
    for key in ("wet_threshold", "state_limit"):
        assert key not in updated_paved
    assert "lumps" not in updated_data["sites"][0]["properties"]
    reloaded_paved = reloaded.sites[0].properties.land_cover.paved
    assert _unwrap(reloaded_paved.wet_threshold) == pytest.approx(0.5)
    assert _unwrap(reloaded_paved.state_limit) == pytest.approx(10.0)


def test_create_clean_missing_param_annotation_skips_all_null_rejected_block():
    """A missing block whose fields are all null-rejected emits no empty YAML key."""
    # ARRANGE / ACT
    lines = create_clean_missing_param_annotation(
        "lumps",
        {
            "raincover": {"value": 1.0},
            "rainmaxres": {"value": 10.0},
            "drainrt": {"value": 0.25},
            "veg_type": {"value": 1},
        },
    )

    # ASSERT
    assert lines == []


def test_from_yaml_and_direct_model_reject_null_ref_value(sample_dict, tmp_path):
    """Both YAML loading and direct model instantiation reject ``{value: null}``."""
    # ARRANGE
    data = copy.deepcopy(sample_dict)
    data["sites"][0]["properties"]["land_cover"]["paved"]["wet_threshold"] = {"value": None}
    bad_yaml = tmp_path / "bad_wet_threshold.yml"
    bad_yaml.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    # ACT / ASSERT
    with pytest.raises(ValueError, match="wet_threshold"):
        SUEWSConfig.from_yaml(str(bad_yaml))
    with pytest.raises(ValueError, match="wet_threshold"):
        PavedProperties(wet_threshold=RefValue(None))
    with pytest.raises(ValueError, match="wet_threshold"):
        PavedProperties(wet_threshold={"value": None})


def test_create_clean_missing_param_annotation_keeps_critical_physics_block():
    """Critical physics blocks still emit placeholders when ``skip_null_rejected=False``."""
    # ARRANGE / ACT
    lines = create_clean_missing_param_annotation(
        "stebbs",
        {"capacitance": {"value": "default"}, "setpoint": {"value": "constant"}},
        skip_null_rejected=False,
    )

    # ASSERT
    assert lines[0] == "stebbs:"
    assert any("capacitance:" in line for line in lines)
    assert any("setpoint:" in line for line in lines)


def test_mutable_live_model_rejects_in_place_null_on_non_optional_ref(sample_dict):
    """Mutating ``.value = None`` or assigning null on a live model fails immediately."""
    # ARRANGE
    cfg = SUEWSConfig.from_dict(copy.deepcopy(sample_dict))
    paved = cfg.sites[0].properties.land_cover.paved
    original_wet_threshold = _unwrap(paved.wet_threshold)

    # ACT / ASSERT: in-place RefValue.value = None fails and leaves original value intact
    with pytest.raises(ValueError, match="wet_threshold needs a number"):
        paved.wet_threshold.value = None
    assert _unwrap(paved.wet_threshold) == pytest.approx(original_wet_threshold)

    # Direct attribute null assignments also fail immediately
    for bad_val in (None, RefValue(None), {"value": None}):
        with pytest.raises(ValueError, match="wet_threshold needs a number"):
            paved.wet_threshold = bad_val
    assert _unwrap(paved.wet_threshold) == pytest.approx(original_wet_threshold)

    # Deepcopy preserves the non-optional binding
    cloned = copy.deepcopy(cfg)
    with pytest.raises(ValueError, match="wet_threshold needs a number"):
        cloned.sites[0].properties.land_cover.paved.wet_threshold.value = None

    # Assigning a new RefValue binds it so a later .value = None is also rejected
    paved.wet_threshold = RefValue(0.45)
    assert _unwrap(paved.wet_threshold) == pytest.approx(0.45)
    with pytest.raises(ValueError, match="wet_threshold needs a number"):
        paved.wet_threshold.value = None


def test_mutable_model_positive_controls_and_optional_ref_allowed(sample_dict):
    """Valid typed edits succeed and genuinely Optional RefValue(None) stays allowed."""
    # ARRANGE
    cfg = SUEWSConfig.from_dict(copy.deepcopy(sample_dict))

    # ACT: valid live edit before SUEWSSimulation and after SUEWSSimulation
    cfg.sites[0].properties.land_cover.paved.emis.value = 0.90
    sim = SUEWSSimulation(cfg)
    engine_before = yaml.safe_load(config_to_engine_yaml(sim.config))
    sim.config.sites[0].properties.land_cover.paved.emis.value = 0.88
    engine_after = yaml.safe_load(config_to_engine_yaml(sim.config))

    # Genuinely optional field and standalone RefValue(None) remain nullable
    sim.config.sites[0].initial_states.evetr.alb_id.value = None
    standalone = RefValue(None)

    # ASSERT
    assert _unwrap(
        engine_before["sites"][0]["properties"]["land_cover"]["paved"]["emis"]
    ) == pytest.approx(0.90)
    assert _unwrap(
        engine_after["sites"][0]["properties"]["land_cover"]["paved"]["emis"]
    ) == pytest.approx(0.88)
    assert sim.config.sites[0].initial_states.evetr.alb_id.value is None
    assert standalone.value is None


def test_simulation_routes_reject_mutated_null_before_and_after_construction(
    sample_dict,
):
    """Both before- and after-construction ``SUEWSSimulation`` routes reject null edits."""
    # Route 1: mutate config before SUEWSSimulation(cfg)
    cfg_before = SUEWSConfig.from_dict(copy.deepcopy(sample_dict))
    with pytest.raises(ValueError, match="wet_threshold needs a number"):
        cfg_before.sites[0].properties.land_cover.paved.wet_threshold.value = None

    # Route 2: construct SUEWSSimulation, then mutate sim.config before run/export
    sim = SUEWSSimulation(SUEWSConfig.from_dict(copy.deepcopy(sample_dict)))
    with pytest.raises(ValueError, match="wet_threshold needs a number"):
        sim.config.sites[0].properties.land_cover.paved.wet_threshold.value = None
    with pytest.raises(ValueError, match="wet_threshold needs a number"):
        sim.config.sites[0].properties.land_cover.paved.wet_threshold = None
    with pytest.raises(ValueError, match="wet_threshold needs a number"):
        sim.config.sites[0].properties.land_cover.paved.wet_threshold = RefValue(None)


@pytest.mark.parametrize("field", ["sfr", "emis", "alb"])
def test_handoffs_refuse_a_null_surface_value_the_run_needs(sample_dict, field):
    """A value without a default may be null in the model, but not reach the engine."""
    # ARRANGE
    cfg = SUEWSConfig.from_dict(copy.deepcopy(sample_dict))
    getattr(cfg.sites[0].properties.land_cover.paved, field).value = None

    # ACT / ASSERT
    with pytest.raises(ValueError, match=rf"paved\.{field} needs a number"):
        SUEWSSimulation(cfg)
    with pytest.raises(ValueError, match=rf"paved\.{field} needs a number"):
        config_to_engine_yaml(cfg)


def test_public_handoffs_reject_mutated_null_min_res_bioco2_when_active(
    sample_dict, sample_forcing_parsed
):
    """Mutating ``min_res_bioco2.value = None`` under active biogenic CO2 fails handoff."""
    # ARRANGE: Route 1 -- mutate before SUEWSSimulation(cfg)
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = {"heat": "J11", "co2": {"anthropogenic": "qf_linked", "biogenic": "bellucco_local"}}
    cfg = SUEWSConfig.from_dict(data)
    cfg.sites[0].properties.land_cover.grass.min_res_bioco2.value = None

    # ACT / ASSERT
    with pytest.raises(ValueError, match="min_res_bioco2"):
        SUEWSSimulation(cfg)
    with pytest.raises(ValueError, match="min_res_bioco2"):
        config_to_engine_yaml(cfg)

    # ARRANGE: Route 2 -- construct valid SUEWSSimulation, then mutate sim.config
    _, df_short = sample_forcing_parsed(12)
    sim = SUEWSSimulation(SUEWSConfig.from_dict(copy.deepcopy(data)))
    sim.update_forcing(df_short)
    sim.config.sites[0].properties.land_cover.grass.min_res_bioco2.value = None

    # ACT / ASSERT: rejected before Rust bridge serialization / execution
    with pytest.raises(ValueError, match="min_res_bioco2"):
        config_to_engine_yaml(sim.config)
    with pytest.raises(ValueError, match="min_res_bioco2"):
        sim.run(end_date=df_short.index[-1])
