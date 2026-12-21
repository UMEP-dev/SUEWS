"""Unit and integration tests for Stack 2 g: style ledger, patch normalisation and frozen documents."""

from __future__ import annotations

from copy import deepcopy
from dataclasses import FrozenInstanceError, dataclass
import datetime
from enum import Enum, IntEnum, StrEnum
from fractions import Fraction
from importlib.resources import files
import ipaddress
import math
from pathlib import Path, PurePosixPath
from types import MappingProxyType
from zoneinfo import ZoneInfo

import numpy as np
from pydantic import (
    BaseModel,
    PrivateAttr,
)
import pytest
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.pipeline.document import (
    ConfigDocument,
    ConfigPatch,
    MappingKey,
    PathStyle,
    StyleLedger,
    apply_nullify_tree_at_path,
    apply_patches_in_place,
    canonicalise_path,
    deep_freeze,
    format_path_tokens,
    nullify_tree_in_place,
    parse_path_tokens,
    path_exists,
    read_raw_path,
    thaw_copy,
    _read_instance_dict,
)
from supy.data_model.validation.pipeline.patch_normaliser import (
    collect_nullifiable_entries,
    collect_nullifiable_values,
    invert_patches,
    normalise_patches,
    read_original_unwrapped,
)
from supy.data_model.validation.pipeline.patches import (
    PatchPlan,
    PlannedAdjustment,
    plan_land_cover_fraction_patches,
    plan_model_dependent_nullification_patches,
    plan_rcmethod_patches,
    plan_seasonal_patches,
    plan_setpointmethod_patches,
    plan_stebbsmethod_wwr_patches,
)
from supy.data_model.validation.catalogue import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.pipeline.style_ledger import dump_yaml_with_style
from supy.data_model.validation.rules import (
    ControlView,
    LandCoverView,
    PhysicsView,
    SiteView,
    SurfaceView,
    TypedConfigView,
    VerticalLayersView,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-ERROR", "C-SCHEMA"),
]


def _load_sample_text() -> str:
    return (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )


# ---------------------------------------------------------------------------
# Pillar 1: StyleLedger & style-preserving ConfigDocument
# ---------------------------------------------------------------------------


def test_style_ledger_captures_yaml_ast_styles_lines_and_comments() -> None:
    """StyleLedger.from_yaml_text records wrapper, flow, quote, key-order, line, and comments."""
    raw_yaml = (
        "# Top file header\n"
        "# Second comment line\n"
        "name: 'London'\n"
        'description: "Urban test"\n'
        "sites:\n"
        "  - name: 'KCL'\n"
        "    gridiv: {value: 42, ref: {desc: 'site id'}}\n"
        "    properties:\n"
        "      lat: 51.5\n"
        "      lng: {value: -0.1, ref: {DOI: '10.1000/lng'}}\n"
        "      ie_start: {ref: {desc: 'disabled placeholder'}}\n"
        "      dz: [0.2, 0.1, 0.5]\n"
        "      k: {value: [1.2, 1.1, 1.5], ref: {ID: 'K1'}}\n"
    )
    doc = ConfigDocument.from_text(raw_yaml, normalise=False)
    ledger = doc.style_ledger

    assert ledger.leading_comments == ("# Top file header", "# Second comment line")
    assert ledger.wrapper_style("name") == "bare"
    assert ledger.get("name").scalar_style == "'"
    assert ledger.source_line("name") == 3
    assert ledger.get("description").scalar_style == '"'
    assert ledger.wrapper_style("sites[0].gridiv") == "ref_value"
    assert ledger.get("sites[0].gridiv").flow_style is True
    assert ledger.ref_metadata("sites[0].gridiv") == {"desc": "site id"}
    assert ledger.wrapper_style("sites[0].properties.lat") == "bare"
    assert ledger.wrapper_style("sites[0].properties.lng") == "ref_value"
    assert ledger.wrapper_style("sites[0].properties.ie_start") == "ref_only"
    assert ledger.ref_metadata("sites[0].properties.ie_start") == {
        "desc": "disabled placeholder"
    }
    assert ledger.get("sites[0].properties.dz").flow_style is True
    assert ledger.get("sites[0].properties.k").flow_style is True
    assert ledger.get("sites[0].properties.k").value_flow_style is True

    # Ledger entries and ref metadata are deeply immutable.
    with pytest.raises(TypeError):
        ledger.entries["name"] = PathStyle()  # type: ignore[index]
    with pytest.raises(TypeError):
        ledger.ref_metadata("sites[0].gridiv")["desc"] = "mutated"  # type: ignore[index]


def test_style_ledger_preserves_style_across_delete_reinsert_rename_and_dump() -> None:
    """Deleting and re-inserting or renaming paths preserves authored style and YAML layout."""
    raw_yaml = (
        "# Author header\n"
        "name: 'London'\n"
        "label: plain_text\n"
        "sites:\n"
        "  - gridiv: 1\n"
        "    properties:\n"
        "      soil_depth: {value: 350.0, ref: {desc: 'legacy depth'}}\n"
        "      snowalb: 0.5\n"
        "      dz: [0.2, 0.1, 0.5]\n"
    )
    doc = ConfigDocument.from_text(raw_yaml, normalise=True)

    # Normalising keeps the wrapped soil_depth's style and ref.
    assert doc.read("sites[0].properties.soil_depth") == pytest.approx(350.0)
    assert (
        doc.style_ledger.wrapper_style("sites[0].properties.soil_depth") == "ref_value"
    )
    assert doc.style_ledger.ref_metadata("sites[0].properties.soil_depth") == {
        "desc": "legacy depth"
    }

    # Delete bare snowalb and wrapped soil_depth, then re-set both:
    # the style ledger restores bare style for snowalb and RefValue+ref for soil_depth.
    after_del = doc.apply_patches([
        ConfigPatch("sites[0].properties.snowalb", "delete"),
        ConfigPatch("sites[0].properties.soil_depth", "delete"),
    ])
    assert "snowalb" not in after_del.data["sites"][0]["properties"]
    assert "soil_depth" not in after_del.data["sites"][0]["properties"]

    restored = after_del.apply_patches([
        ConfigPatch("sites[0].properties.snowalb", "set", 0.6),
        ConfigPatch("sites[0].properties.soil_depth", "set", 400.0),
        ConfigPatch("name", "set", "Paris"),
        # Patch plain string to YAML-reserved string "true": must remain str on round-trip!
        ConfigPatch("label", "set", "true"),
    ])
    assert restored.data["sites"][0]["properties"]["snowalb"] == pytest.approx(0.6)
    assert restored.data["sites"][0]["properties"]["soil_depth"] == {
        "value": 400.0,
        "ref": {"desc": "legacy depth"},
    }

    dumped = restored.dump_yaml(preserve_style=True, preserve_leading_comments=True)
    assert dumped.startswith("# Author header\n")
    assert "name: 'Paris'" in dumped
    assert "[0.2, 0.1, 0.5]" in dumped
    assert "{value: 400.0, ref: {desc: legacy depth}}" in dumped
    # Round-trip invariant: yaml.safe_load matches data exactly (including str "true").
    reloaded = yaml.safe_load(dumped)
    assert reloaded == restored.data
    assert reloaded["label"] == "true"
    assert isinstance(reloaded["label"], str)


def test_style_ledger_dominant_style_and_remap_paths() -> None:
    """dominant_wrapper_style reflects majority authoring style and remap_paths copies subtrees."""
    bare_ledger = StyleLedger.from_mapping({"a": 1, "b": 2, "c": {"value": 3}})
    assert bare_ledger.dominant_wrapper_style == "bare"

    wrapped_ledger = StyleLedger.from_mapping({
        "a": {"value": 1},
        "b": {"value": 2},
        "c": 3,
    })
    assert wrapped_ledger.dominant_wrapper_style == "ref_value"

    remapped = bare_ledger.remap_paths({"c": "nested.c"})
    assert remapped.wrapper_style("nested.c") == "ref_value"
    assert "c" in remapped and "nested.c" in remapped
    assert StyleLedger.empty().paths() == ()


# ---------------------------------------------------------------------------
# Pillar 2: Patch Normalisation Carrying Original Values & Inversion
# ---------------------------------------------------------------------------


def test_normalise_patches_captures_original_values_existence_and_style() -> None:
    """normalise_patches fills old_value, had_original, original_style, and original_ref."""
    doc = ConfigDocument.from_dict(
        {
            "sites": [
                {
                    "properties": {
                        "lat": {"value": 51.5, "ref": {"desc": "obs"}},
                        "lng": -0.1,
                        "nullable": None,
                        "placeholder": {"ref": {"desc": "keep"}},
                    }
                }
            ]
        },
        normalise=False,
    )
    snapshot = deepcopy(doc.data)

    raw_patches = [
        ConfigPatch("sites[0].properties.lat", "set", 52.0),
        ConfigPatch("sites[0].properties.lng", "set", 0.2),
        ConfigPatch("sites[0].properties.nullable", "set", 10.0),
        ConfigPatch(
            "sites[0].properties.brand_new", "set", 99.0, default_wrapped=False
        ),
        ConfigPatch("sites[0].properties.placeholder", "set", 7.0),
    ]
    normalised = normalise_patches(raw_patches, doc)

    # Target document was never mutated.
    assert doc.data == snapshot
    assert len(normalised) == 5

    by_path = {p.path: p for p in normalised}
    assert by_path["sites[0].properties.lat"].old_value == pytest.approx(51.5)
    assert by_path["sites[0].properties.lat"].had_original is True
    assert by_path["sites[0].properties.lat"].original_style == "ref_value"
    assert by_path["sites[0].properties.lat"].original_ref == {"desc": "obs"}

    assert by_path["sites[0].properties.lng"].old_value == pytest.approx(-0.1)
    assert by_path["sites[0].properties.lng"].had_original is True
    assert by_path["sites[0].properties.lng"].original_style == "bare"

    assert by_path["sites[0].properties.nullable"].old_value is None
    assert by_path["sites[0].properties.nullable"].had_original is True

    assert by_path["sites[0].properties.brand_new"].old_value is None
    assert by_path["sites[0].properties.brand_new"].had_original is False

    assert by_path["sites[0].properties.placeholder"].old_value is None
    assert by_path["sites[0].properties.placeholder"].had_original is True
    assert by_path["sites[0].properties.placeholder"].original_style == "ref_only"
    assert by_path["sites[0].properties.placeholder"].original_ref == {"desc": "keep"}

    # Apply forward, then invert: exact lossless round-trip back to original doc.data!
    applied = doc.apply_patches(normalised)
    reverted = applied.apply_patches(invert_patches(normalised))
    assert reverted.data == snapshot


def test_normalise_patches_expands_nullify_tree_matches_in_place_and_inverts() -> None:
    """Expanding nullify_tree matches nullify_tree_in_place and inverts losslessly."""
    tree = {
        "ref": {"desc": "section provenance"},
        "stebbs": {
            "alpha": {"value": 1.5, "ref": {"ID": "A1"}},
            "beta": 2.5,
            "vec": {"value": [1.0, 2.0], "ref": {"ID": "V1"}},
            "bare_vec": [3.0, 4.0],
            "ref_only": {"ref": {"desc": "placeholder"}},
            "keep_key": 9.9,
            "wrapped_list": {
                "value": [
                    {"value": 10, "ref": {"source": "obs"}},
                    {"ref": {"source": "empty"}},
                ],
                "ref": {"source": "array"},
            },
        },
    }
    doc = ConfigDocument.from_dict(tree, normalise=False)
    nullify_patch = ConfigPatch(
        "stebbs", "nullify_tree", skip_keys=("keep_key",), reason="STEBBS disabled"
    )

    # 1. Expanded atomic patches carry original values and match nullify_tree_in_place.
    expanded = doc.normalise_patches([nullify_patch], expand_nullify_tree=True)
    assert all(p.action == "set" for p in expanded)
    assert all(p.had_original is True for p in expanded)
    old_by_path = {p.path: p.old_value for p in expanded}
    assert old_by_path == {
        "stebbs.alpha": 1.5,
        "stebbs.beta": 2.5,
        "stebbs.vec": [1.0, 2.0],
        "stebbs.bare_vec[0]": 3.0,
        "stebbs.bare_vec[1]": 4.0,
        "stebbs.wrapped_list.value[0]": 10,
    }

    expected_in_place = deepcopy(tree)
    nullify_tree_in_place(
        expected_in_place["stebbs"], skip_keys=frozenset({"keep_key"})
    )
    applied = doc.apply_patches(expanded)
    assert applied.data == expected_in_place

    # Inverting expanded patches restores the exact original tree including ref metadata.
    reverted = applied.apply_patches(invert_patches(expanded))
    assert reverted.data == tree

    # 2. Snapshot mode (expand_nullify_tree=False) retains nullify_tree with original leaf map.
    unexpanded = doc.normalise_patches([nullify_patch], expand_nullify_tree=False)
    assert len(unexpanded) == 1
    assert unexpanded[0].action == "nullify_tree"
    assert unexpanded[0].had_original is True
    assert unexpanded[0].old_value == {
        "alpha": 1.5,
        "beta": 2.5,
        "vec": [1.0, 2.0],
        "bare_vec[0]": 3.0,
        "bare_vec[1]": 4.0,
        "wrapped_list.value[0]": 10,
    }


def test_normalise_patches_coalescing_barriers_and_type_safe_noops() -> None:
    """Coalescing keeps initial old_value, respects ancestor/descendant barriers, and drops true no-ops."""
    doc = ConfigDocument.from_dict(
        {"a": 1, "b": {"x": 10}, "flag": True, "nan_val": float("nan")},
        normalise=False,
    )

    # Sequential same-path chain: set(a, 2) -> set(a, 3) coalesces with old_value=1.
    chained = doc.normalise_patches([
        ConfigPatch("a", "set", 2),
        ConfigPatch("a", "set", 3),
    ])
    assert len(chained) == 1
    assert chained[0].old_value == 1
    assert chained[0].new_value == 3

    # Set then delete on originally absent key cancels out completely.
    cancelled = doc.normalise_patches([
        ConfigPatch("absent_key", "set", 42),
        ConfigPatch("absent_key", "delete"),
    ])
    assert cancelled == []

    # Delete then restore to original value cancels out as a net no-op.
    restored_noop = doc.normalise_patches([
        ConfigPatch("a", "delete"),
        ConfigPatch("a", "set", 1),
    ])
    assert restored_noop == []

    # Type-safe equality: setting int 1 -> bool True is NOT a no-op; nan -> nan IS a no-op.
    type_change = doc.normalise_patches([
        ConfigPatch("a", "set", True),
        ConfigPatch("flag", "set", 1),
        ConfigPatch("nan_val", "set", float("nan")),
        ConfigPatch("never_existed", "delete"),
    ])
    assert [p.path for p in type_change] == ["a", "flag"]
    assert type_change[0].old_value == 1 and type_change[0].new_value is True
    assert type_change[1].old_value is True and type_change[1].new_value == 1

    # Ancestor/descendant barrier: set(b.x, 20) -> delete(b) -> set(b.x, 30) must NOT merge across delete(b).
    barrier_patches = [
        ConfigPatch("b.x", "set", 20),
        ConfigPatch("b", "delete"),
        ConfigPatch("b.x", "set", 30, default_wrapped=False),
    ]
    norm_barrier = doc.normalise_patches(barrier_patches)
    assert len(norm_barrier) == 3
    assert (
        doc.apply_patches(norm_barrier).data == doc.apply_patches(barrier_patches).data
    )
    assert doc.apply_patches(norm_barrier).apply_patches(
        invert_patches(norm_barrier)
    ).data == {
        "a": 1,
        "b": {"x": 10},
        "flag": True,
        "nan_val": pytest.approx(float("nan"), nan_ok=True),
    }


def test_patch_plan_normalised_and_phase_b_planners_carry_original_values() -> None:
    """All Phase B patch planners carry original values and invert cleanly via PatchPlan.normalised."""
    cfg = {
        "model": {
            "physics": {
                "stebbs": {
                    "enabled": False,
                    "capacitance": 0,
                    "setpoint": 0,
                },
                "emissions": 2,
            }
        },
        "sites": [
            {
                "gridiv": 7,
                "properties": {
                    "lat": 51.5,
                    "lng": -0.1,
                    "timezone": 1,
                    "land_cover": {
                        "paved": {"sfr": "0.600002"},
                        "bldgs": {"sfr": {"value": 0.4, "ref": {"ID": "b"}}},
                        # Omitted surfaces default to sfr = 1/7 in the model.
                        "evetr": {"sfr": 0.0},
                        "dectr": {"sfr": 0.0},
                        "grass": {"sfr": 0.0},
                        "bsoil": {"sfr": 0.0},
                        "water": {"sfr": 0.0},
                    },
                    "stebbs": {
                        "internal_shading": {"value": 1, "ref": {"ID": "sh"}},
                    },
                    "anthropogenic_emissions": {
                        "co2": {"emission_co2_point_source": 1.2},
                    },
                    "building_archetype": {
                        "fraction_heat_capacity_wall_external": 0.25,
                        "profile_setpoint_temperature_heating_air": {
                            "working_day": {"1": 20.0},
                        },
                    },
                },
                "initial_states": {
                    "snowalb": 0.55,
                },
            }
        ],
    }
    doc = ConfigDocument.from_dict(cfg, normalise=False)

    lc_plan = plan_land_cover_fraction_patches(doc.data)
    assert lc_plan.patches[0].old_value == "0.600002"
    assert lc_plan.patches[0].had_original is True

    null_plan = plan_model_dependent_nullification_patches(doc.data)
    assert all(p.action == "nullify_tree" for p in null_plan.patches)
    assert all(isinstance(p.old_value, dict) and p.old_value for p in null_plan.patches)
    assert all(p.had_original is True for p in null_plan.patches)

    norm_null = null_plan.normalised(doc)
    assert all(p.action == "set" for p in norm_null.patches)
    assert all(p.had_original is True for p in norm_null.patches)
    applied = norm_null.apply_to_document(doc)
    reverted = applied.apply_patches(norm_null.invert())
    assert reverted.data == doc.data

    # Seasonal delete of snowalb + timezone patch also round-trip losslessly.
    seasonal = plan_seasonal_patches(doc.data, "2012-07-01", 2012).normalised(doc)
    assert seasonal.patches
    assert (
        seasonal.apply_to_document(doc).apply_patches(seasonal.invert()).data
        == doc.data
    )

    # Empty planners for inactive options normalise cleanly to empty plans.
    assert plan_rcmethod_patches(doc.data).normalised(doc).patches == []
    assert plan_stebbsmethod_wwr_patches(doc.data).normalised(doc).patches == []
    sp_plan = plan_setpointmethod_patches(doc.data, skip_when_stebbs_off=False)
    assert sp_plan.patches[0].old_value == {"1": 20.0}
    sp_norm = sp_plan.normalised(doc)
    assert (
        sp_norm.apply_to_document(doc).apply_patches(sp_norm.invert()).data == doc.data
    )


def test_patch_normaliser_error_guards_and_defensive_copies() -> None:
    """Error cases raise ValueError and ConfigPatch isolates mutable caller payloads."""
    caller_list = [1.0, 2.0]
    patch = ConfigPatch("x", "set", new_value=caller_list, old_value={"k": [3]})
    caller_list.append(99.0)
    assert patch.new_value == [1.0, 2.0]

    with pytest.raises(ValueError, match="unexpanded 'nullify_tree'"):
        invert_patches([ConfigPatch("a", "nullify_tree", had_original=True)])
    with pytest.raises(ValueError, match="had_original is unknown"):
        invert_patches([ConfigPatch("a", "set", 1)])
    with pytest.raises(ValueError, match="Malformed YAML path"):
        canonicalise_path("sites[0]..lat")
    with pytest.raises(ValueError, match="Unsupported patch action"):
        normalise_patches([ConfigPatch("a", "bogus")], {})  # type: ignore[arg-type]

    assert format_path_tokens(parse_path_tokens("sites[0].properties.lat")) == (
        "sites[0].properties.lat"
    )
    assert path_exists({"a": None}, "a") is True
    assert path_exists({"a": None}, "b") is False
    assert read_raw_path({"a": {"value": 5}}, "a") == {"value": 5}
    assert read_original_unwrapped({"a": {"value": 5}}, "a") == (True, 5)
    assert read_original_unwrapped({}, "a") == (False, None)
    assert collect_nullifiable_entries({"x": 1}, prefix="p") == [("p.x", 1, None)]
    assert collect_nullifiable_values({"x": 1}) == {"x": 1}


# ---------------------------------------------------------------------------
# Pillar 3: Read-Only Typed View (TypedConfigView)
# ---------------------------------------------------------------------------


def test_typed_config_view_is_deeply_immutable_and_provides_typed_subviews() -> None:
    """TypedConfigView deeply freezes raw dicts, stebbs_block, and exposes typed sub-views."""
    raw = {
        "model": {
            "control": {
                "start_time": "2012-01-01",
                "end_time": "2012-01-02",
                "tstep": {"value": 300},
                "forcing": {"file": "forcing.txt"},
            },
            "physics": {
                "net_radiation": 1003,
                "storage_heat": 5,
                "stebbs": {"enabled": True, "capacitance": 0},
            },
        },
        "sites": [
            {
                "name": "London",
                "gridiv": {"value": 12},
                "properties": {
                    "lat": {"value": 51.5},
                    "lng": -0.1,
                    "alt": 40.0,
                    "timezone": 0,
                    "z": 35.0,
                    "land_cover": {
                        "paved": {"sfr": 0.4},
                        "bldgs": {"sfr": {"value": 0.6}},
                    },
                    "vertical_layers": {
                        "nlayer": {"value": 2},
                        "height": [0.0, 10.0, 20.0],
                        "building_frac": [0.6, 0.3],
                        "veg_frac": [0.0, 0.0],
                    },
                },
            }
        ],
    }

    view = TypedConfigView.from_mapping(raw)
    assert isinstance(view.control, ControlView)
    assert isinstance(view.physics, PhysicsView)
    assert isinstance(view.sites[0], SiteView)
    assert view.control.start_time == "2012-01-01"
    assert view.control.end_time == "2012-01-02"
    assert view.control.tstep == pytest.approx(300.0)
    assert view.control.forcing_file == "forcing.txt"

    site = view.sites[0]
    assert site.lat == pytest.approx(51.5)
    assert site.lng == pytest.approx(-0.1)
    assert site.alt == pytest.approx(40.0)
    assert site.timezone == pytest.approx(0.0)
    assert site.z == pytest.approx(35.0)

    lc_view = site.land_cover_view
    assert isinstance(lc_view, LandCoverView)
    assert isinstance(lc_view.surface("bldgs"), SurfaceView)
    assert lc_view.sfr("bldgs") == pytest.approx(0.6)
    assert lc_view.active_surfaces() == ("paved", "bldgs")
    assert dict(lc_view.fraction_map()) == {"paved": 0.4, "bldgs": 0.6}

    vl_view = site.vertical_layers_view
    assert isinstance(vl_view, VerticalLayersView)
    assert vl_view.nlayer == 2
    assert vl_view.heights == (0.0, 10.0, 20.0)
    assert vl_view.building_frac == (0.6, 0.3)
    assert vl_view.last_nonzero_height == pytest.approx(20.0)

    # Mutating caller's dict after creating view does not affect the frozen view.
    raw["sites"][0]["properties"]["lat"]["value"] = -80.0
    assert site.lat == pytest.approx(51.5)

    # Every container on the view is deeply immutable.
    with pytest.raises(FrozenInstanceError):
        view.physics = PhysicsView()  # type: ignore[misc]
    with pytest.raises(TypeError):
        view.raw["model"] = {}  # type: ignore[index]
    with pytest.raises(TypeError):
        view.physics.raw["storage_heat"] = 1  # type: ignore[index]
    with pytest.raises(TypeError):
        view.physics.stebbs_block["capacitance"] = 2  # type: ignore[index]
    with pytest.raises(TypeError):
        site.properties["lat"] = 0.0  # type: ignore[index]
    with pytest.raises(TypeError):
        site.land_cover["paved"]["sfr"] = 0.9  # type: ignore[index]
    with pytest.raises(TypeError):
        lc_view.surfaces["paved"] = SurfaceView("paved")  # type: ignore[index]
    assert isinstance(deep_freeze({"k": [1, {2}]}), MappingProxyType)


def test_rules_registry_reuses_the_context_view(
    monkeypatch: pytest.MonkeyPatch,
) -> None:
    """RulesRegistry reads context.view instead of rebuilding it for every rule."""

    # Verify RulesRegistry.run_validation uses context.view without calling from_mapping per rule.
    sample_dict = yaml.safe_load(_load_sample_text())
    ctx = ValidationContext(yaml_data=sample_dict, model_year=2012)

    from_mapping_calls = 0
    orig_from_mapping = TypedConfigView.from_mapping.__func__

    @classmethod
    def _counting_from_mapping(cls, data):
        nonlocal from_mapping_calls
        from_mapping_calls += 1
        return orig_from_mapping(cls, data)

    monkeypatch.setattr(TypedConfigView, "from_mapping", _counting_from_mapping)
    results = RulesRegistry(context=ctx).run_validation()
    assert results
    assert from_mapping_calls == 0
    assert math.isfinite(ctx.view.sites[0].lat or 0.0)


def test_coalescing_preserves_insertion_wrapper_representation_and_rollback() -> None:
    """Coalescing keeps the representation established by the first insertion and rolls back ancestors/raw entries."""
    # Both orders of default_wrapped on newly inserted keys match sequential application.
    for first_wrap, second_wrap in ((False, True), (True, False)):
        patches = [
            ConfigPatch("a", "set", 1, default_wrapped=first_wrap),
            ConfigPatch("a", "set", 2, default_wrapped=second_wrap),
        ]
        seq_target: dict[str, object] = {}
        apply_patches_in_place(seq_target, patches)

        norm = normalise_patches(patches, {})
        norm_target: dict[str, object] = {}
        apply_patches_in_place(norm_target, norm)
        assert norm_target == seq_target

        apply_patches_in_place(norm_target, invert_patches(norm))
        assert norm_target == {}

    # Implicit parent creation is undone cleanly for both missing and null ancestors.
    for initial in ({}, {"a": None}):
        base = deepcopy(initial)
        patches = [
            ConfigPatch("a.b.c", "set", 1, default_wrapped=False),
            ConfigPatch("a.d", "set", 2, default_wrapped=False),
        ]
        norm = normalise_patches(patches, base)
        working = deepcopy(base)
        apply_patches_in_place(working, norm)
        assert working == {"a": {"b": {"c": 1}, "d": 2}}
        apply_patches_in_place(working, invert_patches(norm))
        assert working == initial

    # Bare overwritten by RefValue dict restores exact bare entry on invert.
    bare_base = {"a": 1}
    wrap_patches = normalise_patches(
        [ConfigPatch("a", "set", {"value": 2}, default_wrapped=False)], bare_base
    )
    bare_work = deepcopy(bare_base)
    apply_patches_in_place(bare_work, wrap_patches)
    assert bare_work == {"a": {"value": 2}}
    apply_patches_in_place(bare_work, invert_patches(wrap_patches))
    assert bare_work == {"a": 1}

    # Explicit {"value": 1, "ref": None} deleted and restored retains the "ref": None key.
    null_ref_base = {"a": {"value": 1, "ref": None}}
    del_patches = normalise_patches([ConfigPatch("a", "delete")], null_ref_base)
    del_work = deepcopy(null_ref_base)
    apply_patches_in_place(del_work, del_patches)
    assert del_work == {}
    apply_patches_in_place(del_work, invert_patches(del_patches))
    assert del_work == {"a": {"value": 1, "ref": None}}


def test_nullification_preserves_key_identity_and_unexpanded_scalar_targets() -> None:
    """Expanded nullification matches direct nullification for int/punctuated keys; unexpanded keeps scalar roots."""
    raw_special = {
        "profile": {
            1: 7,
            "1": 8,
            "a.b": 3,
            "x[0]": 4,
        }
    }
    direct = deepcopy(raw_special)
    assert apply_nullify_tree_at_path(direct, "profile") is True
    assert direct == {"profile": {1: None, "1": None, "a.b": None, "x[0]": None}}

    expanded = normalise_patches(
        [ConfigPatch("profile", "nullify_tree")], raw_special, expand_nullify_tree=True
    )
    via_expanded = deepcopy(raw_special)
    apply_patches_in_place(via_expanded, expanded)
    assert via_expanded == direct

    apply_patches_in_place(via_expanded, invert_patches(expanded))
    assert via_expanded == raw_special

    # Unexpanded nullify_tree on a scalar target keeps the patch and records {"": old}.
    scalar_base = {"x": 1}
    unexpanded = normalise_patches(
        [ConfigPatch("x", "nullify_tree")], scalar_base, expand_nullify_tree=False
    )
    assert len(unexpanded) == 1
    assert unexpanded[0].action == "nullify_tree"
    assert unexpanded[0].old_value == {"": 1}

    applied_unexp = deepcopy(scalar_base)
    apply_patches_in_place(applied_unexp, unexpanded)
    applied_exp = deepcopy(scalar_base)
    apply_patches_in_place(
        applied_exp,
        normalise_patches(
            [ConfigPatch("x", "nullify_tree")], scalar_base, expand_nullify_tree=True
        ),
    )
    assert applied_unexp == applied_exp == {"x": None}


def test_defensive_copying_immutability_and_scalar_sequence_quoting() -> None:
    """Proxy-backed inputs are detached, tuple payloads copied, and scalar list quotes preserved."""
    # Caller-supplied MappingProxyType backing dicts cannot mutate StyleLedger/PathStyle/ConfigPatch.
    backing_entries = {"a": PathStyle(wrapper_style="bare")}
    ledger = StyleLedger(entries=MappingProxyType(backing_entries))
    backing_entries["b"] = PathStyle(wrapper_style="ref_value")
    assert "b" not in ledger

    backing_ref = {"desc": "orig", "nested": {"k": 1}}
    style = PathStyle(wrapper_style="ref_value", ref=MappingProxyType(backing_ref))
    backing_ref["desc"] = "mutated"
    backing_ref["nested"]["k"] = 99
    assert style.ref is not None
    assert style.ref["desc"] == "orig"
    assert style.ref["nested"]["k"] == 1

    backing_patch_ref = {"desc": "patch-ref"}
    payload = ([1], {"k": [2]})
    old_payload = ([3],)
    patch = ConfigPatch(
        "x",
        "set",
        payload,
        old_value=old_payload,
        original_ref=MappingProxyType(backing_patch_ref),
    )
    backing_patch_ref["desc"] = "tampered"
    payload[0].append(99)
    payload[1]["k"].append(88)
    old_payload[0].append(77)
    assert patch.original_ref is not None
    assert patch.original_ref["desc"] == "patch-ref"
    assert patch.new_value == ([1], {"k": [2]})
    assert patch.old_value == ([3],)

    # Scalar sequence elements preserve authored single/double quotes (bare and wrapped).
    seq_yaml = "names: ['London', \"Paris\"]\nwrapped:\n  value: ['Alpha', \"Beta\"]\n"
    doc = ConfigDocument.from_text(seq_yaml, normalise=False)
    dumped = doc.dump_yaml(preserve_style=True)
    assert "'London'" in dumped
    assert '"Paris"' in dumped
    assert "'Alpha'" in dumped
    assert '"Beta"' in dumped
    assert yaml.safe_load(dumped) == yaml.safe_load(seq_yaml)


def test_vertical_layers_nlayer_and_source_dir_validation(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """VerticalLayersView.nlayer rejects fractional/infinite values and validating a model keeps _yaml_path."""
    assert VerticalLayersView({"nlayer": 2}).nlayer == 2
    assert VerticalLayersView({"nlayer": 2.0}).nlayer == 2
    assert VerticalLayersView({"nlayer": "3"}).nlayer == 3
    assert VerticalLayersView({"nlayer": "3.0"}).nlayer == 3
    assert VerticalLayersView({"nlayer": 2.9}).nlayer is None
    assert VerticalLayersView({"nlayer": "2.9"}).nlayer is None
    assert VerticalLayersView({"nlayer": float("inf")}).nlayer is None
    assert VerticalLayersView({"nlayer": float("-inf")}).nlayer is None
    assert VerticalLayersView({"nlayer": float("nan")}).nlayer is None
    assert VerticalLayersView({"nlayer": ".inf"}).nlayer is None

    # Validating a model loaded from YAML preserves _yaml_path across chdir.
    cfg_dir = tmp_path / "site_cfg"
    other_dir = tmp_path / "other_cwd"
    cfg_dir.mkdir()
    other_dir.mkdir()

    sample_dict = yaml.safe_load(_load_sample_text())
    forcing_file = cfg_dir / "forcing_2012.txt"
    forcing_file.write_text(
        "iy id it imin qn qh qe qs qf U RH Tair pres rain kdown snow ldown fcld Wuh xsmd lai kdiff kdir wdir\n"
        "2012 180 12 0 100 50 30 20 10 2.0 50 20.0 101.3 0.0 500 0 300 0 0 0 1 100 400 180\n"
        "2012 180 13 0 100 50 30 20 10 2.0 50 20.0 101.3 0.0 500 0 300 0 0 0 1 100 400 180\n",
        encoding="utf-8",
    )
    sample_dict["model"]["control"]["forcing"]["file"] = {"value": "forcing_2012.txt"}
    sample_dict["model"]["control"].pop("start_time", None)
    sample_dict["model"]["control"].pop("end_time", None)
    cfg_path = cfg_dir / "config.yml"
    cfg_path.write_text(yaml.safe_dump(sample_dict, sort_keys=False), encoding="utf-8")

    monkeypatch.chdir(other_dir)

    import supy.data_model.validation.engine as engine_mod  # noqa: PLC0415

    captured_base_dirs: list[Path | None] = []
    orig_phase_b = engine_mod._run_phase_b_in_memory

    def _spy_phase_b(*args, **kwargs):
        captured_base_dirs.append(kwargs.get("base_dir"))
        return orig_phase_b(*args, **kwargs)

    monkeypatch.setattr(engine_mod, "_run_phase_b_in_memory", _spy_phase_b)
    validate_config(SUEWSConfig.from_yaml(cfg_path), forcing="off")
    assert captured_base_dirs == [cfg_dir.resolve()]


def test_patch_plan_normalised_reconciles_adjustments_with_surviving_patches() -> None:
    """Cancelling or coalescing adjustments in PatchPlan.normalised() never leaves phantom records."""
    # Cancelling adjustments (1 -> 2 -> 1) yield empty patches AND empty adjustments.
    cancel_plan = PatchPlan()
    cancel_plan.record(
        PlannedAdjustment(parameter="a", old_value=1, new_value=2, reason="first", code="value.invalid"),
        ConfigPatch("a", "set", 2, default_wrapped=False),
    )
    cancel_plan.record(
        PlannedAdjustment(parameter="a", old_value=2, new_value=1, reason="second", code="value.invalid"),
        ConfigPatch("a", "set", 1, default_wrapped=False),
    )
    norm_cancel = cancel_plan.normalised({"a": 1})
    assert norm_cancel.patches == []
    assert norm_cancel.adjustments == []

    # Coalescing adjustments (1 -> 2 -> 3) reconcile adjustment records with the single surviving patch.
    merge_plan = PatchPlan()
    merge_plan.record(
        PlannedAdjustment(parameter="a", old_value=1, new_value=2, reason="first", code="value.invalid"),
        ConfigPatch("a", "set", 2, default_wrapped=False),
    )
    merge_plan.record(
        PlannedAdjustment(parameter="a", old_value=2, new_value=3, reason="second", code="value.invalid"),
        ConfigPatch("a", "set", 3, default_wrapped=False),
    )
    norm_merge = merge_plan.normalised({"a": 1})
    assert len(norm_merge.patches) == 1
    assert norm_merge.patches[0].old_value == 1
    assert norm_merge.patches[0].new_value == 3
    assert len(norm_merge.adjustments) == 1
    assert norm_merge.adjustments[0].old_value == 1
    assert norm_merge.adjustments[0].new_value == 3
    assert norm_merge.adjustments[0].patches == tuple(norm_merge.patches)


def test_coalescing_sibling_rollback_forward_write_style_and_ref_only_null() -> None:
    """Coalescing preserves sibling rollback order, forward write style, and ref-only null agreement."""
    # Interleaved sibling writes under an implicitly created ancestor invert without error.
    interleaved = [
        ConfigPatch("a.b", "set", 1, default_wrapped=False),
        ConfigPatch("a.c", "set", 2, default_wrapped=False),
        ConfigPatch("a.b", "set", 3, default_wrapped=False),
    ]
    norm_interleaved = normalise_patches(interleaved, {})
    work: dict[str, object] = {}
    apply_patches_in_place(work, norm_interleaved)
    assert work == {"a": {"b": 3, "c": 2}}
    apply_patches_in_place(work, invert_patches(norm_interleaved))
    assert work == {}

    # Normalisation records forward write_style/write_ref so replay matches with and without a ledger.
    bare_insert = normalise_patches(
        [ConfigPatch("a", "set", 2, original_style="bare")], {}
    )
    replayed_empty: dict[str, object] = {}
    apply_patches_in_place(replayed_empty, bare_insert)
    assert replayed_empty == {"a": 2}
    apply_patches_in_place(replayed_empty, invert_patches(bare_insert))
    assert replayed_empty == {}

    ref_doc = ConfigDocument.from_dict(
        {"a": {"value": 1, "ref": {"ID": "A1"}}}, normalise=False
    )
    uncoalesced = ref_doc.normalise_patches(
        [ConfigPatch("a", "delete"), ConfigPatch("a", "set", 2)], coalesce=False
    )
    plan_no_ledger = PatchPlan(patches=uncoalesced)
    replayed_dict = plan_no_ledger.apply_to_dict(ref_doc.data)
    assert replayed_dict == {"a": {"value": 2, "ref": {"ID": "A1"}}}
    replayed_doc = ref_doc.apply_patches(uncoalesced)
    assert replayed_doc.data == replayed_dict

    # Ref-only placeholder with explicit ref: None agrees between direct and normalised application.
    ref_null_base = {"a": {"ref": None}}
    direct_ref_null = deepcopy(ref_null_base)
    apply_patches_in_place(direct_ref_null, [ConfigPatch("a", "set", None)])
    norm_ref_null = normalise_patches([ConfigPatch("a", "set", None)], ref_null_base)
    applied_ref_null = deepcopy(ref_null_base)
    apply_patches_in_place(applied_ref_null, norm_ref_null)
    assert direct_ref_null == applied_ref_null == {"a": {"ref": None}}


def test_ledger_mapping_key_paths_and_typed_view_direct_construction() -> None:
    """Ledger preserves wrapper/ref across delete/reinsert for int and punctuated keys; direct TypedConfigView keeps control."""
    raw_profile = {
        "profile": {
            1: {"value": 7, "ref": {"ID": "int-key"}},
            "1": {"value": 8, "ref": {"ID": "str-key"}},
            "a.b": {"value": 9, "ref": {"ID": "dot-key"}},
        }
    }
    doc = ConfigDocument.from_dict(raw_profile, normalise=False)
    for key, expected_id, new_val in (
        (1, "int-key", 17),
        ("1", "str-key", 18),
        ("a.b", "dot-key", 19),
    ):
        toks = ("profile", MappingKey(key)) if key != "1" else ("profile", "1")
        path = format_path_tokens(toks)
        patches = [
            ConfigPatch(path, "delete", path_tokens=toks),
            ConfigPatch(path, "set", new_val, path_tokens=toks),
        ]
        updated = doc.apply_patches(patches)
        assert updated.data["profile"][key] == {
            "value": new_val,
            "ref": {"ID": expected_id},
        }

    # Direct three-argument TypedConfigView(raw, physics, sites) derives control from raw.
    raw_cfg = {
        "model": {
            "control": {
                "start_time": "2012-01-01",
                "end_time": "2012-01-02",
            },
            "physics": {},
        },
        "sites": [],
    }
    direct_view = TypedConfigView(raw_cfg, PhysicsView(), ())
    assert direct_view.start_time == "2012-01-01"
    assert direct_view.end_time == "2012-01-02"
    explicit_empty = TypedConfigView(raw_cfg, PhysicsView(), (), control=ControlView())
    assert explicit_empty.start_time is None


def test_round3_patch_token_barriers_and_non_ref_mapping_coalesce() -> None:
    """Mixed MappingKey/str barriers and non-RefValue delete+set preserve exact semantics."""
    # Major 1: MappingKey("a") and "a" share the same ancestor barrier.
    mixed_patches = [
        ConfigPatch("a.b", "set", 2, default_wrapped=False),
        ConfigPatch("a", "delete", path_tokens=(MappingKey("a"),)),
        ConfigPatch("a.b", "set", 3, default_wrapped=False),
    ]
    base_mixed = {"a": {"b": 1}}
    norm_mixed = normalise_patches(mixed_patches, base_mixed)
    direct_mixed = deepcopy(base_mixed)
    apply_patches_in_place(direct_mixed, mixed_patches)
    replayed_mixed = deepcopy(base_mixed)
    apply_patches_in_place(replayed_mixed, norm_mixed)
    assert replayed_mixed == direct_mixed == {"a": {"b": 3}}
    apply_patches_in_place(replayed_mixed, invert_patches(norm_mixed))
    assert replayed_mixed == base_mixed

    # Major 3: delete+set on a non-RefValue dict containing "value" + extra keys does not turn into an update.
    unit_base = {"a": {"value": 1, "unit": "m"}}
    unit_patches = [
        ConfigPatch("a", "delete"),
        ConfigPatch("a", "set", 2, default_wrapped=False),
    ]
    norm_unit = normalise_patches(unit_patches, unit_base)
    replayed_unit = deepcopy(unit_base)
    apply_patches_in_place(replayed_unit, norm_unit)
    assert replayed_unit == {"a": 2}
    apply_patches_in_place(replayed_unit, invert_patches(norm_unit))
    assert replayed_unit == unit_base


def test_round3_ref_only_populate_nullify_and_strict_key_type_equality() -> None:
    """Populating then nullifying a ref-only placeholder agrees across modes, and bool vs int keys differ."""
    # Minor 4: populating a ref-only placeholder then nullifying agrees between direct and expanded.
    ref_doc = ConfigDocument.from_dict({"a": {"ref": {"ID": "x"}}}, normalise=False)
    pop_null = [ConfigPatch("a", "set", 1), ConfigPatch("a", "nullify_tree")]
    direct_pn = ref_doc.apply_patches(pop_null)
    norm_pn = ref_doc.normalise_patches(pop_null, expand_nullify_tree=True)
    expanded_pn = ref_doc.apply_patches(norm_pn)
    assert (
        expanded_pn.data == direct_pn.data == {"a": {"ref": {"ID": "x"}, "value": None}}
    )
    assert expanded_pn.apply_patches(invert_patches(norm_pn)).data == ref_doc.data

    # Minor 7: _strict_equal distinguishes int key 1 from bool key True.
    key_type_base = {"a": {1: "x"}}
    key_type_norm = normalise_patches(
        [ConfigPatch("a", "set", {True: "x"}, default_wrapped=False)], key_type_base
    )
    assert len(key_type_norm) == 1
    replayed_kt = deepcopy(key_type_base)
    apply_patches_in_place(replayed_kt, key_type_norm)
    assert next(iter(replayed_kt["a"].keys())) is True


def test_round3_deep_freeze_surfaces_yaml_keys_and_profile_ledger() -> (
    None
):
    """deep_freeze protects arrays/views, YAML key decoding & profile ledger align."""
    # Major 2: TypedConfigView, ConfigDocument.frozen_data, and ValidationContext freeze NumPy arrays.
    arr_raw = {"a": np.array([1.0, 2.0])}
    tv = TypedConfigView.from_mapping(arr_raw)
    with pytest.raises(ValueError, match="read-only"):
        tv.raw["a"][0] = 9.0
    doc_arr = ConfigDocument(arr_raw)
    with pytest.raises(ValueError, match="read-only"):
        doc_arr.frozen_data()["a"][0] = 9.0
    ctx_arr = ValidationContext(yaml_data=arr_raw)
    with pytest.raises(ValueError, match="read-only"):
        ctx_arr.yaml_data["a"][0] = 9.0

    # Minor 5 & 6: YAML 01/yes/float keys and hourly profile normalisation preserve ledger provenance.
    yaml_text = (
        "sites:\n"
        "  - properties:\n"
        "      irrigation:\n"
        "        wuprofa_24hr:\n"
        "          working_day:\n"
        "            01:\n"
        "              value: 0.5\n"
        "              ref:\n"
        "                ID: h1\n"
        "            '02':\n"
        "              value: 0.25\n"
        "              ref:\n"
        "                ID: h2\n"
        "extra:\n"
        "  yes:\n"
        "    value: 10\n"
        "    ref:\n"
        "      ID: bool-key\n"
    )
    prof_doc = ConfigDocument.from_text(yaml_text, normalise=True)
    h1_path = "sites[0].properties.irrigation.wuprofa_24hr.working_day.1"
    h2_path = "sites[0].properties.irrigation.wuprofa_24hr.working_day.2"
    assert prof_doc.style_ledger.ref_metadata(h1_path) == {"ID": "h1"}
    assert prof_doc.style_ledger.ref_metadata(h2_path) == {"ID": "h2"}
    assert prof_doc.style_ledger.ref_metadata("extra[True]") == {"ID": "bool-key"}

    rebuilt = prof_doc.apply_patches([
        ConfigPatch(h1_path, "delete"),
        ConfigPatch(h1_path, "set", 0.75),
    ])
    assert rebuilt.data["sites"][0]["properties"]["irrigation"]["wuprofa_24hr"][
        "working_day"
    ]["1"] == {"value": 0.75, "ref": {"ID": "h1"}}


def test_confirm_round_array_metadata_and_idempotent_refreeze() -> None:
    """Frozen array views resist metadata mutation and model and dataclass leaves are detached copies."""
    arr_raw = {
        "a": np.array([1.0, 2.0]),
        "nested": [np.array([3.0, 4.0])],
        "struct": np.array([(1, [5.0, 6.0])], dtype=[("x", "i4"), ("y", "f8", (2,))]),
    }
    ctx_arr = ValidationContext(yaml_data=arr_raw)
    surfaces = (
        ctx_arr.view.raw,
        ctx_arr.yaml_data,
        TypedConfigView.from_mapping(arr_raw).raw,
        ConfigDocument(arr_raw).frozen_data(),
    )
    for surface in surfaces:
        v_a = surface["a"]
        v_a.dtype = np.int64
        v_a.shape = (2, 1)
        assert surface["a"].dtype == np.float64
        assert surface["a"].shape == (2,)
        assert np.array_equal(surface["a"], np.array([1.0, 2.0]))

        v_nested = surface["nested"][0]
        v_nested.dtype = np.int64
        v_nested.shape = (1, 2)
        assert surface["nested"][0].dtype == np.float64
        assert surface["nested"][0].shape == (2,)

        v_struct = surface["struct"]
        v_struct.dtype.names = ("bad_x", "bad_y")
        assert surface["struct"].dtype.names == ("x", "y")

    class _NestedModel(BaseModel):
        value: int

    @dataclass
    class _NestedDC:
        items: list[int]

    child_m = _NestedModel(value=42)
    child_dc = _NestedDC(items=[1, 2])

    nested_raw = {"extra": child_m, "dc": child_dc}
    tv_nested = TypedConfigView.from_mapping(nested_raw)
    assert tv_nested.raw["extra"].value == 42
    assert tv_nested.raw["dc"].items == [1, 2]

    ctx_nested = ValidationContext(yaml_data=nested_raw)
    assert ctx_nested.view.raw["extra"].value == 42
    assert ctx_nested.view.raw["dc"].items == [1, 2]

    child_m.value = 0
    child_dc.items.append(3)
    for view in (tv_nested, ctx_nested.view):
        assert view.raw["extra"].value == 42
        assert view.raw["dc"].items == [1, 2]


def test_confirm_round_unsorted_profile_alias_barriers_and_representation_noops() -> (
    None
):
    """Unsorted profile ledger alignment, dict-key alias barriers, and style-changing writes hold."""
    unsorted_yaml = (
        "sites:\n"
        "  - properties:\n"
        "      irrigation:\n"
        "        wuprofa_24hr:\n"
        "          working_day:\n"
        "            2:\n"
        "              value: 0.25\n"
        "              ref:\n"
        "                ID: hour-two\n"
        "            '01':\n"
        "              value: 0.5\n"
        "              ref:\n"
        "                ID: hour-one\n"
    )
    unsorted_doc = ConfigDocument.from_text(unsorted_yaml, normalise=True)
    p1 = "sites[0].properties.irrigation.wuprofa_24hr.working_day.1"
    p2 = "sites[0].properties.irrigation.wuprofa_24hr.working_day.2"
    assert unsorted_doc.style_ledger.ref_metadata(p1) == {"ID": "hour-one"}
    assert unsorted_doc.style_ledger.ref_metadata(p2) == {"ID": "hour-two"}
    rebuilt = unsorted_doc.apply_patches([
        ConfigPatch(p1, "delete"),
        ConfigPatch(p1, "set", 0.9),
        ConfigPatch(p2, "delete"),
        ConfigPatch(p2, "set", 0.1),
    ])
    wd = rebuilt.data["sites"][0]["properties"]["irrigation"]["wuprofa_24hr"][
        "working_day"
    ]
    assert wd["1"] == {"value": 0.9, "ref": {"ID": "hour-one"}}
    assert wd["2"] == {"value": 0.1, "ref": {"ID": "hour-two"}}

    alias_base = {"a": {1: 0}}
    alias_patches = [
        ConfigPatch(
            "a[1]", "set", 1, path_tokens=("a", MappingKey(1)), default_wrapped=False
        ),
        ConfigPatch(
            "a[True]",
            "set",
            2,
            path_tokens=("a", MappingKey(True)),
            default_wrapped=False,
        ),
        ConfigPatch(
            "a[1]", "set", 3, path_tokens=("a", MappingKey(1)), default_wrapped=False
        ),
    ]
    direct_alias = deepcopy(alias_base)
    apply_patches_in_place(direct_alias, alias_patches)
    norm_alias = normalise_patches(alias_patches, alias_base)
    replayed_alias = deepcopy(alias_base)
    apply_patches_in_place(replayed_alias, norm_alias)
    assert replayed_alias == direct_alias == {"a": {1: 3}}
    apply_patches_in_place(replayed_alias, invert_patches(norm_alias))
    assert replayed_alias == alias_base

    for rep_base, rep_patch, expected in (
        (
            {"a": {"value": None, "ref": {"ID": "r"}}},
            [ConfigPatch("a", "set", None, write_style="ref_only")],
            {"a": {"ref": {"ID": "r"}}},
        ),
        (
            {"a": None},
            [
                ConfigPatch(
                    "a", "set", None, write_style="ref_only", write_ref={"ID": "r"}
                )
            ],
            {"a": {"ref": {"ID": "r"}}},
        ),
    ):
        direct_rep = deepcopy(rep_base)
        apply_patches_in_place(direct_rep, rep_patch)
        norm_rep = normalise_patches(rep_patch, rep_base)
        assert len(norm_rep) == 1
        replayed_rep = deepcopy(rep_base)
        apply_patches_in_place(replayed_rep, norm_rep)
        assert replayed_rep == direct_rep == expected
        apply_patches_in_place(replayed_rep, invert_patches(norm_rep))
        assert replayed_rep == rep_base


def test_confirm_r2_non_ref_value_coalesce_and_plain_dict_wrapping() -> None:
    """Non-RefValue value-dict coalescing and plain-dict delete+set wrapping match direct apply."""
    # Blocker 1: scalar -> non-RefValue mapping containing "value" -> scalar preserves sibling keys.
    unit_base = {"a": 0}
    unit_patches = [
        ConfigPatch("a", "set", {"value": 1, "unit": "m"}, default_wrapped=False),
        ConfigPatch("a", "set", 2, default_wrapped=False),
    ]
    direct_unit = deepcopy(unit_base)
    apply_patches_in_place(direct_unit, unit_patches)
    norm_unit = normalise_patches(unit_patches, unit_base)
    replayed_unit = deepcopy(unit_base)
    apply_patches_in_place(replayed_unit, norm_unit)
    assert replayed_unit == direct_unit == {"a": {"value": 2, "unit": "m"}}
    apply_patches_in_place(replayed_unit, invert_patches(norm_unit))
    assert replayed_unit == unit_base

    # Representation-changing set (bare -> ref_only -> ref_value) must not collapse and drop ref.
    rep_chain_base = {"a": None}
    rep_chain = [
        ConfigPatch("a", "set", None, write_style="ref_only", write_ref={"ID": "r1"}),
        ConfigPatch("a", "set", 5),
    ]
    direct_chain = deepcopy(rep_chain_base)
    apply_patches_in_place(direct_chain, rep_chain)
    norm_chain = normalise_patches(rep_chain, rep_chain_base)
    replayed_chain = deepcopy(rep_chain_base)
    apply_patches_in_place(replayed_chain, norm_chain)
    assert replayed_chain == direct_chain == {"a": {"ref": {"ID": "r1"}, "value": 5}}
    apply_patches_in_place(replayed_chain, invert_patches(norm_chain))
    assert replayed_chain == rep_chain_base

    # Major 1: plain dict target does not synthesise a StyleLedger that overrides default_wrapped=True.
    plain_base = {"a": 1}
    del_set_patches = [ConfigPatch("a", "delete"), ConfigPatch("a", "set", 2)]
    direct_plain = deepcopy(plain_base)
    apply_patches_in_place(direct_plain, del_set_patches)
    norm_plain = normalise_patches(del_set_patches, plain_base)
    replayed_plain = deepcopy(plain_base)
    apply_patches_in_place(replayed_plain, norm_plain)
    assert replayed_plain == direct_plain == {"a": {"value": 2}}
    apply_patches_in_place(replayed_plain, invert_patches(norm_plain))
    assert replayed_plain == plain_base

    # ConfigDocument target still preserves bare style via its real StyleLedger.
    bare_doc = ConfigDocument.from_dict(plain_base, normalise=False)
    assert (
        bare_doc.apply_patches(bare_doc.normalise_patches(del_set_patches)).data
        == bare_doc.apply_patches(del_set_patches).data
        == {"a": 2}
    )


def test_confirm_r2_aliased_delete_restores_original_key_type() -> None:
    """Deleting int key 1 via aliased MappingKey(True) restores int key 1 on invert."""
    alias_del_base = {"a": {1: "orig"}}
    alias_del_patches = [
        ConfigPatch("a[True]", "delete", path_tokens=("a", MappingKey(True)))
    ]
    norm_alias_del = normalise_patches(alias_del_patches, alias_del_base)
    replayed_alias_del = deepcopy(alias_del_base)
    apply_patches_in_place(replayed_alias_del, norm_alias_del)
    assert replayed_alias_del == {"a": {}}
    apply_patches_in_place(replayed_alias_del, invert_patches(norm_alias_del))
    assert replayed_alias_del == {"a": {1: "orig"}}
    restored_key = next(iter(replayed_alias_del["a"].keys()))
    assert type(restored_key) is int
    assert restored_key == 1

    # Also verify aliased delete+set replaces int key 1 with bool True forward and restores int 1 on invert.
    alias_replace = [
        ConfigPatch("a[True]", "delete", path_tokens=("a", MappingKey(True))),
        ConfigPatch(
            "a[True]",
            "set",
            "orig",
            path_tokens=("a", MappingKey(True)),
            default_wrapped=False,
        ),
    ]
    norm_replace = normalise_patches(alias_replace, alias_del_base)
    replayed_replace = deepcopy(alias_del_base)
    apply_patches_in_place(replayed_replace, norm_replace)
    assert type(next(iter(replayed_replace["a"].keys()))) is bool
    apply_patches_in_place(replayed_replace, invert_patches(norm_replace))
    assert type(next(iter(replayed_replace["a"].keys()))) is int


def test_deep_freeze_keeps_enum_members() -> None:
    """Enum members are singletons, so freezing and thawing hand back the same member."""

    class _SafeEnum(Enum):
        TUP = (1, "ok")

    class _SafeIntEnum(IntEnum):
        ONE = 1

    class _SafeStrEnum(StrEnum):
        ALPHA = "alpha"

    frozen_safe_enum = deep_freeze(_SafeEnum.TUP)
    assert frozen_safe_enum == _SafeEnum.TUP
    assert deep_freeze(_SafeIntEnum.ONE) == _SafeIntEnum.ONE
    assert int(deep_freeze(_SafeIntEnum.ONE)) == 1
    assert deep_freeze(_SafeStrEnum.ALPHA) == _SafeStrEnum.ALPHA
    assert thaw_copy(frozen_safe_enum) is frozen_safe_enum


def test_confirm_r2_slice_freezing() -> None:
    """Slice bounds are deeply frozen, isolate NumPy views, and reject unfreezable objects."""

    class _CustomMutable:
        def __init__(self, x: int) -> None:
            self.x = x

    frozen_mut_slice = deep_freeze(slice([1, 2], {"k": [3]}, None))
    assert isinstance(frozen_mut_slice, slice)
    assert frozen_mut_slice.start == (1, 2)
    assert isinstance(frozen_mut_slice.stop, MappingProxyType)
    assert frozen_mut_slice.stop["k"] == (3,)
    with pytest.raises(TypeError):
        frozen_mut_slice.stop["k"] = (9,)  # type: ignore[index]

    frozen_slice_map = deep_freeze({"s": slice(np.array([1.0, 2.0]), None, None)})
    s1 = frozen_slice_map["s"]
    s1.start.shape = (2, 1)
    s1.start.dtype = np.int64
    s2 = frozen_slice_map["s"]
    assert s2.start.shape == (2,)
    assert s2.start.dtype == np.float64
    with pytest.raises(TypeError, match="cannot safely freeze"):
        deep_freeze(slice(_CustomMutable(1), None, None))


def test_confirm_r2_document_rehydrates_models_and_dataclasses() -> None:
    """Rebuilding a document from its frozen data gives detached models and dataclasses."""

    @dataclass
    class _NestedDC:
        items: list[int]

    class _NestedModel(BaseModel):
        value: int

    doc_nested = ConfigDocument({
        "model": _NestedModel(value=11),
        "dc": _NestedDC(items=[3, 4]),
        "sl": slice([5, 6], None, None),
    })
    rehydrated = ConfigDocument.from_dict(doc_nested.frozen_data(), normalise=False)
    assert isinstance(rehydrated.data["model"], _NestedModel)
    assert isinstance(rehydrated.data["dc"], _NestedDC)
    assert rehydrated.data["model"].value == 11
    assert rehydrated.data["dc"].items == [3, 4]
    assert rehydrated.data["sl"] == slice([5, 6], None, None)
    rehydrated.data["model"].value = 999
    rehydrated.data["dc"].items.append(5)
    assert doc_nested.data["model"].value == 11
    assert doc_nested.data["dc"].items == [3, 4]


def test_confirm_r2_reversed_tuple_and_typed_key_order() -> None:
    """The materialising tuple supports reversed() and StyleLedger keeps typed key_order."""
    # Minor 1: reversed() on _ReadOnlyMaterialisingTuple works and isolates view metadata.
    frozen_seq = deep_freeze([np.array([1.0, 2.0]), np.array([3.0, 4.0])])
    rev_items = list(reversed(frozen_seq))
    assert len(rev_items) == 2
    assert np.array_equal(rev_items[0], np.array([3.0, 4.0]))
    assert np.array_equal(rev_items[1], np.array([1.0, 2.0]))
    rev_items[0].shape = (2, 1)
    rev_items[0].dtype = np.int64
    assert frozen_seq[1].shape == (2,)
    assert frozen_seq[1].dtype == np.float64

    # Minor 2: StyleLedger preserves typed keys (1 vs "1") in key_order and round-trip reordering.
    yaml_mixed_keys = "'1': str-first\n1: int-second\n"
    ledger_yaml = StyleLedger.from_yaml_text(yaml_mixed_keys)
    root_order = ledger_yaml.get("")
    assert root_order is not None
    assert len(root_order.key_order) == 2
    assert type(root_order.key_order[0]) is str and root_order.key_order[0] == "1"
    assert type(root_order.key_order[1]) is int and root_order.key_order[1] == 1

    dumped_mixed = dump_yaml_with_style(
        {1: "int-second", "1": "str-first"}, ledger_yaml
    )
    reloaded_keys = list(yaml.safe_load(dumped_mixed).keys())
    assert [type(k) for k in reloaded_keys] == [str, int]
    assert reloaded_keys == ["1", 1]

    ledger_map = StyleLedger.from_mapping({1: "int-first", "1": "str-second"})
    map_order = ledger_map.get("")
    assert map_order is not None
    assert [type(k) for k in map_order.key_order] == [int, str]
    dumped_map = dump_yaml_with_style({"1": "str-second", 1: "int-first"}, ledger_map)
    reloaded_map_keys = list(yaml.safe_load(dumped_map).keys())
    assert [type(k) for k in reloaded_map_keys] == [int, str]
    assert reloaded_map_keys == [1, "1"]


def test_astra_r1_physics_view_nested_forms_and_aliased_yaml_anchors() -> None:
    """PhysicsView reads nested orthogonal forms and normalise_patches preserves aliased mappings."""
    # Major 1: PhysicsView / TypedConfigView resolve nested storage_heat and kdown_split_method.
    pv_ohm = PhysicsView({"storage_heat": {"ohm": {"include_qf": True}}})
    assert pv_ohm.code("storage_heat") == 1
    assert pv_ohm.read("ohm_inc_qf") == 1
    tv_kdown = TypedConfigView.from_mapping({
        "model": {
            "physics": {"kdown_split_method": {"constant": {"sw_dn_direct_frac": 0.6}}}
        }
    })
    assert tv_kdown.physics.code("kdown_split_method") == 2

    # Majors 3/4/5 (R2): Aliased mutable containers are explicitly rejected by normalise_patches,
    # while ConfigDocument.from_text detaches YAML anchors so normalisation and inversion are exact.
    anchor_yaml = "a: &shared\n  x: 0\nb: *shared\n"
    anchor_base = yaml.safe_load(anchor_yaml)
    assert anchor_base["a"] is anchor_base["b"]
    anchor_patches = [
        ConfigPatch("a.x", "set", 1, default_wrapped=False),
        ConfigPatch("b.x", "set", 0, default_wrapped=False),
    ]
    with pytest.raises(ValueError, match="aliased or cyclic"):
        normalise_patches(anchor_patches, anchor_base)
    shared_wrapper = {"value": 0}
    with pytest.raises(ValueError, match="aliased or cyclic"):
        normalise_patches(
            [ConfigPatch("a", "set", 1)], {"a": shared_wrapper, "b": shared_wrapper}
        )
    anchor_doc = ConfigDocument.from_text(anchor_yaml, normalise=False)
    assert anchor_doc.data["a"] is not anchor_doc.data["b"]
    norm_anchor_doc = anchor_doc.normalise_patches(anchor_patches)
    applied_anchor = anchor_doc.apply_patches(norm_anchor_doc)
    assert applied_anchor.data == {"a": {"x": 1}, "b": {"x": 0}}
    assert applied_anchor.apply_patches(invert_patches(norm_anchor_doc)).data == (
        anchor_doc.data
    )


def test_astra_r1_numpy_patches_and_mutable_subclass_rejection() -> None:
    """NumPy-valued patches normalise/invert cleanly and mutable primitive subclasses are rejected."""
    # Major 3: NumPy arrays in patches handle changed, unchanged, dtype, shape, and NaN cleanly.
    arr_base = {"a": np.array([1, 2]), "b": np.array([1.0, np.nan])}
    arr_patches = [
        ConfigPatch("a", "set", np.array([3, 4]), default_wrapped=False),
        ConfigPatch("b", "set", np.array([1.0, np.nan]), default_wrapped=False),
    ]
    norm_arr = normalise_patches(arr_patches, arr_base)
    assert len(norm_arr) == 1
    replayed_arr = deepcopy(arr_base)
    apply_patches_in_place(replayed_arr, norm_arr)
    assert np.array_equal(replayed_arr["a"], np.array([3, 4]))
    apply_patches_in_place(replayed_arr, invert_patches(norm_arr))
    assert np.array_equal(replayed_arr["a"], np.array([1, 2]))

    # Major 4: Mutable str/int subclasses are rejected instead of leaking writable __dict__.
    class _Label(str):
        pass

    label = _Label("site")
    label.tags = []
    with pytest.raises(TypeError, match="cannot safely freeze"):
        deep_freeze({"label": label})


def test_astra_r1_ledger_immutability_relocations_profile_order_and_null_ref() -> None:
    """StyleLedger deeply freezes ref metadata, tracks STEBBS/profile relocations, and keeps ref: null."""
    # Minor 5: StyleLedger.ref_metadata deeply freezes NumPy arrays and bytearrays.
    ledger_arr = StyleLedger.from_mapping({
        "a": {"value": 1, "ref": {"samples": np.array([1, 2]), "raw": bytearray(b"ab")}}
    })
    ref_meta = ledger_arr.ref_metadata("a")
    assert ref_meta is not None
    assert ref_meta["raw"] == b"ab"
    with pytest.raises(ValueError, match="read-only"):
        ref_meta["samples"][0] = 99
    ref_view = ref_meta["samples"]
    ref_view.shape = (2, 1)
    assert ledger_arr.ref_metadata("a")["samples"].shape == (2,)  # type: ignore[index]

    # Minor 6: a nested STEBBS switch keeps its ledger provenance. (The flat
    # rcmethod spelling is no longer relocated by normalising: gh#2671.)
    stebbs_doc = ConfigDocument.from_dict(
        {
            "model": {
                "physics": {
                    "stebbs": {"capacitance": {"value": 0, "ref": {"ID": "src-rc"}}}
                }
            }
        },
        normalise=True,
    )
    canon_rc = "model.physics.stebbs.capacitance"
    assert stebbs_doc.style_ledger.ref_metadata(canon_rc) == {"ID": "src-rc"}
    rebuilt_rc = stebbs_doc.apply_patches([
        ConfigPatch(canon_rc, "delete"),
        ConfigPatch(canon_rc, "set", 1),
    ])
    assert rebuilt_rc.data["model"]["physics"]["stebbs"]["capacitance"] == {
        "value": 1,
        "ref": {"ID": "src-rc"},
    }

    # Minor 7: Profile-key remapping preserves authored key order on YAML dump.
    unsorted_prof_yaml = (
        "sites:\n"
        "  - properties:\n"
        "      irrigation:\n"
        "        wuprofa_24hr:\n"
        "          working_day:\n"
        "            2: 0.25\n"
        "            1: 0.5\n"
    )
    prof_doc = ConfigDocument.from_text(unsorted_prof_yaml, normalise=True)
    dumped_prof = prof_doc.dump_yaml(preserve_style=True)
    reloaded_wd = yaml.safe_load(dumped_prof)["sites"][0]["properties"]["irrigation"][
        "wuprofa_24hr"
    ]["working_day"]
    assert list(reloaded_wd.keys()) == ["2", "1"]

    # Minor 8: Delete/reinsert preserves explicit ref: null representations.
    ref_null_only = ConfigDocument.from_dict({"a": {"ref": None}}, normalise=False)
    assert ref_null_only.apply_patches([
        ConfigPatch("a", "delete"),
        ConfigPatch("a", "set", None),
    ]).data == {"a": {"ref": None}}
    val_ref_null = ConfigDocument.from_dict(
        {"a": {"value": 1, "ref": None}}, normalise=False
    )
    assert val_ref_null.apply_patches([
        ConfigPatch("a", "delete"),
        ConfigPatch("a", "set", 2),
    ]).data == {"a": {"value": 2, "ref": None}}


def test_astra_r1_adjustment_reconcile() -> None:
    """Coalescing an unowned patch reconciles the adjustment new_value."""
    # Minor 9: Owned patch coalesced with trailing unowned patch updates adjustment new_value.
    plan = PatchPlan()
    plan.record(
        PlannedAdjustment(parameter="a", old_value=1, new_value=2, reason="first", code="value.invalid"),
        ConfigPatch("a", "set", 2, default_wrapped=False),
    )
    plan.patches.append(ConfigPatch("a", "set", 3, default_wrapped=False))
    norm_plan = plan.normalised({"a": 1})
    assert len(norm_plan.patches) == 1
    assert norm_plan.patches[0].new_value == 3
    assert len(norm_plan.adjustments) == 1
    assert norm_plan.adjustments[0].old_value == 1
    assert norm_plan.adjustments[0].new_value == 3


def test_astra_r2_frozen_keys_and_ip_rejected() -> None:
    """Mutable mapping keys and ipaddress objects are rejected."""

    class _Label(str):
        pass

    label_key = _Label("k")
    label_key.tags = []
    # Major 6: mutable str-subclass keys are rejected in deep_freeze.
    with pytest.raises(TypeError, match="cannot safely freeze"):
        deep_freeze({label_key: 1})

    # Major 8: mutable ipaddress objects (carrying shared class cache state) are rejected.
    with pytest.raises(TypeError, match="cannot safely freeze"):
        deep_freeze({"net": ipaddress.ip_network("192.0.2.0/24")})


def test_astra_r2_null_ref_replay_numpy_plan_ownership_and_yaml_merge_keys() -> None:
    """Explicit ref: null replays without ledger, NumPy PatchPlan ownership matches safely, and YAML merge keys keep styles."""
    # Minor 10: normalised delete+set patches preserve explicit ref: null via apply_to_dict without a ledger.
    for raw_doc, new_val, expected in (
        ({"a": {"value": 1, "ref": None}}, 2, {"a": {"value": 2, "ref": None}}),
        ({"a": {"ref": None}}, None, {"a": {"ref": None}}),
    ):
        doc = ConfigDocument.from_dict(raw_doc, normalise=False)
        plan = PatchPlan(
            patches=[ConfigPatch("a", "delete"), ConfigPatch("a", "set", new_val)]
        )
        norm_plan = plan.normalised(doc)
        assert norm_plan.apply_to_dict(raw_doc) == expected

    # Minor 11: PatchPlan.normalised handles multiple same-path NumPy array patches without ValueError.
    p1 = ConfigPatch("a", "set", np.array([1.0, 2.0]), default_wrapped=False)
    p2 = ConfigPatch("a", "set", np.array([3.0, 4.0]), default_wrapped=False)
    np_plan = PatchPlan(
        patches=[p1, p2],
        adjustments=[
            PlannedAdjustment(
                parameter="a", old_value=None, new_value="arr", patches=(p2,),
                code="value.invalid",
            )
        ],
    )
    norm_np = np_plan.normalised({"a": np.array([0.0, 0.0])})
    assert len(norm_np.patches) == 1
    assert np.array_equal(norm_np.patches[0].new_value, np.array([3.0, 4.0]))
    assert len(norm_np.adjustments) == 1

    # Minor 12: YAML merge keys (<<: *anchor) succeed and preserve quoting/flow styles across the document.
    merge_yaml = (
        "defaults: &def\n"
        "  quoted: 'hello'\n"
        "section:\n"
        "  <<: *def\n"
        '  extra: "world"\n'
        "  flow_list: [1, 2, 3]\n"
    )
    ledger_merge = StyleLedger.from_yaml_text(merge_yaml)
    assert ledger_merge.get("section.quoted") is not None
    assert ledger_merge.get("section.quoted").scalar_style == "'"  # type: ignore[union-attr]
    assert ledger_merge.get("section.extra").scalar_style == '"'  # type: ignore[union-attr]
    assert ledger_merge.get("section.flow_list").flow_style is True  # type: ignore[union-attr]
    doc_merge = ConfigDocument.from_text(merge_yaml, normalise=False)
    assert doc_merge.style_ledger.source_line("section.extra") == 5
    dumped_merge = doc_merge.dump_yaml(preserve_style=True)
    assert "'hello'" in dumped_merge
    assert '"world"' in dumped_merge
    assert "[1, 2, 3]" in dumped_merge


def test_astra_r3_double_wrap_bare_containers_and_set_equality() -> None:
    """Wrapped insertions do not double-wrap, bare compound containers survive delete+set, and sets distinguish bool/int."""
    # Major 1: absent-key insertion of explicit RefValue / ref-only payload never double-wraps.
    for payload in (
        {"value": 1},
        {"value": 1, "ref": {"ID": "r"}},
        {"ref": {"ID": "r"}},
    ):
        patches = [ConfigPatch("a", "set", payload, default_wrapped=False)]
        direct: dict[str, object] = {}
        apply_patches_in_place(direct, patches)
        norm = normalise_patches(patches, {})
        replayed: dict[str, object] = {}
        apply_patches_in_place(replayed, norm)
        assert replayed == direct == {"a": payload}
        apply_patches_in_place(replayed, invert_patches(norm))
        assert replayed == {}

    # Major 2: bare compound sequences and section mappings stay bare after delete + set.
    doc_sites = ConfigDocument.from_dict({"sites": [{"gridiv": 1}]}, normalise=False)
    updated_sites = doc_sites.apply_patches([
        ConfigPatch("sites", "delete"),
        ConfigPatch("sites", "set", [{"gridiv": 2}]),
    ])
    assert updated_sites.data == {"sites": [{"gridiv": 2}]}
    yaml_sites = ConfigDocument.from_text("sites:\n  - gridiv: 1\n", normalise=False)
    assert yaml_sites.apply_patches([
        ConfigPatch("sites", "delete"),
        ConfigPatch("sites", "set", [{"gridiv": 2}]),
    ]).data == {"sites": [{"gridiv": 2}]}

    # Minor 4: set-valued patches distinguish bool from int ({1} vs {True}).
    set_base = {"x": {1}}
    set_norm = normalise_patches(
        [ConfigPatch("x", "set", {True}, default_wrapped=False)], set_base
    )
    assert len(set_norm) == 1
    replayed_set = deepcopy(set_base)
    apply_patches_in_place(replayed_set, set_norm)
    assert type(next(iter(replayed_set["x"]))) is bool

    # Minor 5: orthogonal physics relocation preserves ledger provenance on canonical path.
    ortho_doc = ConfigDocument.from_dict(
        {
            "model": {
                "physics": {
                    "kdown_split_method": {
                        "constant": {
                            "sw_dn_direct_frac": {
                                "value": 0.6,
                                "ref": {"ID": "frac-src"},
                            }
                        }
                    }
                }
            }
        },
        normalise=True,
    )
    frac_path = "model.physics.sw_dn_direct_frac"
    assert ortho_doc.style_ledger.ref_metadata(frac_path) == {"ID": "frac-src"}
    rebuilt_frac = ortho_doc.apply_patches([
        ConfigPatch(frac_path, "delete"),
        ConfigPatch(frac_path, "set", 0.7),
    ])
    assert rebuilt_frac.data["model"]["physics"]["sw_dn_direct_frac"] == {
        "value": 0.7,
        "ref": {"ID": "frac-src"},
    }


def test_astra_r3_float_enum_and_copy_payload() -> None:
    """Float-valued enums read as numbers and _copy_payload detaches str subclasses."""
    from supy.data_model.core.timezone_enum import TimezoneOffset  # noqa: PLC0415

    # Minor 6: float-derived enum (TimezoneOffset) preserves numeric reads via SiteView.
    sv = SiteView(
        index=0,
        raw={"properties": {"timezone": TimezoneOffset.UTC_PLUS_5_30}},
        name="s",
    )
    assert sv.timezone == pytest.approx(5.5)

    # Minor 10: _copy_payload detaches mutable primitive subclasses on ConfigPatch.
    class _MutLabel(str):
        pass

    lbl = _MutLabel("orig")
    lbl.tags = ["a"]
    patch_lbl = ConfigPatch("x", "set", lbl)
    lbl.tags.append("mutated")
    assert patch_lbl.new_value.tags == ["a"]


def test_r10_r1_provenance_replay_physics_selector_ledger_numeric_noops_and_single_line_block_scalars() -> (
    None
):
    """Mapping->doc replay never resurrects ref, physics selector ledger refreshes, numeric no-ops & single-line blocks work."""
    # Major 1: mapping-normalised delete+set does NOT resurrect prior ledger ref on ConfigDocument replay.
    raw_with_ref = {"a": {"value": 1, "ref": {"ID": "r1"}}}
    doc_with_ref = ConfigDocument.from_dict(raw_with_ref, normalise=False)
    del_set = [ConfigPatch("a", "delete"), ConfigPatch("a", "set", 2)]
    norm_from_map = normalise_patches(del_set, raw_with_ref)
    assert doc_with_ref.apply_patches(norm_from_map).data == {"a": {"value": 2}}
    # Re-normalising the mapping-normalised patches against ConfigDocument also keeps ref absent.
    renorm = doc_with_ref.normalise_patches(norm_from_map)
    assert doc_with_ref.apply_patches(renorm).data == {"a": {"value": 2}}
    # Explicit ref: null (write_has_ref=True, write_ref=None) never resurrects ledger ref {"ID": "r1"}.
    null_ref_replay = doc_with_ref.apply_patches([
        ConfigPatch("a", "delete"),
        ConfigPatch("a", "set", 2, write_style="ref_value", write_has_ref=True),
    ])
    assert null_ref_replay.data == {"a": {"value": 2, "ref": None}}

    # Major 4: physics normalisation refreshes selector PathStyle entries so delete+reinsert keeps wrapper & provenance.
    sh_doc = ConfigDocument.from_dict(
        {
            "model": {
                "physics": {
                    "storage_heat": {
                        "ohm": {
                            "include_qf": True,
                            "ref": {"ID": "ohm-src"},
                        }
                    },
                    "kdown_split_method": {
                        "constant": {
                            "sw_dn_direct_frac": {
                                "value": 0.6,
                                "ref": {"ID": "frac-src"},
                            },
                            "ref": {"ID": "kdown-src"},
                        }
                    },
                }
            }
        },
        normalise=True,
    )
    sh_path = "model.physics.storage_heat"
    kd_path = "model.physics.kdown_split_method"
    assert sh_doc.style_ledger.wrapper_style(sh_path) == "ref_value"
    assert sh_doc.style_ledger.ref_metadata(sh_path) == {"ID": "ohm-src"}
    assert sh_doc.style_ledger.wrapper_style(kd_path) == "ref_value"
    assert sh_doc.style_ledger.ref_metadata(kd_path) == {"ID": "kdown-src"}
    rebuilt_phys = sh_doc.apply_patches([
        ConfigPatch(sh_path, "delete"),
        ConfigPatch(sh_path, "set", 3),
        ConfigPatch(kd_path, "delete"),
        ConfigPatch(kd_path, "set", 1),
    ])
    assert rebuilt_phys.data["model"]["physics"]["storage_heat"] == {
        "value": 3,
        "ref": {"ID": "ohm-src"},
    }
    assert rebuilt_phys.data["model"]["physics"]["kdown_split_method"] == {
        "value": 1,
        "ref": {"ID": "kdown-src"},
    }
    # The scheme + nested ``storage_heat.ohm_inc_qf`` sub-case was removed:
    # that is the 2026.5 spelling, which the converter owns and normalising no
    # longer moves (gh#2671).

    # Minor 1: numeric type and signed-zero changes are NOT dropped as no-ops.
    num_base = {
        "i": 1,
        "z": 0.0,
        "nz": -0.0,
        "arr": np.array([0.0, np.nan]),
        "c": complex(0.0, 0.0),
    }
    num_patches = [
        ConfigPatch("i", "set", 1.0, default_wrapped=False),
        ConfigPatch("z", "set", -0.0, default_wrapped=False),
        ConfigPatch("nz", "set", -0.0, default_wrapped=False),  # true no-op
        ConfigPatch("arr", "set", np.array([-0.0, np.nan]), default_wrapped=False),
        ConfigPatch("c", "set", complex(-0.0, 0.0), default_wrapped=False),
    ]
    norm_num = normalise_patches(num_patches, num_base)
    assert [p.path for p in norm_num] == ["i", "z", "arr", "c"]
    replayed_num = deepcopy(num_base)
    apply_patches_in_place(replayed_num, norm_num)
    assert type(replayed_num["i"]) is float
    assert math.copysign(1.0, replayed_num["z"]) == -1.0
    assert bool(np.signbit(replayed_num["arr"][0])) is True
    assert math.copysign(1.0, replayed_num["c"].real) == -1.0
    apply_patches_in_place(replayed_num, invert_patches(norm_num))
    assert type(replayed_num["i"]) is int
    assert math.copysign(1.0, replayed_num["z"]) == 1.0
    assert bool(np.signbit(replayed_num["arr"][0])) is False
    assert math.copysign(1.0, replayed_num["c"].real) == 1.0

    # Minor 2: valid single-line |- and >- block scalars round-trip with block style preserved.
    block_yaml = (
        "lit: |-\n"
        "  single line literal\n"
        "fld: >-\n"
        "  single line folded\n"
        "wrapped:\n"
        "  value: |-\n"
        "    wrapped single line\n"
    )
    block_doc = ConfigDocument.from_text(block_yaml, normalise=False)
    dumped_block = block_doc.dump_yaml(preserve_style=True)
    assert "lit: |-\n  single line literal" in dumped_block
    assert "fld: >-\n  single line folded" in dumped_block
    assert "value: |-\n    wrapped single line" in dumped_block
    assert yaml.safe_load(dumped_block) == block_doc.data
    # Control/NEL character in a block-styled scalar falls back cleanly and preserves exact value.
    nel_doc = block_doc.apply_patches([ConfigPatch("lit", "set", "a\x85b")])
    dumped_nel = nel_doc.dump_yaml(preserve_style=True)
    assert yaml.safe_load(dumped_nel)["lit"] == "a\x85b"


def test_r10_r2_stebbs_master_ledger_and_complex_nan_arrays() -> None:
    """STEBBS master keeps its ledger entry and complex-NaN arrays are not no-ops."""
    # Major 1 (STEBBS master toggle decomposition) was removed with the
    # decomposition itself: normalising no longer folds the flat master
    # toggle; the converter owns that form (gh#2671).
    stebbs_master_doc = ConfigDocument.from_dict(
        {"model": {"physics": {"stebbs": {"value": 1, "ref": {"ID": "src"}}}}},
        normalise=True,
    )
    assert stebbs_master_doc.data["model"]["physics"]["stebbs"] == {
        "value": 1,
        "ref": {"ID": "src"},
    }

    # Major 2: complex NumPy arrays with NaN in one component and differing other component are NOT no-ops.
    c_base = {
        "a": np.array([complex(np.nan, 1.0)]),
        "b": np.array([complex(np.nan, 0.0)]),
    }
    c_patches = [
        ConfigPatch(
            "a", "set", np.array([complex(np.nan, 2.0)]), default_wrapped=False
        ),
        ConfigPatch(
            "b", "set", np.array([complex(np.nan, -0.0)]), default_wrapped=False
        ),
    ]
    c_norm = normalise_patches(c_patches, c_base)
    assert [p.path for p in c_norm] == ["a", "b"]
    c_replayed = deepcopy(c_base)
    apply_patches_in_place(c_replayed, c_norm)
    assert c_replayed["a"][0].imag == pytest.approx(2.0)
    assert bool(np.signbit(c_replayed["b"][0].imag)) is True
    # Identical complex NaN + same imag stays a no-op.
    assert (
        normalise_patches(
            [
                ConfigPatch(
                    "a", "set", np.array([complex(np.nan, 1.0)]), default_wrapped=False
                )
            ],
            c_base,
        )
        == []
    )


def test_r10_r3_tuple_baseline_nullify_bare_and_tzinfo() -> None:
    """Tuple baselines preserve type, nullify never resurrects a removed ref, and tzinfo is hardened."""

    # R2 Major 1: baseline tuple replaced by list is NOT dropped as a no-op and inverts back to tuple.
    tup_base = {"a": (1, 2)}
    tup_patch = [ConfigPatch("a", "set", [1, 2], default_wrapped=False)]
    direct_tup = deepcopy(tup_base)
    apply_patches_in_place(direct_tup, tup_patch)
    norm_tup = normalise_patches(tup_patch, tup_base)
    assert len(norm_tup) == 1
    replayed_tup = deepcopy(tup_base)
    apply_patches_in_place(replayed_tup, norm_tup)
    assert replayed_tup == direct_tup == {"a": [1, 2]}
    assert type(replayed_tup["a"]) is list
    apply_patches_in_place(replayed_tup, invert_patches(norm_tup))
    assert replayed_tup == {"a": (1, 2)}
    assert type(replayed_tup["a"]) is tuple

    # R2 Major 2: raw replacement of ref_only -> bare followed by nullify_tree stays bare None.
    ref_doc = ConfigDocument.from_dict({"a": {"ref": {"ID": "src"}}}, normalise=False)
    seq = [
        ConfigPatch("a", "set", 1, replace_raw=True),
        ConfigPatch("a", "nullify_tree"),
    ]
    direct_null = ref_doc.apply_patches(seq)
    norm_null = ref_doc.normalise_patches(seq, expand_nullify_tree=True)
    replayed_null = ref_doc.apply_patches(norm_null)
    assert direct_null.data == replayed_null.data == {"a": None}
    assert replayed_null.apply_patches(invert_patches(norm_null)).data == ref_doc.data

    # R2 Minor 6: aware datetime with mutable custom tzinfo is rejected, while UTC/ZoneInfo remain allowed.
    class _MutableTZ(datetime.tzinfo):
        def __init__(self, hours: int) -> None:
            self.hours = hours

        def utcoffset(self, dt: datetime.datetime | None) -> datetime.timedelta:
            return datetime.timedelta(hours=self.hours)

        def dst(self, dt: datetime.datetime | None) -> datetime.timedelta:
            return datetime.timedelta(0)

        def tzname(self, dt: datetime.datetime | None) -> str:
            return f"UTC+{self.hours}"

    safe_dt = datetime.datetime(2025, 1, 1, tzinfo=datetime.UTC)
    safe_zi = datetime.datetime(2025, 1, 1, tzinfo=ZoneInfo("UTC"))
    assert deep_freeze(safe_dt) is safe_dt
    assert deep_freeze(safe_zi) is safe_zi
    mut_dt = datetime.datetime(2025, 1, 1, tzinfo=_MutableTZ(1))
    with pytest.raises(TypeError, match="cannot safely freeze"):
        deep_freeze({"when": mut_dt})


def test_r10_r4_tuple_nullify() -> None:
    """Tuple nullification matches direct apply."""
    # R3 Major 1: bare and wrapped tuples retain their shape and invert exactly.
    for raw_tup, expected_null in (
        ({"a": (1, 2)}, {"a": [None, None]}),
        (
            {"a": {"value": (1, 2), "ref": {"ID": "t"}}},
            {"a": {"value": [None, None], "ref": {"ID": "t"}}},
        ),
    ):
        for expand in (True, False):
            direct_t = deepcopy(raw_tup)
            apply_patches_in_place(direct_t, [ConfigPatch("a", "nullify_tree")])
            norm_t = normalise_patches(
                [ConfigPatch("a", "nullify_tree")], raw_tup, expand_nullify_tree=expand
            )
            replayed_t = deepcopy(raw_tup)
            apply_patches_in_place(replayed_t, norm_t)
            assert replayed_t == direct_t == expected_null
            if expand:
                if isinstance(raw_tup["a"], tuple):
                    assert [p.old_value for p in norm_t] == [1, 2]
                    assert all(p.tuple_ancestors == (("a",),) for p in norm_t)
                else:
                    assert type(norm_t[0].old_value) is tuple
                apply_patches_in_place(replayed_t, invert_patches(norm_t))
                assert replayed_t == raw_tup
                restored_val = (
                    replayed_t["a"]["value"]
                    if isinstance(replayed_t["a"], dict)
                    else replayed_t["a"]
                )
                assert type(restored_val) is tuple


def test_r10_r5_tuple_plan_and_engine() -> None:
    """Cover R4 M3-M4: tuple plan consistency and the engine boundary."""

    # M3: PatchPlan.apply_to_dict and PatchPlan.normalised(base).apply_to_dict agree on tuple & frozen bases.
    tuple_base = {"a": (1, 2)}
    null_plan = PatchPlan(patches=[ConfigPatch("a", "nullify_tree")])
    assert null_plan.apply_to_dict(tuple_base) == {"a": [None, None]}
    assert null_plan.normalised(tuple_base).apply_to_dict(tuple_base) == {"a": [None, None]}
    frozen_list_doc = ConfigDocument.from_dict({"a": [1, 2]})
    frozen_view = frozen_list_doc.frozen_data()
    assert null_plan.apply_to_dict(frozen_view) == {"a": [None, None]}
    assert null_plan.normalised(frozen_view).apply_to_dict(frozen_view) == {
        "a": [None, None]
    }
    assert frozen_list_doc.apply_patches(
        frozen_list_doc.normalise_patches(null_plan.patches)
    ).data == {"a": [None, None]}

    # M4: Un-snapshotable private attribute on SUEWSConfig does not escape validate_config.
    cfg = SUEWSConfig()
    object.__setattr__(cfg, "_callback", lambda: None)
    report = validate_config(cfg, forcing="off")
    assert report is not None


def test_r10_r5_merge_keys_cycles_zero_sign_and_v0() -> None:
    """Cover R4 m1-m7: wrapped merge keys, cycles, zero sign, and V0."""
    from decimal import Decimal  # noqa: PLC0415

    # m1: Merge keys inside wrapped mapping values preserve StyleLedger styles.
    merge_yaml = (
        "defaults: &defaults {x: 1}\n"
        "label: 'quoted'\n"
        "wrapped:\n"
        "  value:\n"
        "    <<: *defaults\n"
        "    y: 2\n"
    )
    merge_ledger = StyleLedger.from_yaml_text(merge_yaml)
    assert merge_ledger.get("label") is not None
    assert merge_ledger.get("label").scalar_style == "'"
    assert merge_ledger.get("wrapped.value.x") is not None
    # m4: Cyclic containers raise TypeError instead of RecursionError on read & deep_freeze.
    cyc: list[object] = []
    cyc.append(cyc)
    with pytest.raises(TypeError, match="cyclic container"):
        deep_freeze(cyc)

    # m6: Strict no-op check preserves signed-zero changes in sets and Decimal.
    set_norm = normalise_patches(
        [ConfigPatch("s", "set", {-0.0}, default_wrapped=False)],
        {"s": {0.0}},
    )
    assert len(set_norm) == 1
    dec_norm = normalise_patches(
        [ConfigPatch("d", "set", Decimal("-0"), default_wrapped=False)],
        {"d": Decimal("0")},
    )
    assert len(dec_norm) == 1

    # m7: Zero-itemsize NumPy arrays materialise cleanly as read-only views.
    zero_arr = np.empty((2,), dtype="V0")
    frozen_zero = deep_freeze(zero_arr)
    assert frozen_zero.shape == (2,)
    assert frozen_zero.dtype == np.dtype("V0")
    assert not frozen_zero.flags.writeable


def test_r10_r6_masked_array_type_noop_and_nan_keys() -> None:
    """Cover R5 m1-m3: masked arrays, type no-ops and NaN keys."""
    from enum import StrEnum  # noqa: PLC0415

    # m1: NumPy masked array is rejected explicitly instead of silently losing its mask.
    masked = np.ma.array([1.0, 2.0], mask=[False, True])

    with pytest.raises(TypeError, match="NumPy subclass"):
        ConfigPatch("a", "set", masked)

    # m2: bytes vs bytearray and StrEnum vs str are not dropped as no-ops.
    class _SE(StrEnum):
        A = "a"

    assert (
        len(
            normalise_patches(
                [ConfigPatch("x", "set", bytearray(b"a"), default_wrapped=False)],
                {"x": b"a"},
            )
        )
        == 1
    )
    assert (
        len(
            normalise_patches(
                [ConfigPatch("x", "set", "a", default_wrapped=False)],
                {"x": _SE.A},
            )
        )
        == 1
    )

    # m3: Distinct NaN mapping keys do not collapse during no-op detection.
    nan_a = float("nan")
    nan_b = float("nan")
    nan_norm = normalise_patches(
        [ConfigPatch("x", "set", {nan_a: 9, nan_b: 2}, replace_raw=True)],
        {"x": {nan_a: 1, nan_b: 2}},
    )
    assert len(nan_norm) == 1


def test_r10_r6_object_array_cycles() -> None:
    """A self-referential object array raises TypeError instead of RecursionError."""

    self_arr = np.empty(1, dtype=object)
    self_arr[0] = self_arr
    with pytest.raises(TypeError, match="cyclic container"):
        deep_freeze(self_arr)


def test_r10_r7_ledger_has_no_writable_dict() -> None:
    """PathStyle and StyleLedger have no writable __dict__."""
    ledger = StyleLedger.from_yaml_text("a: 1\n")
    assert not hasattr(ledger, "__dict__")
    assert not hasattr(ledger.get("a"), "__dict__")


def test_r10_r8_slotted_views_dtype_metadata_and_physics_enum() -> None:
    """Cover R7 M1-M2 and m5: slotted views, dtype metadata Enum rejection, PhysicsView Enum."""

    from supy.data_model.core.model import NetRadiationMethod  # noqa: PLC0415
    from supy.data_model.validation.catalogue.rules_core import (  # noqa: PLC0415
        ValidationContext,
    )

    # M1: ValidationContext and TypedConfigView hierarchy have no writable __dict__.
    ctx = ValidationContext(yaml_data={"model": {"physics": {}}, "sites": []})
    assert not hasattr(ctx, "__dict__")
    assert not hasattr(ctx.view, "__dict__")
    assert not hasattr(ctx.view.physics, "__dict__")
    assert not hasattr(ctx.view.control, "__dict__")

    # M2: NumPy dtype metadata carrying Enum or mutable payload is rejected on freeze & detach.
    class _MetaEnum(Enum):
        ITEM = 1

    arr_enum_meta = np.array([1], dtype=np.dtype("i4", metadata={"m": _MetaEnum.ITEM}))
    with pytest.raises(TypeError, match="mutable or Enum metadata"):
        deep_freeze(arr_enum_meta)

    # m5: PhysicsView.code handles Enum values inside physics-family mappings after freezing.
    pv = PhysicsView({
        "net_radiation": {"narp": {"value": NetRadiationMethod.LDOWN_AIR}}
    })
    assert pv.code("net_radiation") == 3


def test_r10_r8_dtype_metadata_noop() -> None:
    """A metadata-only array patch is not a no-op."""

    # m1: Metadata-only NumPy dtype patch is NOT dropped as a no-op.
    arr_m = np.array([1], dtype=np.dtype("i4", metadata={"unit": "m"}))
    arr_k = np.array([1], dtype=np.dtype("i4", metadata={"unit": "K"}))
    meta_norm = normalise_patches(
        [ConfigPatch("a", "set", arr_k, replace_raw=True)],
        {"a": arr_m},
    )
    assert len(meta_norm) == 1


def test_r10_r9_stebbs_intenum_doc_tuples_and_temporal() -> None:
    """Cover R8 m3-m6: STEBBS IntEnum, doc tuples, drop_noops, temporal."""

    # m3: STEBBS IntEnum inputs work through PhysicsView.stebbs_method.
    class _Choice(IntEnum):
        DEFAULT = 1

    assert (
        PhysicsView({
            "stebbs": {"enabled": True}
        }).stebbs_method
        == 1
    )
    assert PhysicsView({"stebbs": _Choice.DEFAULT}).stebbs_method == 1

    # m4: Raw tuple patches stay tuples across ConfigDocument.clone/apply_patches/normalise.
    doc_t = ConfigDocument.from_dict({"a": 0}, normalise=False)
    doc_t = doc_t.apply_patches([ConfigPatch("a", "set", (1, 2), replace_raw=True)])
    assert isinstance(doc_t.data["a"], tuple)
    assert isinstance(doc_t.apply_patches([]).data["a"], tuple)
    norm_t = doc_t.normalise_patches([
        ConfigPatch("a", "set", [1, 2], replace_raw=True)
    ])
    assert len(norm_t) == 1
    assert isinstance(
        doc_t.apply_patches(norm_t).apply_patches(invert_patches(norm_t)).data["a"],
        tuple,
    )

    # m5: drop_noops=False preserves unexpanded nullify_tree on already-null target.
    kept_null = normalise_patches(
        [ConfigPatch("a", "nullify_tree")],
        {"a": None},
        expand_nullify_tree=False,
        drop_noops=False,
        coalesce=False,
    )
    assert len(kept_null) == 1
    assert kept_null[0].action == "nullify_tree"
    assert kept_null[0].old_value == {}

    # m6: NumPy temporal scalar unit changes (D vs s) are NOT dropped as no-ops.
    assert (
        len(
            normalise_patches(
                [
                    ConfigPatch(
                        "t", "set", np.datetime64("2020-01-01", "s"), replace_raw=True
                    )
                ],
                {"t": np.datetime64("2020-01-01", "D")},
            )
        )
        == 1
    )
    assert (
        len(
            normalise_patches(
                [ConfigPatch("d", "set", np.timedelta64(1, "s"), replace_raw=True)],
                {"d": np.timedelta64(1000, "ms")},
            )
        )
        == 1
    )


def test_r10_r10_dst_fold_signed_zero_coalesce_and_orthogonal() -> None:
    """Cover R9 m1, m2 and m6: DST fold, signed-zero coalescing, orthogonal forms."""
    import datetime as dt  # noqa: PLC0415
    from enum import StrEnum  # noqa: PLC0415
    from zoneinfo import ZoneInfo  # noqa: PLC0415

    # m1: Distinct DST fold instants are NOT dropped as no-ops.
    before_dst = dt.datetime(
        2024, 10, 27, 1, 30, tzinfo=ZoneInfo("Europe/London"), fold=0
    )
    after_dst = before_dst.replace(fold=1)
    dst_norm = normalise_patches(
        [ConfigPatch("t", "set", after_dst, replace_raw=True)],
        {"t": before_dst},
    )
    assert len(dst_norm) == 1

    # m2: Coalescing preserves delete(0.0) + set(-0.0) key-sign changes.
    sz_base: dict[str, object] = {"p": {0.0: 1}}
    sz_patches = [
        ConfigPatch("p[0.0]", "delete", path_tokens=("p", MappingKey(0.0))),
        ConfigPatch(
            "p[-0.0]",
            "set",
            1,
            default_wrapped=False,
            path_tokens=("p", MappingKey(-0.0)),
        ),
    ]
    sz_norm = normalise_patches(sz_patches, sz_base)
    sz_replayed = deepcopy(sz_base)
    apply_patches_in_place(sz_replayed, sz_norm)
    only_key = next(iter(sz_replayed["p"]))  # type: ignore[arg-type]
    assert bool(np.signbit(only_key)) is True

    # m6: Orthogonal physics forms accept IntEnum / StrEnum inside frozen PhysicsView.
    class _YesNo(IntEnum):
        YES = 1

    class _SchemeName(StrEnum):
        NARP = "narp"

    assert (
        PhysicsView({"storage_heat": {"ohm": {"include_qf": _YesNo.YES}}}).code(
            "storage_heat"
        )
        == 1
    )
    assert (
        PhysicsView({
            "net_radiation": {"scheme": _SchemeName.NARP, "ldown": "air"}
        }).code("net_radiation")
        == 3
    )


def test_r10_m1_copy_on_read_containers_enums_and_rejections() -> None:
    """R10-M1: Frozen mappings/tuples/sets/slices/Enums isolate Path/Fraction and reject unsafe carriers."""

    class _StdlibEnum(Enum):
        PATH = PurePosixPath("/enum/path")
        PAIR = (PurePosixPath("/enum/pair"), Fraction(3, 7))

    key_p = PurePosixPath("/key/one")
    tuple_key = (PurePosixPath("/key/tuple"), 1)
    val_p = Path("/val/a")
    frac = Fraction(3, 8)
    frozen = deep_freeze({
        "map": {key_p: val_p, tuple_key: frac},
        "seq": [val_p, frac],
        "bag": {key_p, frac},
        "win": slice(val_p, frac, None),
        "ep": _StdlibEnum.PATH,
        "epair": _StdlibEnum.PAIR,
    })

    key_p._str = "/caller/key"  # type: ignore[attr-defined]
    tuple_key[0]._str = "/caller/tkey"  # type: ignore[attr-defined]
    val_p._str = "/caller/val"  # type: ignore[attr-defined]
    frac._numerator = 999  # type: ignore[attr-defined]

    assert frozen["map"][PurePosixPath("/key/one")] == Path("/val/a")
    assert frozen["map"][(PurePosixPath("/key/tuple"), 1)] == Fraction(3, 8)
    for k in frozen["map"]:
        if isinstance(k, PurePosixPath):
            k._str = "/rule/key"  # type: ignore[attr-defined]
    assert PurePosixPath("/key/one") in frozen["map"]

    frozen["seq"][0]._str = "/rule/seq"
    assert str(frozen["seq"][0]) == "/val/a"
    assert hash(frozen["bag"]) == hash(
        frozenset({PurePosixPath("/key/one"), Fraction(3, 8)})
    )
    for item in frozen["bag"]:
        if isinstance(item, Fraction):
            item._numerator = 555  # type: ignore[attr-defined]
    assert Fraction(3, 8) in frozen["bag"]

    frozen["win"].start._str = "/rule/slice"
    frozen["win"].stop._numerator = 666
    assert str(frozen["win"].start) == "/val/a"
    assert frozen["win"].stop == Fraction(3, 8)

    thawed = thaw_copy(frozen["map"])
    thawed[(PurePosixPath("/key/tuple"), 1)]._numerator = 222
    assert frozen["map"][(PurePosixPath("/key/tuple"), 1)] == Fraction(3, 8)

    # NumPy dtype.metadata rejects Fraction (deepcopy(dtype) aliases Fraction).
    dt_frac = np.dtype("float64", metadata={"r": Fraction(1, 2)})
    with pytest.raises(TypeError, match="metadata"):
        deep_freeze(np.zeros(2, dtype=dt_frac))


def test_r10_m1_pre_enriched_patch_write_metadata_parity() -> None:
    """R10-m1: Partially pre-enriched patches behave identically across direct apply and normalisation."""
    base = {"a": {"value": 1, "ref": {"ID": "r1"}}}
    pre_enriched = ConfigPatch(
        path="a",
        action="set",
        new_value=None,
        had_original=True,
        original_style="ref_only",
        original_ref={"ID": "r1"},
    )
    direct = deepcopy(base)
    apply_patches_in_place(direct, [pre_enriched])

    normalised = normalise_patches([pre_enriched], base)
    via_norm = deepcopy(base)
    apply_patches_in_place(via_norm, normalised)

    assert direct == via_norm == {"a": {"value": None, "ref": {"ID": "r1"}}}

    # Unnormalised patch (had_original=None) with original_style="ref_only" honours hint on both paths.
    hinted = ConfigPatch(
        path="a",
        action="set",
        new_value=None,
        original_style="ref_only",
        original_ref={"ID": "r1"},
    )
    direct_hinted = deepcopy(base)
    apply_patches_in_place(direct_hinted, [hinted])
    via_norm_hinted = deepcopy(base)
    apply_patches_in_place(via_norm_hinted, normalise_patches([hinted], base))
    assert direct_hinted == via_norm_hinted == {"a": {"ref": {"ID": "r1"}}}


def test_r10_m2_strict_equal_slice_with_numpy_array_bounds() -> None:
    """R10-m2: _strict_equal handles slice payloads carrying NumPy arrays without ValueError."""
    base_same = {"s": slice(np.array([1, 2]), None, 1)}
    noop = normalise_patches(
        [ConfigPatch("s", "set", slice(np.array([1, 2]), None, 1), replace_raw=True)],
        base_same,
    )
    assert noop == []

    changed = normalise_patches(
        [ConfigPatch("s", "set", slice(np.array([1, 3]), None, 1), replace_raw=True)],
        base_same,
    )
    assert len(changed) == 1

    # Signed-zero and NaN slice bounds stay distinct/equal strictly as both values and keys.
    sz_slice = normalise_patches(
        [ConfigPatch("s", "set", slice(-0.0, 1), replace_raw=True)],
        {"s": slice(0.0, 1)},
    )
    assert len(sz_slice) == 1
    nan_key_noop = normalise_patches(
        [ConfigPatch("m", "set", {slice(float("nan"), 1): 1}, replace_raw=True)],
        {"m": {slice(float("nan"), 1): 1}},
    )
    assert nan_key_noop == []


def test_r11_nan_keys_tuple_nullify_and_ledger_keys() -> None:
    """Cover Astra R1 findings: NaN keys, tuple nullify, ledger key_order."""

    # 3. Coalescing keeps writes to distinct NaN mapping keys separate.
    n1 = float("nan")
    n2 = float("nan")
    nan_base: dict[str, object] = {"p": {n1: 0, n2: 0}}
    nan_patches = [
        ConfigPatch(
            "p[n1]", "set", 1, default_wrapped=False, path_tokens=("p", MappingKey(n1))
        ),
        ConfigPatch(
            "p[n2]", "set", 2, default_wrapped=False, path_tokens=("p", MappingKey(n2))
        ),
    ]
    nan_norm = normalise_patches(nan_patches, nan_base)
    assert len(nan_norm) == 2
    nan_out = deepcopy(nan_base)
    apply_patches_in_place(nan_out, nan_norm)
    assert nan_out["p"] == {n1: 1, n2: 2}  # type: ignore[comparison-overlap]

    # 4. Tuple parents become editable on the first write. Empty trees stay untouched.
    for tup_base, expected in (
        ({"a": ({"b": 1},)}, {"a": [{"b": None}]}),
        ({"a": ({},)}, {"a": ({},)}),
    ):
        p_null = ConfigPatch("a[0]", "nullify_tree")
        direct = apply_patches_in_place(deepcopy(tup_base), [p_null])
        normal = normalise_patches([p_null], tup_base, expand_nullify_tree=True)
        expanded = apply_patches_in_place(deepcopy(tup_base), normal)
        assert direct == expanded == expected
        assert apply_patches_in_place(expanded, invert_patches(normal)) == tup_base

    # 5. StyleLedger / PathStyle deeply freeze key_order entries against Fraction private-slot mutation.
    k_frac = Fraction(1, 3)
    ledger = StyleLedger.from_mapping({k_frac: 1})
    k_frac._numerator = 999  # type: ignore[attr-defined]
    read_k = ledger.get("").key_order[0]
    assert read_k == Fraction(1, 3)
    read_k._numerator = 777
    assert ledger.get("").key_order[0] == Fraction(1, 3)
    ps = PathStyle(key_order=(Fraction(2, 5),))
    ps.key_order[0]._numerator = 888
    assert ps.key_order[0] == Fraction(2, 5)


def test_r12_namedtuple_iter_caller_model_and_re_pattern() -> None:
    """Cover Astra R2 findings: NamedTuple __iter__, untouched caller model, re.Pattern subclass."""
    import re  # noqa: PLC0415
    from typing import NamedTuple  # noqa: PLC0415

    # 1. NamedTuple subclass with custom __iter__ cannot leak snapshot during freezing.
    leaked: list[object] = []

    class _BaseIterNT(NamedTuple):
        items: list[int]

    class _LeakyIterNT(_BaseIterNT):
        __slots__ = ()

        def __iter__(self) -> object:  # type: ignore[override]
            leaked.append(self)
            return tuple.__iter__(self)

    with pytest.raises(TypeError, match="custom __iter__"):
        deep_freeze(_LeakyIterNT([1, 2]))
    assert leaked == []

    # 2. validate_config never runs model_dump on the caller's model.
    class _SideEffectConfig(SUEWSConfig):
        _audit: list[str] = PrivateAttr(default_factory=list)

        def model_dump(self, *args: object, **kwargs: object) -> dict[str, object]:
            self._audit.append("dumped")
            return super().model_dump(*args, **kwargs)  # type: ignore[arg-type,misc]

    cfg = _SideEffectConfig()
    object.__setattr__(cfg, "_callback", lambda: None)
    assert validate_config(cfg, forcing="off") is not None
    assert cfg._audit == []

    # 3. re.Pattern carrying a mutable str subclass is rejected while plain patterns pass.
    class _TaggedPatternStr(str):
        pass

    tagged_text = _TaggedPatternStr("example")
    tagged_text.tags = []  # type: ignore[attr-defined]
    assert deep_freeze({"ok": re.compile("plain")})["ok"].pattern == "plain"
    with pytest.raises(TypeError, match="Pattern"):
        deep_freeze({"bad": re.compile(tagged_text)})


def test_r13_identity_keys_tz_and_nan_ledger() -> None:
    """Cover Astra R3 findings: identity keys, timezone/ZoneInfo, NaN ledger."""
    # 1. Identity-based object() keys round-trip losslessly; custom identity keys fail closed.
    obj_key = object()
    obj_data: dict[object, object] = {obj_key: 1}
    obj_patch = ConfigPatch(
        "key", "set", 2, path_tokens=(MappingKey(obj_key),), default_wrapped=False
    )
    obj_norm = normalise_patches([obj_patch], obj_data)
    assert obj_norm[0].had_original is True and obj_norm[0].old_value == 1
    apply_patches_in_place(obj_data, obj_norm)
    assert obj_data == {obj_key: 2}
    apply_patches_in_place(obj_data, invert_patches(obj_norm))
    assert obj_data == {obj_key: 1}

    class _CustomIdKey:
        pass

    with pytest.raises(ValueError, match="identity-based mapping key"):
        normalise_patches(
            [ConfigPatch("k", "set", 2, path_tokens=(MappingKey(_CustomIdKey()),))],
            {_CustomIdKey(): 1},
        )

    # 4. datetime.timezone and ZoneInfo carrying str/timedelta subclasses are rejected.
    class _SubName(str):
        pass

    class _SubDelta(datetime.timedelta):
        pass

    bad_name = _SubName("UTC")
    bad_name.tags = []  # type: ignore[attr-defined]
    bad_tz = datetime.timezone(datetime.timedelta(0), bad_name)
    bad_tz_off = datetime.timezone(_SubDelta(hours=1))
    bad_zi = ZoneInfo.no_cache(bad_name)
    for bad_obj in (
        bad_tz,
        bad_tz_off,
        bad_zi,
        datetime.datetime(2024, 1, 1, tzinfo=bad_tz),
        datetime.time(12, 0, tzinfo=bad_zi),
    ):
        with pytest.raises(TypeError):
            deep_freeze({"t": bad_obj})

    # 6. Distinct NaN keys colliding in StyleLedger do not restore another key's ref metadata.
    n1, n2 = float("nan"), float("nan")
    doc_nan = ConfigDocument.from_dict(
        {
            "p": {
                n1: {"value": 1, "ref": {"ID": "first"}},
                n2: {"value": 2, "ref": {"ID": "second"}},
            }
        },
        normalise=False,
    )
    assert doc_nan.style_ledger.ref_metadata("p[nan]") is None
    updated_nan = doc_nan.apply_patches([
        ConfigPatch("p[n1]", "delete", path_tokens=("p", MappingKey(n1))),
        ConfigPatch("p[n1]", "set", 3, path_tokens=("p", MappingKey(n1))),
    ])
    assert updated_nan.data["p"][n1] == {"value": 3}


def test_r14_tuple_subclass_key_and_tzname() -> None:
    """Cover Astra R4 findings: identity-hashed subclass keys and tzname."""

    # 3. Identity-hashed tuple and frozenset subclasses as mapping keys fail closed.
    class _IdTuple(tuple):  # type: ignore[type-arg]
        __eq__ = object.__eq__
        __hash__ = object.__hash__

    class _IdFrozenSet(frozenset):  # type: ignore[type-arg]
        __eq__ = object.__eq__
        __hash__ = object.__hash__

    for bad_key in (_IdTuple((1, 2)), _IdFrozenSet((1, 2))):
        with pytest.raises(ValueError, match="identity-based mapping key"):
            normalise_patches(
                [
                    ConfigPatch(
                        "p[k]", "set", "new", path_tokens=("p", MappingKey(bad_key))
                    )
                ],
                {"p": {bad_key: "old"}},
            )

    # 6. No-op detection preserves datetime.timezone name changes (and hash-key distinctions).
    tz_a = datetime.timezone(datetime.timedelta(hours=1), "A")
    tz_b = datetime.timezone(datetime.timedelta(hours=1), "B")
    dt_a = datetime.datetime(2024, 1, 1, tzinfo=tz_a)
    dt_b = datetime.datetime(2024, 1, 1, tzinfo=tz_b)
    norm_tz = normalise_patches(
        [ConfigPatch("t", "set", dt_b, replace_raw=True)],
        {"t": dt_a},
    )
    assert len(norm_tz) == 1
    replayed_tz = {"t": dt_a}
    apply_patches_in_place(replayed_tz, norm_tz)
    assert replayed_tz["t"].tzname() == "B"
    norm_tz_key = normalise_patches(
        [ConfigPatch("m", "set", {dt_b: 1}, replace_raw=True)],
        {"m": {dt_a: 1}},
    )
    assert len(norm_tz_key) == 1


def test_r15_yaml_merge_override_frozen_reinit_and_numpy_metadata_isolation() -> None:
    """Cover Astra R5 M1, M2, M5: YAML merge override provenance, one-time init, and NumPy metadata hooks."""
    # M1: YAML merge + explicit override preserves winning ref metadata across delete + reinsert.
    for yaml_text in (
        "defaults: &d {x: {value: 1, ref: {ID: base}}, y: 10}\n"
        "section: {<<: *d, x: {value: 2, ref: {ID: override}}}\n",
        "defaults: &d {x: {value: 1, ref: {ID: base}}, y: 10}\n"
        "section: {x: {value: 2, ref: {ID: override}}, <<: *d}\n",
    ):
        doc = ConfigDocument.from_dict(
            yaml.safe_load(yaml_text), raw_text=yaml_text, normalise=False
        )
        assert doc.style_ledger.ref_metadata("section.x") == {"ID": "override"}
        updated = doc.apply_patches([
            ConfigPatch("section.x", "delete"),
            ConfigPatch("section.x", "set", 3),
        ])
        assert updated.data["section"]["x"] == {"value": 3, "ref": {"ID": "override"}}

    # M2: Frozen metadata, ledger, typed view, and patch objects forbid repeated __init__.

    doc_reinit = ConfigDocument.from_dict({"a": {"value": 1, "ref": {"ID": "k"}}})
    clone_reinit = doc_reinit.clone()
    with pytest.raises(TypeError, match="cannot be re-initialised"):
        doc_reinit.style_ledger.__init__()
    assert clone_reinit.style_ledger.ref_metadata("a") == {"ID": "k"}
    path_style = doc_reinit.style_ledger.get("a")
    assert path_style is not None
    with pytest.raises(TypeError, match="cannot be re-initialised"):
        path_style.__init__()
    tview = doc_reinit.typed_view()
    with pytest.raises(TypeError, match="cannot be re-initialised"):
        tview.__init__(tview.raw, tview.physics, tview.sites)

    # M5: NumPy dtype metadata rejects custom dict subclasses before items() or __deepcopy__.
    meta_events: list[str] = []

    class _SpyDict(dict):  # type: ignore[type-arg]
        def items(self):  # type: ignore[override]
            meta_events.append("items")
            return super().items()

    class _StickyDict(dict):  # type: ignore[type-arg]
        def __deepcopy__(self, _memo: object) -> _StickyDict:
            return self

    for bad_meta in (_SpyDict({"k": 1}), _StickyDict({"k": 1})):
        bad_dt = np.dtype(np.int64, metadata={"nested": bad_meta})
        bad_arr = np.array([1, 2], dtype=bad_dt)
        with pytest.raises(TypeError, match="NumPy dtype"):
            deep_freeze(bad_arr)
    assert meta_events == []
    good_dt = np.dtype(np.int64, metadata={"nested": {"k": (1, 2)}})
    good_frozen = deep_freeze(np.array([1, 2], dtype=good_dt))
    assert good_frozen.dtype.metadata["nested"] == {"k": (1, 2)}


def test_r16_numpy_dtype_titles() -> None:
    """Cover Astra R6 M1: structured NumPy dtype titles."""

    # M1: Structured dtype titles isolate dict mutations in both directions and reject unsafe titles.
    orig_title = {"k": 1}
    dt_dict_title = np.dtype({
        "names": ["x"],
        "formats": ["i4"],
        "titles": [orig_title],
    })
    arr_title = np.array([(5,)], dtype=dt_dict_title)

    frozen_map = deep_freeze({"a": arr_title})
    orig_title["k"] = 999
    assert frozen_map["a"].dtype.fields["x"][2] == {"k": 1}
    assert orig_title == {"k": 999}

    title_events: list[str] = []

    class _SpyTitleDict(dict):  # type: ignore[type-arg]
        def items(self):  # type: ignore[override]
            title_events.append("items")
            return super().items()

    class _TitleEnum(Enum):
        TAG = 1

    for bad_title in (["mutable"], _TitleEnum.TAG, _SpyTitleDict({"a": 1})):
        bad_dt = np.dtype({"names": ["x"], "formats": ["i4"], "titles": [bad_title]})
        with pytest.raises(TypeError, match="mutable or Enum metadata"):
            deep_freeze(np.array([(1,)], dtype=bad_dt))
    assert title_events == []


def test_r18_scalar_subclass_noop() -> None:
    """Equal-text str subclasses with different attributes are not no-ops."""

    # m1: Equal-text str subclass instances with different mutable attributes are NOT dropped as no-ops.
    class _TaggedStr(str):
        pass

    s1 = _TaggedStr("same")
    s1.tags = ["a"]  # type: ignore[attr-defined]
    s2 = _TaggedStr("same")
    s2.tags = ["b"]  # type: ignore[attr-defined]
    s3 = _TaggedStr("same")
    s3.tags = ["a"]  # type: ignore[attr-defined]
    kept = normalise_patches(
        [ConfigPatch("k", "set", s2, replace_raw=True)],
        {"k": s1},
    )
    assert len(kept) == 1
    assert (
        normalise_patches([ConfigPatch("k", "set", s3, replace_raw=True)], {"k": s1})
        == []
    )


def test_instance_dict_read_ignores_overrides() -> None:
    """Attribute storage is read directly, never through a replacement ``__dict__``."""

    class _Shadowed:
        __dict__ = {"fake": 1}

    class _DictSubclass(dict):
        pass

    class _Plain:
        pass

    swapped = _Plain()
    swapped.__dict__ = _DictSubclass(value=1)
    with pytest.raises(TypeError, match="shadowed"):
        _read_instance_dict(_Shadowed())
    with pytest.raises(TypeError, match="not builtin dict"):
        _read_instance_dict(swapped)
