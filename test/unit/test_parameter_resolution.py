"""Unit tests for the Python data-model parameter resolution step (gh#2930)."""

from __future__ import annotations

from copy import deepcopy
from dataclasses import replace
from importlib.resources import as_file
import json
from pathlib import Path
from unittest.mock import patch

import pandas as pd
import pytest
import yaml

from supy._env import trv_supy_module  # ruff: ignore[import-private-name]
from supy._provenance import json_sha256  # ruff: ignore[import-private-name]
from supy._run_period import canonicalise_resolved_bound  # ruff: ignore[import-private-name]
from supy._run_rust import (  # ruff: ignore[import-private-name]
    _engine_document,
    _grid_config_jsons,
    _resolved_engine_config,
    _yaml_Dumper,
    config_to_engine_yaml,
)
from supy.data_model.core import (
    DEFAULT_RELATION_ORDER,
    DerivedValue,
    ParameterRelation,
    Reference,
    RefValue,
    RelationOutcome,
    RelationRegistry,
    ResolutionConflict,
    ResolutionContext,
    SUEWSConfig,
    capture_provenance_from_document,
    capture_provenance_from_model,
    exit_gate,
    get_default_registry,
)
from supy.data_model.core.config import (
    df_from_cols,
    merge_df_state_cols,
    storage_heat_code_context,
)
from supy.data_model.core.field_errors import StructuredRuleError
from supy.data_model.core.model import SetpointMethod
from supy.data_model.core.physics_written import respell_options
from supy.data_model.core.resolution import (
    resolution_registry_signature,
    resolve_for_export,
)
from supy.data_model.core.type import (
    resolve_stebbs_method_code,
    resolve_storage_heat_code,
)
from supy.data_model.validation.engine import (
    ValidationEngine,
    _prepare_validation_entry,  # ruff: ignore[import-private-name]
)
from supy.data_model.validation.readiness import (
    clear_simulation_validation_cache,
    validate_simulation_config_catalogue,
)
from supy.suews_sim import SUEWSSimulation

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
    pytest.mark.contract("C-EMIT"),
]


def _load_sample_dict() -> dict:
    sample_yaml = trv_supy_module / "sample_data" / "sample_config.yml"
    with sample_yaml.open(encoding="utf-8") as fh:
        return yaml.safe_load(fh)


def _load_sample_config() -> SUEWSConfig:
    sample_yaml = trv_supy_module / "sample_data" / "sample_config.yml"
    with as_file(sample_yaml) as path_cfg:
        return SUEWSConfig.from_yaml(str(path_cfg))


def _make_bldgs_alb_relation(
    *,
    derived_alb: float = 0.27,
    conflict_severity: str | None = None,
    relation_id: str = "test_bldgs_alb",
    rule_id: str = "test_bldgs_alb_conflict",
) -> ParameterRelation:
    """Build an isolated test-local relation that derives ``land_cover.bldgs.alb``."""

    def _apply(ctx: ResolutionContext) -> RelationOutcome:
        derived_list: list[DerivedValue] = []
        conflicts: list[ResolutionConflict] = []
        for idx, site in enumerate(ctx.config.sites):
            target = f"sites[{idx}].properties.land_cover.bldgs.alb"
            bldgs = site.properties.land_cover.bldgs
            prev_raw = bldgs.alb.value if isinstance(bldgs.alb, RefValue) else bldgs.alb
            was_set = ctx.is_user_set(target)
            bldgs.alb = RefValue(derived_alb)
            derived_list.append(
                DerivedValue(
                    relation_id=relation_id,
                    site_index=idx,
                    site_gridid=site.gridiv,
                    target_path=target,
                    source_paths=(
                        f"sites[{idx}].properties.vertical_layers.roofs[0].alb",
                    ),
                    previous_value=prev_raw,
                    resolved_value=derived_alb,
                    was_user_set=was_set,
                )
            )
            if conflict_severity is not None and was_set and prev_raw != derived_alb:
                conflicts.append(
                    ResolutionConflict(
                        relation_id=relation_id,
                        rule_id=rule_id,
                        code="validator.patch_conflict",
                        severity=conflict_severity,
                        site_index=idx,
                        site_gridid=site.gridiv,
                        yaml_path=target,
                        related_paths=(
                            f"sites[{idx}].properties.vertical_layers.roofs[0].alb",
                        ),
                        authored_value=prev_raw,
                        derived_value=derived_alb,
                        message=(
                            f"Site {idx}: authored bldgs.alb ({prev_raw}) "
                            f"disagrees with derived value ({derived_alb})"
                        ),
                    )
                )
        return RelationOutcome(derived=derived_list, conflicts=conflicts)

    return ParameterRelation(
        relation_id=relation_id,
        rule_id=rule_id,
        description="Test relation deriving building albedo.",
        reads=("sites.*.properties.vertical_layers.roofs.*.alb",),
        writes=("sites.*.properties.land_cover.bldgs.alb",),
        depends_on=(),
        apply=_apply,
    )


def _noop_relation(
    relation_id: str,
    *,
    writes: tuple[str, ...] = (),
    depends_on: tuple[str, ...] = (),
) -> ParameterRelation:
    return ParameterRelation(
        relation_id=relation_id,
        rule_id=f"{relation_id}_rule",
        description=f"Test relation {relation_id}",
        reads=(),
        writes=writes,
        depends_on=depends_on,
        apply=lambda _ctx: RelationOutcome(),
    )


# ---------------------------------------------------------------------------
# Production defaults (no relation applies to the sample, outputs unchanged)
# ---------------------------------------------------------------------------


def test_default_registry_holds_the_production_relations() -> None:
    """The registry holds each relation of the production order, by its ID."""
    assert DEFAULT_RELATION_ORDER == (
        "building_facet_water",
        "envelope_facet_layers",
        "envelope_building_slab",
    )
    assert resolution_registry_signature() == DEFAULT_RELATION_ORDER
    assert len(get_default_registry()) == len(DEFAULT_RELATION_ORDER)


def test_a_relation_that_does_not_apply_is_not_run_and_needs_no_copy() -> None:
    """Skip a relation by its ``applies``; without any other the config is passed on."""
    cfg = _load_sample_config()
    rel = replace(_make_bldgs_alb_relation(), applies=lambda config: config is not cfg)

    resolved, report = resolve_for_export(cfg, relations=[rel])

    assert resolved is cfg
    assert report.status == "resolved"
    assert report.applied_relations == ()
    assert report.derived == ()


def test_resolve_parameters_returns_independent_copy_without_mutation() -> None:
    """Calling resolve_parameters never mutates the caller's config or fields_set."""
    cfg = _load_sample_config()
    before_fields = set(cfg.model_fields_set)
    before_dump = cfg.model_dump(mode="json")

    resolved, report = cfg.resolve_parameters()

    assert resolved is not cfg
    assert report.status == "resolved"
    assert report.already_resolved is False
    assert report.skipped_reason is None
    assert report.error is None
    assert report.applied_relations == ()
    assert report.derived == ()
    assert report.conflicts == ()
    assert "sites[0].properties.lat" in report.user_set_paths
    assert set(cfg.model_fields_set) == before_fields
    assert cfg.model_dump(mode="json") == before_dump
    assert resolved.model_dump(mode="json") == before_dump


def _load_two_site_sample_config() -> SUEWSConfig:
    raw = _load_sample_dict()
    site0 = deepcopy(raw["sites"][0])
    site1 = deepcopy(raw["sites"][0])
    site1["gridiv"] = 2
    site1["name"] = "KCL_2"
    raw["sites"] = [site0, site1]
    return SUEWSConfig.from_dict(raw)


def _independent_df_state_baseline(cfg: SUEWSConfig) -> pd.DataFrame:
    """Assemble df_state directly from site and model columns without to_df_state."""
    phys = cfg.model.physics
    stebbs_code = resolve_stebbs_method_code(phys)
    stebbs_phys = getattr(phys, "stebbs", None)
    setpoint_raw = getattr(stebbs_phys, "setpoint", None) if stebbs_phys else None
    if isinstance(setpoint_raw, RefValue):
        setpoint_raw = setpoint_raw.value
    setpoint_active = (
        stebbs_code is None or stebbs_code != 0
    ) and setpoint_raw in {SetpointMethod.SCHEDULED, SetpointMethod.SCHEDULED.value}
    with (
        storage_heat_code_context(resolve_storage_heat_code(phys)),
        type(cfg)._scheme_validation_context(
            **type(cfg)._resolve_scheme_context_kwargs(
                cfg, stebbs_setpoint_profile_active=setpoint_active
            )
        ),
    ):
        grid_ids: list[int] = []
        site_col_dicts: list[dict] = []
        for site in cfg.sites:
            grid_id = site.gridiv
            grid_ids.append(grid_id)
            site_cols = site._to_df_state_cols(grid_id)
            model_cols = cfg.model._to_df_state_cols(grid_id)
            merge_df_state_cols(site_cols, model_cols)
            site_cols["config", "0"] = cfg.name
            site_cols["description", "0"] = cfg.description
            site_col_dicts.append(site_cols)

    ordered_cols: list = []
    seen_cols: set = set()
    for sc in site_col_dicts:
        for k in sc:
            if k not in seen_cols:
                seen_cols.add(k)
                ordered_cols.append(k)
    combined = {
        k: [sc.get(k, float("nan")) for sc in site_col_dicts] for k in ordered_cols
    }
    df = df_from_cols(combined, index=pd.Index(grid_ids, name="grid"))
    # Replicate SUEWSConfig.to_df_state's canonical column ordering independently.
    import ast  # ruff: ignore[import-outside-top-level]

    def _sort_key(col: tuple[str, str]) -> tuple[str, tuple]:
        val = ast.literal_eval(col[1])
        return (col[0], val if isinstance(val, tuple) else (val,))

    sorted_cols = sorted(df.columns, key=_sort_key)
    df = df.reindex(columns=pd.MultiIndex.from_tuples(sorted_cols))
    df.columns.set_names(["var", "ind_dim"], inplace=True)
    df.index.name = "grid"
    return df


def test_export_routes_unchanged_when_no_relation_applies() -> None:
    """Engine dict, engine YAML bytes, and multi-site JSON bytes are unchanged."""
    cfg = _load_two_site_sample_config()
    expected_dump = cfg.model_dump(exclude_none=True, mode="json")
    resolved, report = _resolved_engine_config(cfg)
    assert report.status == "resolved"
    assert resolved.model_dump(exclude_none=True, mode="json") == expected_dump

    # The engine's document names the physics options; nothing else differs.
    respell_options(expected_dump)
    assert _engine_document(resolved) == expected_dump

    expected_yaml_dict = deepcopy(expected_dump)
    for key in ("start_time", "end_time"):
        expected_yaml_dict["model"]["control"][key] = canonicalise_resolved_bound(
            expected_yaml_dict["model"]["control"][key],
            f"model.control.{key}",
        )
    expected_yaml_text = yaml.dump(
        expected_yaml_dict,
        default_flow_style=False,
        sort_keys=False,
        Dumper=_yaml_Dumper,
    )
    assert config_to_engine_yaml(cfg, for_file_output=False) == expected_yaml_text

    grid_ids, grid_jsons = _grid_config_jsons(cfg)
    assert grid_ids == [1, 2]
    for idx, payload_str in enumerate(grid_jsons):
        expected_site_payload = deepcopy(expected_dump)
        expected_site_payload["sites"] = [deepcopy(expected_dump["sites"][idx])]
        assert payload_str == json.dumps(expected_site_payload)


def test_df_state_and_simulation_digest_unchanged_when_no_relation_applies() -> None:
    """DataFrame export matches independent baseline; digest and update stay intact."""
    cfg = _load_two_site_sample_config()

    df_actual = cfg.to_df_state()
    df_baseline = _independent_df_state_baseline(cfg)
    pd.testing.assert_frame_equal(
        df_actual, df_baseline, check_exact=True, check_dtype=True
    )
    assert list(df_actual.index) == [1, 2]
    assert df_actual.shape[1] > 100

    sim = SUEWSSimulation(cfg)
    df_empty_forcing = pd.DataFrame(index=pd.DatetimeIndex([]))
    captured_inputs = sim._snapshot_input_identity(df_empty_forcing)
    assert captured_inputs["config"]["effective_sha256"] == json_sha256(
        cfg.model_dump(mode="json")
    )

    sim.update_config({"sites": {0: {"properties": {"lat": 51.52}}}})
    assert sim.config.sites[0].properties.lat.value == pytest.approx(51.52)
    assert sim.config.sites[1].model_dump(mode="json") == cfg.sites[1].model_dump(
        mode="json"
    )


# ---------------------------------------------------------------------------
# Leaf-level provenance
# ---------------------------------------------------------------------------


def _load_sample_without_vertical_layers() -> SUEWSConfig:
    """Return a valid sample config whose ``vertical_layers`` is default-built."""
    raw = _load_sample_dict()
    raw["sites"][0]["properties"].pop("vertical_layers", None)
    return SUEWSConfig.from_dict(raw)


def test_nested_facet_mutation_marks_only_changed_leaf() -> None:
    """Mutating roofs[1].state_limit marks only that leaf, never siblings."""
    cfg = _load_sample_without_vertical_layers()
    cfg.sites[0].properties.vertical_layers.roofs[1].state_limit = RefValue(0.25)

    prov = capture_provenance_from_model(cfg)
    target = "sites[0].properties.vertical_layers.roofs[1].state_limit"
    assert prov.is_user_set(target)
    assert not prov.is_user_set(
        "sites[0].properties.vertical_layers.roofs[0].state_limit"
    )
    assert not prov.is_user_set(
        "sites[0].properties.vertical_layers.roofs[2].state_limit"
    )
    assert not prov.is_user_set("sites[0].properties.vertical_layers.roofs[1].alb")
    assert not prov.is_user_set(
        "sites[0].properties.vertical_layers.roofs[1].wet_threshold"
    )
    assert "sites[0].properties.vertical_layers.roofs" in prov.container_paths
    assert "sites[0].properties.vertical_layers.roofs" not in prov.user_set_paths


def test_in_place_list_mutation_without_fields_set_marks_only_changed_leaf() -> None:
    """In-place mutation of a default-built list marks only that leaf."""
    cfg = _load_sample_without_vertical_layers()
    assert "vertical_layers" not in cfg.sites[0].properties.model_fields_set
    assert "height" not in cfg.sites[0].properties.vertical_layers.model_fields_set
    cfg.sites[0].properties.vertical_layers.height[1] = 15.0

    prov = capture_provenance_from_model(cfg)
    assert prov.is_user_set("sites[0].properties.vertical_layers.height")
    assert not prov.is_user_set("sites[0].properties.vertical_layers.nlayer")
    assert not prov.is_user_set(
        "sites[0].properties.vertical_layers.roofs[0].state_limit"
    )
    assert not prov.is_user_set(
        "sites[0].properties.vertical_layers.roofs[1].state_limit"
    )


def test_scalar_and_wrapped_refvalue_map_to_same_leaf() -> None:
    """Bare scalars and RefValue wrappers identify the same physical leaf path."""
    raw_scalar = _load_sample_dict()
    raw_scalar["sites"][0]["properties"]["land_cover"]["bldgs"]["alb"] = 0.22
    raw_wrapped = _load_sample_dict()
    raw_wrapped["sites"][0]["properties"]["land_cover"]["bldgs"]["alb"] = {
        "value": 0.22,
        "ref": {"desc": "measured"},
    }
    leaf = "sites[0].properties.land_cover.bldgs.alb"
    prov_doc_scalar = capture_provenance_from_document(raw_scalar)
    prov_doc_wrapped = capture_provenance_from_document(raw_wrapped)
    assert prov_doc_scalar.is_user_set(leaf)
    assert prov_doc_wrapped.is_user_set(leaf)
    assert prov_doc_scalar.user_set_paths == prov_doc_wrapped.user_set_paths

    cfg_scalar = SUEWSConfig.from_dict(raw_scalar)
    cfg_wrapped = SUEWSConfig.from_dict(raw_wrapped)
    assert capture_provenance_from_model(cfg_scalar).is_user_set(leaf)
    assert capture_provenance_from_model(cfg_wrapped).is_user_set(leaf)


def test_metadata_only_ref_edit_does_not_fabricate_physical_authorship() -> None:
    """Editing only reference metadata never marks a physical parameter as authored."""
    raw = _load_sample_dict()
    raw["sites"][0]["properties"]["land_cover"]["bldgs"].pop(
        "wet_threshold", None
    )
    cfg = SUEWSConfig.from_dict(raw)
    cfg.sites[0].properties.land_cover.bldgs.ref = Reference(desc="note only")

    prov = capture_provenance_from_model(cfg)
    leaf = "sites[0].properties.land_cover.bldgs.wet_threshold"
    ref_path = "sites[0].properties.land_cover.bldgs.ref"
    assert not prov.is_user_set(leaf)
    assert not prov.is_user_set(ref_path)
    assert prov.is_metadata_only(ref_path)
    assert prov.leaf_state(ref_path) == "metadata_only"

    doc_prov = capture_provenance_from_document({
        "sites": [
            {
                "properties": {
                    "land_cover": {
                        "bldgs": {"wet_threshold": {"ref": {"desc": "only ref"}}}
                    }
                }
            }
        ]
    })
    assert not doc_prov.is_user_set(leaf)
    assert doc_prov.is_metadata_only(leaf)


def test_distinguishes_omitted_null_authored_default_fix_and_derived() -> None:
    """UserProvenance distinguishes omitted, null, default, fix, and derived leaves."""
    raw_base = _load_sample_dict()
    raw_base["sites"][0]["properties"]["land_cover"]["bldgs"].pop(
        "wet_threshold", None
    )
    raw_default = SUEWSConfig.from_dict(raw_base).sites[
        0
    ].properties.land_cover.bldgs.wet_threshold
    default_wet_threshold = (
        raw_default.value if isinstance(raw_default, RefValue) else raw_default
    )

    raw = _load_sample_dict()
    raw["model"]["control"]["forcing"]["file"] = None
    raw["sites"][0]["properties"]["land_cover"]["bldgs"]["wet_threshold"] = (
        default_wet_threshold
    )
    raw["sites"][0]["properties"]["land_cover"]["bldgs"]["emis"] = 0.92
    raw["sites"][0]["properties"]["land_cover"]["paved"].pop(
        "wet_threshold", None
    )
    raw["sites"][0]["properties"]["land_cover"]["grass"].pop(
        "wet_threshold", None
    )

    cfg = SUEWSConfig.from_dict(raw)
    prov = capture_provenance_from_model(cfg).with_applied_fix_paths({
        "sites[0].properties.land_cover.paved.wet_threshold"
    })

    assert prov.leaf_state("model.control.forcing.file") == "explicit_null"
    assert prov.is_explicit_null("model.control.forcing.file")
    assert prov.leaf_state("sites[0].properties.land_cover.bldgs.wet_threshold") == (
        "authored_default"
    )
    assert prov.is_authored_default(
        "sites[0].properties.land_cover.bldgs.wet_threshold"
    )
    assert prov.leaf_state("sites[0].properties.land_cover.bldgs.emis") == "user_set"
    assert prov.leaf_state("sites[0].properties.land_cover.paved.wet_threshold") == (
        "applied_fix"
    )
    assert not prov.is_user_set(
        "sites[0].properties.land_cover.paved.wet_threshold"
    )
    assert (
        prov.leaf_state("sites[0].properties.land_cover.grass.wet_threshold")
        == "omitted"
    )
    assert (
        prov.leaf_state(
            "sites[0].properties.land_cover.grass.wet_threshold",
            derived_paths={"sites[0].properties.land_cover.grass.wet_threshold"},
        )
        == "derived"
    )


def test_factory_generated_defaults_not_attributed_to_user() -> None:
    """Omitted WaterDistribution and HourlyProfile blocks stay unauthored."""
    raw = _load_sample_dict()
    raw["sites"][0]["properties"]["land_cover"]["bldgs"].pop("waterdist", None)
    raw["sites"][0]["properties"]["anthropogenic_emissions"]["co2"].pop(
        "profile_traffic_24hr", None
    )
    cfg = SUEWSConfig.from_dict(raw)
    prov = capture_provenance_from_model(cfg)

    waterdist_prefix = "sites[0].properties.land_cover.bldgs.waterdist."
    profile_prefix = (
        "sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr."
    )
    assert not any(p.startswith(waterdist_prefix) for p in prov.user_set_paths)
    assert not any(p.startswith(profile_prefix) for p in prov.user_set_paths)

    # Metadata-only edit on a factory-populated RefValue stays metadata-only.
    cfg.sites[0].properties.land_cover.bldgs.waterdist.to_runoff.ref = Reference(
        desc="factory note"
    )
    prov_meta = capture_provenance_from_model(cfg)
    runoff_path = f"{waterdist_prefix}to_runoff"
    assert not prov_meta.is_user_set(runoff_path)
    assert prov_meta.is_metadata_only(runoff_path)

    # Subsequent physical edit marks only the edited destination.
    cfg.sites[0].properties.land_cover.bldgs.waterdist.to_runoff.value = 0.75
    prov_mut = capture_provenance_from_model(cfg)
    assert prov_mut.is_user_set(runoff_path)
    assert not prov_mut.is_user_set(f"{waterdist_prefix}to_paved")


# ---------------------------------------------------------------------------
# RelationRegistry validation and deterministic ordering
# ---------------------------------------------------------------------------


def test_registry_rejects_duplicate_relation_ids() -> None:
    """Duplicate relation_id entries are refused."""
    r1 = _noop_relation("rel_a")
    r2 = _noop_relation("rel_a")
    with pytest.raises(ValueError, match="Duplicate parameter relation_id"):
        RelationRegistry([r1, r2])


def test_registry_rejects_unknown_dependency() -> None:
    """Unknown depends_on targets are refused."""
    r1 = _noop_relation("rel_a", depends_on=("missing_rel",))
    with pytest.raises(ValueError, match="unknown relation"):
        RelationRegistry([r1])


def test_registry_rejects_cyclic_dependencies() -> None:
    """Cyclic depends_on edges are refused."""
    r1 = _noop_relation("rel_a", depends_on=("rel_b",))
    r2 = _noop_relation("rel_b", depends_on=("rel_a",))
    with pytest.raises(ValueError, match="Cyclic dependency"):
        RelationRegistry([r1, r2])


def test_registry_rejects_order_violating_dependency() -> None:
    """Execution order contradicting depends_on is refused."""
    r1 = _noop_relation("rel_a")
    r2 = _noop_relation("rel_b", depends_on=("rel_a",))
    with pytest.raises(ValueError, match="must run after dependency"):
        RelationRegistry([r2, r1])
    with pytest.raises(ValueError, match="must run after dependency"):
        RelationRegistry([r1, r2], order=("rel_b", "rel_a"))


def test_registry_rejects_undeclared_write_write_collision() -> None:
    """Unordered overlapping writes are refused."""
    r1 = _noop_relation("rel_a", writes=("sites.*.properties.land_cover.bldgs.alb",))
    r2 = _noop_relation("rel_b", writes=("sites.*.properties.land_cover.bldgs.alb",))
    with pytest.raises(ValueError, match="Undeclared write-write collision"):
        RelationRegistry([r1, r2])


def test_registry_allows_ordered_write_write_via_depends_on() -> None:
    """Overlapping writes ordered by depends_on are accepted."""
    r1 = _noop_relation("rel_a", writes=("sites.*.properties.land_cover.bldgs.alb",))
    r2 = _noop_relation(
        "rel_b",
        writes=("sites.*.properties.land_cover.bldgs.alb",),
        depends_on=("rel_a",),
    )
    reg = RelationRegistry([r1, r2], order=("rel_a", "rel_b"))
    assert reg.signature() == ("rel_a", "rel_b")


def test_conflict_rejects_uppercase_problem_code() -> None:
    """ResolutionConflict enforces lowercase dotted problem codes (#2870)."""
    with pytest.raises(ValueError, match="lowercase dotted problem code"):
        ResolutionConflict(
            relation_id="rel_a",
            rule_id="rel_a_rule",
            code="UPPER.CODE",
            severity="WARNING",
            site_index=0,
            site_gridid=1,
            yaml_path="sites[0].properties.land_cover.bldgs.alb",
            related_paths=(),
            authored_value=0.12,
            derived_value=0.25,
            message="Mismatch",
        )


def test_executes_relations_in_fixed_order_with_derived_so_far() -> None:
    """Relations execute in declared order and see earlier derivations."""
    seen_order: list[str] = []
    seen_prior_derived: list[tuple[str, ...]] = []

    def apply_first(ctx: ResolutionContext) -> RelationOutcome:
        seen_order.append("first")
        seen_prior_derived.append(tuple(d.target_path for d in ctx.derived_so_far))
        ctx.config.sites[0].properties.land_cover.bldgs.alb = RefValue(0.25)
        return RelationOutcome(
            derived=(
                DerivedValue(
                    relation_id="first",
                    site_index=0,
                    site_gridid=ctx.config.sites[0].gridiv,
                    target_path="sites[0].properties.land_cover.bldgs.alb",
                    source_paths=(),
                    previous_value=0.12,
                    resolved_value=0.25,
                    was_user_set=True,
                ),
            )
        )

    def apply_second(ctx: ResolutionContext) -> RelationOutcome:
        seen_order.append("second")
        seen_prior_derived.append(tuple(d.target_path for d in ctx.derived_so_far))
        assert ctx.is_derived("sites[0].properties.land_cover.bldgs.alb")
        return RelationOutcome()

    reg = RelationRegistry(
        [
            ParameterRelation(
                relation_id="second",
                rule_id="second_rule",
                description="Runs second.",
                reads=("sites.*.properties.land_cover.bldgs.alb",),
                writes=(),
                depends_on=("first",),
                apply=apply_second,
            ),
            ParameterRelation(
                relation_id="first",
                rule_id="first_rule",
                description="Runs first.",
                reads=(),
                writes=("sites.*.properties.land_cover.bldgs.alb",),
                depends_on=(),
                apply=apply_first,
            ),
        ],
        order=("first", "second"),
    )
    cfg = _load_sample_config()
    resolved, report = cfg.resolve_parameters(relations=reg)

    assert seen_order == ["first", "second"]
    assert seen_prior_derived == [
        (),
        ("sites[0].properties.land_cover.bldgs.alb",),
    ]
    assert report.applied_relations == ("first", "second")
    assert resolved.sites[0].properties.land_cover.bldgs.alb.value == pytest.approx(
        0.25
    )
    assert cfg.sites[0].properties.land_cover.bldgs.alb.value == pytest.approx(0.12)


# ---------------------------------------------------------------------------
# Four-step export & exit-gate contract
# ---------------------------------------------------------------------------


def test_derived_invalid_value_is_caught_by_post_resolution_validation() -> None:
    """Out-of-bounds derived values cannot escape the engine or df_state exit gate."""
    cfg = _load_sample_config()
    bad_rel = _make_bldgs_alb_relation(derived_alb=1.5)

    with pytest.raises(ValueError):
        resolve_for_export(cfg, contract="engine", relations=[bad_rel])
    with pytest.raises(ValueError):
        resolve_for_export(cfg, contract="serialisation", relations=[bad_rel])
    assert cfg.sites[0].properties.land_cover.bldgs.alb.value == pytest.approx(0.12)


def test_blocking_conflict_raises_structured_rule_error_before_export() -> None:
    """ERROR-severity resolution conflicts block export via StructuredRuleError."""
    cfg = _load_sample_config()
    err_rel = _make_bldgs_alb_relation(derived_alb=0.25, conflict_severity="ERROR")

    with pytest.raises(StructuredRuleError) as exc_info:
        resolve_for_export(cfg, contract="engine", relations=[err_rel])
    assert len(exc_info.value.findings) == 1
    assert exc_info.value.findings[0].code == "validator.patch_conflict"
    assert exc_info.value.findings[0].path == "sites[0].properties.land_cover.bldgs.alb"


def test_warning_conflict_allows_export_and_preserves_derived_value() -> None:
    """WARNING-severity conflicts do not block export and keep derived values."""
    cfg = _load_sample_config()
    warn_rel = _make_bldgs_alb_relation(derived_alb=0.28, conflict_severity="WARNING")

    resolved, report = resolve_for_export(cfg, contract="engine", relations=[warn_rel])
    assert resolved.sites[0].properties.land_cover.bldgs.alb.value == pytest.approx(
        0.28
    )
    assert len(report.conflicts) == 1
    assert report.conflicts[0].severity == "WARNING"
    assert cfg.sites[0].properties.land_cover.bldgs.alb.value == pytest.approx(0.12)


def test_grid_config_jsons_uses_resolved_sites_and_preserves_grid_mapping() -> None:
    """Per-site JSON export reads resolved.sites and keeps public/native grid IDs."""
    raw = _load_sample_dict()
    site0 = deepcopy(raw["sites"][0])
    site1 = deepcopy(raw["sites"][0])
    # Use a >i32 public grid ID so _native_grid_ids remaps it to native 1.
    site0["gridiv"] = 3_000_000_000
    site0["name"] = "SiteBig"
    site1["gridiv"] = 20
    site1["name"] = "Site20"
    raw["sites"] = [site0, site1]
    cfg = SUEWSConfig.from_dict(raw)
    rel = _make_bldgs_alb_relation(derived_alb=0.31)

    with patch(
        "supy.data_model.core.resolution.get_default_registry",
        return_value=RelationRegistry([rel]),
    ):
        grid_ids, grid_jsons = _grid_config_jsons(cfg)

    assert grid_ids == [3_000_000_000, 20]
    payload0 = json.loads(grid_jsons[0])
    payload1 = json.loads(grid_jsons[1])
    assert payload0["sites"][0]["properties"]["land_cover"]["bldgs"]["alb"][
        "value"
    ] == pytest.approx(0.31)
    assert payload1["sites"][0]["properties"]["land_cover"]["bldgs"]["alb"][
        "value"
    ] == pytest.approx(0.31)
    assert payload0["sites"][0]["gridiv"] == 1
    assert payload1["sites"][0]["gridiv"] == 20
    assert cfg.sites[0].properties.land_cover.bldgs.alb.value == pytest.approx(0.12)


def test_to_df_state_exports_resolved_values_without_mutating_self() -> None:
    """to_df_state exports derived values from the resolved copy."""
    cfg = _load_sample_config()
    rel = _make_bldgs_alb_relation(derived_alb=0.33)

    with patch(
        "supy.data_model.core.resolution.get_default_registry",
        return_value=RelationRegistry([rel]),
    ):
        df_state = cfg.to_df_state()

    assert df_state.loc[1, ("alb", "(1,)")] == pytest.approx(0.33)
    assert cfg.sites[0].properties.land_cover.bldgs.alb.value == pytest.approx(0.12)


def test_from_df_state_treated_as_already_resolved() -> None:
    """Configurations reconstructed via from_df_state skip relations."""
    cfg = _load_sample_config()
    df_state = cfg.to_df_state()
    rebuilt = SUEWSConfig.from_df_state(df_state)
    assert exit_gate.admission(rebuilt) == exit_gate.ADMISSION_LEGACY_DF_STATE

    called = False

    def fail_if_called(_ctx: ResolutionContext) -> RelationOutcome:
        nonlocal called
        called = True
        return RelationOutcome()

    rel = ParameterRelation(
        relation_id="should_not_run",
        rule_id="should_not_run",
        description="Must be skipped for legacy df_state.",
        reads=(),
        writes=(),
        depends_on=(),
        apply=fail_if_called,
    )
    _, report = rebuilt.resolve_parameters(relations=[rel])
    assert report.status == "already_resolved"
    assert report.already_resolved is True
    assert report.applied_relations == ()
    assert called is False


def test_unchecked_config_is_skipped_with_explicit_reason() -> None:
    """Unchecked configurations report status='skipped' with reason='unchecked'."""
    raw = _load_sample_dict()
    cfg = SUEWSConfig.from_dict(raw, use_conditional_validation=False)
    assert exit_gate.admission(cfg) == exit_gate.ADMISSION_UNCHECKED

    _, report = cfg.resolve_parameters()
    assert report.status == "skipped"
    assert report.skipped_reason == "unchecked"
    assert report.already_resolved is False


def test_mismatched_provenance_admission_is_refused() -> None:
    """Caller-supplied provenance cannot spoof or downgrade config admission."""
    cfg = _load_sample_config()
    rebuilt = SUEWSConfig.from_df_state(cfg.to_df_state())
    prov_validated = capture_provenance_from_model(cfg)
    prov_legacy = capture_provenance_from_model(rebuilt)
    assert prov_validated.admission == exit_gate.ADMISSION_VALIDATED
    assert prov_legacy.admission == exit_gate.ADMISSION_LEGACY_DF_STATE

    with pytest.raises(ValueError, match="does not match configuration admission"):
        cfg.resolve_parameters(provenance=prov_legacy)
    with pytest.raises(ValueError, match="does not match configuration admission"):
        resolve_for_export(cfg, contract="engine", provenance=prov_legacy)
    with pytest.raises(ValueError, match="does not match configuration admission"):
        rebuilt.resolve_parameters(provenance=prov_validated)


def test_to_yaml_preserves_authored_values_not_derived_values(tmp_path: Path) -> None:
    """to_yaml persists authored inputs and never writes back derived values."""
    cfg = _load_sample_config()
    rel = _make_bldgs_alb_relation(derived_alb=0.37)
    out_path = tmp_path / "authored.yml"

    with patch(
        "supy.data_model.core.resolution.get_default_registry",
        return_value=RelationRegistry([rel]),
    ):
        cfg.to_yaml(out_path)

    written = yaml.safe_load(out_path.read_text(encoding="utf-8"))
    assert written["sites"][0]["properties"]["land_cover"]["bldgs"]["alb"][
        "value"
    ] == pytest.approx(0.12)


# ---------------------------------------------------------------------------
# SUEWSSimulation.update_config provenance preservation
# ---------------------------------------------------------------------------


def test_update_config_preserves_nested_and_facet_list_mutations() -> None:
    """Unrelated dict patches preserve in-place nested and facet-list edits."""
    raw = _load_sample_dict()
    # Omit vertical_layers so it is default-built (unset on SiteProperties),
    # then mutate roofs[1].state_limit in place before an unrelated patch.
    raw["sites"][0]["properties"].pop("vertical_layers", None)
    cfg = SUEWSConfig.from_dict(raw)
    assert "vertical_layers" not in cfg.sites[0].properties.model_fields_set

    cfg.sites[0].properties.land_cover.bldgs.alb = RefValue(0.24)
    cfg.sites[0].properties.vertical_layers.roofs[1].state_limit = RefValue(0.30)

    sim = SUEWSSimulation(cfg)
    sim.update_config({"sites": {0: {"properties": {"lat": 52.0}}}})

    updated = sim.config
    assert updated.sites[0].properties.lat.value == pytest.approx(52.0)
    assert updated.sites[0].properties.land_cover.bldgs.alb.value == pytest.approx(
        0.24
    )
    assert (
        updated.sites[0].properties.vertical_layers.roofs[1].state_limit.value
        == pytest.approx(0.30)
    )
    prov = capture_provenance_from_model(updated)
    assert prov.is_user_set("sites[0].properties.land_cover.bldgs.alb")
    assert prov.is_user_set(
        "sites[0].properties.vertical_layers.roofs[1].state_limit"
    )
    assert not prov.is_user_set(
        "sites[0].properties.vertical_layers.roofs[0].state_limit"
    )
    assert not prov.is_user_set(
        "sites[0].properties.vertical_layers.roofs[2].state_limit"
    )


def test_update_config_does_not_promote_factory_defaults_or_metadata_edits() -> None:
    """Unrelated update_config preserves omitted WaterDistribution and HourlyProfile."""
    raw = _load_sample_dict()
    raw["sites"][0]["properties"]["land_cover"]["bldgs"].pop("waterdist", None)
    raw["sites"][0]["properties"]["anthropogenic_emissions"]["co2"].pop(
        "profile_traffic_24hr", None
    )
    cfg = SUEWSConfig.from_dict(raw)
    cfg.sites[0].properties.land_cover.bldgs.waterdist.to_runoff.ref = Reference(
        desc="metadata only"
    )
    cfg.sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr.working_day[
        "12"
    ] = 0.25

    sim = SUEWSSimulation(cfg)
    sim.update_config({"sites": {0: {"properties": {"lat": 52.0}}}})

    updated = sim.config
    assert updated.sites[0].properties.lat.value == pytest.approx(52.0)
    assert (
        updated.sites[0].properties.land_cover.bldgs.waterdist.to_runoff.ref.desc
        == "metadata only"
    )
    assert (
        updated.sites[0]
        .properties.anthropogenic_emissions.co2.profile_traffic_24hr.working_day["12"]
        == pytest.approx(0.25)
    )

    prov = capture_provenance_from_model(updated)
    waterdist_prefix = "sites[0].properties.land_cover.bldgs.waterdist."
    profile_prefix = (
        "sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr."
    )
    assert not any(p.startswith(waterdist_prefix) for p in prov.user_set_paths)
    assert prov.is_metadata_only(f"{waterdist_prefix}to_runoff")
    profile_user_paths = {p for p in prov.user_set_paths if p.startswith(profile_prefix)}
    assert profile_user_paths == {f"{profile_prefix}working_day.12"}


# ---------------------------------------------------------------------------
# Validator integration across all routes
# ---------------------------------------------------------------------------


def test_all_validator_input_routes_attach_resolution_report() -> None:
    """YAML path, dict, _prepared_entry and live model all attach reports."""
    engine = ValidationEngine()
    sample_yaml = trv_supy_module / "sample_data" / "sample_config.yml"
    with as_file(sample_yaml) as path_cfg:
        raw_dict = yaml.safe_load(path_cfg.read_text(encoding="utf-8"))
        cfg = SUEWSConfig.from_yaml(str(path_cfg))

        rep_file = engine.validate(path_cfg, forcing="off", science_fixes="off")
        rep_dict = engine.validate(raw_dict, forcing="off", science_fixes="off")
        rep_model = engine.validate(cfg, forcing="off", science_fixes="off")

        prepared = _prepare_validation_entry(raw_dict, raw_dict, None, first_phase="A")
        rep_prepared, _ = engine._validate_in_memory(
            raw_dict,
            mode_norm="public",
            forcing_norm="off",
            fixes_norm="off",
            continue_on_error=True,
            _prepared_entry=prepared,
        )

    expected_physics = {
        p
        for p in rep_model.resolution_report.user_set_paths
        if p.startswith("model.physics.")
    }
    expected_props = {
        p
        for p in rep_model.resolution_report.user_set_paths
        if p.startswith("sites[0].properties.")
    }
    expected_defaults = rep_model.resolution_report.provenance.authored_default_paths

    for rep in (rep_file, rep_dict, rep_model, rep_prepared):
        assert rep.resolution_report is not None
        assert rep.resolution_report.status == "resolved"
        assert rep.resolution_report.derived == ()
        assert rep.resolution_report.conflicts == ()
        assert "sites[0].properties.land_cover.bldgs.alb" in (
            rep.resolution_report.user_set_paths
        )
        assert {
            p
            for p in rep.resolution_report.user_set_paths
            if p.startswith("model.physics.")
        } == expected_physics
        assert {
            p
            for p in rep.resolution_report.user_set_paths
            if p.startswith("sites[0].properties.")
        } == expected_props
        assert rep.resolution_report.provenance is not None
        assert (
            rep.resolution_report.provenance.authored_default_paths == expected_defaults
        )
        assert rep.resolution_report.provenance.leaf_state("model.control.tstep") == (
            "authored_default"
        )
        assert not any(
            f.get("category") == "PARAMETER_RESOLUTION"
            for f in rep.to_dict()["findings"]
        )


def test_simulation_check_readiness_preserves_resolution_report() -> None:
    """SUEWSSimulation.check_readiness forwards resolution_report for live configs."""
    cfg = _load_sample_config()
    rep_valid = SUEWSSimulation(cfg).check_readiness(mode="public")
    assert rep_valid.resolution_report is not None
    assert rep_valid.resolution_report.status == "resolved"
    assert rep_valid.resolution_report.provenance is not None
    assert rep_valid.resolution_report.provenance.leaf_state("model.control.tstep") == (
        "authored_default"
    )

    rebuilt = SUEWSConfig.from_df_state(cfg.to_df_state())
    rep_legacy = SUEWSSimulation(rebuilt).check_readiness(mode="dev")
    assert rep_legacy.resolution_report is not None
    assert rep_legacy.resolution_report.status == "already_resolved"
    assert rep_legacy.resolution_report.already_resolved is True


def test_conflicts_route_into_findings_eval_records_and_staged_report(
    tmp_path: Path,
) -> None:
    """Conflicts appear in findings and rule_evaluations and survive write_outputs."""
    raw = _load_sample_dict()
    cfg_file = tmp_path / "staged_sample.yml"
    cfg_file.write_text(yaml.safe_dump(raw, sort_keys=False), encoding="utf-8")
    rel = _make_bldgs_alb_relation(derived_alb=0.29, conflict_severity="WARNING")

    report = ValidationEngine().validate(
        cfg_file,
        forcing="off",
        science_fixes="off",
        write_outputs=True,
        _relations=[rel],
    )

    assert report.resolution_report is not None
    assert report.resolution_report.status == "resolved"
    assert len(report.resolution_report.derived) == 1
    assert len(report.resolution_report.conflicts) == 1

    matching = [
        f
        for f in report.to_dict()["findings"]
        if f["rule_id"] == "test_bldgs_alb_conflict"
    ]
    assert len(matching) == 1
    assert matching[0]["code"] == "validator.patch_conflict"
    assert matching[0]["yaml_path"] == "sites[0].properties.land_cover.bldgs.alb"
    assert matching[0]["severity"] == "WARNING"
    assert matching[0]["category"] == "PARAMETER_RESOLUTION"

    eval_hits = [
        rec
        for rec in report.rule_evaluations
        if rec["rule_id"] == "test_bldgs_alb_conflict"
    ]
    assert len(eval_hits) == 1
    assert eval_hits[0]["status"] == "completed"
    assert eval_hits[0]["blocks"] is False
    assert eval_hits[0]["issue_count"] == 1


def test_build_failure_reports_unavailable_never_resolved() -> None:
    """Unbuildable configurations record status='unavailable', never empty 'resolved'."""
    bad_doc = {
        "name": "broken",
        "sites": [{"name": "S", "gridiv": "not-an-int", "properties": {}}],
    }
    report = ValidationEngine().validate(bad_doc, forcing="off", science_fixes="off")
    assert report.resolution_report is not None
    assert report.resolution_report.status == "unavailable"
    assert report.resolution_report.error


def test_legacy_df_state_config_reports_already_resolved_in_validator() -> None:
    """Validator honours ADMISSION_LEGACY_DF_STATE when validating a rebuilt config."""
    cfg = _load_sample_config()
    rebuilt = SUEWSConfig.from_df_state(cfg.to_df_state())

    report = ValidationEngine().validate(
        rebuilt, forcing="off", science_fixes="off", _preserve_resolved_defaults=True
    )
    assert report.resolution_report is not None
    assert report.resolution_report.status == "already_resolved"
    assert report.resolution_report.already_resolved is True


def test_applied_fixes_are_kept_apart_from_what_the_user_set() -> None:
    """An applied fix is recorded as one, and nothing left out counts as set."""
    raw = _load_sample_dict()
    # A null soil store is filled by the fix of soilstore_initialisation.
    raw["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": None}
    raw["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": 150.0
    }
    # A wetness threshold that is left out takes its default, which the user did not set.
    raw["sites"][0]["properties"]["land_cover"]["bldgs"].pop(
        "wet_threshold", None
    )

    seen_applied: list[frozenset[str]] = []
    seen_user_set: list[bool] = []
    seen_effective_soilstore: list[float] = []

    def inspect_rel(ctx: ResolutionContext) -> RelationOutcome:
        seen_applied.append(ctx.applied_fix_paths)
        seen_user_set.append(
            ctx.is_user_set("sites[0].properties.land_cover.bldgs.wet_threshold")
        )
        soil_val = ctx.config.sites[0].initial_states.paved.soilstore
        seen_effective_soilstore.append(
            float(soil_val.value if isinstance(soil_val, RefValue) else soil_val)
        )
        return RelationOutcome()

    rel = ParameterRelation(
        relation_id="inspect_applied_fixes",
        rule_id="inspect_applied_fixes",
        description="Inspect applied fixes beside authored paths.",
        reads=(),
        writes=(),
        depends_on=(),
        apply=inspect_rel,
    )
    report = ValidationEngine().validate(
        raw, forcing="off", science_fixes="apply", _relations=[rel]
    )

    assert report.resolution_report is not None
    assert report.resolution_report.status == "resolved"
    assert seen_user_set == [False]
    assert seen_effective_soilstore == [pytest.approx(75.0)]
    applied_issues = [i for i in report.issues if i.applied_fix]
    assert applied_issues, "Expected an applied fix of soilstore_initialisation"
    assert "sites[0].initial_states.paved.soilstore" in seen_applied[0]
    assert report.resolution_report.provenance is not None
    assert report.resolution_report.provenance.applied_fix_paths == seen_applied[0]
    assert not report.resolution_report.provenance.is_user_set(
        "sites[0].properties.land_cover.bldgs.wet_threshold"
    )


def test_each_value_cleared_with_its_block_counts_as_an_applied_fix() -> None:
    """A block that is switched off records every value it loses, not the block."""
    raw = _load_sample_dict()
    co2 = "sites[0].properties.anthropogenic_emissions.co2"
    raw["sites"][0]["properties"]["anthropogenic_emissions"]["co2"] = {
        "emission_co2_point_source": {"value": 1.5, "ref": {"desc": "a survey"}},
        "emission_factor_co2_vehicle": {"working_day": 0.2, "holiday": 0.3},
        "fraction_fossil_fuel_heating": None,
    }

    report = ValidationEngine().validate(raw, forcing="off", science_fixes="apply")

    assert report.resolution_report is not None
    assert report.resolution_report.provenance is not None
    applied = report.resolution_report.provenance.applied_fix_paths
    assert {path for path in applied if path.startswith(co2)} == {
        f"{co2}.emission_co2_point_source",
        f"{co2}.emission_factor_co2_vehicle.working_day",
        f"{co2}.emission_factor_co2_vehicle.holiday",
    }


def test_a_fix_towards_or_away_from_the_default_keeps_authored_default() -> None:
    """A fix towards a schema default does not forge authored_default."""
    from supy.data_model.core.state import SurfaceInitialState  # ruff: ignore[import-outside-top-level]

    raw_def = SurfaceInitialState().soilstore
    default_soilstore = float(
        raw_def.value if isinstance(raw_def, RefValue) else raw_def
    )
    target_path = "sites[0].initial_states.paved.soilstore"

    # Case 1: User authored above capacity; the fix clamps towards schema default.
    raw_towards = _load_sample_dict()
    raw_towards["sites"][0]["properties"]["land_cover"]["paved"][
        "soil_store_capacity"
    ] = {"value": default_soilstore}
    raw_towards["sites"][0]["initial_states"]["paved"]["soilstore"] = {
        "value": default_soilstore + 50.0
    }
    rep_towards = ValidationEngine().validate(
        raw_towards, forcing="off", science_fixes="apply"
    )
    assert rep_towards.resolution_report is not None
    prov_towards = rep_towards.resolution_report.provenance
    assert prov_towards is not None
    assert prov_towards.is_applied_fix(target_path)
    assert prov_towards.is_user_set(target_path)
    assert not prov_towards.is_authored_default(target_path)

    # Case 2: User authored the exact schema default; the fix clamps it away.
    raw_away = _load_sample_dict()
    raw_away["sites"][0]["properties"]["land_cover"]["paved"][
        "soil_store_capacity"
    ] = {"value": max(default_soilstore - 50.0, 10.0)}
    raw_away["sites"][0]["initial_states"]["paved"]["soilstore"] = {
        "value": default_soilstore
    }
    rep_away = ValidationEngine().validate(
        raw_away, forcing="off", science_fixes="apply"
    )
    assert rep_away.resolution_report is not None
    prov_away = rep_away.resolution_report.provenance
    assert prov_away is not None
    assert prov_away.is_applied_fix(target_path)
    assert prov_away.is_user_set(target_path)
    assert prov_away.is_authored_default(target_path)


def test_runtime_effective_bounds_do_not_forge_authorship_or_cache_collisions() -> None:
    """Effective runtime dates stay distinct from omitted and null authored bounds."""
    clear_simulation_validation_cache()
    raw_explicit = _load_sample_dict()
    raw_explicit["model"]["control"]["start_time"] = "2012-01-01"
    raw_explicit["model"]["control"]["end_time"] = "2012-01-02"

    raw_omitted = deepcopy(raw_explicit)
    raw_omitted["model"]["control"].pop("start_time", None)
    raw_omitted["model"]["control"].pop("end_time", None)

    raw_null = deepcopy(raw_explicit)
    raw_null["model"]["control"]["start_time"] = None
    raw_null["model"]["control"]["end_time"] = None

    cfg_explicit = SUEWSConfig.from_dict(raw_explicit)
    cfg_omitted = SUEWSConfig.from_dict(raw_omitted)
    cfg_null = SUEWSConfig.from_dict(raw_null)

    rep_omitted = SUEWSSimulation(cfg_omitted).check_readiness(
        start_date="2012-01-01", end_date="2012-01-02", mode="dev"
    )
    rep_null = SUEWSSimulation(cfg_null).check_readiness(
        start_date="2012-01-01", end_date="2012-01-02", mode="dev"
    )
    rep_explicit = SUEWSSimulation(cfg_explicit).check_readiness(
        start_date="2012-01-01", end_date="2012-01-02", mode="dev"
    )

    assert rep_omitted.resolution_report is not None
    assert rep_omitted.resolution_report.provenance is not None
    assert (
        rep_omitted.resolution_report.provenance.leaf_state("model.control.start_time")
        == "omitted"
    )
    assert rep_null.resolution_report is not None
    assert rep_null.resolution_report.provenance is not None
    assert (
        rep_null.resolution_report.provenance.leaf_state("model.control.start_time")
        == "explicit_null"
    )
    assert rep_explicit.resolution_report is not None
    assert rep_explicit.resolution_report.provenance is not None
    assert (
        rep_explicit.resolution_report.provenance.leaf_state("model.control.start_time")
        == "user_set"
    )

    # Catalogue cache must keep omitted, null, and explicit bounds separate even
    # when all three share the same effective runtime window.
    call_count = 0
    orig_validate = ValidationEngine.validate

    def counting_validate(self, *args, **kwargs):
        nonlocal call_count
        call_count += 1
        return orig_validate(self, *args, **kwargs)

    with patch.object(ValidationEngine, "validate", counting_validate):
        for cfg in (cfg_omitted, cfg_null, cfg_explicit):
            validate_simulation_config_catalogue(
                cfg,
                mode="dev",
                effective_start_time="2012-01-01",
                effective_end_time="2012-01-02",
            )
        assert call_count == 3
        # Re-checking each config hits its own cache entry.
        for cfg in (cfg_omitted, cfg_null, cfg_explicit):
            validate_simulation_config_catalogue(
                cfg,
                mode="dev",
                effective_start_time="2012-01-01",
                effective_end_time="2012-01-02",
            )
        assert call_count == 3


def test_catalogue_cache_key_distinguishes_admission_defaults_and_registry() -> None:
    """Catalogue cache separates admissions, explicit defaults, bounds, and registry."""
    clear_simulation_validation_cache()
    raw_explicit = _load_sample_dict()
    raw_omitted = deepcopy(raw_explicit)
    # Remove model.control.tstep (300 == schema default, no ref metadata) so
    # both configs have identical effective values and metadata, differing only
    # in model_fields_set.
    raw_omitted["model"]["control"].pop("tstep", None)

    cfg_explicit = SUEWSConfig.from_dict(raw_explicit)
    cfg_omitted = SUEWSConfig.from_dict(raw_omitted)
    public_explicit = {
        k: v
        for k, v in cfg_explicit.model_dump(mode="json").items()
        if not k.startswith("_")
    }
    public_omitted = {
        k: v
        for k, v in cfg_omitted.model_dump(mode="json").items()
        if not k.startswith("_")
    }
    assert public_explicit == public_omitted
    assert "tstep" in cfg_explicit.model.control.model_fields_set
    assert "tstep" not in cfg_omitted.model.control.model_fields_set
    rebuilt = SUEWSConfig.from_df_state(cfg_explicit.to_df_state())

    call_count = 0
    orig_validate = ValidationEngine.validate

    def counting_validate(self, *args, **kwargs):
        nonlocal call_count
        call_count += 1
        return orig_validate(self, *args, **kwargs)

    with patch.object(ValidationEngine, "validate", counting_validate):
        validate_simulation_config_catalogue(cfg_explicit, mode="dev")
        assert call_count == 1
        # Identical validated config -> cache hit.
        validate_simulation_config_catalogue(cfg_explicit, mode="dev")
        assert call_count == 1
        # Omitted default vs explicit default -> cache miss.
        validate_simulation_config_catalogue(cfg_omitted, mode="dev")
        assert call_count == 2
        # Different effective bounds -> cache miss.
        validate_simulation_config_catalogue(
            cfg_explicit,
            mode="dev",
            effective_start_time="2012-01-01",
            effective_end_time="2012-01-02",
        )
        assert call_count == 3
        # Legacy df_state admission (with explicit bounds so it is cacheable)
        # -> distinct cache entry.
        validate_simulation_config_catalogue(
            rebuilt,
            mode="dev",
            effective_start_time="2012-01-01",
            effective_end_time="2012-12-31",
        )
        assert call_count == 4
        # Same legacy df_state config with same bounds -> cache hit.
        validate_simulation_config_catalogue(
            rebuilt,
            mode="dev",
            effective_start_time="2012-01-01",
            effective_end_time="2012-12-31",
        )
        assert call_count == 4
        # Nested mutation -> cache miss.
        mutated = deepcopy(cfg_explicit)
        mutated.sites[0].properties.land_cover.bldgs.alb.value = 0.19
        validate_simulation_config_catalogue(mutated, mode="dev")
        assert call_count == 5
        # Registry signature change -> cache miss.
        with patch(
            "supy.data_model.core.resolution.get_default_registry",
            return_value=RelationRegistry([_noop_relation("cache_sig_probe")]),
        ):
            validate_simulation_config_catalogue(cfg_explicit, mode="dev")
            assert call_count == 6


def test_registry_rejects_wildcard_vs_concrete_write_collision() -> None:
    """Overlapping wildcard and indexed write footprints collide without depends_on."""
    r1 = _make_bldgs_alb_relation(
        relation_id="rel_wild",
        derived_alb=0.2,
    )
    r2 = ParameterRelation(
        relation_id="rel_idx",
        description="test indexed footprint collision",
        reads=("sites[0].properties.vertical_layers.roofs[0].alb",),
        writes=("sites[0].properties.land_cover.bldgs.alb",),
        depends_on=(),
        rule_id="test_idx_conflict",
        apply=r1.apply,
    )
    with pytest.raises(ValueError, match="write-write collision"):
        RelationRegistry([r1, r2], order=("rel_wild", "rel_idx"))


def test_assess_simulation_readiness_preserves_mapping_provenance() -> None:
    """Raw mapping input to assess_simulation_readiness keeps authored provenance."""
    from supy.data_model.validation.readiness import (  # ruff: ignore[import-outside-top-level]
        assess_simulation_readiness,
    )

    raw = _load_sample_dict()
    rep_dict = assess_simulation_readiness(deepcopy(raw))
    rep_model = assess_simulation_readiness(SUEWSConfig.from_dict(deepcopy(raw)))
    assert rep_dict.resolution_report is not None
    assert rep_model.resolution_report is not None
    assert rep_dict.resolution_report.user_set_paths
    assert (
        "sites[0].properties.lat" in rep_dict.resolution_report.user_set_paths
    )
    assert (
        rep_dict.resolution_report.user_set_paths
        == rep_model.resolution_report.user_set_paths
    )


def test_silent_invalid_relation_write_is_caught_by_export_and_validator() -> None:
    """A relation that mutates config and returns an empty outcome is still revalidated."""
    cfg = _load_sample_config()

    def _silent_bad(ctx: ResolutionContext) -> RelationOutcome:
        ctx.config.sites[0].properties.land_cover.bldgs.alb = RefValue(1.5)
        return RelationOutcome()

    rel = ParameterRelation(
        relation_id="rel_silent_bad",
        description="writes invalid albedo without reporting derived entry",
        reads=("sites.*.properties.vertical_layers.roofs[0].alb",),
        writes=("sites.*.properties.land_cover.bldgs.alb",),
        depends_on=(),
        rule_id="test_silent_bad",
        apply=_silent_bad,
    )
    with pytest.raises((StructuredRuleError, ValueError)):
        resolve_for_export(cfg, contract="engine", relations=[rel])

    report = ValidationEngine().validate(cfg, _relations=[rel])
    assert any(i.severity == "ERROR" for p in report.phases for i in p.issues)


def test_registry_rejects_parent_descendant_write_collision_and_allows_disjoint() -> None:
    """Parent/descendant footprint prefixes collide; disjoint siblings do not."""
    r1 = _make_bldgs_alb_relation(relation_id="rel_parent", derived_alb=0.2)
    parent_rel = ParameterRelation(
        relation_id="rel_parent",
        description="writes full height array",
        reads=("sites.*.properties.lat",),
        writes=("sites.*.properties.vertical_layers.height",),
        depends_on=(),
        rule_id="test_parent",
        apply=r1.apply,
    )
    child_rel = ParameterRelation(
        relation_id="rel_child",
        description="writes indexed height entry",
        reads=("sites.*.properties.lat",),
        writes=("sites[0].properties.vertical_layers.height[1]",),
        depends_on=(),
        rule_id="test_child",
        apply=r1.apply,
    )
    with pytest.raises(ValueError, match="write-write collision"):
        RelationRegistry([parent_rel, child_rel], order=("rel_parent", "rel_child"))

    ordered_child = ParameterRelation(
        relation_id="rel_child",
        description="writes indexed height entry after parent",
        reads=("sites.*.properties.lat",),
        writes=("sites[0].properties.vertical_layers.height[1]",),
        depends_on=("rel_parent",),
        rule_id="test_child",
        apply=r1.apply,
    )
    reg_ok = RelationRegistry(
        [parent_rel, ordered_child], order=("rel_parent", "rel_child")
    )
    assert len(reg_ok.ordered_relations) == 2

    sibling_rel = ParameterRelation(
        relation_id="rel_sibling",
        description="writes disjoint height index",
        reads=("sites.*.properties.lat",),
        writes=("sites[0].properties.vertical_layers.height[0]",),
        depends_on=(),
        rule_id="test_sibling",
        apply=r1.apply,
    )
    reg_sib = RelationRegistry(
        [sibling_rel, child_rel], order=("rel_sibling", "rel_child")
    )
    assert len(reg_sib.ordered_relations) == 2


def test_a_null_elsewhere_keeps_authored_default_of_a_repaired_value() -> None:
    """When another field blocks pre-fix model build, repaired sibling keeps authored_default."""
    from supy.data_model.core.state import SurfaceInitialState  # ruff: ignore[import-outside-top-level]

    raw_def = SurfaceInitialState().soilstore
    default_soilstore = float(
        raw_def.value if isinstance(raw_def, RefValue) else raw_def
    )

    raw = _load_sample_dict()
    raw["sites"][0]["initial_states"]["paved"]["soilstore"] = {"value": None}
    raw["sites"][0]["properties"]["land_cover"]["paved"]["soil_store_capacity"] = {
        "value": default_soilstore
    }
    raw["sites"][0]["properties"]["land_cover"]["bldgs"]["soil_store_capacity"] = {
        "value": max(default_soilstore - 50.0, 10.0)
    }
    raw["sites"][0]["initial_states"]["bldgs"]["soilstore"] = {
        "value": default_soilstore
    }

    with pytest.raises((ValueError, StructuredRuleError)):
        SUEWSConfig.from_dict(deepcopy(raw))

    report = ValidationEngine().validate(
        raw, forcing="off", science_fixes="apply"
    )
    assert report.resolution_report is not None
    assert report.resolution_report.status == "resolved"
    prov = report.resolution_report.provenance
    assert prov is not None
    bldgs_path = "sites[0].initial_states.bldgs.soilstore"
    assert prov.is_user_set(bldgs_path)
    assert prov.is_authored_default(bldgs_path)
    assert prov.is_applied_fix(bldgs_path)
