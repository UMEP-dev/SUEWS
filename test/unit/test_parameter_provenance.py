"""Unit tests for leaf-level configuration authorship provenance (gh#2930)."""

from __future__ import annotations

from copy import deepcopy
from pathlib import Path

import pytest
import yaml

from supy._env import trv_supy_module  # ruff: ignore[import-private-name]
from supy.data_model.core import (
    HourlyProfile,
    Reference,
    RefValue,
    SUEWSConfig,
    UserProvenance,
    capture_provenance_from_document,
    capture_provenance_from_model,
    exit_gate,
    provenance,
)
from supy.data_model.core.profile import TenMinuteProfile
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


def _buckets(prov: UserProvenance) -> dict[str, frozenset[str]]:
    return {
        "user_set_paths": prov.user_set_paths,
        "explicit_null_paths": prov.explicit_null_paths,
        "authored_default_paths": prov.authored_default_paths,
        "container_paths": prov.container_paths,
        "metadata_only_paths": prov.metadata_only_paths,
    }


def _assert_full_parity(
    raw_doc: dict,
    tmp_path: Path | None = None,
    *,
    ignore_containers: frozenset[str] = frozenset(),
) -> tuple[SUEWSConfig, UserProvenance]:
    cfg = SUEWSConfig.from_dict(deepcopy(raw_doc))
    doc_prov = capture_provenance_from_document(deepcopy(raw_doc), model=cfg)
    model_prov = capture_provenance_from_model(cfg)

    def _norm(b: dict[str, frozenset[str]]) -> dict[str, frozenset[str]]:
        if not ignore_containers:
            return b
        out = dict(b)
        out["container_paths"] -= ignore_containers
        return out

    assert _norm(_buckets(model_prov)) == _norm(_buckets(doc_prov))
    if tmp_path is not None:
        yaml_file = tmp_path / "cfg.yml"
        yaml_file.write_text(yaml.safe_dump(raw_doc, sort_keys=False), encoding="utf-8")
        yaml_cfg = SUEWSConfig.from_yaml(str(yaml_file))
        yaml_prov = capture_provenance_from_model(yaml_cfg)
        assert _norm(_buckets(yaml_prov)) == _norm(_buckets(doc_prov))
    return cfg, doc_prov


def test_sample_config_full_set_parity(tmp_path: Path) -> None:
    """Packaged sample config matches across document, dict, proxy, and YAML routes."""
    raw = _load_sample_dict()
    _, prov = _assert_full_parity(raw, tmp_path)
    assert "schema_version" not in prov.user_set_paths
    assert "schema_version" not in prov.explicit_null_paths
    assert "schema_version" not in prov.authored_default_paths


def test_schema_version_excluded_across_all_construction_routes(tmp_path: Path) -> None:
    """Root schema_version is excluded for signed, unsigned, null, direct, and patched configs."""
    signed = _load_sample_dict()
    assert "schema_version" in signed
    _, p_signed = _assert_full_parity(signed, tmp_path)
    assert "schema_version" not in p_signed.user_set_paths

    unsigned = deepcopy(signed)
    unsigned.pop("schema_version")
    _, p_unsigned = _assert_full_parity(unsigned, tmp_path)
    assert _buckets(p_unsigned) == _buckets(p_signed)

    null_sig = deepcopy(signed)
    null_sig["schema_version"] = None
    _, p_null = _assert_full_parity(null_sig, tmp_path)
    assert _buckets(p_null) == _buckets(p_signed)

    direct = SUEWSConfig()
    p_direct = capture_provenance_from_model(direct)
    assert "schema_version" not in p_direct.user_set_paths

    sim = SUEWSSimulation(deepcopy(unsigned))
    sim.update_config({"sites": {0: {"properties": {"lat": 51.51}}}})
    assert sim.config is not None
    p_patched = capture_provenance_from_model(sim.config)
    assert "schema_version" not in p_patched.user_set_paths


def test_partial_waterdist_on_inactive_surface_not_explicit_null(tmp_path: Path) -> None:
    """Omitted slots in an authored partial WaterDistribution stay omitted, not null."""
    raw = _load_sample_dict()
    lc = raw["sites"][0]["properties"]["land_cover"]
    evetr_sfr = lc["evetr"]["sfr"]
    evetr_val = evetr_sfr["value"] if isinstance(evetr_sfr, dict) else evetr_sfr
    paved_sfr = lc["paved"]["sfr"]
    paved_val = paved_sfr["value"] if isinstance(paved_sfr, dict) else paved_sfr
    lc["evetr"]["sfr"] = {"value": 0.0}
    lc["paved"]["sfr"] = {"value": float(paved_val) + float(evetr_val)}
    lc["evetr"]["waterdist"] = {"to_paved": 0.6}

    _, prov = _assert_full_parity(raw, tmp_path)
    base = "sites[0].properties.land_cover.evetr.waterdist"
    assert f"{base}.to_paved" in prov.user_set_paths
    assert f"{base}.to_soilstore" not in prov.user_set_paths
    assert f"{base}.to_soilstore" not in prov.explicit_null_paths


def test_authored_waterdist_factory_value_uses_class_default_lineage(tmp_path: Path) -> None:
    """Explicitly authoring 0.4 on WaterDistribution.to_soilstore is not authored_default."""
    raw = _load_sample_dict()
    lc = raw["sites"][0]["properties"]["land_cover"]
    evetr_sfr = lc["evetr"]["sfr"]
    evetr_val = evetr_sfr["value"] if isinstance(evetr_sfr, dict) else evetr_sfr
    paved_sfr = lc["paved"]["sfr"]
    paved_val = paved_sfr["value"] if isinstance(paved_sfr, dict) else paved_sfr
    lc["evetr"]["sfr"] = {"value": 0.0}
    lc["paved"]["sfr"] = {"value": float(paved_val) + float(evetr_val)}
    lc["evetr"]["waterdist"] = {"to_soilstore": 0.4}

    _, prov = _assert_full_parity(raw, tmp_path)
    path = "sites[0].properties.land_cover.evetr.waterdist.to_soilstore"
    assert path in prov.user_set_paths
    assert path not in prov.authored_default_paths


@pytest.mark.parametrize(
    "zero_val", [0, 0.0, -0.0, "0", {"value": 0.0}, {"value": "0"}]
)
def test_inapplicable_waterdist_zero_is_omitted_on_both_routes(
    zero_val: object, tmp_path: Path
) -> None:
    """Normalisable zero on an inapplicable WaterDistribution slot is omitted on both routes."""
    raw = _load_sample_dict()
    lc = raw["sites"][0]["properties"]["land_cover"]
    lc["evetr"]["waterdist"] = {
        "to_paved": 0.1,
        "to_bldgs": 0.1,
        "to_dectr": 0.1,
        "to_grass": 0.1,
        "to_bsoil": 0.1,
        "to_water": 0.1,
        "to_soilstore": 0.4,
        "to_runoff": zero_val,
    }
    _, prov = _assert_full_parity(raw, tmp_path)
    path = "sites[0].properties.land_cover.evetr.waterdist.to_runoff"
    assert path not in prov.user_set_paths
    assert path not in prov.explicit_null_paths


def test_partial_inactive_hourly_profile_does_not_fabricate_holiday_hours(
    tmp_path: Path,
) -> None:
    """Relaxed inactive HourlyProfile loader preserves omitted holiday day."""
    raw = _load_sample_dict()
    raw["model"]["physics"]["emissions"] = "observed"
    anthro = raw["sites"][0]["properties"].setdefault("anthropogenic_emissions", {})
    co2 = anthro.setdefault("co2", {})
    wd = {str(h): (0.5 if h == 12 else 0.5 / 23.0) for h in range(1, 25)}
    co2["profile_traffic_24hr"] = {"working_day": wd}

    cfg, prov = _assert_full_parity(raw, tmp_path)
    prof = cfg.sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr
    assert prof is not None
    assert "working_day" in prof.model_fields_set
    assert "holiday" not in prof.model_fields_set
    assert "ref" not in prof.model_fields_set
    prefix = "sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr"
    assert not any(p.startswith(f"{prefix}.holiday.") for p in prov.user_set_paths)
    assert any(p.startswith(f"{prefix}.working_day.") for p in prov.user_set_paths)


def test_profile_empty_dict_uniform_authored_and_in_place_edit(tmp_path: Path) -> None:
    """Empty profile stays unset; uniform authored stays authored_default; in-place edits register."""
    empty_h = HourlyProfile()
    assert empty_h.model_fields_set == set()
    assert empty_h.model_dump(exclude_unset=True) == {}

    empty_t = TenMinuteProfile()
    assert empty_t.model_fields_set == set()
    assert empty_t.model_dump(exclude_unset=True) == {}

    raw_empty = _load_sample_dict()
    raw_empty["sites"][0]["properties"]["snow"]["snow_profile_24hr"] = {}
    cfg_empty, prov_empty = _assert_full_parity(raw_empty, tmp_path)
    prefix = "sites[0].properties.snow.snow_profile_24hr"
    assert prefix in prov_empty.container_paths
    assert not any(p.startswith(f"{prefix}.") for p in prov_empty.user_set_paths)

    cfg_empty.sites[0].properties.snow.snow_profile_24hr.working_day["1"] = 0.5
    prov_edited = capture_provenance_from_model(cfg_empty)
    assert f"{prefix}.working_day.1" in prov_edited.user_set_paths
    assert f"{prefix}.working_day.2" not in prov_edited.user_set_paths

    uniform = {str(h): 1.0 / 24.0 for h in range(1, 25)}
    raw_uniform = _load_sample_dict()
    raw_uniform["sites"][0]["properties"]["snow"]["snow_profile_24hr"] = {
        "working_day": dict(uniform),
        "holiday": dict(uniform),
    }
    _, prov_uniform = _assert_full_parity(raw_uniform, tmp_path)
    for day in ("working_day", "holiday"):
        for hour in range(1, 25):
            slot = f"{prefix}.{day}.{hour}"
            assert slot in prov_uniform.user_set_paths
            assert slot in prov_uniform.authored_default_paths


def test_update_config_wholesale_same_length_site_replacement_preserves_authorship() -> None:
    """Replacing sites or a facet list with a same-length list preserves authored defaults and nulls."""
    raw = _load_sample_dict()
    raw["sites"][0]["properties"]["land_cover"]["bldgs"].pop("wet_threshold", None)
    evetr_orig_wd = raw["sites"][0]["properties"]["land_cover"]["evetr"].get(
        "waterdist", {}
    )
    if isinstance(evetr_orig_wd, dict):
        evetr_orig_wd.pop("to_soilstore", None)
    raw["sites"][0]["properties"]["land_cover"]["evetr"]["sfr"] = {"value": 0.0}
    raw["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    raw["sites"][0]["properties"]["land_cover"]["bldgs"]["sfr"] = {"value": 0.1}
    for surf in ("dectr", "grass", "bsoil", "water"):
        raw["sites"][0]["properties"]["land_cover"][surf]["sfr"] = {"value": 0.0}
    sim = SUEWSSimulation(deepcopy(raw))

    new_site = deepcopy(raw["sites"][0])
    # 0.5 is the inherited SurfaceProperties.wet_threshold default, so this
    # strictly requires model_fields_set survival rather than value-diff fallback.
    new_site["properties"]["land_cover"]["bldgs"]["wet_threshold"] = {"value": 0.5}
    new_site["properties"]["land_cover"]["evetr"]["waterdist"] = {
        "to_paved": 0.6,
        "to_soilstore": None,
    }

    sim.update_config({"sites": [new_site]})
    assert sim.config is not None
    patched_prov = capture_provenance_from_model(sim.config)

    merged_doc = deepcopy(raw)
    merged_doc["sites"] = [new_site]
    fresh_cfg = SUEWSConfig.from_dict(merged_doc)
    fresh_prov = capture_provenance_from_model(fresh_cfg)
    assert _buckets(patched_prov) == _buckets(fresh_prov)
    assert (
        "sites[0].properties.land_cover.bldgs.wet_threshold"
        in patched_prov.user_set_paths
    )
    assert (
        "sites[0].properties.land_cover.bldgs.wet_threshold"
        in patched_prov.authored_default_paths
    )
    assert (
        "sites[0].properties.land_cover.evetr.waterdist.to_soilstore"
        in patched_prov.explicit_null_paths
    )
    # Ordinary nested facet-list same-length replacement preserves newly authored default.
    raw["sites"][0]["properties"]["vertical_layers"]["roofs"][0].pop(
        "roof_albedo_dir_mult_fact", None
    )
    sim_roof = SUEWSSimulation(deepcopy(raw))
    repl_roofs = deepcopy(raw["sites"][0]["properties"]["vertical_layers"]["roofs"])
    repl_roofs[0]["roof_albedo_dir_mult_fact"] = {"value": 1.0}
    sim_roof.update_config(
        {"sites": {0: {"properties": {"vertical_layers": {"roofs": repl_roofs}}}}}
    )
    assert sim_roof.config is not None
    roof_prov = capture_provenance_from_model(sim_roof.config)
    assert (
        "sites[0].properties.vertical_layers.roofs[0].roof_albedo_dir_mult_fact"
        in roof_prov.user_set_paths
    )
    assert (
        "sites[0].properties.vertical_layers.roofs[0].roof_albedo_dir_mult_fact"
        in roof_prov.authored_default_paths
    )


def test_update_config_does_not_promote_factory_defaults_or_metadata_edits() -> None:
    """Unrelated update_config and ref-only patches do not promote omitted factory defaults."""
    raw = _load_sample_dict()
    raw["sites"][0]["properties"]["land_cover"]["bldgs"].pop("wet_threshold", None)
    raw["sites"][0]["properties"]["land_cover"]["paved"].pop("waterdist", None)
    raw["sites"][0]["properties"]["land_cover"]["evetr"].pop("waterdist", None)
    raw["sites"][0]["properties"]["land_cover"]["evetr"]["sfr"] = {"value": 0.0}
    raw["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {"value": 0.9}
    raw["sites"][0]["properties"]["land_cover"]["bldgs"]["sfr"] = {"value": 0.1}
    for surf in ("dectr", "grass", "bsoil", "water"):
        raw["sites"][0]["properties"]["land_cover"][surf]["sfr"] = {"value": 0.0}
    raw["sites"][0]["properties"]["snow"].pop("snow_profile_24hr", None)
    sim = SUEWSSimulation(deepcopy(raw))
    assert sim.config is not None
    before = capture_provenance_from_model(sim.config)
    wd_prefix = "sites[0].properties.land_cover.paved.waterdist"
    ev_wd_prefix = "sites[0].properties.land_cover.evetr.waterdist"
    threshold_path = "sites[0].properties.land_cover.bldgs.wet_threshold"
    assert not any(p.startswith(wd_prefix) for p in before.user_set_paths)
    assert threshold_path not in before.user_set_paths

    sim.update_config({"sites": {0: {"properties": {"lat": 51.55}}}})
    after = capture_provenance_from_model(sim.config)
    assert not any(p.startswith(wd_prefix) for p in after.user_set_paths)
    assert "sites[0].properties.lat" in after.user_set_paths

    # Metadata-only patch on omitted RefValue (bare float dump) must not raise
    # AttributeError and must not promote the physical leaf to user_set.
    sim.update_config({
        "sites": {
            0: {
                "properties": {
                    "land_cover": {
                        "bldgs": {"wet_threshold": {"ref": {"desc": "note"}}},
                        "evetr": {
                            "waterdist": {
                                "to_soilstore": {"ref": {"desc": "wd note"}}
                            }
                        },
                    }
                }
            }
        }
    })
    after_ref = capture_provenance_from_model(sim.config)
    assert threshold_path not in after_ref.user_set_paths
    assert threshold_path in after_ref.metadata_only_paths
    assert f"{ev_wd_prefix}.to_soilstore" not in after_ref.user_set_paths
    assert f"{ev_wd_prefix}.to_soilstore" in after_ref.metadata_only_paths
    # Sibling factory fractions must remain intact and omitted (not None/explicit_null).
    ev_wd = sim.config.sites[0].properties.land_cover.evetr.waterdist
    assert ev_wd.to_paved is not None
    assert f"{ev_wd_prefix}.to_paved" not in after_ref.explicit_null_paths

    cfg = SUEWSConfig.from_dict(deepcopy(raw))
    cfg.sites[0].properties.lat = RefValue(value=52.0, ref=Reference(desc="test"))
    prov = capture_provenance_from_model(cfg)
    assert "sites[0].properties.lat" in prov.user_set_paths


def test_in_place_mutation_of_omitted_refvalue_is_detected() -> None:
    """In-place mutation of an unset factory RefValue.value is detected by value-diff fallback."""
    raw = _load_sample_dict()
    raw["sites"][0]["properties"]["land_cover"]["paved"].pop("waterdist", None)
    cfg = SUEWSConfig.from_dict(raw)
    assert "waterdist" not in cfg.sites[0].properties.land_cover.paved.model_fields_set
    cfg.sites[0].properties.land_cover.paved.waterdist.to_runoff.value = 0.55
    prov = capture_provenance_from_model(cfg)
    assert (
        "sites[0].properties.land_cover.paved.waterdist.to_runoff"
        in prov.user_set_paths
    )


def test_unchecked_config_preserves_nested_site_paths_and_skips_bookkeeping() -> None:
    """Unchecked construction records unchecked admission, nested site paths, and no bookkeeping."""
    raw = _load_sample_dict()
    raw.pop("schema_version", None)
    raw["sites"][0]["properties"]["lat"] = {"value": None}
    cfg = SUEWSConfig.from_dict(deepcopy(raw), use_conditional_validation=False)
    prov = capture_provenance_from_model(cfg)
    assert prov.admission == exit_gate.ADMISSION_UNCHECKED
    assert "schema_version" not in prov.user_set_paths
    assert not any(p.startswith("_") for p in prov.user_set_paths)
    assert "sites[0].properties.lat" in prov.user_set_paths
    assert "sites[0].properties.lat" in prov.explicit_null_paths
    assert "sites" in prov.container_paths
    # Readable physics selector is canonicalised on unchecked capture too.
    assert "model.physics.net_radiation" in prov.user_set_paths


def test_ref_only_inactive_profile_five_bucket_parity(tmp_path: Path) -> None:
    """A ref-only inactive HourlyProfile matches across document and model routes."""
    raw = _load_sample_dict()
    raw["model"]["physics"]["emissions"] = "observed"
    co2 = raw["sites"][0]["properties"].setdefault("anthropogenic_emissions", {}).setdefault(
        "co2", {}
    )
    co2["profile_traffic_24hr"] = {"ref": {"desc": "source only"}}
    _, prov = _assert_full_parity(raw, tmp_path)
    prefix = "sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr"
    assert prefix in prov.container_paths
    assert f"{prefix}.ref" in prov.metadata_only_paths
    assert not any(p.startswith(f"{prefix}.") for p in prov.user_set_paths)


def test_empty_and_null_model_sequences_five_bucket_parity(tmp_path: Path) -> None:
    """Empty facet records stay containers; null facet sequences stay explicit_null only."""
    raw_null = _load_sample_dict()
    raw_null["sites"][0]["properties"]["vertical_layers"]["roofs"] = None
    _, prov_null = _assert_full_parity(raw_null, tmp_path)
    roofs_path = "sites[0].properties.vertical_layers.roofs"
    assert roofs_path in prov_null.explicit_null_paths
    assert roofs_path not in prov_null.container_paths


def test_derived_vegetation_albedo_preserves_omission_and_explicit_null(
    tmp_path: Path,
) -> None:
    """Auto-derived alb_id does not fabricate authorship or erase explicit null."""
    raw_omitted = _load_sample_dict()
    raw_omitted["sites"][0]["initial_states"]["evetr"].pop("alb_id", None)
    _, prov_omitted = _assert_full_parity(raw_omitted, tmp_path)
    path = "sites[0].initial_states.evetr.alb_id"
    assert path not in prov_omitted.user_set_paths
    assert path not in prov_omitted.explicit_null_paths

    raw_null = _load_sample_dict()
    raw_null["sites"][0]["initial_states"]["evetr"]["alb_id"] = None
    _, prov_null = _assert_full_parity(raw_null, tmp_path)
    assert path in prov_null.user_set_paths
    assert path in prov_null.explicit_null_paths

    # Explicit assignment of the derived value itself invalidates the marker.
    cfg_om = SUEWSConfig.from_dict(deepcopy(raw_omitted))
    derived_val = cfg_om.sites[0].initial_states.evetr.alb_id
    cfg_om.sites[0].initial_states.evetr.alb_id = derived_val
    prov_reassigned = capture_provenance_from_model(cfg_om)
    assert path in prov_reassigned.user_set_paths

    # Partial update changing lai_id re-derives alb_id instead of freezing old value.
    raw_dectr = _load_sample_dict()
    raw_dectr["sites"][0]["initial_states"]["dectr"].pop("alb_id", None)
    sim = SUEWSSimulation(deepcopy(raw_dectr))
    sim.update_config({"sites": {0: {"initial_states": {"dectr": {"lai_id": 5.5}}}}})
    fresh_doc = deepcopy(raw_dectr)
    fresh_doc["sites"][0]["initial_states"]["dectr"]["lai_id"] = 5.5
    fresh = SUEWSConfig.from_dict(fresh_doc)
    assert sim.config is not None
    assert sim.config.sites[0].initial_states.dectr.alb_id == pytest.approx(
        fresh.sites[0].initial_states.dectr.alb_id
    )
    assert (
        "sites[0].initial_states.dectr.alb_id"
        not in capture_provenance_from_model(sim.config).user_set_paths
    )


def test_long_hdd_id_wrapped_null_profile_empty_seq_and_wide_int(
    tmp_path: Path,
) -> None:
    """Cover 14-item hdd_id, wrapped-null profile, empty list, and wide int."""
    raw = _load_sample_dict()
    raw["sites"][0]["initial_states"]["hdd_id"] = [1.0] * 14
    raw["sites"][0]["properties"]["vertical_layers"]["walls"] = []
    raw["sites"][0]["properties"]["building_archetype"]["profile_metabolism"] = {
        "value": None,
        "ref": {"desc": "pending"},
    }
    raw["sites"][0]["gridiv"] = 10**400
    _, prov = _assert_full_parity(raw, tmp_path)
    assert "sites[0].initial_states.hdd_id.hdd_daily" in prov.user_set_paths
    assert "sites[0].properties.vertical_layers.walls" in prov.container_paths
    assert "sites[0].properties.vertical_layers.walls" not in prov.user_set_paths
    assert "sites[0].gridiv" in prov.user_set_paths


def test_metadata_only_patch_on_derived_alb_id_does_not_freeze_value() -> None:
    """Metadata-only ref patch on omitted derived alb_id re-derives when lai_id changes."""
    raw = _load_sample_dict()
    raw["sites"][0]["initial_states"]["dectr"].pop("alb_id", None)
    sim = SUEWSSimulation(deepcopy(raw))
    sim.update_config({
        "sites": {
            0: {
                "initial_states": {
                    "dectr": {
                        "lai_id": 5.5,
                        "alb_id": {"ref": {"desc": "derived note"}},
                    }
                }
            }
        }
    })
    fresh_doc = deepcopy(raw)
    fresh_doc["sites"][0]["initial_states"]["dectr"]["lai_id"] = 5.5
    fresh = SUEWSConfig.from_dict(fresh_doc)
    assert sim.config is not None
    alb_obj = sim.config.sites[0].initial_states.dectr.alb_id
    alb_val = alb_obj.value if isinstance(alb_obj, RefValue) else alb_obj
    assert alb_val == pytest.approx(fresh.sites[0].initial_states.dectr.alb_id)
    assert isinstance(alb_obj, RefValue) and alb_obj.ref is not None
    assert alb_obj.ref.desc == "derived note"
    prov = capture_provenance_from_model(sim.config)
    path = "sites[0].initial_states.dectr.alb_id"
    assert path not in prov.user_set_paths
    assert path in prov.metadata_only_paths
    # In-place physical edit to the derived RefValue must survive an unrelated update.
    alb_obj.value = 0.15
    sim.update_config({"sites": {0: {"properties": {"lat": 51.6}}}})
    alb_after = sim.config.sites[0].initial_states.dectr.alb_id
    alb_after_val = alb_after.value if isinstance(alb_after, RefValue) else alb_after
    assert alb_after_val == pytest.approx(0.15)
    assert path in capture_provenance_from_model(sim.config).user_set_paths


def test_patching_single_omitted_waterdist_destination_keeps_siblings_omitted() -> None:
    """Patching one destination of omitted paved.waterdist does not promote siblings."""
    raw = _load_sample_dict()
    raw["sites"][0]["properties"]["land_cover"]["paved"].pop("waterdist", None)
    sim = SUEWSSimulation(deepcopy(raw))
    sim.update_config({
        "sites": {
            0: {
                "properties": {
                    "land_cover": {"paved": {"waterdist": {"to_runoff": 0.3}}}
                }
            }
        }
    })
    assert sim.config is not None
    prefix = "sites[0].properties.land_cover.paved.waterdist"
    prov = capture_provenance_from_model(sim.config)
    assert f"{prefix}.to_runoff" in prov.user_set_paths
    assert f"{prefix}.to_runoff" in prov.authored_default_paths
    for sib in ("to_bldgs", "to_dectr", "to_evetr", "to_grass", "to_bsoil", "to_water"):
        assert f"{prefix}.{sib}" not in prov.user_set_paths
    # Stays preserved after an unrelated update.
    sim.update_config({"sites": {0: {"properties": {"lat": 51.6}}}})
    prov2 = capture_provenance_from_model(sim.config)
    assert f"{prefix}.to_runoff" in prov2.user_set_paths
    assert f"{prefix}.to_bldgs" not in prov2.user_set_paths


def test_unchecked_capture_omits_default_root_fields_and_doc_only_normalises_containers() -> None:
    """Unchecked capture excludes omitted root defaults; doc-only capture normalises containers."""
    raw = _load_sample_dict()
    raw.pop("strict_initial_state_bounds", None)
    raw.pop("description", None)
    raw["model"]["physics"]["emissions"] = "observed"
    raw["sites"][0]["properties"]["vertical_layers"]["walls"] = []
    co2 = (
        raw["sites"][0]["properties"]
        .setdefault("anthropogenic_emissions", {})
        .setdefault("co2", {})
    )
    co2["profile_traffic_24hr"] = {"ref": {"desc": "source"}}

    cfg_un = SUEWSConfig.from_dict(deepcopy(raw), use_conditional_validation=False)
    prov_un = capture_provenance_from_model(cfg_un)
    assert "strict_initial_state_bounds" not in prov_un.user_set_paths
    assert "description" not in prov_un.user_set_paths

    # Document-only capture (no model= argument).
    prov_doc = capture_provenance_from_document(deepcopy(raw))
    walls_path = "sites[0].properties.vertical_layers.walls"
    prof_path = "sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr"
    assert walls_path in prov_doc.container_paths
    assert walls_path not in prov_doc.user_set_paths
    assert prof_path in prov_doc.container_paths
    assert f"{prof_path}.ref" in prov_doc.metadata_only_paths

    # Ref-only element inside a model sequence normalises to container + .ref metadata.
    raw_elem = deepcopy(raw)
    raw_elem["sites"][0]["properties"]["vertical_layers"]["walls"] = [
        {"ref": {"desc": "wall note"}}
    ]
    prov_elem = capture_provenance_from_document(raw_elem)
    wall0 = f"{walls_path}[0]"
    assert wall0 in prov_elem.container_paths
    assert f"{wall0}.ref" in prov_elem.metadata_only_paths
    assert wall0 not in prov_elem.metadata_only_paths

    # Explicit-null alb_id carrying ref stays physical explicit-null, not metadata-only.
    raw_null = _load_sample_dict()
    raw_null["sites"][0]["initial_states"]["dectr"]["alb_id"] = {
        "value": None,
        "ref": {"desc": "null note"},
    }
    prov_null = capture_provenance_from_model(SUEWSConfig.from_dict(raw_null))
    alb_path = "sites[0].initial_states.dectr.alb_id"
    assert alb_path in prov_null.user_set_paths
    assert alb_path in prov_null.explicit_null_paths
    assert alb_path not in prov_null.metadata_only_paths


def test_in_place_clear_of_omitted_model_sequence_is_recorded() -> None:
    """Clearing an omitted default model sequence records the container as changed."""
    raw = _load_sample_dict()
    raw["sites"][0]["initial_states"].pop("walls", None)
    cfg = SUEWSConfig.from_dict(deepcopy(raw))
    walls_path = "sites[0].initial_states.walls"
    assert walls_path not in capture_provenance_from_model(cfg).container_paths
    cfg.sites[0].initial_states.walls.clear()
    prov = capture_provenance_from_model(cfg)
    assert walls_path in prov.container_paths
    assert walls_path not in prov.user_set_paths


def test_paths_share_the_lookup_of_their_common_steps(monkeypatch) -> None:
    """Two fields of one surface ask for the default of each parent once."""
    asked = []
    original = provenance._resolve_field_default

    def counting(node_cls, name, *args):
        asked.append(name)
        return original(node_cls, name, *args)

    monkeypatch.setattr(provenance, "_resolve_field_default", counting)
    lookup = provenance._PathLookup(SUEWSConfig.from_dict(_load_sample_dict()))
    cover = "sites[0].properties.land_cover"

    for field in ("sfr", "emis"):
        found, value, _ = lookup.find(f"{cover}.paved.{field}")
        assert found
        assert value is not None

    assert asked == ["sites", "properties", "land_cover", "paved", "sfr", "emis"]
    assert not lookup.find(f"{cover}.paved.absent")[0]
