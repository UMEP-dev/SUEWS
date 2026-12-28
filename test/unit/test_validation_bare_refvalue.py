"""Regression tests for bare-scalar vs RefValue handling in validation/pipeline (gh#2297)."""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files

from edited_sample import sample_with
import pytest
import yaml

from supy.data_model.validation.core.yaml_helpers import get_ref_or_bare
from supy.data_model.validation.engine import validate_config
from supy.data_model.validation.normalise import normalise_config
from supy.data_model.validation.pipeline import science_checks as phase_b
from supy.data_model.validation.pipeline.document import nullify_tree_in_place
from supy.data_model.validation.pipeline.structure_checks import (
    create_null_roof_wall_template,
    validate_nlayer_dimensions,
)
from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.catalogue.other_rules import (
    scan_surface,
    validate_land_cover_consistency,
)
from supy.data_model.validation.catalogue.rules_core import (
    ValidationContext,
)
from supy.data_model.validation.catalogue.stebbs_rules import (
    check_archetype_radiation_properties,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]


def test_get_ref_or_bare():
    """The shared helper reads both bare values and RefValue mappings cleanly."""
    assert get_ref_or_bare({"sfr": 0.4}, "sfr") == 0.4
    assert (
        get_ref_or_bare({"sfr": {"value": 0.4, "ref": {"desc": "GIS"}}}, "sfr") == 0.4
    )
    assert get_ref_or_bare({"sfr": {}}, "sfr", 0.0) == 0.0
    assert get_ref_or_bare({"sfr": {"ref": {"desc": "only"}}}, "sfr", 0.0) == 0.0
    assert get_ref_or_bare({"sfr": None}, "sfr", 0.0) is None
    assert get_ref_or_bare({"sfr": {"value": None}}, "sfr", 0.0) is None
    assert get_ref_or_bare({}, "sfr", 0.0) == 0.0
    assert get_ref_or_bare(None, "sfr", 0.0) == 0.0


def _zero_other_surfaces(*kept):
    """Zero the surfaces a fixture omits, which the model gives ``sfr = 1/7``."""
    surfaces = ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil", "water")
    return {name: {"sfr": 0.0} for name in surfaces if name not in kept}


def test_validate_land_cover_consistency_bare_and_ref():
    """validate_land_cover_consistency supports bare float and RefValue sfr entries."""
    ok_ctx = ValidationContext(
        yaml_data={
            "sites": [
                {
                    "gridiv": 1,
                    "properties": {
                        "land_cover": {
                            "paved": {"sfr": 0.6},
                            "bldgs": {"sfr": {"value": 0.4, "ref": {"desc": "GIS"}}},
                            **_zero_other_surfaces("paved", "bldgs"),
                        }
                    },
                }
            ]
        }
    )
    ok_results = validate_land_cover_consistency(ok_ctx)
    assert any(r.status == "PASS" for r in ok_results)
    assert not any(r.status == "ERROR" for r in ok_results)

    bad_ctx = ValidationContext(
        yaml_data={
            "sites": [
                {
                    "gridiv": 1,
                    "properties": {
                        "land_cover": {
                            "paved": {"sfr": 0.5},
                            "bldgs": {"sfr": 0.3},
                            **_zero_other_surfaces("paved", "bldgs"),
                        }
                    },
                }
            ]
        }
    )
    bad_results = validate_land_cover_consistency(bad_ctx)
    assert any(
        r.status == "ERROR" and r.parameter == "paved.sfr" and "0.8000" in r.message
        for r in bad_results
    )


def test_scan_surface_handles_bare_and_ref_nulls():
    """``scan_surface`` catches bare and RefValue nulls."""
    props = {
        "sfr": 0.5,
        "alb": None,
        "emis": {"value": None},
        "thermal_layers": {"dz": [0.2, None], "k": {"value": [1.0, ""]}},
        "valid_bare": 0.15,
        "valid_ref": {"value": 0.95},
    }
    missing, _, _ = scan_surface(props, "paved")
    assert set(missing) == {"alb", "emis", "thermal_layers.dz", "thermal_layers.k"}


_INCOMPLETE_K = [None, 1.1, 1.1, 1.1, 1.1]
_THERMAL_PATHS = ["thermal_layers.dz", "thermal_layers.k", "thermal_layers.rho_cp"]


@pytest.mark.parametrize(
    ("storage_heat", "surface", "k", "reported", "deferred"),
    [
        ("observed", "paved", _INCOMPLETE_K, ["thermal_layers.k"], []),
        ("ohm", "paved", _INCOMPLETE_K, ["thermal_layers.k"], []),
        ("ohm", "paved", None, [], []),
        ("ehc", "bldgs", _INCOMPLETE_K, _THERMAL_PATHS, []),
        ("dyohm", "bldgs", _INCOMPLETE_K, [], _THERMAL_PATHS),
        ("stebbs", "bldgs", _INCOMPLETE_K, [], []),
        ("stebbs", "paved", _INCOMPLETE_K, _THERMAL_PATHS, []),
        ("dyohm_building", "bldgs", _INCOMPLETE_K, [], _THERMAL_PATHS),
        ("dyohm_building", "paved", _INCOMPLETE_K, [], []),
        ("unknown", "bldgs", None, _THERMAL_PATHS, []),
    ],
)
def test_scan_surface_thermal_layer_routing(
    storage_heat, surface, k, reported, deferred
):
    """Preserve which check handles incomplete layers for each scheme and surface."""
    layers = {"dz": [None, 0.15, 0.01, 0.01, 0.01], "k": {"value": k}, "rho_cp": None}
    props = {"sfr": 1.0, "thermal_layers": layers}

    result = scan_surface(props, surface, physics={"storage_heat": storage_heat})

    assert result == (reported, deferred, [])


def test_stebbs_radiation_sum_handles_null_refvalue():
    """RefValue dicts with None payloads return None cleanly instead of raising TypeError."""
    result = check_archetype_radiation_properties(
        {
            "reflectivity_wall_external": {"value": None},
            "absorptivity_wall_external": {"value": 0.5},
            "transmissivity_wall_external": {"value": 0.5},
        },
        "wall",
    )
    assert result is None


def test_stebbs_radiation_sum_names_a_share_that_is_no_number():
    result = check_archetype_radiation_properties(
        {
            "reflectivity_wall_external": {"value": 0.2},
            "absorptivity_wall_external": float("nan"),
        },
        "wall",
    )
    assert result.code == "value.not_finite"
    assert result.message == (
        "Facet wall: reflectivity_wall_external = 0.2, absorptivity_wall_external = nan"
        " and transmissivity_wall_external = 0.0 (left out, so the default)"
        " must be numbers."
    )


# ---------------------------------------------------------------------------
# Follow-up: rules on frozen data, remaining RefValue/bare sites,
# canonical archetype names, crash isolation, multi-site Phase A, ordering.
# ---------------------------------------------------------------------------


def _run_rule(rule_id, yaml_data):
    """Run one registered Phase B rule on deep-frozen data, as the pipeline does."""
    context = ValidationContext(yaml_data=yaml_data)
    return RulesRegistry(context=context)[rule_id](context)


def _single_surface_site(surface_props, surface="paved"):
    return {
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "land_cover": {
                        **_zero_other_surfaces(surface),
                        surface: surface_props,
                    }
                },
            }
        ]
    }


@pytest.mark.parametrize(
    "dz",
    [[0.2, None], {"value": [0.2, None], "ref": {"desc": "layers"}}],
    ids=["bare_list", "refvalue_list"],
)
def test_land_cover_rule_flags_null_in_frozen_list(dz):
    """A null inside a list is found after ValidationContext turns lists into tuples."""
    data = _single_surface_site({"sfr": 1.0, "thermal_layers": {"dz": dz}})
    data["model"] = {"physics": {"storage_heat": 5}}  # EHC reads dz.

    results = _run_rule("land_cover", data)

    errors = [r for r in results if r.status == "ERROR"]
    assert [r.parameter for r in errors] == ["paved.thermal_layers.dz"]


@pytest.mark.parametrize(
    "bldgs_extra",
    [
        {"bldgh": 10.0},
        {"faibldg": {"ref": {"desc": "placeholder"}}},
        {"thermal_layers": {"dz": [0.1, 0.2]}},
    ],
    ids=["bare_scalar", "ref_only", "nested_mapping"],
)
def test_land_cover_rule_warns_zero_sfr_bare_and_ref_only_params(bldgs_extra):
    """Zero-fraction surfaces with bare, ref-only, or nested params emit a neutral warning without unsafe advice."""
    data = {
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "land_cover": {
                        "paved": {"sfr": 1.0},
                        "bldgs": {"sfr": 0.0, **bldgs_extra},
                        "grass": {"sfr": 0.0},
                    }
                },
            }
        ]
    }

    results = _run_rule("land_cover", data)

    warnings = [r for r in results if r.parameter == "land_cover.bldgs"]
    assert len(warnings) == 1
    assert warnings[0].status == "WARNING"
    assert warnings[0].suggested_value is None
    assert "surface fraction 0" in warnings[0].message
    assert "active schemes" in warnings[0].message
    assert "remove" not in warnings[0].message.lower()
    assert "> 0" not in warnings[0].message
    assert not any(r.parameter == "land_cover.grass" for r in results)


def test_physics_params_rule_flags_empty_frozen_mapping():
    """An empty physics mapping is caught although it is frozen to a MappingProxyType."""
    physics_rule = RulesRegistry.rules["physics_params"]
    base = {"model": {"physics": {"net_radiation": 3}}}
    empty = {"model": {"physics": {"net_radiation": {}}}}

    base_errors = {
        r.parameter
        for r in physics_rule(ValidationContext(yaml_data=base))
        if r.status == "ERROR"
    }
    empty_errors = {
        r.parameter
        for r in physics_rule(ValidationContext(yaml_data=empty))
        if r.status == "ERROR"
    }

    assert "model.physics.net_radiation" not in base_errors
    assert "model.physics.net_radiation" in empty_errors


def test_same_emissivity_rule_accepts_single_frozen_wall_mapping():
    """A single wall/roof mapping (not a list) is read after freezing."""
    data = {
        "model": {
            "physics": {
                "stebbs": {
                    "enabled": True,
                    "same_emissivity_wall": 0,
                    "same_emissivity_roof": 0,
                }
            }
        },
        "sites": [
            {
                "name": "s1",
                "properties": {
                    "vertical_layers": {
                        "walls": {"emis": 0.91},
                        "roofs": {"emis": {"value": 0.93}},
                    }
                },
            }
        ],
    }

    results = _run_rule("same_emissivity", data)

    messages = {r.parameter: r.message for r in results}
    assert "found values: [0.91]" in messages["same_emissivity_wall"]
    assert "found values: [0.93]" in messages["same_emissivity_roof"]


def _stebbs_on_archetype_yaml(archetype):
    # Normalised as the science check loads its input (current names only).
    return normalise_config(
        {
            "model": {
                "physics": {
                    "stebbs": {
                        "enabled": True,
                        "same_albedo_wall": 0,
                        "same_albedo_roof": 1,
                    }
                }
            },
            "sites": [
                {
                    "gridiv": 1,
                    "name": "s1",
                    "properties": {"building_archetype": archetype},
                }
            ],
        }
    ).data


@pytest.mark.parametrize(
    ("archetype", "expected"),
    [
        (
            # Bare and wrapped values mixed; 0.1 + 0.3 + 0.6 sums to 1 in floats.
            {
                "reflectivity_wall_external": 0.1,
                "absorptivity_wall_external": {"value": 0.3, "ref": {"desc": "a"}},
                "transmissivity_wall_external": 0.6,
            },
            "PASS",
        ),
        (
            {
                "reflectivity_wall_external": 0.2,
                "absorptivity_wall_external": 0.3,
                "transmissivity_wall_external": 0.4,
            },
            "ERROR",
        ),
        (
            {
                "reflectivity_wall_external": "high",
                "absorptivity_wall_external": 0.3,
                "transmissivity_wall_external": 0.4,
            },
            "ERROR",
        ),
    ],
    ids=["canonical_float_sum", "canonical_bad_sum", "non_numeric"],
)
def test_archetype_radiation_rule_reads_canonical_names(archetype, expected):
    """The facet radiation rule reads *_external names; 0.1 + 0.3 + 0.6 counts as 1."""
    data = _stebbs_on_archetype_yaml(archetype)

    results = _run_rule("archetype_properties", data)

    wall = [r for r in results if "reflectivity_wall_external" in r.parameter]
    assert [r.status for r in wall] == [expected]


def test_same_albedo_rule_reports_canonical_reflectivity():
    """same_albedo_wall == 0 reports the canonical archetype reflectivity value."""
    data = _stebbs_on_archetype_yaml({"reflectivity_wall_external": 0.35})

    results = _run_rule("same_albedo", data)

    assert len(results) == 1
    assert "reflectivity_wall_external (found value: 0.35)" in results[0].message


def test_rules_registry_isolates_a_crashing_rule(monkeypatch):
    """A rule that raises becomes one ERROR naming it; the other rules still run."""
    def _boom(context):
        raise KeyError("broken")

    monkeypatch.setitem(RulesRegistry.rules, "boom", _boom)
    data = _single_surface_site({"sfr": 1.0})
    registry = RulesRegistry(
        context=ValidationContext(yaml_data=data),
        rule_order=("boom", "land_cover"),
    )

    results, _ = registry.run_validation_with_records()

    crashed = [
        r for r in results if r.code == "validator.rule_failed" and r.rule_id == "boom"
    ]
    assert len(crashed) == 1
    assert crashed[0].status == "ERROR"
    assert "rule 'boom'" in crashed[0].message
    assert "KeyError" in crashed[0].message
    assert any(r.parameter == "land_cover_validation" for r in results)


@pytest.mark.parametrize("fixes", ["suggest", "apply"])
def test_adjustment_pipeline_isolates_a_crashing_step(fixes, monkeypatch):
    """A raising step is reported once. The others still propose, and nothing is applied."""
    def _boom(yaml_data, **_):
        raise ValueError("broken step")

    monkeypatch.setattr(phase_b, "plan_land_cover_fraction_patches", _boom)

    report = validate_config(sample_with({}), forcing="off", science_fixes=fixes)

    assert [(i.rule_id, i.code, i.verdict) for i in report.errors] == [
        ("land_cover_fraction_fix", "validator.rule_failed", "incomplete")
    ]
    assert "broken step" in report.errors[0].message
    assert report.applied_fixes == []
    if fixes == "suggest":
        assert {fix.rule_id for fix in report.suggestions} == {
            "initial_state_temperatures",
            "disabled_scheme_nullification",
            "seasonal_lai_albedo",
        }


def _stebbs_off_yaml():
    return {
        "model": {"physics": {"stebbs": {"enabled": False, "capacitance": 0}}},
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "lat": 51.5,
                    "lng": -0.1,
                    "land_cover": {"paved": {"sfr": 1.0}},
                    "stebbs": {
                        "temperature_air_outdoor_initial": 5.0,
                        "temperature_air_indoor_initial": {
                            "value": 5.0,
                            "ref": {"desc": "indoor"},
                        },
                    },
                    "temperature_air_annual_mean": 4.0,
                    "building_archetype": {
                        "fraction_heat_capacity_roof_external": 0.3,
                        "fraction_heat_capacity_wall_external": {
                            "value": 0.7,
                            "ref": {"desc": "wall"},
                        },
                        "absorptivity_wall_external": {"ref": {"desc": "ref only"}},
                    },
                },
            }
        ],
    }


def test_stebbs_off_temperatures_not_suggested_then_nullified(monkeypatch):
    """With STEBBS off its temperatures are left to the nullifier, not set from CRU."""
    monkeypatch.setattr(
        phase_b, "get_mean_monthly_air_temperature", lambda lat, lng, month: 14.0
    )
    monkeypatch.setattr(
        phase_b, "get_monthly_air_temperature_diffmax", lambda lat, lng: 8.5
    )
    monkeypatch.setattr(
        phase_b, "get_mean_annual_air_temperature", lambda lat, lng: 11.2
    )

    updated, adjustments = phase_b.run_scientific_adjustment_pipeline(
        _stebbs_off_yaml(), "2020-07-01", 2020
    )

    parameters = [a.parameter for a in adjustments]
    assert not [p for p in parameters if p.startswith("stebbs.")]
    stebbs = updated["sites"][0]["properties"]["stebbs"]
    assert stebbs["temperature_air_outdoor_initial"] is None
    assert stebbs["temperature_air_indoor_initial"] == {
        "value": None,
        "ref": {"desc": "indoor"},
    }


def test_rcmethod_keeps_fractions_nullified_when_stebbs_off():
    """capacitance == 0 must not restore archetype fractions nullified for STEBBS off."""
    updated, adjustments = phase_b.run_scientific_adjustment_pipeline(
        _stebbs_off_yaml(), "2020-01-01", 2020
    )

    archetype = updated["sites"][0]["properties"]["building_archetype"]
    assert archetype["fraction_heat_capacity_roof_external"] is None
    assert archetype["fraction_heat_capacity_wall_external"] == {
        "value": None,
        "ref": {"desc": "wall"},
    }
    # The ref-only placeholder keeps its metadata (no descent into "ref").
    assert archetype["absorptivity_wall_external"] == {"ref": {"desc": "ref only"}}
    assert not [a for a in adjustments if "capacitance == 0" in str(a.reason)]


def test_clearing_keeps_ref_only_metadata_and_reports_lists():
    """Clearing a block skips ref-only placeholders and reports the cleared lists."""
    block = {
        "co2_point_source": {"ref": {"desc": "placeholder", "DOI": "x"}},
        "ef_umolco2perj": {"value": [1.0, 2.0], "ref": {"desc": "ef"}},
        "enef_v_jkm": 3.0,
        "resp_b": {"value": None},
    }

    assert nullify_tree_in_place(block) == ["ef_umolco2perj", "enef_v_jkm"]

    assert block == {
        "co2_point_source": {"ref": {"desc": "placeholder", "DOI": "x"}},
        "ef_umolco2perj": {"value": [None, None], "ref": {"desc": "ef"}},
        "enef_v_jkm": None,
        "resp_b": {"value": None},
    }
    assert nullify_tree_in_place(block) == []


def test_null_roof_wall_template_keeps_bare_list_lengths():
    """Padding templates keep per-layer list lengths for bare and RefValue forms."""
    template = create_null_roof_wall_template(
        {
            "temperature": [15.0, 15.0, 15.0, 15.0, 15.0],
            "tsfc": 15.0,
            "alb": {"value": 0.2},
            "thermal_layers": {"dz": [0.2, 0.1, 0.1], "k": {"value": [1.0, 1.0, 1.0]}},
        }
    )

    assert template == {
        "temperature": [None] * 5,
        "tsfc": None,
        "alb": {"value": None},
        "thermal_layers": {"dz": [None] * 3, "k": {"value": [None] * 3}},
    }


def test_nlayer_dimensions_follow_each_site():
    """Detected nlayer is applied per site, not taken from the first site for all."""
    def _site(nlayer):
        return {
            "properties": {
                "vertical_layers": {
                    "nlayer": nlayer,
                    "height": [float(i) for i in range(nlayer + 1)],
                    "building_frac": [0.4] * nlayer,
                }
            }
        }

    user = {"sites": [_site(3), _site(2)]}

    _, per_site_errors = validate_nlayer_dimensions(deepcopy(user), 3, per_site=True)
    _, global_errors = validate_nlayer_dimensions(deepcopy(user), 3)

    assert per_site_errors == []
    assert {path for path, *_ in global_errors} == {
        "sites[1].properties.vertical_layers.height",
        "sites[1].properties.vertical_layers.building_frac",
    }


def test_file_run_reports_and_keeps_a_later_site_on_its_own_terms(tmp_path):
    """Through the validator's entry point, a second site is checked against its own layers."""
    sample = files("supy").joinpath("sample_data", "sample_config.yml")
    data = yaml.safe_load(sample.read_text(encoding="utf-8"))
    second = deepcopy(data["sites"][0])
    second["gridiv"] = 2
    second["name"] = "second"
    second["properties"]["conductance"].pop("g_max")
    second["properties"]["not_a_field"] = {"value": 1}
    # The second site has two layers, with arrays sized to match.
    layers = second["properties"]["vertical_layers"]
    layers["nlayer"] = {"value": 2}
    layers["height"]["value"] = layers["height"]["value"][:3]
    for name in ("veg_frac", "veg_scale", "veg_ext", "building_frac", "building_scale"):
        layers[name]["value"] = layers[name]["value"][:2]
    for name in ("roofs", "walls"):
        layers[name] = layers[name][:2]
        second["initial_states"][name] = second["initial_states"][name][:2]
    data["sites"].append(second)
    user_file = tmp_path / "user.yml"
    user_file.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    validate_config(str(user_file), forcing="off", write_outputs=True)

    updated = yaml.safe_load((tmp_path / "updated_user.yml").read_text(encoding="utf-8"))
    report = (tmp_path / "report_user.txt").read_text(encoding="utf-8")
    g_max = updated["sites"][0]["properties"]["conductance"]["g_max"]
    assert g_max["value"] == 3.5
    # Omitted optional fields are reported without injecting null placeholders.
    assert "g_max" not in updated["sites"][1]["properties"]["conductance"]
    assert "sites[1].properties.conductance.g_max" in report
    assert "sites[1].properties.not_a_field" in report
    assert "vertical_layers" not in report
    assert len(updated["sites"][1]["properties"]["vertical_layers"]["roofs"]) == 2
