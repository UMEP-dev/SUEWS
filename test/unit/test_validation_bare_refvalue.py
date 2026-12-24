"""Regression tests for bare-scalar vs RefValue handling in validation/pipeline (gh#2297)."""

from __future__ import annotations

from copy import deepcopy
from importlib.resources import files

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
from supy.data_model.validation.pipeline.science_checks import (
    adjust_land_cover_fractions,
    adjust_model_option_rcmethod,
    adjust_model_option_setpointmethod,
    adjust_model_option_stebbsmethod,
    adjust_seasonal_parameters,
    adjust_surface_temperatures,
)
from supy.data_model.validation.catalogue import RulesRegistry
from supy.data_model.validation.catalogue.other_rules import (
    _check_surface_parameters,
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


@pytest.mark.parametrize(
    ("paved_sfr", "bldgs_sfr", "expected_paved"),
    [
        (0.59995, 0.4, 0.6),
        (0.60005, 0.4, 0.6),
    ],
    ids=["sum_below_1", "sum_above_1"],
)
def test_adjust_land_cover_fractions_bare_and_ref_preserved(
    paved_sfr, bldgs_sfr, expected_paved
):
    """adjust_land_cover_fractions handles bare floats and preserves RefValue ref metadata."""
    bare_yaml = {
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "land_cover": {
                        "paved": {"sfr": paved_sfr},
                        "bldgs": {"sfr": bldgs_sfr},
                        **_zero_other_surfaces("paved", "bldgs"),
                    }
                },
            }
        ]
    }
    updated_bare, adj_bare = adjust_land_cover_fractions(bare_yaml)
    paved_out = updated_bare["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]
    assert isinstance(paved_out, float)
    assert paved_out == pytest.approx(expected_paved)
    assert len(adj_bare) == 1
    assert adj_bare[0].parameter == "paved.sfr"

    ref_meta = {"desc": "survey", "ID": "LC-1"}
    ref_yaml = {
        "sites": [
            {
                "gridiv": {"value": 1},
                "properties": {
                    "land_cover": {
                        "paved": {"sfr": {"value": paved_sfr, "ref": dict(ref_meta)}},
                        "bldgs": {"sfr": bldgs_sfr},
                        **_zero_other_surfaces("paved", "bldgs"),
                    }
                },
            }
        ]
    }
    updated_ref, adj_ref = adjust_land_cover_fractions(ref_yaml)
    paved_ref_out = updated_ref["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]
    assert isinstance(paved_ref_out, dict)
    assert paved_ref_out["value"] == pytest.approx(expected_paved)
    assert paved_ref_out["ref"] == ref_meta
    assert len(adj_ref) == 1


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


def test_check_surface_parameters_handles_bare_and_ref_nulls():
    """``_check_surface_parameters`` catches bare and RefValue nulls."""
    props = {
        "sfr": 0.5,
        "alb": None,
        "emis": {"value": None},
        "thermal_layers": {"dz": [0.2, None], "k": {"value": [1.0, ""]}},
        "valid_bare": 0.15,
        "valid_ref": {"value": 0.95},
    }
    missing = set(_check_surface_parameters(props, "paved"))
    assert missing == {"alb", "emis", "thermal_layers.dz", "thermal_layers.k"}


def test_temperature_and_stebbs_updates_bare_and_ref(monkeypatch):
    """adjust_surface_temperatures supports bare values and RefValue mappings."""
    monkeypatch.setattr(
        "supy.data_model.validation.pipeline.science_checks.get_mean_monthly_air_temperature",
        lambda lat, lng, month: 14.0,
    )
    monkeypatch.setattr(
        "supy.data_model.validation.pipeline.science_checks.get_monthly_air_temperature_diffmax",
        lambda lat, lng: 8.5,
    )
    monkeypatch.setattr(
        "supy.data_model.validation.pipeline.science_checks.get_mean_annual_air_temperature",
        lambda lat, lng: 11.2,
    )

    yaml_data = {
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "lat": 51.5,
                    "lng": -0.1,
                    "stebbs": {
                        "temperature_air_outdoor_initial": 5.0,
                        "temperature_air_indoor_initial": {
                            "value": 5.0,
                            "ref": {"desc": "indoor"},
                        },
                    },
                    "temperature_air_month_mean_diffmax": 2.0,
                    "temperature_air_annual_mean": 4.0,
                },
                "initial_states": {
                    "paved": {"temperature": [5.0] * 5, "tsfc": 5.0, "tin": 5.0},
                    "bldgs": {
                        "temperature": {"value": [5.0] * 5, "ref": {"desc": "t"}},
                        "tsfc": {"value": 5.0, "ref": {"desc": "s"}},
                        "tin": {"value": 5.0, "ref": {"desc": "i"}},
                    },
                },
            }
        ]
    }
    updated, adjustments = adjust_surface_temperatures(yaml_data, "2020-07-01")
    stebbs_out = updated["sites"][0]["properties"]["stebbs"]
    assert stebbs_out["temperature_air_outdoor_initial"] == 14.0
    assert stebbs_out["temperature_air_indoor_initial"] == {
        "value": 14.0,
        "ref": {"desc": "indoor"},
    }
    props_out = updated["sites"][0]["properties"]
    assert props_out["temperature_air_month_mean_diffmax"] == 8.5
    assert props_out["temperature_air_annual_mean"] == 11.2
    states = updated["sites"][0]["initial_states"]
    assert states["paved"] == {"temperature": [14.0] * 5, "tsfc": 14.0, "tin": 14.0}
    assert states["bldgs"] == {
        "temperature": {"value": [14.0] * 5, "ref": {"desc": "t"}},
        "tsfc": {"value": 14.0, "ref": {"desc": "s"}},
        "tin": {"value": 14.0, "ref": {"desc": "i"}},
    }
    assert len(adjustments) == 6


def test_adjust_seasonal_parameters_bare_and_ref_preserved(monkeypatch):
    """adjust_seasonal_parameters handles bare sfr, lai_id, alb_id, DLS, and timezone."""

    class _FakeDLSCheck:
        def __init__(self, lat, lng, year):
            pass

        def compute_dst_transitions(self):
            return 88, 300, 0

    monkeypatch.setattr(
        "supy.data_model.validation.pipeline.science_checks.DLSCheck", _FakeDLSCheck
    )

    bare_yaml = {
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "lat": 51.5,
                    "lng": -0.1,
                    "timezone": 2,
                    "anthropogenic_emissions": {"startdls": 80, "enddls": 290},
                    "land_cover": {
                        "dectr": {
                            "sfr": 0.25,
                            "lai": {"lai_min": 1.0, "lai_max": 5.0},
                            "alb_min": 0.12,
                            "alb_max": 0.18,
                        },
                        "grass": {
                            "sfr": 0.20,
                            "alb_min": 0.18,
                            "alb_max": 0.24,
                        },
                        "evetr": {
                            "sfr": None,
                            "alb_min": 0.10,
                            "alb_max": 0.14,
                        },
                    },
                },
                "initial_states": {
                    "dectr": {"lai_id": 2.0, "alb_id": 0.12},
                    "grass": {"alb_id": 0.24},
                },
            }
        ]
    }
    updated_bare, _ = adjust_seasonal_parameters(bare_yaml, "2020-07-01", 2020)
    props_b = updated_bare["sites"][0]["properties"]
    init_b = updated_bare["sites"][0]["initial_states"]
    assert props_b["timezone"] == 0
    assert isinstance(props_b["timezone"], int)
    # Fully specified (startdls, enddls) pair is preserved (Stack 2 h).
    assert props_b["anthropogenic_emissions"]["startdls"] == 80
    assert props_b["anthropogenic_emissions"]["enddls"] == 290
    assert init_b["dectr"]["lai_id"] == 5.0
    assert init_b["dectr"]["alb_id"] == 0.18
    assert init_b["grass"]["alb_id"] == 0.18

    ref_yaml = {
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "lat": {"value": 51.5},
                    "lng": {"value": -0.1},
                    "timezone": {"value": 2, "ref": {"desc": "tz"}},
                    "anthropogenic_emissions": {
                        "startdls": {"value": 80, "ref": {"desc": "s"}},
                        "enddls": {"value": 290, "ref": {"desc": "e"}},
                    },
                    "land_cover": {
                        "dectr": {
                            "sfr": {"value": 0.25, "ref": {"desc": "sfr"}},
                            "lai": {"lai_min": 1.0, "lai_max": 5.0},
                            "alb_min": 0.12,
                            "alb_max": 0.18,
                        }
                    },
                },
                "initial_states": {
                    "dectr": {
                        "lai_id": {"value": 2.0, "ref": {"desc": "lai"}},
                        "alb_id": {"value": 0.12, "ref": {"desc": "alb"}},
                    }
                },
            }
        ]
    }
    updated_ref, _ = adjust_seasonal_parameters(ref_yaml, "2020-07-01", 2020)
    props_r = updated_ref["sites"][0]["properties"]
    init_r = updated_ref["sites"][0]["initial_states"]
    assert props_r["timezone"] == {"value": 0, "ref": {"desc": "tz"}}
    assert props_r["anthropogenic_emissions"]["startdls"] == {
        "value": 80,
        "ref": {"desc": "s"},
    }
    assert props_r["anthropogenic_emissions"]["enddls"] == {
        "value": 290,
        "ref": {"desc": "e"},
    }
    assert init_r["dectr"]["lai_id"] == {"value": 5.0, "ref": {"desc": "lai"}}
    assert init_r["dectr"]["alb_id"] == {"value": 0.18, "ref": {"desc": "alb"}}


def test_stebbs_and_building_archetype_option_adjustments_bare_and_ref():
    """rcmethod, setpointmethod, and stebbsmethod adjust bare scalars and preserve RefValue ref."""
    rc_yaml = {
        # STEBBS on: with it off the fractions stay nullified (see
        # test_rcmethod_keeps_fractions_nullified_when_stebbs_off).
        "model": {"physics": {"stebbs": {"enabled": True, "capacitance": 0}}},
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "building_archetype": {
                        "fraction_heat_capacity_roof_external": 0.3,
                        "fraction_heat_capacity_wall_external": {
                            "value": 0.7,
                            "ref": {"desc": "wall"},
                        },
                    }
                },
            }
        ],
    }
    rc_out, rc_adj = adjust_model_option_rcmethod(rc_yaml)
    ba_rc = rc_out["sites"][0]["properties"]["building_archetype"]
    assert ba_rc["fraction_heat_capacity_roof_external"] == 0.5
    assert ba_rc["fraction_heat_capacity_wall_external"] == {
        "value": 0.5,
        "ref": {"desc": "wall"},
    }
    assert len(rc_adj) == 2

    sp_yaml = {
        "model": {"physics": {"stebbs": {"enabled": True, "setpoint": 2}}},
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "building_archetype": {
                        "setpoint_temperature_heating_air": 20.0,
                        "setpoint_temperature_cooling_air": {
                            "value": 25.0,
                            "ref": {"desc": "cool"},
                        },
                    }
                },
            }
        ],
    }
    sp_out, sp_adj = adjust_model_option_setpointmethod(sp_yaml)
    ba_sp = sp_out["sites"][0]["properties"]["building_archetype"]
    assert ba_sp["setpoint_temperature_heating_air"] is None
    assert ba_sp["setpoint_temperature_cooling_air"] == {
        "value": None,
        "ref": {"desc": "cool"},
    }
    assert len(sp_adj) == 2

    wwr0_yaml = {
        "model": {"physics": {"stebbs": {"enabled": True}}},
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "stebbs": {
                        "convection_coefficient_window_internal": 3.0,
                        "convection_coefficient_window_external": {
                            "value": 10.0,
                            "ref": {"desc": "win"},
                        },
                    },
                    "building_archetype": {
                        "ratio_window_to_wall": 0.0,
                        "thickness_window": 0.02,
                        "emissivity_window_external": {
                            "value": 0.85,
                            "ref": {"desc": "ew"},
                        },
                    },
                },
            }
        ],
    }
    wwr0_out, wwr0_adj = adjust_model_option_stebbsmethod(wwr0_yaml)
    st0 = wwr0_out["sites"][0]["properties"]["stebbs"]
    ba0 = wwr0_out["sites"][0]["properties"]["building_archetype"]
    assert st0["convection_coefficient_window_internal"] is None
    assert st0["convection_coefficient_window_external"] == {
        "value": None,
        "ref": {"desc": "win"},
    }
    assert ba0["thickness_window"] is None
    assert ba0["emissivity_window_external"] == {"value": None, "ref": {"desc": "ew"}}
    assert len(wwr0_adj) == 4

    wwr1_yaml = {
        "model": {"physics": {"stebbs": {"enabled": True}}},
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "stebbs": {
                        "convection_coefficient_wall_external": 12.0,
                        "convection_coefficient_wall_internal": {
                            "value": 4.0,
                            "ref": {"desc": "wall"},
                        },
                    },
                    "building_archetype": {
                        "ratio_window_to_wall": 1.0,
                        "thickness_wall": 0.3,
                        "emissivity_wall_external": {
                            "value": 0.9,
                            "ref": {"desc": "ewall"},
                        },
                    },
                },
            }
        ],
    }
    wwr1_out, wwr1_adj = adjust_model_option_stebbsmethod(wwr1_yaml)
    st1 = wwr1_out["sites"][0]["properties"]["stebbs"]
    ba1 = wwr1_out["sites"][0]["properties"]["building_archetype"]
    assert st1["convection_coefficient_wall_external"] is None
    assert st1["convection_coefficient_wall_internal"] == {
        "value": None,
        "ref": {"desc": "wall"},
    }
    assert ba1["thickness_wall"] is None
    assert ba1["emissivity_wall_external"] == {"value": None, "ref": {"desc": "ewall"}}
    assert len(wwr1_adj) == 4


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

    results = registry.run_validation()

    crashed = [
        r for r in results if r.code == "validator.rule_failed" and r.rule_id == "boom"
    ]
    assert len(crashed) == 1
    assert crashed[0].status == "ERROR"
    assert "rule 'boom'" in crashed[0].message
    assert "KeyError" in crashed[0].message
    assert any(r.parameter == "land_cover_validation" for r in results)


def test_adjustment_pipeline_isolates_a_crashing_step(monkeypatch):
    """With an error sink a raising step is reported and rolled back; others run."""
    def _boom(yaml_data):
        yaml_data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = -1
        raise ValueError("broken step")

    _boom.__name__ = "adjust_land_cover_fractions"
    monkeypatch.setattr(phase_b, "adjust_land_cover_fractions", _boom)
    data = {
        "model": {"physics": {"stebbs": {"enabled": True, "capacitance": 0}}},
        "sites": [
            {
                "gridiv": 1,
                "properties": {
                    "land_cover": {"paved": {"sfr": 1.0}},
                    "building_archetype": {
                        "fraction_heat_capacity_roof_external": 0.2,
                        "fraction_heat_capacity_wall_external": 0.2,
                    },
                },
            }
        ],
    }

    with pytest.raises(ValueError, match="broken step"):
        phase_b.run_scientific_adjustment_pipeline(data, "2020-01-01", 2020)

    errors = []
    updated, adjustments = phase_b.run_scientific_adjustment_pipeline(
        data, "2020-01-01", 2020, errors=errors
    )

    assert [(e.code, e.rule_id) for e in errors] == [
        ("validator.rule_failed", "land_cover_fraction_fix")
    ]
    assert updated["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] == pytest.approx(1.0)
    assert {a.parameter for a in adjustments} >= {
        "building_archetype.fraction_heat_capacity_roof_external"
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
