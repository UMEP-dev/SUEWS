"""Physics-option input forms on ModelPhysics and the coercion helpers.

One file for the whole physics-option input surface:

* nested family-tag form (gh#972), e.g. ``net_radiation: {narp: {value: 3}}``
  -- integration tests on ``ModelPhysics`` plus YAML fixture round-trips
  (formerly ``test_nested_physics.py``);
* the ``physics_families`` registry and ``coerce_nested_to_flat``, including
  readable scheme names and enum parity
  (formerly ``test_physics_families.py``);
* the orthogonal form, e.g. ``{scheme: narp, ldown: air}`` via
  ``coerce_orthogonal_to_flat``
  (formerly ``test_physics_orthogonal.py``).
"""

from __future__ import annotations

from pathlib import Path
import re
import shutil

from pydantic import ValidationError
import pytest
import yaml

from supy.data_model.core.config import SUEWSConfig
import supy.data_model.core.physics_families as pf
from supy.data_model.core.physics_families import read_physics_key
from supy.data_model.core.model import (
    ModelPhysics,
    MomentumRoughnessMethod,
    NetRadiationMethod,
)
from supy.data_model.core.type import (
    RefValue,
    is_anthropogenic_emissions_active,
    resolve_roughness_mom_code,
    resolve_rsl_code,
)
from supy.data_model.validation.rules.typed_view import PhysicsView
from supy.data_model.core.physics_families import (
    MODEL_PHYSICS_ENUM_FIELDS,
    PHYSICS_ENUM_FIELDS,
    PHYSICS_FAMILIES,
    STEBBS_PHYSICS_ENUM_FIELDS,
    coerce_nested_to_flat,
    flatten_physics_in_config,
)
from supy.data_model.core.physics_orthogonal import coerce_orthogonal_to_flat
from supy.data_model.validation.catalogue import (
    RulesRegistry,
    ValidationContext,
)
from supy.data_model.validation.rules.hard_invariants import check_stebbs_qf_coupling

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID", "C-ROUNDTRIP")]


_FIXTURES = Path(__file__).parent.parent / "fixtures" / "nested_physics"


def _unwrap(v):
    return v.value if hasattr(v, "value") else v


# ===========================================================================
# Nested family-tag form (gh#972) -- formerly test_nested_physics.py
# ===========================================================================

class TestModelPhysicsNested:
    def test_flat_form_still_works(self):
        phys = ModelPhysics(net_radiation={"value": 3})
        assert NetRadiationMethod(int(_unwrap(phys.net_radiation))) is NetRadiationMethod.LDOWN_AIR

    def test_nested_spartacus_form_accepted(self):
        phys = ModelPhysics(net_radiation={"spartacus": {"value": 1001}})
        assert int(_unwrap(phys.net_radiation)) == 1001

    def test_nested_storage_heat_ehc(self):
        phys = ModelPhysics(storage_heat={"ehc": {"value": 5}})
        assert int(_unwrap(phys.storage_heat)) == 5

    def test_nested_emissions_simple(self):
        phys = ModelPhysics(emissions={"simple": {"value": 2}})
        assert int(_unwrap(phys.emissions)) == 2

    def test_wrong_family_rejected_at_validation(self):
        with pytest.raises(ValidationError) as exc:
            ModelPhysics(net_radiation={"narp": {"value": 1001}})
        assert "does not name one of its options" in str(exc.value)

    def test_non_integral_nested_code_rejected(self):
        with pytest.raises(ValidationError) as exc:
            ModelPhysics(net_radiation={"narp": {"value": 3.7}})
        assert "does not name one of its options" in str(exc.value)

    def test_stringified_nested_code_rejected(self):
        with pytest.raises(ValidationError) as exc:
            ModelPhysics(net_radiation={"narp": {"value": "3"}})
        assert "does not name one of its options" in str(exc.value)

    def test_non_registered_field_unaffected(self):
        phys = ModelPhysics(snow_use={"value": 1})
        assert int(_unwrap(phys.snow_use)) == 1


class TestYamlRoundTrip:
    def test_flat_yaml_loads(self):
        cfg = yaml.safe_load((_FIXTURES / "flat.yml").read_text(encoding="utf-8"))
        phys = ModelPhysics(**cfg["model"]["physics"])
        assert int(_unwrap(phys.net_radiation)) == 1001

    def test_nested_yaml_loads_to_same_internal_state(self):
        flat_cfg = yaml.safe_load((_FIXTURES / "flat.yml").read_text(encoding="utf-8"))
        nested_cfg = yaml.safe_load((_FIXTURES / "nested.yml").read_text(encoding="utf-8"))

        flat = ModelPhysics(**flat_cfg["model"]["physics"])
        nested = ModelPhysics(**nested_cfg["model"]["physics"])

        # Family tag is accept-only — internal representation must match.
        assert flat.model_dump(mode="json") == nested.model_dump(mode="json")

    def test_nested_yaml_dumps_to_flat(self):
        nested_cfg = yaml.safe_load((_FIXTURES / "nested.yml").read_text(encoding="utf-8"))
        phys = ModelPhysics(**nested_cfg["model"]["physics"])

        dumped_text = yaml.safe_dump(phys.model_dump(mode="json"))
        # Round-trip is flat: no family tags in the dump.
        assert "spartacus" not in dumped_text
        # the family tag, not the ehc_surface_coupling field
        assert "ehc:" not in dumped_text
        assert "simple:" not in dumped_text

    def test_mixed_reject_yaml_raises(self):
        cfg = yaml.safe_load((_FIXTURES / "mixed_reject.yml").read_text(encoding="utf-8"))
        with pytest.raises(ValidationError) as exc:
            ModelPhysics(**cfg["model"]["physics"])
        assert "does not name one of its options" in str(exc.value)

# ===========================================================================
# physics_families registry and coerce_nested_to_flat -- formerly
# test_physics_families.py
# ===========================================================================

class TestRegistryShape:
    def test_exemplar_fields_present(self):
        assert set(PHYSICS_FAMILIES) >= {"net_radiation", "storage_heat", "emissions"}

    def test_families_disjoint(self):
        for field_name, fams in PHYSICS_FAMILIES.items():
            seen: dict[int, str] = {}
            for fam, codes in fams.items():
                for c in codes:
                    assert c not in seen, (
                        f"{field_name}: code {c} in both {seen[c]!r} and {fam!r}"
                    )
                    seen[c] = fam


class TestCoerceFlatPassthrough:
    def test_flat_refvalue_dict_passes_through(self):
        assert coerce_nested_to_flat("net_radiation", {"value": 3}) == {"value": 3}

    def test_bare_int_passes_through(self):
        assert coerce_nested_to_flat("net_radiation", 3) == 3

    def test_none_passes_through(self):
        assert coerce_nested_to_flat("net_radiation", None) is None

    def test_unknown_field_passes_through(self):
        assert coerce_nested_to_flat("snow_use", {"narp": {"value": 1}}) == {
            "narp": {"value": 1}
        }

    def test_flat_with_ref_preserved(self):
        payload = {"value": 3, "ref": {"DOI": "10.x/abc"}}
        assert coerce_nested_to_flat("net_radiation", payload) == payload


class TestCoerceNestedHappyPath:
    def test_narp_family_collapses(self):
        result = coerce_nested_to_flat("net_radiation", {"narp": {"value": 3}})
        assert result == {"value": 3}

    def test_spartacus_family_collapses(self):
        result = coerce_nested_to_flat("net_radiation", {"spartacus": {"value": 1001}})
        assert result == {"value": 1001}

    def test_forcing_family_collapses(self):
        result = coerce_nested_to_flat("net_radiation", {"forcing": {"value": 0}})
        assert result == {"value": 0}

    def test_inner_ref_preserved(self):
        result = coerce_nested_to_flat(
            "net_radiation",
            {"spartacus": {"value": 1001, "ref": {"DOI": "10.x/abc"}}},
        )
        assert result == {"value": 1001, "ref": {"DOI": "10.x/abc"}}

    def test_storage_heat_ehc(self):
        assert coerce_nested_to_flat("storage_heat", {"ehc": {"value": 5}}) == {
            "value": 5
        }

    def test_emissions_simple_hidden_l11_updated_detailed(self):
        assert coerce_nested_to_flat("emissions", {"simple": {"value": 6}}) == {
            "value": 6
        }

    def test_emissions_biogenic_rectangular(self):
        assert coerce_nested_to_flat(
            "emissions", {"biogenic_rectangular": {"value": 16}}
        ) == {"value": 16}

    def test_integral_float_matches_flat_acceptance(self):
        assert coerce_nested_to_flat("net_radiation", {"narp": {"value": 3.0}}) == {
            "value": 3
        }


class TestCoerceErrorPaths:
    def test_multiple_family_tags_rejected(self):
        with pytest.raises(ValueError, match="multiple family tags"):
            coerce_nested_to_flat(
                "net_radiation",
                {"narp": {"value": 3}, "spartacus": {"value": 1001}},
            )

    def test_family_with_sibling_key_rejected(self):
        with pytest.raises(ValueError, match="sibling keys"):
            coerce_nested_to_flat(
                "net_radiation",
                {"narp": {"value": 3}, "value": 1001},
            )

    def test_inner_missing_value_rejected(self):
        with pytest.raises(ValueError, match="does not name one of its options"):
            coerce_nested_to_flat("net_radiation", {"narp": {}})

    def test_inner_not_a_mapping_rejected(self):
        with pytest.raises(ValueError, match="does not name one of its options"):
            coerce_nested_to_flat("net_radiation", {"narp": 3})

    def test_inner_value_is_dict_rejected(self):
        with pytest.raises(ValueError, match="does not name one of its options"):
            coerce_nested_to_flat("net_radiation", {"narp": {"value": {"nested": 3}}})

    def test_inner_foreign_key_rejected(self):
        with pytest.raises(ValueError, match="inner keys"):
            coerce_nested_to_flat(
                "storage_heat",
                {"ohm": {"value": 1, "include_qf": False}},
            )

    def test_non_string_inner_foreign_key_rejected(self):
        with pytest.raises(ValueError, match="inner keys"):
            coerce_nested_to_flat("storage_heat", {"ohm": {"value": 1, 42: False}})

    def test_inner_value_not_integerlike_rejected(self):
        with pytest.raises(ValueError, match="does not name one of its options"):
            coerce_nested_to_flat("net_radiation", {"narp": {"value": "abc"}})

    def test_stringified_integer_rejected(self):
        with pytest.raises(ValueError, match="does not name one of its options"):
            coerce_nested_to_flat("net_radiation", {"narp": {"value": "3"}})

    def test_non_integral_float_rejected(self):
        with pytest.raises(ValueError, match="does not name one of its options"):
            coerce_nested_to_flat("net_radiation", {"narp": {"value": 3.7}})

    def test_code_wrong_family_rejected(self):
        with pytest.raises(ValueError, match="does not name one of its options"):
            coerce_nested_to_flat("net_radiation", {"narp": {"value": 1001}})

    def test_unknown_family_tag_falls_through(self):
        result = coerce_nested_to_flat("net_radiation", {"bogus": {"value": 3}})
        assert result == {"bogus": {"value": 3}}


class TestCoerceScalarNames:
    """Human-readable scalar names and bibliographic codes."""

    def test_family_tag_name_resolves(self):
        assert coerce_nested_to_flat("storage_heat", "ohm") == {"value": 1}
        assert coerce_nested_to_flat("storage_heat", "ehc") == {"value": 5}
        assert coerce_nested_to_flat("storage_heat", "dyohm_building") == {
            "value": 8
        }

    def test_enum_member_name_resolves(self):
        assert coerce_nested_to_flat("storage_heat", "ohm_without_qf") == {"value": 1}
        assert coerce_nested_to_flat("stability", "campbell_norman") == {"value": 3}

    def test_bibliographic_code_resolves(self):
        assert coerce_nested_to_flat("stability", "cn98") == {"value": 3}
        assert coerce_nested_to_flat("roughness_length_heat", "k09") == {"value": 2}
        assert coerce_nested_to_flat("roughness_length_momentum", "m98") == {"value": 3}

    def test_name_is_case_insensitive(self):
        assert coerce_nested_to_flat("storage_heat", "OHM") == {"value": 1}
        assert coerce_nested_to_flat("stability", "CN98") == {"value": 3}

    def test_refvalue_string_resolves_and_preserves_ref(self):
        payload = {"value": "provided", "ref": {"DOI": "10.x/ref"}}
        assert coerce_nested_to_flat("capacitance", payload) == {
            "value": 1,
            "ref": {"DOI": "10.x/ref"},
        }

    def test_nested_stebbs_names_resolve(self):
        assert coerce_nested_to_flat("capacitance", "parameterise") == {"value": 2}
        assert coerce_nested_to_flat("setpoint", "scheduled") == {"value": 2}
        assert coerce_nested_to_flat("same_albedo_wall", "enabled") == {"value": 1}

    def test_emissions_current_hidden_and_biogenic_names_resolve(self):
        assert coerce_nested_to_flat("emissions", "l11_updated_detailed") == {
            "value": 6
        }
        assert coerce_nested_to_flat(
            "emissions", "biogen_bellucco_general_l11_updated_detailed"
        ) == {"value": 36}

    def test_net_radiation_enum_name_scalar_resolves(self):
        assert coerce_nested_to_flat("net_radiation", "ldown_air") == {"value": 3}
        assert coerce_nested_to_flat("net_radiation", "forcing") == {"value": 0}

    def test_source_choice_names_are_consistent(self):
        assert coerce_nested_to_flat("laimethod", "modelled") == {"value": 1}
        assert coerce_nested_to_flat("frontal_area_index", "observed") == {
            "value": 0
        }
        assert coerce_nested_to_flat("frontal_area_index", "modelled") == {
            "value": 1
        }
        assert coerce_nested_to_flat("water_use", "modelled") == {"value": 0}
        assert coerce_nested_to_flat("soil_moisture", "modelled") == {
            "value": 0
        }
        assert coerce_nested_to_flat("soil_moisture", "observed") == {
            "value": 1
        }

    def test_lai_calculated_name_is_not_public(self):
        with pytest.raises(ValueError, match="calculated"):
            coerce_nested_to_flat("laimethod", "calculated")

    def test_source_choice_model_name_is_not_public(self):
        with pytest.raises(ValueError, match="modelled"):
            coerce_nested_to_flat("laimethod", "model")

    @pytest.mark.parametrize("name", ["observed_volumetric", "observed_gravimetric"])
    def test_smd_unit_specific_names_are_not_public(self, name):
        with pytest.raises(ValueError, match="observed"):
            coerce_nested_to_flat("soil_moisture", name)

    def test_unknown_scalar_name_rejected(self):
        with pytest.raises(ValueError, match="unknown scheme name"):
            coerce_nested_to_flat("storage_heat", "not_a_scheme")

    def test_unknown_scalar_name_lists_valid_names(self):
        with pytest.raises(ValueError, match="campbell_norman"):
            coerce_nested_to_flat("stability", "bogus")

class TestReadableNamesInModels:
    def test_model_physics_accepts_top_level_readable_names(self):
        from supy.data_model.core.model import ModelPhysics

        physics = ModelPhysics(
            storage_heat="ohm",
            stability="cn98",
            snow="enabled",
            leaf_area_index="modelled",
            emissions="biogen_conductance_j11_detailed",
        )

        assert physics.storage_heat.value.value == 1
        assert physics.stability.value.value == 3
        assert physics.snow_use.value.value == 1
        assert physics.laimethod.value.value == 1
        assert physics.emissions.value.value == 45

    def test_public_physics_key_aliases_reject_duplicates(self):
        from supy.data_model.core.model import ModelPhysics

        with pytest.raises(ValueError, match="leaf_area_index"):
            ModelPhysics(leaf_area_index="modelled", laimethod="modelled")
        with pytest.raises(ValueError, match="snow"):
            ModelPhysics(snow="disabled", snow_use="disabled")

    def test_model_physics_accepts_nested_stebbs_readable_names(self):
        from supy.data_model.core.model import ModelPhysics

        physics = ModelPhysics(
            stebbs={
                "enabled": True,
                "capacitance": "parameterise",
                "setpoint": {"value": "scheduled"},
                "same_albedo_wall": "enabled",
            }
        )

        assert physics.stebbs.capacitance.value.value == 2
        assert physics.stebbs.setpoint.value.value == 2
        assert physics.stebbs.same_albedo_wall.value.value == 1

    def test_nested_stebbs_retired_parameter_keys_rejected(self):
        from supy.data_model.core.model import ModelPhysics

        for retired in ("parameter_source", "parameters"):
            with pytest.raises(ValueError, match=retired):
                ModelPhysics(stebbs={"enabled": True, retired: "default"})


class TestRegistryEnumParity:
    """The hardcoded readable-name codes must match the live Enum definitions."""

    def test_codes_match_enum_values(self):
        from supy.data_model.core import model as m, physics_families as pf

        field_to_enum = {
            "net_radiation": m.NetRadiationMethod,
            "kdown_split_method": m.KdownSplitMethod,
            "emissions": m.EmissionsMethod,
            "storage_heat": m.StorageHeatMethod,
            "ohm_inc_qf": m.OhmIncQf,
            "ehc_surface_coupling": m.EHCSurfaceCoupling,
            "control_ehc_stability": m.EHCStabilityControl,
            "roughness_length_momentum": m.MomentumRoughnessMethod,
            "roughness_length_heat": m.HeatRoughnessMethod,
            "stability": m.StabilityMethod,
            "soil_moisture": m.SMDMethod,
            "water_use": m.WaterUseMethod,
            "laimethod": m.LAIMethod,
            "roughness_sublayer": m.RSLMethod,
            "frontal_area_index": m.FAIMethod,
            "roughness_sublayer_level": m.RSLLevel,
            "surface_conductance": m.GSModel,
            "snow_use": m.SnowUse,
            "stebbs": m.StebbsMethod,
            "capacitance": m.RCMethod,
            "setpoint": m.SetpointMethod,
            "same_albedo_wall": m.SameAlbedoWall,
            "same_albedo_roof": m.SameAlbedoRoof,
            "same_emissivity_wall": m.SameEmissivityWall,
            "same_emissivity_roof": m.SameEmissivityRoof,
        }

        assert set(field_to_enum) == set(PHYSICS_ENUM_FIELDS)
        assert set(MODEL_PHYSICS_ENUM_FIELDS).issubset(PHYSICS_ENUM_FIELDS)
        assert set(STEBBS_PHYSICS_ENUM_FIELDS).issubset(PHYSICS_ENUM_FIELDS)

        # gh#1422/#1447: SMD's historical code 2 remains a numeric
        # compatibility path while the public readable surface converges on a
        # single observed soil-moisture source.
        public_name_coverage_exceptions = {}

        for field, enum_cls in field_to_enum.items():
            valid = {member.value for member in enum_cls}
            for code in pf._ALIAS_TO_CODE[field].values():
                assert code in valid, f"{field}: code {code} not in {enum_cls}"
            assert (
                set(pf._CODE_TO_CANONICAL[field])
                == valid - public_name_coverage_exceptions.get(field, set())
            ), (
                f"{field}: canonical names do not cover every enum value"
            )

# ===========================================================================
# Orthogonal input form -- formerly test_physics_orthogonal.py
# ===========================================================================

@pytest.mark.parametrize(
    "payload, expected",
    [
        ({"scheme": "forcing"}, 0),
        ({"scheme": "narp", "ldown": "observed"}, 1),
        ({"scheme": "narp", "ldown": "cloud"}, 2),
        ({"scheme": "narp", "ldown": "air"}, 3),
        ({"scheme": "narp", "ldown": "observed", "variant": "surface"}, 11),
        ({"scheme": "narp", "ldown": "cloud", "variant": "surface"}, 12),
        ({"scheme": "narp", "ldown": "air", "variant": "surface"}, 13),
        ({"scheme": "narp", "ldown": "observed", "variant": "zenith"}, 100),
        ({"scheme": "narp", "ldown": "cloud", "variant": "zenith"}, 200),
        ({"scheme": "narp", "ldown": "air", "variant": "zenith"}, 300),
        ({"scheme": "spartacus", "ldown": "observed"}, 1001),
        ({"scheme": "spartacus", "ldown": "cloud"}, 1002),
        ({"scheme": "spartacus", "ldown": "air"}, 1003),
    ],
)
def test_orthogonal_net_radiation_collapses(payload, expected):
    assert coerce_orthogonal_to_flat("net_radiation", payload) == {"value": expected}


def test_orthogonal_form_preserves_ref():
    result = coerce_orthogonal_to_flat(
        "net_radiation",
        {"scheme": "narp", "ldown": "air", "ref": {"doi": "10.example/ref"}},
    )
    assert result == {"value": 3, "ref": {"doi": "10.example/ref"}}


def test_orthogonal_forcing_scheme_preserves_ref():
    # gh#1495 review: the `forcing` scheme (code 0) has its own branch that
    # carries no ldown/variant; confirm a `ref` survives on that path too.
    result = coerce_orthogonal_to_flat(
        "net_radiation",
        {"scheme": "forcing", "ref": {"doi": "10.example/forcing"}},
    )
    assert result == {"value": 0, "ref": {"doi": "10.example/forcing"}}


def test_orthogonal_net_radiation_accepts_scheme_scoped_options():
    assert coerce_orthogonal_to_flat("net_radiation", {"narp": {"ldown": "air"}}) == {
        "value": 3
    }


def test_non_orthogonal_shapes_pass_through_for_existing_normalisers():
    family = {"spartacus": {"value": 1001}}
    flat = {"value": 3}

    assert coerce_orthogonal_to_flat("net_radiation", family) is family
    assert coerce_orthogonal_to_flat("net_radiation", flat) is flat
    assert coerce_orthogonal_to_flat("storage_heat", {"scheme": "narp"}) == {
        "scheme": "narp"
    }


def test_model_physics_accepts_orthogonal_narp_default_variant():
    phys = ModelPhysics(net_radiation={"scheme": "narp", "ldown": "air"})
    assert int(_unwrap(phys.net_radiation)) == 3


@pytest.mark.parametrize("name", ["HF08", "hf08", " Hf08 ", "rst", "T19"])
@pytest.mark.parametrize("wrapped", [False, True])
def test_roughness_sublayer_current_yaml(sample_yaml_path, tmp_path, name, wrapped):
    """Only migration translates legacy RSL names."""
    sample_dir = shutil.copytree(sample_yaml_path.parent, tmp_path / "sample")
    path = sample_dir / sample_yaml_path.name
    config = yaml.safe_load(path.read_text(encoding="utf-8"))
    config["model"]["physics"]["roughness_sublayer"] = (
        {"value": name} if wrapped else name
    )
    path.write_text(yaml.safe_dump(config), encoding="utf-8")
    if name in {"rst", "T19"}:
        with pytest.raises(ValueError, match="roughness_sublayer"):
            SUEWSConfig.from_yaml(str(path))
    else:
        loaded = SUEWSConfig.from_yaml(str(path))
        assert int(_unwrap(loaded.model.physics.roughness_sublayer)) == 1


def test_sample_config_prefers_nested_readable_physics_defaults():
    path = Path(__file__).resolve().parents[2] / "src/supy/sample_data/sample_config.yml"
    physics = yaml.safe_load(path.read_text(encoding="utf-8"))["model"]["physics"]

    assert physics["net_radiation"] == {"narp": {"ldown": "air"}}
    assert physics["kdown_split_method"] == {
        "constant": {"sw_dn_direct_frac": 0.45}
    }
    assert physics["emissions"] == {
        "heat": "J11",
        "co2": {"anthropogenic": "none", "biogenic": "none"},
    }
    assert physics["storage_heat"] == {"ohm": {"include_qf": False}}
    assert {
        key: physics[key]
        for key in (
            "roughness_length_momentum",
            "roughness_length_heat",
            "stability",
            "soil_moisture",
            "water_use",
            "roughness_sublayer",
            "frontal_area_index",
            "roughness_sublayer_level",
            "surface_conductance",
            "leaf_area_index",
            "snow",
        )
    } == {
        "roughness_length_momentum": "fixed",
        "roughness_length_heat": "K09",
        "stability": "CN98",
        "soil_moisture": "modelled",
        "water_use": "modelled",
        "roughness_sublayer": "variable",
        "frontal_area_index": "observed",
        "roughness_sublayer_level": "basic",
        "surface_conductance": "W16",
        "leaf_area_index": "modelled",
        "snow": "disabled",
    }
    assert physics["stebbs"] == {
        "enabled": False,
        "capacitance": "default",
        "setpoint": "constant",
        "same_albedo_wall": "disabled",
        "same_albedo_roof": "disabled",
        "same_emissivity_wall": "disabled",
        "same_emissivity_roof": "disabled",
    }

    parsed = ModelPhysics.model_validate(physics)
    assert float(_unwrap(parsed.sw_dn_direct_frac)) == 0.45
    assert {
        "net_radiation": int(_unwrap(parsed.net_radiation)),
        "kdown_split_method": int(_unwrap(parsed.kdown_split_method)),
        "emissions": int(_unwrap(parsed.emissions)),
        "storage_heat": int(_unwrap(parsed.storage_heat)),
        "ohm_inc_qf": int(_unwrap(parsed.ohm_inc_qf)),
        "roughness_length_momentum": int(_unwrap(parsed.roughness_length_momentum)),
        "roughness_length_heat": int(_unwrap(parsed.roughness_length_heat)),
        "stability": int(_unwrap(parsed.stability)),
        "soil_moisture": int(_unwrap(parsed.soil_moisture)),
        "water_use": int(_unwrap(parsed.water_use)),
        "roughness_sublayer": int(_unwrap(parsed.roughness_sublayer)),
        "frontal_area_index": int(_unwrap(parsed.frontal_area_index)),
        "roughness_sublayer_level": int(_unwrap(parsed.roughness_sublayer_level)),
        "surface_conductance": int(_unwrap(parsed.surface_conductance)),
        "laimethod": int(_unwrap(parsed.laimethod)),
        "snow_use": int(_unwrap(parsed.snow_use)),
        "stebbs.enabled": bool(_unwrap(parsed.stebbs.enabled)),
        "stebbs.capacitance": int(_unwrap(parsed.stebbs.capacitance)),
        "stebbs.setpoint": int(_unwrap(parsed.stebbs.setpoint)),
        "stebbs.same_albedo_wall": int(_unwrap(parsed.stebbs.same_albedo_wall)),
        "stebbs.same_albedo_roof": int(_unwrap(parsed.stebbs.same_albedo_roof)),
        "stebbs.same_emissivity_wall": int(
            _unwrap(parsed.stebbs.same_emissivity_wall)
        ),
        "stebbs.same_emissivity_roof": int(
            _unwrap(parsed.stebbs.same_emissivity_roof)
        ),
    } == {
        "net_radiation": 3,
        "kdown_split_method": 2,
        "emissions": 2,
        "storage_heat": 1,
        "ohm_inc_qf": 0,
        "roughness_length_momentum": 1,
        "roughness_length_heat": 2,
        "stability": 3,
        "soil_moisture": 0,
        "water_use": 0,
        "roughness_sublayer": 2,
        "frontal_area_index": 0,
        "roughness_sublayer_level": 1,
        "surface_conductance": 2,
        "laimethod": 1,
        "snow_use": 0,
        "stebbs.enabled": False,
        "stebbs.capacitance": 0,
        "stebbs.setpoint": 0,
        "stebbs.same_albedo_wall": 0,
        "stebbs.same_albedo_roof": 0,
        "stebbs.same_emissivity_wall": 0,
        "stebbs.same_emissivity_roof": 0,
    }


def test_storage_heat_owns_ohm_inc_qf_nested_axis():
    phys = ModelPhysics(storage_heat={"ohm": {"include_qf": True}})

    assert int(_unwrap(phys.storage_heat)) == 1
    assert int(_unwrap(phys.ohm_inc_qf)) == 1


@pytest.mark.parametrize(
    ("words", "included"),
    [
        ((True, 1, "1", "include", "included", "true", "yes", "y", " ON "), 1),
        ((False, 0, "0", "exclude", "excluded", "false", "no", "n", " OFF "), 0),
    ],
    ids=["include", "exclude"],
)
def test_storage_heat_scheme_scoped_include_qf_accepts_every_word(words, included):
    read = {}
    for word in words:
        phys = ModelPhysics(storage_heat={"ohm": {"include_qf": word}})
        assert int(_unwrap(phys.storage_heat)) == 1
        read[repr(word)] = int(_unwrap(phys.ohm_inc_qf))
    assert read == {repr(word): included for word in words}


def test_storage_heat_old_nested_ohm_inc_qf_refused_by_loader():
    """The loader reads only current names; the old nested key is refused."""
    with pytest.raises(ValidationError, match="ohm_inc_qf"):
        ModelPhysics(storage_heat={"scheme": "ohm", "ohm_inc_qf": "include"})


def test_storage_heat_old_nested_ohm_inc_qf_converted_from_2026_5():
    """The 2026.5 converter route (release 2026.6.5) moves the old nested key."""
    from supy.util.converter.yaml_upgrade import _apply_legacy_nested_storage_heat_qf

    cfg = {"model": {"physics": {"storage_heat": {"scheme": "ohm", "ohm_inc_qf": "include"}}}}
    cfg = _apply_legacy_nested_storage_heat_qf(cfg)
    phys = ModelPhysics(**cfg["model"]["physics"])

    assert int(_unwrap(phys.storage_heat)) == 1
    assert int(_unwrap(phys.ohm_inc_qf)) == 1


def test_storage_heat_nested_ohm_inc_qf_rejects_flat_duplicate():
    with pytest.raises(ValidationError, match="storage_heat\\.ohm\\.include_qf"):
        ModelPhysics(
            storage_heat={"ohm": {"include_qf": False}},
            ohm_inc_qf="include",
        )


def test_storage_heat_scheme_scoped_qf_rejects_sibling_scheme():
    with pytest.raises(
        ValidationError,
        match="storage_heat\\.ohm.*cannot be combined",
    ):
        ModelPhysics(storage_heat={"ohm": {"include_qf": False}, "anohm": {}})


def test_storage_heat_invalid_nested_qf_is_not_partially_folded():
    data = {
        "model": {
            "physics": {
                "storage_heat": {
                    "ohm": {
                        "include_qf": False,
                        "unexpected": True,
                    },
                }
            }
        }
    }
    expected = yaml.safe_load(yaml.safe_dump(data))

    flatten_physics_in_config(data)

    assert data == expected


def test_storage_heat_value_plus_nested_qf_is_not_partially_folded():
    data = {
        "model": {
            "physics": {
                "storage_heat": {
                    "ohm": {
                        "value": 1,
                        "include_qf": False,
                    },
                }
            }
        }
    }
    expected = yaml.safe_load(yaml.safe_dump(data))

    flatten_physics_in_config(data)

    assert data == expected


def test_storage_heat_value_plus_nested_qf_rejected_by_model():
    with pytest.raises(ValidationError, match="storage_heat\\.ohm.*inner keys"):
        ModelPhysics(storage_heat={"ohm": {"value": 1, "include_qf": False}})


def test_flatten_physics_accepts_kdown_constant_direct_fraction():
    data = {
        "model": {
            "physics": {
                "kdown_split_method": {
                    "constant": {"sw_dn_direct_frac": 0.45}
                }
            }
        }
    }

    flatten_physics_in_config(data)

    # The fraction is kept as the flat ModelPhysics field: the validator writes
    # this flattened dict as its updated YAML, so dropping it would reset the
    # fraction to the 0.5 default.
    assert data["model"]["physics"] == {
        "kdown_split_method": {"value": 2},
        "sw_dn_direct_frac": 0.45,
    }


def test_model_physics_accepts_orthogonal_spartacus():
    phys = ModelPhysics(net_radiation={"scheme": "spartacus", "ldown": "cloud"})
    assert int(_unwrap(phys.net_radiation)) == 1002


def test_model_physics_orthogonal_dumps_to_flat():
    phys = ModelPhysics(net_radiation={"scheme": "narp", "ldown": "air"})
    dumped = yaml.safe_dump(phys.model_dump(mode="json"))

    assert "scheme" not in dumped
    assert "ldown" not in dumped
    assert phys.model_dump(mode="json")["net_radiation"]["value"] == 3


@pytest.mark.parametrize(
    "payload, message",
    [
        ({"scheme": "forcing", "ldown": "air"}, "sibling keys"),
        ({"scheme": "narp"}, "requires 'ldown'"),
        ({"scheme": "narp", "ldown": "snow"}, "does not support"),
        (
            {"scheme": "narp", "ldown": "air", "variant": "street_canyon"},
            "does not support",
        ),
        (
            {"scheme": "spartacus", "ldown": "air", "variant": "zenith"},
            "sibling keys",
        ),
        ({"scheme": "beers", "ldown": "air"}, "must be one of"),
        ({"scheme": "narp", "ldown": 3}, "non-empty string token"),
    ],
)
def test_orthogonal_net_radiation_rejects_invalid_combinations(payload, message):
    with pytest.raises(ValueError, match=message):
        coerce_orthogonal_to_flat("net_radiation", payload)


def test_model_physics_reports_orthogonal_errors():
    with pytest.raises(ValidationError) as exc:
        ModelPhysics(net_radiation={"scheme": "narp", "ldown": "snow"})
    assert "does not support" in str(exc.value)


@pytest.mark.parametrize(
    "payload, expected",
    [
        ({"heat": "observed"}, 0),
        ({"heat": "l11"}, 1),
        ({"heat": "j11"}, 2),
        ({"heat": "l11_updated"}, 3),
        ({"heat": "stebbs"}, 7),
        *[
            (
                {
                    "heat": heat,
                    "co2": {
                        "anthropogenic": anthropogenic,
                        "biogenic": biogenic,
                    },
                },
                offset + heat_code + anthropogenic_offset,
            )
            for biogenic, offset in [
                ("rectangular", 10),
                ("bellucco_local", 20),
                ("bellucco_general", 30),
                ("conductance", 40),
            ]
            for anthropogenic, anthropogenic_offset in [
                ("qf_linked", 0),
                ("detailed", 3),
            ]
            for heat, heat_code in [
                ("l11", 1),
                ("j11", 2),
                ("l11_updated", 3),
            ]
        ],
    ],
)
def test_orthogonal_emissions_collapses(payload, expected):
    assert coerce_orthogonal_to_flat("emissions", payload) == {"value": expected}


def test_orthogonal_emissions_preserves_ref():
    result = coerce_orthogonal_to_flat(
        "emissions",
        {
            "heat": "j11",
            "co2": {"anthropogenic": "detailed", "biogenic": "conductance"},
            "ref": {"doi": "10.example/emissions"},
        },
    )
    assert result == {"value": 45, "ref": {"doi": "10.example/emissions"}}


def test_model_physics_accepts_orthogonal_emissions_and_dumps_flat():
    phys = ModelPhysics(
        emissions={
            "heat": "l11_updated",
            "co2": {"anthropogenic": "detailed", "biogenic": "bellucco_general"},
        }
    )

    assert int(_unwrap(phys.emissions)) == 36
    dumped = yaml.safe_dump(phys.model_dump(mode="json"))
    assert "anthropogenic" not in dumped
    assert "biogenic" not in dumped
    assert phys.model_dump(mode="json")["emissions"]["value"] == 36


def test_read_physics_key_accepts_orthogonal_emissions_legacy_key():
    physics = {
        "emissionsmethod": {
            "heat": "j11",
            "co2": {"anthropogenic": "detailed", "biogenic": "conductance"},
        }
    }

    assert read_physics_key(physics, "emissions") == 45


@pytest.mark.parametrize(
    "payload, message",
    [
        ({"co2": {"anthropogenic": "qf_linked"}}, "requires 'heat'"),
        ({"heat": "observed", "co2": {"biogenic": "rectangular"}}, "observed"),
        (
            {"heat": "j11", "co2": {"anthropogenic": "qf_linked"}},
            "requires a biogenic",
        ),
        (
            {"heat": "j11", "co2": {"biogenic": "rectangular"}},
            "also calculate anthropogenic",
        ),
        ({"heat": "beers"}, "must be one of"),
        (
            {"heat": "j11", "co2": {"anthropogenic": "inventory"}},
            "must be one of",
        ),
        (
            {
                "heat": "j11",
                "co2": {"anthropogenic": "qf_linked", "biogenic": "urban_veg"},
            },
            "must be one of",
        ),
        ({"heat": "j11", "co2": "none"}, "must be a mapping"),
        ({"heat": "j11", "scheme": "simple"}, "sibling keys"),
        (
            {"heat": "j11", "co2": {"biogenic": "rectangular", "source": "site"}},
            "sibling keys",
        ),
    ],
)
def test_orthogonal_emissions_rejects_invalid_combinations(payload, message):
    with pytest.raises(ValueError, match=message):
        coerce_orthogonal_to_flat("emissions", payload)


def test_model_physics_reports_orthogonal_emissions_errors():
    with pytest.raises(ValidationError) as exc:
        ModelPhysics(
            emissions={"heat": "j11", "co2": {"anthropogenic": "qf_linked"}}
        )
    assert "requires a biogenic" in str(exc.value)


@pytest.mark.parametrize(
    "emissions", [7, "stebbs", {"heat": "stebbs"}, {"stebbs": {"value": 7}}]
)
def test_stebbs_heat_selector_round_trip(emissions):
    physics = ModelPhysics(emissions=emissions)
    dumped = physics.model_dump(mode="json")
    assert read_physics_key(dumped, "emissions") == 7
    assert int(_unwrap(ModelPhysics.model_validate(dumped).emissions)) == 7


@pytest.mark.parametrize(
    "co2",
    [
        {"anthropogenic": "qf_linked"},
        {"anthropogenic": "detailed", "biogenic": "conductance"},
        {"biogenic": "rectangular"},
    ],
)
def test_stebbs_heat_rejects_co2_axes(co2):
    """STEBBS anthropogenic heat couples building QF only; CO2 axes stay off."""
    with pytest.raises(ValidationError, match=r"STEBBS.*CO2"):
        ModelPhysics(emissions={"heat": "stebbs", "co2": co2})


@pytest.fixture
def stebbs_qf_config():
    path = (
        Path(__file__).parents[1] / "fixtures/data_test/stebbs_test/sample_config.yml"
    )
    config = yaml.safe_load(path.read_text(encoding="utf-8"))
    config["model"]["physics"]["emissions"] = {"heat": "stebbs"}
    config["model"]["control"]["forcing"]["file"] = None
    config["model"]["control"]["output"]["groups"] = ["SUEWS"]
    return config


@pytest.mark.parametrize("input_form", ["dict", "yaml"])
def test_stebbs_heat_config_accepts_no_legacy_sources(
    stebbs_qf_config, tmp_path, input_form
):
    """STEBBS QF must not require inputs of the SUEWS anthropogenic emissions model."""
    anthro = stebbs_qf_config["sites"][0]["properties"]["anthropogenic_emissions"]
    heat = anthro["heat"]
    anthro["heat"] = {key: heat[key] for key in ("baset_heating", "baset_cooling")}
    anthro.pop("co2", None)
    if input_form == "dict":
        config = SUEWSConfig.from_dict(stebbs_qf_config)
    else:
        path = tmp_path / "stebbs_qf.yml"
        path.write_text(yaml.safe_dump(stebbs_qf_config), encoding="utf-8")
        config = SUEWSConfig.from_yaml(str(path))
    assert int(_unwrap(config.model.physics.emissions)) == 7
    assert config.to_df_state()["emissionsmethod"].iloc[0, 0] == 7


@pytest.mark.parametrize(
    "emissions, rejected",
    [({"heat": "stebbs"}, False), ({"heat": "J11"}, True)],
    ids=["stebbs-heat", "j11-control"],
)
def test_stebbs_heat_accepts_null_legacy_heat_values(
    stebbs_qf_config, emissions, rejected
):
    """Null SUEWS QF inputs are refused only where ``AnthropogenicEmissions`` reads them.

    The active-scheme null checks (gh#2309) read ``qf0_beu``,
    ``popdensdaytime`` and the heat metabolism bounds under every modelled
    method; method 7 takes QF from STEBBS and never reads them.
    """
    stebbs_qf_config["model"]["physics"]["emissions"] = emissions
    anthro = stebbs_qf_config["sites"][0]["properties"]["anthropogenic_emissions"]
    anthro["heat"]["qf0_beu"] = {"working_day": None, "holiday": 0.7}
    anthro["heat"]["popdensdaytime"] = {"working_day": 30.0, "holiday": None}
    anthro.setdefault("co2", {})["emission_heat_metabolism_max"] = None
    if rejected:
        with pytest.raises(ValueError) as exc:
            SUEWSConfig.from_dict(stebbs_qf_config)
        message = str(exc.value)
        for label in (
            "qf0_beu.working_day",
            "popdensdaytime.holiday",
            "emission_heat_metabolism_max",
        ):
            assert label in message
        return
    config = SUEWSConfig.from_dict(stebbs_qf_config)
    assert config.to_df_state()["emissionsmethod"].iloc[0, 0] == 7


@pytest.mark.parametrize(
    "field, value, message",
    [
        ("storage_heat", "ohm", "emissions: stebbs.*STEBBS.*storage_heat: stebbs"),
        ("stebbs", {"enabled": False}, "emissions: stebbs.*STEBBS.*enabled"),
        ("net_radiation", {"narp": {"ldown": "air"}}, "emissions: stebbs.*STEBBS.*SPARTACUS"),
    ],
)
def test_stebbs_heat_requires_coupled_buildings(
    stebbs_qf_config, field, value, message
):
    stebbs_qf_config["model"]["physics"][field] = value
    with pytest.raises(ValueError, match=message):
        SUEWSConfig.from_dict(stebbs_qf_config)


@pytest.mark.parametrize(
    "codes, expected",
    [
        ((7, 7, 1, 1003), []),
        ((2, 1, 0, 3), []),
        ((7, 1, 1, 1003), [("scheme.incompatible", "emissions-storageheatmethod")]),
        ((7, 7, 0, 1003), [("scheme.incompatible", "emissions-stebbsmethod")]),
        ((7, 7, 1, 3), [("scheme.incompatible", "emissions-netradiationmethod")]),
        (
            (7, 1, 0, 3),
            [
                ("scheme.incompatible", "emissions-storageheatmethod"),
                ("scheme.incompatible", "emissions-stebbsmethod"),
                ("scheme.incompatible", "emissions-netradiationmethod"),
            ],
        ),
    ],
)
def test_stebbs_qf_kernel_matches_phase_b_option_dependencies(codes, expected):
    """One shared kernel drives SUEWSConfig and the Phase B option_dependencies rule."""
    emissions, storage_heat, stebbs, net_radiation = codes
    violations = check_stebbs_qf_coupling(
        emissions, storage_heat, stebbs, net_radiation
    )
    assert [(v.code, v.parameter) for v in violations] == expected

    ctx = ValidationContext(
        yaml_data={
            "model": {
                "physics": {
                    "emissions": {"value": emissions},
                    "storage_heat": {"value": storage_heat},
                    "net_radiation": {"value": net_radiation},
                    "stebbs": {"enabled": stebbs != 0},
                }
            },
            "sites": [],
        }
    )
    results = RulesRegistry()["option_dependencies"](ctx)
    stebbs_qf_errors = [
        r.message
        for r in results
        if r.status == "ERROR" and r.message.startswith("emissions: stebbs")
    ]
    assert stebbs_qf_errors == [v.message for v in violations]


def test_phase_b_resolves_orthogonal_stebbs_heat_selector():
    """Phase B reads ``emissions: {heat: stebbs}`` as method 7, not as unknown."""
    ctx = ValidationContext(
        yaml_data={
            "model": {
                "physics": {
                    "emissions": {"heat": "stebbs"},
                    "storage_heat": {"value": 1},
                    "net_radiation": {"value": 1003},
                    "stebbs": {"enabled": True},
                }
            },
            "sites": [],
        }
    )
    results = RulesRegistry()["option_dependencies"](ctx)
    assert any(r.status == "ERROR" and "storage_heat: stebbs" in r.message for r in results)


@pytest.mark.parametrize(
    "code, active",
    [
        (None, True),
        (0, False),
        (1, True),
        (6, True),
        (7, False),
        (12, True),
        (46, True),
    ],
)
def test_anthropogenic_emissions_inactive_for_observed_and_stebbs_heat(code, active):
    """Observed QF (0) and STEBBS heat (7) never read anthropogenic_emissions inputs."""
    assert is_anthropogenic_emissions_active(code) is active


class TestEstmRejected:
    """`storage_heat = 4` (ESTM) is refused by the data model (gh#1785).

    ESTM's surface-temperature input has no YAML or forcing path, so before
    this the kernel read past a zero-length array and segfaulted, which no
    Python layer can catch. The refusal must hold on every public path.
    """

    MESSAGE = "storage_heat=4 (ESTM) is not available"

    def test_flat_code_rejected(self):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            ModelPhysics(storage_heat=4)

    def test_refvalue_form_rejected(self):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            ModelPhysics(storage_heat={"value": 4})

    def test_nested_family_form_rejected(self):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            ModelPhysics(storage_heat={"estm": {"value": 4}})

    def test_assignment_rejected(self):
        phys = ModelPhysics(storage_heat=5)
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            phys.storage_heat = 4
        assert int(_unwrap(phys.storage_heat)) == 5

    def test_message_names_the_supported_successors(self):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)) as exc:
            ModelPhysics(storage_heat=4)
        assert "Use ehc or dyohm instead" in str(exc.value)

    def test_from_dict_rejected(self, sample_yaml_path):
        config = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
        config["model"]["physics"]["storage_heat"] = {"value": 4}
        with pytest.raises(ValueError, match=re.escape(self.MESSAGE)):
            SUEWSConfig.from_dict(config)

    def test_from_yaml_rejected(self, sample_yaml_path, tmp_path):
        sample_dir = shutil.copytree(sample_yaml_path.parent, tmp_path / "sample")
        yaml_path = sample_dir / sample_yaml_path.name
        config = yaml.safe_load(yaml_path.read_text(encoding="utf-8"))
        config["model"]["physics"]["storage_heat"] = {"value": 4}
        yaml_path.write_text(yaml.safe_dump(config), encoding="utf-8")
        with pytest.raises(ValueError, match=re.escape(self.MESSAGE)):
            SUEWSConfig.from_yaml(str(yaml_path))


class TestAnohmRejected:
    """`storage_heat = 3` (AnOHM) is refused by the data model (gh#2907).

    AnOHM was retired: the kernel has no AnOHM branch any more, so the code
    stays recognised only to give an old configuration a message that names
    the methods to use instead. The refusal must hold on every public path.
    """

    MESSAGE = "storage_heat=3 (AnOHM) has been retired"

    @pytest.mark.parametrize(
        "value",
        [3, {"value": 3}, "anohm", "s17", {"anohm": {"value": 3}}],
        ids=["flat", "refvalue", "token", "alias", "nested"],
    )
    def test_every_spelling_rejected(self, value):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            ModelPhysics(storage_heat=value)

    def test_assignment_rejected(self):
        phys = ModelPhysics(storage_heat=1)
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            phys.storage_heat = 3
        assert int(_unwrap(phys.storage_heat)) == 1

    def test_message_names_the_supported_successors(self):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)) as exc:
            ModelPhysics(storage_heat=3)
        assert "Use ohm, ehc or dyohm instead" in str(exc.value)

    def test_from_dict_rejected(self, sample_yaml_path):
        config = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
        config["model"]["physics"]["storage_heat"] = {"value": 3}
        with pytest.raises(ValueError, match=re.escape(self.MESSAGE)):
            SUEWSConfig.from_dict(config)


class TestReservedStabilityRejected:
    """Reserved `stability` codes 0 and 1 are refused by the data model (gh#1783).

    Neither code has a stability function behind it, so the kernel's psi
    functions return an undefined result and the roughness-sublayer profile
    gives NaN near-surface diagnostics with no warning.
    """

    @staticmethod
    def message(code):
        return f"stability={code} is a reserved code"

    @pytest.mark.parametrize("code", [0, 1])
    def test_flat_code_rejected(self, code):
        with pytest.raises(ValidationError, match=re.escape(self.message(code))):
            ModelPhysics(stability=code)

    @pytest.mark.parametrize("code", [0, 1])
    def test_refvalue_form_rejected(self, code):
        with pytest.raises(ValidationError, match=re.escape(self.message(code))):
            ModelPhysics(stability={"value": code})

    @pytest.mark.parametrize(("name", "code"), [("not_used", 0), ("not_used2", 1)])
    def test_named_form_rejected(self, name, code):
        # `stability` is a scalar selector: its readable names resolve to the
        # code, so the reserved names must be refused like the codes.
        with pytest.raises(ValidationError, match=re.escape(self.message(code))):
            ModelPhysics(stability=name)

    def test_assignment_rejected(self):
        phys = ModelPhysics(stability=3)
        with pytest.raises(ValidationError, match=re.escape(self.message(1))):
            phys.stability = 1
        assert int(_unwrap(phys.stability)) == 3

    @pytest.mark.parametrize("code", [2, 3, 4])
    def test_implemented_codes_accepted(self, code):
        assert int(_unwrap(ModelPhysics(stability=code).stability)) == code

    def test_message_names_the_allowed_options(self):
        with pytest.raises(ValidationError) as exc:
            ModelPhysics(stability=0)
        for allowed in (
            "CN98 (Campbell & Norman",
            "hoegstrom",
            "BH71 (Businger-Hoegstrom)",
        ):
            assert allowed in str(exc.value)

    def test_from_dict_rejected(self, sample_yaml_path):
        config = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
        config["model"]["physics"]["stability"] = {"value": 0}
        with pytest.raises(ValueError, match=re.escape(self.message(0))):
            SUEWSConfig.from_dict(config)

    def test_from_yaml_rejected(self, sample_yaml_path, tmp_path):
        sample_dir = shutil.copytree(sample_yaml_path.parent, tmp_path / "sample")
        yaml_path = sample_dir / sample_yaml_path.name
        config = yaml.safe_load(yaml_path.read_text(encoding="utf-8"))
        config["model"]["physics"]["stability"] = {"value": 1}
        yaml_path.write_text(yaml.safe_dump(config), encoding="utf-8")
        with pytest.raises(ValueError, match=re.escape(self.message(1))):
            SUEWSConfig.from_yaml(str(yaml_path))


class TestUnsupportedMomentumRoughnessRejected:
    """`roughness_length_momentum = 5` (ALTERNATIVE) is refused by the data model (gh#2105).

    Code 5 has no formulation in ``SUEWS_cal_RoughnessParameters``, leaving
    ``z0m_zh`` and ``zdm_zh`` unassigned in the kernel. The refusal must hold
    on validated construction and direct assignment across bare int, enum,
    ``RefValue``, readable name, legacy key, dict, and YAML paths.
    """

    MESSAGE = "roughness_length_momentum=5 (ALTERNATIVE) is not available"

    def test_flat_code_rejected(self):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            ModelPhysics(roughness_length_momentum=5)

    def test_enum_member_rejected(self):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            ModelPhysics(roughness_length_momentum=MomentumRoughnessMethod.ALTERNATIVE)

    @pytest.mark.parametrize(
        "payload",
        [
            {"value": 5},
            RefValue(5),
            RefValue(MomentumRoughnessMethod.ALTERNATIVE),
            {"value": "alternative"},
        ],
        ids=["dict-int", "refvalue-int", "refvalue-enum", "dict-name"],
    )
    def test_refvalue_forms_rejected(self, payload):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            ModelPhysics(roughness_length_momentum=payload)

    @pytest.mark.parametrize("name", ["alternative", "ALTERNATIVE"])
    def test_named_form_rejected(self, name):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            ModelPhysics(roughness_length_momentum=name)

    def test_legacy_key_rejected(self):
        # The loader reads only current names, so the old key itself is refused.
        with pytest.raises(ValidationError, match="roughlenmommethod"):
            ModelPhysics(roughlenmommethod=5)

    @pytest.mark.parametrize(
        "bad_value",
        [
            5,
            MomentumRoughnessMethod.ALTERNATIVE,
            {"value": 5},
            RefValue(5),
            "alternative",
        ],
        ids=["int", "enum", "dict", "refvalue", "name"],
    )
    def test_assignment_rejected(self, bad_value):
        phys = ModelPhysics(roughness_length_momentum=2)
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)):
            phys.roughness_length_momentum = bad_value
        assert int(_unwrap(phys.roughness_length_momentum)) == 2

    @staticmethod
    @pytest.mark.parametrize("code", [1, 2, 3, 4])
    def test_implemented_codes_accepted(code):
        assert (
            int(
                _unwrap(
                    ModelPhysics(roughness_length_momentum=code)
                    .roughness_length_momentum
                )
            )
            == code
        )

    def test_message_names_the_allowed_options(self):
        with pytest.raises(ValidationError, match=re.escape(self.MESSAGE)) as exc:
            ModelPhysics(roughness_length_momentum=5)
        for allowed in (
            "fixed",
            "variable (Grimmond & Oke 1999)",
            "macdonald (MacDonald et al. 1998)",
            "lambdap_dependent (Grimmond & Oke",
        ):
            assert allowed in str(exc.value)

    def test_from_dict_rejected(self, sample_yaml_path):
        config = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
        config["model"]["physics"]["roughness_length_momentum"] = {"value": 5}
        with pytest.raises(ValueError, match=re.escape(self.MESSAGE)):
            SUEWSConfig.from_dict(config)

    @pytest.mark.parametrize("value", [{"value": 5}, "alternative"], ids=["refvalue", "name"])
    def test_from_yaml_rejected(self, sample_yaml_path, tmp_path, value):
        sample_dir = shutil.copytree(sample_yaml_path.parent, tmp_path / "sample")
        yaml_path = sample_dir / sample_yaml_path.name
        config = yaml.safe_load(yaml_path.read_text(encoding="utf-8"))
        config["model"]["physics"]["roughness_length_momentum"] = value
        yaml_path.write_text(yaml.safe_dump(config), encoding="utf-8")
        with pytest.raises(ValueError, match=re.escape(self.MESSAGE)):
            SUEWSConfig.from_yaml(str(yaml_path))


@pytest.mark.parametrize(
    "canonical, legacy, intermediate",
    [
        ('net_radiation', 'netradiationmethod', 'net_radiation_method'),
        ('emissions', 'emissionsmethod', 'emissions_method'),
        ('storage_heat', 'storageheatmethod', 'storage_heat_method'),
        ('roughness_length_momentum', 'roughlenmommethod', 'roughness_length_momentum_method'),
        ('roughness_length_heat', 'roughlenheatmethod', 'roughness_length_heat_method'),
        ('stability', 'stabilitymethod', 'stability_method'),
        ('water_use', 'waterusemethod', 'water_use_method'),
        ('stebbs', 'stebbsmethod', 'stebbs_method'),
        ('soil_moisture', 'smdmethod', 'smd_method'),
        ('roughness_sublayer', 'rslmethod', 'rsl_method'),
        ('roughness_sublayer_level', 'rsllevel', 'rsl_level'),
        ('frontal_area_index', 'faimethod', 'fai_method'),
        ('capacitance', 'rcmethod', 'rc_method'),
        ('surface_conductance', 'gsmodel', 'gs_model'),
        ('soil_moisture', 'smdmethod', 'soil_moisture_deficit'),
        ('snow_use', 'snowuse', 'snow'),
        ('capacitance', 'rcmethod', 'outer_cap_fraction'),
    ],
)
@pytest.mark.parametrize("reverse_order", [False, True])
def test_r1_conflicting_physics_alias_precedence(canonical, legacy, intermediate, reverse_order):
    """Bridge spellings win over intermediate spellings, as before retirement."""
    entries = [(legacy, 1), (intermediate, 2)]
    raw = dict(reversed(entries) if reverse_order else entries)
    # Use the key reader directly for folded STEBBS switches as well.
    renames, reverse = pf._modelphysics_all_renames()
    assert pf.read_renamed_key(raw, canonical, renames=renames, reverse_renames=reverse) == 1
    raw[canonical] = 3
    assert pf.read_renamed_key(raw, canonical, renames=renames, reverse_renames=reverse) == 3


def test_r1_conflicting_radiation_alias_keeps_spartacus_enabled():
    raw = {"netradiationmethod": 1001, "net_radiation_method": 3}
    assert read_physics_key(raw, "net_radiation") == 1001
    assert PhysicsView(raw).is_spartacus_enabled


@pytest.mark.parametrize("spelling", ["roughlen_mom_method", "roughness_length_mom"])
def test_r1_roughness_reader_compatibility(spelling):
    assert resolve_roughness_mom_code({spelling: 1}) == 1
    assert resolve_roughness_mom_code({spelling: {"value": 1}}) == 1


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("preferred", ["rslmethod", "rsl_method"])
def test_rsl_selector_alias_priority(preferred, reverse):
    pairs = [(preferred, 2), ("diagmethod", 1)]
    physics = dict(reversed(pairs) if reverse else pairs)
    assert resolve_rsl_code(physics) == 2


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("preferred", ["rslmethod", "rsl_method"])
def test_rsl_alias_priority_in_scheme_context(preferred, reverse):
    pairs = [(preferred, 2), ("diagmethod", 1)]
    physics = dict(reversed(pairs) if reverse else pairs)
    physics["roughness_length_momentum"] = 2
    context = SUEWSConfig._resolve_scheme_context_kwargs({"model": {"physics": physics}})
    assert context["roughness_in_active"] is True


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("preferred", ["roughlen_mom_method", "roughness_length_mom"])
def test_momentum_selector_alias_priority(preferred, reverse):
    pairs = [(preferred, 1), ("roughness_length_momentum_method", 2)]
    physics = dict(reversed(pairs) if reverse else pairs)
    assert resolve_roughness_mom_code(physics) == 1
