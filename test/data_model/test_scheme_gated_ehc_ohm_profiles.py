"""Scheme-gated validation tests for EHC, OHM, SPARTACUS, vertical layers, profiles, and site scalars (#2363, #2348).

Verifies that scheme-owned configuration checks in ``supy.data_model.core`` are
not enforced while their owning physical scheme is inactive, while remaining
strictly validated when the scheme is active, on standalone model construction,
and after live post-construction activation.
"""

from __future__ import annotations

import copy
from importlib.resources import files
from pathlib import Path
import warnings

import pandas as pd
from pydantic import ValidationError
import pytest
import yaml

from supy._run_rust import config_to_engine_yaml  # ruff: ignore[import-private-name]
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.human_activity import (
    AnthropogenicEmissions,
    AnthropogenicHeat,
    CO2Params,
    IrrigationParams,
    _hourly_profile_to_df_state_cols,  # ruff: ignore[import-private-name]
)
from supy.data_model.core.model import EHCSurfaceCoupling, ModelPhysics
from supy.data_model.core.site import SiteProperties, SPARTACUSParams
from supy.data_model.core.state import SurfaceInitialState
from supy.data_model.core.surface import (
    RoofLayer,
    ThermalLayers,
    VerticalLayers,
    WallLayer,
)
from supy.data_model.core.type import RefValue

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.core,
    pytest.mark.contract("C-VALID", "C-EMIT", "C-ROUNDTRIP"),
]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
_YAML_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)


def _load_yaml(text: str) -> dict:
    return yaml.load(text, Loader=_YAML_LOADER)


@pytest.fixture(scope="module")
def sample_dict() -> dict:
    """Load packaged sample configuration (OHM storage_heat=1, NARP net_radiation=3)."""
    text = (
        files("supy")
        .joinpath("sample_data", "sample_config.yml")
        .read_text(encoding="utf-8")
    )
    return _load_yaml(text)


@pytest.fixture(scope="module")
def compact_ohm_sample_dict(sample_dict: dict) -> dict:
    """Engine-valid OHM sample dict without unrelated bulky inactive profiles."""
    raw = copy.deepcopy(sample_dict)
    props = raw["sites"][0]["properties"]
    for key in ("building_archetype", "stebbs", "vertical_layers", "snow"):
        props.pop(key, None)
    irrigation = props.get("irrigation")
    if isinstance(irrigation, dict):
        irrigation.pop("wuprofa_24hr", None)
        irrigation.pop("wuprofm_24hr", None)
    co2 = props.get("anthropogenic_emissions", {}).get("co2")
    if isinstance(co2, dict):
        co2.pop("profile_traffic_24hr", None)
        co2.pop("profile_human_activity_24hr", None)
    return raw


@pytest.fixture(scope="module")
def spartacus_ehc_dict() -> dict:
    """Load SPARTACUS + EHC fixture configuration."""
    fixture = PROJECT_ROOT / "test" / "fixtures" / "bridge" / "stebbs_resolved.yml"
    doc = _load_yaml(fixture.read_text(encoding="utf-8"))
    doc["model"]["physics"]["storage_heat"] = {"value": 5}
    return doc


def _assert_clean_json_dump(cfg: SUEWSConfig) -> dict:
    """Dump *cfg* in JSON mode and assert zero Pydantic serialisation warnings."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        dumped = cfg.model_dump(exclude_none=True, mode="json")
    ser_warnings = [
        w for w in caught if "PydanticSerializationUnexpectedValue" in str(w.message)
    ]
    assert not ser_warnings, f"Unexpected serialisation warnings: {ser_warnings}"
    return dumped


def _assert_round_trips_with_engine_yaml(
    cfg: SUEWSConfig,
    tmp_path: Path,
    stem: str,
    *,
    check_df_state: bool = True,
) -> tuple[SUEWSConfig, SUEWSConfig | None, str]:
    """Verify engine YAML export, to_yaml/from_yaml, and (when representable) df_state."""
    cfg.validate_for_engine()
    _assert_clean_json_dump(cfg)
    yaml_text = config_to_engine_yaml(cfg, for_file_output=False)
    assert isinstance(yaml_text, str) and yaml_text

    out_yaml = tmp_path / f"{stem}.yml"
    cfg.to_yaml(str(out_yaml))
    reloaded = SUEWSConfig.from_yaml(str(out_yaml))
    reloaded.validate_for_engine()

    rebuilt: SUEWSConfig | None = None
    if check_df_state:
        df_state = cfg.to_df_state()
        rebuilt = SUEWSConfig.from_df_state(df_state)
        rebuilt.validate_for_engine()
        assert [s.gridiv for s in rebuilt.sites] == [s.gridiv for s in cfg.sites]
    return reloaded, rebuilt, yaml_text


def _assert_round_trips(
    cfg: SUEWSConfig,
    tmp_path: Path,
    stem: str,
    *,
    check_df_state: bool = True,
) -> tuple[SUEWSConfig, SUEWSConfig | None]:
    """Verify engine YAML export, to_yaml/from_yaml, and (when representable) df_state."""
    reloaded, rebuilt, _ = _assert_round_trips_with_engine_yaml(
        cfg, tmp_path, stem, check_df_state=check_df_state
    )
    return reloaded, rebuilt


# =============================================================================
# 1. EHC controls, resistances, initial temperature, and thermal-layer warnings
# =============================================================================


# Five mutually-distinct round-trip cases covering all 15 (field, relaxed_value)
# pairs without assigning the same relaxed form to two fields in the same case,
# preventing cross-field serialisation or reload masking.
_INACTIVE_EHC_RELAXED_GROUPS: tuple[tuple[str, dict[str, object]], ...] = (
    (
        "rot0",
        {
            "ehc_surface_coupling": None,
            "control_ehc_stability": {"value": None},
            "control_ehc_initial_profile": "TBD",
            "resistance_ehc_indoor_roof": -1.5,
        },
    ),
    (
        "rot1",
        {
            "ehc_surface_coupling": {"value": None, "ref": {"desc": "inactive"}},
            "control_ehc_stability": None,
            "control_ehc_initial_profile": {"value": None},
            "resistance_ehc_indoor_wall": -2.0,
        },
    ),
    (
        "rot2",
        {
            "ehc_surface_coupling": "TBD",
            "control_ehc_initial_profile": None,
            "resistance_ehc_indoor_roof": {"value": None},
        },
    ),
    (
        "rot3",
        {
            "ehc_surface_coupling": -999,
            "control_ehc_stability": "TBD",
            "resistance_ehc_indoor_roof": None,
        },
    ),
    (
        "rot4",
        {
            "resistance_ehc_indoor_wall": None,
        },
    ),
)


@pytest.mark.parametrize(
    ("field_name", "relaxed_value"),
    [
        (field_name, relaxed_value)
        for _, overrides in _INACTIVE_EHC_RELAXED_GROUPS
        for field_name, relaxed_value in overrides.items()
    ],
)
def test_inactive_ehc_relaxes_controls_and_resistances(
    sample_dict: dict, field_name: str, relaxed_value: object
) -> None:
    """When ``storage_heat != 5`` (OHM=1), each EHC control/resistance relaxes individually."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["model"]["physics"][field_name] = copy.deepcopy(relaxed_value)

    cfg = SUEWSConfig.from_dict(data)
    cfg.validate_for_engine()
    _assert_clean_json_dump(cfg)
    engine_doc = _load_yaml(config_to_engine_yaml(cfg, for_file_output=False))
    assert field_name not in engine_doc["model"]["physics"]


@pytest.mark.parametrize(
    ("group_id", "overrides"),
    _INACTIVE_EHC_RELAXED_GROUPS,
    ids=[group_id for group_id, _ in _INACTIVE_EHC_RELAXED_GROUPS],
)
def test_inactive_ehc_relaxes_controls_and_resistances_round_trips(
    sample_dict: dict, tmp_path: Path, group_id: str, overrides: dict[str, object]
) -> None:
    """All 15 (field, relaxed_value) pairs round-trip YAML and df_state with mutually distinct values."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    for field_name, relaxed_value in overrides.items():
        data["model"]["physics"][field_name] = copy.deepcopy(relaxed_value)

    cfg = SUEWSConfig.from_dict(data)
    reloaded, _, engine_yaml = _assert_round_trips_with_engine_yaml(
        cfg, tmp_path, f"ehc_inactive_{group_id}"
    )

    # Engine YAML omits inactive invalid/null values so Rust BR-02 checks stay clean.
    engine_doc = _load_yaml(engine_yaml)
    for field_name, relaxed_value in overrides.items():
        assert field_name not in engine_doc["model"]["physics"]

        # YAML round-trip preserves explicit nulls, distinct placeholders, and RefValue.ref metadata.
        raw_val = getattr(reloaded.model.physics, field_name)
        if relaxed_value is None:
            assert raw_val is None
        elif isinstance(relaxed_value, dict):
            assert isinstance(raw_val, RefValue)
            assert raw_val.value == relaxed_value["value"]
            if "ref" in relaxed_value:
                assert raw_val.ref is not None
                assert raw_val.ref.desc == "inactive"
            else:
                assert raw_val.ref is None
        else:
            actual = raw_val.value if isinstance(raw_val, RefValue) else raw_val
            assert actual == relaxed_value


def test_explicit_ehc_enforces_coupling_but_relaxes_implicit_controls(
    spartacus_ehc_dict: dict, tmp_path: Path
) -> None:
    """Explicit EHC (``storage_heat=5, ehc_surface_coupling=0``) relaxes implicit-only EHC controls."""
    data = copy.deepcopy(spartacus_ehc_dict)
    data["model"]["physics"]["ehc_surface_coupling"] = "explicit"
    data["model"]["physics"]["control_ehc_stability"] = None
    data["model"]["physics"]["control_ehc_initial_profile"] = None
    data["model"]["physics"]["resistance_ehc_indoor_roof"] = -1.0
    data["model"]["physics"]["resistance_ehc_indoor_wall"] = None

    cfg = SUEWSConfig.from_dict(data)
    assert cfg.model.physics.ehc_surface_coupling.value == EHCSurfaceCoupling.EXPLICIT
    _assert_round_trips(cfg, tmp_path, "ehc_explicit")

    # Switching live to implicit EHC must fail validation on the relaxed controls.
    cfg.model.physics.ehc_surface_coupling = EHCSurfaceCoupling.IMPLICIT
    with pytest.raises(
        ValueError, match=r"control_ehc_stability|resistance_ehc_indoor"
    ):
        cfg.validate_for_engine()


def test_active_implicit_ehc_and_standalone_enforce_controls(
    spartacus_ehc_dict: dict,
) -> None:
    """Active implicit EHC and standalone ``ModelPhysics`` reject null/invalid EHC fields."""
    with pytest.raises((ValidationError, ValueError)):
        ModelPhysics(ehc_surface_coupling=None)
    with pytest.raises((ValidationError, ValueError)):
        ModelPhysics(resistance_ehc_indoor_roof=-0.1)

    data = copy.deepcopy(spartacus_ehc_dict)
    data["model"]["physics"]["ehc_surface_coupling"] = 1
    data["model"]["physics"]["resistance_ehc_indoor_roof"] = -0.1
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(data)

    # Non-finite values stay rejected even when EHC is inactive.
    data_inf = copy.deepcopy(spartacus_ehc_dict)
    data_inf["model"]["physics"]["storage_heat"] = 1
    data_inf["model"]["physics"]["resistance_ehc_indoor_roof"] = float("nan")
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(data_inf)


def test_standalone_model_physics_ehc_coupling_live_activation_and_deactivation() -> (
    None
):
    """Standalone ``ModelPhysics`` refreshes implicit-EHC state on ``ehc_surface_coupling`` mutations."""
    phys = ModelPhysics(ehc_surface_coupling=0)
    phys.storage_heat = 5
    # Still explicit EHC -> implicit controls are relaxed.
    phys.control_ehc_stability = None
    phys.resistance_ehc_indoor_roof = -1.0
    phys.validate_non_null_ref_values()

    # Switching standalone ModelPhysics to implicit EHC must re-enable strict checks.
    phys.ehc_surface_coupling = 1
    with pytest.raises((ValidationError, ValueError)):
        phys.control_ehc_stability = None
    with pytest.raises((ValidationError, ValueError)):
        phys.resistance_ehc_indoor_roof = -0.5
    with pytest.raises((ValidationError, ValueError)):
        phys.validate_non_null_ref_values()

    # Deactivating back to explicit EHC or OHM re-relaxes implicit controls.
    phys.ehc_surface_coupling = 0
    phys.control_ehc_stability = None
    phys.validate_non_null_ref_values()

    phys.storage_heat = 1
    phys.ehc_surface_coupling = None
    phys.validate_non_null_ref_values()


def test_model_dump_preserves_inactive_physics_wrapper_guards(
    sample_dict: dict,
) -> None:
    """Dumping ``ModelPhysics`` must not strip scheme guards from wrapped inactive fields."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["model"]["physics"]["resistance_ehc_indoor_roof"] = {"value": 0.25}
    cfg = SUEWSConfig.from_dict(data)

    # Trigger _serialise_model_physics -> _is_valid_active_physics_field.
    _assert_clean_json_dump(cfg)
    config_to_engine_yaml(cfg, for_file_output=False)

    # The existing wrapper must keep its EHC guard while storage_heat != 5.
    cfg.model.physics.resistance_ehc_indoor_roof.value = None
    assert cfg.model.physics.resistance_ehc_indoor_roof.value is None

    # Activating implicit EHC live must still enforce the field.
    cfg.model.physics.storage_heat = 5
    cfg.model.physics.ehc_surface_coupling = 1
    with pytest.raises(ValueError, match="resistance_ehc_indoor_roof"):
        cfg.validate_for_engine()


def test_standalone_model_physics_wrapped_selector_value_mutations() -> None:
    """In-place ``.value`` mutations on standalone ``ModelPhysics`` selectors refresh OHM/EHC guards."""
    # Wrapped storage_heat.value transition 0 -> 1 must re-enable ohm_inc_qf enforcement.
    phys_ohm = ModelPhysics()
    phys_ohm.storage_heat = RefValue(0)
    phys_ohm.ohm_inc_qf = None
    phys_ohm.storage_heat.value = 1
    with pytest.raises((ValidationError, ValueError)):
        phys_ohm.validate_non_null_ref_values()
    with pytest.raises((ValidationError, ValueError)):
        phys_ohm.ohm_inc_qf = None

    # Wrapped ehc_surface_coupling.value transition 0 -> 1 must re-enable implicit-EHC enforcement.
    phys_ehc = ModelPhysics()
    phys_ehc.storage_heat = RefValue(5)
    phys_ehc.ehc_surface_coupling = RefValue(0)
    phys_ehc.control_ehc_stability = None
    phys_ehc.ehc_surface_coupling.value = 1
    with pytest.raises((ValidationError, ValueError)):
        phys_ehc.validate_non_null_ref_values()
    with pytest.raises((ValidationError, ValueError)):
        phys_ehc.control_ehc_stability = None


def test_inactive_ehc_relaxes_surface_initial_temperature(
    sample_dict: dict, tmp_path: Path
) -> None:
    """When ``storage_heat != 5``, ground and facet ``initial_states.*.temperature`` accept null/non-5 lists."""
    # Case A: df_state-representable (None, RefValue(None), and 5-element list with None)
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["sites"][0]["initial_states"]["paved"]["temperature"] = None
    data["sites"][0]["initial_states"]["bldgs"]["temperature"] = [
        15.0,
        None,
        15.0,
        15.0,
        15.0,
    ]
    data["sites"][0]["initial_states"]["grass"]["temperature"] = {
        "value": None,
        "ref": {"desc": "unused"},
    }
    data["sites"][0]["initial_states"]["roofs"][0]["temperature"] = None
    data["sites"][0]["initial_states"]["walls"][0]["temperature"] = {
        "value": None,
        "ref": {"desc": "wall_unused"},
    }

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "ehc_temp_inactive")
    assert rebuilt is not None
    # YAML round-trip preserves ground AND roof/wall explicit nulls + RefValue.ref.
    assert reloaded.sites[0].initial_states.paved.temperature is None
    assert reloaded.sites[0].initial_states.grass.temperature.value is None
    assert reloaded.sites[0].initial_states.grass.temperature.ref.desc == "unused"
    assert reloaded.sites[0].initial_states.roofs[0].temperature is None
    assert reloaded.sites[0].initial_states.walls[0].temperature.value is None
    assert (
        reloaded.sites[0].initial_states.walls[0].temperature.ref.desc == "wall_unused"
    )
    # df_state round-trip preserves semantic null/element values.
    assert rebuilt.sites[0].initial_states.paved.temperature is None
    assert rebuilt.sites[0].initial_states.roofs[0].temperature is None
    assert rebuilt.sites[0].initial_states.walls[0].temperature is None
    assert rebuilt.sites[0].initial_states.bldgs.temperature.value == [
        15.0,
        None,
        15.0,
        15.0,
        15.0,
    ]

    # Engine YAML omits/nulls inactive null and null-containing temperature profiles.
    engine_doc = _load_yaml(config_to_engine_yaml(cfg, for_file_output=False))
    assert engine_doc["sites"][0]["initial_states"]["paved"].get("temperature") is None
    assert engine_doc["sites"][0]["initial_states"]["bldgs"].get("temperature") is None
    assert (
        engine_doc["sites"][0]["initial_states"]["roofs"][0].get("temperature") is None
    )

    # Case B: wrong-length lists remain rejected even while EHC is inactive so the
    # fixed 5-layer df_state round-trip contract stays strictly lossless.
    for bad_len_list in ([15.0], [15.0] * 6):
        data_len = copy.deepcopy(sample_dict)
        data_len["model"]["physics"]["storage_heat"] = 1
        data_len["sites"][0]["initial_states"]["bldgs"]["temperature"] = bad_len_list
        with pytest.raises((ValidationError, ValueError), match="5 items"):
            SUEWSConfig.from_dict(data_len)
        with pytest.raises(ValueError, match="5 items"):
            cfg.sites[0].initial_states.bldgs.temperature = bad_len_list

    # Standalone SurfaceInitialState still enforces 5 items.
    with pytest.raises((ValidationError, ValueError)):
        SurfaceInitialState(temperature=[15.0])

    # Activating EHC live rejects both ground and roof/wall null temperatures.
    reloaded.model.physics.storage_heat = 5
    with pytest.raises(ValueError, match="temperature"):
        reloaded.validate_for_engine()

    # Live activation to lumped EHC (storage_heat=5, net_radiation=3) must also reject
    # any supplied facet temperature containing None, matching Rust yaml_config.rs.
    data_lumped = copy.deepcopy(sample_dict)
    data_lumped["model"]["physics"]["storage_heat"] = 1
    data_lumped["model"]["physics"]["net_radiation"] = 3
    data_lumped["sites"][0]["initial_states"]["roofs"][0]["temperature"] = [
        15.0,
        None,
        15.0,
        15.0,
        15.0,
    ]
    cfg_lumped = SUEWSConfig.from_dict(data_lumped)
    cfg_lumped.model.physics.storage_heat = 5
    with pytest.raises(ValueError, match=r"roofs\[0\]\.temperature"):
        cfg_lumped.validate_for_engine()
    with pytest.raises(ValueError, match=r"roofs\[0\]\.temperature"):
        config_to_engine_yaml(cfg_lumped, for_file_output=False)


def test_lumped_ehc_permits_null_facet_temperatures_across_lifecycle(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Lumped EHC (``storage_heat=5, net_radiation=3``) accepts null facet temperatures across construction, live switching, and round-trips."""
    # Direct lumped-EHC construction with null roof/wall temperatures.
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 5
    data["model"]["physics"]["net_radiation"] = 3
    data["sites"][0]["initial_states"]["roofs"][0]["temperature"] = None
    data["sites"][0]["initial_states"]["walls"][0]["temperature"] = {"value": None}

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "lumped_ehc_null_facets")
    assert rebuilt is not None
    assert reloaded.sites[0].initial_states.roofs[0].temperature is None
    assert reloaded.sites[0].initial_states.walls[0].temperature.value is None
    assert rebuilt.sites[0].initial_states.roofs[0].temperature is None
    assert rebuilt.sites[0].initial_states.walls[0].temperature is None

    # Live OHM -> lumped EHC transition with null roof temperature must pass.
    data_ohm = copy.deepcopy(sample_dict)
    data_ohm["model"]["physics"]["storage_heat"] = 1
    data_ohm["model"]["physics"]["net_radiation"] = 3
    data_ohm["sites"][0]["initial_states"]["roofs"][0]["temperature"] = None
    cfg_ohm = SUEWSConfig.from_dict(data_ohm)
    cfg_ohm.model.physics.storage_heat = 5
    cfg_ohm.validate_for_engine()

    # Live wrapped .value = None on a facet succeeds under lumped EHC, and activating
    # SPARTACUS (net_radiation=1003) rejects null facet temperatures.
    cfg_ohm.sites[0].initial_states.walls[0].temperature.value = None
    cfg_ohm.validate_for_engine()
    cfg_ohm.model.physics.net_radiation = 1003
    with pytest.raises(ValueError, match="temperature"):
        cfg_ohm.validate_for_engine()


def test_inactive_all_null_temperature_list_yaml_ok_df_state_raises(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Inactive all-null temperature list preserves list shape via YAML and raises explicitly on ``to_df_state()``."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["sites"][0]["initial_states"]["paved"]["temperature"] = [None] * 5

    cfg = SUEWSConfig.from_dict(data)
    reloaded, _ = _assert_round_trips(
        cfg, tmp_path, "ehc_all_null_temp_list", check_df_state=False
    )
    reloaded_t = reloaded.sites[0].initial_states.paved.temperature
    assert (reloaded_t.value if isinstance(reloaded_t, RefValue) else reloaded_t) == [
        None
    ] * 5
    with pytest.raises(ValueError, match="all-null"):
        cfg.to_df_state()


def test_inactive_ehc_vegetation_mixed_null_temperature_df_state_roundtrip(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Mixed-null inactive ``temperature`` profiles on ``evetr``, ``dectr``, and ``grass`` survive ``df_state`` round-trips."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    expected = {
        "evetr": [10.0, None, 12.0, 13.0, 14.0],
        "dectr": [11.0, 12.0, None, 14.0, 15.0],
        "grass": [12.0, 13.0, 14.0, None, 16.0],
    }
    for surf, profile in expected.items():
        data["sites"][0]["initial_states"][surf]["temperature"] = profile

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "ehc_veg_temp_mixed_null")
    assert rebuilt is not None
    for surf, profile in expected.items():
        reloaded_t = getattr(reloaded.sites[0].initial_states, surf).temperature
        rebuilt_t = getattr(rebuilt.sites[0].initial_states, surf).temperature
        assert (
            reloaded_t.value if isinstance(reloaded_t, RefValue) else reloaded_t
        ) == profile
        assert (
            rebuilt_t.value if isinstance(rebuilt_t, RefValue) else rebuilt_t
        ) == profile


def test_thermal_layer_warning_helper_gated_on_storage_heat(sample_dict: dict) -> None:
    """``_check_surface_parameters`` matches native thermal-layer consumers across storage-heat schemes."""

    def _reset_summary(cfg_obj: SUEWSConfig) -> None:
        cfg_obj._validation_summary = {
            "total_warnings": 0,
            "sites_with_issues": [],
            "issue_types": set(),
            "yaml_path": None,
            "detailed_messages": [],
            "info_messages": [],
        }

    # Under OHM (1), dz is unused and absent k/rho_cp are optional, but an explicitly
    # supplied empty rho_cp=[] is rejected by Rust (diagnostic suews_update_tsurf_dyohm)
    # and must still warn.
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    cfg = SUEWSConfig.from_dict(data)
    cfg.sites[0].properties.land_cover.paved.thermal_layers.dz = []
    _reset_summary(cfg)
    cfg._check_surface_parameters(
        cfg.sites[0].properties.land_cover.paved, "paved", "test site"
    )
    assert (
        "Missing thermal layer parameters" not in cfg._validation_summary["issue_types"]
    )

    cfg.sites[0].properties.land_cover.paved.thermal_layers.rho_cp = []
    _reset_summary(cfg)
    cfg._check_surface_parameters(
        cfg.sites[0].properties.land_cover.paved, "paved", "test site"
    )
    assert "Missing thermal layer parameters" in cfg._validation_summary["issue_types"]

    # Under STEBBS (7) on bldgs and DyOHM-building (8) on non-bldgs, surface_depth=0
    # skips even diagnostic layer-1 reads.
    cfg.model.physics.storage_heat = 7
    cfg.sites[0].properties.land_cover.bldgs.thermal_layers.rho_cp = []
    _reset_summary(cfg)
    cfg._check_surface_parameters(
        cfg.sites[0].properties.land_cover.bldgs, "bldgs", "test site"
    )
    assert (
        "Missing thermal layer parameters" not in cfg._validation_summary["issue_types"]
    )

    cfg.model.physics.storage_heat = 8
    _reset_summary(cfg)
    cfg._check_surface_parameters(
        cfg.sites[0].properties.land_cover.paved, "paved", "test site"
    )
    assert (
        "Missing thermal layer parameters" not in cfg._validation_summary["issue_types"]
    )

    # Under EHC (5), empty dz alone must warn.
    cfg.model.physics.storage_heat = 5
    cfg.sites[0].properties.land_cover.paved.thermal_layers.rho_cp = [1.0e6] * 5
    _reset_summary(cfg)
    cfg._check_surface_parameters(
        cfg.sites[0].properties.land_cover.paved, "paved", "test site"
    )
    assert "Missing thermal layer parameters" in cfg._validation_summary["issue_types"]


# =============================================================================
# 2. OHM (ohm_inc_qf) gating
# =============================================================================


@pytest.mark.parametrize("inactive_sh", [0, "observed", 5])
@pytest.mark.parametrize("relaxed_val", [None, {"value": None}, "TBD", -1])
def test_inactive_ohm_relaxes_ohm_inc_qf(
    compact_ohm_sample_dict: dict,
    spartacus_ehc_dict: dict,
    tmp_path: Path,
    inactive_sh: object,
    relaxed_val: object,
) -> None:
    """``storage_heat`` in ``{0 (Observed), 5 (EHC)}`` does not enforce ``ohm_inc_qf``."""
    data = copy.deepcopy(
        spartacus_ehc_dict if inactive_sh == 5 else compact_ohm_sample_dict
    )
    data["model"]["physics"]["storage_heat"] = inactive_sh
    data["model"]["physics"]["ohm_inc_qf"] = copy.deepcopy(relaxed_val)

    cfg = SUEWSConfig.from_dict(data)
    _assert_round_trips(cfg, tmp_path, f"ohm_inactive_{inactive_sh}")

    # Live activation to OHM (1) rejects the relaxed ohm_inc_qf.
    cfg.model.physics.storage_heat = 1
    with pytest.raises(ValueError, match="ohm_inc_qf"):
        cfg.validate_for_engine()


@pytest.mark.parametrize("active_sh", [1, 3, 6, 8])
def test_active_ohm_and_standalone_enforce_ohm_inc_qf(
    sample_dict: dict, active_sh: int
) -> None:
    """OHM-consuming storage-heat schemes and standalone ``ModelPhysics`` reject null/invalid ``ohm_inc_qf``."""
    with pytest.raises((ValidationError, ValueError)):
        ModelPhysics(ohm_inc_qf=None)

    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = active_sh
    data["model"]["physics"]["ohm_inc_qf"] = None
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(data)


# =============================================================================
# 3. SPARTACUS and vertical_layers gating
# =============================================================================


def test_inactive_spartacus_and_vertical_layers_null_preserves_facet_states(
    sample_dict: dict, tmp_path: Path
) -> None:
    """When ``storage_heat=1`` and ``net_radiation=3``, wholly null ``spartacus`` and ``vertical_layers`` round-trip and preserve roof/wall initial states."""
    data_null = copy.deepcopy(sample_dict)
    data_null["model"]["physics"]["storage_heat"] = 1
    data_null["model"]["physics"]["net_radiation"] = 3
    data_null["sites"][0]["properties"]["spartacus"] = None
    data_null["sites"][0]["properties"]["vertical_layers"] = None
    for idx, (r_st, r_soil, w_st, w_soil) in enumerate([
        (1.25, 11.0, 4.25, 44.0),
        (2.5, 22.0, 5.5, 55.0),
        (3.75, 33.0, 6.75, 66.0),
    ]):
        data_null["sites"][0]["initial_states"]["roofs"][idx]["state"] = r_st
        data_null["sites"][0]["initial_states"]["roofs"][idx]["soilstore"] = r_soil
        data_null["sites"][0]["initial_states"]["walls"][idx]["state"] = w_st
        data_null["sites"][0]["initial_states"]["walls"][idx]["soilstore"] = w_soil

    cfg_null = SUEWSConfig.from_dict(data_null)
    reloaded, rebuilt = _assert_round_trips(cfg_null, tmp_path, "spartacus_vl_null")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.spartacus is None
    assert reloaded.sites[0].properties.vertical_layers is None
    assert rebuilt.sites[0].properties.spartacus is None
    assert rebuilt.sites[0].properties.vertical_layers is None
    assert [r.state.value for r in rebuilt.sites[0].initial_states.roofs] == [
        pytest.approx(1.25),
        pytest.approx(2.5),
        pytest.approx(3.75),
    ]
    assert [r.soilstore.value for r in rebuilt.sites[0].initial_states.roofs] == [
        pytest.approx(11.0),
        pytest.approx(22.0),
        pytest.approx(33.0),
    ]
    assert [w.state.value for w in rebuilt.sites[0].initial_states.walls] == [
        pytest.approx(4.25),
        pytest.approx(5.5),
        pytest.approx(6.75),
    ]
    assert [w.soilstore.value for w in rebuilt.sites[0].initial_states.walls] == [
        pytest.approx(44.0),
        pytest.approx(55.0),
        pytest.approx(66.0),
    ]

    # Activating SPARTACUS live must fail.
    cfg_null.model.physics.net_radiation = 1003
    with pytest.raises(ValueError, match=r"spartacus|vertical_layers"):
        cfg_null.validate_for_engine()


def test_inactive_spartacus_and_vertical_layers_accept_relaxed(
    sample_dict: dict, tmp_path: Path
) -> None:
    """When ``storage_heat=1`` and ``net_radiation=3``, relaxed ``spartacus`` and ``vertical_layers`` round-trip via YAML and reject live activation."""
    # Case B: present blocks with relaxed/mismatched values round-trip via YAML,
    # pass engine YAML export, and raise explicitly on to_df_state() instead of rewriting.
    data_relaxed = copy.deepcopy(sample_dict)
    data_relaxed["model"]["physics"]["storage_heat"] = 1
    data_relaxed["model"]["physics"]["net_radiation"] = 3
    data_relaxed["sites"][0]["properties"]["spartacus"]["n_stream_sw_urban"] = None
    data_relaxed["sites"][0]["properties"]["spartacus"]["air_ext_sw"] = -5.0
    vl = data_relaxed["sites"][0]["properties"]["vertical_layers"]
    vl["nlayer"] = -1
    vl["height"] = [0.0]
    vl["building_frac"] = [0.1, 0.9]
    vl["roofs"] = None
    vl["walls"] = None

    cfg_relaxed = SUEWSConfig.from_dict(data_relaxed)
    reloaded_rel, _ = _assert_round_trips(
        cfg_relaxed, tmp_path, "spartacus_vl_relaxed", check_df_state=False
    )
    vl_rel = reloaded_rel.sites[0].properties.vertical_layers
    assert vl_rel.nlayer == -1
    assert vl_rel.height == [0.0]
    assert vl_rel.building_frac == [0.1, 0.9]
    assert vl_rel.roofs is None
    assert vl_rel.walls is None
    with pytest.raises(ValueError, match="Cannot export vertical_layers"):
        cfg_relaxed.to_df_state()

    # Case C: positive nlayer with mismatched finite height list passes while inactive,
    # and activating EHC live rejects BOTH ordinary to_yaml() AND config_to_engine_yaml().
    data_mismatch = copy.deepcopy(sample_dict)
    data_mismatch["model"]["physics"]["storage_heat"] = 1
    data_mismatch["model"]["physics"]["net_radiation"] = 3
    data_mismatch["sites"][0]["properties"]["vertical_layers"]["nlayer"] = 2
    data_mismatch["sites"][0]["properties"]["vertical_layers"]["height"] = [0.0, 10.0]
    cfg_mismatch = SUEWSConfig.from_dict(data_mismatch)
    cfg_mismatch.model.physics.storage_heat = 5
    with pytest.raises(ValueError, match="Building heights array length"):
        cfg_mismatch.to_yaml(str(tmp_path / "should_fail_ehc_geom.yml"))
    with pytest.raises(ValueError, match="Building heights array length"):
        config_to_engine_yaml(cfg_mismatch, for_file_output=False)


def _drop_last(node: dict, key: str) -> None:
    """Drop the last element of a (possibly ``{value: [...]}``-wrapped) list."""
    holder = node[key]["value"] if isinstance(node[key], dict) else node[key]
    holder.pop()


def test_inactive_short_layer_arrays_export_to_df_state_and_rebuild(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Short arrays the scheme does not read export with null slots, not an error (#2363).

    Under ``storage_heat=1`` and ``net_radiation=3`` neither EHC nor SPARTACUS
    reads ``vertical_layers`` and OHM reads no ``thermal_layers.dz``, so an
    omitted element leaves a short list that ``to_df_state`` pads with null
    and ``from_df_state`` reads back as null.
    """
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["model"]["physics"]["net_radiation"] = 3
    vl = data["sites"][0]["properties"]["vertical_layers"]
    for key in ("height", "veg_frac", "building_frac"):
        _drop_last(vl, key)
    _drop_last(
        data["sites"][0]["properties"]["land_cover"]["paved"]["thermal_layers"], "dz"
    )
    cfg = SUEWSConfig.from_dict(data)

    df_state = cfg.to_df_state()
    grid = df_state.index[0]
    assert pd.isna(df_state.loc[grid, ("height", "(3,)")])
    assert pd.isna(df_state.loc[grid, ("veg_frac", "(2,)")])
    assert pd.isna(df_state.loc[grid, ("dz_surf", "(0, 4)")])

    _, rebuilt = _assert_round_trips(cfg, tmp_path, "short_inactive_layers")
    assert rebuilt is not None
    props = rebuilt.sites[0].properties
    veg_frac = props.vertical_layers.veg_frac
    veg_frac = veg_frac.value if isinstance(veg_frac, RefValue) else veg_frac
    assert veg_frac[-1] is None
    dz = props.land_cover.paved.thermal_layers.dz
    dz = dz.value if isinstance(dz, RefValue) else dz
    assert dz[-1] is None


def test_read_short_layer_arrays_refuse_df_state_export_with_value_error(
    sample_dict: dict, spartacus_ehc_dict: dict
) -> None:
    """A short array the scheme reads is refused with a ValueError naming it, never an IndexError."""
    # OHM still reads the supplied first-layer k (the Ts_*_dyohm diagnostic),
    # and a short list cannot say which layer is missing. The data model now
    # refuses it at load (#2480) before the export would; either way it is a
    # ValueError naming the field.
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["model"]["physics"]["net_radiation"] = 3
    _drop_last(
        data["sites"][0]["properties"]["land_cover"]["grass"]["thermal_layers"], "k"
    )
    with pytest.raises(ValueError, match=r"thermal_layers\.k"):
        SUEWSConfig.from_dict(data).to_df_state()

    # SPARTACUS reads the vegetation arrays; the data model may refuse the
    # short list before the export does, but either way it is a ValueError
    # naming the field.
    data = copy.deepcopy(spartacus_ehc_dict)
    _drop_last(data["sites"][0]["properties"]["vertical_layers"], "veg_frac")
    with pytest.raises(ValueError, match=r"veg_frac"):
        SUEWSConfig.from_dict(data).to_df_state()

    # Standalone export knows no scheme and stays strict.
    layers = ThermalLayers(dz=[0.1, 0.1, 0.1, 0.1], k=[1.0] * 5, rho_cp=[1.0e6] * 5)
    with pytest.raises(ValueError, match=r"thermal_layers\.dz \(length 4\)"):
        layers.to_df_state(1, 0, "paved")

    # A wrapped null is not an unset field: it is refused where read rather
    # than replaced by the placeholder values an unset field exports.
    null_k = ThermalLayers(dz=[0.1] * 5, k={"value": None}, rho_cp=[1.0e6] * 5)
    with pytest.raises(ValueError, match=r"null thermal_layers\.k"):
        null_k.to_df_state(1, 0, "paved")


def test_df_state_nan_in_read_thermal_layer_still_refused_on_import(
    sample_dict: dict,
) -> None:
    """``from_df_state`` reads NaN back as null only for thermal-layer fields the scheme leaves unread.

    Under ``storage_heat=1`` OHM reads the supplied ``k``/``rho_cp`` (first-layer
    diagnostic) but no ``dz``: a NaN ``dz`` slot loads as null, while a NaN
    ``k`` slot is still refused by ``validate_finite_properties``, as it is on a
    standalone import that knows no scheme.
    """
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["model"]["physics"]["net_radiation"] = 3
    df_state = SUEWSConfig.from_dict(data).to_df_state()
    grid = df_state.index[0]
    paved_idx = 0

    df_unread = df_state.copy()
    df_unread.loc[grid, ("dz_surf", f"({paved_idx}, 2)")] = float("nan")
    rebuilt = SUEWSConfig.from_df_state(df_unread)
    dz = rebuilt.sites[0].properties.land_cover.paved.thermal_layers.dz
    dz = dz.value if isinstance(dz, RefValue) else dz
    assert dz[2] is None

    df_read = df_state.copy()
    df_read.loc[grid, ("k_surf", f"({paved_idx}, 2)")] = float("nan")
    with pytest.raises(ValueError, match="must be finite"):
        SUEWSConfig.from_df_state(df_read)

    # Standalone import: no scheme context, so every field counts as read.
    with pytest.raises(ValueError, match="must be finite"):
        ThermalLayers.from_df_state(df_unread, grid, paved_idx, "paved")
    with pytest.raises(ValueError, match="must be finite"):
        ThermalLayers.from_df_state(df_read, grid, paved_idx, "paved")


def test_df_state_nan_in_ehc_thermal_layers_still_refused_on_import(
    spartacus_ehc_dict: dict,
) -> None:
    """Under EHC with SPARTACUS every land-cover and facet thermal-layer field is read.

    A NaN ``dz`` slot therefore stays NaN on ``from_df_state`` and is refused,
    both on a land-cover surface and on an active roof facet.
    """
    df_state = SUEWSConfig.from_dict(copy.deepcopy(spartacus_ehc_dict)).to_df_state()
    grid = df_state.index[0]
    for column in (("dz_surf", "(0, 2)"), ("dz_roof", "(0, 2)")):
        assert column in df_state.columns
        df_nan = df_state.copy()
        df_nan.loc[grid, column] = float("nan")
        with pytest.raises(ValueError, match="must be finite"):
            SUEWSConfig.from_df_state(df_nan)


def test_inactive_facet_thermal_layers_and_standalone_deprecation_attribution(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Inactive facet ``thermal_layers=None`` round-trips losslessly, and cross-facet warnings point to caller."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["model"]["physics"]["net_radiation"] = 3
    data["sites"][0]["properties"]["vertical_layers"]["roofs"][0]["thermal_layers"] = (
        None
    )
    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "facet_thermal_null")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.vertical_layers.roofs[0].thermal_layers is None
    assert rebuilt.sites[0].properties.vertical_layers.roofs[0].thermal_layers is None

    # Standalone models stay strict.
    with pytest.raises((ValidationError, ValueError)):
        SPARTACUSParams(n_stream_sw_urban=None)
    with pytest.raises((ValidationError, ValueError)):
        VerticalLayers(nlayer=-1)
    with pytest.raises((ValidationError, ValueError)):
        RoofLayer(alb=-0.5)
    with pytest.raises((ValidationError, ValueError)):
        WallLayer(emis=2.0)

    # Cross-facet deprecation warnings must attribute to the caller line, not surface.py.
    with warnings.catch_warnings(record=True) as caught_init:
        warnings.simplefilter("always")
        RoofLayer(wall_specular_frac=0.5)  # caller line check
    dep_init = [w for w in caught_init if issubclass(w.category, DeprecationWarning)]
    assert len(dep_init) == 1
    assert Path(dep_init[0].filename).resolve() == Path(__file__).resolve()

    with warnings.catch_warnings(record=True) as caught_val:
        warnings.simplefilter("always")
        WallLayer.model_validate({"roof_albedo_dir_mult_fact": 1.2})
    dep_val = [w for w in caught_val if issubclass(w.category, DeprecationWarning)]
    assert len(dep_val) == 1
    assert Path(dep_val[0].filename).resolve() == Path(__file__).resolve()


def test_inactive_facet_optical_bare_null_roundtrip_and_live_activation(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Bare-null facet optical scalars survive ``df_state`` as ``None`` and fail on live SPARTACUS activation."""
    data_opt = copy.deepcopy(sample_dict)
    data_opt["model"]["physics"]["storage_heat"] = 1
    data_opt["model"]["physics"]["net_radiation"] = 3
    data_opt["sites"][0]["properties"]["vertical_layers"]["roofs"][0][
        "roof_albedo_dir_mult_fact"
    ] = None
    data_opt["sites"][0]["properties"]["vertical_layers"]["walls"][0][
        "wall_specular_frac"
    ] = None

    cfg_opt = SUEWSConfig.from_dict(data_opt)
    reloaded_opt, rebuilt_opt = _assert_round_trips(
        cfg_opt, tmp_path, "facet_optical_null"
    )
    assert rebuilt_opt is not None
    assert (
        reloaded_opt
        .sites[0]
        .properties.vertical_layers.roofs[0]
        .roof_albedo_dir_mult_fact
        is None
    )
    assert (
        reloaded_opt.sites[0].properties.vertical_layers.walls[0].wall_specular_frac
        is None
    )
    assert (
        rebuilt_opt
        .sites[0]
        .properties.vertical_layers.roofs[0]
        .roof_albedo_dir_mult_fact
        is None
    )
    assert (
        rebuilt_opt.sites[0].properties.vertical_layers.walls[0].wall_specular_frac
        is None
    )

    # Activating SPARTACUS live on the df_state-rebuilt config must reject BOTH null optical fields.
    rebuilt_roof = copy.deepcopy(rebuilt_opt)
    rebuilt_roof.sites[0].properties.vertical_layers.walls[0].wall_specular_frac = 0.0
    rebuilt_roof.model.physics.net_radiation = 1003
    with pytest.raises(ValueError, match="roof_albedo_dir_mult_fact"):
        rebuilt_roof.validate_for_engine()

    rebuilt_wall = copy.deepcopy(rebuilt_opt)
    rebuilt_wall.sites[0].properties.vertical_layers.roofs[
        0
    ].roof_albedo_dir_mult_fact = 1.0
    rebuilt_wall.model.physics.net_radiation = 1003
    with pytest.raises(ValueError, match="wall_specular_frac"):
        rebuilt_wall.validate_for_engine()


def test_spartacus_without_ehc_preserves_null_facet_thermal_layers_and_live_replace(
    spartacus_ehc_dict: dict, tmp_path: Path
) -> None:
    """With SPARTACUS on (``net_radiation=1003``) and EHC off (``storage_heat=7``), facet ``thermal_layers=None`` round-trips and supports live block replacement."""
    data = copy.deepcopy(spartacus_ehc_dict)
    data["model"]["physics"]["storage_heat"] = 7
    data["model"]["physics"]["net_radiation"] = 1003
    data["sites"][0]["properties"]["vertical_layers"]["roofs"][0]["thermal_layers"] = (
        None
    )
    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "spartacus_no_ehc_thermal")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.vertical_layers.roofs[0].thermal_layers is None
    assert rebuilt.sites[0].properties.vertical_layers.roofs[0].thermal_layers is None

    # Whole-block live replacement of vertical_layers must propagate _EHC_ACTIVE_CONTEXT=False.
    vl_replacement = copy.deepcopy(data["sites"][0]["properties"]["vertical_layers"])
    vl_replacement["walls"][0]["thermal_layers"] = None
    cfg.sites[0].properties.vertical_layers = vl_replacement
    assert cfg.sites[0].properties.vertical_layers.walls[0].thermal_layers is None


def test_inactive_vertical_layers_all_null_lists_yaml_ok_df_state_raises(
    sample_dict: dict, tmp_path: Path
) -> None:
    """All-null vertical-layer lists preserve list shape via YAML and raise explicitly on ``to_df_state()``."""
    for field_name, null_list in (
        ("veg_frac", [None, None, None]),
        ("height", [None] * 4),
    ):
        data = copy.deepcopy(sample_dict)
        data["model"]["physics"]["storage_heat"] = 1
        data["model"]["physics"]["net_radiation"] = 3
        data["sites"][0]["properties"]["vertical_layers"][field_name] = null_list
        cfg = SUEWSConfig.from_dict(data)
        reloaded, _ = _assert_round_trips(
            cfg, tmp_path, f"vl_all_null_{field_name}", check_df_state=False
        )
        raw_val = getattr(reloaded.sites[0].properties.vertical_layers, field_name)
        assert (
            raw_val.value if isinstance(raw_val, RefValue) else raw_val
        ) == null_list
        with pytest.raises(ValueError, match="all-null"):
            cfg.to_df_state()


def test_vertical_layers_and_initial_states_facet_list_replacement_rebinds_children(
    sample_dict: dict, spartacus_ehc_dict: dict
) -> None:
    """Replacing ``roofs``/``walls`` lists rebinds standalone and transplanted children to the receiving config."""
    data_inactive = copy.deepcopy(sample_dict)
    data_inactive["model"]["physics"]["storage_heat"] = 1
    data_inactive["model"]["physics"]["net_radiation"] = 3
    cfg_inactive = SUEWSConfig.from_dict(data_inactive)

    # Donor config with SPARTACUS + EHC active.
    cfg_donor = SUEWSConfig.from_dict(copy.deepcopy(spartacus_ehc_dict))
    transplanted_roof = copy.deepcopy(
        cfg_donor.sites[0].properties.vertical_layers.roofs[0]
    )
    transplanted_roof._sync_facet_validation_state(
        spartacus_active=True, ehc_active=True, config=cfg_donor
    )

    # Replace roofs with standalone and transplanted RoofLayer instances.
    vl = cfg_inactive.sites[0].properties.vertical_layers
    vl.roofs = [RoofLayer(), transplanted_roof, RoofLayer()]
    vl.roofs[0].alb = None
    vl.roofs[1].alb = None
    vl.roofs[1].alb = RefValue(0.2)
    vl.roofs[1].alb.value = None
    assert vl.roofs[0].alb is None
    assert vl.roofs[1].alb.value is None

    # Activating SPARTACUS on the receiving config must reject the rebound roofs.
    cfg_inactive.model.physics.net_radiation = 1003
    with pytest.raises(ValueError, match="alb"):
        cfg_inactive.validate_for_engine()

    # InitialStates.roofs list replacement also rebinds SurfaceInitialState children.
    cfg_init = SUEWSConfig.from_dict(copy.deepcopy(data_inactive))
    cfg_init.sites[0].initial_states.roofs = [
        SurfaceInitialState(),
        SurfaceInitialState(),
        SurfaceInitialState(),
    ]
    cfg_init.sites[0].initial_states.roofs[0].temperature = None
    assert cfg_init.sites[0].initial_states.roofs[0].temperature is None
    cfg_init.model.physics.storage_heat = 5
    cfg_init.model.physics.net_radiation = 1003
    with pytest.raises(ValueError, match="temperature"):
        cfg_init.validate_for_engine()


def test_inactive_vertical_layers_relaxed_ndepth_yaml_and_df_state_contract(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Relaxed inactive ``ndepth`` (``None`` or ``-1``) round-trips via YAML and raises explicitly on ``to_df_state()``."""
    for relaxed_ndepth in (None, -1):
        data = copy.deepcopy(sample_dict)
        data["model"]["physics"]["storage_heat"] = 1
        data["model"]["physics"]["net_radiation"] = 3
        data["sites"][0]["properties"]["vertical_layers"]["ndepth"] = relaxed_ndepth
        cfg = SUEWSConfig.from_dict(data)
        reloaded, _ = _assert_round_trips(
            cfg, tmp_path, f"vl_ndepth_{relaxed_ndepth}", check_df_state=False
        )
        assert reloaded.sites[0].properties.vertical_layers.ndepth == relaxed_ndepth
        with pytest.raises(ValueError, match="ndepth"):
            cfg.to_df_state()


def test_lumped_ehc_requires_building_geometry_but_relaxes_spartacus_facets(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Lumped EHC (``storage_heat=5, net_radiation=3``) checks geometry lengths but relaxes ``spartacus`` and ``roofs``/``walls``."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 5
    data["model"]["physics"]["net_radiation"] = 3
    data["sites"][0]["properties"]["spartacus"] = None
    vl = data["sites"][0]["properties"]["vertical_layers"]
    vl["roofs"] = None
    vl["walls"] = None
    vl["veg_frac"] = None

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "lumped_ehc")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.vertical_layers.roofs is None
    assert reloaded.sites[0].properties.vertical_layers.walls is None
    assert reloaded.sites[0].properties.vertical_layers.veg_frac is None
    assert rebuilt.sites[0].properties.vertical_layers.roofs is None
    assert rebuilt.sites[0].properties.vertical_layers.walls is None
    assert rebuilt.sites[0].properties.vertical_layers.veg_frac is None

    # Mismatched height length still fails under lumped EHC.
    data_bad = copy.deepcopy(data)
    data_bad["sites"][0]["properties"]["vertical_layers"]["height"] = [0.0, 10.0]
    with pytest.raises(
        (ValidationError, ValueError), match="Building heights array length"
    ):
        SUEWSConfig.from_dict(data_bad)


def test_active_spartacus_enforces_facets_and_params(spartacus_ehc_dict: dict) -> None:
    """Active SPARTACUS (``net_radiation=1003``) rejects null/out-of-range ``spartacus`` and facet lengths."""
    data_sp = copy.deepcopy(spartacus_ehc_dict)
    data_sp["sites"][0]["properties"]["spartacus"] = None
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(data_sp)

    data_roofs = copy.deepcopy(spartacus_ehc_dict)
    data_roofs["sites"][0]["properties"]["vertical_layers"]["roofs"] = data_roofs[
        "sites"
    ][0]["properties"]["vertical_layers"]["roofs"][:1]
    with pytest.raises((ValidationError, ValueError), match="Roof layers count"):
        SUEWSConfig.from_dict(data_roofs)


# =============================================================================
# 4. Hourly profiles & anthropogenic / irrigation / snow gating
# =============================================================================


def test_inactive_emissions_relaxes_profiles_co2_and_popdens(
    sample_dict: dict, tmp_path: Path
) -> None:
    """``emissions == 0`` relaxes ``co2``, ``popdensnighttime``, and all anthropogenic hourly profiles."""
    # Case A: df_state-representable inactive forms (None profile + populated-day/None-day profile)
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = 0
    anthro = data["sites"][0]["properties"]["anthropogenic_emissions"]
    anthro["heat"]["popdensnighttime"] = None
    anthro["heat"]["ahprof_24hr"] = None
    anthro["heat"]["popprof_24hr"] = {
        "working_day": {str(h): 9.9 for h in range(1, 25)},
        "holiday": None,
    }
    anthro["co2"] = None

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "emissions_zero")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.anthropogenic_emissions.co2 is None
    assert rebuilt.sites[0].properties.anthropogenic_emissions.co2 is None
    assert (
        reloaded.sites[0].properties.anthropogenic_emissions.heat.popdensnighttime
        is None
    )
    assert (
        rebuilt.sites[0].properties.anthropogenic_emissions.heat.popdensnighttime
        is None
    )
    assert rebuilt.sites[0].properties.anthropogenic_emissions.heat.ahprof_24hr is None
    rebuilt_pop = rebuilt.sites[0].properties.anthropogenic_emissions.heat.popprof_24hr
    assert rebuilt_pop is not None
    assert rebuilt_pop.working_day["1"] == pytest.approx(9.9)
    assert rebuilt_pop.holiday is None
    rebuilt_active = copy.deepcopy(rebuilt)
    rebuilt_active.model.physics.emissions = 2
    with pytest.raises(ValueError, match="co2"):
        rebuilt_active.validate_scheme_gated_parameters()
    with pytest.raises(ValueError, match=r"co2|ahprof_24hr|popprof_24hr"):
        rebuilt_active.validate_for_engine()

    # Case B: empty-day mapping {"working_day": {}, "holiday": None} preserves shape via YAML
    # and raises explicitly on to_df_state() instead of collapsing to None.
    data_empty = copy.deepcopy(data)
    data_empty["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "ahprof_24hr"
    ] = {"working_day": {}, "holiday": None}
    cfg_empty = SUEWSConfig.from_dict(data_empty)
    reloaded_empty, _ = _assert_round_trips(
        cfg_empty, tmp_path, "emissions_zero_empty_day", check_df_state=False
    )
    assert (
        reloaded_empty.sites[
            0
        ].properties.anthropogenic_emissions.heat.ahprof_24hr.working_day
        == {}
    )
    assert (
        reloaded_empty.sites[
            0
        ].properties.anthropogenic_emissions.heat.ahprof_24hr.holiday
        is None
    )
    with pytest.raises(ValueError, match=r"incomplete ahprof_24hr\.working_day"):
        cfg_empty.to_df_state()

    # Engine YAML omits incomplete/out-of-range inactive profiles so Rust #2043 stays clean.
    engine_doc = _load_yaml(config_to_engine_yaml(cfg_empty, for_file_output=False))
    heat_out = engine_doc["sites"][0]["properties"]["anthropogenic_emissions"]["heat"]
    assert "ahprof_24hr" not in heat_out
    assert "popprof_24hr" not in heat_out

    # Warning helpers skip CO2 and biogenic CO2 when emissions == 0.
    assert (
        "Missing CO2 emission parameters" not in cfg._validation_summary["issue_types"]
    )
    assert "Missing vegetation parameters" not in cfg._validation_summary["issue_types"]

    # Standalone models stay strict.
    with pytest.raises((ValidationError, ValueError)):
        AnthropogenicEmissions(co2=None)
    with pytest.raises((ValidationError, ValueError)):
        AnthropogenicHeat(popdensnighttime=-1.0)
    with pytest.raises((ValidationError, ValueError)):
        CO2Params(fraction_fossil_fuel_heating=2.0)


def test_inactive_empty_hourly_profile_block_preserves_defaults(
    sample_dict: dict,
) -> None:
    """Empty hourly profile block ``{}`` keeps full 24-hour defaults when inactive and stays valid upon live activation."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = 0
    data["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "ahprof_24hr"
    ] = {}
    data["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "popprof_24hr"
    ] = {}

    cfg = SUEWSConfig.from_dict(data)
    heat = cfg.sites[0].properties.anthropogenic_emissions.heat
    assert len(heat.ahprof_24hr.working_day) == 24
    assert len(heat.ahprof_24hr.holiday) == 24
    assert len(heat.popprof_24hr.working_day) == 24
    assert len(heat.popprof_24hr.holiday) == 24

    cfg.model.physics.emissions = 2
    cfg.validate_for_engine()


def test_inactive_profile_single_missing_day_roundtrip_and_live_activation(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Missing ``holiday=None`` with valid ``working_day`` survives ``df_state`` as ``None`` and fails on live activation."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = 0
    data["sites"][0]["properties"]["anthropogenic_emissions"]["heat"][
        "popprof_24hr"
    ] = {
        "working_day": {str(h): 1.0 for h in range(1, 25)},
        "holiday": None,
    }

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "popprof_missing_holiday")
    assert rebuilt is not None
    assert (
        reloaded.sites[0].properties.anthropogenic_emissions.heat.popprof_24hr.holiday
        is None
    )
    rebuilt_prof = rebuilt.sites[0].properties.anthropogenic_emissions.heat.popprof_24hr
    assert rebuilt_prof is not None
    assert rebuilt_prof.holiday is None
    assert rebuilt_prof.working_day["1"] == pytest.approx(1.0)
    assert rebuilt_prof.working_day["24"] == pytest.approx(1.0)

    # With all other fields valid, activating emissions live must reject popprof_24hr.holiday.
    rebuilt.model.physics.emissions = 2
    with pytest.raises(ValueError, match=r"popprof_24hr\.holiday"):
        rebuilt.validate_for_engine()


def test_live_replacement_of_anthropogenic_emissions_and_irrigation_blocks(
    sample_dict: dict,
) -> None:
    """Replacing ``anthropogenic_emissions`` or ``irrigation`` on ``SiteProperties`` preserves config scheme context and rebinds children."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = 0
    data["model"]["physics"]["water_use"] = 1
    cfg = SUEWSConfig.from_dict(data)
    props = cfg.sites[0].properties

    # Dict replacement with inactive co2=None succeeds under emissions=0.
    props.anthropogenic_emissions = {"co2": None}
    assert props.anthropogenic_emissions.co2 is None

    # Model-instance replacement binds both parent and heat/co2 children.
    props.anthropogenic_emissions = AnthropogenicEmissions()
    props.anthropogenic_emissions.co2 = None
    props.anthropogenic_emissions.heat.popdensnighttime = None
    assert props.anthropogenic_emissions.co2 is None
    assert props.anthropogenic_emissions.heat.popdensnighttime is None

    # Dict and instance replacement for irrigation under water_use=1.
    props.irrigation = {"faut": None, "wuprofa_24hr": None}
    assert props.irrigation.faut is None
    assert props.irrigation.wuprofa_24hr is None

    props.irrigation = IrrigationParams()
    props.irrigation.faut = None
    assert props.irrigation.faut is None
    # Observed water use reads the internal share, so the handoff requires it
    # (gh#2309); supply it so the check below isolates the emissions activation.
    props.irrigation.internalwateruse_h = 0.0

    # Live activation rejects relaxed values on the replaced blocks.
    cfg.model.physics.emissions = 2
    with pytest.raises(ValueError, match=r"co2|popdensnighttime"):
        cfg.validate_for_engine()


def test_standalone_emissions_from_df_state_when_emissions_disabled(
    sample_dict: dict,
) -> None:
    """Standalone ``AnthropogenicEmissions``, ``AnthropogenicHeat``, and ``CO2Params`` ``from_df_state`` honour ``emissionsmethod == 0``."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = 0
    anthro = data["sites"][0]["properties"]["anthropogenic_emissions"]
    anthro["heat"]["popdensnighttime"] = None
    anthro["co2"] = None

    cfg = SUEWSConfig.from_dict(data)
    df_null_co2 = cfg.to_df_state()
    grid_id = df_null_co2.index[0]

    rebuilt_anthro = AnthropogenicEmissions.from_df_state(df_null_co2, grid_id)
    assert rebuilt_anthro.heat.popdensnighttime is None
    assert rebuilt_anthro.co2 is None

    rebuilt_heat = AnthropogenicHeat.from_df_state(df_null_co2, grid_id)
    assert rebuilt_heat.popdensnighttime is None
    assert CO2Params.from_df_state(df_null_co2, grid_id) is None

    # Present CO2 block with relaxed inactive fraction also reconstructs standalone.
    data_co2 = copy.deepcopy(sample_dict)
    data_co2["model"]["physics"]["emissions"] = 0
    data_co2["sites"][0]["properties"]["anthropogenic_emissions"]["co2"][
        "fraction_fossil_fuel_heating"
    ] = 2.5
    df_relaxed_co2 = SUEWSConfig.from_dict(data_co2).to_df_state()
    rebuilt_co2 = CO2Params.from_df_state(df_relaxed_co2, df_relaxed_co2.index[0])
    assert rebuilt_co2 is not None
    assert rebuilt_co2.fraction_fossil_fuel_heating.value == pytest.approx(2.5)


def test_emissions_1_to_6_keeps_co2_profiles_active(sample_dict: dict) -> None:
    """``emissions=2`` still reads CO2 profiles in Fortran and must reject null/invalid CO2 fields."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = 2
    data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"] = None
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(data)


def test_inactive_day_night_df_state_sentinel_and_non_finite_handling(
    sample_dict: dict,
) -> None:
    """Inactive day/night decoder converts only exact ``-999.0`` to ``None``, rejects ``+/-inf``, and preserves ``-1000.0``."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = 0
    cfg = SUEWSConfig.from_dict(data)
    base_df = cfg.to_df_state()
    grid_id = base_df.index[0]

    # Exact -999.0 (SUEWS_MISSING) maps to None; finite -1000.0 stays -1000.0.
    df_sentinel = base_df.copy()
    df_sentinel.loc[grid_id, ("popprof_24hr", "(0, 0)")] = -999.0
    df_sentinel.loc[grid_id, ("popprof_24hr", "(1, 0)")] = -1000.0
    rebuilt = SUEWSConfig.from_df_state(df_sentinel)
    wd = rebuilt.sites[
        0
    ].properties.anthropogenic_emissions.heat.popprof_24hr.working_day
    assert wd["1"] is None
    assert wd["2"] == pytest.approx(-1000.0)

    # -inf and +inf must be rejected even when emissions == 0.
    for bad_inf in (float("-inf"), float("inf")):
        df_inf = base_df.copy()
        df_inf.loc[grid_id, ("popprof_24hr", "(0, 0)")] = bad_inf
        with pytest.raises(ValueError, match="non-finite"):
            SUEWSConfig.from_df_state(df_inf)


def test_inactive_irrigation_relaxes_faut_and_profiles(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Non-modelled irrigation (``water_use=1`` or all ``daywat=0``) relaxes ``faut`` and ``wuprof*_24hr``."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["water_use"] = 1
    irr = data["sites"][0]["properties"]["irrigation"]
    irr["faut"] = None
    irr["wuprofa_24hr"] = None
    irr["wuprofm_24hr"] = None

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "irrigation_inactive")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.irrigation.faut is None
    assert reloaded.sites[0].properties.irrigation.wuprofa_24hr is None
    assert rebuilt.sites[0].properties.irrigation.faut is None
    assert rebuilt.sites[0].properties.irrigation.wuprofa_24hr is None
    assert rebuilt.sites[0].properties.irrigation.wuprofm_24hr is None

    # Empty-day mapping preserves shape via YAML and raises explicitly on to_df_state().
    data_empty = copy.deepcopy(data)
    data_empty["sites"][0]["properties"]["irrigation"]["wuprofm_24hr"] = {
        "working_day": {},
        "holiday": None,
    }
    cfg_empty = SUEWSConfig.from_dict(data_empty)
    reloaded_empty, _ = _assert_round_trips(
        cfg_empty, tmp_path, "irrigation_inactive_empty_day", check_df_state=False
    )
    assert reloaded_empty.sites[0].properties.irrigation.wuprofm_24hr.working_day == {}
    with pytest.raises(ValueError, match=r"incomplete wuprofm_24hr\.working_day"):
        cfg_empty.to_df_state()

    # Activating modelled irrigation live (water_use=0 with active daywat) rejects them.
    cfg.model.physics.water_use = 0
    cfg.sites[0].properties.irrigation.daywat.monday = 1.0
    with pytest.raises(ValueError, match=r"faut|wuprofa_24hr|wuprofm_24hr"):
        cfg.validate_for_engine()

    # Standalone IrrigationParams stays strict.
    with pytest.raises((ValidationError, ValueError)):
        IrrigationParams(faut=2.0)


def test_inactive_snow_relaxes_snow_profile_24hr(
    sample_dict: dict, tmp_path: Path
) -> None:
    """``snow_use == 0`` relaxes empty or null ``snow.snow_profile_24hr``."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"].pop("snow", None)
    data["model"]["physics"]["snow_use"] = 0
    data["sites"][0]["properties"]["snow"]["snow_profile_24hr"] = {
        "working_day": {},
        "holiday": None,
    }

    cfg = SUEWSConfig.from_dict(data)
    reloaded, _ = _assert_round_trips(
        cfg, tmp_path, "snow_profile_inactive", check_df_state=False
    )
    assert reloaded.sites[0].properties.snow.snow_profile_24hr.working_day == {}
    assert reloaded.sites[0].properties.snow.snow_profile_24hr.holiday is None
    with pytest.raises(ValueError, match=r"incomplete snowprof_24hr\.working_day"):
        cfg.to_df_state()

    # Assigning None round-trips cleanly through both YAML and df_state.
    cfg_none = copy.deepcopy(cfg)
    cfg_none.sites[0].properties.snow.snow_profile_24hr = None
    _, rebuilt_none = _assert_round_trips(cfg_none, tmp_path, "snow_profile_none")
    assert rebuilt_none is not None
    assert rebuilt_none.sites[0].properties.snow.snow_profile_24hr is None

    # Assigning a complete mapping to snow_profile_24hr while snow is off must
    # normalise to HourlyProfile and preserve all 48 values through df_state.
    full_map = {
        "working_day": {str(h): float(h) * 0.01 for h in range(1, 25)},
        "holiday": {str(h): float(h) * 0.02 for h in range(1, 25)},
    }
    cfg_map = copy.deepcopy(cfg)
    cfg_map.sites[0].properties.snow.snow_profile_24hr = full_map
    _, rebuilt_map = _assert_round_trips(cfg_map, tmp_path, "snow_profile_map_assign")
    assert rebuilt_map is not None
    assert rebuilt_map.sites[0].properties.snow.snow_profile_24hr.working_day[
        "24"
    ] == pytest.approx(0.24)
    assert rebuilt_map.sites[0].properties.snow.snow_profile_24hr.holiday[
        "24"
    ] == pytest.approx(0.48)

    # Shared df_state profile exporter must reject non-HourlyProfile mappings explicitly.
    with pytest.raises(TypeError, match="HourlyProfile"):
        _hourly_profile_to_df_state_cols(full_map, 1, "snowprof_24hr")  # type: ignore[arg-type]

    # Enabling snow live must fail on the empty/null snow_profile_24hr.
    cfg.model.physics.snow_use = 1
    with pytest.raises(ValueError, match="snow_profile_24hr"):
        cfg.validate_for_engine()


def test_pure_water_snow_enabled_omits_inactive_snow_profile_in_engine_yaml(
    sample_dict: dict, tmp_path: Path
) -> None:
    """Pure-water site with ``snow_use=1`` omits empty ``snow_profile_24hr`` from engine YAML so Rust accepts it."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"].pop("snow", None)
    data["model"]["physics"]["snow_use"] = 1
    lc = data["sites"][0]["properties"]["land_cover"]
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
        lc[surf]["sfr"] = 0.0
    lc["water"]["sfr"] = 1.0
    data["sites"][0]["properties"]["snow"]["snow_profile_24hr"] = {
        "working_day": {},
        "holiday": None,
    }
    cfg = SUEWSConfig.from_dict(data)
    _, _, engine_yaml = _assert_round_trips_with_engine_yaml(
        cfg, tmp_path, "pure_water_snow_on", check_df_state=False
    )
    engine_doc = _load_yaml(engine_yaml)
    assert "snow_profile_24hr" not in engine_doc["sites"][0]["properties"]["snow"]


# =============================================================================
# 5. Site required blocks, generic leaf checkers, and LAI warnings
# =============================================================================


def test_site_scalars_gated_on_owning_schemes(
    sample_dict: dict, tmp_path: Path
) -> None:
    """``z0m_in``/``zdm_in``, ``narp_trans_site``, ``lambda_c``, and RSL fields gate on owning schemes."""
    # Case A: RST (rsl=1) + mom=2 + nrad=0 + OHM=1 -> z0m_in/zdm_in, narp_trans_site, lambda_c inactive
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["roughness_length_momentum"] = 2
    data["model"]["physics"]["roughness_sublayer"] = 1
    data["model"]["physics"]["net_radiation"] = 0
    data["model"]["physics"]["storage_heat"] = 1
    props = data["sites"][0]["properties"]
    props["z0m_in"] = 5.0
    props["zdm_in"] = 1.0  # z0m_in >= zdm_in permitted while roughness_in is inactive
    props["narp_trans_site"] = None
    props["lambda_c"] = None

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "site_scalars_inactive")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.narp_trans_site is None
    assert reloaded.sites[0].properties.lambda_c is None
    assert rebuilt.sites[0].properties.narp_trans_site is None
    assert rebuilt.sites[0].properties.lambda_c is None

    # Case B: MOST (rsl=0) -> n_buildings and h_std inactive (RSL_cal_prms never executes)
    data_most = copy.deepcopy(sample_dict)
    data_most["model"]["physics"]["roughness_sublayer"] = 0
    data_most["sites"][0]["properties"]["n_buildings"] = None
    data_most["sites"][0]["properties"]["h_std"] = None
    cfg_most = SUEWSConfig.from_dict(data_most)
    reloaded_most, rebuilt_most = _assert_round_trips(
        cfg_most, tmp_path, "site_rsl_most_inactive"
    )
    assert rebuilt_most is not None
    assert reloaded_most.sites[0].properties.n_buildings is None
    assert reloaded_most.sites[0].properties.h_std is None
    assert rebuilt_most.sites[0].properties.n_buildings is None
    assert rebuilt_most.sites[0].properties.h_std is None

    # Standalone SiteProperties keeps strict checks.
    with pytest.raises((ValidationError, ValueError)):
        SiteProperties(z0m_in=-1.0)
    with pytest.raises((ValidationError, ValueError)):
        SiteProperties(runofftowater=2.0)
    with pytest.raises((ValidationError, ValueError)):
        SiteProperties(narp_trans_site=None)

    # Activating each owning scheme live triggers its exact validation.
    cfg_rough = copy.deepcopy(cfg)
    cfg_rough.model.physics.roughness_length_momentum = 1
    with pytest.raises(ValueError, match="z0m_in"):
        cfg_rough.validate_for_engine()

    cfg_dyohm = copy.deepcopy(cfg)
    cfg_dyohm.model.physics.storage_heat = 6
    with pytest.raises(ValueError, match="lambda_c"):
        cfg_dyohm.validate_for_engine()

    cfg_rsl = copy.deepcopy(cfg_most)
    cfg_rsl.model.physics.roughness_sublayer = 1
    with pytest.raises(ValueError, match=r"n_buildings|h_std"):
        cfg_rsl.validate_for_engine()


def test_narp_trans_site_inactive_across_supported_radiation_methods(
    sample_dict: dict, tmp_path: Path
) -> None:
    """``narp_trans_site`` stays relaxed across supported ``net_radiation`` methods while rejecting malformed inputs."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["net_radiation"] = 0
    data["sites"][0]["properties"]["narp_trans_site"] = None
    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "narp_inactive_nrad0")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.narp_trans_site is None
    assert rebuilt.sites[0].properties.narp_trans_site is None

    # Switching to net_radiation=3 remains valid (Fortran only reads narp_trans_site
    # under ldown_option == 4 or 5, matching yaml_config.rs).
    cfg.model.physics.net_radiation = 3
    cfg.validate_for_engine()

    data_bad = copy.deepcopy(sample_dict)
    data_bad["model"]["physics"]["net_radiation"] = 3
    data_bad["sites"][0]["properties"]["narp_trans_site"] = "TBD"
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(data_bad)


def test_surface_fraction_gated_site_fields(sample_dict: dict, tmp_path: Path) -> None:
    """Pure-water sites relax ``pipecapacity`` and ``runofftowater``, while ``conductance`` stays required."""
    data = copy.deepcopy(sample_dict)
    lc = data["sites"][0]["properties"]["land_cover"]
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
        lc[surf]["sfr"] = 0.0
    lc["water"]["sfr"] = 1.0
    data["sites"][0]["properties"]["pipecapacity"] = None
    data["sites"][0]["properties"]["runofftowater"] = None

    cfg = SUEWSConfig.from_dict(data)
    reloaded, rebuilt = _assert_round_trips(cfg, tmp_path, "pure_water_site")
    assert rebuilt is not None
    assert reloaded.sites[0].properties.pipecapacity is None
    assert reloaded.sites[0].properties.runofftowater is None
    assert rebuilt.sites[0].properties.pipecapacity is None
    assert rebuilt.sites[0].properties.runofftowater is None

    # conductance remains unconditionally required because Fortran update_debug_info /
    # SurfaceResistance and Rust apply_conductance_overrides read it regardless of sfr.
    data_no_cond = copy.deepcopy(data)
    data_no_cond["sites"][0]["properties"]["conductance"] = None
    with pytest.raises((ValidationError, ValueError)):
        SUEWSConfig.from_dict(data_no_cond)


def test_lai_range_warning_gated_on_sfr_and_active_under_observed_lai(
    sample_dict: dict,
) -> None:
    """``_check_lai_ranges`` still checks present vegetation under ``laimethod == 0`` (consumed by ``update_Veg``) and skips zero-fraction vegetation."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"].pop("leaf_area_index", None)
    data["model"]["physics"]["laimethod"] = 0
    data["sites"][0]["properties"]["land_cover"]["grass"]["lai"]["lai_min"] = 9.0
    data["sites"][0]["properties"]["land_cover"]["grass"]["lai"]["lai_max"] = 5.0
    cfg = SUEWSConfig.from_dict(data)
    assert "LAI range validation" in cfg._validation_summary["issue_types"]

    data_zero = copy.deepcopy(data)
    lc = data_zero["sites"][0]["properties"]["land_cover"]
    grass_sfr = lc["grass"]["sfr"]["value"]
    lc["paved"]["sfr"]["value"] += grass_sfr
    lc["grass"]["sfr"]["value"] = 0.0
    cfg_zero = SUEWSConfig.from_dict(data_zero)
    assert "LAI range validation" not in cfg_zero._validation_summary["issue_types"]


def test_deepcopy_owner_ref_isolation(sample_dict: dict) -> None:
    """``deepcopy`` rebinds child scheme-gated models so mutations on copy never affect original."""
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["storage_heat"] = 1
    data["model"]["physics"]["ohm_inc_qf"] = 0
    orig = SUEWSConfig.from_dict(data)
    cloned = copy.deepcopy(orig)

    # Relax ohm_inc_qf on cloned after switching cloned to EHC/Observed; orig stays strict.
    cloned.model.physics.storage_heat = 0
    cloned.model.physics.ohm_inc_qf = None
    cloned.validate_for_engine()

    with pytest.raises((ValidationError, ValueError)):
        orig.model.physics.ohm_inc_qf = None
