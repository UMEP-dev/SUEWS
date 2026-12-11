"""Public-path contracts for conditional configuration validation."""

from importlib.resources import files
import warnings

import pytest
import yaml

from supy import validate_config
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.model import (
    NetRadiationMethod,
    StebbsPhysics,
    StorageHeatMethod,
)
from supy.data_model.core.read_when import never
from supy.data_model.core.site import StebbsProperties
from supy.data_model.core.type import RefValue

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID", "C-ROUNDTRIP")]


def _sample_config():
    """Load a fresh mutable copy of the packaged sample configuration."""
    return yaml.safe_load(
        files("supy")
        .joinpath("sample_data/sample_config.yml")
        .read_text(encoding="utf-8")
    )


def _site_properties(data):
    return data["sites"][0]["properties"]


def _enable_spartacus(data, storage_heat=StorageHeatMethod.EHC.value):
    """Enable SPARTACUS on the packaged sample.

    SPARTACUS with buildings needs a facet-resolved storage heat method
    (gh#1834), so the sample's OHM is replaced by ``storage_heat``: EHC by
    default, which leaves the sample's STEBBS switch untouched.
    """
    data["model"]["physics"]["net_radiation"] = {
        "value": NetRadiationMethod.LDOWN_SS_OBSERVED.value
    }
    data["model"]["physics"]["storage_heat"] = {"value": storage_heat}


def _assert_public_rejection(data, *expected_fragments):
    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(data)

    message = str(excinfo.value)
    assert "Critical validation failed" in message
    for fragment in expected_fragments:
        assert fragment in message


def test_rsl_requires_building_frontal_area_index():
    data = _sample_config()
    data["model"]["physics"]["roughness_sublayer"] = {"value": 2}
    _site_properties(data)["land_cover"]["bldgs"]["faibldg"] = {"value": None}

    _assert_public_rejection(data, "bldgs.faibldg must be set")


def test_stebbs_storage_heat_requires_spartacus_radiation():
    data = _sample_config()
    data["model"]["physics"]["storage_heat"] = {"value": StorageHeatMethod.STEBBS.value}

    _assert_public_rejection(
        data,
        "requires model.physics.net_radiation to be a SPARTACUS-Surface method",
    )


def test_stebbs_storage_heat_loads_with_spartacus_radiation():
    data = _sample_config()
    _enable_spartacus(data, storage_heat=StorageHeatMethod.STEBBS.value)
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }

    SUEWSConfig.from_dict(data)


@pytest.mark.parametrize(
    "method", [StorageHeatMethod.DyOHM.value, StorageHeatMethod.DyOHM_BUILDING.value]
)
def test_dyohm_variants_load_without_spartacus(method):
    data = _sample_config()
    data["model"]["physics"]["storage_heat"] = {"value": method}

    SUEWSConfig.from_dict(data)


def test_stebbs_missing_required_parameter_is_rejected():
    data = _sample_config()
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    _site_properties(data)["stebbs"]["convection_coefficient_wall_internal"] = {
        "value": None
    }

    _assert_public_rejection(data, "Missing required STEBBS parameters")


def test_missing_internal_shading_defaults_to_disabled():
    """Existing YAML without curtain settings keeps shading disabled."""
    data = _sample_config()
    stebbs = _site_properties(data)["stebbs"]
    for field_name in (
        "internal_shading",
        "reduction_factor_shading",
        "temperature_threshold_shading",
        "radiation_threshold_shading",
    ):
        stebbs.pop(field_name)

    config = SUEWSConfig.from_dict(data)

    assert config.sites[0].properties.stebbs.internal_shading == 0


def test_internal_shading_rejects_invalid_mode():
    data = _sample_config()
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    _site_properties(data)["stebbs"]["internal_shading"] = {"value": 3}

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(data)

    message = str(excinfo.value)
    assert "internal_shading" in message
    assert "Input should be 0, 1 or 2" in message


@pytest.mark.parametrize("input_route", ["model", "dict", "yaml"])
def test_constant_internal_shading_requires_reduction_factor(input_route, tmp_path):
    data = _sample_config()
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    stebbs = _site_properties(data)["stebbs"]
    stebbs["internal_shading"] = {"value": 1}
    stebbs.pop("reduction_factor_shading")

    with pytest.raises(ValueError) as excinfo:
        if input_route == "model":
            StebbsProperties.model_validate(stebbs)
        elif input_route == "dict":
            SUEWSConfig.from_dict(data)
        else:
            path = tmp_path / "shading.yml"
            path.write_text(yaml.safe_dump(data), encoding="utf-8")
            SUEWSConfig.from_yaml(path)

    assert (
        "reduction_factor_shading must be provided when internal_shading is 1 or 2"
        in str(excinfo.value)
    )


@pytest.mark.parametrize(
    "missing_field",
    ["temperature_threshold_shading", "radiation_threshold_shading"],
)
def test_controlled_internal_shading_requires_both_thresholds(missing_field):
    data = _sample_config()
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    stebbs = _site_properties(data)["stebbs"]
    stebbs.update({
        "internal_shading": {"value": 2},
        "reduction_factor_shading": {"value": 0.4},
        "temperature_threshold_shading": {"value": 24.0},
        "radiation_threshold_shading": {"value": 200.0},
    })
    del stebbs[missing_field]

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(data)

    assert f"{missing_field} must be provided when internal_shading is 2" in str(
        excinfo.value
    )


@pytest.mark.parametrize("shading_mode", [1, 2])
def test_valid_internal_shading_configuration_loads(shading_mode):
    data = _sample_config()
    stebbs = _site_properties(data)["stebbs"]
    stebbs.update({
        "internal_shading": {"value": shading_mode},
        "reduction_factor_shading": {"value": 0.4},
    })
    if shading_mode == 2:
        stebbs.update({
            "temperature_threshold_shading": {"value": 24.0},
            "radiation_threshold_shading": {"value": 200.0},
        })

    config = SUEWSConfig.from_dict(data)

    assert config.sites[0].properties.stebbs.internal_shading == shading_mode


@pytest.mark.parametrize(
    "field,value",
    [
        ("reduction_factor_shading", -0.1),
        ("reduction_factor_shading", 1.1),
        ("radiation_threshold_shading", -1.0),
        ("temperature_threshold_shading", -273.15),
    ],
)
def test_internal_shading_rejects_out_of_range_parameters(field, value):
    data = _sample_config()
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    stebbs = _site_properties(data)["stebbs"]
    stebbs.update({
        "internal_shading": {"value": 2},
        "reduction_factor_shading": {"value": 0.4},
        "temperature_threshold_shading": {"value": 24.0},
        "radiation_threshold_shading": {"value": 200.0},
    })
    stebbs[field] = {"value": value}

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(data)

    assert field in str(excinfo.value)


def test_internal_shading_roundtrips_through_legacy_df_state():
    data = _sample_config()
    _site_properties(data)["stebbs"].update({
        "internal_shading": {"value": 2},
        "reduction_factor_shading": {"value": 0.4},
        "temperature_threshold_shading": {"value": 24.0},
        "radiation_threshold_shading": {"value": 200.0},
    })
    config = SUEWSConfig.from_dict(data)

    df_state = config.to_df_state()
    reconstructed = SUEWSConfig.from_df_state(df_state)
    stebbs = reconstructed.sites[0].properties.stebbs

    assert stebbs.internal_shading == 2
    assert stebbs.reduction_factor_shading == pytest.approx(0.4)
    assert stebbs.temperature_threshold_shading == pytest.approx(24.0)
    assert stebbs.radiation_threshold_shading == pytest.approx(200.0)


def test_legacy_df_state_without_shading_columns_defaults_to_disabled():
    config = SUEWSConfig.from_dict(_sample_config())
    shading_columns = {
        "internalshading",
        "reductionfactorshading",
        "temperaturethresholdshading",
        "radiationthresholdshading",
    }
    full_state = config.to_df_state()
    columns_to_drop = [col for col in full_state.columns if col[0] in shading_columns]
    df_state = full_state.drop(columns=columns_to_drop)

    reconstructed = SUEWSConfig.from_df_state(df_state)

    assert reconstructed.sites[0].properties.stebbs.internal_shading == 0


def test_missing_destination_waste_heat_defaults_to_indoor():
    """Existing YAML keeps space-heating waste heat indoors by default."""
    data = _sample_config()
    _site_properties(data)["stebbs"].pop("destination_waste_heat", None)

    config = SUEWSConfig.from_dict(data)

    assert config.sites[0].properties.stebbs.destination_waste_heat == 0


@pytest.mark.parametrize("destination", [-1, 2])
def test_destination_waste_heat_rejects_invalid_value(destination):
    data = _sample_config()
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    _site_properties(data)["stebbs"]["destination_waste_heat"] = {"value": destination}

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_dict(data)

    message = str(excinfo.value)
    assert "destination_waste_heat" in message
    assert "Input should be 0 or 1" in message


def test_destination_waste_heat_roundtrips_through_legacy_df_state():
    data = _sample_config()
    _site_properties(data)["stebbs"]["destination_waste_heat"] = {"value": 1}
    config = SUEWSConfig.from_dict(data)

    df_state = config.to_df_state()
    reconstructed = SUEWSConfig.from_df_state(df_state)

    assert reconstructed.sites[0].properties.stebbs.destination_waste_heat == 1


def test_legacy_df_state_without_destination_waste_heat_defaults_to_indoor():
    config = SUEWSConfig.from_dict(_sample_config())
    full_state = config.to_df_state()
    columns_to_drop = [
        col for col in full_state.columns if col[0] == "destinationwasteheat"
    ]
    df_state = full_state.drop(columns=columns_to_drop)

    reconstructed = SUEWSConfig.from_df_state(df_state)

    assert reconstructed.sites[0].properties.stebbs.destination_waste_heat == 0


def test_missing_fraction_convective_heating_defaults_to_all_air():
    """Existing YAML keeps all useful space heating in the indoor air."""
    data = _sample_config()
    _site_properties(data)["stebbs"].pop("fraction_convective_heating", None)

    config = SUEWSConfig.from_dict(data)

    assert config.sites[0].properties.stebbs.fraction_convective_heating == 1.0


@pytest.mark.parametrize("fraction", [0.0, 0.35, 1.0])
@pytest.mark.parametrize("wrapped", [False, True])
def test_fraction_convective_heating_accepts_valid_fraction(fraction, wrapped):
    data = _sample_config()
    _site_properties(data)["stebbs"]["fraction_convective_heating"] = (
        {"value": fraction} if wrapped else fraction
    )

    config = SUEWSConfig.from_dict(data)

    assert config.sites[0].properties.stebbs.fraction_convective_heating == (
        pytest.approx(fraction)
    )


@pytest.mark.parametrize(
    "fraction", [-0.1, 1.1, float("nan"), float("inf"), -float("inf")]
)
def test_fraction_convective_heating_rejects_invalid_fraction(fraction):
    data = _sample_config()
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    _site_properties(data)["stebbs"]["fraction_convective_heating"] = {
        "value": fraction
    }

    with pytest.raises(ValueError, match="fraction_convective_heating") as excinfo:
        SUEWSConfig.from_dict(data)

    assert "extra_forbidden" not in str(excinfo.value)


def test_fraction_convective_heating_rejects_null_when_stebbs_enabled():
    data = _sample_config()
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    _site_properties(data)["stebbs"]["fraction_convective_heating"] = {"value": None}

    _assert_public_rejection(data, "fraction_convective_heating")


def test_fraction_convective_heating_roundtrips_through_legacy_df_state():
    data = _sample_config()
    _site_properties(data)["stebbs"]["fraction_convective_heating"] = {"value": 0.35}
    config = SUEWSConfig.from_dict(data)

    df_state = config.to_df_state()
    assert df_state.loc[:, ("fractionconvectiveheating", "0")].iloc[0] == pytest.approx(
        0.35
    )
    reconstructed = SUEWSConfig.from_df_state(df_state)

    assert reconstructed.sites[0].properties.stebbs.fraction_convective_heating == (
        pytest.approx(0.35)
    )


def test_legacy_df_state_without_fraction_convective_heating_defaults_to_all_air():
    config = SUEWSConfig.from_dict(_sample_config())
    full_state = config.to_df_state()
    columns_to_drop = [
        col for col in full_state.columns if col[0] == "fractionconvectiveheating"
    ]
    assert columns_to_drop
    df_state = full_state.drop(columns=columns_to_drop)

    reconstructed = SUEWSConfig.from_df_state(df_state)

    assert reconstructed.sites[0].properties.stebbs.fraction_convective_heating == 1.0


SAME_SURFACE_CASES = [
    pytest.param(
        "same_albedo_wall",
        "walls",
        "alb",
        "reflectivity_wall_external",
        "albedo",
        id="albedo-wall",
    ),
    pytest.param(
        "same_albedo_roof",
        "roofs",
        "alb",
        "reflectivity_roof_external",
        "albedo",
        id="albedo-roof",
    ),
    pytest.param(
        "same_emissivity_wall",
        "walls",
        "emis",
        "emissivity_wall_external",
        "emissivity",
        id="emissivity-wall",
    ),
    pytest.param(
        "same_emissivity_roof",
        "roofs",
        "emis",
        "emissivity_roof_external",
        "emissivity",
        id="emissivity-roof",
    ),
]


def _enable_same_surface(data, flag, value="enabled"):
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
        "capacitance": 0,
        "setpoint": 0,
        flag: value,
    }


@pytest.mark.parametrize(
    "flag,surfaces_field,property_field,_archetype_field,property_name",
    SAME_SURFACE_CASES,
)
@pytest.mark.parametrize(
    "enabled_value", [1, "enabled", True, {"value": 1}, {"value": True}]
)
def test_same_surface_requires_identical_values(
    enabled_value,
    flag,
    surfaces_field,
    property_field,
    _archetype_field,
    property_name,
):
    data = _sample_config()
    _enable_same_surface(data, flag, enabled_value)
    surfaces = _site_properties(data)["vertical_layers"][surfaces_field]
    surfaces[0][property_field] = {"value": 0.5}
    surfaces[1][property_field] = {"value": 0.6}

    with pytest.warns(FutureWarning, match=rf"{flag} is deprecated"):
        _assert_public_rejection(
            data,
            f"so all {surfaces_field} {property_name} values must be identical",
        )
    with pytest.warns(FutureWarning, match=rf"{flag} is deprecated"):
        report = validate_config(data, pipeline="ABC", forcing="off")
    assert not report.is_valid
    assert any(
        f"so all {surfaces_field} {property_name} values must be identical" in issue.message
        for issue in report.errors
    ), report.to_text()


@pytest.mark.parametrize(
    "flag,surfaces_field,property_field,archetype_field,_property_name",
    SAME_SURFACE_CASES,
)
def test_same_surface_requires_archetype_match(
    flag,
    surfaces_field,
    property_field,
    archetype_field,
    _property_name,
):
    data = _sample_config()
    _enable_same_surface(data, flag)
    for surface in _site_properties(data)["vertical_layers"][surfaces_field]:
        surface[property_field] = {"value": 0.5}
    _site_properties(data)["building_archetype"][archetype_field] = {"value": 0.222}

    with pytest.warns(FutureWarning, match=rf"{flag} is deprecated"):
        _assert_public_rejection(
            data,
            f"must equal properties.building_archetype.{archetype_field}",
        )


def test_spartacus_rejects_archetype_above_domain():
    data = _sample_config()
    _enable_spartacus(data)
    data["model"]["physics"]["stebbs"] = {
        "enabled": True,
        "parameter_source": "default",
    }
    _site_properties(data)["building_archetype"]["archetype_height"] = {"value": 999.0}

    _assert_public_rejection(data, "exceeding SPARTACUS domain top")


def test_spartacus_rejects_building_above_domain():
    data = _sample_config()
    _enable_spartacus(data)
    _site_properties(data)["land_cover"]["bldgs"]["bldgh"] = {"value": 999.0}

    _assert_public_rejection(data, "bldgh=999.0", "exceeding SPARTACUS domain top")


def test_spartacus_allows_archetype_above_domain_when_stebbs_is_disabled():
    data = _sample_config()
    _enable_spartacus(data)
    _site_properties(data)["building_archetype"]["archetype_height"] = {
        "value": 999.0
    }

    SUEWSConfig.from_dict(data)


def test_spartacus_rejects_invalid_layer_geometry():
    data = _sample_config()
    _enable_spartacus(data)
    vertical_layers = _site_properties(data)["vertical_layers"]
    vertical_layers["building_frac"] = {"value": [0.43, 0.9, 0.9]}
    vertical_layers["veg_frac"] = {"value": [0.3, 0.3, 0.0]}

    _assert_public_rejection(
        data,
        "vertical_layers.building_frac[1] + vertical_layers.veg_frac[1]",
    )


def test_spartacus_rejects_tree_above_all_layers():
    data = _sample_config()
    _enable_spartacus(data)
    _site_properties(data)["land_cover"]["dectr"]["height_deciduous_tree"] = {
        "value": 500.0
    }

    _assert_public_rejection(data, "exceeds all vertical_layers heights")


def test_consistent_spartacus_configuration_loads():
    data = _sample_config()
    _enable_spartacus(data)

    SUEWSConfig.from_dict(data)


@pytest.mark.parametrize("field", ["veg_frac", "veg_scale"])
def test_spartacus_rejects_nonzero_vegetation_above_tree_canopy(field):
    """Each top-layer field is independently required to be zero (gh#1699)."""
    data = _sample_config()
    _enable_spartacus(data)
    # The shipped sample has no vegetation above the tree top (gh#2323), so
    # put a non-zero value in the top layer, which lies above the trees.
    _site_properties(data)["vertical_layers"][field]["value"][2] = 0.01

    _assert_public_rejection(data, f"{field}[2] should be zero")


# SPARTACUS storage heat compatibility (gh#1834)


def _remove_buildings(data):
    """Move the building fraction to paved and drop buildings from the layers."""
    land_cover = _site_properties(data)["land_cover"]
    bldgs_sfr = land_cover["bldgs"]["sfr"]["value"]
    land_cover["paved"]["sfr"]["value"] += bldgs_sfr
    land_cover["bldgs"]["sfr"]["value"] = 0.0
    vertical_layers = _site_properties(data)["vertical_layers"]
    vertical_layers["building_frac"]["value"] = [
        0.0 for _ in vertical_layers["building_frac"]["value"]
    ]
    vertical_layers["building_scale"]["value"] = [
        0.0 for _ in vertical_layers["building_scale"]["value"]
    ]


@pytest.mark.parametrize(
    "method",
    [
        StorageHeatMethod.OHM_WITHOUT_QF.value,
        StorageHeatMethod.DyOHM.value,
        StorageHeatMethod.DyOHM_BUILDING.value,
    ],
)
def test_spartacus_with_buildings_rejects_non_facet_storage_heat(method):
    data = _sample_config()
    _enable_spartacus(data, storage_heat=method)

    _assert_public_rejection(
        data,
        "SPARTACUS with buildings",
        f"got storage_heat {method}",
    )


def test_spartacus_with_buildings_rejects_sample_readable_ohm_form():
    """The sample's own readable ``storage_heat: {ohm: ...}`` form is caught."""
    data = _sample_config()
    _enable_spartacus(data)
    data["model"]["physics"]["storage_heat"] = {"ohm": {"include_qf": False}}

    _assert_public_rejection(data, "SPARTACUS with buildings")


def test_spartacus_rejects_observed_storage_heat():
    data = _sample_config()
    _enable_spartacus(data, storage_heat=StorageHeatMethod.OBSERVED.value)

    _assert_public_rejection(data, "observed storage heat fluxes")


def test_spartacus_stebbs_storage_heat_requires_stebbs_enabled():
    data = _sample_config()
    _enable_spartacus(data, storage_heat=StorageHeatMethod.STEBBS.value)

    _assert_public_rejection(data, "requires STEBBS to be enabled")


def test_spartacus_without_buildings_allows_non_facet_storage_heat():
    data = _sample_config()
    _enable_spartacus(data, storage_heat=StorageHeatMethod.OHM_WITHOUT_QF.value)
    _remove_buildings(data)

    SUEWSConfig.from_dict(data)


def test_spartacus_without_buildings_still_rejects_observed_storage_heat():
    data = _sample_config()
    _enable_spartacus(data, storage_heat=StorageHeatMethod.OBSERVED.value)
    _remove_buildings(data)

    _assert_public_rejection(data, "observed storage heat fluxes")


@pytest.mark.parametrize("value", ["omitted", None, {"value": None}, 0, "disabled", False])
def test_optional_same_switches_load_and_validate_without_deprecation(value, tmp_path):
    """Unread switches may be omitted, null or disabled even with STEBBS enabled."""
    data = _sample_config()
    stebbs = {"enabled": True, "parameters": 1, "capacitance": 0, "setpoint": 0}
    if value != "omitted":
        for case in SAME_SURFACE_CASES:
            stebbs[case.values[0]] = value
    data["model"]["physics"]["stebbs"] = stebbs
    path = tmp_path / "optional_same.yml"
    path.write_text(yaml.safe_dump(data), encoding="utf-8")

    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always", FutureWarning)
        config = SUEWSConfig.from_yaml(path)
        config.validate_for_engine()
        roundtrip_path = tmp_path / "optional_same_roundtrip.yml"
        config.to_yaml(roundtrip_path)
        reloaded = SUEWSConfig.from_yaml(roundtrip_path)
        if value is None or value == {"value": None}:
            for case in SAME_SURFACE_CASES:
                raw = getattr(reloaded.model.physics.stebbs, case.values[0])
                assert getattr(raw, "value", raw) is None
        for source in (data, path, config, reloaded):
            # Enabled STEBBS is an experimental feature requiring dev mode.
            report = validate_config(source, pipeline="ABC", forcing="off", mode="dev")
            assert report.is_valid, report.to_text()
    assert not [
        warning
        for warning in caught
        if issubclass(warning.category, FutureWarning)
        and "model.physics.stebbs.same_" in str(warning.message)
    ]


@pytest.mark.parametrize(
    "flag,surfaces_field,property_field,archetype_field,_property_name",
    SAME_SURFACE_CASES,
)
@pytest.mark.parametrize("enabled_value", [1, "enabled", True])
def test_deprecated_same_switch_warns_and_accepts_consistent_layers(
    flag, surfaces_field, property_field, archetype_field, _property_name, enabled_value
):
    """A deprecated enabled switch remains usable when its consistency check passes."""
    data = _sample_config()
    _enable_same_surface(data, flag, enabled_value)
    properties = _site_properties(data)
    target = properties["building_archetype"][archetype_field]
    target_val = target["value"] if isinstance(target, dict) else target
    for surface in properties["vertical_layers"][surfaces_field]:
        surface[property_field] = {"value": target_val}
    with pytest.warns(FutureWarning, match=rf"{flag}.*next formal release"):
        config = SUEWSConfig.from_dict(data)
    config.validate_for_engine()
    with pytest.warns(FutureWarning, match=rf"{flag}.*next formal release"):
        # Enabled STEBBS is an experimental feature requiring dev mode.
        report = validate_config(data, pipeline="ABC", forcing="off", mode="dev")
    assert report.is_valid, report.to_text()


def test_same_switch_schema_documents_optional_deprecation_and_unread_status():
    """Published schema retains unread optional compatibility fields and removal guidance."""
    schema = StebbsPhysics.model_json_schema()
    for case in SAME_SURFACE_CASES:
        name = case.values[0]
        field = schema["properties"][name]
        assert field["read_when"] == never()
        assert name not in schema.get("required", [])
        assert {"type": "null"} in field["anyOf"]
        assert "Deprecated optional" in field["description"]
        assert "yaml_upgrade at the next formal release" in field["description"]


@pytest.mark.parametrize("enabled", [True, False])
def test_optional_same_switches_accept_live_null_assignments(enabled):
    """Optional wrappers remain nullable on initial load and after validate_for_engine()."""
    data = _sample_config()
    data["model"]["physics"]["stebbs"]["enabled"] = enabled
    for case in SAME_SURFACE_CASES:
        data["model"]["physics"]["stebbs"][case.values[0]] = {"value": 0}
    config = SUEWSConfig.from_dict(data)
    for case in SAME_SURFACE_CASES:
        name = case.values[0]
        wrapper = getattr(config.model.physics.stebbs, name)
        assert isinstance(wrapper, RefValue)
        wrapper.value = None
    config.validate_for_engine()
    for case in SAME_SURFACE_CASES:
        setattr(config.model.physics.stebbs, case.values[0], RefValue(0))
    config.validate_for_engine()
    for case in SAME_SURFACE_CASES:
        name = case.values[0]
        synced = getattr(config.model.physics.stebbs, name)
        assert isinstance(synced, RefValue)
        synced.value = None
    config.validate_for_engine()
    for case in SAME_SURFACE_CASES:
        setattr(config.model.physics.stebbs, case.values[0], None)
    config.validate_for_engine()


def test_historical_schema_export_restores_non_nullable_same_switches():
    """Pre-dev27 exported schemas retain non-nullable same_* definitions."""
    from supy.data_model.configuration.publisher import generate_json_schema

    dev26 = generate_json_schema("2026.6.dev26")["$defs"]["StebbsPhysics"][
        "properties"
    ]
    dev27 = generate_json_schema("2026.6.dev27")["$defs"]["StebbsPhysics"][
        "properties"
    ]
    for case in SAME_SURFACE_CASES:
        name = case.values[0]
        assert {"type": "null"} not in dev26[name]["anyOf"]
        assert "Deprecated optional" not in dev26[name]["description"]
        assert {"type": "null"} in dev27[name]["anyOf"]
        assert "Deprecated optional" in dev27[name]["description"]
