"""What loading a configuration refuses because of a scheme that is switched on.

Loading asks some of the rules of ``validate_config``, in its own way and with a text of
its own. The rule table (``test_validator_rule_catalogue.py``) tries every rule through
``validate_config``. Here the rules on schemes that work together are tried through
``SUEWSConfig.from_dict``, each beside a configuration that loads. The last part is about
the switches ``same_*`` of STEBBS, which nothing needs any more.
"""

from __future__ import annotations

from collections.abc import Iterable
from pathlib import Path
import re
from typing import Any
import warnings

from edited_sample import sample_with
import pytest

from supy import validate_config
from supy.data_model.configuration.publisher import generate_json_schema
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.model import StebbsPhysics
from supy.data_model.core.read_when import never

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID", "C-ROUNDTRIP")]

SITE = "sites[0].properties."
NET_RADIATION, STORAGE_HEAT = (
    "model.physics.net_radiation",
    "model.physics.storage_heat",
)

# What switches a scheme on. A path that does not begin with ``model.`` is one of the
# first site: ``_sample`` puts ``SITE`` in front of it.
SUBLAYER = {"model.physics.roughness_sublayer": "variable"}
STEBBS = {"model.physics.stebbs.enabled": True}
SHADING = STEBBS | {
    "stebbs.internal_shading": 2,
    "stebbs.reduction_factor_shading": 0.4,
    "stebbs.temperature_threshold_shading": 24.0,
    "stebbs.radiation_threshold_shading": 200.0,
}
SPARTACUS = {
    NET_RADIATION: {"spartacus": {"ldown": "observed"}},
    STORAGE_HEAT: "ehc",
}
BOTH = SPARTACUS | STEBBS | {STORAGE_HEAT: "stebbs"}
NO_BUILDINGS = {
    "land_cover.paved.sfr": 0.81,
    "land_cover.bldgs.sfr": 0.0,
    "vertical_layers.building_frac": [0.0, 0.0, 0.0],
    "vertical_layers.building_scale": [0.0, 0.0, 0.0],
}


def _sample(edits: dict[str, Any]) -> dict[str, Any]:
    return sample_with({
        path if path.startswith("model.") else SITE + path: value
        for path, value in edits.items()
    })


LOADED = {
    "roughness sublayer": SUBLAYER,
    "dynamic OHM": {STORAGE_HEAT: "dyohm"},
    "dynamic OHM of buildings": {STORAGE_HEAT: "dyohm_building"},
    "SPARTACUS": SPARTACUS,
    "STEBBS": STEBBS,
    "SPARTACUS and STEBBS": BOTH,
    "SPARTACUS and a tall archetype that nothing reads": (
        SPARTACUS | {"building_archetype.archetype_height": 999.0}
    ),
    "SPARTACUS without buildings": SPARTACUS | NO_BUILDINGS,
    "SPARTACUS without buildings and OHM": (
        SPARTACUS | NO_BUILDINGS | {STORAGE_HEAT: "ohm"}
    ),
    "SPARTACUS and STEBBS heat without buildings or STEBBS": (
        BOTH | NO_BUILDINGS | {"model.physics.stebbs.enabled": False}
    ),
    "shading": SHADING,
    "shading that is always there": SHADING
    | {
        "stebbs.internal_shading": 1,
        "stebbs.temperature_threshold_shading": ...,
        "stebbs.radiation_threshold_shading": ...,
    },
}


@pytest.mark.parametrize("edits", LOADED.values(), ids=LOADED)
def test_a_complete_configuration_loads(edits: dict[str, Any]) -> None:
    """The schemes below are refused for the change named there, not for themselves."""
    SUEWSConfig.from_dict(_sample(edits))


# A scheme, a change, and the refusal: the place that it names and a part of its text.
REFUSED = {
    "no frontal area": (
        SUBLAYER,
        {"land_cover.bldgs.faibldg": None},
        ("land_cover.bldgs.faibldg", "bldgs.faibldg must be set"),
    ),
    "a parameter without a value": (
        STEBBS,
        {"stebbs.convection_coefficient_wall_internal": None},
        ("stebbs", "parameters: convection_coefficient_wall_internal (required"),
    ),
    "a fraction without a value": (
        STEBBS,
        {"stebbs.fraction_convective_heating": None},
        ("stebbs", "parameters: fraction_convective_heating (required"),
    ),
    "a fraction that is no number": (
        STEBBS,
        {"stebbs.fraction_convective_heating": float("nan")},
        ("stebbs.fraction_convective_heating", "Input should be"),
    ),
    "a destination that does not exist": (
        STEBBS,
        {"stebbs.destination_waste_heat": 2},
        ("stebbs.destination_waste_heat", "Input should be 0 or 1"),
    ),
    "a kind of shading that does not exist": (
        SHADING,
        {"stebbs.internal_shading": 3},
        ("stebbs.internal_shading", "Input should be 0, 1 or 2"),
    ),
    "no reduction by the shading": (
        SHADING,
        {"stebbs.internal_shading": 1, "stebbs.reduction_factor_shading": ...},
        ("stebbs", "reduction_factor_shading must be provided"),
    ),
    "no temperature for the shading": (
        SHADING,
        {"stebbs.temperature_threshold_shading": ...},
        ("stebbs", "temperature_threshold_shading must be provided"),
    ),
    "no radiation for the shading": (
        SHADING,
        {"stebbs.radiation_threshold_shading": ...},
        ("stebbs", "radiation_threshold_shading must be provided"),
    ),
    "STEBBS heat without SPARTACUS": (
        BOTH,
        {NET_RADIATION: {"narp": {"ldown": "air"}}},
        (NET_RADIATION, "requires a SPARTACUS-Surface net_radiation"),
    ),
    "STEBBS heat without STEBBS": (
        BOTH,
        {"model.physics.stebbs.enabled": False},
        (
            "model.physics.stebbs.enabled",
            f"{STORAGE_HEAT}: stebbs uses STEBBS storage heat and "
            "requires STEBBS to be enabled. Set model.physics.stebbs.enabled",
        ),
    ),
    "STEBBS emissions without STEBBS heat": (
        SPARTACUS | STEBBS,
        {"model.physics.emissions": "stebbs"},
        (STORAGE_HEAT, "building storage heat. Set model.physics.storage_heat"),
    ),
    "SPARTACUS with OHM": (
        SPARTACUS,
        {STORAGE_HEAT: {"ohm": {"include_qf": False}}},
        (STORAGE_HEAT, f"{STORAGE_HEAT}: ohm is not supported"),
    ),
    "SPARTACUS with dynamic OHM": (
        SPARTACUS,
        {STORAGE_HEAT: "dyohm"},
        (STORAGE_HEAT, f"{STORAGE_HEAT}: dyohm is not supported"),
    ),
    "SPARTACUS with dynamic OHM of buildings": (
        SPARTACUS,
        {STORAGE_HEAT: "dyohm_building"},
        (
            STORAGE_HEAT,
            "roof and wall facets. Set model.physics.storage_heat to stebbs",
        ),
    ),
    "SPARTACUS with observed heat": (
        SPARTACUS | NO_BUILDINGS,
        {STORAGE_HEAT: "observed"},
        (STORAGE_HEAT, f"Observed storage heat fluxes ({STORAGE_HEAT}: observed) are not"),
    ),
    "buildings above the layers": (
        SPARTACUS,
        {"land_cover.bldgs.bldgh": 999.0},
        ("land_cover.bldgs.bldgh", "bldgh=999.0 exceeding SPARTACUS domain top"),
    ),
    "an archetype above the layers": (
        BOTH,
        {"building_archetype.archetype_height": 999.0},
        (
            "building_archetype.archetype_height",
            "archetype_height=999.0 exceeding SPARTACUS domain",
        ),
    ),
    "trees above the layers": (
        SPARTACUS,
        {"land_cover.dectr.height_deciduous_tree": 500.0},
        ("vertical_layers.height", "max_tree (500.0) exceeds all vertical_layers"),
    ),
    "a layer that is more than full": (
        SPARTACUS,
        {"vertical_layers.building_frac.value[0]": 0.99},
        ("vertical_layers.veg_frac", "vertical_layers.veg_frac[0] (1.01) exceeds"),
    ),
    "leaves above the trees": (
        SPARTACUS,
        {"vertical_layers.veg_frac.value[2]": 0.01},
        ("vertical_layers.veg_frac", "veg_frac[2] should be zero"),
    ),
    "a size of leaves above the trees": (
        SPARTACUS,
        {"vertical_layers.veg_scale.value[2]": 0.01},
        ("vertical_layers.veg_scale", "veg_scale[2] should be zero"),
    ),
    # Snow is off here, so nothing reads the profile: loading refuses it all the same.
    "a value of an hourly profile that is no number": (
        {},
        {"snow.snow_profile_24hr.working_day.1": float("nan")},
        ("snow.snow_profile_24hr", "working_day.1 (nan) must be finite"),
    ),
}


@pytest.mark.parametrize(("scheme", "change", "said"), REFUSED.values(), ids=REFUSED)
def test_loading_refuses_what_a_scheme_cannot_use(
    scheme: dict[str, Any], change: dict[str, Any], said: tuple[str, str]
) -> None:
    """The refusal names the place and says what is wrong there."""
    with pytest.raises(ValueError, match="Validation Error") as refusal:
        SUEWSConfig.from_dict(_sample(scheme | change))
    place, text = said
    refused = str(refusal.value)
    assert text in refused
    assert "StorageHeatMethod=" not in refused
    site, kind = r"^(sites\[gridiv=1\]\.properties\.)?", r"(\.(RefValue|literal)\[.*)?"
    at_place = rf"{site}{re.escape(place)}{kind}(,|$)"
    assert re.search(at_place, refused, re.MULTILINE), refused


@pytest.mark.parametrize(
    ("field", "accepted", "refused"),
    [
        ("fraction_convective_heating", 0.0, -0.1),
        ("fraction_convective_heating", 1.0, 1.1),
        ("reduction_factor_shading", 0.0, -0.1),
        ("reduction_factor_shading", 1.0, 1.1),
        ("radiation_threshold_shading", 0.0, -1.0),
        ("temperature_threshold_shading", -273.0, -273.15),
    ],
)
def test_a_number_of_stebbs_has_limits(
    field: str, accepted: float, refused: float
) -> None:
    """The limit itself is a value like any other."""
    config = SUEWSConfig.from_dict(_sample(SHADING | {f"stebbs.{field}": accepted}))
    assert getattr(config.sites[0].properties.stebbs, field) == accepted
    with pytest.raises(ValueError, match=rf"stebbs\.{field}\n  Input should be"):
        SUEWSConfig.from_dict(_sample(SHADING | {f"stebbs.{field}": refused}))


# Fields that a state table of an older version does not have: the column and a value.
NEWER_FIELDS = {
    "internal_shading": ("internalshading", 2),
    "reduction_factor_shading": ("reductionfactorshading", 0.4),
    "temperature_threshold_shading": ("temperaturethresholdshading", 24.0),
    "radiation_threshold_shading": ("radiationthresholdshading", 200.0),
    "destination_waste_heat": ("destinationwasteheat", 1),
    "fraction_convective_heating": ("fractionconvectiveheating", 0.35),
}
# What an older table or file means: no shading, and all heat stays in the room's air.
WITHOUT = {
    "internal_shading": 0,
    "destination_waste_heat": 0,
    "fraction_convective_heating": 1.0,
}


def _of_stebbs(config: SUEWSConfig, fields: Iterable[str]) -> dict[str, float]:
    stebbs = config.sites[0].properties.stebbs
    return {field: getattr(stebbs, field) for field in fields}


def test_a_state_table_keeps_the_newer_fields_of_stebbs() -> None:
    """A table or a file without them means what it meant before they existed."""
    values = {field: value for field, (_, value) in NEWER_FIELDS.items()}
    edits = {f"stebbs.{field}": value for field, value in values.items()}
    table = SUEWSConfig.from_dict(_sample(edits)).to_df_state()
    assert _of_stebbs(SUEWSConfig.from_df_state(table), values) == values
    older = table.drop(columns=[column for column, _ in NEWER_FIELDS.values()], level=0)
    assert _of_stebbs(SUEWSConfig.from_df_state(older), WITHOUT) == WITHOUT
    config = SUEWSConfig.from_dict(_sample(dict.fromkeys(edits, ...)))
    assert _of_stebbs(config, WITHOUT) == WITHOUT


SAME = [
    f"same_{quantity}_{part}"
    for quantity in ("albedo", "emissivity")
    for part in ("wall", "roof")
]


@pytest.mark.parametrize("switch", SAME)
def test_an_old_switch_that_is_on_compares_layers_and_archetype(switch: str) -> None:
    """It still works, by name and as a boolean, with a warning that it will go."""
    _, quantity, part = switch.split("_")
    name, field = {"albedo": ("reflectivity", "alb")}.get(quantity, (quantity, "emis"))
    archetype = f"building_archetype.{name}_{part}_external"
    layers = [f"vertical_layers.{part}s[{layer}].{field}" for layer in range(3)]
    same = STEBBS | dict.fromkeys([archetype, *layers], 0.5)
    if quantity == "albedo":  # The three shares of a surface add up to 1.
        same[f"building_archetype.absorptivity_{part}_external"] = 0.5
    same[f"model.physics.stebbs.{switch}"] = {"wall": "enabled", "roof": True}[part]
    goes = rf"{switch} is deprecated .* at the next formal release"
    with pytest.warns(FutureWarning, match=goes):
        SUEWSConfig.from_dict(_sample(same))
    for path, text in {
        layers[1]: f"all {part}s {quantity} values must be identical",
        archetype: f"must equal properties.{archetype}",
    }.items():
        with (
            pytest.warns(FutureWarning, match=goes),
            pytest.raises(ValueError, match=re.escape(text)),
        ):
            SUEWSConfig.from_dict(_sample(same | {path: {"value": 0.6}}))


def test_an_old_switch_that_is_off_may_be_left_out_or_empty(tmp_path: Path) -> None:
    """Nobody has to write it, and nobody is warned who does not switch it on."""
    forms = dict(zip(SAME, [..., None, {"value": None}, False], strict=True))
    edits = {f"model.physics.stebbs.{switch}": form for switch, form in forms.items()}
    file = tmp_path / "config.yml"
    with warnings.catch_warnings():
        warnings.simplefilter("error", FutureWarning)
        SUEWSConfig.from_dict(_sample(STEBBS | edits)).to_yaml(file)
        config = SUEWSConfig.from_yaml(file)
        stebbs = config.model.physics.stebbs
        assert [getattr(stebbs, switch) for switch in SAME[1:3]] == [None, None]
        assert validate_config(config, forcing="off", mode="dev").is_valid
        # Emptying it by hand is the same as leaving it empty in the file.
        stebbs.same_emissivity_roof.value = None
        stebbs.same_albedo_wall = None
        config.validate_for_engine()


def test_the_schema_says_that_the_old_switches_go() -> None:
    """They may be empty since dev27, and no run reads them."""
    fields = StebbsPhysics.model_json_schema()
    before, since = (
        generate_json_schema(f"2026.6.dev{number}")["$defs"]["StebbsPhysics"]
        for number in (26, 27)
    )
    for switch in SAME:
        field = fields["properties"][switch]
        assert field["read_when"] == never()
        assert switch not in fields.get("required", [])
        assert "yaml_upgrade at the next formal release" in field["description"]
        for schema, optional in ((fields, True), (before, False), (since, True)):
            field = schema["properties"][switch]
            assert ({"type": "null"} in field["anyOf"]) is optional
            assert ("Deprecated optional" in field["description"]) is optional
