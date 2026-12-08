from copy import deepcopy

from pydantic import ValidationError
import pytest
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.model import KdownSplitMethod, ModelPhysics

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-ROUNDTRIP", "C-MIGRATE")]


def _method_code(value):
    while hasattr(value, "value"):
        value = value.value
    return int(value)


def _scalar(value):
    while hasattr(value, "value"):
        value = value.value
    return value


def test_kdown_split_method_defaults_to_perez():
    physics = ModelPhysics()

    assert _method_code(physics.kdown_split_method) == KdownSplitMethod.PEREZ.value
    assert _scalar(physics.sw_dn_direct_frac) == 0.5


@pytest.mark.parametrize("method", list(KdownSplitMethod))
def test_kdown_split_method_roundtrips_through_df_state(method):
    physics = ModelPhysics(kdown_split_method=method)
    state = physics.to_df_state(grid_id=1)

    restored = ModelPhysics.from_df_state(state, grid_id=1)

    assert state.loc[1, ("kdown_split_method", "0")] == method.value
    assert _method_code(restored.kdown_split_method) == method.value
    assert state.loc[1, ("sw_dn_direct_frac", "0")] == 0.5
    assert _scalar(restored.sw_dn_direct_frac) == 0.5


@pytest.mark.parametrize(
    ("name", "method"),
    [
        ("forcing", KdownSplitMethod.FORCING),
        ("constant", KdownSplitMethod.CONSTANT),
        ("perez", KdownSplitMethod.PEREZ),
        ("reindl", KdownSplitMethod.REINDL),
    ],
)
def test_kdown_split_method_accepts_readable_names(name, method):
    physics = ModelPhysics(kdown_split_method=name)

    assert _method_code(physics.kdown_split_method) == method.value


def test_kdown_split_constant_owns_direct_fraction():
    physics = ModelPhysics(
        kdown_split_method={"constant": {"sw_dn_direct_frac": 0.42}}
    )
    state = physics.to_df_state(grid_id=1)

    assert _method_code(physics.kdown_split_method) == KdownSplitMethod.CONSTANT.value
    assert _scalar(physics.sw_dn_direct_frac) == 0.42
    assert state.loc[1, ("kdown_split_method", "0")] == KdownSplitMethod.CONSTANT.value
    assert state.loc[1, ("sw_dn_direct_frac", "0")] == 0.42


def test_legacy_df_state_defaults_to_perez():
    state = ModelPhysics().to_df_state(grid_id=1).drop(
        columns=[("kdown_split_method", "0")]
    )

    restored = ModelPhysics.from_df_state(state, grid_id=1)

    assert _method_code(restored.kdown_split_method) == KdownSplitMethod.PEREZ.value


@pytest.mark.parametrize("value", [0, 5])
def test_kdown_split_method_rejects_unknown_values(value):
    with pytest.raises(ValidationError):
        ModelPhysics(kdown_split_method=value)


@pytest.mark.parametrize(("name", "code"), [("perez", 3), ("reindl", 4)])
@pytest.mark.parametrize("form", ["name", "wrapped_name", "wrapped_code"])
@pytest.mark.parametrize("validate", [True, False])
def test_shortwave_split_roundtrips_via_mapping_and_yaml(
    sample_yaml_path, tmp_path, name, code, form, validate
):
    selector = {"name": name, "wrapped_name": {"value": name},
                "wrapped_code": {"value": code}}[form]
    payload = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    payload["model"]["physics"]["kdown_split_method"] = selector
    config = SUEWSConfig.from_dict(payload, use_conditional_validation=validate)
    path = tmp_path / f"{name}.yml"
    config.to_yaml(str(path))
    restored = SUEWSConfig.from_yaml(str(path), use_conditional_validation=validate)
    if validate:
        assert _method_code(restored.model.physics.kdown_split_method) == code
    else:
        # The explicitly unchecked path preserves raw values without coercion.
        assert restored.model["physics"]["kdown_split_method"] == selector


def _load_moved(data):
    """Load a 2026.6.dev24-labelled mapping through the converter's public entry.

    The site-level fraction is moved to ``model.physics`` as the dev24 loader
    did; an unlabelled mapping gets no such move (see the conflict test).
    """
    from supy.util.converter.yaml_upgrade import to_current_schema

    labelled = dict(deepcopy(data), schema_version="2026.6.dev24")
    return SUEWSConfig.model_validate(to_current_schema(labelled).document)


def test_converter_moves_legacy_spartacus_fraction_to_model_physics():
    cfg = _load_moved(
        {
            "model": {"physics": {"kdown_split_method": "constant"}},
            "sites": [
                {
                    "gridiv": 1,
                    "properties": {
                        "spartacus": {"sw_dn_direct_frac": {"value": 0.33}}
                    },
                }
            ],
        }
    )
    state = cfg.to_df_state()

    assert _scalar(cfg.model.physics.sw_dn_direct_frac) == 0.33
    assert _scalar(cfg.sites[0].properties.spartacus.sw_dn_direct_frac) == 0.33
    assert state.loc[1, ("sw_dn_direct_frac", "0")] == 0.33


def test_converter_moves_matching_legacy_spartacus_fractions():
    cfg = _load_moved(
        {
            "model": {"physics": {"kdown_split_method": "constant"}},
            "sites": [
                {
                    "gridiv": 1,
                    "properties": {"spartacus": {"sw_dn_direct_frac": 0.33}},
                },
                {
                    "gridiv": 2,
                    "properties": {
                        "spartacus": {"sw_dn_direct_frac": {"value": 0.33}}
                    },
                },
            ],
        }
    )
    state = cfg.to_df_state()

    assert _scalar(cfg.model.physics.sw_dn_direct_frac) == 0.33
    assert [
        _scalar(site.properties.spartacus.sw_dn_direct_frac)
        for site in cfg.sites
    ] == [0.33, 0.33]
    assert state.loc[1, ("sw_dn_direct_frac", "0")] == 0.33
    assert state.loc[2, ("sw_dn_direct_frac", "0")] == 0.33


def test_converter_rejects_mixed_legacy_spartacus_fractions():
    from supy.util.converter.yaml_upgrade import YamlUpgradeError

    with pytest.raises(YamlUpgradeError, match="multiple distinct values"):
        _load_moved(
            {
                "model": {"physics": {"kdown_split_method": "constant"}},
                "sites": [
                    {
                        "gridiv": 1,
                        "properties": {
                            "spartacus": {"sw_dn_direct_frac": 0.2}
                        },
                    },
                    {
                        "gridiv": 2,
                        "properties": {
                            "spartacus": {"sw_dn_direct_frac": 0.8}
                        },
                    },
                ],
            }
        )


def test_site_direct_fraction_follows_model_physics():
    """The site slot mirrors model.physics; a different site value is not used."""
    cfg = SUEWSConfig.model_validate(
        {
            "model": {
                "physics": {
                    "kdown_split_method": {
                        "constant": {"sw_dn_direct_frac": 0.61}
                    }
                }
            },
            "sites": [
                {
                    "gridiv": 1,
                    "properties": {"spartacus": {"sw_dn_direct_frac": 0.2}},
                }
            ],
        }
    )

    slot = cfg.sites[0].properties.spartacus.sw_dn_direct_frac
    assert getattr(slot, "value", slot) == pytest.approx(0.61)


def test_saved_file_with_edited_physics_fraction_reloads(tmp_path):
    """A saved file carries the mirrored site slot; editing the physics value reloads."""
    from importlib.resources import as_file, files

    import yaml

    with as_file(files("supy") / "sample_data" / "sample_config.yml") as sample:
        cfg = SUEWSConfig.from_yaml(str(sample))
    saved = tmp_path / "saved.yml"
    cfg.to_yaml(str(saved))
    data = yaml.safe_load(saved.read_text(encoding="utf-8"))
    physics = data["model"]["physics"]
    assert data["sites"][0]["properties"]["spartacus"]["sw_dn_direct_frac"] == 0.45
    physics["sw_dn_direct_frac"] = 0.6  # the saved file writes the flat form
    edited = tmp_path / "edited.yml"
    edited.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    reloaded = SUEWSConfig.from_yaml(str(edited))

    slot = reloaded.sites[0].properties.spartacus.sw_dn_direct_frac
    assert getattr(slot, "value", slot) == pytest.approx(0.6)


def test_model_owned_kdown_direct_fraction_fills_spartacus_slot():
    cfg = SUEWSConfig.model_validate(
        {
            "model": {
                "physics": {
                    "kdown_split_method": {
                        "constant": {"sw_dn_direct_frac": 0.61}
                    }
                }
            },
            "sites": [
                {
                    "gridiv": 1,
                    "properties": {"spartacus": {}},
                }
            ],
        }
    )

    assert _scalar(cfg.model.physics.sw_dn_direct_frac) == 0.61
    assert _scalar(cfg.sites[0].properties.spartacus.sw_dn_direct_frac) == 0.61
    assert cfg.to_df_state().loc[1, ("sw_dn_direct_frac", "0")] == 0.61
