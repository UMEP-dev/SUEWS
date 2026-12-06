"""Each function that folds an option's spellings reports a clash as data.

Where one mapping gives an option under two spellings, the fold that owns
those spellings raises ``SpellingClashError``: a ``ValueError`` whose
message is unchanged for ``SUEWSConfig`` users, and whose attributes say
which mapping holds the spellings, which one the message says to keep and
which are set aside. Validation code reads the attributes, never the text.
"""

from __future__ import annotations

import copy
from importlib.resources import files
import pickle
import warnings

import pytest
import yaml

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_errors import SpellingClashError
from supy.data_model.core.field_renames import (
    MODELPHYSICS_RENAMES,
    RAW_YAML_FIELD_RENAMES,
    apply_field_renames,
    fold_stebbs_physics,
    rename_keys_recursive,
)
from supy.data_model.core.model import StebbsPhysics
from supy.data_model.core.physics_families import (
    fold_public_physics_key_aliases,
    fold_stebbs_public_key_aliases,
)
from supy.data_model.core.physics_orthogonal import (
    fold_kdown_split_constant_direct_fraction,
    fold_storage_heat_ohm_inc_qf,
)
from supy.data_model.validation.core.yaml_helpers import get_stebbs_block

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]


def _clash(fold, *args, **kwargs) -> SpellingClashError:
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with pytest.raises(SpellingClashError) as info:
            fold(*args, **kwargs)
    return info.value


def _fields(err: SpellingClashError) -> tuple:
    return (err.path, err.kept, err.set_aside)


@pytest.mark.parametrize(
    "fold, values, expected",
    [
        (
            fold_public_physics_key_aliases,
            {"snow": 0, "snow_use": 1},
            ("", "snow", ("snow_use",)),
        ),
        (
            fold_stebbs_public_key_aliases,
            {"parameter_source": "default", "parameters": "provided"},
            ("", "parameter_source", ("parameters",)),
        ),
        (
            fold_storage_heat_ohm_inc_qf,
            {"storage_heat": {"ohm": {"include_qf": False}}, "ohm_inc_qf": 0},
            ("", "storage_heat.ohm.include_qf", ("ohm_inc_qf",)),
        ),
        (
            fold_storage_heat_ohm_inc_qf,
            {"storage_heat": {"ohm": {"include_qf": False, "ohmincqf": 0}}},
            ("storage_heat.ohm", "include_qf", ("ohmincqf",)),
        ),
        (
            fold_storage_heat_ohm_inc_qf,
            {"storage_heat": {"scheme": 1, "ohm_inc_qf": 0}, "ohmincqf": 0},
            ("", "storage_heat.ohm_inc_qf", ("ohmincqf",)),
        ),
        (
            fold_storage_heat_ohm_inc_qf,
            {"storage_heat": {"scheme": 1, "ohm_inc_qf": 0, "ohmincqf": 0}},
            ("storage_heat", None, ("ohm_inc_qf", "ohmincqf")),
        ),
        (
            fold_kdown_split_constant_direct_fraction,
            {
                "kdown_split_method": {"constant": {"sw_dn_direct_frac": 0.4}},
                "sw_dn_direct_frac": 0.5,
            },
            (
                "",
                "kdown_split_method.constant.sw_dn_direct_frac",
                ("sw_dn_direct_frac",),
            ),
        ),
        (
            fold_stebbs_physics,
            {"stebbs": {"enabled": False}, "setpoint": 0},
            ("", "stebbs", ("setpoint",)),
        ),
        (
            fold_stebbs_physics,
            {"stebbs": {"enabled": False, "parameter_source": 0, "parameters": 1}},
            ("stebbs", None, ("parameter_source", "parameters")),
        ),
        (
            fold_stebbs_physics,
            {"stebbs": {"enabled": False, "outer_cap_fraction": 0, "rcmethod": 1}},
            ("stebbs", None, ("outer_cap_fraction", "rcmethod")),
        ),
        (
            fold_stebbs_physics,
            {"outer_cap_fraction": 0, "rcmethod": 1},
            ("", None, ("outer_cap_fraction", "rcmethod")),
        ),
        (
            fold_stebbs_physics,
            {"stebbs": {"enabled": False}, "setpoint": 0, "same_albedo_wall": 0},
            ("", "stebbs", ("same_albedo_wall", "setpoint")),
        ),
        (
            fold_storage_heat_ohm_inc_qf,
            {"storage_heat": {"ohm": {"ohm_inc_qf": 0, "ohmincqf": 0}}},
            ("storage_heat.ohm", None, ("ohm_inc_qf", "ohmincqf")),
        ),
        (
            fold_storage_heat_ohm_inc_qf,
            {"storage_heat": {"ohm": {"include_qf": False}, "ohm_inc_qf": 0}},
            ("storage_heat", "ohm.include_qf", ("ohm_inc_qf",)),
        ),
    ],
)
def test_a_physics_fold_reports_the_clash_it_finds(fold, values, expected) -> None:
    err = _clash(fold, copy.deepcopy(values), "ModelPhysics")
    assert _fields(err) == expected


def test_a_built_stebbs_object_beside_flat_switches_is_reported() -> None:
    """``from_df_state`` passes a built object; a flat sibling still clashes."""
    built = StebbsPhysics()
    err = _clash(
        fold_stebbs_physics,
        {"stebbs": built, "setpoint": 0, "same_albedo_roof": 0},
        "ModelPhysics",
    )
    assert _fields(err) == ("", "stebbs", ("same_albedo_roof", "setpoint"))


def test_a_new_ohm_clash_keeps_the_existing_message() -> None:
    """The block-and-sibling OHMIncQF clash keeps the words it raised before."""
    err = _clash(
        fold_storage_heat_ohm_inc_qf,
        {"storage_heat": {"ohm": {"include_qf": False}, "ohm_inc_qf": 0}},
        "ModelPhysics",
    )
    assert str(err) == (
        "ModelPhysics: 'storage_heat.ohm' cannot be combined with sibling "
        "keys ['ohm_inc_qf']."
    )


def test_a_model_rename_reports_the_deprecated_spelling() -> None:
    old, new = next(iter(MODELPHYSICS_RENAMES.items()))
    err = _clash(apply_field_renames, {old: 0, new: 1}, MODELPHYSICS_RENAMES, "M")
    assert _fields(err) == ("", new, (old,))
    assert str(err) == (
        f"M: both '{old}' (deprecated) and '{new}' are present. Use only '{new}'."
    )


def test_a_raw_rename_reports_the_path_it_was_found_at() -> None:
    cfg = {"model": {"physics": {"netradiationmethod": 1, "net_radiation": 3}}}
    err = _clash(rename_keys_recursive, cfg, RAW_YAML_FIELD_RENAMES)
    assert _fields(err) == ("model.physics", "net_radiation", ("netradiationmethod",))

    cfg = {"model": {"physics": {"stebbs": {"outer_cap_fraction": 0, "rcmethod": 1}}}}
    err = _clash(rename_keys_recursive, cfg, RAW_YAML_FIELD_RENAMES)
    assert _fields(err) == (
        "model.physics.stebbs",
        None,
        ("outer_cap_fraction", "rcmethod"),
    )


def test_a_raw_rename_names_the_parent_as_written() -> None:
    """Below a renamed parent, the path is the one the input holds."""
    cfg = {
        "model": {"physics": {"stebbsmethod": {"outer_cap_fraction": 0, "rcmethod": 1}}}
    }
    err = _clash(rename_keys_recursive, cfg, RAW_YAML_FIELD_RENAMES)
    assert _fields(err) == (
        "model.physics.stebbsmethod",
        None,
        ("outer_cap_fraction", "rcmethod"),
    )
    # The message still names the current-name location, as before.
    assert "at model.physics.stebbs." in str(err)


@pytest.mark.parametrize(
    "physics, expected",
    [
        ({"stebbs": 0, "stebbsmethod": 1}, ("", "stebbs", ("stebbsmethod",))),
        (
            {"stebbsmethod": 0, "stebbs_method": 1},
            ("", None, ("stebbs_method", "stebbsmethod")),
        ),
        (
            {"stebbs": {"enabled": False}, "setpoint": 0},
            ("", "stebbs", ("setpoint",)),
        ),
        (
            {"stebbsmethod": {"enabled": False}, "setpoint": 0},
            ("", "stebbsmethod", ("setpoint",)),
        ),
        (
            {"stebbs": {"enabled": False, "outer_cap_fraction": 0, "rcmethod": 1}},
            ("stebbs", None, ("outer_cap_fraction", "rcmethod")),
        ),
        (
            {"stebbsmethod": {"enabled": False, "outer_cap_fraction": 0, "rcmethod": 1}},
            ("stebbsmethod", None, ("outer_cap_fraction", "rcmethod")),
        ),
        (
            {"outer_cap_fraction": 0, "rcmethod": 1},
            ("", None, ("outer_cap_fraction", "rcmethod")),
        ),
    ],
    ids=[
        "master-and-alias",
        "two-aliases",
        "nested-and-flat",
        "aliased-nested-and-flat",
        "nested-leaves",
        "aliased-nested-leaves",
        "flat-leaves",
    ],
)
def test_the_raw_stebbs_reader_reports_clashes_as_data(physics, expected) -> None:
    """Each clash the raw reader finds names the keys the input holds."""
    err = _clash(get_stebbs_block, physics)
    assert _fields(err) == expected


def test_the_error_keeps_its_attributes_when_copied() -> None:
    err = SpellingClashError("m", path="p", kept="k", set_aside=("a", "b"))
    err.add_note("a note")
    for clone in (copy.deepcopy(err), pickle.loads(pickle.dumps(err))):
        assert isinstance(clone, SpellingClashError)
        assert str(clone) == "m"
        assert _fields(clone) == ("p", "k", ("a", "b"))
        assert clone.__notes__ == ["a note"]


def test_the_model_loader_message_is_unchanged() -> None:
    """``SUEWSConfig`` users still see the fold's own words."""
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    cfg = yaml.safe_load(text)
    physics = cfg["model"]["physics"]
    physics["snow_use"] = copy.deepcopy(physics["snow"])
    with pytest.raises(ValueError) as info:
        SUEWSConfig.from_dict(cfg)
    assert (
        "ModelPhysics: both 'snow' and 'snow_use' are present. Use only 'snow'."
        in str(info.value)
    )
