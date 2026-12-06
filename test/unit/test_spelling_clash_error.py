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
    ],
)
def test_a_physics_fold_reports_the_clash_it_finds(fold, values, expected) -> None:
    err = _clash(fold, copy.deepcopy(values), "ModelPhysics")
    assert _fields(err) == expected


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


def test_the_raw_stebbs_reader_reports_clashes_as_data() -> None:
    err = _clash(get_stebbs_block, {"stebbs": 0, "stebbsmethod": 1})
    assert _fields(err) == ("", "stebbs", ("stebbsmethod",))
    err = _clash(get_stebbs_block, {"stebbs": {"enabled": False}, "setpoint": 0})
    assert _fields(err) == ("", "stebbs", ("setpoint",))


def test_the_error_keeps_its_attributes_when_copied() -> None:
    err = SpellingClashError("m", path="p", kept="k", set_aside=("a", "b"))
    for clone in (copy.deepcopy(err), pickle.loads(pickle.dumps(err))):
        assert isinstance(clone, SpellingClashError)
        assert str(clone) == "m"
        assert _fields(clone) == ("p", "k", ("a", "b"))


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
