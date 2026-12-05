"""Irrigation weekday flags (``irrigation.daywat``) accept only 0 or 1 (gh#517).

The kernel holds ``IRRIG_daywater%<day>_flag`` as a real but uses it as an
on/off switch, so the data model rejects any other value at load time and
re-checks it before export and engine runs. The schema shape, defaults and the
meaning of 0 and 1 are unchanged.
"""

from __future__ import annotations

import copy
from importlib.resources import files
from pathlib import Path

import numpy as np
from pydantic import ValidationError
import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.human_activity import IrrigationParams

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID", "C-ERROR")]

_INVALID_FLAGS = [0.5, 2.0, -1.0, -999.0, 1.0000001, float("nan"), float("inf")]


@pytest.fixture(scope="module")
def _sample_config_template() -> dict:
    resource = files("supy").joinpath("sample_data", "sample_config.yml")
    return yaml.safe_load(resource.read_text(encoding="utf-8"))


def _with_daywat(template: dict, value: float, water_use: int) -> dict:
    cfg = copy.deepcopy(template)
    cfg["model"]["physics"]["water_use"] = {"value": water_use}
    cfg["sites"][0]["properties"]["irrigation"]["daywat"]["wednesday"] = value
    return cfg


@pytest.mark.cfg
@pytest.mark.parametrize("value", [0, 1, 0.0, 1.0])
def test_daywat_accepts_zero_and_one(value: float) -> None:
    irr = IrrigationParams(daywat={"monday": value, "sunday": None})
    assert irr.daywat.monday == float(value)
    assert irr.daywat.sunday is None


@pytest.mark.cfg
@pytest.mark.parametrize("value", _INVALID_FLAGS)
def test_daywat_rejects_other_values(value: float) -> None:
    with pytest.raises(ValidationError, match=r"irrigation\.daywat flags must be 0"):
        IrrigationParams(daywat={"monday": value})


@pytest.mark.cfg
def test_daywatper_fractions_still_accepted() -> None:
    """``daywatper`` shares the weekly profile type but holds fractions."""
    irr = IrrigationParams(daywatper={"monday": 0.5})
    assert irr.daywatper.monday == 0.5


@pytest.mark.cfg
@pytest.mark.parametrize("water_use", [0, 1], ids=["modelled", "observed"])
def test_suews_config_rejects_invalid_daywat(
    _sample_config_template: dict, tmp_path: Path, water_use: int
) -> None:
    """Rejected through mapping and YAML loads, whether or not irrigation is modelled."""
    bad_cfg = _with_daywat(_sample_config_template, 0.5, water_use)

    with pytest.raises(ValidationError, match=r"wednesday=0\.5"):
        SUEWSConfig(**copy.deepcopy(bad_cfg))

    path_yaml = tmp_path / "bad_daywat.yml"
    path_yaml.write_text(yaml.safe_dump(bad_cfg), encoding="utf-8")
    with pytest.raises(ValueError, match=r"irrigation\.daywat flags must be 0"):
        SUEWSConfig.from_yaml(path_yaml)


@pytest.mark.cfg
def test_suews_config_accepts_valid_daywat(_sample_config_template: dict) -> None:
    cfg = SUEWSConfig(**_with_daywat(_sample_config_template, 1.0, 1))
    assert cfg.sites[0].properties.irrigation.daywat.wednesday == 1.0


@pytest.mark.cfg
def test_from_df_state_rejects_invalid_daywat() -> None:
    """The legacy ``df_state`` route reaches the same check."""
    df_state = IrrigationParams(daywat={"monday": 1.0}).to_df_state(grid_id=1)
    df_state.loc[1, ("daywat", "(1,)")] = 0.5  # (1,) is Monday
    with pytest.raises(ValidationError, match=r"monday=0\.5"):
        IrrigationParams.from_df_state(df_state, grid_id=1)


@pytest.mark.cfg
def test_from_dict_rejects_invalid_daywat(_sample_config_template: dict) -> None:
    """The public validated dict loader reaches the same check."""
    bad_cfg = _with_daywat(_sample_config_template, 0.5, 0)
    with pytest.raises(ValueError, match=r"wednesday=0\.5"):
        SUEWSConfig.from_dict(bad_cfg)


@pytest.mark.cfg
def test_full_config_from_df_state_rejects_invalid_daywat(
    _sample_config_template: dict,
) -> None:
    """A whole-configuration ``df_state`` carrying a bad flag is refused."""
    df_state = SUEWSConfig(**copy.deepcopy(_sample_config_template)).to_df_state()
    df_state.loc[df_state.index[0], ("daywat", "(1,)")] = 0.5
    with pytest.raises(ValidationError, match=r"irrigation\.daywat flags must be 0"):
        SUEWSConfig.from_df_state(df_state)


@pytest.mark.cfg
def test_post_load_mutation_rejected_before_export_and_engine(
    _sample_config_template: dict,
) -> None:
    """A flag changed after loading cannot reach ``df_state`` or the engine.

    ``WeeklyProfile`` does not validate assignment, so the execution boundary
    (``validate_scheme_gated_parameters``) re-checks the flags.
    """
    cfg = SUEWSConfig(**copy.deepcopy(_sample_config_template))
    cfg.sites[0].properties.irrigation.daywat.monday = 0.5

    with pytest.raises(ValueError, match=r"got monday=0\.5"):
        cfg.to_df_state()
    with pytest.raises(ValueError, match=r"got monday=0\.5"):
        cfg.validate_for_engine()


@pytest.mark.cfg
def test_unchecked_construction_bypass_is_explicit(
    _sample_config_template: dict,
) -> None:
    """``use_conditional_validation=False`` is the documented unchecked route.

    It constructs without validating, so the flag check does not run there;
    the validated routes above are the ones that guarantee 0 or 1.
    """
    bad_cfg = _with_daywat(_sample_config_template, 0.5, 0)
    cfg = SUEWSConfig.from_dict(bad_cfg, use_conditional_validation=False)
    assert isinstance(cfg, SUEWSConfig)


@pytest.mark.cfg
@pytest.mark.parametrize(
    "value", [np.int64(0), np.int64(1), np.float32(1.0), np.float64(0.0), 1, 0.0]
)
def test_post_load_valid_flag_still_exports(
    _sample_config_template: dict, value: object
) -> None:
    """A valid flag assigned after loading, NumPy scalars included, still exports."""
    cfg = SUEWSConfig(**copy.deepcopy(_sample_config_template))
    cfg.sites[0].properties.irrigation.daywat.monday = value
    df_state = cfg.to_df_state()
    assert float(df_state.iloc[0]["daywat", "(1,)"]) == float(value)


@pytest.mark.cfg
def test_multi_grid_df_state_round_trip_keeps_unset_flag(
    _sample_config_template: dict,
) -> None:
    """An unset flag becomes NaN in a multi-grid ``df_state`` and must reload.

    Under observed water use ``daywat`` is not read, so ``None`` is accepted;
    combining it with a second grid's ``0.0`` gives a float column holding NaN.
    """
    cfg_dict = copy.deepcopy(_sample_config_template)
    cfg_dict["model"]["physics"]["water_use"] = {"value": 1}
    site_two = copy.deepcopy(cfg_dict["sites"][0])
    site_two["name"] = "site_two"
    site_two["gridiv"] = 2
    site_two["properties"]["irrigation"]["daywat"]["monday"] = None
    cfg_dict["sites"].append(site_two)

    df_state = SUEWSConfig(**cfg_dict).to_df_state()
    reloaded = SUEWSConfig.from_df_state(df_state)
    assert reloaded.sites[1].properties.irrigation.daywat.monday is None
    assert reloaded.sites[0].properties.irrigation.daywat.monday == 0.0


@pytest.mark.cfg
def test_whole_profile_replacement_rejected_at_boundary(
    _sample_config_template: dict, tmp_path: Path
) -> None:
    """Replacing ``daywat`` with a plain mapping after loading is still checked.

    Observed water use does not read the flags, so only this check can catch
    the bad value before it is exported.
    """
    cfg = SUEWSConfig(**_with_daywat(_sample_config_template, 0.0, 1))
    cfg.sites[0].properties.irrigation.daywat = {"monday": 0.5}

    with pytest.raises(ValueError, match=r"got monday=0\.5"):
        cfg.validate_for_engine()
    with pytest.raises(ValueError, match=r"got monday=0\.5"):
        cfg.to_yaml(str(tmp_path / "replaced.yml"))
