"""Irrigation weekday flags (``irrigation.daywat``) accept only 0 or 1 where read (gh#517).

The kernel holds ``IRRIG_daywater%<day>_flag`` as a real but uses it as an
on/off switch, so where modelled water use reads the flags the data model
rejects any other value. Under observed water use the flags are not read: any
finite value is kept as a placeholder, as for other parameters of a
switched-off scheme. Whether the flags are read is decided from the water-use
method the configuration holds, so a site built under one method and placed in
a configuration with the other is judged by the configuration. The schema
shape, defaults and the meaning of 0 and 1 are unchanged.
"""

from __future__ import annotations

import calendar
import copy
from importlib.resources import files
from pathlib import Path
import warnings

import pandas as pd
from pydantic import ValidationError
import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.human_activity import IrrigationParams
from supy.data_model.core.physics_written import respell_options

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID", "C-ERROR")]

_INVALID_FLAGS = [0.5, 2.0, -1.0, -999.0, 1.0000001, float("nan"), float("inf")]
_FINITE_PLACEHOLDERS = [0.5, 2.0, -1.0, -999.0]
_NON_FINITE = [float("nan"), float("inf"), float("-inf")]
_WEEKDAYS = tuple(day.lower() for day in calendar.day_name)


@pytest.fixture(scope="module")
def _sample_config_template() -> dict:
    resource = files("supy").joinpath("sample_data", "sample_config.yml")
    return yaml.safe_load(resource.read_text(encoding="utf-8"))


def _with_daywat(
    template: dict, value: float, water_use: int, day: str = "wednesday"
) -> dict:
    cfg = copy.deepcopy(template)
    cfg["model"]["physics"]["water_use"] = {"value": water_use}
    respell_options(cfg)
    cfg["sites"][0]["properties"]["irrigation"]["daywat"][day] = value
    return cfg


@pytest.mark.cfg
@pytest.mark.parametrize("value", [0, 1, 0.0, 1.0])
def test_daywat_accepts_zero_and_one(value: float) -> None:
    irr = IrrigationParams(daywat={"monday": value, "sunday": None})
    assert irr.daywat.monday == float(value)
    assert irr.daywat.sunday is None


@pytest.mark.cfg
@pytest.mark.parametrize("value", _INVALID_FLAGS)
@pytest.mark.parametrize("day", _WEEKDAYS)
def test_daywat_rejects_other_values(day: str, value: float) -> None:
    """Built on its own, with no water-use method, every weekday is checked."""
    with pytest.raises(ValidationError, match=rf"got {day}="):
        IrrigationParams(daywat={day: value})


@pytest.mark.cfg
@pytest.mark.parametrize("day", _WEEKDAYS)
def test_modelled_water_use_rejects_fraction_on_every_day(
    _sample_config_template: dict, day: str
) -> None:
    with pytest.raises(ValueError, match=rf"flags must be 0 .*got {day}=0\.5"):
        SUEWSConfig.from_dict(_with_daywat(_sample_config_template, 0.5, 0, day))


@pytest.mark.cfg
def test_daywatper_fractions_still_accepted() -> None:
    """``daywatper`` shares the weekly profile type but holds fractions."""
    irr = IrrigationParams(daywatper={"monday": 0.5})
    assert irr.daywatper.monday == 0.5


@pytest.mark.cfg
def test_suews_config_rejects_invalid_daywat(
    _sample_config_template: dict, tmp_path: Path
) -> None:
    """Under modelled water use: rejected through mapping, from_dict and YAML loads."""
    bad_cfg = _with_daywat(_sample_config_template, 0.5, 0)

    with pytest.raises(ValidationError, match=r"wednesday=0\.5"):
        SUEWSConfig(**copy.deepcopy(bad_cfg))

    with pytest.raises(ValueError, match=r"wednesday=0\.5"):
        SUEWSConfig.from_dict(copy.deepcopy(bad_cfg))

    path_yaml = tmp_path / "bad_daywat.yml"
    path_yaml.write_text(yaml.safe_dump(bad_cfg), encoding="utf-8")
    with pytest.raises(ValueError, match=r"irrigation\.daywat flags must be 0"):
        SUEWSConfig.from_yaml(path_yaml)


@pytest.mark.cfg
@pytest.mark.parametrize("value", _FINITE_PLACEHOLDERS)
def test_observed_water_use_keeps_finite_placeholder(
    _sample_config_template: dict, tmp_path: Path, value: float
) -> None:
    """Observed water use does not read the flags, so a finite placeholder loads.

    It also survives a YAML and a ``df_state`` round trip unchanged.
    """
    cfg = SUEWSConfig.from_dict(_with_daywat(_sample_config_template, value, 1))
    assert cfg.sites[0].properties.irrigation.daywat.wednesday == value

    path_yaml = tmp_path / "observed_daywat.yml"
    cfg.to_yaml(str(path_yaml))
    from_yaml = SUEWSConfig.from_yaml(path_yaml)
    assert from_yaml.sites[0].properties.irrigation.daywat.wednesday == value

    from_df = SUEWSConfig.from_df_state(cfg.to_df_state())
    assert from_df.sites[0].properties.irrigation.daywat.wednesday == value


@pytest.mark.cfg
@pytest.mark.parametrize("value", _NON_FINITE)
def test_observed_water_use_still_refuses_non_finite(
    _sample_config_template: dict, value: float
) -> None:
    """A non-finite value is no placeholder: the engine reader refuses it too."""
    with pytest.raises(ValueError, match=r"must be finite numbers or null"):
        SUEWSConfig.from_dict(_with_daywat(_sample_config_template, value, 1))


@pytest.mark.cfg
def test_site_from_observed_config_is_judged_by_its_new_config(
    _sample_config_template: dict,
) -> None:
    """A site keeping a placeholder under observed water use cannot join a modelled one."""
    observed = SUEWSConfig.from_dict(_with_daywat(_sample_config_template, 0.5, 1))
    modelled = SUEWSConfig.from_dict(copy.deepcopy(_sample_config_template))

    with pytest.raises(ValidationError, match=r"got wednesday=0\.5"):
        SUEWSConfig(model=modelled.model, sites=observed.sites)


@pytest.mark.cfg
def test_switching_to_modelled_after_load_is_refused_at_export(
    _sample_config_template: dict,
) -> None:
    """The handoff checks the method the configuration holds when it is exported."""
    cfg = SUEWSConfig.from_dict(_with_daywat(_sample_config_template, 0.5, 1))
    cfg.model.physics.water_use = modelled_water_use(_sample_config_template)

    with pytest.raises(ValueError, match=r"got wednesday=0\.5"):
        cfg.to_df_state()


@pytest.mark.cfg
def test_selector_outside_the_physics_block_does_not_relax_the_check(
    _sample_config_template: dict,
) -> None:
    """Only ``model.physics.water_use`` decides; a stray key elsewhere is refused outright."""
    data = _with_daywat(_sample_config_template, 0.5, 0)
    del data["model"]["physics"]["water_use"]
    data["model"]["physics"]["hydrology"] = {"water_use": 1}

    with pytest.raises(ValidationError, match=r"model\.physics\.hydrology"):
        SUEWSConfig(**data)


def modelled_water_use(template: dict):
    """The sample's own (modelled) water-use selector, as a validated value."""
    return SUEWSConfig.from_dict(copy.deepcopy(template)).model.physics.water_use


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
def test_config_from_df_state_refuses_fraction_at_export(
    _sample_config_template: dict,
) -> None:
    """The legacy ``df_state`` assembly is checked at the engine handoff.

    ``SUEWSConfig.from_df_state`` builds the configuration without the
    construction-time checks, so the configuration-level rule refuses the flag
    when the configuration is next handed on.
    """
    df_state = SUEWSConfig(
        **_with_daywat(_sample_config_template, 0.0, 0)
    ).to_df_state()
    df_state[("daywat", "(1,)")] = 0.5  # (1,) is Monday

    reloaded = SUEWSConfig.from_df_state(df_state)

    with pytest.raises(ValueError, match=r"got monday=0\.5"):
        reloaded.to_df_state()


def _multi_grid_with_unset_monday(template: dict) -> dict:
    """Two grids under observed water use; the second leaves monday unset."""
    cfg = _with_daywat(template, 0.0, 1)
    site_two = copy.deepcopy(cfg["sites"][0])
    site_two["name"] = "site_two"
    site_two["gridiv"] = 2
    site_two["properties"]["irrigation"]["daywat"]["monday"] = None
    cfg["sites"].append(site_two)
    return cfg


@pytest.mark.cfg
def test_multi_grid_df_state_round_trip_keeps_unset_flag(
    _sample_config_template: dict,
) -> None:
    """An unset flag becomes NaN in a multi-grid ``df_state`` and must reload.

    Under observed water use ``daywat`` is not read, so ``None`` is accepted;
    combining it with the other grid's ``0.0`` gives a float column holding NaN.
    """
    df_state = SUEWSConfig(
        **_multi_grid_with_unset_monday(_sample_config_template)
    ).to_df_state()

    reloaded = SUEWSConfig.from_df_state(df_state)

    assert reloaded.sites[1].properties.irrigation.daywat.monday is None
    assert reloaded.sites[0].properties.irrigation.daywat.monday == 0.0


@pytest.mark.cfg
def test_df_state_nan_flag_refused_under_modelled_water_use(
    _sample_config_template: dict,
) -> None:
    """Where modelled water use reads the flags, a NaN flag is not read as unset."""
    df_state = SUEWSConfig(
        **_multi_grid_with_unset_monday(_sample_config_template)
    ).to_df_state()
    df_state["waterusemethod", "0"] = 0

    with pytest.raises(ValidationError, match=r"got monday=nan"):
        SUEWSConfig.from_df_state(df_state)


@pytest.mark.cfg
def test_from_dict_rejects_sentinel_daywat(_sample_config_template: dict) -> None:
    """Where the flags are read, the ``-999`` missing-value sentinel is not a flag."""
    with pytest.raises(ValueError, match=r"wednesday=-999"):
        SUEWSConfig.from_dict(_with_daywat(_sample_config_template, -999.0, 0))


def _df_state_with_monday(template: dict, water_use: int, cell, dtype: str):
    """Export the sample, then store Monday's flag as ``cell`` in a ``dtype`` column."""
    df_state = SUEWSConfig(**_with_daywat(template, 0.0, water_use)).to_df_state()
    column = ("daywat", "(1,)")  # (1,) is Monday
    df_state[column] = df_state[column].astype(dtype)
    df_state.loc[df_state.index[0], column] = cell
    return df_state


@pytest.mark.cfg
@pytest.mark.parametrize(
    ("cell", "dtype"),
    [(None, "object"), (float("nan"), "float64"), (pd.NA, "Float64")],
    ids=["object-none", "float-nan", "nullable-na"],
)
def test_df_state_missing_flag_refused_under_modelled_water_use(
    _sample_config_template: dict, cell, dtype: str
) -> None:
    """Modelled water use reads every flag, so no missing form is read as unset."""
    df_state = _df_state_with_monday(_sample_config_template, 0, cell, dtype)

    with pytest.raises(ValidationError, match=r"got monday=nan"):
        SUEWSConfig.from_df_state(df_state)


@pytest.mark.cfg
@pytest.mark.parametrize(
    ("cell", "dtype"),
    [(None, "object"), (float("nan"), "float64"), (pd.NA, "Float64")],
    ids=["object-none", "float-nan", "nullable-na"],
)
def test_df_state_missing_flag_unset_under_observed_water_use(
    _sample_config_template: dict, cell, dtype: str
) -> None:
    """Observed water use does not read the flags, so any missing form is unset."""
    df_state = _df_state_with_monday(_sample_config_template, 1, cell, dtype)

    reloaded = SUEWSConfig.from_df_state(df_state)

    assert reloaded.sites[0].properties.irrigation.daywat.monday is None


@pytest.mark.cfg
def test_standalone_df_state_round_trip_keeps_unset_flag() -> None:
    """A component read on its own has no water-use method; unset stays unset."""
    df_state = IrrigationParams(daywat={"monday": None}).to_df_state(grid_id=1)

    reloaded = IrrigationParams.from_df_state(df_state, grid_id=1)

    assert reloaded.daywat.monday is None


@pytest.mark.cfg
def test_infinite_flag_refused_whatever_the_pandas_options(
    _sample_config_template: dict,
) -> None:
    """``mode.use_inf_as_na`` (pandas 2.x) must not turn infinity into unset."""
    df_state = _df_state_with_monday(
        _sample_config_template, 1, float("inf"), "float64"
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", FutureWarning)  # the option is deprecated
        try:
            pd.get_option("mode.use_inf_as_na")
        except (KeyError, pd.errors.OptionError):
            pytest.skip("this pandas has no mode.use_inf_as_na option")
        with (
            pd.option_context("mode.use_inf_as_na", True),
            pytest.raises(ValidationError, match=r"monday=inf"),
        ):
            SUEWSConfig.from_df_state(df_state)


@pytest.mark.cfg
def test_unchecked_route_keeps_invalid_flag(_sample_config_template: dict) -> None:
    """The named bypass constructs without the flag check; the checked load refuses."""
    data = _with_daywat(_sample_config_template, 0.5, 0)

    with pytest.raises(ValueError, match=r"wednesday=0\.5"):
        SUEWSConfig.from_dict(data)
    unchecked = SUEWSConfig.from_dict(data, use_conditional_validation=False)

    # model_construct leaves nested input as given (here, plain mappings).
    node = unchecked.sites[0]
    for key in ("properties", "irrigation", "daywat", "wednesday"):
        node = node[key] if isinstance(node, dict) else getattr(node, key)
    assert node == pytest.approx(0.5)
