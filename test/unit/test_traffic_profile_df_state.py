"""``df_state`` export of an unread, fully null traffic profile day (gh#2491).

``suews_phys_anthro.f95`` reads ``TraffProf_24hr`` only under the detailed QF
methods (emissions units digit 4-6), and ``suews validate --science-fixes apply``
nulls every slot of ``co2.profile_traffic_24hr`` under units digit 1-3. In
``df_state`` an all-NaN day encodes ``day=None``, so such a day used to be
refused at export, and ``SUEWSSimulation`` could not load the repaired
configuration. Where the profile is unread, a fully null day is now exported as
the default uniform profile; where it is read, or with no scheme context, the
export stays strict.
"""

import copy
from importlib.resources import files

import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.human_activity import (
    _hourly_profile_to_df_state_cols,  # ruff: ignore[import-private-name]
)
from supy.data_model.core.profile import HourlyProfile

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.core,
    pytest.mark.contract("C-VALID", "C-ROUNDTRIP"),
]

DAYS = ("working_day", "holiday")
UNIFORM = 1.0 / 24.0


@pytest.fixture(scope="module")
def sample_dict() -> dict:
    text = (
        files("supy")
        .joinpath("sample_data/sample_config.yml")
        .read_text(encoding="utf-8")
    )
    return yaml.safe_load(text)


def _with_traffic(sample: dict, emissions: int, days: dict) -> dict:
    data = copy.deepcopy(sample)
    data["model"]["physics"]["emissions"] = {"value": emissions}
    co2 = data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]
    co2["profile_traffic_24hr"].update(days)
    return data


def _null_day() -> dict:
    return {str(h): None for h in range(1, 25)}


@pytest.mark.parametrize("emissions", [1, 2, 3, 12])
def test_unread_all_null_days_export_as_default(sample_dict, emissions):
    """Units digit 1-3: both fully null days export as the uniform default and read back."""
    # ARRANGE
    data = _with_traffic(sample_dict, emissions, {d: _null_day() for d in DAYS})
    cfg = SUEWSConfig.from_dict(data)

    # ACT
    df_state = cfg.to_df_state()

    # ASSERT: no NaN reaches df_state, every slot is the default, and it reads back
    traffic = df_state["traffprof_24hr"].iloc[0]
    assert len(traffic) == 48
    assert traffic.notna().all()
    assert (traffic == UNIFORM).all()
    SUEWSConfig.from_df_state(df_state)


def test_unread_single_null_day_keeps_the_other_day(sample_dict):
    """Only the fully null day is replaced; the given day is exported unchanged."""
    # ARRANGE
    holiday = {str(h): 0.5 for h in range(1, 25)}
    data = _with_traffic(
        sample_dict, 2, {"working_day": _null_day(), "holiday": holiday}
    )

    # ACT
    traffic = SUEWSConfig.from_dict(data).to_df_state()["traffprof_24hr"].iloc[0]

    # ASSERT
    assert all(traffic[f"({h}, 0)"] == pytest.approx(UNIFORM) for h in range(24))
    assert all(traffic[f"({h}, 1)"] == pytest.approx(0.5) for h in range(24))


def test_unread_partial_null_day_is_not_filled(sample_dict):
    """A day with only some slots null is not a fully null day and is exported as given."""
    # ARRANGE
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = {"value": 2}
    co2 = data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"]
    expected = dict(co2["profile_traffic_24hr"]["working_day"])
    co2["profile_traffic_24hr"]["working_day"]["7"] = None

    # ACT
    traffic = SUEWSConfig.from_dict(data).to_df_state()["traffprof_24hr"].iloc[0]

    # ASSERT
    assert traffic.isna().sum() == 1
    assert traffic.isna()["(6, 0)"]
    assert traffic["(7, 0)"] == pytest.approx(float(expected["8"]))


def test_export_without_unread_default_stays_strict():
    """With no scheme context the helper still refuses a fully null day."""
    # ARRANGE
    profile = HourlyProfile.model_construct(
        working_day=_null_day(), holiday={str(h): UNIFORM for h in range(1, 25)}
    )

    # ACT / ASSERT
    with pytest.raises(ValueError, match=r"all-null traffprof_24hr\.working_day"):
        _hourly_profile_to_df_state_cols(profile, 1, "traffprof_24hr")


def test_unread_default_fills_null_day_in_helper():
    """``unread_default`` replaces a ``None`` day and an all-null day with the default's days."""
    # ARRANGE
    profile = HourlyProfile.model_construct(working_day=None, holiday=_null_day())

    # ACT
    cols = _hourly_profile_to_df_state_cols(
        profile, 1, "traffprof_24hr", unread_default=HourlyProfile()
    )

    # ASSERT
    values = [v for k, v in cols.items() if k[0] == "traffprof_24hr"]
    assert len(values) == 48
    assert all(v == UNIFORM for v in values)
