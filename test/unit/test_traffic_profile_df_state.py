"""``df_state`` export of an unread, fully null traffic profile day (gh#2491).

``suews_phys_anthro.f95`` reads ``TraffProf_24hr`` only under the detailed QF
methods (emissions units digit 4-6), and ``suews validate --science-fixes apply``
nulls every slot of ``co2.profile_traffic_24hr`` under emissions 1, 2 and 3
(units digit 1-3 also covers the CO2 methods such as 12, where the repair keeps
the profile). In
``df_state`` an all-NaN day encodes ``day=None``, so such a day used to be
refused at export, and ``SUEWSSimulation`` could not load the repaired
configuration. Where the profile is unread, a fully null day is now exported as
the default uniform profile; where it is read, or with no scheme context, the
export stays strict.
"""

import copy
from importlib.resources import files
from types import SimpleNamespace

import pytest
import yaml

from supy.data_model.core import SUEWSConfig
from supy.data_model.core.human_activity import (
    CO2Params,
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
    source = cfg.sites[0].properties.anthropogenic_emissions.co2.profile_traffic_24hr
    for day in DAYS:  # the export does not fill the configuration in place
        assert all(v is None for v in getattr(source, day).values())
    reread = SUEWSConfig.from_df_state(df_state)
    profile = reread.sites[
        0
    ].properties.anthropogenic_emissions.co2.profile_traffic_24hr
    for day in DAYS:
        assert getattr(profile, day) == pytest.approx({
            str(h): UNIFORM for h in range(1, 25)
        })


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


def test_unread_default_does_not_fill_an_incomplete_day():
    """A day with missing hour keys is refused even when the profile is unread."""
    # ARRANGE
    profile = HourlyProfile.model_construct(
        working_day={"1": None}, holiday={str(h): UNIFORM for h in range(1, 25)}
    )

    # ACT / ASSERT
    with pytest.raises(ValueError, match=r"incomplete traffprof_24hr\.working_day"):
        _hourly_profile_to_df_state_cols(
            profile, 1, "traffprof_24hr", unread_default=HourlyProfile()
        )


def _inject_null_working_day(co2: CO2Params) -> None:
    """Put a complete all-null working day on *co2*, bypassing validation."""
    co2.__dict__["profile_traffic_24hr"] = HourlyProfile.model_construct(
        working_day=_null_day(),
        holiday={str(h): UNIFORM for h in range(1, 25)},
    )


@pytest.mark.parametrize("emissions", [0, 4, 5, 6, 14])
def test_co2_export_stays_strict_where_not_unread_while_active(sample_dict, emissions):
    """Read (units digit 4-6) and inactive (0) emissions keep the CO2 export strict.

    The export is called on the CO2 block, which keeps its parent configuration.
    A read profile is refused first by that configuration's re-validation at
    export (the loader's own rule, ``exit_gate``); an inactive one reaches the
    exporter's strict check.
    """
    # ARRANGE
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = {"value": emissions}
    cfg = SUEWSConfig.from_dict(data)
    co2 = cfg.sites[0].properties.anthropogenic_emissions.co2
    _inject_null_working_day(co2)
    refusal = (
        r"all-null traffprof_24hr\.working_day"
        if emissions == 0
        else r"profile_traffic_24hr\.working_day\.1, .* are null while the owning "
        r"scheme reads every hour"
    )

    # ACT / ASSERT
    with pytest.raises(ValueError, match=refusal):
        co2.to_df_state(1)


def test_detached_co2_export_stays_strict():
    """With no parent configuration the emissions code is unknown: strict export."""
    # ARRANGE
    co2 = CO2Params()
    _inject_null_working_day(co2)

    # ACT / ASSERT
    with pytest.raises(ValueError, match=r"all-null traffprof_24hr\.working_day"):
        co2.to_df_state(1)


@pytest.mark.parametrize("emissions", [2, 12])
def test_co2_export_fills_where_unread_while_active(sample_dict, emissions):
    """The same direct CO2 export fills the day when the traffic profile is unread."""
    # ARRANGE
    data = copy.deepcopy(sample_dict)
    data["model"]["physics"]["emissions"] = {"value": emissions}
    cfg = SUEWSConfig.from_dict(data)  # held: the CO2 block keeps only a weak reference
    co2 = cfg.sites[0].properties.anthropogenic_emissions.co2
    _inject_null_working_day(co2)

    # ACT
    traffic = co2.to_df_state(1)["traffprof_24hr"].iloc[0]

    # ASSERT
    assert list(traffic) == pytest.approx([UNIFORM] * 48)


def test_unread_default_does_not_fill_a_day_with_extra_keys():
    """A null day carrying a key beyond 1..24 is refused rather than replaced."""
    # ARRANGE
    working_day = {**_null_day(), "25": 0.5}
    profile = HourlyProfile.model_construct(
        working_day=working_day, holiday={str(h): UNIFORM for h in range(1, 25)}
    )

    # ACT / ASSERT
    with pytest.raises(ValueError, match=r"all-null traffprof_24hr\.working_day"):
        _hourly_profile_to_df_state_cols(
            profile, 1, "traffprof_24hr", unread_default=HourlyProfile()
        )


def test_unread_default_fills_two_none_days_in_helper():
    """Both days ``None`` used to be refused; with ``unread_default`` both take the default."""
    # ARRANGE
    profile = HourlyProfile.model_construct(working_day=None, holiday=None)

    # ACT
    cols = _hourly_profile_to_df_state_cols(
        profile, 1, "traffprof_24hr", unread_default=HourlyProfile()
    )

    # ASSERT
    values = [v for k, v in cols.items() if k[0] == "traffprof_24hr"]
    assert values == pytest.approx([UNIFORM] * 48)
    with pytest.raises(ValueError, match="both working_day=None and holiday=None"):
        _hourly_profile_to_df_state_cols(profile, 1, "traffprof_24hr")


class _ParentStub:
    """Weak-referenceable stand-in for a configuration that holds only ``emissions``."""

    def __init__(self, emissions: int) -> None:
        self.model = SimpleNamespace(physics={"emissions": emissions})


@pytest.mark.parametrize(
    ("emissions", "unread"),
    [
        (0, False),
        (7, False),
        (1, True),
        (2, True),
        (3, True),
        (12, True),
        (4, False),
        (5, False),
        (6, False),
        (14, False),
    ],
)
def test_traffic_unread_predicate_by_emissions_code(emissions, unread):
    """The export substitutes only where emissions are on and the units digit is 1-3."""
    # ARRANGE
    parent = _ParentStub(emissions)
    co2 = CO2Params()
    co2._sync_emissions_validation_state(active=True, config=parent)

    # ACT / ASSERT
    assert co2._is_traffic_profile_unread_while_active() is unread


def test_unread_default_keeps_a_none_profile_null():
    """A whole ``profile=None`` is still written as 48 nulls, even with ``unread_default``."""
    # ACT
    cols = _hourly_profile_to_df_state_cols(
        None, 1, "traffprof_24hr", unread_default=HourlyProfile()
    )

    # ASSERT
    values = [v for k, v in cols.items() if k[0] == "traffprof_24hr"]
    assert len(values) == 48
    assert all(v is None for v in values)
