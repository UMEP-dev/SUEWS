"""Physical bounds on ``lai_min`` and ``lai_max`` (gh#570).

Leaf area index is one-sided leaf area per unit ground area, so it cannot be
negative, and field measurements top out at 18 in the global synthesis behind
``LAIParams.LAI_PHYSICAL_MAX`` (Asner et al., 2003). Values outside 0 to 20
m2 m-2 are input errors and must be rejected on every surface, whichever form
the value takes in the YAML.
"""

from __future__ import annotations

from decimal import Decimal
from importlib.resources import files
import math

import numpy as np
from pydantic import ValidationError
import pytest
import yaml

from supy import SUEWSSimulation
from supy.data_model.core import SUEWSConfig
from supy.data_model.core.site import LAIParams

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

LAI_FIELDS = ("lai_min", "lai_max")
LAI_MIN = LAIParams.LAI_PHYSICAL_MIN
LAI_MAX = LAIParams.LAI_PHYSICAL_MAX
# Out-of-range inputs: below zero, the -999 missing-value sentinel, just above
# the bound, 55 typed for 5.5 (a lost decimal point), infinity and NaN.
INVALID_VALUES = (-0.1, -999.0, LAI_MAX + 0.1, 55.0, math.inf, math.nan)


def _sample_raw() -> dict:
    sample = files("supy").joinpath("sample_data", "sample_config.yml")
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _land_cover(raw: dict) -> dict:
    return raw["sites"][0]["properties"]["land_cover"]


@pytest.mark.parametrize("field", LAI_FIELDS)
@pytest.mark.parametrize("value", (LAI_MIN, LAI_MAX))
@pytest.mark.parametrize("wrapped", (False, True), ids=("bare", "refvalue"))
def test_values_on_the_bounds_are_accepted(field, value, wrapped):
    given = {"value": value} if wrapped else value
    lai = LAIParams(**{field: given})
    stored = getattr(lai, field)
    assert getattr(stored, "value", stored) == value


@pytest.mark.parametrize("field", LAI_FIELDS)
@pytest.mark.parametrize("value", INVALID_VALUES)
@pytest.mark.parametrize("wrapped", (False, True), ids=("bare", "refvalue"))
def test_values_outside_the_bounds_are_rejected(field, value, wrapped):
    given = {"value": value} if wrapped else value
    with pytest.raises(
        ValidationError, match=rf"{field} must .*between 0 and 20 m2 m-2"
    ):
        LAIParams(**{field: given})


@pytest.mark.parametrize("surface", ("evetr", "dectr", "grass"))
@pytest.mark.parametrize("field", LAI_FIELDS)
def test_site_config_rejects_out_of_range_lai(surface, field):
    raw = _sample_raw()
    _land_cover(raw)[surface]["lai"][field] = {"value": 55.0}
    # SUEWSConfig reports field errors as one ValueError naming each path.
    with pytest.raises(ValueError, match=rf"{surface}\.lai\.{field}") as exc:
        SUEWSConfig.from_dict(raw)
    assert f"{field} must lie between 0 and 20 m2 m-2" in str(exc.value)


def test_bound_applies_on_inactive_surfaces():
    raw = _sample_raw()
    land_cover = _land_cover(raw)
    land_cover["evetr"]["sfr"] = {"value": 0.0}
    land_cover["evetr"]["lai"]["lai_max"] = {"value": 55.0}
    with pytest.raises(ValueError, match=r"evetr\.lai\.lai_max"):
        SUEWSConfig.from_dict(raw)


def test_inactive_surface_may_keep_zero_lai():
    # gh#2149: an absent vegetated surface may carry lai_min = lai_max = 0.
    raw = _sample_raw()
    land_cover = _land_cover(raw)
    removed = land_cover["evetr"]["sfr"]["value"]
    land_cover["evetr"]["sfr"]["value"] = 0.0
    land_cover["paved"]["sfr"]["value"] += removed
    land_cover["evetr"]["lai"]["lai_min"] = {"value": 0.0}
    land_cover["evetr"]["lai"]["lai_max"] = {"value": 0.0}
    config = SUEWSConfig.from_dict(raw)
    lai = config.sites[0].properties.land_cover.evetr.lai
    assert lai.lai_min.value == pytest.approx(0.0)
    assert lai.lai_max.value == pytest.approx(0.0)


@pytest.mark.parametrize("surface", ("evetr", "dectr", "grass"))
@pytest.mark.parametrize("field", LAI_FIELDS)
@pytest.mark.parametrize("value", (-0.1, 55.0, math.nan), ids=("neg", "55", "nan"))
def test_live_mutation_out_of_range_rejected_before_handoff(surface, field, value):
    # Assigning to a loaded config skips the field validator, so the bound must
    # hold again where the config is handed on (to_df_state, update_config, run).
    # A negative or NaN lai_max on an active surface may be reported first by the
    # existing active-surface ``lai_max > 0`` check; either message names the
    # field and rejects the value.
    config = SUEWSConfig.from_dict(_sample_raw())
    lai = getattr(config.sites[0].properties.land_cover, surface).lai
    getattr(lai, field).value = value
    path = rf"land_cover\.{surface}\.lai\.{field}"
    with pytest.raises(ValueError, match=path) as exc:
        config.to_df_state()
    if value > LAI_MAX:
        assert "in [0, 20] m2 m-2" in str(exc.value)
    with pytest.raises(ValueError, match=path):
        SUEWSSimulation().update_config(config, auto_load_forcing=False)


@pytest.mark.parametrize(
    "value",
    (np.float32(-0.1), np.int64(55), np.float64(55.0), "55", Decimal("-0.1")),
    ids=("float32-neg", "int64-55", "float64-55", "str-55", "decimal-neg"),
)
def test_live_non_float_out_of_range_rejected_before_handoff(value):
    # A value assigned directly to a loaded config is not coerced by LAIParams,
    # so anything the export reads as a number is checked by its float value.
    config = SUEWSConfig.from_dict(_sample_raw())
    config.sites[0].properties.land_cover.evetr.lai.lai_min = value
    with pytest.raises(ValueError, match=r"evetr\.lai\.lai_min .*in \[0, 20\] m2 m-2"):
        config.to_df_state()


def test_live_mutation_within_range_still_hands_off():
    config = SUEWSConfig.from_dict(_sample_raw())
    config.sites[0].properties.land_cover.dectr.lai.lai_max.value = LAI_MAX
    df_state = config.to_df_state()
    assert df_state.loc[:, ("laimax", "(1,)")].iloc[0] == pytest.approx(LAI_MAX)
