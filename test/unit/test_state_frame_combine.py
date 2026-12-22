"""Merging the state columns of two components: which value wins, and what counts as missing."""

import pandas as pd
import pytest

from supy.data_model.core.type import merge_df_state_cols

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-ROUNDTRIP", "C-VALID"),
]


@pytest.mark.parametrize(
    "fill_na,expected",
    [
        (False, {"zero": 0, "none": None, "nan": float("nan"), "list": [], "new": 5}),
        (True, {"zero": 0, "none": 2, "nan": 3, "list": [], "new": 5}),
    ],
)
def test_first_value_wins(fill_na, expected):
    target = {"zero": 0, "none": None, "nan": float("nan"), "list": []}
    source = {"zero": 1, "none": 2, "nan": 3, "list": [4], "new": 5}
    merge_df_state_cols(target, source, fill_na=fill_na)
    assert list(target) == list(expected)
    pd.testing.assert_series_equal(pd.Series(target), pd.Series(expected))
