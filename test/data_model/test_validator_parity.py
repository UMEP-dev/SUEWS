"""Parity guard for the validator restructuring (one engine, one catalogue).

Each corpus case in ``validator_parity_corpus`` is validated through
``validate_config`` and ``suews validate`` profiles and compared with the
committed snapshot. A difference is either a
regression or an intended change; intended changes regenerate the snapshot
with ``python test/data_model/validator_parity_corpus.py --write`` and list
each difference in the pull request.
"""

from __future__ import annotations

import pytest
from validator_parity_corpus import (
    case_names,
    diff_snapshots,
    load_snapshot,
    snapshot_case,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SNAPSHOT = load_snapshot()


#: Two-site cases run every profile twice over; about 11 CPU-s each on Linux.
_MEDIUM_CASES = {"multi_site_missing", "multi_site_duplicate_gridiv"}


@pytest.mark.parametrize(
    "case",
    [
        pytest.param(name, marks=pytest.mark.medium) if name in _MEDIUM_CASES else name
        for name in case_names()
    ],
)
def test_validator_output_matches_snapshot(case: str) -> None:
    """Validator verdict and issues for *case* match the committed snapshot."""
    # ARRANGE
    expected = {case: _SNAPSHOT.get(case, {})}

    # ACT
    actual = {case: snapshot_case(case)}

    # ASSERT
    differences = diff_snapshots(expected, actual)
    assert not differences, "\n".join(differences)


def test_snapshot_covers_every_case() -> None:
    """The committed snapshot holds exactly the corpus cases."""
    assert sorted(_SNAPSHOT) == sorted(case_names())
