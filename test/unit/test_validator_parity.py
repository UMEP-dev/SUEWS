"""Parity guard for the validator restructuring: ``validate_config`` profiles.

Each corpus case in ``validator_parity_corpus`` is validated through the
``validate_config`` profiles and compared with the committed snapshot. These
profiles need no compiled code; the ``suews validate`` profiles, whose
run-readiness checks probe the compiled backend, are compared in
``test/native/test_validator_parity_cli.py``. A difference is either a
regression or an intended change; intended changes regenerate the snapshot
with ``python test/validator_parity_corpus.py --write`` and list each
difference in the pull request.
"""

from __future__ import annotations

import pytest
from validator_parity_corpus import (
    PROFILES,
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


@pytest.mark.parametrize("case", case_names())
def test_validator_output_matches_snapshot(case: str) -> None:
    """``validate_config`` verdict and issues for *case* match the snapshot."""
    # ARRANGE
    recorded = _SNAPSHOT.get(case, {})
    expected = {case: {name: recorded.get(name) for name in PROFILES}}

    # ACT
    actual = {case: snapshot_case(case, cli=False)}

    # ASSERT
    differences = diff_snapshots(expected, actual)
    assert not differences, "\n".join(differences)


def test_snapshot_covers_every_case() -> None:
    """The committed snapshot holds exactly the corpus cases."""
    assert sorted(_SNAPSHOT) == sorted(case_names())
