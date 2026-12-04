"""Parity guard for the validator restructuring: ``suews validate`` profiles.

Runs ``suews validate --format json`` on each corpus case in
``validator_parity_corpus`` and compares the verdict, issues, envelope errors,
exit code and written files with the committed snapshot. The command's
run-readiness checks probe the compiled backend, so this lives on the native
axis; the ``validate_config`` profiles are compared in
``test/unit/test_validator_parity.py``. Regenerate the snapshot with
``python test/validator_parity_corpus.py --write`` and list each difference in
the pull request.
"""

from __future__ import annotations

import pytest
from validator_parity_corpus import (
    CLI_PROFILES,
    case_names,
    diff_snapshots,
    load_snapshot,
    snapshot_case,
)

pytestmark = [
    pytest.mark.native,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

_SNAPSHOT = load_snapshot()

#: Two-site cases validate every site; about 11 CPU-s each on Linux.
_MEDIUM_CASES = {"multi_site_missing", "multi_site_duplicate_gridiv"}


@pytest.mark.parametrize(
    "case",
    [
        pytest.param(name, marks=pytest.mark.medium) if name in _MEDIUM_CASES else name
        for name in case_names()
    ],
)
def test_cli_output_matches_snapshot(case: str) -> None:
    """``suews validate`` outcome for *case* matches the committed snapshot."""
    # ARRANGE
    recorded = _SNAPSHOT.get(case, {})
    expected = {case: {name: recorded.get(name) for name in CLI_PROFILES}}

    # ACT
    actual = {case: snapshot_case(case, engine=False)}

    # ASSERT
    differences = diff_snapshots(expected, actual)
    assert not differences, "\n".join(differences)
