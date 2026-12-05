"""Parity guard for the validator restructuring: ``suews validate`` profiles.

Runs ``suews validate --format json`` on the corpus cases listed in
``validator_parity_corpus.CLI_CASES`` and compares the verdict, issues,
envelope errors, exit code and written files with the committed snapshot. The command's
run-readiness checks probe the compiled backend, so this lives on the native
axis; the ``validate_config`` profiles are compared in
``test/unit/test_validator_parity.py``. Regenerate the snapshot with
``python test/validator_parity_corpus.py --write`` and list each difference in
the pull request.
"""

from __future__ import annotations

import pytest
from validator_parity_corpus import (
    CLI_CASES,
    cli_profiles_for,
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


# Each case runs the command once per profile; on the Linux reference runner
# that is 10 to 30 CPU seconds per case. ``stebbs_on`` stops at the public-mode
# gate before any check runs, and ``release_2026.6.5`` (one command profile)
# is rejected in one in-memory run, so both stay fast.
_FAST_CASES = {"stebbs_on", "release_2026.6.5"}


@pytest.mark.parametrize(
    "case",
    [
        name if name in _FAST_CASES else pytest.param(name, marks=pytest.mark.medium)
        for name in CLI_CASES
    ],
)
def test_cli_output_matches_snapshot(case: str) -> None:
    """``suews validate`` outcome for *case* matches the committed snapshot."""
    # ARRANGE
    recorded = _SNAPSHOT.get(case, {})
    expected = {case: {name: recorded.get(name) for name in cli_profiles_for(case)}}

    # ACT
    actual = {case: snapshot_case(case, engine=False)}

    # ASSERT
    differences = diff_snapshots(expected, actual)
    assert not differences, "\n".join(differences)
