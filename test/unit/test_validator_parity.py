"""Each case of the corpus has the verdict and the problems of the snapshot.

What a difference means and how to write the snapshot again is said in
``validator_parity_corpus``. ``test/native/test_validator_parity_cli.py`` holds the
command against the same records.
"""

from __future__ import annotations

import pytest
from validator_parity_corpus import (
    CASES,
    differences,
    load_snapshot,
    record_of,
    reports_of,
)

from supy.data_model.validation.catalogue.rules_core import (
    SHARED_EXECUTION_CODES,
    RulesRegistry,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]


@pytest.mark.parametrize("case", CASES)
def test_the_library_finds_what_the_snapshot_says(case: str) -> None:
    catalogue = RulesRegistry.catalogue()
    reports = reports_of(case)

    lines = differences(case, {way: record_of(reports[way]) for way in reports})

    assert not lines, "\n".join(lines)
    for finding in (row for report in reports.values() for row in report["findings"]):
        rule = catalogue[finding["rule_id"]]
        assert finding["code"] in SHARED_EXECUTION_CODES.union(rule.codes), finding
        assert finding["category"] == rule.category, finding


def test_the_snapshot_holds_each_case_and_no_other() -> None:
    assert sorted(load_snapshot()) == sorted(CASES)
