"""Sites that share one ``gridiv``: what counts as shared, and what is said beside it.

The row ``site_gridiv_unique`` of the rule table shows that validation refuses two
sites with one number. It does not show which spellings give the same number, nor
that other problems leave this one in the report: a missing forcing file, a document
that cannot be normalised, a checkpoint that does not fit (gh#2885).
"""

from __future__ import annotations

import copy
import json
from pathlib import Path
from typing import Any

import pytest
import yaml

import supy
from supy import _run_rust  # ruff: ignore[import-private-name]
from supy._env import trv_supy_module  # ruff: ignore[import-private-name]
from supy.data_model.validation import engine
from supy.data_model.validation.rules.site_kernels import (
    extract_site_gridids,
    find_duplicate_site_gridids,
)
from supy.suews_checkpoint import CURRENT_CHECKPOINT_SCHEMA_VERSION, SUEWSCheckpoint

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]

OMITTED = object()


@pytest.mark.parametrize(
    ("numbers", "shared"),
    [
        ([87, 87], [(87, (0, 1))]),
        ([87, 42], []),
        # A site that gives no number has number 1.
        ([OMITTED, OMITTED, 0], [(1, (0, 1))]),
        ([OMITTED, 1.0, "01", True], [(1, (0, 1, 2, 3))]),
        ([False, -5, 0, -5.0], [(0, (0, 2)), (-5, (1, 3))]),
        ([87.0, -999, 12, 87, -999, 87], [(87, (0, 3, 5)), (-999, (1, 4))]),
        # What is no whole number is reported by the field, not taken for 1.
        ([OMITTED, None, "bad", 1.5, {"value": 1}], []),
    ],
)
def test_which_sites_share_a_number(
    numbers: list[Any], shared: list[tuple[int, tuple[int, ...]]]
) -> None:
    sites = [{} if number is OMITTED else {"gridiv": number} for number in numbers]
    assert find_duplicate_site_gridids({"sites": sites}) == (True, shared)


def test_an_entry_that_is_no_site_keeps_its_place_in_the_list() -> None:
    sites = {"sites": [{"gridiv": 87}, None, {"gridiv": 87}, {"gridiv": "bad"}]}
    assert find_duplicate_site_gridids(sites) == (True, [(87, (0, 2))])
    assert extract_site_gridids(sites) == [87, 87]
    assert find_duplicate_site_gridids({"sites": [{"gridiv": 87}]}) == (False, [])


def _validate(directory: Path, numbers: list[int], control: dict[str, Any], **options):
    """Validate a copy of the sample with one site per number."""
    sample = trv_supy_module / "sample_data" / "sample_config.yml"
    document = yaml.safe_load(sample.read_text(encoding="utf-8"))
    forcing = str(trv_supy_module / "sample_data" / "Kc_2012_data_60.txt")
    document["model"]["control"] |= {"forcing": {"file": forcing}, **control}
    (site,) = document["sites"]
    document["sites"] = [
        {**copy.deepcopy(site), "gridiv": number} for number in numbers
    ]
    path = directory / "sites.yml"
    path.write_text(yaml.safe_dump(document), encoding="utf-8")
    return supy.validate_config(path, science_fixes="off", **options)


@pytest.mark.parametrize("readable", [True, False])
def test_a_shared_number_is_reported_beside_other_errors(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, readable: bool
) -> None:
    """Also when the run is to stop at the first problem."""

    def refuse(*_args: Any, **_kwargs: Any) -> None:
        raise ValueError("this document cannot be normalised")

    if not readable:
        monkeypatch.setattr(engine, "normalise_config", refuse)
    report = _validate(
        tmp_path,
        [87, 87],
        {"forcing": {"file": "missing.txt"}},
        forcing="on",
        continue_on_error=False,
    )
    assert [error.rule_id for error in report.errors] == [
        *([] if readable else ["normalisation_error"]),
        "site_gridiv_unique",
        "forcing_data",
    ]
    assert report.errors[-2].verdict == "needs_input"


@pytest.mark.parametrize(
    ("forcing", "step", "last", "refusal"),
    [
        ("on", 300, "00:30", None),
        ("off", 300, "00:30", None),
        ("on", 600, "00:30", "600 s does not match configuration timestep 300 s"),
        ("on", 300, "00:05", "leaving a gap after the checkpointed period"),
    ],
    ids=["fits", "fits, forcing unread", "other step", "gap"],
)
def test_a_checkpoint_is_judged_by_what_a_shared_number_leaves_of_it(
    tmp_path: Path, forcing: str, step: int, last: str, refusal: str | None
) -> None:
    """Its sites cannot be matched, which is no second error; its times can."""
    state = json.dumps({"state": {}, "timer": {"tstep": step}})
    checkpoint = SUEWSCheckpoint(
        checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
        last_timestamp=f"2012-01-01T{last}:00",
        grid_states={87: state, 42: state},
    )
    period = {"start_time": "2012-01-01 00:35:00", "end_time": "2012-01-01 01:00:00"}
    report = _validate(
        tmp_path, [87, 87, 42, 42], period, forcing=forcing, checkpoint=checkpoint
    )

    first, second, *others = report.errors
    assert "Duplicate gridiv 87 is shared by sites[0], sites[1]." in first.message
    assert "Duplicate gridiv 42 is shared by sites[2], sites[3]." in second.message
    (record,) = (
        record
        for record in report.rule_evaluations
        if record["rule_id"] == "restart_readiness"
    )
    if refusal is None:
        assert not others
        assert (record["status"], record["reason"]) == ("blocked", "upstream_failed")
    else:
        (error,) = others
        assert (error.rule_id, record["status"]) == ("restart_readiness", "completed")
        assert refusal in error.message


def test_the_model_refuses_a_shared_number_too() -> None:
    """The model checks the grids it is given, whether they were validated or not."""
    _run_rust._check_unique_grid_ids([87, 42])
    with pytest.raises(ValueError, match="Duplicate gridiv"):
        _run_rust._check_unique_grid_ids([87, 87])
