"""Tests for configuration-level duplicate site gridiv rejection (gh#2885).

Covers the issue's reproduction cases (explicit duplicates, default-1
collisions, distinct controls), fail-fast ordering before forcing checks,
standalone Phase A text reporting, checkpoint compatibility (valid, mismatched
timestep, and discontinuous) without duplicate reporting, raw fallback
coercion, and independent counter-examples, while confirming that the run-time
uniqueness guard remains intact.
"""

from __future__ import annotations

import copy
from importlib import import_module
from importlib.resources import files
import importlib.util
import json
from pathlib import Path
from typing import Any

from click.testing import CliRunner
from conftest import is_source_lane_only
import pytest
import yaml

import supy
from supy.cmd.validate_config import cli as validate_cli
from supy.data_model.validation import engine as validation_engine
from supy.data_model.validation.pipeline.structure_checks import (
    annotate_missing_parameters,
)
from supy.data_model.validation.rules.site_kernels import extract_site_gridids
from supy.suews_checkpoint import (
    CURRENT_CHECKPOINT_SCHEMA_VERSION,
    SUEWSCheckpoint,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID"),
]


def _load_sample_dict() -> dict[str, Any]:
    sample = files("supy") / "sample_data" / "sample_config.yml"
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


def _write_sample_case(dest_dir: Path, data: dict[str, Any]) -> Path:
    dest_dir.mkdir(parents=True, exist_ok=True)
    sample_dir = files("supy") / "sample_data"
    for item in sample_dir.iterdir():
        if item.is_file():
            (dest_dir / item.name).write_bytes(item.read_bytes())
    cfg_path = dest_dir / "sites.yml"
    cfg_path.write_text(
        yaml.safe_dump(data, default_flow_style=False, sort_keys=False),
        encoding="utf-8",
    )
    return cfg_path


_OMIT = object()


def _multi_site_doc(gridids: list[Any]) -> dict[str, Any]:
    """Build a multi-site copy of the sample; ``_OMIT`` removes ``gridiv``."""
    doc = _load_sample_dict()
    template = copy.deepcopy(doc["sites"][0])
    sites: list[Any] = []
    for idx, gid in enumerate(gridids):
        site = copy.deepcopy(template)
        site["name"] = f"Site{idx}"
        if gid is _OMIT:
            site.pop("gridiv", None)
        else:
            site["gridiv"] = gid
        sites.append(site)
    doc["sites"] = sites
    return doc


def _site_gridiv_findings(report) -> list[Any]:
    return [i for i in report.issues if i.rule_id == "site_gridiv_unique"]


def _restart_findings(report) -> list[Any]:
    return [i for i in report.issues if i.rule_id == "restart_readiness"]


def _rule_eval(report, rule_id: str) -> dict[str, Any]:
    recs = [r for r in report.rule_evaluations if r["rule_id"] == rule_id]
    assert len(recs) == 1, f"Expected 1 evaluation for {rule_id}, got {recs}"
    return recs[0]


def _assert_site_gridiv_finding(
    issue: Any,
    expected_id: str,
    expected_indices: tuple[int, ...],
    *,
    forbidden_indices: tuple[int, ...] = (),
) -> None:
    """Assert the rule-specific contract on one ``site_gridiv_unique`` finding."""
    assert issue.rule_id == "site_gridiv_unique"
    assert issue.code == "site.duplicate_gridiv"
    assert issue.severity == "ERROR"
    assert issue.yaml_path == "sites"
    assert issue.verdict == "needs_input"
    assert issue.suggested_value is None
    assert not issue.applied_fix
    assert f"Duplicate gridiv {expected_id} is shared by " in issue.message
    for idx in expected_indices:
        assert f"sites[{idx}]" in issue.message
    for idx in forbidden_indices:
        assert f"sites[{idx}]" not in issue.message


def _assert_site_gridiv_blocked(report, *, expected_count: int) -> None:
    """Assert that ``site_gridiv_unique`` completed as a blocking ``needs_input`` rule."""
    eval_rec = _rule_eval(report, "site_gridiv_unique")
    assert eval_rec["status"] == "completed"
    assert eval_rec["blocks"] is True
    assert eval_rec["verdict"] == "needs_input"
    assert eval_rec["issue_count"] == expected_count


@pytest.mark.parametrize(
    ("first_id", "second_id", "expected_id"),
    [
        (87, 87, "87"),
        (87.0, 87, "87"),
        (1, _OMIT, "1"),
        (_OMIT, _OMIT, "1"),
        ("01", _OMIT, "1"),
        (True, 1, "1"),
        (False, 0, "0"),
        (-5, -5, "-5"),
        (-999, -999, "-999"),
    ],
)
@pytest.mark.parametrize("forcing", ["off", "on"])
def test_duplicate_gridiv_rejected_once_for_files_and_mappings(
    tmp_path: Path,
    first_id: Any,
    second_id: Any,
    expected_id: str,
    forcing: str,
) -> None:
    """Duplicate effective gridiv fails once at config level for both files and mappings."""
    doc = _multi_site_doc([first_id, second_id])

    rep_mem = supy.validate_config(
        copy.deepcopy(doc),
        mode="public",
        forcing=forcing,
        science_fixes="suggest",
    )
    assert rep_mem.verdict == "cannot_run"
    mem_hits = _site_gridiv_findings(rep_mem)
    assert len(mem_hits) == 1, rep_mem.errors
    _assert_site_gridiv_finding(mem_hits[0], expected_id, (0, 1))
    _assert_site_gridiv_blocked(rep_mem, expected_count=1)
    assert _restart_findings(rep_mem) == []

    cfg_path = _write_sample_case(
        tmp_path / f"case_{type(first_id).__name__}_{expected_id}_{forcing}", doc
    )
    rep_file = supy.validate_config(
        cfg_path,
        mode="public",
        forcing=forcing,
        science_fixes="suggest",
    )
    assert rep_file.verdict == "cannot_run"
    file_hits = _site_gridiv_findings(rep_file)
    assert len(file_hits) == 1, rep_file.errors
    _assert_site_gridiv_finding(file_hits[0], expected_id, (0, 1))
    _assert_site_gridiv_blocked(rep_file, expected_count=1)
    assert _restart_findings(rep_file) == []


def _expected_forcing_on_verdict() -> str:
    """Return ``run_ready`` when a compiled bridge is active, else ``config_runnable``."""
    if is_source_lane_only():
        return "config_runnable"
    has_bridge = any(
        (spec := importlib.util.find_spec(name)) is not None
        and spec.loader is not None
        and spec.origin is not None
        for name in ("supy.suews_bridge", "suews_bridge")
    )
    return "run_ready" if has_bridge else "config_runnable"


@pytest.mark.parametrize("forcing", ["off", "on"])
def test_distinct_gridiv_control_passes_config_checks(
    tmp_path: Path, forcing: str
) -> None:
    """Two sites with distinct gridiv values (87 and 42) report no duplicate-gridiv finding."""
    doc = _multi_site_doc([87, 42])

    rep_mem = supy.validate_config(
        copy.deepcopy(doc),
        mode="public",
        forcing=forcing,
        science_fixes="suggest",
    )
    assert rep_mem.verdict == "config_runnable", rep_mem.errors
    assert _site_gridiv_findings(rep_mem) == []
    eval_rec = _rule_eval(rep_mem, "site_gridiv_unique")
    assert eval_rec["status"] == "completed"
    assert eval_rec["blocks"] is False
    assert eval_rec["issue_count"] == 0

    cfg_path = _write_sample_case(tmp_path / f"distinct_control_{forcing}", doc)
    rep_file = supy.validate_config(
        cfg_path,
        mode="public",
        forcing=forcing,
        science_fixes="suggest",
    )
    assert _site_gridiv_findings(rep_file) == []
    eval_rec_file = _rule_eval(rep_file, "site_gridiv_unique")
    assert eval_rec_file["status"] == "completed"
    assert eval_rec_file["blocks"] is False
    assert eval_rec_file["issue_count"] == 0
    if forcing == "off":
        assert rep_file.verdict == "config_runnable", rep_file.errors
    else:
        assert rep_file.verdict == _expected_forcing_on_verdict(), rep_file.errors


@pytest.mark.parametrize("forcing_args", [[], ["--forcing", "on"]])
def test_cli_dry_run_rejects_duplicate_gridiv_once(
    tmp_path: Path, forcing_args: list[str]
) -> None:
    """``suews validate --dry-run`` reports duplicate gridiv once with or without ``--forcing on``."""
    cfg_path = _write_sample_case(tmp_path / "cli_dup", _multi_site_doc([87, 87]))
    runner = CliRunner()
    res = runner.invoke(
        validate_cli,
        ["--dry-run", "--format", "json", *forcing_args, str(cfg_path)],
    )
    assert res.exit_code != 0, res.output
    payload = json.loads(res.stdout)
    findings = payload["data"]["files"][0]["findings"]
    dup_hits = [f for f in findings if f.get("rule_id") == "site_gridiv_unique"]
    assert len(dup_hits) == 1, dup_hits
    assert dup_hits[0]["code"] == "site.duplicate_gridiv"
    assert dup_hits[0]["severity"] == "ERROR"
    assert dup_hits[0]["verdict"] == "needs_input"
    assert dup_hits[0]["yaml_path"] == "sites"
    assert dup_hits[0]["suggested_value"] is None
    assert not dup_hits[0]["applied_fix"]
    assert "Duplicate gridiv 87 is shared by " in dup_hits[0]["message"]
    assert "sites[0]" in dup_hits[0]["message"]
    assert "sites[1]" in dup_hits[0]["message"]
    assert not any(f.get("rule_id") == "restart_readiness" for f in findings)


def test_duplicate_gridiv_rejected_before_forcing_even_in_fail_fast_mode(
    tmp_path: Path,
) -> None:
    """Duplicate gridiv is reported even with missing forcing and ``continue_on_error=False``."""
    doc = _multi_site_doc([87, 87])
    doc["model"]["control"]["forcing"] = {"file": "does_not_exist.txt"}
    cfg_path = _write_sample_case(tmp_path / "fail_fast_forcing", doc)

    rep = supy.validate_config(
        cfg_path,
        mode="public",
        forcing="on",
        science_fixes="off",
        continue_on_error=False,
    )
    assert rep.verdict == "cannot_run"
    dup_hits = _site_gridiv_findings(rep)
    assert len(dup_hits) == 1, rep.errors
    _assert_site_gridiv_finding(dup_hits[0], "87", (0, 1))
    _assert_site_gridiv_blocked(rep, expected_count=1)


def test_standalone_phase_a_text_report_includes_duplicate_gridiv(
    tmp_path: Path,
) -> None:
    """Standalone ``annotate_missing_parameters`` text report surfaces duplicate gridiv."""
    cfg_path = _write_sample_case(
        tmp_path / "standalone_phase_a", _multi_site_doc([87, 87])
    )
    report_path = tmp_path / "standalone_phase_a" / "report.txt"
    phase_rep = annotate_missing_parameters(
        str(cfg_path),
        uptodate_file=None,
        report_file=str(report_path),
        mode="public",
        forcing="off",
    )
    hits = [i for i in phase_rep.issues if i.rule_id == "site_gridiv_unique"]
    assert len(hits) == 1, phase_rep.issues
    _assert_site_gridiv_finding(hits[0], "87", (0, 1))
    report_text = report_path.read_text(encoding="utf-8")
    assert "## ACTION NEEDED" in report_text
    assert "Duplicate gridiv 87 is shared by sites[0], sites[1]" in report_text
    assert "Configuration structure check passed" not in report_text


@pytest.mark.parametrize("forcing", ["off", "on"])
def test_valid_checkpoint_does_not_duplicate_gridiv_error(
    tmp_path: Path, forcing: str
) -> None:
    """Passing a contiguous valid checkpoint beside duplicate gridiv reports it once."""
    doc = _multi_site_doc([87, 87, 42, 42])
    doc["model"]["control"]["start_time"] = "2012-01-01 00:35:00"
    doc["model"]["control"]["end_time"] = "2012-01-01 01:00:00"
    cfg_path = _write_sample_case(tmp_path / f"ckpt_dup_{forcing}", doc)
    ckpt_state = json.dumps({"state": {}, "timer": {"tstep": 300}})
    ckpt = SUEWSCheckpoint(
        checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={87: ckpt_state, 42: ckpt_state},
    )

    for target in (copy.deepcopy(doc), cfg_path):
        rep = supy.validate_config(
            target,
            mode="public",
            forcing=forcing,
            science_fixes="off",
            checkpoint=ckpt,
        )
        assert rep.verdict == "cannot_run"
        dup_hits = _site_gridiv_findings(rep)
        assert len(dup_hits) == 2, rep.errors
        _assert_site_gridiv_finding(dup_hits[0], "87", (0, 1))
        _assert_site_gridiv_finding(dup_hits[1], "42", (2, 3))
        _assert_site_gridiv_blocked(rep, expected_count=2)
        assert _restart_findings(rep) == [], rep.errors
        restart_rec = _rule_eval(rep, "restart_readiness")
        assert restart_rec["status"] == "blocked", restart_rec
        assert restart_rec["reason"] == "upstream_failed", restart_rec


def test_checkpoint_timestep_and_continuity_errors_remain_reported_beside_duplicate_gridiv(
    tmp_path: Path,
) -> None:
    """Independent checkpoint timestep and continuity errors still surface beside duplicate gridiv."""
    doc = _multi_site_doc([87, 87])
    doc["model"]["control"]["start_time"] = "2012-01-01 00:35:00"
    doc["model"]["control"]["end_time"] = "2012-01-01 01:00:00"
    cfg_path = _write_sample_case(tmp_path / "ckpt_independent_errors", doc)

    # 1. Mismatched timer.tstep (600 vs config tstep 300)
    bad_tstep_state = json.dumps({"state": {}, "timer": {"tstep": 600}})
    ckpt_bad_tstep = SUEWSCheckpoint(
        checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
        last_timestamp="2012-01-01T00:30:00",
        grid_states={87: bad_tstep_state},
    )
    rep_tstep = supy.validate_config(
        cfg_path,
        mode="public",
        forcing="on",
        science_fixes="off",
        checkpoint=ckpt_bad_tstep,
    )
    assert rep_tstep.verdict == "cannot_run"
    assert len(_site_gridiv_findings(rep_tstep)) == 1
    tstep_restart = _restart_findings(rep_tstep)
    assert len(tstep_restart) == 1, rep_tstep.errors
    assert "600" in tstep_restart[0].message and "300" in tstep_restart[0].message
    assert "duplicate gridiv" not in tstep_restart[0].message.lower()
    assert _rule_eval(rep_tstep, "restart_readiness")["status"] == "completed"

    # 2. Discontinuous checkpoint timestamp (gap before start_time 00:35:00)
    ok_tstep_state = json.dumps({"state": {}, "timer": {"tstep": 300}})
    ckpt_gapped = SUEWSCheckpoint(
        checkpoint_schema_version=CURRENT_CHECKPOINT_SCHEMA_VERSION,
        last_timestamp="2012-01-01T00:05:00",
        grid_states={87: ok_tstep_state},
    )
    rep_gap = supy.validate_config(
        cfg_path,
        mode="public",
        forcing="on",
        science_fixes="off",
        checkpoint=ckpt_gapped,
    )
    assert rep_gap.verdict == "cannot_run"
    assert len(_site_gridiv_findings(rep_gap)) == 1
    gap_restart = _restart_findings(rep_gap)
    assert len(gap_restart) == 1, rep_gap.errors
    assert "leaving a gap" in gap_restart[0].message
    assert "2012-01-01 00:10:00" in gap_restart[0].message
    assert "duplicate gridiv" not in gap_restart[0].message.lower()
    assert _rule_eval(rep_gap, "restart_readiness")["status"] == "completed"


def test_duplicate_gridiv_still_reported_on_phase_a_early_returns(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """Phase A exception early returns preserve site_gridiv_unique before forcing."""
    doc = _multi_site_doc([87, 87])
    doc["model"]["control"]["forcing"] = {"file": "missing_forcing_file.txt"}
    cfg_path = _write_sample_case(tmp_path / "early_norm_dup", doc)

    def _boom(*_args, **_kwargs):
        raise ValueError("synthetic normalisation failure")

    monkeypatch.setattr(validation_engine, "normalise_config", _boom)
    rep = supy.validate_config(
        cfg_path,
        mode="public",
        forcing="on",
        science_fixes="off",
        continue_on_error=False,
    )
    assert rep.verdict == "cannot_run"
    dup_hits = _site_gridiv_findings(rep)
    assert len(dup_hits) == 1, rep.errors
    _assert_site_gridiv_finding(dup_hits[0], "87", (0, 1))
    _assert_site_gridiv_blocked(rep, expected_count=1)
    dup_idx = next(i for i, e in enumerate(rep.errors) if e.rule_id == "site_gridiv_unique")
    forcing_indices = [
        i for i, e in enumerate(rep.errors) if e.rule_id == "forcing_data"
    ]
    if forcing_indices:
        assert dup_idx < forcing_indices[0], rep.errors


def test_single_site_with_or_without_gridiv_skips_rule() -> None:
    """Single-site configurations do not apply the duplicate-gridiv rule."""
    for remove_gridiv in (False, True):
        doc = _load_sample_dict()
        if remove_gridiv:
            doc["sites"][0].pop("gridiv", None)
        rep = supy.validate_config(
            doc, mode="public", forcing="off", science_fixes="suggest"
        )
        assert _site_gridiv_findings(rep) == []
        eval_rec = _rule_eval(rep, "site_gridiv_unique")
        assert eval_rec["status"] == "not_applicable"
        assert eval_rec["reason"] == "inapplicable_physics"
        assert not eval_rec.get("blocked_by")
        assert eval_rec["blocks"] is False
        assert eval_rec["issue_count"] == 0


def test_non_mapping_site_entry_preserves_original_indices() -> None:
    """A non-mapping entry between colliding sites preserves original site indices."""
    doc = _multi_site_doc([87, 87])
    doc["sites"].insert(1, None)

    rep = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    hits = _site_gridiv_findings(rep)
    assert len(hits) == 1, hits
    _assert_site_gridiv_finding(hits[0], "87", (0, 2), forbidden_indices=(1,))
    _assert_site_gridiv_blocked(rep, expected_count=1)


# --- Independent counter-examples (validation-rules.md item 2) -------------


def test_counterexample_invalid_entries_alongside_genuine_default_collision() -> None:
    """Invalid gridiv values neither participate in nor hide a genuine collision."""
    doc = _multi_site_doc([None, "bad", 1.5, {"value": 1}, "01", _OMIT])

    rep = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    hits = _site_gridiv_findings(rep)
    assert len(hits) == 1, hits
    _assert_site_gridiv_finding(hits[0], "1", (4, 5), forbidden_indices=(0, 1, 2, 3))
    _assert_site_gridiv_blocked(rep, expected_count=1)


def test_counterexample_multiple_non_contiguous_collision_groups() -> None:
    """Non-contiguous collisions produce one finding per colliding ID with all indices."""
    doc = _multi_site_doc([87.0, -999, 12, 87, -999, 87])

    rep = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    hits = _site_gridiv_findings(rep)
    assert len(hits) == 2, hits
    _assert_site_gridiv_finding(hits[0], "87", (0, 3, 5), forbidden_indices=(1, 2, 4))
    _assert_site_gridiv_finding(hits[1], "-999", (1, 4), forbidden_indices=(0, 2, 3, 5))
    _assert_site_gridiv_blocked(rep, expected_count=2)


def test_counterexample_invalid_entries_never_fabricate_default_collision() -> None:
    """Invalid entries beside gridiv=1 or omitted gridiv never fabricate a duplicate."""
    for first in (1, _OMIT):
        doc = _multi_site_doc([first, None, 1.5, "bad", {"value": 1}])

        rep = supy.validate_config(
            doc, mode="public", forcing="off", science_fixes="suggest"
        )
        assert rep.verdict == "cannot_run"
        assert _site_gridiv_findings(rep) == []
        assert extract_site_gridids(doc) == [1]


def test_counterexample_distinct_zero_sentinel_float_and_omitted_pass() -> None:
    """Distinct effective IDs (including omitted->1 beside 0) do not collide."""
    for gridids in ([_OMIT, 0], [0, -999, 87.0, _OMIT]):
        doc = _multi_site_doc(gridids)

        rep = supy.validate_config(
            doc, mode="public", forcing="off", science_fixes="suggest"
        )
        assert _site_gridiv_findings(rep) == []
        eval_rec = _rule_eval(rep, "site_gridiv_unique")
        assert eval_rec["status"] == "completed"
        assert eval_rec["blocks"] is False
        assert eval_rec["issue_count"] == 0


def test_counterexample_three_coercible_representations_single_finding() -> None:
    """Three coercible spellings of 1 ('01', True, 1.0) produce one finding naming all three."""
    doc = _multi_site_doc(["01", True, 1.0])

    rep = supy.validate_config(
        doc, mode="public", forcing="off", science_fixes="suggest"
    )
    assert rep.verdict == "cannot_run"
    hits = _site_gridiv_findings(rep)
    assert len(hits) == 1, hits
    _assert_site_gridiv_finding(hits[0], "1", (0, 1, 2))
    _assert_site_gridiv_blocked(rep, expected_count=1)


def test_counterexample_interleaved_collision_groups_with_forcing_on(
    tmp_path: Path,
) -> None:
    """Two interleaved groups (87/87.0 and False/0) report twice once with forcing='on'."""
    doc = _multi_site_doc([87, False, 87.0, 0])
    cfg_path = _write_sample_case(tmp_path / "interleaved_forcing_on", doc)

    rep = supy.validate_config(
        cfg_path, mode="public", forcing="on", science_fixes="suggest"
    )
    assert rep.verdict == "cannot_run"
    hits = _site_gridiv_findings(rep)
    assert len(hits) == 2, rep.errors
    _assert_site_gridiv_finding(hits[0], "87", (0, 2), forbidden_indices=(1, 3))
    _assert_site_gridiv_finding(hits[1], "0", (1, 3), forbidden_indices=(0, 2))
    _assert_site_gridiv_blocked(rep, expected_count=2)
    assert _restart_findings(rep) == []


def test_runtime_unique_grid_ids_check_retained() -> None:
    """The run-time duplicate-gridiv guard remains in place."""
    run_rust = import_module("supy._run_rust")
    with pytest.raises(ValueError, match="Duplicate gridiv"):
        run_rust._check_unique_grid_ids([87, 87])
    run_rust._check_unique_grid_ids([87, 42])
