"""Every validate route gives the loader's verdict on outdated names and forms.

``suews validate`` and ``validate_config`` answer one question: will
``SUEWSConfig.from_yaml`` load this file? Before gh#2671 the pre-check renamed
outdated spellings and folded older forms itself, so a current or unlabelled
file that the loader refuses could be reported runnable. Now the only
conversion is the converter's, at the entry, for files labelled with an older
schema; nothing after the entry renames or moves a value.

Each case writes the sample configuration with one outdated name or older form
and runs the loader and every public route on it. The check is that the route
agrees with the loader: refused by the loader means the library reports
``cannot_run`` and the command exits 1; loaded means neither. Two controls keep
the test honest: the unchanged sample loads, and an outdated name in a file
labelled with an older schema is converted and loads.

What it does not cover: spellings older than a file's own label (the
older-than-label check belongs to the conversion line, gh#2734), and inputs
other than the sample configuration.
"""

from __future__ import annotations

from collections.abc import Callable
import copy
from importlib.resources import files
from pathlib import Path
from typing import Any

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.core._yaml_io import GraphError, safe_dump_yaml  # ruff: ignore[import-private-name]
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation import validate_config

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_SAMPLE_DIR = files("supy") / "sample_data"
_FORCING_NAME = "Kc_2012_data_60.txt"
_BASE = yaml.safe_load((_SAMPLE_DIR / "sample_config.yml").read_text(encoding="utf-8"))
_RELEASE = yaml.safe_load(
    (Path(__file__).parents[1] / "fixtures" / "release_configs" / "2026.6.5.yml").read_text(
        encoding="utf-8"
    )
)


def _release_config() -> dict:
    """Use the actual reused-label release shape with the available forcing year."""
    cfg = copy.deepcopy(_RELEASE)
    for key in ("start_time", "end_time"):
        cfg["model"]["control"][key] = _BASE["model"]["control"][key]
    return cfg


def _paved(cfg: dict) -> dict:
    return cfg["sites"][0]["properties"]["land_cover"]["paved"]


def _soildepth(cfg: dict) -> None:
    _paved(cfg)["soildepth"] = _paved(cfg).pop("soil_depth")


def _netradiationmethod(cfg: dict) -> None:
    physics = cfg["model"]["physics"]
    physics["netradiationmethod"] = physics.pop("net_radiation")


def _forcing_file(cfg: dict) -> None:
    control = cfg["model"]["control"]
    control["forcing_file"] = control.pop("forcing")["file"]


def _nested_ohm_inc_qf(cfg: dict) -> None:
    # The 2026.5 spelling, storage_heat.ohm_inc_qf.
    storage = cfg["model"]["physics"]["storage_heat"]
    storage["ohm_inc_qf"] = storage.pop("ohm")["include_qf"]


def _flat_stebbs_toggle(cfg: dict) -> None:
    # The flat master toggle that predates the nested stebbs block.
    cfg["model"]["physics"]["stebbs"] = 0


def _flat_stebbs_toggle_unreadable(cfg: dict) -> None:
    # The older scalar master toggle with a value no release accepted.
    cfg["model"]["physics"]["stebbs"] = {"value": 9}


def _stebbsmethod_beside_stebbs(cfg: dict) -> None:
    # An older master-toggle spelling beside the current nested block.
    cfg["model"]["physics"]["stebbsmethod"] = {"value": 0}


def _flat_leaf_beside_stebbs(cfg: dict) -> None:
    # An older flat STEBBS switch beside the current nested block.
    cfg["model"]["physics"]["setpoint"] = "variable"


def _older_leaf_inside_stebbs(cfg: dict) -> None:
    # An older leaf spelling inside the nested block.
    stebbs = cfg["model"]["physics"]["stebbs"]
    stebbs["outer_cap_fraction"] = stebbs.pop("capacitance")


def _storageheatmethod(cfg: dict) -> None:
    physics = cfg["model"]["physics"]
    physics["storageheatmethod"] = physics.pop("storage_heat")


def _unchanged(cfg: dict) -> None:
    return None


# (name, edit, schema_version written: None drops the label, "keep" keeps it).
_CASES: list[tuple[str, Callable[[dict], None], str | None]] = [
    ("soildepth_unlabelled", _soildepth, None),
    ("soildepth_current", _soildepth, "keep"),
    ("netradiationmethod_unlabelled", _netradiationmethod, None),
    ("forcing_file_unlabelled", _forcing_file, None),
    ("forcing_file_current", _forcing_file, "keep"),
    ("nested_ohm_inc_qf_unlabelled", _nested_ohm_inc_qf, None),
    ("flat_stebbs_toggle_unlabelled", _flat_stebbs_toggle, None),
    ("flat_stebbs_toggle_unreadable_current", _flat_stebbs_toggle_unreadable, "keep"),
    ("stebbsmethod_beside_stebbs_current", _stebbsmethod_beside_stebbs, "keep"),
    ("flat_leaf_beside_stebbs_current", _flat_leaf_beside_stebbs, "keep"),
    ("older_leaf_inside_stebbs_current", _older_leaf_inside_stebbs, "keep"),
    ("storageheatmethod_current", _storageheatmethod, "keep"),
    # Controls: these load.
    ("sample_unchanged", _unchanged, "keep"),
    ("forcing_file_labelled_2026_5", _forcing_file, "2026.5"),
]
_LOADS = {"sample_unchanged", "forcing_file_labelled_2026_5"}

# Raw YAML is needed to express merge edges without flattening them on dump.
_MERGES = {
    "r25_direct_self_merge": "*model",
    "r25_sequence_self_merge": "[*model, {}]",
    "r25_indirect_merge_cycle": "&other {<<: *model}",
}
_LOADS.update({"r25_direct_self_merge", "r25_sequence_self_merge"})


_ROUTES: dict[str, list[str] | None] = {
    "library": None,
    "command": [],
    "command_dev": ["--mode", "dev"],
    "dry_run": ["--dry-run"],
    "dry_run_apply": ["--dry-run", "--science-fixes", "apply"],
}


def _write(tmp_path: Path, edit: Callable[[dict], None], label: str | None) -> Path:
    cfg: dict[str, Any] = _release_config() if label == "2026.5" else copy.deepcopy(_BASE)
    edit(cfg)
    if label is None:
        cfg.pop("schema_version", None)
    elif label != "keep":
        cfg["schema_version"] = label
    (tmp_path / _FORCING_NAME).write_bytes((_SAMPLE_DIR / _FORCING_NAME).read_bytes())
    path = tmp_path / "config.yml"
    path.write_text(safe_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    return path


def _loader_refuses(path: Path) -> bool:
    try:
        SUEWSConfig.from_yaml(str(path))
    except ValueError:  # pydantic's ValidationError is a ValueError
        return True
    return False


def _route_refuses(route: str, path: Path) -> bool:
    extra = _ROUTES[route]
    if extra is None:
        return validate_config(path, forcing="on").verdict == "cannot_run"
    result = CliRunner().invoke(
        cli, ["validate", str(path), "--forcing", "on", "--format", "json", *extra]
    )
    if result.exception is not None and not isinstance(result.exception, SystemExit):
        raise result.exception
    assert result.exit_code in {0, 1}, result.output
    return result.exit_code == 1


def _write_case(tmp_path: Path, case: str) -> Path:
    if case in _MERGES:
        path = _write(tmp_path, _unchanged, "keep")
        text = path.read_text(encoding="utf-8")
        assert "model:\n" in text
        merged = text.replace("model:\n", f"model: &model\n  <<: {_MERGES[case]}\n", 1)
        path.write_text(merged, encoding="utf-8")
        return path
    edit, label = next((e, lab) for name, e, lab in _CASES if name == case)
    return _write(tmp_path, edit, label)


@pytest.fixture(scope="module", params=[name for name, _, _ in _CASES] + list(_MERGES))
def loader_case(request, tmp_path_factory):
    """Write each input and obtain its loader verdict once for all five routes."""
    case = request.param
    path = _write_case(tmp_path_factory.mktemp(case), case)
    if case == "r25_indirect_merge_cycle":
        with pytest.raises(GraphError, match="recursive alias"):
            SUEWSConfig.from_yaml(str(path))
        return case, path, True
    return case, path, _loader_refuses(path)


@pytest.mark.parametrize("route", tuple(_ROUTES))
def test_route_gives_the_loader_verdict(loader_case, route: str) -> None:
    """The route refuses exactly when the loader refuses."""
    case, path, refused = loader_case
    # Pin the loader side too, so a case that stops exercising a refusal
    # (or a control that stops loading) fails here rather than passing.
    assert refused == (case not in _LOADS)
    if case == "r25_indirect_merge_cycle" and route == "library":
        # Graph failures become a structured INVALID_DOCUMENT refusal on validate_config.
        report = validate_config(path, forcing="on")
        assert report.verdict == "cannot_run"
        assert [i.code for i in report.errors] == ["invalid_document"]
        assert [i.legacy_code for i in report.errors] == ["A.PIPELINE.INVALID_DOCUMENT"]
        assert report.errors[0].verdict == "needs_input"
        assert "recursive alias" in report.errors[0].message
        return
    assert _route_refuses(route, path) == refused


@pytest.mark.parametrize("case", sorted(_LOADS))
def test_controls_have_no_errors_on_the_library(tmp_path: Path, case: str) -> None:
    """A control is not merely "not refused": the validator finds no error in it.

    Whether it is also ``run_ready`` depends on the run-time environment (a
    source checkout without the built bridge stops at ``config_runnable``),
    so the verdict is pinned to the two that carry no error.
    """
    path = _write_case(tmp_path, case)
    report = validate_config(path, forcing="on")
    assert report.errors == [], [(i.code, i.message) for i in report.errors]
    assert report.verdict in {"run_ready", "config_runnable"}


def _sweep_sites() -> list[tuple[tuple, str, str]]:
    from test_validator_normalise import _older_spellings, _sample  # noqa: PLC0415

    return _older_spellings(_sample())


_SWEEP = _sweep_sites()


@pytest.mark.slow(
    reason="Sweeps every older spelling the sample can hold (~475 loader and "
    "validate pairs, about 12 CPU-minutes); nightly/manual validation only"
)
@pytest.mark.parametrize(
    ("site", "current", "older"),
    _SWEEP,
    ids=[".".join(map(str, (*site, older))) for site, _, older in _SWEEP],
)
def test_every_older_spelling_gets_the_loader_verdict(
    tmp_path: Path, site: tuple, current: str, older: str
) -> None:
    """Each older spelling the sample can hold: validate refuses as the loader does.

    Sweeps the rename table over the sample (the sites
    ``test_validator_normalise`` enumerates), one older spelling at a time,
    on the in-memory library route; the hand-picked cases above cover the
    other routes.
    """
    from test_validator_normalise import _parent  # noqa: PLC0415

    cfg = copy.deepcopy(_BASE)
    parent = _parent(cfg, site)
    parent[older] = parent.pop(current)
    target = tmp_path / "config.yml"
    target.write_text(safe_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    refused = _loader_refuses(target)
    assert (validate_config(cfg).verdict == "cannot_run") == refused


def test_the_sweep_covers_most_of_the_rename_table() -> None:
    assert len(_SWEEP) > 100


# ---------------------------------------------------------------------------
# The entry conversion itself: one notice, one error, every route.
# ---------------------------------------------------------------------------

_CONVERTED = "schema_converted"
_UNREADABLE = "schema_version"
_STAGED = ("A", "B", "C", "AB", "AC", "BC")


def _cli_json(path: Path, *extra: str) -> tuple[int, dict]:
    import json  # noqa: PLC0415

    result = CliRunner().invoke(
        cli,
        ["validate", str(path), "--forcing", "off", "--format", "json", *extra],
    )
    if result.exception is not None and not isinstance(result.exception, SystemExit):
        raise result.exception
    return result.exit_code, json.loads(result.stdout)


def _report_codes(envelope: dict) -> list[str]:
    report = envelope["data"]["validation_report"]
    return [issue["code"] for phase in report["phases"] for issue in phase["issues"]]


def test_r13_hybrid_packaged_sample_is_refused(tmp_path: Path) -> None:
    """Changing the forcing spelling leaves current-only physics in the sample."""
    cfg = copy.deepcopy(_BASE)
    assert "kdown_split_method" in cfg["model"]["physics"]
    _forcing_file(cfg)
    cfg["schema_version"] = "2026.5"
    path = tmp_path / "hybrid.yml"
    path.write_text(safe_dump_yaml(cfg, sort_keys=False), encoding="utf-8")
    reason = "no release fits. Candidates: 2026.6.5"
    for load, source in ((SUEWSConfig.from_yaml, path), (SUEWSConfig.from_dict, cfg)):
        with pytest.raises(ValueError) as error:
            load(source)
        assert reason in str(error.value)

    with pytest.warns(DeprecationWarning):
        staged = validate_config(path, pipeline="A", write_outputs=True)
    for report in (validate_config(path), validate_config(cfg), staged):
        assert report.verdict == "cannot_run"
        assert any(reason in issue.message for issue in report.errors), report.errors

    for extra in _ROUTES.values():
        if extra is None:
            continue
        exit_code, envelope = _cli_json(path, *extra)
        assert exit_code == 1
        assert envelope["data"]["verdict"] == "cannot_run"
        if "--dry-run" in extra:
            issues = envelope["errors"]
        else:
            phases = envelope["data"]["validation_report"]["phases"]
            issues = [issue for phase in phases for issue in phase["issues"]]
        assert any(reason in issue["message"] for issue in issues), issues


def test_library_reports_one_notice_for_an_older_label(tmp_path: Path) -> None:
    path = _write(tmp_path, _forcing_file, "2026.5")
    report = validate_config(path)
    codes = [issue.code for issue in report.warnings]
    assert codes.count(_CONVERTED) == 1, codes
    assert report.verdict != "cannot_run"


def test_mapping_input_is_converted_and_left_unchanged(tmp_path: Path) -> None:
    cfg = _release_config()
    _forcing_file(cfg)
    before = copy.deepcopy(cfg)
    report = validate_config(cfg)
    assert cfg == before
    assert sum(i.code == _CONVERTED for i in report.warnings) == 1
    assert report.verdict != "cannot_run"


@pytest.mark.parametrize("extra", [[], ["--mode", "dev"]], ids=["public", "dev"])
def test_command_reports_one_notice_for_an_older_label(
    tmp_path: Path, extra: list[str]
) -> None:
    path = _write(tmp_path, _forcing_file, "2026.5")
    exit_code, envelope = _cli_json(path, *extra)
    codes = _report_codes(envelope)
    assert codes.count(_CONVERTED) == 1, codes
    assert exit_code == 0, envelope["errors"]


@pytest.mark.parametrize(
    "extra", [["--dry-run"], ["--dry-run", "--science-fixes", "apply"]]
)
def test_dry_run_reports_the_conversion_once(tmp_path: Path, extra: list[str]) -> None:
    path = _write(tmp_path, _forcing_file, "2026.5")
    exit_code, envelope = _cli_json(path, *extra)
    messages = [
        w if isinstance(w, str) else w.get("message", "") for w in envelope["warnings"]
    ]
    assert sum("labelled schema 2026.5" in m for m in messages) == 1, messages
    assert exit_code == 0, envelope["errors"]


@pytest.mark.parametrize("pipeline", _STAGED)
def test_staged_routes_convert_an_older_label_at_the_entry(
    tmp_path: Path, pipeline: str
) -> None:
    """The legacy ``-p`` routes read the converted document, not the file."""
    path = _write(tmp_path, _soildepth, "2026.5")
    _exit_code, envelope = _cli_json(path, "-p", pipeline, "--mode", "dev")
    codes = _report_codes(envelope)
    assert codes.count(_CONVERTED) == 1, codes
    all_issues = [
        issue
        for phase in envelope["data"]["validation_report"]["phases"]
        for issue in phase["issues"]
    ]
    assert not any(
        "EXTRA_PARAM" in str(issue.get("legacy_code", issue["code"]))
        for issue in all_issues
    ), all_issues
    updated = yaml.safe_load(
        Path(envelope["data"]["updated_yaml"]).read_text(encoding="utf-8")
    )
    paved = updated["sites"][0]["properties"]["land_cover"]["paved"]
    assert "soil_depth" in paved
    assert "soildepth" not in paved


def test_library_staged_route_converts_like_the_in_memory_route(
    tmp_path: Path,
) -> None:
    path = _write(tmp_path, _soildepth, "2026.5")
    with pytest.warns(DeprecationWarning):
        staged = validate_config(path, pipeline="A", write_outputs=True)
    with pytest.warns(DeprecationWarning):
        in_memory = validate_config(path, pipeline="A")
    for report in (staged, in_memory):
        codes = [issue.code for issue in report.warnings]
        assert codes.count(_CONVERTED) == 1, codes
        assert not any("EXTRA_PARAM" in issue.raw_code for issue in report.issues)


def test_unreadable_label_is_one_error_on_the_library(tmp_path: Path) -> None:
    path = _write(tmp_path, _unchanged, "2099.1")
    report = validate_config(path)
    assert report.verdict == "cannot_run"
    assert [issue.code for issue in report.errors] == [_UNREADABLE]


@pytest.mark.parametrize("extra", [[], *(["-p", p] for p in _STAGED)])
def test_unreadable_label_is_one_error_on_the_command(
    tmp_path: Path, extra: list[str]
) -> None:
    path = _write(tmp_path, _unchanged, "2099.1")
    exit_code, envelope = _cli_json(path, "--mode", "dev", *extra)
    codes = _report_codes(envelope)
    assert exit_code == 1
    assert codes == [_UNREADABLE], codes


def _unknown_site_key(cfg: dict) -> None:
    cfg["sites"][0]["properties"]["unexpected_drifted_key"] = 123


_LABEL_HINT = "labelled 2026.1 and was converted in memory"


def test_library_refusal_names_the_label_the_user_wrote(tmp_path: Path) -> None:
    """The model check sees the entry's source label, as the loader does."""
    path = _write(tmp_path, _unknown_site_key, "2026.1")
    report = validate_config(path)
    hints = [i.message for i in report.issues if i.raw_code == "C.SCHEMA_DRIFT_HINT"]
    assert len(hints) == 1, hints
    assert _LABEL_HINT in hints[0]


@pytest.mark.parametrize("extra", [[], ["-p", "C"], ["-p", "BC"]])
def test_command_refusal_names_the_label_the_user_wrote(
    tmp_path: Path, extra: list[str]
) -> None:
    path = _write(tmp_path, _unknown_site_key, "2026.1")
    exit_code, envelope = _cli_json(path, *extra)
    assert exit_code == 1
    phases = envelope["data"]["validation_report"]["phases"]
    hints = [
        issue["message"]
        for phase in phases
        for issue in phase["issues"]
        if (issue.get("legacy_code") or issue["code"]) == "C.SCHEMA_DRIFT_HINT"
    ]
    assert len(hints) == 1, hints
    assert _LABEL_HINT in hints[0]
    assert "already declares the current schema version" not in hints[0]
    # The report names the user's file, not the entry's converted copy.
    assert not any(
        "converted_" in Path(phase.get("yaml_in") or "").name for phase in phases
    ), phases


def _forcing_file_and_stebbs_on(cfg: dict) -> None:
    _forcing_file(cfg)
    cfg["model"]["physics"]["stebbs"]["enabled"] = True


def test_written_route_keeps_the_notice_when_the_mode_gate_stops_it(
    tmp_path: Path,
) -> None:
    """A run stopped by the public-mode gate still reports the conversion."""
    path = _write(tmp_path, _forcing_file_and_stebbs_on, "2026.5")
    in_memory = validate_config(path, continue_on_error=False)
    written = validate_config(path, write_outputs=True, continue_on_error=False)
    for report in (in_memory, written):
        assert report.verdict == "cannot_run"
        codes = [issue.code for issue in report.issues]
        assert codes.count(_CONVERTED) == 1, codes
        assert "experimental_features" in codes, codes
