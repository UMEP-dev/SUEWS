"""Tests for ``suews validate`` — Envelope shape + invalid-input regressions.

Acceptance for gh#1360:
- ``--format json`` output validates against the canonical SUEWS Envelope.
- Validation errors surface a ``schema_path`` and a ``hint``.
- Per ``.claude/rules/tests/patterns.md`` (Validation Edge Cases): every
  tightened input contract carries explicit regressions for negative
  values, the ``-999`` sentinel, and ``NaN`` — and at least one
  regression per public path. Here that's the CLI (``suews validate``)
  the dry run (the full run's checks without publishing, gh#2680) and the
  library function ``validate_single_file()`` on the same entry.

The fixtures all start from the bundled sample config and inject one
breaking change per parametrised case so the regression target is
unambiguous.
"""

from __future__ import annotations

from contextlib import contextmanager, nullcontext
import copy
from dataclasses import dataclass
from functools import lru_cache
from importlib.resources import as_file, files
import importlib.util
from inspect import signature
import json
import logging
import math
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys
from typing import Any, Callable, Dict, Iterator

from click.testing import CliRunner
from conftest import is_source_lane_only, resolve_suews_cli_command
import pytest
import yaml

pytestmark = [
    pytest.mark.unit,
    pytest.mark.os_compat,
    pytest.mark.contract("C-VALID", "C-ERROR"),
]


@dataclass(frozen=True)
class _CliResult:
    """Subprocess-compatible result wrapper for in-process Click invocations."""

    returncode: int
    stdout: str
    stderr: str


def _make_cli_runner() -> CliRunner:
    """Create a CliRunner with separate stdout/stderr across Click versions."""
    if "mix_stderr" in signature(CliRunner).parameters:
        return CliRunner(mix_stderr=False)
    return CliRunner()


def _invoke_validate_inprocess(
    route: str,
    args: list[str],
    *,
    cwd: Path | None = None,
    env: dict[str, str] | None = None,
) -> _CliResult:
    """Invoke ``suews validate`` or ``suews-validate`` Click entry point in-process.

    Rebuilds ``validate_config.console`` inside the isolated environment so a
    cached ``COLUMNS`` or ``FORCE_COLOR`` from before module import cannot leak
    into in-process Rich rendering.
    """
    from rich.console import Console

    from supy.cmd import validate_config as validate_config_mod
    from supy.cmd.suews_cli import cli as suews_cli

    command = validate_config_mod.cli if route == "suews-validate" else suews_cli
    full_args = list(args) if route == "suews-validate" else ["validate", *args]
    runner = _make_cli_runner()

    saved_env: dict[str, str | None] = {}
    old_console = validate_config_mod.console
    old_cwd = Path.cwd()
    try:
        if env is not None:
            for key in {"FORCE_COLOR", "CLICOLOR_FORCE"}:
                saved_env[key] = os.environ.get(key)
                if key in env:
                    os.environ[key] = env[key]
                else:
                    os.environ.pop(key, None)
            for key in ("COLUMNS", "NO_COLOR"):
                if key in env:
                    saved_env[key] = os.environ.get(key)
                    os.environ[key] = env[key]
        validate_config_mod.console = Console()
        if cwd is not None:
            os.chdir(cwd)
        result = runner.invoke(command, full_args, env=env)
    finally:
        validate_config_mod.console = old_console
        if cwd is not None:
            os.chdir(old_cwd)
        for key, prev in saved_env.items():
            if prev is None:
                os.environ.pop(key, None)
            else:
                os.environ[key] = prev

    return _CliResult(
        returncode=result.exit_code,
        stdout=result.stdout,
        stderr=result.stderr,
    )


# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------


@contextmanager
def _sample_yaml_path() -> Iterator[Path]:
    """Yield the bundled sample config as a filesystem path for Click."""
    resource = files("supy").joinpath("sample_data", "sample_config.yml")
    with as_file(resource) as path_sample:
        yield path_sample


@lru_cache(maxsize=1)
def _sample_data_files() -> dict[str, bytes]:
    """Cache bundled sample_data file bytes once per process via Traversable API."""
    sample_dir = files("supy").joinpath("sample_data")
    if not sample_dir.joinpath("sample_config.yml").is_file():
        pytest.skip("Sample data not available")
    return {
        resource.name: resource.read_bytes()
        for resource in sample_dir.iterdir()
        if resource.is_file()
    }


_YAML_LOADER = getattr(yaml, "CSafeLoader", yaml.SafeLoader)
_YAML_DUMPER = getattr(yaml, "CSafeDumper", yaml.SafeDumper)


def _load_yaml(text: str) -> Any:
    return yaml.load(text, Loader=_YAML_LOADER)


@lru_cache(maxsize=1)
def _sample_dict_template() -> Dict[str, Any]:
    resource = files("supy").joinpath("sample_data", "sample_config.yml")
    if not resource.is_file():
        pytest.skip(f"Sample config not available at {resource}")
    return _load_yaml(resource.read_text(encoding="utf-8"))


def _load_sample_dict() -> Dict[str, Any]:
    return copy.deepcopy(_sample_dict_template())


def _compact_site_sample():
    """Omit unrelated optional schedules and unwrap site values for location tests."""
    data = _load_sample_dict()
    props = data["sites"][0]["properties"]
    for key in ("stebbs", "building_archetype", "irrigation", "lumps", "spartacus"):
        props.pop(key, None)
    land_cover = props["land_cover"]
    props["land_cover"] = _unwrap_refvalues(land_cover)
    # The soil alias cases need the original wrapped values on paved surfaces.
    props["land_cover"]["paved"] = land_cover["paved"]
    return data


def _write_yaml(path: Path, payload: Dict[str, Any]) -> None:
    path.write_text(
        yaml.dump(payload, Dumper=_YAML_DUMPER, sort_keys=False), encoding="utf-8"
    )


def _set_first_paved_sfr(payload: Dict[str, Any], value: float) -> None:
    """Override the first site's ``land_cover.paved.sfr`` to ``value``.

    The sample config nests this as ``{"value": 0.43}``; we keep the
    RefValue wrapper so the change is structurally valid (only the
    numeric content is invalid).
    """
    sites = payload.get("sites") or []
    if not sites:
        pytest.skip("Sample config has no sites — fixture cannot be built")
    paved = sites[0]["properties"]["land_cover"]["paved"]
    if isinstance(paved.get("sfr"), dict) and "value" in paved["sfr"]:
        paved["sfr"]["value"] = value
    else:
        paved["sfr"] = {"value": value}


# ---------------------------------------------------------------------------
# Envelope shape — happy path
# ---------------------------------------------------------------------------



@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("dry_run", [False, True])
@pytest.mark.parametrize("field", ["model", "physics"])
@pytest.mark.parametrize("value", [None, [], "invalid", -999])
def test_validate_malformed_mapping_emits_location(
    tmp_path, mode, dry_run, field, value
):
    """Malformed containers fail through the real public command envelope."""
    from supy.cmd.suews_cli import cli

    payload = _compact_site_sample()
    container = payload if field == "model" else payload["model"]
    container[field] = value
    path = tmp_path / "malformed.yml"
    _write_yaml(path, payload)
    args = ["validate", str(path), "-p", "C", "--mode", mode, "--format", "json"]
    if dry_run:
        args.append("--dry-run")
    result = CliRunner().invoke(cli, args)

    assert result.exit_code == 1, result.output
    assert "Traceback" not in result.output
    envelope = json.loads(result.stdout)
    assert set(envelope) == {"status", "data", "errors", "warnings", "meta"}
    assert envelope["status"] == "error"
    expected = "model" if field == "model" else "model.physics"
    assert any(
        (error.get("yaml_path") or error.get("schema_path") or "")
        .replace(" -> ", ".") == expected
        and error.get("message")
        for error in envelope["errors"]
    ), envelope["errors"]


@pytest.mark.parametrize("mode", ["public", "dev"])
def test_validate_c_valid_mapping_executes_phase(tmp_path, mode):
    """A valid control must execute C and succeed, not merely avoid a crash."""
    from supy.cmd.suews_cli import cli

    path = _copy_sample_data(tmp_path)
    result = CliRunner().invoke(
        cli, ["validate", str(path), "-p", "C", "--mode", mode, "--format", "json"]
    )
    assert result.exit_code == 0, result.output
    envelope = json.loads(result.stdout)
    assert not envelope["errors"]
    assert envelope["data"]["phases_run"] == ["C"]

@lru_cache(maxsize=1)
def _resolved_sample_dict_template():
    """Use the supported model dump, not human-facing physics shorthand."""
    from supy.data_model.core.config import SUEWSConfig

    return SUEWSConfig.from_dict(_load_sample_dict()).model_dump(
        mode="json", exclude_none=True, round_trip=True
    )


def _resolved_sample_dict():
    """Return a fresh copy of the supported model dump."""
    return copy.deepcopy(_resolved_sample_dict_template())


@pytest.mark.parametrize("pipeline", ["C", "ABC"])
@pytest.mark.parametrize("spelling", ["canonical", "alias", "duplicate"])
def test_site_longitude_source_compatibility(tmp_path, pipeline, spelling):
    """Run the public CLI with canonical, alias-only and duplicate input."""
    import jsonschema
    from supy.cmd.suews_cli import cli
    from supy.data_model.configuration.publisher import generate_json_schema

    canonical = _resolved_sample_dict()
    # Establish the positive control independently before exercising aliases.
    jsonschema.Draft7Validator(generate_json_schema()).validate(canonical)
    path = tmp_path / "longitude.yml"
    props = canonical["sites"][0]["properties"]
    if spelling == "alias":
        props["lon"] = props.pop("lng")
    elif spelling == "duplicate":
        props["lon"] = copy.deepcopy(props["lng"])
    _write_yaml(path, canonical)
    original = path.read_bytes()
    result = CliRunner().invoke(
        cli,
        ["validate", "--pipeline", pipeline, "--dry-run",
         "--format", "json", str(path)],
    )
    assert path.read_bytes() == original
    envelope = json.loads(result.stdout)
    assert envelope["data"]["files"][0]["file"] == str(path)
    if spelling != "canonical":
        assert result.exit_code == 1, result.output
        errors = envelope["errors"]
        assert errors
        assert all(error["file"] == str(path) for error in errors)
        assert any(
            "lon" in f"{error.get('schema_path')} {error['message']}"
            for error in errors
        ), errors
    else:
        assert result.exit_code == 0, result.output
        assert envelope["errors"] == []


_LONGITUDE_ENTRIES = (
    "cli-C", "cli-ABC", "standalone-C", "standalone-ABC", "orchestrator-ABC",
)
_LONGITUDE_SPELLINGS = (
    "canonical", "alias", "alias-null", "alias-wrapped-null", "duplicate",
    "duplicate-null", "duplicate-invalid-both", "canonical-invalid",
)
_VALIDATION_MODES = ("public", "dev")
# The Click command and its standalone module share one implementation per
# pipeline, so each standalone entry starts on the opposite mode to its CLI
# twin: together they run every spelling in both modes through that pipeline.
_LONGITUDE_MODE_OFFSET = {
    "cli-C": 0, "standalone-C": 1, "cli-ABC": 1, "standalone-ABC": 0, "orchestrator-ABC": 0,
}
# Each case runs a whole validation pipeline. Every entry point meets every
# spelling (each entry normalises the input on its own path), while the mode
# alternates so that each entry and each spelling still runs in both modes:
# 40 cases instead of the 80 of the full product.
_LONGITUDE_CASES = [
    (entry, _VALIDATION_MODES[(_LONGITUDE_MODE_OFFSET[entry] + j) % 2], spelling)
    for entry in _LONGITUDE_ENTRIES
    for j, spelling in enumerate(_LONGITUDE_SPELLINGS)
]


@pytest.mark.parametrize(
    "entry,mode,spelling",
    _LONGITUDE_CASES,
    # Same order as the ids of the former stacked parametrisation (spelling,
    # mode, entry), so recorded durations still match the surviving cases.
    ids=[f"{spelling}-{mode}-{entry}" for entry, mode, spelling in _LONGITUDE_CASES],
)
def test_site_longitude_normal_pipeline(
    tmp_path, monkeypatch, capsys, entry, mode, spelling
):
    """Only lng is public; real phases must reject every lon spelling.

    Exercises the public Click commands and module orchestrator in-process
    against the working tree. ABC stops at B for missing/invalid lng,
    otherwise C rejects unknown lon. Rejection publishes the last successful
    phase's YAML and the diagnosis.
    """
    from supy._run_rust import config_to_engine_yaml
    from supy.data_model.core.config import SUEWSConfig
    from supy.data_model.validation.pipeline import orchestrator

    path = _copy_sample_data(tmp_path)
    data = _compact_site_sample()
    props = data["sites"][0]["properties"]
    props["lng"] = {"value": 0.0}
    if spelling.startswith("alias"):
        props["lon"] = props.pop("lng")
        if spelling == "alias-null":
            props["lon"] = None
        elif spelling == "alias-wrapped-null":
            props["lon"] = {"value": None}
    elif spelling == "duplicate-invalid-both":
        props["lng"] = {"value": "invalid"}
        props["lon"] = {"value": None}
    elif spelling.startswith("duplicate"):
        props["lon"] = (
            None if spelling == "duplicate-null" else copy.deepcopy(props["lng"])
        )
    elif spelling == "canonical-invalid":
        props["lng"] = {"value": "invalid"}
    _write_yaml(path, data)
    original = {
        item: (item.read_bytes(), item.stat().st_mtime_ns, item.stat().st_ctime_ns)
        for item in tmp_path.iterdir() if item.is_file()
    }
    updated_path = path.with_name(f"updated_{path.name}")
    report_path = path.with_name(f"report_{path.stem}.txt")
    pipeline = entry.rsplit("-", 1)[1]
    rejected = spelling != "canonical"
    stops_at_b = pipeline == "ABC" and (
        spelling.startswith("alias")
        or spelling in {"duplicate-invalid-both", "canonical-invalid"}
    )
    expected_phases = ["C"] if pipeline == "C" else (["A", "B"] if stops_at_b else ["A", "B", "C"])
    failed_phase = "B" if stops_at_b else "C"

    if entry == "orchestrator-ABC":
        monkeypatch.chdir(tmp_path)
        monkeypatch.setattr(
            "sys.argv",
            ["suews_yaml_processor", str(path), "--phase", "ABC", "--mode", mode],
        )
        exit_code = orchestrator.main()
        diagnostics = capsys.readouterr().out
    else:
        route = "suews-validate" if entry.startswith("standalone") else "suews"
        result = _invoke_validate_inprocess(
            route,
            # Stop mode: this test pins where each spelling is rejected.
            [str(path), "--pipeline", pipeline, "--mode", mode, "--format", "json",
             "--stop-on-error"],
            cwd=tmp_path,
        )
        exit_code = result.returncode
        diagnostics = result.stdout + result.stderr
        envelope = json.loads(result.stdout)
        assert envelope["data"]["phases_run"] == expected_phases
        assert bool(envelope["errors"]) == rejected

    assert exit_code == int(rejected), diagnostics
    assert "Traceback" not in diagnostics
    assert report_path.is_file(), diagnostics
    report = report_path.read_text(encoding="utf-8")
    sidecar = json.loads(report_path.with_suffix(".json").read_text(encoding="utf-8"))
    phases = sidecar["phases"]
    assert [phase["phase"] for phase in phases] == expected_phases
    assert [phase["phase"] for phase in phases if phase["status"] == "FAILED"] == (
        [failed_phase] if rejected else []
    )
    assert "sites[0].properties.lon changed to sites[0].properties.lng" not in report
    assert "A.INPUT.AMBIGUOUS_LONGITUDE" not in report
    assert "A.PIPELINE.EXCEPTION" not in report
    if entry != "orchestrator-ABC":
        assert envelope["data"]["validation_report"] == sidecar

    updated = _load_yaml(updated_path.read_text(encoding="utf-8"))
    annotated = updated["sites"][0]["properties"]
    for authored_key in ("lon", "lng"):
        if authored_key in props:
            assert annotated[authored_key] == props[authored_key]
    if rejected:
        authored_key = "lng" if spelling == "canonical-invalid" else "lon"
        if stops_at_b:
            assert any(issue["code"] == "geographic"
                       and issue.get("legacy_code") == "GEOGRAPHY.LNG"
                       and issue["severity"] == "ERROR"
                       and issue["yaml_path"] == "lng"
                       for issue in phases[-1]["issues"])
            if authored_key == "lon":
                assert any(issue["code"] == "schema_completeness"
                           and issue.get("legacy_code") == "A.EXTRA_PARAM"
                           and issue["yaml_path"] == "sites[0].properties.lon"
                           for issue in phases[0]["issues"])
                assert "sites[0].properties.lon" in report
            else:
                assert "lng" in report
        else:
            authored_issues = [
                issue for issue in phases[-1]["issues"]
                if f".properties.{authored_key}" in (issue.get("yaml_path") or "")
            ]
            assert authored_issues, phases[-1]
            if authored_key == "lon":
                assert any(
                    issue["code"] == "pydantic_model"
                    and issue.get("legacy_code") == "C.PYDANTIC.EXTRA_FORBIDDEN"
                    for issue in authored_issues
                )
            assert f"properties.{authored_key}" in report
        # A fallback is evidence, not an accepted alternative configuration.
        with pytest.raises(ValueError):
            SUEWSConfig.from_yaml(str(updated_path))
        if entry == "orchestrator-ABC":
            # The staged pipeline keeps its per-phase evidence on rejection.
            evidence, = tmp_path.glob(".suews-validate-*")
            last_success = "A" if stops_at_b else "B"
            assert updated_path.read_bytes() == (
                evidence / f"updated{last_success}_{path.name}"
            ).read_bytes()
            assert phases[-1]["yaml_out"] is None
        elif pipeline == "ABC":
            # The command publishes once from the in-memory engine: the
            # rejecting check names no YAML and no workspace is left behind.
            assert not list(tmp_path.glob(".suews-validate-*"))
            assert phases[-1]["yaml_out"] is None
    else:
        assert "lon" not in annotated
        config = SUEWSConfig.from_yaml(str(updated_path))
        longitude = config.sites[0].properties.lng
        assert getattr(longitude, "value", longitude) == 0.0
        resolved = _load_yaml(config_to_engine_yaml(config))["sites"][0]["properties"]
        assert "lon" not in resolved
        longitude = resolved["lng"]
        assert (longitude["value"] if isinstance(longitude, dict) else longitude) == 0.0
        if pipeline == "ABC":
            assert not list(tmp_path.glob(".suews-validate-*"))
    assert {
        item: (item.read_bytes(), item.stat().st_mtime_ns, item.stat().st_ctime_ns)
        for item in original
    } == original


_SOIL_ALIASES = (
    ("soil_depth", "soildepth"),
    ("soil_store_capacity", "soilstorecap"),
)
_SOIL_SPELLINGS = ("canonical", "alias")
_SOIL_FORMS = ("valid", "null", "wrapped-null")
_SOIL_PIPELINES = ("C", "ABC")
# Each case runs a whole validation pipeline. Field, spelling and value form
# are crossed in full (the alias-and-null combination per field is what this
# test guards). An alias runs through both pipelines, because each reads it as
# written and refuses it as the loader does (gh#2671); the canonical spelling
# takes one pipeline in turn. Mode is assigned so that
# every pair of values from any two of the five axes still appears: 18 cases
# instead of 48.
_SOIL_ALIAS_CASES = [
    (
        _VALIDATION_MODES[(s + k + p) % 2],
        _SOIL_PIPELINES[p],
        spelling,
        form,
        canonical,
        alias,
    )
    for f, (canonical, alias) in enumerate(_SOIL_ALIASES)
    for s, spelling in enumerate(_SOIL_SPELLINGS)
    for k, form in enumerate(_SOIL_FORMS)
    for p in (range(len(_SOIL_PIPELINES)) if spelling == "alias" else [(f + k) % 2])
]


def _covers_all_pairs(cases, axes):
    """True when every pair of values from two axes appears in some case."""
    for i in range(len(axes)):
        for j in range(i + 1, len(axes)):
            seen = {(case[i], case[j]) for case in cases}
            if any((a, b) not in seen for a in axes[i] for b in axes[j]):
                return False
    return True


def test_reduced_pipeline_case_lists_keep_pairwise_coverage():
    """The thinned longitude and soil-alias lists still cover every pair of axis values."""
    assert _covers_all_pairs(
        _LONGITUDE_CASES,
        (_LONGITUDE_ENTRIES, _VALIDATION_MODES, _LONGITUDE_SPELLINGS),
    )
    assert {(e, s) for e, _, s in _LONGITUDE_CASES} == {
        (e, s) for e in _LONGITUDE_ENTRIES for s in _LONGITUDE_SPELLINGS
    }
    for pipeline in ("C", "ABC"):
        twins = {f"cli-{pipeline}", f"standalone-{pipeline}"}
        assert {(m, s) for e, m, s in _LONGITUDE_CASES if e in twins} == {
            (m, s) for m in _VALIDATION_MODES for s in _LONGITUDE_SPELLINGS
        }
    soil = [(m, p, s, f, c) for m, p, s, f, c, _ in _SOIL_ALIAS_CASES]
    assert _covers_all_pairs(
        soil,
        (
            _VALIDATION_MODES,
            _SOIL_PIPELINES,
            _SOIL_SPELLINGS,
            _SOIL_FORMS,
            tuple(c for c, _ in _SOIL_ALIASES),
        ),
    )
    assert {(s, f, c) for _, _, s, f, c in soil} == {
        (s, f, c)
        for s in _SOIL_SPELLINGS
        for f in _SOIL_FORMS
        for c, _ in _SOIL_ALIASES
    }
    assert {(p, f, c) for _, p, s, f, c in soil if s == "alias"} == {
        (p, f, c)
        for p in _SOIL_PIPELINES
        for f in _SOIL_FORMS
        for c, _ in _SOIL_ALIASES
    }


@pytest.mark.parametrize(
    "mode,pipeline,spelling,form,canonical,alias",
    _SOIL_ALIAS_CASES,
    # Same order as the ids of the former stacked parametrisation, so recorded
    # durations still match the surviving cases.
    ids=[
        f"{canonical}-{alias}-{form}-{spelling}-{pipeline}-{mode}"
        for mode, pipeline, spelling, form, canonical, alias in _SOIL_ALIAS_CASES
    ],
)
def test_supported_soil_aliases_preserve_required_null_rejection(
    tmp_path, mode, pipeline, spelling, form, canonical, alias
):
    """No pipeline renames an older soil spelling; neither spelling hides explicit nulls.

    The loader reads only current names, so it refuses an alias, and every
    validate pipeline reads the file as written and refuses it too (gh#2671).
    """
    from supy.cmd.suews_cli import cli
    from supy.data_model.core.config import SUEWSConfig

    path = _copy_sample_data(tmp_path)
    data = _compact_site_sample()
    paved = data["sites"][0]["properties"]["land_cover"]["paved"]
    key = canonical if spelling == "canonical" else alias
    value = paved.pop(canonical)
    paved[key] = value if form == "valid" else (None if form == "null" else {"value": None})
    alias_refused = spelling == "alias"
    rejected = form != "valid" or alias_refused
    required_value = pytest.raises(ValueError, match=canonical) if form != "valid" else nullcontext()
    loader_outcome = pytest.raises(ValueError, match=alias) if key == alias else required_value
    with loader_outcome:
        SUEWSConfig.from_dict(data)
    _write_yaml(path, data)
    original = {p: p.read_bytes() for p in tmp_path.iterdir() if p.is_file()}
    output_key = key
    # Nothing renames the alias: the updated file keeps the spelling as written.
    result = CliRunner().invoke(cli, [
        "validate", str(path), "--pipeline", pipeline, "--mode", mode, "--format", "json",
    ])
    assert result.exit_code == int(rejected), result.output
    assert "Traceback" not in result.output
    envelope = json.loads(result.stdout)
    assert bool(envelope["errors"]) == rejected
    assert envelope["data"]["phases_run"][0] == pipeline[0]
    report_path = tmp_path / f"report_{path.stem}.txt"
    sidecar = json.loads(report_path.with_suffix(".json").read_text(encoding="utf-8"))
    assert envelope["data"]["validation_report"] == sidecar
    updated = tmp_path / f"updated_{path.name}"
    assert all(
        issue["code"] != "C.PIPELINE.EXCEPTION"
        and issue.get("legacy_code") != "C.PIPELINE.EXCEPTION"
        for phase in sidecar["phases"]
        for issue in phase["issues"]
    )
    loader_outcome = (
        pytest.raises(ValueError, match=alias) if output_key == alias else required_value
    )
    with loader_outcome:
        SUEWSConfig.from_yaml(str(updated))
    if rejected:
        # These existing soil completeness diagnostics intentionally use the
        # canonical field name, independently of the longitude unknown-key rule;
        # an alias reaching the loader is refused under its own name.
        named = alias if alias_refused else canonical
        assert named in report_path.read_text(encoding="utf-8")
        assert sidecar["overall_status"] == "FAILED"
    else:
        block = _load_yaml(updated.read_text(encoding="utf-8"))["sites"][0]["properties"]["land_cover"]["paved"]
        assert block[output_key] == value
    assert {p: p.read_bytes() for p in original} == original


def test_schema_file_longitude_source_compatibility(tmp_path):
    """The schema library path has its own independently valid control."""
    import jsonschema
    from supy.cmd.schema_cli import validate_file_against_schema
    from supy.data_model.configuration.publisher import generate_json_schema

    canonical = _resolved_sample_dict()
    jsonschema.Draft7Validator(generate_json_schema()).validate(canonical)
    path = tmp_path / "schema-longitude.yml"
    for spelling in ["canonical", "alias", "duplicate"]:
        data = copy.deepcopy(canonical)
        props = data["sites"][0]["properties"]
        if spelling == "alias":
            props["lon"] = props.pop("lng")
        elif spelling == "duplicate":
            props["lon"] = copy.deepcopy(props["lng"])
        _write_yaml(path, data)
        original = path.read_bytes()
        valid, errors = validate_file_against_schema(path)
        assert path.read_bytes() == original
        if spelling != "canonical":
            assert not valid
            assert "lon" in str(errors)
        else:
            assert valid, errors


def test_historical_file_stamp_does_not_enable_current_longitude_fold(
    tmp_path, monkeypatch
):
    """Default schema dispatch honours the file stamp; lon stays unknown.

    The publisher currently generates model schemas with version metadata,
    not archived historical shapes. Assert dispatch without inventing a
    historical longitude rejection policy.
    """
    import jsonschema
    from supy.cmd import schema_cli
    from supy.data_model.core.config import SUEWSConfig

    data = _resolved_sample_dict()
    data["schema_version"] = "2026.5.dev5"
    path = tmp_path / "historical.yml"
    generate = schema_cli.generate_json_schema
    versions = []

    def record_version(*, version):
        versions.append(version)
        return generate(version=version)

    monkeypatch.setattr(schema_cli, "generate_json_schema", record_version)
    for alias in [False, True]:
        if alias:
            props = data["sites"][0]["properties"]
            props["lon"] = props.pop("lng")
        _write_yaml(path, data)
        original = path.read_bytes()
        # Default mode still performs the human-facing loader's semantic check.
        if alias:
            with pytest.raises(ValueError, match="lon"):
                SUEWSConfig.from_yaml(str(path))
        else:
            SUEWSConfig.from_yaml(str(path))
        schema_errors = list(jsonschema.Draft7Validator(
            generate(version=data["schema_version"])
        ).iter_errors(data))
        if not alias:
            assert not schema_errors
        valid, errors = schema_cli.validate_file_against_schema(path)
        assert valid == (not schema_errors), errors
        model_errors = [error for error in errors if error.startswith("Model validation:")]
        assert len(model_errors) == int(alias)
        if alias:
            assert "lon" in model_errors[0]
        assert len(errors) == len(schema_errors) + int(alias)
        assert versions[-1] == data["schema_version"]
        assert path.read_bytes() == original


@pytest.mark.parametrize("entry", ["schema", "validate"])
@pytest.mark.parametrize("spelling", ["canonical", "alias", "duplicate"])
def test_explicit_historical_target_skips_longitude_fold(
    tmp_path, monkeypatch, entry, spelling
):
    """Explicit old targets retain schema-only validation for both helpers."""
    import jsonschema
    from supy.cmd import schema_cli, validate_config
    from supy.data_model.configuration.publisher import generate_json_schema
    from supy.data_model.core.config import SUEWSConfig

    data = _resolved_sample_dict()
    target = "2026.5.dev5"
    props = data["sites"][0]["properties"]
    if spelling == "alias":
        props["lon"] = props.pop("lng")
    elif spelling == "duplicate":
        props["lon"] = copy.deepcopy(props["lng"])
    path = tmp_path / "historical-target.yml"
    _write_yaml(path, data)
    original = path.read_bytes()
    schema = generate_json_schema(version=target)
    expected = list(jsonschema.Draft7Validator(schema).iter_errors(data))

    def unexpected_current_validation(*args, **kwargs):
        pytest.fail("Explicit historical target used current model validation")

    monkeypatch.setattr(SUEWSConfig, "from_yaml", unexpected_current_validation)
    if entry == "schema":
        valid, errors = schema_cli.validate_file_against_schema(
            path, schema_version=target
        )
    else:
        valid, errors = validate_config.validate_single_file(
            path, schema, schema_version=target
        )
    assert valid == (not expected), errors
    assert len(errors) == len(expected)
    assert path.read_bytes() == original



def test_validate_sample_config_emits_envelope() -> None:
    """``suews validate <sample> --format json`` emits the canonical envelope."""
    from supy.cmd.validate_config import cli as validate_cli

    with _sample_yaml_path() as sample:
        if not sample.exists():
            pytest.skip(f"Sample config not available at {sample}")

        runner = CliRunner()
        result = runner.invoke(
            validate_cli,
            [
                "--pipeline",
                "ABC",
                "--dry-run",
                "--format",
                "json",
                str(sample),
            ],
        )
    assert result.exit_code in {0, 1}, result.output
    envelope = json.loads(result.stdout)
    assert set(envelope.keys()) == {"status", "data", "errors", "warnings", "meta"}
    assert envelope["status"] in {"success", "warning", "error"}
    meta = envelope["meta"]
    for key in (
        "schema_version",
        "suews_version",
        "supy_version",
        "git_commit",
        "command",
        "started_at",
        "ended_at",
    ):
        assert key in meta, f"meta key {key!r} missing from envelope"


def test_validate_pipeline_c_json_accepts_multiple_files() -> None:
    """Pipeline C dry-run JSON mode validates more than one file."""
    from supy.cmd.validate_config import cli as validate_cli

    with _sample_yaml_path() as sample:
        if not sample.exists():
            pytest.skip(f"Sample config not available at {sample}")

        runner = CliRunner()
        result = runner.invoke(
            validate_cli,
            [
                "--pipeline",
                "C",
                "--dry-run",
                "--format",
                "json",
                str(sample),
                str(sample),
            ],
        )
    assert result.exit_code == 0, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "success"
    assert len(envelope["data"]["files"]) == 2


@pytest.fixture
def public_validator_sample(tmp_path):
    """Keep the sample's relative forcing reference beside its configuration."""
    project = tmp_path / "project"
    project.mkdir()
    path = _copy_sample_data(project)
    payload = _sample_dict_template()
    forcing_file = payload["model"]["control"]["forcing"]["file"]["value"]
    assert not Path(forcing_file).is_absolute()
    assert (path.parent / forcing_file).is_file()
    return path


def _source_file_snapshot(root):
    """Record complete source bytes and write/change timestamps, including forcing."""
    snapshot = {}
    for path in root.rglob("*"):
        if path.is_file():
            content = path.read_bytes()
            stat = path.stat()
            snapshot[path.relative_to(root)] = (
                content, stat.st_mtime_ns, stat.st_ctime_ns,
            )
    return snapshot


def _run_public_validation(path, pipeline, out_format, cwd, *, dry_run=False):
    args = [str(path), "-p", pipeline]
    if dry_run:
        args.append("--dry-run")
    if out_format == "json":
        args.extend(["--format", "json"])
    # Omitting --format exercises the public command's default table renderer.
    env = {
        k: v
        for k, v in os.environ.items()
        if k not in {"FORCE_COLOR", "CLICOLOR_FORCE"}
    }
    env.update({"COLUMNS": "240", "NO_COLOR": "1"})
    return _invoke_validate_inprocess("suews", args, cwd=cwd, env=env)


def _run_installed_validate_subprocess(route, args, cwd):
    """Run the console script (or source-lane CLI dispatch) in a subprocess for CLI smoke coverage."""
    command = resolve_suews_cli_command(route) + (
        ["validate"] if route == "suews" else []
    )
    # PYTHONWARNINGS is dropped so the child runs under Python's default
    # warning filters, as an end user's shell does.
    env = {
        k: v
        for k, v in os.environ.items()
        if k not in {"FORCE_COLOR", "CLICOLOR_FORCE", "PYTHONWARNINGS"}
    }
    env.update({"COLUMNS": "240", "NO_COLOR": "1"})
    return subprocess.run(
        command + list(args),
        cwd=cwd,
        env=env,
        capture_output=True,
        text=True,
        check=False,
        timeout=180,
    )


def _expected_forcing_on_verdict() -> str:
    """Return the documented ``--forcing on`` verdict for this environment.

    ``evaluate_runtime_readiness_for_config`` promotes ``config_runnable`` to
    ``run_ready`` only when the compiled Rust backend is present; in a
    wheel-free source checkout (``SUEWS_SOURCE_LANE_ONLY=1`` or no compiled
    ``suews_bridge`` extension), ``backend_readiness`` is non-blockingly
    skipped and the verdict honestly stays ``config_runnable``.
    """
    if is_source_lane_only():
        return "config_runnable"
    # Require a concrete module loader/origin so the Rust crate source directory
    # ``src/suews_bridge/`` (a PEP 420 namespace package when PYTHONPATH=src)
    # is not mistaken for a compiled extension.
    has_bridge = any(
        (spec := importlib.util.find_spec(name)) is not None
        and spec.loader is not None
        and spec.origin is not None
        for name in ("supy.suews_bridge", "suews_bridge")
    )
    return "run_ready" if has_bridge else "config_runnable"


# The bundled sample's faibldg (0.11) sits below the range its own building
# geometry implies (#753), so a dry run of the unmodified sample that reaches
# Phase B is valid with exactly this one warning.
# The dry run reports the full run's warnings with no filter of its own
# (gh#2680): the two surfaces the sample leaves at zero fraction, and the FAI.
_SAMPLE_GEOMETRY_WARNING_CODES = [
    "land_cover",
    "land_cover",
    "morphology",
]
_SAMPLE_GEOMETRY_LEGACY_CODES = [
    "LAND_COVER.LAND_COVER_EVETR",
    "LAND_COVER.LAND_COVER_BSOIL",
    "LAND_COVER.BLDGS_FAIBLDG",
]


def _assert_sample_geometry_warning_only(envelope: dict) -> None:
    """Assert a dry-run envelope of the bundled sample carries only its advisories."""
    assert envelope["status"] == "warning"
    assert [w["issue_code"] for w in envelope["warnings"]] == (
        _SAMPLE_GEOMETRY_WARNING_CODES
    )
    assert [w.get("legacy_code") for w in envelope["warnings"]] == (
        _SAMPLE_GEOMETRY_LEGACY_CODES
    )


def _assert_dry_run_forcing_json_subprocess(route: str, tmp_path: Path) -> None:
    """Assert fresh-process ``--dry-run --forcing on --format json`` stays pure JSON."""
    expected_valid_verdict = _expected_forcing_on_verdict()
    for name, drop_forcing, expected_rc, expected_status, expected_verdict in (
        ("forcing_json_case", False, 0, "warning", expected_valid_verdict),
        ("missing_forcing_json_case", True, 1, "error", "cannot_run"),
    ):
        case_dir = tmp_path / name
        case_dir.mkdir()
        cfg_path = _copy_sample_data(case_dir)
        if drop_forcing:
            (case_dir / "Kc_2012_data_60.txt").unlink()
        res = _run_installed_validate_subprocess(
            route,
            ["--dry-run", "--forcing", "on", "--format", "json", str(cfg_path)],
            case_dir,
        )
        assert res.returncode == expected_rc, res.stdout + res.stderr
        assert res.stdout.lstrip().startswith("{"), res.stdout[:200]
        env = json.loads(res.stdout)
        assert env["status"] == expected_status
        if expected_rc == 0:
            _assert_sample_geometry_warning_only(env)
        assert env["data"]["is_valid"] is (expected_rc == 0)
        assert env["data"]["verdict"] == expected_verdict


@pytest.mark.e2e
@pytest.mark.parametrize(
    ("route", "case", "out_format"),
    [
        ("suews", "valid", "json"),
        ("suews-validate", "bad-tstep", None),
    ],
    ids=["suews-valid-json", "suews-validate-invalid-table"],
)
def test_installed_validate_cli_subprocess_smoke(
    tmp_path, public_validator_sample, route, case, out_format
):
    """Focused subprocess smoke test for installed ``suews validate`` and ``suews-validate``."""
    path = public_validator_sample
    if case == "bad-tstep":
        payload = _load_sample_dict()
        payload["model"]["control"]["tstep"] = "not an integer"
        _write_yaml(path, payload)
    before = _source_file_snapshot(tmp_path)
    args = [str(path), "-p", "C", "--dry-run"]
    if out_format == "json":
        args.extend(["--format", "json"])
    result = _run_installed_validate_subprocess(route, args, tmp_path)
    valid = case == "valid"
    assert result.returncode == (0 if valid else 1), result.stdout + result.stderr
    assert "Traceback" not in result.stdout + result.stderr
    # The explicit -p selector is deprecated; the notice must reach a user
    # under default warning filters, on stderr so JSON stdout stays parseable.
    assert (
        "DEPRECATED: The `-p`/`--pipeline C` phase selector is deprecated"
        in result.stderr
    )
    assert "phase selector is deprecated" not in result.stdout
    assert _source_file_snapshot(tmp_path) == before
    if out_format == "json":
        envelope = json.loads(result.stdout)
        assert set(envelope) == {"status", "data", "errors", "warnings", "meta"}
        assert envelope["status"] == "success"
        assert envelope["data"]["is_valid"] is True
        assert envelope["errors"] == []
        _assert_dry_run_forcing_json_subprocess(route, tmp_path)
    else:
        assert "DEPRECATED: 'suews-validate'" in result.stderr
        rendered = re.sub(r"\s+", " ", result.stdout.replace("|", " "))
        assert "Summary: 0/1 files valid" in rendered
        assert "model.control.tstep" in rendered


@pytest.mark.parametrize("pipeline", ["C", "ABC"])
@pytest.mark.parametrize("out_format", [pytest.param(None, id="default"), "json"])
@pytest.mark.parametrize("case", ["valid", "bad-tstep", "unknown-property"])
def test_public_validate_dry_run_reports_field_reason_without_writes(
    tmp_path, public_validator_sample, pipeline, out_format, case
):
    """Exercise the public command in-process, including its ordinary renderer."""
    path = public_validator_sample
    payload = _load_sample_dict()
    expected_path = expected_reason = expected_code = None
    # The dry run reports the engine's model check (gh#2680).
    if case == "bad-tstep":
        payload["model"]["control"]["tstep"] = "not an integer"
        expected_path = "model.control.tstep.int"
        expected_reason = (
            "Input should be a valid integer, unable to parse string as an integer"
        )
        expected_code = "pydantic_model"
        expected_legacy = "C.PYDANTIC.INT_PARSING"
    elif case == "unknown-property":
        payload["sites"][0]["properties"]["unknown_extra"] = 42
        expected_path = "sites.1.properties.unknown_extra"
        expected_reason = "Extra inputs are not permitted"
        expected_code = "pydantic_model"
        expected_legacy = "C.PYDANTIC.EXTRA_FORBIDDEN"
    else:
        expected_legacy = None
    if case != "valid":
        _write_yaml(path, payload)
    # Existing generated files must also remain unchanged in read-only mode.
    for name in (
        f"updated_{path.name}", f"report_{path.stem}.txt", f"report_{path.stem}.json",
    ):
        (path.parent / name).write_bytes(b"previous output: do not replace\n")
    before = _source_file_snapshot(tmp_path)
    entries_before = set(tmp_path.rglob("*"))
    result = _run_public_validation(
        path, pipeline, out_format, tmp_path, dry_run=True,
    )
    valid = case == "valid"
    assert result.returncode == (0 if valid else 1), result.stdout + result.stderr
    assert "Traceback" not in result.stderr + result.stdout
    assert "TypeError" not in result.stderr + result.stdout
    assert set(tmp_path.rglob("*")) == entries_before
    assert _source_file_snapshot(tmp_path) == before

    if out_format == "json":
        envelope = json.loads(result.stdout)
        if valid and "B" in pipeline:
            _assert_sample_geometry_warning_only(envelope)
        else:
            assert envelope["status"] == ("success" if valid else "error")
        assert envelope["data"]["is_valid"] is valid
        record, = envelope["data"]["files"]
        assert record["valid"] is valid
        assert record["error_count"] == len(envelope["errors"])
        if valid:
            assert envelope["errors"] == []
        else:
            # Independent expected field and reason, not just a non-empty error
            # or parity with another output produced by the same implementation.
            assert any(
                issue["schema_path"] == expected_path
                and issue["message"] == expected_reason
                and issue["issue_code"] == expected_code
                and issue.get("legacy_code") == expected_legacy
                and issue["severity"] == "ERROR"
                for issue in envelope["errors"]
            ), envelope["errors"]
    else:
        assert not any("\u2500" <= ch <= "\u257f" for ch in result.stdout)
        border_lines = [
            line.strip()
            for line in result.stdout.splitlines()
            if line.strip().startswith("+")
        ]
        assert len(border_lines) >= 2, result.stdout
        assert all(
            line.isascii() and set(line) <= set("+-=") for line in border_lines
        ), border_lines
        rendered = re.sub(r"\s+", " ", result.stdout.replace("|", " "))
        assert f"Summary: {1 if valid else 0}/1 files valid" in rendered
        assert ("Valid" if valid else "Invalid") in rendered
        if not valid:
            assert f"{expected_path}: {expected_reason}" in rendered
            assert "'code':" not in rendered
            assert "ValidationError object" not in rendered
            if case == "bad-tstep":
                # Brackets in a path are data, not Rich markup.
                assert "RefValue[int]" in rendered


@pytest.mark.parametrize("pipeline", ["C", "ABC"])
@pytest.mark.parametrize("out_format", [pytest.param(None, id="default"), "json"])
def test_public_validate_normal_sample_preserves_sources(
    tmp_path, public_validator_sample, pipeline, out_format
):
    """The dry-run control must also be valid with real config-relative forcing."""
    path = public_validator_sample
    before = _source_file_snapshot(tmp_path)
    result = _run_public_validation(path, pipeline, out_format, tmp_path)
    assert result.returncode == 0, result.stdout + result.stderr
    assert "Traceback" not in result.stdout + result.stderr
    after = _source_file_snapshot(tmp_path)
    assert all(after.get(name) == content for name, content in before.items())
    report_path = path.parent / f"report_{path.stem}.txt"
    sidecar_path = report_path.with_suffix(".json")
    updated_path = path.parent / f"updated_{path.name}"
    assert "Validation stopped at:" not in report_path.read_text(encoding="utf-8")
    report = json.loads(sidecar_path.read_text(encoding="utf-8"))
    assert [phase["phase"] for phase in report["phases"]] == list(pipeline)
    assert all(phase["status"] != "FAILED" for phase in report["phases"])
    updated = _load_yaml(updated_path.read_text(encoding="utf-8"))
    tstep = updated["model"]["control"]["tstep"]
    assert (tstep["value"] if isinstance(tstep, dict) else tstep) == 300
    if out_format == "json":
        envelope = json.loads(result.stdout)
        # Phase B reports the sample's zero-area evergreen surface as an advisory.
        if "B" in pipeline:
            assert envelope["status"] == "warning"
            assert all("phase" not in warning for warning in envelope["warnings"])
            assert any(
                warning["code"] == "land_cover"
                and warning.get("legacy_code") == "LAND_COVER.LAND_COVER_EVETR"
                for warning in envelope["warnings"]
            )
        else:
            assert envelope["status"] == "success"
            assert envelope["warnings"] == []
        assert envelope["errors"] == []
        assert envelope["data"]["phases_run"] == list(pipeline)
        assert envelope["data"]["validation_report"] == report
    else:
        assert "Validation completed" in result.stdout


# ---------------------------------------------------------------------------
# Report consolidation regressions — gh#1466 / gh#1458
# ---------------------------------------------------------------------------


def _copy_sample_data(dst: Path) -> Path:
    """Copy the bundled sample config and its forcing file into ``dst``.

    The forcing file must sit beside the config so Phase B forcing
    validation resolves it and the science checks run end-to-end. Returns
    the path to the copied ``sample_config.yml``.
    """
    for name, content in _sample_data_files().items():
        (dst / name).write_bytes(content)
    return dst / "sample_config.yml"


def test_missing_schema_version_keeps_review_and_suggestion_sections(
    tmp_path: Path,
) -> None:
    """A YAML missing ``schema_version`` must still surface the Phase B
    ``REVIEW ADVISED`` / ``SUGGESTED UPDATES`` sections — gh#1466 / gh#1458.

    Root cause: Phase C's INFO consolidation short-circuited to an
    INFO-only report whenever it detected *any* default value. A missing
    ``schema_version`` is the common trigger, so the upstream phase
    content carried in ``no_action_messages`` (Phase A renames, Phase B
    review/suggestion sections) was silently dropped — the report
    collapsed to a single ``## INFO`` line about the missing field.
    """
    from supy.cmd.validate_config import cli as validate_cli

    config_path = _copy_sample_data(tmp_path)

    # Strip the ``schema_version`` line textually so the rest of the
    # bundled config is byte-for-byte unchanged (no YAML round-trip).
    original = config_path.read_text(encoding="utf-8")
    stripped = "".join(
        line
        for line in original.splitlines(keepends=True)
        if not line.startswith("schema_version")
    )
    assert stripped != original, "fixture must contain a schema_version line"
    config_path.write_text(stripped, encoding="utf-8")

    runner = CliRunner()
    result = runner.invoke(validate_cli, ["--mode", "dev", str(config_path)])
    assert result.exit_code in {0, 1}, result.output

    report_path = tmp_path / "report_sample_config.txt"
    assert report_path.exists(), result.output
    report = report_path.read_text(encoding="utf-8")

    # The missing-schema_version INFO is expected to be reported ...
    assert "schema_version" in report, report
    # ... but it must NOT have replaced the upstream phase sections.
    assert "## REVIEW ADVISED" in report, report
    assert "## SUGGESTED UPDATES" in report, report


# ---------------------------------------------------------------------------
# Validation edge cases — CLI path
# ---------------------------------------------------------------------------


def _mutate_negative(payload: Dict[str, Any]) -> None:
    _set_first_paved_sfr(payload, -0.1)


def _mutate_sentinel(payload: Dict[str, Any]) -> None:
    _set_first_paved_sfr(payload, -999.0)


def _mutate_nan(payload: Dict[str, Any]) -> None:
    _set_first_paved_sfr(payload, float("nan"))


@pytest.mark.parametrize(
    "case_name, mutator",
    [
        ("negative", _mutate_negative),
        ("sentinel_minus_999", _mutate_sentinel),
        ("nan", _mutate_nan),
    ],
)
def test_validate_invalid_sfr_returns_error_envelope(
    tmp_path: Path,
    case_name: str,
    mutator: Callable[[Dict[str, Any]], None],
) -> None:
    """Each invalid-input pattern must produce a structured error envelope.

    Per ``patterns.md`` (Validation Edge Cases): cover negative, ``-999``
    sentinel, and ``NaN`` — separately, with one regression per pattern.
    """
    from supy.cmd.validate_config import cli as validate_cli

    payload = _load_sample_dict()
    mutator(payload)
    config_path = tmp_path / f"sample_{case_name}.yml"
    _write_yaml(config_path, payload)

    runner = CliRunner()
    result = runner.invoke(
        validate_cli,
        [
            "--pipeline",
            "ABC",
            "--dry-run",
            "--format",
            "json",
            str(config_path),
        ],
    )
    # Exit non-zero on invalid; envelope still parsable on stdout.
    assert result.exit_code != 0, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    assert envelope["errors"], "expected non-empty errors array"
    # At least one error must surface a schema path and a hint.
    assert any(
        err.get("schema_path") and err.get("hint") for err in envelope["errors"]
    ), envelope["errors"]


# ---------------------------------------------------------------------------
# Validation edge cases — library function path
# ---------------------------------------------------------------------------


def _dry_run_errors(path: Path, *extra: str) -> tuple[bool, list[dict]]:
    """Run ``suews validate --dry-run --format json`` on *path*.

    Returns whether the file is valid and the envelope's errors.
    """
    from supy.cmd.validate_config import cli as validate_cli

    result = CliRunner().invoke(
        validate_cli, ["--dry-run", "--format", "json", *extra, str(path)]
    )
    envelope = json.loads(result.stdout)
    return envelope["data"]["is_valid"], envelope["errors"]


def test_dry_run_rejects_negative_sfr(tmp_path: Path) -> None:
    """The dry run (the full run's checks, gh#2680) rejects a negative ``sfr``."""
    payload = _load_sample_dict()
    _mutate_negative(payload)
    config_path = tmp_path / "sample_negative.yml"
    _write_yaml(config_path, payload)

    is_valid, errors = _dry_run_errors(config_path)

    assert not is_valid
    assert errors, "expected at least one error for a negative sfr"


def test_dry_run_rejects_storage_value_plus_nested_qf(
    tmp_path: Path,
) -> None:
    """Malformed storage-heat family values must not be partially folded."""
    payload = _load_sample_dict()
    payload["model"]["physics"]["storage_heat"] = {
        "ohm": {"value": 1, "include_qf": False}
    }
    config_path = tmp_path / "bad_storage_heat.yml"
    _write_yaml(config_path, payload)

    is_valid, errors = _dry_run_errors(config_path)

    assert not is_valid
    assert any(
        "storage_heat" in f"{error.get('schema_path')} {error['message']}"
        for error in errors
    ), errors


# ---------------------------------------------------------------------------
# Critical-physics structural-presence — gh#1409
# ---------------------------------------------------------------------------


def _minimal_paved_only_config(schema_version: str) -> Dict[str, Any]:
    """Build a minimal YAML that passes schema and Pydantic but lacks the
    required ``model.physics`` keys.

    Uses ``land_cover.paved.sfr=1.0`` with its required soil parameters so
    the Pydantic ``model_validator`` does not reject the payload via
    site-level critical-null checks. This isolates the structural-presence
    gap closed in gh#1409.
    """
    return {
        "schema_version": schema_version,
        "name": "gh1409-regression",
        "description": "missing model.physics keys",
        "model": {
            "control": {
                "tstep": 300,
                "forcing": {"file": "forcing.txt"},
                "start_time": "2020-01-01",
                "end_time": "2020-01-31",
            },
            "physics": {},
        },
        "sites": [
            {
                "name": "regression",
                "gridiv": 1,
                "properties": {
                    "lat": {"value": 33.45},
                    "lng": {"value": -112.07},
                    "alt": {"value": 331},
                    "timezone": {"value": -7},
                    "surfacearea": {"value": 1.0},
                    "land_cover": {
                        "paved": {
                            "sfr": {"value": 1.0},
                            "soil_depth": {"value": 350.0},
                            "soil_store_capacity": {"value": 150.0},
                            "saturated_hydraulic_conductivity": {"value": 0.0005},
                        },
                        "bldgs": {"sfr": {"value": 0.0}},
                        "evetr": {"sfr": {"value": 0.0}},
                        "dectr": {"sfr": {"value": 0.0}},
                        "grass": {"sfr": {"value": 0.0}},
                        "bsoil": {"sfr": {"value": 0.0}},
                        "water": {"sfr": {"value": 0.0}},
                    },
                },
            }
        ],
    }


def test_validate_flags_missing_critical_physics_params(tmp_path: Path) -> None:
    """A YAML with ``model.physics: {}`` must fail with one finding per
    missing critical physics field.

    Regression for gh#1409: Pydantic auto-fills ``ModelPhysics`` enum
    defaults so ``model.physics: {}`` previously passed the dry-run
    JSON path with ``status="success"``. The MCP wrapper consumed the
    false-success envelope and stopped iterating. The dry run reports the
    full run's findings (gh#2680), which name every missing
    ``CRITICAL_PHYSICS_PARAMS`` entry.
    """
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION
    from supy.data_model.validation.pipeline.orchestrator import (
        CRITICAL_PHYSICS_PARAMS,
    )
    from supy.data_model.core.field_names import folded_leaves

    payload = _minimal_paved_only_config(CURRENT_SCHEMA_VERSION)
    config_path = tmp_path / "missing_physics.yml"
    _write_yaml(config_path, payload)

    is_valid, errors = _dry_run_errors(config_path)

    assert not is_valid

    flagged = {
        err["schema_path"]
        for err in errors
        if (err.get("schema_path") or "").startswith("model.physics.")
    }
    # gh#1456 + gh#2363: when STEBBS is off/omitted, only the non-STEBBS
    # critical physics options are required; enabling STEBBS also requires the
    # six nested model.physics.stebbs.* leaves.
    stebbs_leaf_names = set(folded_leaves("ModelPhysics", "stebbs").values())
    expected_stebbs_off = {
        f"model.physics.{name}"
        for name in CRITICAL_PHYSICS_PARAMS
        if name not in stebbs_leaf_names
    }
    assert flagged == expected_stebbs_off, (
        f"missing fields not flagged: {expected_stebbs_off - flagged}; "
        f"unexpected fields flagged: {flagged - expected_stebbs_off}"
    )

    payload_stebbs_on = copy.deepcopy(payload)
    payload_stebbs_on["model"]["physics"] = {"stebbs": {"enabled": {"value": True}}}
    config_stebbs_on = tmp_path / "missing_physics_stebbs_on.yml"
    _write_yaml(config_stebbs_on, payload_stebbs_on)
    is_valid_on, errors_on = _dry_run_errors(config_stebbs_on)
    assert not is_valid_on
    flagged_on = {
        err["schema_path"]
        for err in errors_on
        if (err.get("schema_path") or "").startswith("model.physics.")
    }
    expected_stebbs_on = {
        (
            f"model.physics.stebbs.{name}"
            if name in stebbs_leaf_names
            else f"model.physics.{name}"
        )
        for name in CRITICAL_PHYSICS_PARAMS
    }
    assert flagged_on == expected_stebbs_on, (
        f"missing fields not flagged: {expected_stebbs_on - flagged_on}; "
        f"unexpected fields flagged: {flagged_on - expected_stebbs_on}"
    )


def test_validate_flat_stebbs_form_refused_as_loader_refuses(tmp_path: Path) -> None:
    """A current-labelled YAML in the older FLAT STEBBS form (gh#1456, gh#2671).

    ``SUEWSConfig.from_yaml`` no longer folds a flat ``stebbs: {value: 1}``
    master toggle and flat relocated leaves into the nested ``stebbs`` block
    in a current file; the converter owns that form. The dry run gives the
    loader's verdict: it refuses the file and names the flat key.
    """
    from supy.data_model.core.config import SUEWSConfig

    payload = _load_sample_dict()
    physics = payload["model"]["physics"]
    physics["stebbs"] = {"value": 1}
    physics["capacitance"] = {"value": 1}
    config_path = tmp_path / "flat_stebbs.yml"
    _write_yaml(config_path, payload)

    with pytest.raises(ValueError, match="capacitance"):
        SUEWSConfig.from_yaml(str(config_path))
    is_valid, errors = _dry_run_errors(config_path)
    assert not is_valid
    # The model check names the key by its path (gh#2680).
    assert any(
        e.get("issue_code") == "pydantic_model"
        and e.get("legacy_code") == "C.PYDANTIC.EXTRA_FORBIDDEN"
        and "capacitance" in (e.get("schema_path") or "")
        for e in errors
    ), errors


def test_validate_pipeline_refuses_legacy_flat_stebbs_in_current_file(
    tmp_path: Path,
) -> None:
    """gh#1497, gh#2671: validate no longer folds old flat STEBBS switches.

    A current-labelled file with the flat switches is refused, as the loader
    refuses it; the switches are left as written for ``suews convert``.
    """
    from supy.cmd.validate_config import cli as validate_cli
    from supy.data_model.core.config import SUEWSConfig

    payload = _load_sample_dict()
    physics = payload["model"]["physics"]
    physics["stebbs"] = {"value": 0}
    physics["outer_cap_fraction"] = {"value": 0}
    physics["setpoint"] = {"value": 1}

    config_path = tmp_path / "legacy_stebbs.yml"
    _write_yaml(config_path, payload)
    with pytest.raises(ValueError, match="outer_cap_fraction"):
        SUEWSConfig.from_yaml(str(config_path))

    result = CliRunner().invoke(validate_cli, ["--forcing", "off", str(config_path)])

    assert result.exit_code == 1, result.output
    report = (tmp_path / "report_legacy_stebbs.txt").read_text(encoding="utf-8")
    assert "outer_cap_fraction" in report
def test_validate_full_pipeline_emits_json_envelope(tmp_path: Path) -> None:
    """The non-dry-run pipeline path must honour ``--format json`` and
    emit a canonical envelope on stdout (gh#1409 follow-up).

    Previously only ``--dry-run --format json`` produced JSON; the
    full pipeline branch wrote a report file and printed a status
    banner to console regardless of the format flag, so any consumer
    that expected JSON had to parse the report file or fall back to
    the dry-run path.
    """
    from supy.cmd.validate_config import cli as validate_cli

    # Reuse the paved-only YAML from the gh#1409 reproducer — bad
    # enough to fail Phase A so we exercise both the failure path and
    # the JSON emit.
    payload = _minimal_paved_only_config("2026.5.dev9")
    config_path = tmp_path / "full_pipeline.yml"
    _write_yaml(config_path, payload)

    runner = CliRunner()
    result = runner.invoke(
        validate_cli,
        [
            "--pipeline",
            "ABC",
            "--format",
            "json",
            str(config_path),
        ],
    )
    # Bad config → non-zero exit, but stdout must still parse as the
    # canonical envelope.
    assert result.exit_code != 0, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    assert set(envelope.keys()) == {"status", "data", "errors", "warnings", "meta"}

    data = envelope["data"]
    assert "validation_report" in data, (
        "full-pipeline JSON envelope must carry the structured ValidationReport"
    )
    assert data["validation_report"]["overall_status"] == "FAILED"
    assert "report_file" in data and "updated_yaml" in data
    # phases_run records which phases actually executed; for a Phase-A
    # failure the list contains just "A" because the pipeline bails
    # before B/C.
    assert isinstance(data["phases_run"], list)
    assert "A" in data["phases_run"]


@pytest.mark.parametrize("failed_phase", ["A", "B"])
@pytest.mark.parametrize("mode", ["public", "dev"])
def test_validate_abc_failed_phase_envelope(tmp_path, failed_phase, mode):
    """Real early rejections preserve their phase, diagnosis and consolidated sidecar."""
    from supy.cmd.suews_cli import cli

    _copy_sample_data(tmp_path)
    path = tmp_path / "sample_config.yml"
    payload = _load_sample_dict()
    if failed_phase == "A":
        payload["model"]["physics"].pop("net_radiation")
    else:
        _set_first_paved_sfr(payload, -0.1)
    _write_yaml(path, payload)
    result = CliRunner().invoke(cli, [
        "validate", str(path), "-p", "ABC", "--mode", mode, "--format", "json",
        "--stop-on-error",
    ])

    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    assert envelope["errors"]
    data = envelope["data"]
    assert data["phases_run"] == (["A"] if failed_phase == "A" else ["A", "B"])
    report = data["validation_report"]
    assert report["overall_status"] == "FAILED"
    assert report["phases"][-1]["status"] == "FAILED"
    assert json.loads(Path(data["report_file"]).with_suffix(".json").read_text(encoding="utf-8")) == report
    text = Path(data["report_file"]).read_text(encoding="utf-8")
    assert ("net_radiation" if failed_phase == "A" else "sfr") in text


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize("content", ["model: [unterminated\n", "model: null\n"])
def test_validate_abc_malformed_input_envelope(tmp_path, content, mode):
    """ABC retains the genuine startup or Phase A diagnosis for malformed inputs."""
    from supy.cmd.suews_cli import cli

    path = tmp_path / "malformed.yml"
    path.write_text(content, encoding="utf-8")
    result = CliRunner().invoke(cli, [
        "validate", str(path), "-p", "ABC", "--mode", mode, "--format", "json",
    ])

    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    if mode == "public" and "unterminated" in content:
        # The public feature gate already has a documented YAML-read envelope.
        assert envelope["errors"][0]["code"] == "yaml_read_failed"
        assert "Error reading YAML" in envelope["errors"][0]["message"]
        assert not (tmp_path / "updated_malformed.yml").exists()
        return
    data = envelope["data"]
    if "unterminated" in content:
        assert data["phases_run"] == ["A"]
        phase = data["validation_report"]["phases"][0]
        assert phase["status"] == "FAILED"
        assert phase["yaml_out"] is None
        text = Path(data["report_file"]).read_text(encoding="utf-8")
        assert "Validation stopped at: Completeness Check" in text
        assert all(issue["message"] in text for issue in phase["issues"])
        return
    # A null model is well-formed YAML: the command runs the library's
    # in-memory checks and rejects it at the model check with a typed error,
    # not a pipeline exception from the structural step.
    assert data["phases_run"] == ["A", "B", "C"]
    phases = data["validation_report"]["phases"]
    codes = [
        (issue["code"], issue.get("legacy_code"))
        for phase in phases
        for issue in phase["issues"]
    ]
    assert all(
        code != "A.PIPELINE.EXCEPTION" and legacy != "A.PIPELINE.EXCEPTION"
        for code, legacy in codes
    )
    phase = phases[-1]
    assert phase["status"] == "FAILED"
    assert phase["yaml_out"] is None
    assert any(
        issue["code"] == "pydantic_model"
        and issue.get("legacy_code") == "C.PYDANTIC.MODEL_TYPE"
        for issue in phase["issues"]
    )
    text = Path(data["report_file"]).read_text(encoding="utf-8")
    assert all(issue["message"] in text for issue in phase["issues"])


def test_validate_full_pipeline_experimental_restriction_emits_json_envelope(
    tmp_path: Path,
) -> None:
    """Early public-mode restrictions must still honour ``--format json``.

    The restriction check runs before PhaseReport objects exist, so it
    needs its own envelope path rather than printing Rich text.
    """
    from supy.cmd.validate_config import cli as validate_cli
    from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION

    payload = _minimal_paved_only_config(CURRENT_SCHEMA_VERSION)
    payload["model"]["physics"] = {"stebbs": {"value": 1}}
    config_path = tmp_path / "experimental.yml"
    _write_yaml(config_path, payload)

    runner = CliRunner()
    result = runner.invoke(
        validate_cli,
        [
            "--pipeline",
            "ABC",
            "--format",
            "json",
            "--stop-on-error",
            str(config_path),
        ],
    )

    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    assert envelope["errors"][0]["code"] == "experimental_features_restricted"
    # gh#1456: master toggle is now model.physics.stebbs.enabled; the
    # restriction message reflects the new nested surface.
    assert "STEBBS is enabled" in envelope["data"]["restrictions"][0]


def test_public_mode_restriction_honours_nested_stebbs_bool_strings(
    tmp_path: Path,
) -> None:
    from supy.cmd.validate_config import _experimental_features_restriction

    payload = {"model": {"physics": {"stebbs": {"enabled": {"value": "off"}}}}}
    config_path = tmp_path / "public-ok.yml"
    _write_yaml(config_path, payload)

    ok, restrictions, read_error = _experimental_features_restriction(
        str(config_path), "public"
    )

    assert ok is True
    assert restrictions == []
    assert read_error is None

    payload["model"]["physics"]["stebbs"]["enabled"]["value"] = "yes"
    _write_yaml(config_path, payload)
    ok, restrictions, read_error = _experimental_features_restriction(
        str(config_path), "public"
    )

    assert ok is False
    assert "STEBBS is enabled" in restrictions[0]
    assert read_error is None


@pytest.mark.parametrize(
    "physics",
    [
        {"stebbsmethod": {"value": 1}},
        {"stebbs_method": {"value": 1}},
        {"stebbs": {"enabled": {"value": False}}, "stebbsmethod": {"value": 1}},
        {"stebbsmethod": {"value": 0}, "stebbs_method": {"value": 1}},
    ],
    ids=["stebbsmethod", "stebbs_method", "beside_stebbs", "both_aliases"],
)
def test_public_mode_restriction_does_not_read_older_stebbs_master_spellings(
    tmp_path: Path,
    physics: dict,
) -> None:
    """gh#2671: older spellings of the master toggle are keys the model check
    refuses; the public gate neither reads them nor fails on them."""
    from supy.cmd.validate_config import _experimental_features_restriction

    config_path = tmp_path / "public-legacy.yml"
    _write_yaml(config_path, {"model": {"physics": physics}})

    ok, restrictions, read_error = _experimental_features_restriction(
        str(config_path), "public"
    )

    assert ok is True
    assert restrictions == []
    assert read_error is None


def test_public_mode_restriction_leaves_older_nested_stebbs_spelling_to_model_check(
    tmp_path: Path,
) -> None:
    """gh#2671: the public gate reads the block as written and does not fold
    ``outer_cap_fraction`` onto ``capacitance``; with STEBBS disabled nothing is
    restricted, and the model check refuses the older spelling instead."""
    from supy.cmd.validate_config import _experimental_features_restriction

    payload = {
        "model": {
            "physics": {
                "stebbs": {
                    "enabled": {"value": False},
                    "capacitance": {"value": 1},
                    "outer_cap_fraction": {"value": 2},
                }
            }
        }
    }
    config_path = tmp_path / "public-duplicate-nested.yml"
    _write_yaml(config_path, payload)

    ok, restrictions, read_error = _experimental_features_restriction(
        str(config_path), "public"
    )

    assert ok is True
    assert restrictions == []
    assert read_error is None


def test_emit_pipeline_result_warning_status_matches_inner_report(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """Warning-only phase reports should surface as a warning envelope."""
    from supy.cmd.validate_config import _emit_pipeline_result
    from supy.data_model.validation.pipeline.report_schema import (
        Issue,
        PhaseReport,
        SEVERITY_WARNING,
    )

    phase = PhaseReport(
        phase="A",
        issues=[
            Issue(
                phase="A",
                severity=SEVERITY_WARNING,
                code="A.TEST.WARNING",
                message="warning message",
                yaml_path="model.physics",
            )
        ],
    )

    exit_code = _emit_pipeline_result(
        phases=[phase],
        report_path=tmp_path / "report.txt",
        yaml_path=tmp_path / "updated.yml",
        out_format="json",
        command="suews validate --format json",
        started_at="2026-05-15T00:00:00Z",
    )

    assert exit_code == 0
    envelope = json.loads(capsys.readouterr().out)
    assert envelope["status"] == "warning"
    assert envelope["errors"] == []
    assert envelope["warnings"][0]["code"] == "A.TEST.WARNING"
    assert envelope["data"]["validation_report"]["overall_status"] == "WARNING"


@pytest.mark.parametrize("mode", ["public", "dev"])
@pytest.mark.parametrize(
    "pipeline, failed_phase",
    [
        ("A", "A"),
        ("B", "B"),
        ("C", "C"),
        ("AB", "A"),
        ("AB", "B"),
        ("AC", "A"),
        ("AC", "C"),
        ("BC", "B"),
        ("BC", "C"),
        ("ABC", "A"),
        ("ABC", "B"),
        ("ABC", "C"),
    ],
)
def test_final_text_report_matches_failed_structured_phase(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
    mode: str,
    pipeline: str,
    failed_phase: str,
) -> None:
    """Every pipeline selection derives its final header from PhaseReport."""
    from supy.cmd.validate_config import _emit_pipeline_result
    from supy.data_model.validation.pipeline.report_schema import (
        Issue,
        PhaseReport,
        SEVERITY_ERROR,
    )
    from supy.data_model.validation.pipeline.report_writer import (
        VALIDATION_PHASE_NAMES,
    )

    phases = []
    for phase in pipeline:
        issues = []
        if phase == failed_phase:
            issues.append(
                Issue(
                    phase=phase,
                    severity=SEVERITY_ERROR,
                    code=f"{phase}.TEST.ERROR",
                    message="blocking error",
                )
            )
        phases.append(PhaseReport(phase=phase, issues=issues))
        if issues:
            break

    report_path = tmp_path / f"report_{pipeline}_{failed_phase}_{mode}.txt"
    report_path.write_text(
        "# SUEWS Validation Report\n"
        "# ==================================================\n"
        f"# Mode: {'Public' if mode == 'public' else 'Developer'}\n"
        "# ==================================================\n\n"
        "## ACTION NEEDED\n"
        "- Fix the blocking error.\n",
        encoding="utf-8",
    )

    exit_code = _emit_pipeline_result(
        phases=phases,
        report_path=report_path,
        yaml_path=tmp_path / "updated.yml",
        out_format="table",
        command=f"suews validate --pipeline {pipeline}",
        started_at="2026-08-19T00:00:00Z",
    )
    capsys.readouterr()

    assert exit_code == 1
    text = report_path.read_text(encoding="utf-8")
    expected_name = VALIDATION_PHASE_NAMES[failed_phase]
    assert f"# Validation stopped at: {expected_name}" in text
    assert text.count("# Validation stopped at:") == 1
    assert f"# Mode: {'Public' if mode == 'public' else 'Developer'}" in text

    payload = json.loads(
        report_path.with_suffix(".json").read_text(encoding="utf-8")
    )
    failed_entries = [
        phase for phase in payload["phases"] if phase["status"] == "FAILED"
    ]
    assert [phase["phase"] for phase in failed_entries] == [failed_phase]
    assert expected_name == VALIDATION_PHASE_NAMES[failed_entries[0]["phase"]]


@pytest.mark.parametrize("pipeline", ["A", "B", "C", "AB", "AC", "BC", "ABC"])
@pytest.mark.parametrize("outcome", ["success", "warning"])
def test_completed_pipeline_reports_omit_stopping_phase(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
    pipeline: str,
    outcome: str,
) -> None:
    """Successful and warning-only single/combined reports do not say stopped."""
    from supy.cmd.validate_config import _emit_pipeline_result
    from supy.data_model.validation.pipeline.report_schema import (
        Issue,
        PhaseReport,
        SEVERITY_WARNING,
    )

    phases = [PhaseReport(phase=phase, issues=[]) for phase in pipeline]
    if outcome == "warning":
        phase = phases[-1].phase
        phases[-1].issues.append(
            Issue(
                phase=phase,
                severity=SEVERITY_WARNING,
                code=f"{phase}.TEST.WARNING",
                message="review this",
            )
        )

    report_path = tmp_path / f"report_{pipeline}_{outcome}.txt"
    report_path.write_text(
        "# SUEWS Validation Report\n"
        "# ==================================================\n"
        "# Mode: Public\n"
        "# ==================================================\n\n"
        "## INFO\n"
        "- Validation completed.\n",
        encoding="utf-8",
    )

    exit_code = _emit_pipeline_result(
        phases=phases,
        report_path=report_path,
        yaml_path=tmp_path / "updated.yml",
        out_format="table",
        command=f"suews validate --pipeline {pipeline}",
        started_at="2026-08-19T00:00:00Z",
    )
    capsys.readouterr()

    assert exit_code == 0
    assert "Validation stopped at:" not in report_path.read_text(encoding="utf-8")
    payload = json.loads(
        report_path.with_suffix(".json").read_text(encoding="utf-8")
    )
    assert payload["overall_status"] == (
        "WARNING" if outcome == "warning" else "PASSED"
    )


def test_pre_pipeline_input_error_does_not_claim_stopping_phase(tmp_path: Path) -> None:
    """A Click input-path failure occurs before any A/B/C result exists."""
    from supy.cmd.validate_config import cli as validate_cli

    result = CliRunner().invoke(validate_cli, [str(tmp_path / "missing.yml")])

    assert result.exit_code == 2
    assert "Validation stopped at:" not in result.output


def test_validate_passes_when_critical_physics_present(tmp_path: Path) -> None:
    """The bundled sample config declares every critical physics key, so
    the structural-presence check must not fire.

    Guards against over-eager flagging that would break the happy path.
    """
    with _sample_yaml_path() as sample:
        if not sample.exists():
            pytest.skip(f"Sample config not available at {sample}")
        is_valid, errors = _dry_run_errors(sample)

    physics_findings = [
        err
        for err in errors
        if (err.get("schema_path") or "").startswith("model.physics.")
    ]
    assert is_valid, f"sample config should be valid; got errors: {errors}"
    assert physics_findings == [], (
        "sample config should not trigger physics structural-presence findings"
    )


def test_validate_sidecar_includes_non_error_info_messages(tmp_path: Path) -> None:
    """gh#1467: the consolidated CLI JSON sidecar carries non-error issues.

    Dropping the genuinely optional ``emission_factor_co2_fuel`` (inactive under
    the sample config's non-biogenic emissions method) makes the run succeed
    (exit 0) while Phase A records a non-error ``A.MISSING_PARAM`` warning.
    That informational message must appear in the JSON sidecar, not only in the
    text report. Anchored on this deterministic signal (the sample config's
    Phase B issues are environment-dependent; gh#2087 stopped Phase A from
    null-filling defaulted non-optional fields such as ``h_std``).
    """
    from supy.cmd.validate_config import cli as validate_cli

    with _sample_yaml_path() as sample:
        data = _load_yaml(sample.read_text(encoding="utf-8"))
    data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"].pop(
        "emission_factor_co2_fuel"
    )

    config_path = tmp_path / "myconfig.yml"
    _write_yaml(config_path, data)

    runner = CliRunner()
    result = runner.invoke(validate_cli, ["--forcing", "off", str(config_path)])
    assert result.exit_code == 0, result.output

    sidecar = tmp_path / "report_myconfig.json"
    assert sidecar.exists(), "sidecar JSON not written"
    payload = json.loads(sidecar.read_text(encoding="utf-8"))

    # Consolidated sidecar is a multi-phase ValidationReport (gh#1467),
    # not a single Phase-C PhaseReport.
    assert "overall_status" in payload, payload.keys()
    assert isinstance(payload.get("phases"), list)
    assert {p["phase"] for p in payload["phases"]} >= {"A", "B", "C"}

    all_issues = [i for p in payload["phases"] for i in p["issues"]]
    assert any(
        i["code"] == "schema_completeness"
        and i.get("legacy_code") == "A.MISSING_PARAM"
        and "emission_factor_co2_fuel" in (i.get("yaml_path") or "")
        and i["severity"] != "ERROR"
        for i in all_issues
    ), f"emission_factor_co2_fuel informational issue missing from sidecar: {all_issues}"

    # gh#1467: the consolidated sidecar must not publish paths to files that
    # no longer exist. In a multi-phase run the intermediate temp reports and
    # updated*_ YAMLs are merged/deleted, so every path the sidecar advertises
    # must resolve, and report paths point at the surviving consolidated pair.
    assert "temp_report" not in sidecar.read_text(encoding="utf-8")
    for p in payload["phases"]:
        assert Path(p["text_report_path"]).name == "report_myconfig.txt"
        assert Path(p["json_report_path"]).name == "report_myconfig.json"
        for key in ("text_report_path", "json_report_path", "yaml_in", "yaml_out"):
            val = p.get(key)
            assert val is None or Path(val).exists(), (
                f"sidecar phase {p['phase']} {key}={val} does not exist"
            )


def test_validate_sidecar_is_validation_report_for_clean_config(tmp_path: Path) -> None:
    """The consolidated CLI sidecar is a multi-phase ValidationReport even
    for the bundled sample config (which already carries Phase B notes)."""
    from supy.cmd.validate_config import cli as validate_cli

    with _sample_yaml_path() as sample:
        config_path = tmp_path / "clean.yml"
        config_path.write_text(sample.read_text(encoding="utf-8"), encoding="utf-8")

    runner = CliRunner()
    result = runner.invoke(validate_cli, ["--forcing", "off", str(config_path)])
    assert result.exit_code == 0, result.output

    payload = json.loads((tmp_path / "report_clean.json").read_text(encoding="utf-8"))
    assert payload["overall_status"] in {"PASSED", "WARNING"}
    assert {p["phase"] for p in payload["phases"]} >= {"A", "B", "C"}
    # Each phase entry preserves the PhaseReport shape.
    for phase_entry in payload["phases"]:
        assert {"phase", "status", "issues"} <= set(phase_entry)


def test_validate_sidecar_keeps_info_alongside_errors(tmp_path: Path) -> None:
    """A failing config keeps Phase A informational issues beside Phase C
    errors in the same consolidated sidecar."""
    from supy.cmd.validate_config import cli as validate_cli

    with _sample_yaml_path() as sample:
        data = _load_yaml(sample.read_text(encoding="utf-8"))
    data["sites"][0]["properties"]["anthropogenic_emissions"]["co2"].pop(
        "emission_factor_co2_fuel"
    )  # -> A.MISSING_PARAM (info)
    data["sites"][0]["properties"]["bogus_extra_param"] = 42  # -> C.PYDANTIC error

    config_path = tmp_path / "bad.yml"
    _write_yaml(config_path, data)

    runner = CliRunner()
    result = runner.invoke(validate_cli, ["--forcing", "off", str(config_path)])
    assert result.exit_code != 0, result.output

    payload = json.loads((tmp_path / "report_bad.json").read_text(encoding="utf-8"))
    assert payload["overall_status"] == "FAILED"
    all_issues = [i for p in payload["phases"] for i in p["issues"]]
    assert any(
        i["code"] == "pydantic_model"
        and (i.get("legacy_code") or "").startswith("C.PYDANTIC")
        for i in all_issues
    ), all_issues
    assert any(
        i["code"] == "schema_completeness" and i.get("legacy_code") == "A.MISSING_PARAM"
        for i in all_issues
    ), all_issues


def test_emit_pipeline_result_writes_consolidated_sidecar(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """gh#1467: `_emit_pipeline_result` writes the consolidated
    ValidationReport sidecar beside the report, in both output modes."""
    from supy.cmd.validate_config import _emit_pipeline_result
    from supy.data_model.validation.pipeline.report_schema import (
        Issue,
        PhaseReport,
        SEVERITY_INFO,
        SEVERITY_ERROR,
    )

    phases = [
        PhaseReport(
            phase="A",
            issues=[Issue(phase="A", severity=SEVERITY_INFO, code="A.INFO.NOTE",
                          message="informational note", yaml_path="model.physics")],
        ),
        PhaseReport(
            phase="C",
            issues=[Issue(phase="C", severity=SEVERITY_ERROR, code="C.PYDANTIC.X",
                          message="bad value", yaml_path="sites.1.properties.lat")],
        ),
    ]
    report_path = tmp_path / "report_x.txt"

    exit_code = _emit_pipeline_result(
        phases=phases,
        report_path=report_path,
        yaml_path=tmp_path / "updated_x.yml",
        out_format="table",
        command="suews validate",
        started_at="2026-05-30T00:00:00Z",
    )
    assert exit_code == 1  # has an ERROR

    sidecar = tmp_path / "report_x.json"
    assert sidecar.exists()
    payload = json.loads(sidecar.read_text(encoding="utf-8"))
    assert payload["overall_status"] == "FAILED"
    assert {p["phase"] for p in payload["phases"]} == {"A", "C"}
    info_codes = [i["code"] for p in payload["phases"] for i in p["issues"]]
    assert "A.INFO.NOTE" in info_codes  # non-error info survived
    assert "C.PYDANTIC.X" in info_codes
    capsys.readouterr()  # drain captured table output


def test_emit_pipeline_result_clears_missing_phase_yaml_paths(
    tmp_path: Path,
    capsys: pytest.CaptureFixture[str],
) -> None:
    """gh#1467: a failed phase's missing yaml_out is cleared, not repointed to
    another phase's surviving file (and intermediate paths never dangle)."""
    from supy.cmd.validate_config import _emit_pipeline_result
    from supy.data_model.validation.pipeline.report_schema import (
        Issue,
        PhaseReport,
        SEVERITY_ERROR,
    )

    existing_yaml = tmp_path / "updated_x.yml"
    existing_yaml.write_text("name: x\n", encoding="utf-8")
    report_path = tmp_path / "report_x.txt"

    phases = [
        # Successful Phase A whose intermediate output was deleted on consolidation.
        PhaseReport(
            phase="A",
            issues=[],
            yaml_in=str(tmp_path / "missing_in.yml"),
            yaml_out=str(tmp_path / "updatedA_x.yml"),
        ),
        # Failed Phase B that never produced an output YAML.
        PhaseReport(
            phase="B",
            issues=[Issue(phase="B", severity=SEVERITY_ERROR, code="B.X", message="boom")],
            yaml_out=str(tmp_path / "updatedB_x.yml"),
        ),
    ]

    _emit_pipeline_result(
        phases=phases,
        report_path=report_path,
        yaml_path=existing_yaml,
        out_format="table",
        command="suews validate",
        started_at="2026-05-31T00:00:00Z",
    )
    capsys.readouterr()

    payload = json.loads((tmp_path / "report_x.json").read_text(encoding="utf-8"))
    by_phase = {p["phase"]: p for p in payload["phases"]}
    # Vanished intermediate/failed YAML paths are cleared, not repointed.
    assert by_phase["A"]["yaml_in"] is None
    assert by_phase["A"]["yaml_out"] is None
    assert by_phase["B"]["yaml_out"] is None
    # No phase falsely claims the surviving final YAML as its own output.
    assert all(p["yaml_out"] != str(existing_yaml) for p in payload["phases"])


# ---------------------------------------------------------------------------
# Runtime forcing: explicit null forcing.file (gh#1722)
# ---------------------------------------------------------------------------

_SAMPLE_FORCING_ENTRY = "      file:\n        value: Kc_2012_data_60.txt\n"


def _forcing_issues(tmp_path: Path) -> list:
    payload = json.loads(
        (tmp_path / "report_sample_config.json").read_text(encoding="utf-8")
    )
    return [
        issue
        for phase in payload["phases"]
        for issue in phase["issues"]
        if issue["category"] == "FORCING"
    ]


@pytest.mark.parametrize(
    ("replacement", "exit_code", "expected"),
    [
        ("      file: null\n", 0, [("forcing_data", "WARNING")]),
        ("", 1, [("forcing_data", "ERROR")]),
    ],
    ids=["explicit-null", "absent-key"],
)
def test_validate_forcing_file_null_is_a_warning(
    tmp_path: Path, replacement: str, exit_code: int, expected: list
) -> None:
    """``forcing.file: null`` validates with a warning; an absent key fails."""
    from supy.cmd.validate_config import cli as validate_cli

    config_path = _copy_sample_data(tmp_path)
    original = config_path.read_text(encoding="utf-8")
    assert original.count(_SAMPLE_FORCING_ENTRY) == 1, "fixture forcing entry moved"
    config_path.write_text(
        original.replace(_SAMPLE_FORCING_ENTRY, replacement), encoding="utf-8"
    )

    result = CliRunner().invoke(validate_cli, [str(config_path)])

    assert result.exit_code == exit_code, result.output
    found = [(i["code"], i["severity"]) for i in _forcing_issues(tmp_path)]
    assert found == expected, found


# ---------------------------------------------------------------------------
# model.control.start_time / end_time: timestamps and forcing coverage
# ---------------------------------------------------------------------------


def _validate_sample_with_bounds(
    tmp_path: Path, start_time: str | None, end_time: str | None
) -> Dict[str, Any]:
    """Run the full pipeline on the sample with new bounds; return the report."""
    from supy.cmd.validate_config import cli as validate_cli

    config_path = _copy_sample_data(tmp_path)
    payload = _load_yaml(config_path.read_text(encoding="utf-8"))
    payload["model"]["control"]["start_time"] = start_time
    payload["model"]["control"]["end_time"] = end_time
    _write_yaml(config_path, payload)

    result = CliRunner().invoke(
        validate_cli, ["--pipeline", "ABC", "--format", "json", str(config_path)]
    )
    envelope = json.loads(result.stdout)
    return envelope["data"]["validation_report"]


def _issue_messages(report: Dict[str, Any]) -> list:
    return [issue["message"] for phase in report["phases"] for issue in phase["issues"]]


def test_validate_accepts_timestamp_bounds(tmp_path: Path) -> None:
    """A ``start_time`` with a time component passes Phase B (gh#1852).

    The run accepts timestamp bounds, but Phase B parsed ``start_time`` with
    ``strptime("%Y-%m-%d")`` and failed with "unconverted data remains".
    """
    report = _validate_sample_with_bounds(
        tmp_path, "2012-01-01 01:00", "2012-12-31 23:00"
    )
    messages = _issue_messages(report)
    assert report["overall_status"] != "FAILED", messages
    assert not any("unconverted data" in message for message in messages)


def test_validate_reports_forcing_not_covering_period(tmp_path: Path) -> None:
    """``suews validate`` rejects a period the sample forcing does not cover.

    The sample forcing ends at 2013-01-01 00:00, so an ``end_time`` of
    2013-01-05 (which runs to the row stamped 2013-01-06 00:00) needs rows
    the file does not have; ``run()`` would raise.
    """
    report = _validate_sample_with_bounds(tmp_path, "2012-01-01", "2013-01-05")
    messages = _issue_messages(report)
    assert report["overall_status"] == "FAILED"
    assert any(
        "does not cover model.control.start_time/end_time" in message
        and "2013-01-06 00:00:00" in message
        for message in messages
    ), messages


def test_validate_sample_period_is_covered(tmp_path: Path) -> None:
    """The sample's date-only bounds are covered by its own forcing."""
    report = _validate_sample_with_bounds(tmp_path, "2012-01-01", "2012-12-31")
    messages = _issue_messages(report)
    assert not any("does not cover" in message for message in messages), messages


def test_validate_accepts_null_bounds_from_forcing(tmp_path: Path) -> None:
    """Null ``start_time``/``end_time`` pass the full pipeline.

    ``ModelControl`` documents both as optional (the run covers the forcing),
    but Phase B used to fail its initialisation on them. The bounds now come
    from the forcing file, so no season-dependent skip is reported either.
    """
    report = _validate_sample_with_bounds(tmp_path, None, None)
    messages = _issue_messages(report)
    assert report["overall_status"] != "FAILED", messages
    assert not any("Phase B initialization failed" in m for m in messages), messages
    assert not any("season-dependent checks" in m for m in messages), messages


def test_validate_updated_yaml_keeps_constant_kdown_fraction(tmp_path: Path) -> None:
    """The updated YAML keeps ``kdown_split_method.constant.sw_dn_direct_frac``.

    Phase B writes its flattened working copy as the updated YAML; the
    flattening used to drop the fraction, so the sample's 0.45 silently
    became the 0.5 default on the next run.
    """
    from supy.cmd.validate_config import cli as validate_cli
    from supy.data_model.core import SUEWSConfig
    from supy.data_model.core.model import KdownSplitMethod

    config_path = _copy_sample_data(tmp_path)
    payload = _load_yaml(config_path.read_text(encoding="utf-8"))
    split = payload["model"]["physics"]["kdown_split_method"]
    assert split["constant"]["sw_dn_direct_frac"] == pytest.approx(0.45)

    result = CliRunner().invoke(
        validate_cli, ["--pipeline", "ABC", "--forcing", "off", str(config_path)]
    )
    assert result.exit_code == 0, result.output

    reloaded = SUEWSConfig.from_yaml(str(tmp_path / "updated_sample_config.yml"))
    physics = reloaded.model.physics
    method = getattr(physics.kdown_split_method, "value", physics.kdown_split_method)
    assert method == KdownSplitMethod.CONSTANT
    fraction = getattr(physics.sw_dn_direct_frac, "value", physics.sw_dn_direct_frac)
    assert fraction == pytest.approx(0.45)


def test_default_export_survives_disabled_stebbs_science_fixes(tmp_path):
    """The default export keeps the internal occupancy fields loadable."""
    from supy.cmd.validate_config import cli as validate_cli
    from supy.data_model.core import SUEWSConfig

    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = False
    config = SUEWSConfig.from_dict(data)
    path = tmp_path / "export.yml"
    config.to_yaml(str(path))

    result = CliRunner().invoke(validate_cli, [
        str(path), "--pipeline", "BC", "--science-fixes", "apply",
        "--forcing", "off", "--mode", "dev",
    ])

    assert result.exit_code == 0, result.output
    reloaded = SUEWSConfig.from_yaml(str(tmp_path / "updated_export.yml"))
    archetype = reloaded.model_dump(mode="json")["sites"][0]["properties"][
        "building_archetype"
    ]
    for name in ("hhs0", "age_0_4", "age_5_11", "age_12_18", "age_19_64", "age_65plus"):
        assert archetype[name] == 0.0


# Fields whose model rejects ``{value: null}`` (gh#2001). Omitting one gives
# its default, so the default pipeline must accept the omission and must not
# write a null placeholder for it into the updated YAML.
_NULL_REJECTING_OMISSIONS = [
    (("properties", "land_cover", "water"), "flowchange"),
    (("initial_states", "evetr"), "sdd_id"),
    (("initial_states",), "snowalb"),
]


@pytest.mark.parametrize(("path", "key"), _NULL_REJECTING_OMISSIONS)
def test_validate_accepts_omitted_null_rejecting_field(
    tmp_path: Path, path: tuple, key: str
) -> None:
    """Omitting a null-rejecting field passes ``suews validate`` (gh#2001)."""
    from supy.cmd.validate_config import cli as validate_cli
    from supy.data_model.core import SUEWSConfig

    data = _load_sample_dict()
    block = data["sites"][0]
    for part in path:
        block = block[part]
    del block[key]
    config_path = tmp_path / "myconfig.yml"
    _write_yaml(config_path, data)

    result = CliRunner().invoke(validate_cli, ["--forcing", "off", str(config_path)])
    assert result.exit_code == 0, result.output

    updated = tmp_path / "updated_myconfig.yml"
    assert updated.exists(), result.output
    text = updated.read_text(encoding="utf-8")
    SUEWSConfig.from_yaml(str(updated))
    reloaded = _load_yaml(text)["sites"][0]
    for part in path:
        reloaded = reloaded[part]
    assert key not in reloaded, reloaded


def test_missing_block_gets_no_null_for_null_rejecting_field() -> None:
    """A block Phase A fills in skips the null-rejecting fields (gh#2001, gh#2087)."""
    from supy.data_model.validation.pipeline.structure_checks import (
        create_clean_missing_param_annotation,
    )

    lines = create_clean_missing_param_annotation(
        "evetr",
        {"alb_id": {"value": 0.1}, "state": {"value": 0.0}, "sdd_id": {"value": 0}},
    )
    assert lines[:2] == ["evetr:", "  alb_id:"], lines
    assert not any("sdd_id" in line for line in lines), lines
    assert not any("state" in line for line in lines), lines


def test_default_export_survives_annual_mean_science_fix(tmp_path, monkeypatch):
    """A default export carries no stale ``deep_soil_temperature`` (gh#2001).

    With STEBBS enabled, ``--science-fixes apply`` rewrites
    ``temperature_air_annual_mean``; the computed deep soil temperature must
    follow it instead of surviving in the exported YAML as an input.
    """
    from supy.cmd.validate_config import cli as validate_cli
    from supy.data_model.core import SUEWSConfig
    from supy.data_model.validation.pipeline import science_checks as phase_b

    data = _load_sample_dict()
    data["model"]["physics"]["stebbs"]["enabled"] = True
    data["sites"][0]["properties"]["stebbs"]["temperature_air_annual_mean"] = {
        "value": 5.0
    }
    monkeypatch.setattr(
        phase_b, "get_mean_annual_air_temperature", lambda lat, lng: 13.0
    )
    path = tmp_path / "export.yml"
    SUEWSConfig.from_dict(data).to_yaml(str(path))

    result = CliRunner().invoke(validate_cli, [
        str(path), "--pipeline", "BC", "--science-fixes", "apply",
        "--forcing", "off", "--mode", "dev",
    ])

    assert result.exit_code == 0, result.output
    reloaded = SUEWSConfig.from_yaml(str(tmp_path / "updated_export.yml"))
    stebbs = reloaded.sites[0].properties.stebbs
    assert stebbs.deep_soil_temperature == 13.0


def test_snowalb_drop_survives_revalidation(tmp_path: Path) -> None:
    """An ``apply`` run that drops ``snowalb`` validates again (gh#2001).

    A summer start makes Phase B remove ``snowalb``; validating that output
    a second time must not put a null placeholder back.
    """
    from supy.cmd.validate_config import cli as validate_cli

    data = _load_sample_dict()
    data["model"]["control"]["start_time"] = "2012-07-01"
    data["model"]["control"]["end_time"] = "2012-07-31"
    config_path = tmp_path / "myconfig.yml"
    _write_yaml(config_path, data)

    runner = CliRunner()
    first = runner.invoke(validate_cli, [
        str(config_path), "--science-fixes", "apply", "--forcing", "off",
    ])
    assert first.exit_code == 0, first.output
    updated = _load_yaml(
        (tmp_path / "updated_myconfig.yml").read_text(encoding="utf-8")
    )
    assert "snowalb" not in updated["sites"][0]["initial_states"]

    again = tmp_path / "again.yml"
    _write_yaml(again, updated)
    second = runner.invoke(validate_cli, [str(again), "--forcing", "off"])
    assert second.exit_code == 0, second.output


def _unwrap_refvalues(node: Any) -> Any:
    """Rewrite every ``{value: x, ref: ...}`` leaf as the bare ``x``."""
    if isinstance(node, dict):
        if "value" in node and set(node) <= {"value", "ref"}:
            return _unwrap_refvalues(node["value"])
        if node and set(node) == {"ref"}:
            return None
        return {key: _unwrap_refvalues(value) for key, value in node.items()}
    if isinstance(node, list):
        return [_unwrap_refvalues(item) for item in node]
    return node


def test_abc_all_bare_scalar_multi_site_config_passes(tmp_path: Path) -> None:
    """A fully bare-scalar, two-site config runs A, B and C without crashes (gh#2297).

    Every RefValue leaf of the sample is written bare and the site is
    duplicated, so each phase reads bare values on more than one site. No
    rule may crash (``VALIDATOR.RULE_FAILED``) and Phase C must not fall
    back to an unclassified pipeline failure.
    """
    from supy.cmd.validate_config import cli as validate_cli

    path = _copy_sample_data(tmp_path)
    data = _unwrap_refvalues(_load_yaml(path.read_text(encoding="utf-8")))
    second = copy.deepcopy(data["sites"][0])
    second["gridiv"] = 2
    second["name"] = f"{second.get('name') or 'site'}_copy"
    data["sites"].append(second)
    _write_yaml(path, data)

    result = CliRunner().invoke(
        validate_cli, [str(path), "-p", "ABC", "--format", "json"]
    )

    envelope = json.loads(result.stdout)
    report = envelope["data"]["validation_report"]
    issues = [
        issue for phase in report["phases"] for issue in phase["issues"]
    ]
    assert not [
        issue
        for issue in issues
        if str(issue.get("legacy_code", issue["code"])).startswith("VALIDATOR.RULE_FAILED")
    ]
    assert all(
        issue["code"] != "C.PIPELINE.UNKNOWN"
        and issue.get("legacy_code") != "C.PIPELINE.UNKNOWN"
        for issue in issues
    )
    assert result.exit_code == 0, result.output
    assert envelope["errors"] == []
    assert envelope["data"]["phases_run"] == ["A", "B", "C"]
    updated = _load_yaml(
        (tmp_path / "updated_sample_config.yml").read_text(encoding="utf-8")
    )
    assert [site["gridiv"] for site in updated["sites"]] == [1, 2]


def test_abc_reports_a_crashing_phase_b_rule(tmp_path: Path, monkeypatch) -> None:
    """A Phase B rule that raises is reported as one error naming it, and B fails."""
    from supy.cmd.validate_config import cli as validate_cli
    from supy.data_model.validation.catalogue import RulesRegistry

    def _boom(context):
        raise RuntimeError("rule exploded")

    monkeypatch.setitem(RulesRegistry.rules, "boom", _boom)
    path = _copy_sample_data(tmp_path)

    result = CliRunner().invoke(
        validate_cli, [str(path), "-p", "ABC", "--format", "json"]
    )

    assert result.exit_code != 0, result.output
    envelope = json.loads(result.stdout)
    phase_b = next(
        phase
        for phase in envelope["data"]["validation_report"]["phases"]
        if phase["phase"] == "B"
    )
    assert phase_b["status"] == "FAILED"
    crashed = [
        issue for issue in phase_b["issues"]
        if issue["code"] == "boom"
        and issue.get("legacy_code") == "VALIDATOR.RULE_FAILED.BOOM"
    ]
    assert len(crashed) == 1
    assert "rule exploded" in crashed[0]["message"]
    # The registered rules still ran alongside the faulty one.
    assert any(issue["code"] == "land_cover" for issue in phase_b["issues"])


def test_dry_run_forcing_on_format_json_emits_pure_json_stdout(
    tmp_path: Path,
) -> None:
    """In-process ``suews validate --dry-run --forcing on --format json`` keeps stdout pure JSON."""
    from supy.cmd.suews_cli import (  # ruff: ignore[import-outside-top-level]
        cli as suews_cli,
    )

    class _DynamicStdoutHandler(logging.StreamHandler):
        """StreamHandler writing to current ``sys.stdout`` so CliRunner captures leaks."""

        def emit(self, record: logging.LogRecord) -> None:
            sys.stdout.write(self.format(record) + "\n")

    runner = _make_cli_runner()
    logger = logging.getLogger("SuPy")
    probe_handler = _DynamicStdoutHandler()
    orig_handlers = list(logger.handlers)
    prev_level = logger.level
    try:
        logger.handlers = [probe_handler]
        logger.setLevel(logging.INFO)

        valid_dir = tmp_path / "valid_case"
        valid_dir.mkdir()
        valid_path = _copy_sample_data(valid_dir)
        valid_res = runner.invoke(
            suews_cli,
            [
                "validate",
                "--dry-run",
                "--forcing",
                "on",
                "--format",
                "json",
                str(valid_path),
            ],
        )
        assert valid_res.exit_code == 0, valid_res.stdout + valid_res.stderr
        assert valid_res.stdout.lstrip().startswith("{"), valid_res.stdout[:200]
        valid_env = json.loads(valid_res.stdout)
        _assert_sample_geometry_warning_only(valid_env)
        assert valid_env["data"]["is_valid"] is True
        assert valid_env["data"]["verdict"] == _expected_forcing_on_verdict()

        missing_dir = tmp_path / "missing_forcing_case"
        missing_dir.mkdir()
        missing_path = _copy_sample_data(missing_dir)
        (missing_dir / "Kc_2012_data_60.txt").unlink()
        missing_res = runner.invoke(
            suews_cli,
            [
                "validate",
                "--dry-run",
                "--forcing",
                "on",
                "--format",
                "json",
                str(missing_path),
            ],
        )
        assert missing_res.exit_code == 1, missing_res.stdout + missing_res.stderr
        assert missing_res.stdout.lstrip().startswith("{"), missing_res.stdout[:200]
        missing_env = json.loads(missing_res.stdout)
        assert missing_env["status"] == "error"
        assert missing_env["data"]["is_valid"] is False
        assert missing_env["data"]["verdict"] == "cannot_run"
    finally:
        logger.handlers = orig_handlers
        logger.setLevel(prev_level)


def test_schema_info_recommended_dry_run_command_succeeds(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """The CI/CD dry-run command printed by ``suews schema info`` runs cleanly verbatim."""
    from supy.cmd.suews_cli import (  # ruff: ignore[import-outside-top-level]
        cli as suews_cli,
    )

    runner = _make_cli_runner()
    info_res = runner.invoke(suews_cli, ["schema", "info"])
    assert info_res.exit_code == 0, info_res.output

    match = re.search(r"Use with CI/CD:\s*(suews\s+.+)", info_res.stdout)
    assert match is not None, info_res.stdout
    recommended_cmd = match.group(1).strip()
    assert "*.yml" not in recommended_cmd, recommended_cmd

    tokens = shlex.split(recommended_cmd)
    assert tokens[0] == "suews"

    # Populate tmp_path with config.yml alongside sample_config.yml, then run
    # the exact recommended subcommand tokens verbatim.
    sample_path = _copy_sample_data(tmp_path)
    config_path = tmp_path / "config.yml"
    config_path.write_text(sample_path.read_text(encoding="utf-8"), encoding="utf-8")

    monkeypatch.chdir(tmp_path)
    run_res = runner.invoke(suews_cli, tokens[1:])

    assert run_res.exit_code == 0, run_res.stdout + run_res.stderr
    envelope = json.loads(run_res.stdout)
    _assert_sample_geometry_warning_only(envelope)
    assert envelope["data"]["is_valid"] is True


class _DuplicateKeyLoader(yaml.SafeLoader):
    """Safe loader that rejects a mapping with a repeated key."""


def _construct_unique_mapping(loader, node, deep=False):
    keys = [loader.construct_object(k, deep=deep) for k, _ in node.value]
    repeated = {k for k in keys if keys.count(k) > 1}
    if repeated:
        raise AssertionError(f"repeated keys {sorted(repeated)} at {node.start_mark}")
    return loader.construct_mapping(node, deep=deep)


_DuplicateKeyLoader.add_constructor(
    yaml.resolver.BaseResolver.DEFAULT_MAPPING_TAG, _construct_unique_mapping
)


@pytest.mark.parametrize(
    "current_key",
    ["net_radiation", '"net_radiation"', '"net\\u005fradiation"'],
    ids=["plain", "quoted", "escaped"],
)
def test_rejected_run_keeps_both_spellings_in_updated_yaml(
    tmp_path: Path, current_key: str
) -> None:
    """Old and new spelling with a missing forcing file: no duplicate key is written.

    The forcing error rejects the run before the later checks replace the
    document, so the published YAML is the structural check's annotated copy;
    it must keep the user's two values rather than rename one into the other.
    """
    from supy.cmd.validate_config import cli as validate_cli

    data = _load_sample_dict()
    physics = data["model"]["physics"]
    current = physics["net_radiation"]
    legacy = {"value": 1}
    physics["netradiationmethod"] = legacy
    data["model"]["control"]["forcing"]["file"]["value"] = "missing_forcing.txt"
    cfg = tmp_path / "both.yml"
    text = yaml.safe_dump(data, sort_keys=False)
    assert text.count("    net_radiation:\n") == 1
    text = text.replace("    net_radiation:\n", f"    {current_key}:\n")
    cfg.write_text(text, encoding="utf-8")

    result = CliRunner().invoke(validate_cli, ["--format", "json", str(cfg)])

    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    updated = tmp_path / "updated_both.yml"
    assert updated.is_file()
    text = updated.read_text(encoding="utf-8")
    published = yaml.load(text, Loader=_DuplicateKeyLoader)
    published_physics = published["model"]["physics"]
    assert published_physics["net_radiation"] == current
    assert published_physics["netradiationmethod"] == legacy
    assert 'changed into "net_radiation"' not in text


def _write_sample_with_missing_forcing(tmp_path: Path, name: str, edit) -> Path:
    """Write the sample with a missing forcing file after a text edit."""
    data = _load_sample_dict()
    data["model"]["control"]["forcing"]["file"]["value"] = "missing_forcing.txt"
    text = yaml.safe_dump(data, sort_keys=False)
    cfg = tmp_path / name
    cfg.write_text(edit(text), encoding="utf-8")
    return cfg


def test_rejected_run_keeps_a_merged_in_legacy_key_in_updated_yaml(
    tmp_path: Path,
) -> None:
    """A legacy key merged in with ``<<`` beside the current key is not renamed.

    Renaming the merge source would let the explicit current key override
    it, so the published YAML would lose the legacy value whose conflict
    the checks reported.
    """
    from supy.cmd.validate_config import cli as validate_cli

    def add_merged_legacy(text: str) -> str:
        assert text.count("\n  physics:\n") == 1
        return text.replace(
            "\n  physics:\n",
            "\n  physics:\n    <<: &legacy\n      netradiationmethod:\n        value: 1\n",
        )

    cfg = _write_sample_with_missing_forcing(tmp_path, "merged.yml", add_merged_legacy)
    current = yaml.safe_load(cfg.read_text(encoding="utf-8"))["model"]["physics"][
        "net_radiation"
    ]

    result = CliRunner().invoke(validate_cli, ["--format", "json", str(cfg)])

    assert result.exit_code == 1, result.output
    assert json.loads(result.stdout)["status"] == "error"
    text = (tmp_path / "updated_merged.yml").read_text(encoding="utf-8")
    published_physics = yaml.safe_load(text)["model"]["physics"]
    assert published_physics["net_radiation"] == current
    assert published_physics["netradiationmethod"] == {"value": 1}
    assert 'changed into "net_radiation"' not in text


def test_self_referencing_merge_does_not_break_the_command(tmp_path: Path) -> None:
    """A mapping that merges itself (``<<: *self``) still yields a report and YAML."""
    from supy.cmd.validate_config import cli as validate_cli

    def add_self_merge(text: str) -> str:
        assert text.count("\nmodel:\n") == 1
        return text.replace("\nmodel:\n", "\nmodel: &model\n  <<: *model\n")

    cfg = _write_sample_with_missing_forcing(tmp_path, "selfmerge.yml", add_self_merge)

    result = CliRunner().invoke(validate_cli, ["--format", "json", str(cfg)])

    assert result.exit_code == 1, result.output
    envelope = json.loads(result.stdout)
    assert envelope["status"] == "error"
    assert "pipeline_execution_failed" not in result.stdout
    assert (tmp_path / "updated_selfmerge.yml").is_file()


def test_updated_yaml_is_rendered_from_the_checked_text(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    """A file saved again while it is checked does not leak into the output.

    The structural check's updated YAML must describe the text that was
    checked, not whatever the file holds when the document is rendered.
    """
    from supy.data_model.validation import engine

    data = _load_sample_dict()
    data["model"]["control"]["forcing"]["file"]["value"] = "missing_forcing.txt"
    cfg = tmp_path / "edited.yml"
    cfg.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    checked = engine._run_phase_a_in_memory

    def check_then_edit(*args, **kwargs):
        result = checked(*args, **kwargs)
        cfg.write_text("model: {}\n", encoding="utf-8")
        return result

    monkeypatch.setattr(engine, "_run_phase_a_in_memory", check_then_edit)
    report, document = engine.validate_for_publication(cfg, forcing="on")

    assert report.phases[0].has_errors
    assert document is not None
    published = yaml.safe_load(document.text)
    assert published["model"]["control"]["forcing"]["file"]["value"] == (
        "missing_forcing.txt"
    )
    assert published["sites"]


# ---------------------------------------------------------------------------
# The dry run and validate_single_file on the engine (gh#2680)
# ---------------------------------------------------------------------------


def test_dry_run_accepts_a_quoted_number_as_loading_does(tmp_path: Path) -> None:
    """A value the loader reads (``tstep: "300"``) passes the dry run.

    The dry run has no schema check of its own (gh#2680), so it accepts what
    loading accepts; it refused this file before.
    """
    from supy.data_model.core.config import SUEWSConfig

    payload = _load_sample_dict()
    payload["model"]["control"]["tstep"] = "300"
    path = tmp_path / "quoted_tstep.yml"
    _write_yaml(path, payload)

    is_valid, errors = _dry_run_errors(path)

    assert is_valid, errors
    assert SUEWSConfig.from_yaml(str(path)).model.control.tstep == 300


def _envelope_case(tmp_path: Path, case: str) -> Path:
    path = tmp_path / f"{case}.yml"
    if case == "unreadable_yaml":
        path.write_text("model: [1, 2\n", encoding="utf-8")
        return path
    payload = _load_sample_dict()
    if case == "unknown_label":
        payload["schema_version"] = "2099.1"
    elif case == "missing_physics":
        del payload["model"]["physics"]["net_radiation"]
    _write_yaml(path, payload)
    return path


@pytest.mark.parametrize("route", [(), ("-p", "C")], ids=["dry_run", "model_check"])
@pytest.mark.parametrize(
    ("case", "code_name"),
    [
        ("unreadable_yaml", "INVALID_YAML"),
        ("unknown_label", "SCHEMA_VERSION_MISMATCH"),
        ("missing_physics", "MISSING_REQUIRED_FIELD"),
    ],
)
def test_dry_run_envelope_code_does_not_depend_on_the_stage_letter(
    tmp_path: Path, route: tuple[str, ...], case: str, code_name: str
) -> None:
    """``-p C --dry-run`` maps the engine's ``C.`` codes as ABC maps ``A.``."""
    is_valid, errors = _dry_run_errors(_envelope_case(tmp_path, case), *route)

    assert not is_valid
    assert code_name in {err.get("code_name") for err in errors}, errors


def test_validate_single_file_reports_engine_findings(tmp_path: Path) -> None:
    """Errors are ``ValidationError`` with the engine's code in ``details``."""
    from supy.cmd.validate_config import validate_single_file
    from supy.cmd.json_output import ErrorCode, ValidationError

    payload = _load_sample_dict()
    payload["model"]["control"]["tstep"] = "five minutes"
    path = tmp_path / "bad_tstep.yml"
    _write_yaml(path, payload)

    is_valid, errors = validate_single_file(path, {})

    assert not is_valid
    assert all(isinstance(err, ValidationError) for err in errors)
    tstep = [err for err in errors if err.field.startswith("model.control.tstep")]
    assert tstep, [err.to_dict() for err in errors]
    # One finding per type the field allows: a model type and an integer.
    assert {err.code for err in tstep} == {
        ErrorCode.TYPE_ERROR,
        ErrorCode.INVALID_VALUE,
    }
    assert {err.details["issue_code"] for err in tstep} == {"pydantic_model"}
    assert "C.PYDANTIC.INT_PARSING" in {err.details["legacy_code"] for err in tstep}
    assert all("phase" not in err.details for err in tstep)


def test_validate_single_file_fills_the_callers_warnings(tmp_path: Path) -> None:
    """``warnings=`` receives the same advisories as the dry run."""
    from supy.cmd.validate_config import validate_single_file

    path = tmp_path / "sample.yml"
    _write_yaml(path, _load_sample_dict())
    warnings: list = []

    is_valid, errors = validate_single_file(path, {}, warnings=warnings)

    assert is_valid, [err.to_dict() for err in errors]
    assert all(isinstance(warn, dict) for warn in warnings)
    assert sorted(warn["issue_code"] for warn in warnings) == sorted(
        _SAMPLE_GEOMETRY_WARNING_CODES
    )


def test_validate_single_file_refuses_a_file_without_a_yaml_extension(
    tmp_path: Path,
) -> None:
    """The library uses the command's entry, which needs ``.yml``/``.yaml``."""
    from supy.cmd.validate_config import validate_single_file
    from supy.cmd.json_output import ErrorCode

    path = tmp_path / "config.txt"
    _write_yaml(path, _load_sample_dict())

    is_valid, errors = validate_single_file(path, {})

    assert not is_valid
    assert [err.code for err in errors] == [ErrorCode.FILE_READ_ERROR]


def test_validate_single_file_warns_on_its_retired_switches(tmp_path: Path) -> None:
    """``run_schema`` and friends are accepted, ignored and deprecated."""
    from supy.cmd.validate_config import validate_single_file

    path = tmp_path / "sample.yml"
    _write_yaml(path, _load_sample_dict())

    with pytest.warns(FutureWarning, match="run_schema, run_pydantic"):
        is_valid, _ = validate_single_file(
            path, {}, run_schema=False, run_pydantic=False
        )
    assert is_valid


def test_validate_single_file_rejects_a_negative_fraction(tmp_path: Path) -> None:
    """The library refuses a negative ``sfr`` as the dry run does."""
    from supy.cmd.validate_config import validate_single_file

    payload = _load_sample_dict()
    _mutate_negative(payload)
    path = tmp_path / "negative_sfr.yml"
    _write_yaml(path, payload)

    is_valid, errors = validate_single_file(path, {})

    assert not is_valid
    assert any("sfr" in (err.field or "") + err.message for err in errors), [
        err.to_dict() for err in errors
    ]


def test_validate_single_file_reports_a_missing_physics_switch(tmp_path: Path) -> None:
    """The library reports an undeclared ``model.physics`` switch."""
    from supy.cmd.json_output import ErrorCode
    from supy.cmd.validate_config import validate_single_file

    payload = _load_sample_dict()
    del payload["model"]["physics"]["net_radiation"]
    path = tmp_path / "no_net_radiation.yml"
    _write_yaml(path, payload)

    is_valid, errors = validate_single_file(path, {})

    assert not is_valid
    assert ErrorCode.MISSING_REQUIRED_FIELD in {err.code for err in errors}


_RECURSIVE_ALIAS = "a: &a [*a]\n"


@pytest.mark.parametrize("engine_failure", [False, True])
def test_dry_run_reports_an_engine_that_could_not_finish(
    tmp_path: Path, monkeypatch, engine_failure: bool
) -> None:
    """Distinguish a refused graph from an engine failure and keep other results."""
    from supy.cmd import validate_config as validate_command
    from supy.data_model.validation import engine

    bad = tmp_path / "recursive.yml"
    bad.write_text(_RECURSIVE_ALIAS, encoding="utf-8")
    expected = "invalid_document"
    if engine_failure:
        validate = engine.validate_for_publication

        def fail_one(path, **kwargs):
            if Path(path) == bad:
                raise RuntimeError("injected engine failure")
            return validate(path, **kwargs)

        monkeypatch.setattr(engine, "validate_for_publication", fail_one)
        expected = "validation_incomplete"

    good = tmp_path / "sample.yml"
    _write_yaml(good, _load_sample_dict())

    is_valid, errors = _dry_run_errors(bad)
    assert not is_valid
    assert [err["issue_code"] for err in errors] == [expected]
    assert ("injected engine failure" if engine_failure else "recursive alias") in errors[0]["message"]

    result = CliRunner().invoke(
        validate_command.cli,
        ["-p", "C", "--dry-run", "--format", "json", str(bad), str(good)],
    )
    files = {
        Path(rec["file"]).name: rec for rec in json.loads(result.stdout)["data"]["files"]
    }
    assert files["recursive.yml"]["valid"] is False
    assert files["sample.yml"]["valid"] is True

    lib_valid, lib_errors = validate_command.validate_single_file(bad, {})
    assert not lib_valid
    assert [err.details["issue_code"] for err in lib_errors] == [expected]
