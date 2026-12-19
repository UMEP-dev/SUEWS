"""Real-CLI integration tests for the ``validate_config`` MCP tool.

Marked ``native`` because ``validate_config`` invokes the installed ``suews``
console command from the built wheel.
"""

from __future__ import annotations

from importlib.resources import files
from pathlib import Path
import shutil
import sys

import pytest
import yaml

pytestmark = [
    pytest.mark.native,
    pytest.mark.e2e,
    pytest.mark.contract("C-API", "C-ERROR"),
]


def _installed_suews_available() -> bool:
    sibling = Path(sys.executable).parent / "suews"
    return sibling.is_file() or shutil.which("suews") is not None


_require_installed_cli = pytest.mark.skipif(
    not _installed_suews_available(),
    reason=(
        "`suews` CLI is not installed in the current environment. Run "
        "`make dev` before running real-CLI MCP integration tests."
    ),
)


def _load_sample_config_dict() -> dict:
    text = (files("supy") / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    return yaml.safe_load(text)


def _write_config(path: Path, data: dict) -> Path:
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return path


@pytest.mark.medium
@_require_installed_cli
def test_real_cli_validate_config_valid_struct_science_and_public_mode(
    tmp_path: Path,
) -> None:
    """Real installed CLI through MCP verifies valid, structural, scientific, and public-mode cases with zero writes."""
    from suews_mcp.tools import validate_config

    # 1. Valid configuration returns a valid envelope with provenance and zero writes.
    valid_dir = tmp_path / "valid"
    valid_dir.mkdir()
    valid_cfg = _write_config(valid_dir / "config.yml", _load_sample_config_dict())
    before_valid = set(valid_dir.rglob("*"))

    valid_env = validate_config(str(valid_cfg), project_root=str(valid_dir))
    assert set(valid_dir.rglob("*")) == before_valid
    # The sample's faibldg sits below its building geometry (#753), and two
    # of its surfaces have zero fraction; the dry run reports the full run's
    # advisories as they are (gh#2680). The config still validates.
    assert valid_env["status"] == "warning", valid_env
    assert [w.get("rule_id") for w in valid_env["warnings"]] == [
        "land_cover",
        "land_cover",
        "morphology",
    ], valid_env["warnings"]
    assert all("legacy_code" not in w for w in valid_env["warnings"])
    assert all(
        isinstance(w["code"], int)
        and w["code_name"]
        and w["issue_code"]
        and w["file"] == str(valid_cfg)
        and "yaml_path" in w
        and not ({"schema_path", "field", "path", "location", "hint", "details"} & set(w))
        for w in valid_env["warnings"]
    ), valid_env["warnings"]
    assert valid_env["data"]["is_valid"] is True
    assert valid_env["data"]["verdict"] == "config_runnable"
    valid_file_entry = valid_env["data"]["files"][0]
    assert valid_file_entry["verdict"] == "config_runnable"
    assert valid_file_entry["findings"]
    assert valid_file_entry["rule_evaluations"]
    assert any(
        rec["rule_id"] == "pydantic_model" and rec["status"] == "completed"
        for rec in valid_file_entry["rule_evaluations"]
    ), valid_file_entry["rule_evaluations"]
    assert valid_env["errors"] == []
    assert valid_env["meta"]["schema_version"]
    assert "--dry-run" in valid_env["meta"]["command"]

    # 2. Structurally invalid configuration (nlayer dimension mismatch with EHC active) returns an error envelope.
    struct_dir = tmp_path / "struct"
    struct_dir.mkdir()
    struct_data = _load_sample_config_dict()
    struct_data["model"]["physics"]["storage_heat"] = {"value": 5}
    struct_data["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": 4}
    struct_cfg = _write_config(struct_dir / "bad_nlayer.yml", struct_data)
    before_struct = set(struct_dir.rglob("*"))

    struct_env = validate_config(str(struct_cfg), project_root=str(struct_dir))
    assert set(struct_dir.rglob("*")) == before_struct
    assert struct_env["status"] == "error", struct_env
    assert struct_env["data"]["is_valid"] is False
    assert struct_env["data"]["verdict"] == "cannot_run"
    assert struct_env["errors"]
    assert all(
        isinstance(err["code"], int)
        and err["code_name"]
        and err["issue_code"]
        and err["file"] == str(struct_cfg)
        and "yaml_path" in err
        and not ({"schema_path", "field", "path", "location", "hint", "details"} & set(err))
        for err in struct_env["errors"]
    ), struct_env["errors"]
    assert struct_env["data"]["files"][0]["rule_evaluations"]
    assert any(
        "nlayer" in str(err.get("message", "")).lower()
        or "expected 4" in str(err.get("message", "")).lower()
        for err in struct_env["errors"]
    ), struct_env["errors"]

    # 3. Scientifically invalid configuration (Phase B land-cover sum != 1.0) is caught in dry-run.
    science_dir = tmp_path / "science"
    science_dir.mkdir()
    science_data = _load_sample_config_dict()
    science_data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"] = {
        "value": 0.99
    }
    science_cfg = _write_config(science_dir / "bad_sfr.yml", science_data)
    before_science = set(science_dir.rglob("*"))

    science_env = validate_config(str(science_cfg), project_root=str(science_dir))
    assert set(science_dir.rglob("*")) == before_science
    assert science_env["status"] == "error", science_env
    assert science_env["data"]["is_valid"] is False
    assert science_env["data"]["verdict"] == "cannot_run"
    assert science_env["errors"]
    assert any(
        "fraction" in str(err.get("message", "")).lower()
        or "land" in str(err.get("message", "")).lower()
        or "sfr" in str(err.get("message", "")).lower()
        for err in science_env["errors"]
    ), science_env["errors"]

    # 4. Public-mode-restricted configuration (STEBBS enabled) is blocked under default public dry-run.
    public_dir = tmp_path / "public_mode"
    public_dir.mkdir()
    public_data = _load_sample_config_dict()
    public_data["model"]["physics"]["stebbs"]["enabled"] = {"value": True}
    public_cfg = _write_config(public_dir / "stebbs_public.yml", public_data)
    before_public = set(public_dir.rglob("*"))

    public_env = validate_config(str(public_cfg), project_root=str(public_dir))
    assert set(public_dir.rglob("*")) == before_public
    assert public_env["status"] == "error", public_env
    assert public_env["data"]["is_valid"] is False
    assert public_env["data"]["verdict"] == "cannot_run"
    assert public_env["errors"]
    assert any(
        "stebbs" in str(err.get("message", "")).lower() for err in public_env["errors"]
    ), public_env["errors"]

    # 5. Null bounds + null forcing surfaces the skipped-seasonal-checks warning through MCP.
    warn_dir = tmp_path / "warn_null_bounds"
    warn_dir.mkdir()
    warn_data = _load_sample_config_dict()
    warn_data["model"]["control"]["start_time"] = None
    warn_data["model"]["control"]["end_time"] = None
    warn_data["model"]["control"]["forcing"]["file"] = None
    warn_cfg = _write_config(warn_dir / "null_bounds.yml", warn_data)
    before_warn = set(warn_dir.rglob("*"))

    warn_env = validate_config(str(warn_cfg), project_root=str(warn_dir))
    assert set(warn_dir.rglob("*")) == before_warn
    assert warn_env["status"] == "warning", warn_env
    assert warn_env["data"]["is_valid"] is True
    assert any(
        isinstance(w, dict)
        and "phase" not in w
        and "legacy_code" not in w
        and w.get("issue_code") == "run.season_unknown"
        and w.get("rule_id") == "seasonal_bounds_unavailable"
        for w in warn_env["warnings"]
    ), warn_env["warnings"]

    # 6. Inactive irrigation (water_use=1, ie_start=20.5, ie_end=None) passes MCP dry-run.
    irr_dir = tmp_path / "inactive_irr"
    irr_dir.mkdir()
    irr_data = _load_sample_config_dict()
    irr_data["model"]["physics"]["water_use"] = {"value": 1}
    irr_data["sites"][0]["properties"]["irrigation"]["ie_start"] = {"value": 20.5}
    irr_data["sites"][0]["properties"]["irrigation"]["ie_end"] = None
    irr_cfg = _write_config(irr_dir / "inactive_irr.yml", irr_data)
    before_irr = set(irr_dir.rglob("*"))

    irr_env = validate_config(str(irr_cfg), project_root=str(irr_dir))
    assert set(irr_dir.rglob("*")) == before_irr
    assert irr_env["status"] in {"success", "warning"}, irr_env
    assert irr_env["data"]["is_valid"] is True


@_require_installed_cli
def test_real_cli_validate_config_rejects_omitted_drainage_block_under_default_forcing(
    tmp_path: Path,
) -> None:
    """Default MCP validate_config (forcing='off') rejects an omitted active drainage block."""
    from suews_mcp.tools import validate_config  # noqa: PLC0415

    drain_dir = tmp_path / "omit_drain_mcp"
    drain_dir.mkdir()
    drain_data = _load_sample_config_dict()
    drain_data["sites"][0]["properties"]["land_cover"]["paved"].pop(
        "storage_drain_params", None
    )
    drain_cfg = _write_config(drain_dir / "omit_drain.yml", drain_data)
    before_drain = set(drain_dir.rglob("*"))

    drain_env = validate_config(str(drain_cfg), project_root=str(drain_dir))
    assert set(drain_dir.rglob("*")) == before_drain
    assert drain_env["status"] == "error", drain_env
    assert drain_env["data"]["is_valid"] is False
    assert drain_env["data"]["verdict"] == "cannot_run"
    assert any(
        "storage_drain_params" in str(err.get("message", ""))
        for err in drain_env["errors"]
    ), drain_env["errors"]


@_require_installed_cli
def test_real_cli_validate_config_malformed_and_invalid_utf8_match_unified_envelope(
    tmp_path: Path,
) -> None:
    """MCP validate_config handles invalid UTF-8, non-mapping YAML, and model: null with unified envelopes."""
    from suews_mcp.tools import validate_config  # noqa: PLC0415

    # 1. Invalid UTF-8 bytes in project-local file.
    bad_utf8 = tmp_path / "bad_utf8.yml"
    bad_utf8.write_bytes(b"name: \xff\xfe\n")
    utf8_env = validate_config(str(bad_utf8), project_root=str(tmp_path))
    assert utf8_env["status"] == "error", utf8_env
    assert utf8_env["data"]["verdict"] == "cannot_run"
    assert utf8_env["data"]["files"][0]["findings"]
    assert utf8_env["data"]["files"][0]["rule_evaluations"]
    assert utf8_env["errors"][0]["code"] == 2002
    assert utf8_env["errors"][0]["code_name"] == "FILE_READ_ERROR"
    assert utf8_env["errors"][0]["issue_code"] == "document.unreadable"
    assert utf8_env["errors"][0]["yaml_path"] is None

    # 2. Non-mapping top-level YAML reaches CLI cleanly and returns unified envelope.
    non_map = tmp_path / "list_top.yml"
    non_map.write_text("- item1\n- item2\n", encoding="utf-8")
    non_map_env = validate_config(str(non_map), project_root=str(tmp_path))
    assert non_map_env["status"] == "error", non_map_env
    assert non_map_env["data"]["verdict"] == "cannot_run"
    assert non_map_env["data"]["files"][0]["rule_evaluations"]
    assert non_map_env["errors"][0]["code"] == 2004
    assert non_map_env["errors"][0]["code_name"] == "INVALID_YAML"
    assert non_map_env["errors"][0]["issue_code"] == "document.not_mapping"

    # 3. Mapping with ``model: null`` reaches CLI cleanly and returns unified envelope.
    model_null = tmp_path / "model_null.yml"
    model_null.write_text("model: null\n", encoding="utf-8")
    null_env = validate_config(str(model_null), project_root=str(tmp_path))
    assert null_env["status"] == "error", null_env
    assert null_env["data"]["verdict"] == "cannot_run"
    assert null_env["data"]["files"][0]["rule_evaluations"]
    assert all(
        isinstance(e["code"], int) and e["code_name"] and e["issue_code"]
        for e in null_env["errors"]
    ), null_env["errors"]
