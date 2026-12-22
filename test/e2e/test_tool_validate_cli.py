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
    assert valid_env["data"]["is_valid"] is True
    assert valid_env["data"]["verdict"] == "config_runnable"
    assert valid_env["errors"] == []
    assert valid_env["meta"]["schema_version"]
    assert "--dry-run" in valid_env["meta"]["command"]

    # 2. Structurally invalid configuration (nlayer dimension mismatch with EHC active) returns an error envelope.
    struct_dir = tmp_path / "struct"
    struct_dir.mkdir()
    struct_data = _load_sample_config_dict()
    struct_data["model"]["physics"]["storage_heat"] = {"value": "ehc"}
    struct_data["sites"][0]["properties"]["vertical_layers"]["nlayer"] = {"value": 4}
    struct_cfg = _write_config(struct_dir / "bad_nlayer.yml", struct_data)
    before_struct = set(struct_dir.rglob("*"))

    struct_env = validate_config(str(struct_cfg), project_root=str(struct_dir))
    assert set(struct_dir.rglob("*")) == before_struct
    assert struct_env["status"] == "error", struct_env
    assert struct_env["data"]["is_valid"] is False
    assert struct_env["data"]["verdict"] == "cannot_run"
    assert struct_env["errors"]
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
    irr_data["model"]["physics"]["water_use"] = {"value": "observed"}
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


@pytest.mark.medium
@_require_installed_cli
@pytest.mark.parametrize(
    ("name", "content", "code_name", "rule_id"),
    [
        ("missing.yml", None, "FILE_NOT_FOUND", "file_not_found"),
        ("not_utf8.yml", b"name: \xff\n", "INVALID_YAML", "read_error"),
    ],
    ids=["missing", "not-utf8"],
)
def test_real_cli_validate_config_reports_a_file_it_cannot_read(
    tmp_path: Path, name: str, content: bytes | None, code_name: str, rule_id: str
) -> None:
    """A missing or undecodable file is a finding in the CLI's envelope (gh#2874)."""
    from suews_mcp.tools import validate_config

    path = tmp_path / name
    if content is not None:
        path.write_bytes(content)

    envelope = validate_config(str(path), project_root=str(tmp_path))

    assert envelope["status"] == "error", envelope
    assert [(e["code_name"], e["rule_id"]) for e in envelope["errors"]] == [
        (code_name, rule_id)
    ], envelope["errors"]
    assert "--dry-run" in envelope["meta"]["command"]


@pytest.mark.medium
@_require_installed_cli
def test_counter_example_cx11_real_cli_reports_a_directory_as_read_error(
    tmp_path: Path,
) -> None:
    """CX11b: a directory named ``dir.yml`` is the command's read_error, not a tool error."""
    from suews_mcp.tools import validate_config  # ruff: ignore[import-outside-top-level]

    (tmp_path / "dir.yml").mkdir()

    envelope = validate_config("dir.yml", project_root=str(tmp_path))

    assert [(e["code_name"], e["rule_id"]) for e in envelope["errors"]] == [
        ("FILE_READ_ERROR", "read_error")
    ], envelope["errors"]


@pytest.mark.medium
@_require_installed_cli
def test_real_cli_judges_a_link_by_its_own_name(tmp_path: Path) -> None:
    """A link is judged as on the command line, not by its target's name."""
    from suews_mcp.tools import validate_config  # ruff: ignore[import-outside-top-level]

    _write_config(tmp_path / "config.txt", _load_sample_config_dict())
    try:
        (tmp_path / "named.yml").symlink_to("config.txt")
        (tmp_path / "ghost.yml").symlink_to("none.yml")
    except OSError:
        pytest.skip("this account cannot create symbolic links")

    named = validate_config("named.yml", project_root=str(tmp_path))
    ghost = validate_config("ghost.yml", project_root=str(tmp_path))

    assert named["errors"] == []
    assert [(e["code_name"], e["rule_id"]) for e in ghost["errors"]] == [
        ("FILE_READ_ERROR", "read_error")
    ], ghost["errors"]


@pytest.mark.medium
@_require_installed_cli
@pytest.mark.skipif(sys.platform == "win32", reason="read permission cannot be removed")
def test_counter_example_cx4_real_cli_reports_a_file_without_read_permission(
    tmp_path: Path,
) -> None:
    """CX4 on the MCP tool: ``chmod 000 config.yml`` is read_error."""
    from suews_mcp.tools import validate_config  # ruff: ignore[import-outside-top-level]

    path = _write_config(tmp_path / "config.yml", _load_sample_config_dict())
    path.chmod(0)
    try:
        try:
            with open(path, "rb"):
                pytest.skip("this account can read a file without read permission")
        except PermissionError:
            pass

        envelope = validate_config(str(path), project_root=str(tmp_path))

        assert [(e["code_name"], e["rule_id"]) for e in envelope["errors"]] == [
            ("FILE_READ_ERROR", "read_error")
        ], envelope["errors"]
    finally:
        path.chmod(0o644)
