"""Tests for the published output-contract artefacts."""

from __future__ import annotations

import importlib.resources
import importlib.util
from pathlib import Path
import shutil
import sys

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-SCHEMA", "C-TOOLING")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
SCRIPT_PATH = PROJECT_ROOT / "scripts/lint/check_output_contract_artefacts.py"
SCRIPT_SPEC = importlib.util.spec_from_file_location(
    "check_output_contract_artefacts",
    SCRIPT_PATH,
)
assert SCRIPT_SPEC is not None
assert SCRIPT_SPEC.loader is not None
audit = importlib.util.module_from_spec(SCRIPT_SPEC)
sys.modules[SCRIPT_SPEC.name] = audit
SCRIPT_SPEC.loader.exec_module(audit)


def test_committed_output_contract_is_current() -> None:
    """Require committed bytes, schema, manifest, and version digest to agree."""
    assert audit.audit_output_contract(PROJECT_ROOT) == ["1.0.0", "1.1.0", "1.1.1", "1.1.2", "1.1.3", "1.1.6", "1.1.7", "1.1.8", "1.1.9", "2.0.0", "2.1.0", "3.0.0", "3.1.0", "3.1.1", "4.0.0", "4.0.1", "5.0.0", "6.0.0", "7.0.0", "8.0.0-dev.1"]


def test_current_bundle_generation_is_deterministic() -> None:
    """Generate identical canonical bytes from the output registry."""
    assert audit.build_output_contract_bundle("8.0.0-dev.1") == (
        audit.build_output_contract_bundle("8.0.0-dev.1")
    )


def test_audit_rejects_tampered_and_extra_files(tmp_path: Path) -> None:
    """Reject content drift and files outside the fixed release bundle."""
    artefacts = tmp_path / "src/supy/data_model/output/artefacts"
    shutil.copytree(audit.ARTEFACT_ROOT, artefacts)
    catalogue = artefacts / "1.1.0/catalogue.json"
    catalogue.write_bytes(catalogue.read_bytes() + b" ")

    with pytest.raises(audit.OutputContractAuditError, match="digest"):
        audit.audit_output_contract(tmp_path)

    shutil.rmtree(artefacts)
    shutil.copytree(audit.ARTEFACT_ROOT, artefacts)
    (artefacts / "1.1.0/unexpected.json").write_text("{}\n", encoding="ascii")

    with pytest.raises(audit.OutputContractAuditError, match="exactly"):
        audit.audit_output_contract(tmp_path)


@pytest.mark.parametrize("version", ["1.0.0", "1.1.0", "1.1.1", "1.1.2", "1.1.3", "1.1.6", "1.1.7", "1.1.8", "1.1.9", "2.0.0", "2.1.0", "3.0.0", "3.1.0", "3.1.1", "4.0.0", "4.0.1", "5.0.0", "6.0.0", "7.0.0", "8.0.0-dev.1"])
def test_published_catalogue_is_packaged(version: str) -> None:
    """Expose each versioned catalogue through installed package resources."""
    catalogue = importlib.resources.files("supy.data_model.output").joinpath(
        f"artefacts/{version}/catalogue.json"
    )
    assert catalogue.is_file()


def test_development_bundle_is_the_one_mutable_bundle(tmp_path: Path) -> None:
    """Rewrite development bundles freely, remove stale ones, never overwrite a release (gh#2908)."""
    artefacts = tmp_path / "src/supy/data_model/output/artefacts"
    released = artefacts / "1.0.0"
    released.mkdir(parents=True)
    (released / "manifest.json").write_text("{}\n", encoding="ascii")

    first = audit.write_output_contract_bundle("1.1.0-dev.1", tmp_path)
    (artefacts / "1.1.0-dev.1/catalogue.json").write_text("{}\n", encoding="ascii")
    assert audit.write_output_contract_bundle("1.1.0-dev.1", tmp_path) == first
    audit.write_output_contract_bundle("1.1.0-dev.2", tmp_path)
    assert sorted(path.name for path in artefacts.iterdir()) == ["1.0.0", "1.1.0-dev.2"]

    # A frozen release removes only the development bundles that target it.
    audit.write_output_contract_bundle("1.0.1", tmp_path)
    assert sorted(path.name for path in artefacts.iterdir()) == [
        "1.0.0",
        "1.0.1",
        "1.1.0-dev.2",
    ]
    shutil.rmtree(artefacts / "1.0.1")
    audit.write_output_contract_bundle("1.1.0", tmp_path)
    assert sorted(path.name for path in artefacts.iterdir()) == ["1.0.0", "1.1.0"]

    with pytest.raises(audit.OutputContractAuditError, match="refusing to overwrite"):
        audit.write_output_contract_bundle("1.0.0", tmp_path)
    for version in ("1.1", "1.1.0-rc.1", "1.1.0-dev.0", "../1.1.0"):
        with pytest.raises(audit.OutputContractAuditError, match="neither"):
            audit.write_output_contract_bundle(version, tmp_path)
