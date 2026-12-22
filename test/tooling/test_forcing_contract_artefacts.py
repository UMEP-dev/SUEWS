"""Tests for the published forcing-contract artefact and user reference."""

from __future__ import annotations

import importlib.resources
import importlib.util
from pathlib import Path
import re
import shutil
import sys

import pytest

from supy.data_model.core.physics_written import WRITTEN_FORMS

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-SCHEMA", "C-TOOLING")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]


def _load_script(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


audit = _load_script(
    "check_forcing_contract_artefacts",
    PROJECT_ROOT / "scripts/lint/check_forcing_contract_artefacts.py",
)
docs = _load_script(
    "generate_forcing_variable_rst",
    PROJECT_ROOT / "docs/generate_forcing_variable_rst.py",
)


def test_committed_forcing_contract_is_current() -> None:
    """Require canonical bytes, registry state, and version digest to agree."""
    assert audit.audit_forcing_contract(PROJECT_ROOT) == [
        "1.0.0",
        "1.1.0",
        "1.2.0",
        "2.0.0",
        "2.1.0",
    ]


def test_reference_names_the_options_behind_each_condition() -> None:
    """Each selector text stands for exactly the codes the registry lists."""
    conditions = {
        (name, tuple(codes))
        for rule in docs.FORCING_REGISTRY.requirement_rules
        for name, codes in rule.conditions.items()
    }
    assert conditions == docs.OPTION_NAMES.keys()
    for (name, codes), text in docs.OPTION_NAMES.items():
        key, ldown, value = re.fullmatch(
            r"``(\w+)(`` with ``ldown)?: (\w+)``", text
        ).groups()
        assert key == name
        named = []
        for code, form in WRITTEN_FORMS[name].items():
            if ldown:
                form = next(iter(form.values()))["ldown"] if form != "observed" else None
            if form == value:
                named.append(code)
        assert sorted(named) == sorted(codes)


def test_current_artefact_generation_is_deterministic() -> None:
    """Generate identical canonical bytes from the forcing registry."""
    assert audit.build_forcing_contract_artefact() == (
        audit.build_forcing_contract_artefact()
    )


def test_audit_rejects_tampered_and_extra_files(tmp_path: Path) -> None:
    """Reject content drift and files outside the registered releases."""
    artefacts = tmp_path / "src/supy/data_model/forcing/artefacts"
    shutil.copytree(audit.ARTEFACT_ROOT, artefacts)
    contract = artefacts / "1.0.0.json"
    contract.write_bytes(contract.read_bytes() + b" ")

    with pytest.raises(audit.ForcingContractAuditError, match="digest"):
        audit.audit_forcing_contract(tmp_path)

    shutil.rmtree(artefacts)
    shutil.copytree(audit.ARTEFACT_ROOT, artefacts)
    (artefacts / "unexpected.json").write_text("{}\n", encoding="ascii")

    with pytest.raises(audit.ForcingContractAuditError, match="exactly"):
        audit.audit_forcing_contract(tmp_path)


@pytest.mark.parametrize("version", ("1.0.0", "1.1.0", "1.2.0", "2.0.0", "2.1.0"))
def test_published_forcing_contract_is_packaged(version: str) -> None:
    """Expose the versioned contract through installed package resources."""
    contract = importlib.resources.files("supy.data_model.forcing").joinpath(
        f"artefacts/{version}.json"
    )
    assert contract.is_file()


def test_forcing_reference_is_registry_derived_and_current() -> None:
    """Keep the tracked user reference equal to its registry projection."""
    reference = PROJECT_ROOT / "docs/source/data-structures/df_forcing.rst"
    rendered = docs.render_forcing_reference()
    assert reference.read_text(encoding="utf-8") == rendered
    assert ".. option:: isec" not in rendered
    assert rendered.count(".. option:: ") == len(audit.FORCING_REGISTRY.variables)
    assert rendered.startswith(":orphan:\n")
    assert ".. _df_forcing_requirements:" in rendered
    assert ":Data type:" not in rendered
    assert ":Role:" not in rendered
    assert ":Loaded unit:" not in rendered
    assert ":Legacy position:" not in rendered
    assert ":Accessor aliases:" not in rendered
    assert ":Accepted file aliases:" not in rendered
    assert "snowfall" not in rendered
    assert "input values multiplied" not in rendered
    assert ":Time meaning:" not in rendered
    assert ":Interval basis: mean over the forcing interval" in rendered
    assert ":Interval basis: total accumulated over the forcing interval" in rendered
    assert ":Interval basis: state at the interval-end timestamp" in rendered
    assert "Land-cover-specific alternatives" in rendered
    assert "Surface-specific alternatives" not in rendered
    assert "W |m^-2|" in rendered
    assert "m |s^-1|" in rendered
    assert "|m^2| |m^-2|" in rendered
    assert r":math:`\geq 0`" in rendered
    assert ">=" not in rendered
    assert "(``lai_evetr`` + ``lai_dectr`` + ``lai_grass``)" in rendered


def test_development_artefact_is_the_one_mutable_artefact(tmp_path: Path) -> None:
    """Rewrite development artefacts freely, remove stale ones, never overwrite a release (gh#2908)."""
    artefacts = tmp_path / "src/supy/data_model/forcing/artefacts"
    artefacts.mkdir(parents=True)
    (artefacts / "1.0.0.json").write_text("{}\n", encoding="ascii")

    (artefacts / "1.1.0-dev.1.json").write_text("{}\n", encoding="ascii")
    digest = audit.write_forcing_contract_artefact("1.1.0-dev.1", tmp_path)
    assert audit.write_forcing_contract_artefact("1.1.0-dev.2", tmp_path) == digest
    assert sorted(path.name for path in artefacts.iterdir()) == [
        "1.0.0.json",
        "1.1.0-dev.2.json",
    ]

    # A frozen release removes only the development artefacts that target it.
    audit.write_forcing_contract_artefact("1.0.1", tmp_path)
    assert sorted(path.name for path in artefacts.iterdir()) == [
        "1.0.0.json",
        "1.0.1.json",
        "1.1.0-dev.2.json",
    ]
    (artefacts / "1.0.1.json").unlink()
    audit.write_forcing_contract_artefact("1.1.0", tmp_path)
    assert sorted(path.name for path in artefacts.iterdir()) == [
        "1.0.0.json",
        "1.1.0.json",
    ]

    with pytest.raises(audit.ForcingContractAuditError, match="refusing to overwrite"):
        audit.write_forcing_contract_artefact("1.0.0", tmp_path)
    for version in ("1.1", "1.1.0-rc.1", "1.1.0-dev.0", "../1.1.0"):
        with pytest.raises(audit.ForcingContractAuditError, match="neither"):
            audit.write_forcing_contract_artefact(version, tmp_path)
