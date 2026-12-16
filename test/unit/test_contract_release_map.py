"""The release map ties each frozen data-contract version to a SuPy release (gh#2908)."""

import dataclasses

import pytest

from supy import _model_registry
from supy._model_registry import _validate, list_model_versions
from supy.data_model import contracts

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SCHEMA")]


_DIGEST = "sha256:" + "a" * 64


def _record(tag, released, forcing=None, output=None):
    return dataclasses.replace(
        list_model_versions()[-1],
        tag=tag,
        released=released,
        forcing_contract_version=forcing,
        output_contract_version=output,
    )


def _with(*extra):
    """The shipped registry records plus ``extra``, in registry order."""
    return sorted(
        [*list_model_versions(), *extra], key=lambda rec: (rec.released, rec.tag)
    )


def _histories(**extra_versions):
    histories = {
        iface: contracts.get_contract_versions(iface)
        for iface in contracts.CONTRACT_INTERFACES
    }
    for iface, versions in extra_versions.items():
        histories[iface] = {**histories[iface], **dict.fromkeys(versions, _DIGEST)}
    return histories


def test_shipped_release_map_is_consistent():
    assert contracts.audit_contract_release_map() == []


def test_versions_frozen_before_the_map_are_frozen_history():
    for iface, version in contracts.CONTRACTS_FROZEN_BEFORE_RELEASE_MAP.items():
        assert version in contracts.get_released_contract_versions(iface)


def test_no_formal_release_ships_a_contract_yet():
    # 2026.6.5 predates the contracts, so every published version is
    # development history until a release records its versions.
    assert contracts.get_contract_releases() == []
    for iface in contracts.CONTRACT_INTERFACES:
        assert contracts.get_contract_first_releases(iface) == {}


def test_a_release_naming_frozen_versions_is_consistent():
    records = _with(_record("2026.12.20", "2026-12-20", "2.1.0", "4.0.1"))
    assert contracts.audit_contract_release_map(records) == []


def test_a_release_after_the_contracts_must_record_both_versions():
    records = _with(_record("2026.12.20", "2026-12-20", forcing="2.1.0"))
    assert contracts.audit_contract_release_map(records) == [
        "release 2026.12.20: records no output contract version"
    ]


def test_a_release_must_name_a_frozen_version():
    records = _with(_record("2026.12.20", "2026-12-20", "2.1.0", "4.1.0"))
    assert contracts.audit_contract_release_map(records) == [
        "release 2026.12.20: output contract version 4.1.0 is not a frozen "
        "version in the version history"
    ]


def test_a_release_cannot_ship_a_development_version():
    records = _with(_record("2026.12.20", "2026-12-20", "2.1.0", "4.1.0-dev.1"))
    histories = _histories(output=["4.1.0-dev.1"])
    assert contracts.audit_contract_release_map(records, histories) == [
        "release 2026.12.20: output contract version 4.1.0-dev.1 is not a "
        "frozen version in the version history"
    ]


def test_the_map_never_goes_backwards():
    records = _with(
        _record("2026.12.20", "2026-12-20", "2.1.0", "4.0.1"),
        _record("2027.1.10", "2027-01-10", "2.1.0", "4.0.0"),
    )
    assert contracts.audit_contract_release_map(records) == [
        "output contract goes backwards: 2026.12.20 ships 4.0.1, 2027.1.10 ships 4.0.0"
    ]


def test_a_version_frozen_after_the_map_must_ship_in_a_release():
    histories = _histories(output=["4.1.0"])
    assert contracts.audit_contract_release_map(histories=histories) == [
        "output contract version 4.1.0 is frozen but no release ships it: freeze "
        "a version only in the release PR, with the registry entry naming it; "
        "between releases use MAJOR.MINOR.PATCH-dev.N"
    ]


def test_the_release_pr_freezes_and_names_the_version_together():
    histories = _histories(output=["4.1.0"])
    records = _with(_record("2026.12.20", "2026-12-20", "2.1.0", "4.1.0"))
    assert contracts.audit_contract_release_map(records, histories) == []


def test_a_development_version_needs_no_release():
    histories = _histories(output=["4.1.0-dev.1"])
    assert contracts.audit_contract_release_map(histories=histories) == []


def test_registry_reads_contract_versions_and_leaves_them_optional():
    raw = dict(_model_registry._load_raw()["versions"][0])
    assert _validate(raw).output_contract_version is None
    record = _validate({
        **raw,
        "forcing_contract_version": "2.1.0",
        "output_contract_version": "4.0.1",
    })
    assert (record.forcing_contract_version, record.output_contract_version) == (
        "2.1.0",
        "4.0.1",
    )


@pytest.mark.parametrize("bad", ["4.1.0-dev.1", "4.1", "v4.1.0", 410])
def test_registry_refuses_a_contract_version_a_release_cannot_ship(bad):
    raw = dict(_model_registry._load_raw()["versions"][0])
    with pytest.raises(ValueError, match="output_contract_version"):
        _validate({**raw, "output_contract_version": bad})
