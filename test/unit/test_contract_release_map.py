"""The release map ties each frozen data-contract version to a SuPy release (gh#2908).

Apart from the first two tests, which hold the shipped registry and histories
to the rule, every case runs on a fixed synthetic registry and history, so the
tests do not change when a real release is added.
"""

import dataclasses

import pytest

from supy import _model_registry
from supy._model_registry import _validate, list_model_versions
from supy.data_model import contracts

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-SCHEMA")]

_DIGEST = "sha256:" + "a" * 64
# A fixed synthetic baseline, so these tests do not move when the real
# ``CONTRACTS_FROZEN_BEFORE_RELEASE_MAP`` does. The synthetic histories end at
# it, so a version passed to ``_histories`` is one frozen after it.
_FROZEN_BEFORE_MAP = {"forcing": "2.1.0", "output": "4.0.1"}
_BASE_HISTORY = {
    "forcing": ["1.0.0", _FROZEN_BEFORE_MAP["forcing"]],
    "output": ["1.0.0", "4.0.0", _FROZEN_BEFORE_MAP["output"]],
}


def _record(tag, released, forcing=None, output=None):
    return dataclasses.replace(
        list_model_versions()[0],
        tag=tag,
        released=released,
        forcing_contract_version=forcing,
        output_contract_version=output,
    )


def _registry(*releases):
    """A synthetic registry: two releases without contracts, then ``releases``."""
    return [
        _record("2026.4.3", "2026-04-03"),
        _record("2026.6.5", "2026-06-05"),
        *releases,
    ]


def _histories(**extra):
    return {
        iface: dict.fromkeys([*versions, *extra.get(iface, [])], _DIGEST)
        for iface, versions in _BASE_HISTORY.items()
    }


def _audit(records, histories=None):
    return contracts.audit_contract_release_map(
        records,
        histories or _histories(),
        last_release_without_contracts="2026.6.5",
        frozen_before_map=_FROZEN_BEFORE_MAP,
    )


def test_shipped_release_map_is_consistent():
    assert contracts.audit_contract_release_map() == []


def test_versions_frozen_before_the_map_are_frozen_history():
    for iface, version in contracts.CONTRACTS_FROZEN_BEFORE_RELEASE_MAP.items():
        assert version in contracts.get_released_contract_versions(iface)


def test_a_registry_without_contract_releases_is_consistent():
    assert _audit(_registry()) == []


def test_a_release_naming_frozen_versions_is_consistent():
    records = _registry(_record("2027.1.10", "2027-01-10", "2.1.0", "4.0.1"))
    assert _audit(records) == []


def test_a_release_after_the_contracts_must_record_both_versions():
    records = _registry(_record("2027.1.10", "2027-01-10", forcing="2.1.0"))
    assert _audit(records) == ["release 2027.1.10: records no output contract version"]


def test_a_release_before_the_contracts_must_record_none():
    records = _registry()
    records[0] = dataclasses.replace(records[0], output_contract_version="4.0.1")
    assert _audit(records) == [
        "release 2026.4.3: records output contract version 4.0.1, but releases "
        "up to 2026.6.5 predate the contracts"
    ]


def test_a_release_must_name_a_frozen_version():
    records = _registry(_record("2027.1.10", "2027-01-10", "2.1.0", "4.1.0"))
    assert _audit(records) == [
        "release 2027.1.10: output contract version 4.1.0 is not a frozen "
        "version in the version history",
        "latest release 2027.1.10 ships output contract version 4.1.0, but the "
        "last frozen version is 4.0.1",
    ]


def test_a_release_cannot_ship_a_development_version():
    records = _registry(_record("2027.1.10", "2027-01-10", "2.1.0", "4.1.0-dev.1"))
    assert _audit(records, _histories(output=["4.1.0-dev.1"])) == [
        "release 2027.1.10: output contract version 4.1.0-dev.1 is not a "
        "frozen version in the version history"
    ]


def test_the_map_never_goes_backwards():
    records = _registry(
        _record("2027.1.10", "2027-01-10", "2.1.0", "4.0.1"),
        _record("2027.3.1", "2027-03-01", "2.1.0", "4.0.0"),
    )
    assert _audit(records) == [
        "output contract goes backwards: 2027.1.10 ships 4.0.1, 2027.3.1 ships 4.0.0",
        "latest release 2027.3.1 ships output contract version 4.0.0, but the "
        "last frozen version is 4.0.1",
    ]


def test_the_latest_release_ships_the_last_frozen_version():
    records = _registry(_record("2027.1.10", "2027-01-10", "2.1.0", "4.0.0"))
    assert _audit(records) == [
        "latest release 2027.1.10 ships output contract version 4.0.0, but the "
        "last frozen version is 4.0.1"
    ]


def test_the_map_needs_the_last_release_without_contracts():
    records = [_record("2027.1.10", "2027-01-10", "2.1.0", "4.0.1")]
    assert _audit(records) == [
        "registry has no release '2026.6.5' to date the start of the release map"
    ]


def test_a_version_frozen_after_the_map_must_ship_in_a_release():
    assert _audit(_registry(), _histories(output=["4.1.0"])) == [
        "output contract version 4.1.0 is frozen but no release ships it: freeze "
        "a version only in the release PR, with the registry entry naming it; "
        "between releases use MAJOR.MINOR.PATCH-dev.N"
    ]


def test_the_release_pr_freezes_and_names_the_version_together():
    records = _registry(_record("2027.1.10", "2027-01-10", "2.1.0", "4.1.0"))
    assert _audit(records, _histories(output=["4.1.0"])) == []


def test_a_development_version_needs_no_release():
    assert _audit(_registry(), _histories(output=["4.1.0-dev.1"])) == []


def test_releases_and_first_releases_follow_the_registry(monkeypatch):
    records = _registry(
        _record("2027.1.10", "2027-01-10", "2.1.0", "4.0.1"),
        _record("2027.3.1", "2027-03-01", "2.1.0", "4.1.0"),
    )
    monkeypatch.setattr(contracts, "list_model_versions", lambda: records)
    assert [rel["supy_release"] for rel in contracts.get_contract_releases()] == [
        "2027.1.10",
        "2027.3.1",
    ]
    assert contracts.get_contract_first_releases("forcing") == {"2.1.0": "2027.1.10"}
    assert contracts.get_contract_first_releases("output") == {
        "4.0.1": "2027.1.10",
        "4.1.0": "2027.3.1",
    }


def _raw_record():
    raw = dict(_model_registry._load_raw()["versions"][0])
    raw.pop("forcing_contract_version", None)
    raw.pop("output_contract_version", None)
    return raw


def test_registry_reads_contract_versions_and_leaves_them_optional():
    raw = _raw_record()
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
    with pytest.raises(ValueError, match="output_contract_version"):
        _validate({**_raw_record(), "output_contract_version": bad})
