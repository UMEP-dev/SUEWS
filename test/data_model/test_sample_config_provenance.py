"""Every site value in the shipped sample configuration states its source (gh#2323).

Each ``{value: ...}`` leaf under ``sites`` carries a ``ref`` with a non-empty
``desc``: a SUEWS-database record, a derivation from other values in the file,
or an explicit "Unsourced" marker. A marker is allowed so that the gaps stay
visible and searchable rather than silent. Hourly, daily and weekly profiles,
whose entries are bare numbers, carry one ref on the profile block.

STEBBS (``properties.stebbs`` and ``properties.building_archetype``) is
inactive in the sample and is not yet covered. A few site fields are plain
values in the schema, with no ``ref`` slot; they are listed in
``PLAIN_FIELDS`` so that a new plain value is noticed rather than skipped.
"""

from __future__ import annotations

import pytest
import yaml

from supy._env import trv_supy_module  # ruff: ignore[import-private-name]

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]

NOT_YET_COVERED = ("stebbs", "building_archetype")
# Site fields the schema types as plain values, with no place for a ref.
PLAIN_FIELDS = {
    "sites[0].name",
    "sites[0].gridiv",
    "sites[0].properties.anthropogenic_emissions.heat.popdensnighttime",
    *(f"sites[0].initial_states.hdd_id[{idx}]" for idx in range(12)),
}
PROFILE_KEYS = {
    "working_day",
    "holiday",
    "monday",
    "tuesday",
    "wednesday",
    "thursday",
    "friday",
    "saturday",
    "sunday",
}


def _has_desc(ref) -> bool:
    return isinstance(ref, dict) and bool(str(ref.get("desc") or "").strip())


def _unreferenced(node, path: str, missing: list[str], plain: list[str]) -> None:
    """Collect RefValue leaves and profile blocks without a ref, and plain values."""
    if isinstance(node, list):
        for idx, item in enumerate(node):
            _unreferenced(item, f"{path}[{idx}]", missing, plain)
        return
    if not isinstance(node, dict):
        plain.append(path)
        return
    keys = set(node) - {"ref"}
    if "value" in keys and keys == {"value"}:
        if not _has_desc(node.get("ref")):
            missing.append(path)
        return
    if keys and keys <= PROFILE_KEYS:
        if not _has_desc(node.get("ref")):
            missing.append(path)
        return
    for key, child in node.items():
        if key == "ref" or key in NOT_YET_COVERED:
            continue
        _unreferenced(child, f"{path}.{key}", missing, plain)


def test_every_site_value_has_a_reference():
    """No site value or profile in the sample is left without a stated source."""
    text = (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    sites = yaml.safe_load(text)["sites"]
    missing: list[str] = []
    plain: list[str] = []
    _unreferenced(sites, "sites", missing, plain)
    assert not missing, (
        f"{len(missing)} sample values have no ref.desc, e.g. {missing[:10]}"
    )
    assert set(plain) == PLAIN_FIELDS
