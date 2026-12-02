"""Every site value in the shipped sample configuration states its source (gh#2323).

Each ``{value: ...}`` leaf under ``sites`` carries a ``ref`` with a non-empty
``desc`` naming one of: a SUEWS-database record (matched against
``UMEP-dev/SUEWS-database`` at commit ``7492ea2``), a derivation from other
values in the file, an initial condition, a site-specific input, a ``-999``
disabled sentinel, or an explicit ``Unsourced`` placeholder stating its basis.
Explicit markers keep remaining gaps visible and searchable rather than silent.
Hourly, daily and weekly profiles, whose entries are bare numbers, carry one
ref on the profile block.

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
VALID_DESC_PREFIXES = (
    "SUEWS-database records/",
    "Derived (gh#2323):",
    "Initial condition (gh#2323):",
    "Site input (gh#2323):",
    "Sentinel (gh#2323):",
    "Unsourced (gh#2323):",
)


def _check_ref(ref, path: str, problems: list[str]) -> None:
    if not isinstance(ref, dict):
        problems.append(f"{path}: missing ref mapping")
        return
    desc = str(ref.get("desc") or "").strip()
    if not desc:
        problems.append(f"{path}: empty ref.desc")
        return
    if not desc.isascii():
        problems.append(f"{path}: non-ASCII ref.desc")
        return
    if not desc.startswith(VALID_DESC_PREFIXES):
        problems.append(f"{path}: unrecognised ref.desc prefix: {desc!r}")
        return
    if desc.startswith("SUEWS-database records/"):
        ref_id = str(ref.get("ID") or "").strip()
        if not ref_id:
            problems.append(f"{path}: SUEWS-database ref missing ID")
        elif ref_id == "unreferenced" and "gives no source" not in desc:
            problems.append(
                f"{path}: unreferenced SUEWS-database ref must state it gives no source"
            )
    elif ref.get("ID") or ref.get("DOI"):
        problems.append(f"{path}: non-database ref must not carry ID or DOI: {ref!r}")


def _collect_refs(node, path: str, problems: list[str], plain: list[str]) -> None:
    """Validate RefValue leaves and profile blocks, and collect plain values."""
    if isinstance(node, list):
        for idx, item in enumerate(node):
            _collect_refs(item, f"{path}[{idx}]", problems, plain)
        return
    if not isinstance(node, dict):
        plain.append(path)
        return
    keys = set(node) - {"ref"}
    if "value" in keys and keys == {"value"}:
        _check_ref(node.get("ref"), path, problems)
        return
    if keys and keys <= PROFILE_KEYS:
        _check_ref(node.get("ref"), path, problems)
        return
    for key, child in node.items():
        if key == "ref" or key in NOT_YET_COVERED:
            continue
        _collect_refs(child, f"{path}.{key}", problems, plain)


def test_every_site_value_has_a_reference():
    """No site value or profile in the sample is left without a stated source."""
    text = (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    sites = yaml.safe_load(text)["sites"]
    problems: list[str] = []
    plain: list[str] = []
    _collect_refs(sites, "sites", problems, plain)
    assert not problems, (
        f"{len(problems)} sample ref problems, e.g. {problems[:10]}"
    )
    assert set(plain) == PLAIN_FIELDS
