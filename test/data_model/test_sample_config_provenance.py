"""Every site parameter in the shipped sample configuration states its provenance (gh#2323).

Under ``sites[0].properties`` (STEBBS blocks excluded), each ``{value: ...}``
leaf and each profile block carries either:

- no ``ref`` when it is a ``-999`` disabled sentinel, or
- a ``ref`` in one of four explicit forms:
  1. a SUEWS-database record (``ID`` matching ``records/...``, optional
     ``DOI`` when published, and an ASCII ``desc`` giving the publication
     locator or noting that the database record is unreferenced),
  2. a direct literature citation (valid ``DOI``, no ``ID``, and an ASCII
     ``desc`` naming the article and table/section),
  3. a morphological derivation (no ``ID``/``DOI``, ``desc`` starting with
     ``Derived from site morphology: ``), or
  4. an explicit unreferenced placeholder (no ``ID``/``DOI``, ``desc``
     starting with ``Unreferenced: ``).

Start-of-run values under ``sites[0].initial_states`` carry no ``ref``.
Container-level ``ref`` annotations on grouping blocks (such as ``properties``,
``conductance``, and ``land_cover``) are outside leaf/profile validation and
left unchanged.
A few site fields are plain values in the schema, with no ``ref`` slot; they
are listed in ``PLAIN_FIELDS`` so that a new plain value is noticed rather
than skipped.
"""

from __future__ import annotations

import math
import re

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
RECORD_ID_RE = re.compile(r"^records/[a-z0-9_./-]+$")
DOI_RE = re.compile(r"^10\.\d{4,9}/\S+$")


def _is_minus999_sentinel(val) -> bool:
    if isinstance(val, dict):
        return bool(val) and all(_is_minus999_sentinel(v) for v in val.values())
    if isinstance(val, list):
        return bool(val) and all(_is_minus999_sentinel(v) for v in val)
    if isinstance(val, (int, float)) and not isinstance(val, bool):
        return math.isclose(float(val), -999.0, abs_tol=1e-9)
    return False


def _check_ref(ref, val, path: str, problems: list[str]) -> None:
    if path.startswith("sites[0].initial_states.") or _is_minus999_sentinel(val):
        if ref is not None:
            problems.append(f"{path}: initial states and -999 sentinels must omit ref")
        return

    if not isinstance(ref, dict):
        problems.append(f"{path}: missing ref mapping")
        return

    desc = str(ref.get("desc") or "").strip()
    if not desc:
        problems.append(f"{path}: empty ref.desc")
    elif not desc.isascii():
        problems.append(f"{path}: non-ASCII ref.desc")
    elif "gh#" in desc.lower():
        problems.append(f"{path}: internal issue tag in ref.desc: {desc!r}")
    else:
        _check_ref_identifiers(ref, desc, path, problems)


def _check_ref_identifiers(
    ref: dict, desc: str, path: str, problems: list[str]
) -> None:
    ref_id = ref.get("ID")
    doi = ref.get("DOI")

    if ref_id is not None:
        if not isinstance(ref_id, str) or not RECORD_ID_RE.match(ref_id):
            problems.append(
                f"{path}: ref.ID must be a canonical SUEWS-database record path "
                f"(records/...), got {ref_id!r}"
            )
        if doi is not None and (not isinstance(doi, str) or not DOI_RE.match(doi)):
            problems.append(f"{path}: invalid DOI {doi!r}")
        if desc.startswith(("Derived from site morphology: ", "Unreferenced: ")):
            problems.append(
                f"{path}: ref.ID must not be paired with an unreferenced/derived "
                f"prefix, got {desc!r}"
            )
    elif doi is not None:
        if not isinstance(doi, str) or not DOI_RE.match(doi):
            problems.append(f"{path}: invalid DOI {doi!r}")
        if desc.startswith(("Derived from site morphology: ", "Unreferenced: ")):
            problems.append(
                f"{path}: ref.DOI must not be paired with an unreferenced/derived "
                f"prefix, got {desc!r}"
            )
    elif not desc.startswith(("Derived from site morphology: ", "Unreferenced: ")):
        problems.append(
            f"{path}: ref without ID or DOI must start with "
            f"'Derived from site morphology: ' or 'Unreferenced: ', got {desc!r}"
        )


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
        _check_ref(node.get("ref"), node["value"], path, problems)
        return
    if keys and keys <= PROFILE_KEYS:
        val = {k: node[k] for k in sorted(keys)}
        _check_ref(node.get("ref"), val, path, problems)
        return
    for key, child in node.items():
        if key == "ref" or key in NOT_YET_COVERED:
            continue
        _collect_refs(child, f"{path}.{key}", problems, plain)


def test_every_site_value_has_a_valid_reference():
    """Every active site parameter in the sample carries a valid structured ref."""
    text = (trv_supy_module / "sample_data" / "sample_config.yml").read_text(
        encoding="utf-8"
    )
    sites = yaml.safe_load(text)["sites"]
    problems: list[str] = []
    plain: list[str] = []
    _collect_refs(sites, "sites", problems, plain)
    assert not problems, f"{len(problems)} sample ref problems, e.g. {problems[:10]}"
    assert set(plain) == PLAIN_FIELDS
