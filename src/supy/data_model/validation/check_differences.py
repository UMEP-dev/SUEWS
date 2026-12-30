"""List where the rules of ``rule_check`` and the present checks differ on a file.

Only the hidden option ``--list-rule-check-differences`` of ``suews validate --dry-run``
imports this module, until the rules take over from the present checks. The present
report decides; nothing here changes it. A finding of the present check that no rule
stands beside is counted, not compared.
"""

from __future__ import annotations

from collections.abc import Collection, Container, Iterator, Mapping, Sequence
from pathlib import Path
import re
from typing import Any, NamedTuple

from .rule_check import check_config

__all__ = ["STANDS_BESIDE", "Difference", "compare", "list_differences"]

#: The present rule that each rule stands beside, and what its message says there
#: (a regular expression), as one present rule can say several things.
STANDS_BESIDE: Mapping[str, tuple[str, str]] = {
    "roughness_length_below_displacement": ("roughness_length_order", ""),
    "computed_roughness_not_zero": ("macdonald_roughness_length", ""),
    "forcing_height_above_given_roughness": ("forcing_height_above_roughness", ""),
    "forcing_height_above_computed_roughness": (
        "forcing_height_above_computed_roughness",
        "",
    ),
    # The present rule says one of these two things at most: they share their words.
    "forcing_height_above_canopy": ("forcing_height", r"must (be greater than|exceed)"),
    "forcing_height_above_mean_building": (
        "forcing_height",
        r"must (be greater than|exceed)",
    ),
    "forcing_height_low_for_mean_building": ("forcing_height", r"minimum \(\S+ mean"),
    "forcing_height_low_for_tallest_building": (
        "forcing_height",
        r"minimum \(\S+ max",
    ),
    "forcing_height_high_for_mean_building": ("forcing_height", r"maximum \(\S+ mean"),
    "land_cover_sum": (
        "land_cover",
        r"^(Surface fractions sum to|All surface fractions are zero)",
    ),
    "hf08_needs_canopy": ("forced_rsl_canopy", ""),
    "vg00_suits_buildings": ("heat_roughness_without_buildings", ""),
    "spartacus_needs_facet_storage_heat": (
        "option_dependencies",
        "not supported with SPARTACUS",
    ),
    "layer_heights_rise": (
        "spartacus_geometry",
        r"height\[\d+\] \(\S+\) must be above",
    ),
    "layer_not_overfull": ("spartacus_geometry", r"veg_frac\[\d+\] \(\S+\) exceeds 1"),
}

_SAYS = {"ERROR": "cannot run", "WARNING": "doubt"}


class Difference(NamedTuple):
    """What the two checks say about one subject where they do not say the same.

    ``about`` is a rule at a site, or the path of a value that the new check misses or
    cannot use. ``present`` and ``new`` are ``cannot run``, ``doubt`` or ``nothing``.
    ``message`` is that of the new check, or of the present one if the new has none.
    """

    about: str
    present: str
    new: str
    message: str


def list_differences(
    file: str | Path,
    findings: Sequence[Mapping[str, Any]],
    evaluations: Sequence[Mapping[str, Any]],
) -> list[str]:
    """Return the differences on *file* as lines, and then a count.

    *findings* and *evaluations* are those of the present report. The rules read the
    file as it is written; an older one is converted first, as ``suews validate`` does.
    """
    from ...util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
        YamlUpgradeError,
        decode_yaml_bytes,
        load_yaml_bounded,
        to_current_schema,
    )

    judged = {e["rule_id"] for e in evaluations if e["status"] == "completed"}
    if not judged.intersection(rule for rule, _ in STANDS_BESIDE.values()):
        return ["nothing compared: the present check stopped before its rules"]
    written = load_yaml_bounded(decode_yaml_bytes(Path(file).read_bytes()))
    try:
        document = to_current_schema(written).document
    except YamlUpgradeError as exc:
        return [f"nothing compared: {' '.join(str(exc).split())}"]
    differences, not_compared = compare(document, findings, judged)
    return [
        *(
            f"{d.about}: present {d.present}, new {d.new} ({' '.join(d.message.split())})"
            for d in differences
        ),
        f"differences: {len(differences)}; other findings of the present check, "
        f"not compared: {not_compared}",
    ]


def compare(
    document: Mapping[str, Any],
    findings: Sequence[Mapping[str, Any]],
    judged: Container[str],
) -> tuple[list[Difference], int]:
    """Compare the rules on *document* with what the present check found on it.

    A rule that one of the two checks holds back is left out. It waits for a value
    that is missing or wrong, and what the two say about such values is compared.

    Parameters
    ----------
    document : mapping
        The configuration, at the present schema version.
    findings : sequence of mapping
        The findings of the present report.
    judged : container of str
        The present rules that were judged to the end.

    Returns
    -------
    tuple
        The differences, and the number of present findings with nothing beside them.
    """
    report = check_config(document)
    held_back = {(h.rule, _site(path)) for h in report.not_checked for path in h.needs}
    new = {(f.rule, _site(*f.paths)): f for f in report.findings if f.rule}
    present = {
        (rule, site): finding
        for finding in findings
        for rule in _rules_beside(finding)
        for site in _sites_of(finding, rule, new)
    }

    found = []
    for rule, site in {**new, **present}:
        if {(rule, site), (rule, None)} & held_back or (
            site is None and any(rule == waiting for waiting, _ in held_back)
        ):
            continue
        old, now = present.get((rule, site)), new.get((rule, site))
        if not old and STANDS_BESIDE[rule][0] not in judged:
            continue
        if not now and any(
            {(other, site), (other, None)} & (held_back | set(new))
            for other, beside in STANDS_BESIDE.items()
            if beside == STANDS_BESIDE[rule]
        ):
            continue  # Another rule about the same words has the say here.
        found.append(
            Difference(
                rule if site is None else f"sites[{site}] {rule}",
                _SAYS[old["severity"]] if old else "nothing",
                now.gives if now else "nothing",
                now.message if now else old["message"],
            )
        )
    values = [f for f in report.findings if f.rule is None]
    for value in values:
        told = {f["severity"] for f in findings if _is_on(f, value.paths)}
        says = next((_SAYS[severity] for severity in _SAYS if severity in told), None)
        found.append(
            Difference(value.paths[0], says or "nothing", value.gives, value.message)
        )

    places = [path for value in values for path in value.paths]
    not_compared = sum(
        not (any(_rules_beside(f)) or _is_on(f, places)) for f in findings
    )
    return [d for d in found if d.present != d.new], not_compared


def _rules_beside(finding: Mapping[str, Any]) -> Iterator[str]:
    """Yield the rules that stand beside a present *finding*."""
    # The name of a site is the user's own text.
    message = re.sub(r"^Site '.*?': ", "", finding["message"])
    told_by = {finding["rule_id"], *finding.get("also_reported_by", ())}
    for rule, (beside, words) in STANDS_BESIDE.items():
        if beside in told_by and re.search(words, message):
            yield rule


def _sites_of(
    finding: Mapping[str, Any], rule: str, new: Collection[tuple[str, int | None]]
) -> list[int | None]:
    """Return the sites that a present *finding* is compared at.

    The present check gives no site where it says something about a method, once for
    all sites. It is then compared at every site where *rule* found the same.
    """
    if finding["site_index"] is not None:
        return [finding["site_index"]]
    return [site for name, site in new if name == rule] or [None]


def _is_on(finding: Mapping[str, Any], paths: Sequence[str]) -> bool:
    """Return whether a present *finding* is about the value at one of *paths*.

    Its place is that of the value or lies in it, as ``z.value`` does. A finding on a
    block around the value has to name the value.
    """
    place = finding["yaml_path"]
    if not place or finding["severity"] not in _SAYS:
        return False
    return any(
        _lies_in(place, path)
        or (
            _lies_in(path, place)
            and re.search(rf"\b{path.rpartition('.')[2]}\b", finding["message"])
        )
        for path in paths
    )


def _lies_in(place: str, block: str) -> bool:
    """Return whether *place* is *block* or a part of it."""
    return place == block or place.startswith((f"{block}.", f"{block}["))


def _site(*paths: str) -> int | None:
    """Return the index of the site that *paths* lie in, None if all are outside."""
    inside = re.search(r"^sites\[(\d+)\]", "\n".join(paths), re.MULTILINE)
    return int(inside[1]) if inside else None
