"""List where the rules of ``rule_check`` and the present checks differ on a file.

Only the hidden option ``--list-rule-check-differences`` of ``suews validate --dry-run``
imports this module, until the rules take over from the present checks. The present
report decides; nothing here changes it (``deciding_rules`` can). A finding of the
present check that no rule stands beside is counted, not compared.
"""

from __future__ import annotations

from collections.abc import Collection, Container, Iterator, Mapping, Sequence
from pathlib import Path
import re
from typing import Any, NamedTuple

from .applicability import canonical_switch_path
from .deciding_rules import STANDS_BESIDE, says, site_of
from .rule_binding import compile_rules
from .rule_check import check_config

__all__ = ["Difference", "compare", "list_differences"]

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
    if not judged.intersection(beside.rule for beside in STANDS_BESIDE.values()):
        return ["nothing compared: the present check stopped before its rules"]
    written = load_yaml_bounded(decode_yaml_bytes(Path(file).read_bytes()))
    try:
        document = to_current_schema(written).document
    except YamlUpgradeError as exc:
        return [f"nothing compared: {' '.join(str(exc).split())}"]
    facts = _facts_of_files(document, Path(file).parent)
    differences, not_compared = compare(document, findings, judged, facts)
    return [
        *(
            f"{d.about}: present {d.present}, new {d.new} ({' '.join(d.message.split())})"
            for d in differences
        ),
        f"differences: {len(differences)}; other findings of the present check, "
        f"not compared: {not_compared}",
    ]


def _facts_of_files(document: Mapping[str, Any], folder: Path) -> list[dict[str, Any]]:
    """Return the facts about each forcing file that *document* names and that is read."""
    from .forcing_facts import forcing_facts  # ruff: ignore[import-outside-top-level]
    from .pipeline import (  # ruff: ignore[import-outside-top-level]
        structure_checks as phase_a,
    )

    control = (document.get("model") or {}).get("control")
    _, named = phase_a._resolve_forcing_file_entry(control)
    named = phase_a._unwrap_ref(named)
    found = []
    for name in named if isinstance(named, list) else [named] if named else []:
        try:
            path = folder / name
            if path.is_file():
                df_forcing = phase_a._read_forcing_file(path)
                found.append(forcing_facts(df_forcing, path))
        except Exception:  # The present check says why.
            continue
    return found


def compare(
    document: Mapping[str, Any],
    findings: Sequence[Mapping[str, Any]],
    judged: Container[str],
    files: Sequence[Mapping[str, Any]] = (),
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
    files : sequence of mapping, optional
        The facts about each file that the configuration names.

    Returns
    -------
    tuple
        The differences, and the number of present findings with nothing beside them.
    """
    report = check_config(document)
    on_a_file = tuple(bound for bound in compile_rules() if bound.is_on_a_file)
    of_files = [check_config(document, rules=on_a_file, files=facts) for facts in files]
    held_back = {
        (h.rule, site_of(path)) for h in report.not_checked for path in h.needs
    }
    new = {
        (f.rule, site_of(*f.paths)): f
        for each in (report, *of_files)
        for f in each.findings
        if f.rule
    }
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
        if not old and STANDS_BESIDE[rule].rule not in judged:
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
    told_by = {finding["rule_id"], *finding.get("also_reported_by", ())}
    for rule, beside in STANDS_BESIDE.items():
        if beside.rule in told_by and says(finding["message"], beside.words):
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
    """Return whether a present *finding* is about the value at one of *paths*."""
    if finding["severity"] not in _SAYS:
        return False
    return is_on(finding["yaml_path"], finding["message"], paths)


def is_on(place: str | None, message: str, paths: Sequence[str]) -> bool:
    """Return whether what is said about *place* is about the value at one of *paths*.

    The place is that of the value or lies in it, as ``z.value`` does. What is said
    about a block around the value has to name the value. An option can have two names,
    such as ``snow`` and ``snow_use``.
    """
    written, place = place or "", canonical_switch_path(place or "")
    if place and any(_lies_in(written, path) for path in paths):
        return True  # A part of an option can have a name of its own, as ohm_inc_qf.
    return bool(place) and any(
        _lies_in(place, path)
        or (
            _lies_in(path, place)
            and re.search(rf"\b{re.escape(path.rpartition('.')[2])}\b", message)
        )
        for path in map(canonical_switch_path, paths)
    )


def _lies_in(place: str, block: str) -> bool:
    """Return whether *place* is *block* or a part of it."""
    return place == block or place.startswith((f"{block}.", f"{block}["))
