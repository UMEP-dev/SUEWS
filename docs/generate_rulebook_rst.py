#!/usr/bin/env python3
"""Render the tracked validation rulebook from the unified rule catalogue.

The page lists every rule in ``RulesRegistry.catalogue()``: the static
entries of ``STATIC_RULE_CATALOGUE`` and the check functions registered with
``RulesRegistry.add_rule``. Rules are grouped by configuration section in
YAML order. Each entry shows the rule's declared metadata and the blocking
behaviour and verdict derived from it with the validator's own policy
functions, so the page cannot drift from what the validator does.

Run ``python docs/generate_rulebook_rst.py`` to rewrite the page and
``python docs/generate_rulebook_rst.py --check`` to verify that the tracked
copy is current.
"""

from __future__ import annotations

import argparse
from collections.abc import Callable, Iterable, Mapping
import inspect
from pathlib import Path
import re
import sys
import textwrap

from supy.data_model.validation.catalogue import (
    CANONICAL_BLOCKING_TABLE,
    DEFAULT_RULE_ORDER,
    RuleMetadata,
    RulesRegistry,
    compute_rule_verdict,
    resolve_rule_execution_order,
)
from supy.data_model.validation.problem_codes import (
    CHECK_PASSED,
    PROBLEM_CODES,
    SHARED_EXECUTION_CODES,
)

PROJECT_ROOT = Path(__file__).resolve().parents[1]
REFERENCE_PATH = PROJECT_ROOT / "docs/source/inputs/yaml/rulebook.rst"
GENERATOR = "docs/generate_rulebook_rst.py"

# Only rules shipped with SuPy belong on the page; a rule registered by a test
# or a downstream extension must not leak into the published reference.
_RULE_MODULE_PREFIX = "supy.data_model.validation."

_PROFILES = ("public", "dev")

# Configuration sections in top-to-bottom SUEWS YAML order.
_SECTION_WHOLE = "Whole configuration"
_SECTION_CONTROL = "``model.control``"
_SECTION_PHYSICS = "``model.physics``"
_SECTION_SITE_PROPS = "``sites[*].properties``"
_SECTION_LAND_COVER = "``sites[*].properties.land_cover``"
_SECTION_IRRIGATION = "``sites[*].properties.irrigation``"
_SECTION_VERTICAL_LAYERS = "``sites[*].properties.vertical_layers``"
_SECTION_BUILDING_STEBBS = (
    "``sites[*].properties.building_archetype`` and ``stebbs``"
)
_SECTION_INITIAL_STATES = "``sites[*].initial_states``"
_SECTION_DIAGNOSTICS = "Entry and validator diagnostics"

_SECTION_ORDER: tuple[str, ...] = (
    _SECTION_WHOLE,
    _SECTION_CONTROL,
    _SECTION_PHYSICS,
    _SECTION_SITE_PROPS,
    _SECTION_LAND_COVER,
    _SECTION_IRRIGATION,
    _SECTION_VERTICAL_LAYERS,
    _SECTION_BUILDING_STEBBS,
    _SECTION_INITIAL_STATES,
    _SECTION_DIAGNOSTICS,
)

_BLOCKING_CLASS_MEANINGS = {
    "invariant": "Configurations that would crash or invalidate a run.",
    "experimental_feature": "Use of an experimental scheme.",
    "inactive_scheme": "Parameters of a scheme that is switched off.",
    "advisory": "Scientific guidance.",
}

_VERDICT_MEANINGS = (
    ("auto_fix", "a unique, non-physics, non-destructive fix the validator may apply"),
    (
        "suggest",
        "a unique fix that changes physics or removes values, applied only with consent",
    ),
    ("choose", "several possible fixes; the user chooses one"),
    (
        "needs_input",
        "a blocking finding with no automatic fix; the user must edit the configuration",
    ),
    ("notice", "a non-blocking finding with no automatic fix"),
    ("incomplete", "the rule could not finish; always blocks"),
)

_NUMPY_SECTION = re.compile(r"^(?P<title>[A-Z][A-Za-z ]+)\n-{3,}$", re.MULTILINE)
_SINGLE_BACKTICK = re.compile(r"(?<![`:\w])`(?!`)([^`\n]+)`(?![`_])")


def _heading(title: str, marker: str) -> list[str]:
    return [title, marker * len(title), ""]


def _label(rule_id: str) -> str:
    return f"validation-rule-{rule_id.replace('_', '-')}"


def _literal_list(values: Iterable[str]) -> str:
    items = [f"``{value}``" for value in values]
    return ", ".join(items) if items else "none"


def _yes_no(flag: bool) -> str:
    return "yes" if flag else "no"


def _shipped_rule_functions() -> dict[str, Callable]:
    return {
        rule_id: fn
        for rule_id, fn in RulesRegistry.rules.items()
        if getattr(fn, "__module__", "").startswith(_RULE_MODULE_PREFIX)
    }


def _catalogue() -> dict[str, RuleMetadata]:
    functions = _shipped_rule_functions()
    return {
        rule_id: meta
        for rule_id, meta in RulesRegistry.catalogue().items()
        if rule_id in functions or rule_id not in RulesRegistry.rules
    }


def _docstring_text(fn: Callable) -> str:
    """Return the description and Notes sections of a NumPy docstring."""
    doc = inspect.cleandoc(fn.__doc__ or "")
    matches = list(_NUMPY_SECTION.finditer(doc))
    description = doc[: matches[0].start()] if matches else doc
    parts = [description.strip()]
    for index, match in enumerate(matches):
        if match.group("title") != "Notes":
            continue
        end = matches[index + 1].start() if index + 1 < len(matches) else len(doc)
        parts.append(doc[match.end() : end].strip())
    return "\n\n".join(part for part in parts if part)


def _description(
    rule_id: str, meta: RuleMetadata, functions: Mapping[str, Callable]
) -> str:
    text = textwrap.fill(" ".join(meta.description.split()), width=79)
    if not text and rule_id in functions:
        text = _docstring_text(functions[rule_id])
    if not text:
        raise ValueError(f"rule {rule_id!r} has neither a description nor a docstring")
    # Sphinx is configured with ``default_role = "any"`` and ``nitpicky``, so a
    # single-backtick span would become an unresolved cross-reference.
    return _SINGLE_BACKTICK.sub(r"``\1``", text)


def _verdict(meta: RuleMetadata, profile: str) -> str | None:
    status = "incomplete" if meta.kind == "diagnostic" and not meta.codes else "completed"
    return compute_rule_verdict(
        status=status,
        has_issue=True,
        fix=meta.fix,
        physics=meta.physics,
        destructive=meta.destructive,
        blocks=meta.blocks(profile),
    )


def _per_profile(values: Mapping[str, str]) -> str:
    if len(set(values.values())) == 1:
        return f"{next(iter(values.values()))} (all profiles)"
    return "; ".join(f"{value} in ``{profile}``" for profile, value in values.items())


def _format_codes(meta: RuleMetadata) -> str:
    if meta.codes:
        return _literal_list(meta.codes)
    if meta.kind == "diagnostic":
        return "none (shared execution codes only)"
    return "none"


def _render_rule(
    rule_id: str, meta: RuleMetadata, functions: Mapping[str, Callable]
) -> list[str]:
    blocks = {p: _yes_no(meta.blocks(p)) for p in _PROFILES}
    verdicts = {p: f"``{_verdict(meta, p)}``" for p in _PROFILES}
    # A rule without a fix reports needs_input or notice depending on whether
    # its errors block; a fix rule's verdict follows from the fix alone.
    verdict_label = (
        "Verdict on an error" if meta.fix == "none" else "Verdict on a finding"
    )
    depends = ", ".join(f":ref:`{dep} <{_label(dep)}>`" for dep in meta.depends_on)
    lines = [f".. _{_label(rule_id)}:", ""]
    lines.extend(_heading(f"``{rule_id}``", "~"))
    lines.extend(_description(rule_id, meta, functions).splitlines())
    lines.extend([
        "",
        f":Category: ``{meta.category}``",
        f":Kind: ``{meta.kind}``",
        f":Blocking class: ``{meta.blocking_class}``",
        f":Problem codes: {_format_codes(meta)}",
        f":Errors block: {_per_profile(blocks)}",
        f":Fix: ``{meta.fix}``",
        f":{verdict_label}: {_per_profile(verdicts)}",
    ])
    if meta.fix != "none":
        lines.extend([
            f":Changes physics: {_yes_no(meta.physics)}",
            f":Removes values: {_yes_no(meta.destructive)}",
            f":Needs consent: {_yes_no(meta.requires_consent())}",
        ])
    lines.extend([
        f":Applies when: {meta.when_description}",
        f":Readiness level: ``{meta.level}``",
        f":Reads: {_literal_list(meta.reads)}",
    ])
    if meta.writes:
        lines.append(f":Writes: {_literal_list(meta.writes)}")
    lines.append(f":Runs after: {depends or 'none'}")
    if rule_id in functions:
        fn = functions[rule_id]
        lines.append(f":Implementation: ``{fn.__module__}.{fn.__qualname__}``")
    lines.append("")
    return lines


def _matches_path(path: str, prefix: str) -> bool:
    return path == prefix or path.startswith(prefix + ".")


def _site_subpath(path: str) -> str:
    """Strip a leading ``sites`` / ``sites.*`` / ``sites[i]`` prefix when present."""
    for prefix in ("sites.*.", "sites[*].", "sites."):
        if path.startswith(prefix):
            return path[len(prefix) :]
    if path.startswith("sites[") and "]." in path:
        return path.split("].", 1)[1]
    return ""


_SITE_WRITE_SECTIONS: tuple[tuple[tuple[str, ...], str], ...] = (
    (("properties.building_archetype", "properties.stebbs"), _SECTION_BUILDING_STEBBS),
    (("properties.land_cover",), _SECTION_LAND_COVER),
    (("properties.irrigation",), _SECTION_IRRIGATION),
    (("properties.vertical_layers",), _SECTION_VERTICAL_LAYERS),
)

_SITE_READ_SECTIONS: tuple[tuple[tuple[str, ...], str], ...] = (
    (("properties.irrigation",), _SECTION_IRRIGATION),
    (("properties.z",), _SECTION_SITE_PROPS),
    (("properties.building_archetype", "properties.stebbs"), _SECTION_BUILDING_STEBBS),
)

_SITE_FALLBACK_READ_SECTIONS: tuple[tuple[tuple[str, ...], str], ...] = (
    (("properties.land_cover",), _SECTION_LAND_COVER),
    (("properties.vertical_layers",), _SECTION_VERTICAL_LAYERS),
    (("initial_states",), _SECTION_INITIAL_STATES),
    (("properties",), _SECTION_SITE_PROPS),
)


def _match_any(paths: Iterable[str], prefixes: tuple[str, ...]) -> bool:
    return any(_matches_path(p, prefix) for p in paths for prefix in prefixes)


def _match_all(paths: Iterable[str], prefixes: tuple[str, ...]) -> bool:
    items = tuple(paths)
    return bool(items) and all(
        any(_matches_path(p, prefix) for prefix in prefixes) for p in items
    )


def _section_from_writes(meta: RuleMetadata) -> str:
    sub_writes = tuple(_site_subpath(p) for p in meta.writes)
    if _match_any(sub_writes, ("initial_states",)):
        return _SECTION_INITIAL_STATES
    for prefixes, section in _SITE_WRITE_SECTIONS:
        if _match_all(sub_writes, prefixes):
            return section
    if meta.category == "MODEL_OPTIONS" and _match_any(meta.reads, ("model.physics",)):
        return _SECTION_PHYSICS
    if _match_any(sub_writes, ("properties",)):
        return _SECTION_SITE_PROPS
    if _match_any(meta.writes, ("model.control",)):
        return _SECTION_CONTROL
    return _SECTION_PHYSICS if _match_any(meta.writes, ("model.physics",)) else _SECTION_WHOLE


def _section_from_reads(meta: RuleMetadata) -> str:
    reads = meta.reads
    sub_reads = tuple(_site_subpath(p) for p in reads)
    candidates: tuple[tuple[bool, str], ...] = (
        (
            _match_any(reads, ("model.control.forcing", "model.control.output"))
            or _match_all(reads, ("model.control",)),
            _SECTION_CONTROL,
        ),
        (_match_all(reads, ("model.physics",)), _SECTION_PHYSICS),
        *(
            (_match_any(sub_reads, prefixes), section)
            for prefixes, section in _SITE_READ_SECTIONS
        ),
        (
            _match_any(sub_reads, ("initial_states",))
            and not _match_any(reads, ("model.physics",)),
            _SECTION_INITIAL_STATES,
        ),
        (
            bool(reads) and reads[0] == "model.physics" and meta.category == "MODEL_OPTIONS",
            _SECTION_PHYSICS,
        ),
        *(
            (_match_any(sub_reads, prefixes), section)
            for prefixes, section in _SITE_FALLBACK_READ_SECTIONS
        ),
        (_match_any(reads, ("model.control",)), _SECTION_CONTROL),
        (_match_any(reads, ("model.physics",)), _SECTION_PHYSICS),
    )
    return next((section for matched, section in candidates if matched), _SECTION_WHOLE)


def _section_for_rule(meta: RuleMetadata) -> str:
    """Derive a rule's YAML configuration section from its declared footprint."""
    if meta.kind == "diagnostic":
        return _SECTION_DIAGNOSTICS
    if set(meta.reads) == {"model", "sites"} or (not meta.reads and not meta.writes):
        return _SECTION_WHOLE
    return _section_from_writes(meta) if meta.writes else _section_from_reads(meta)


def _grouped(catalogue: Mapping[str, RuleMetadata]) -> list[tuple[str, list[str]]]:
    buckets: dict[str, list[str]] = {section: [] for section in _SECTION_ORDER}
    for rule_id, meta in catalogue.items():
        section = _section_for_rule(meta)
        buckets[section].append(rule_id)

    groups: list[tuple[str, list[str]]] = []
    for section in _SECTION_ORDER:
        bucket = buckets[section]
        if not bucket:
            continue
        ordered = resolve_rule_execution_order(
            catalogue, preferred_order=DEFAULT_RULE_ORDER, rule_ids=bucket
        )
        groups.append((section, list(ordered)))

    placed = [rule_id for _, rule_ids in groups for rule_id in rule_ids]
    if sorted(placed) != sorted(catalogue):
        missing = sorted(set(catalogue) - set(placed))
        raise ValueError(f"rules not placed in any rulebook section: {missing}")
    return groups


def _render_policy_tables() -> list[str]:
    lines = [
        ".. list-table:: Blocking classes",
        "   :header-rows: 1",
        "   :widths: 22 48 15 15",
        "",
        "   * - Class",
        "     - Covers",
        "     - Blocks in ``public``",
        "     - Blocks in ``dev``",
    ]
    for blocking_class, by_profile in CANONICAL_BLOCKING_TABLE.items():
        lines.extend([
            f"   * - ``{blocking_class}``",
            f"     - {_BLOCKING_CLASS_MEANINGS[blocking_class]}",
            f"     - {_yes_no(by_profile['public'])}",
            f"     - {_yes_no(by_profile['dev'])}",
        ])
    lines.extend(["", "Verdicts:", ""])
    lines.extend(
        f"- ``{verdict}``: {meaning}." for verdict, meaning in _VERDICT_MEANINGS
    )
    lines.append("")
    return lines


def _render_summary(
    groups: list[tuple[str, list[str]]], catalogue: Mapping[str, RuleMetadata]
) -> list[str]:
    lines = [
        ".. list-table:: All rules",
        "   :header-rows: 1",
        "   :widths: 26 28 16 18 12",
        "   :class: rulebook-table",
        "",
        "   * - Rule",
        "     - Section",
        "     - Category",
        "     - Blocking class",
        "     - Fix",
    ]
    for section, rule_ids in groups:
        for rule_id in rule_ids:
            meta = catalogue[rule_id]
            lines.extend([
                f"   * - :ref:`{rule_id} <{_label(rule_id)}>`",
                f"     - {section}",
                f"     - ``{meta.category}``",
                f"     - ``{meta.blocking_class}``",
                f"     - ``{meta.fix}``",
            ])
    lines.append("")
    return lines


def _render_problem_codes_glossary(
    catalogue: Mapping[str, RuleMetadata],
) -> list[str]:
    owners: dict[str, list[str]] = {code: [] for code in PROBLEM_CODES}
    for rule_id, meta in sorted(catalogue.items()):
        for code in meta.codes:
            owners.setdefault(code, []).append(rule_id)

    lines = [
        ".. _validation-problem-codes:",
        "",
        *_heading("Problem codes", "-"),
        "Every finding emitted by the validator carries a lowercase",
        "``domain.problem`` code from the frozen ``PROBLEM_CODES`` table.",
        "Shared execution codes (``validator.rule_failed`` and",
        "``validator.rule_skipped``) may be emitted for any rule and are",
        "omitted from individual rule entries above.",
        "",
        ".. list-table:: Problem codes",
        "   :header-rows: 1",
        "   :widths: 28 44 28",
        "   :class: rulebook-table",
        "",
        "   * - Code",
        "     - Meaning",
        "     - Reported by",
    ]
    for code in sorted(PROBLEM_CODES):
        meaning = _SINGLE_BACKTICK.sub(r"``\1``", " ".join(PROBLEM_CODES[code].split()))
        if code in SHARED_EXECUTION_CODES:
            reported_by = "any rule (shared execution code)"
        elif code == CHECK_PASSED:
            reported_by = "any rule (passing check marker)"
        else:
            rule_refs = [f":ref:`{rid} <{_label(rid)}>`" for rid in sorted(owners[code])]
            reported_by = ", ".join(rule_refs) if rule_refs else "none"
        lines.extend([
            f"   * - ``{code}``",
            f"     - {meaning}",
            f"     - {reported_by}",
        ])
    lines.append("")
    return lines


def render_rulebook() -> str:
    """Return the complete deterministic RST rulebook page."""
    catalogue = _catalogue()
    functions = _shipped_rule_functions()
    groups = _grouped(catalogue)
    lines = [
        ":doc-source: generated",
        f":doc-generator: {GENERATOR}",
        ":tocdepth: 2",
        "",
        ".. _validation_rulebook:",
        "",
        "Validation rulebook",
        "===================",
        "",
        f"This page lists all {len(catalogue)} rules in the validator's rule catalogue,",
        "generated from the rule metadata and rule docstrings in SuPy. For how to run",
        "the validator and read its report, see :ref:`validation`. Every finding",
        "emitted by the validator carries one of these rule identifiers together with",
        "a lowercase ``domain.problem`` code listed in :ref:`Problem codes <validation-problem-codes>`.",
        "",
    ]
    lines.extend(_heading("Reading the rulebook", "-"))
    lines.extend([
        "Rules are grouped below by configuration section, and each rule",
        "declares a *blocking class*. Only findings reported as errors can",
        "block. An error blocks when the rule's class blocks in the validation",
        "profile (``suews validate --mode public`` or ``--mode dev``);",
        "otherwise it is reported as a warning. Separately, any finding whose",
        "verdict is ``needs_input`` or ``incomplete`` stops the configuration",
        "from being reported as runnable.",
        "",
    ])
    lines.extend(_render_policy_tables())
    lines.extend([
        "A rule's *fix* is ``none`` (no automatic fix), ``unique`` (one correct",
        "fix) or ``multiple`` (several possible fixes). Together with whether the",
        "fix changes physics or removes values, and whether the finding blocks,",
        "it determines the verdict reported for a finding. Fixes that need",
        "consent are applied only with ``suews validate --science-fixes apply``.",
        "",
        "*Readiness level* is ``config_runnable`` for rules that decide whether",
        "the configuration itself can run, and ``run_ready`` for rules that also",
        "need the forcing data and run-time environment. *Reads* and *Writes* are",
        "the configuration paths a rule inspects and may change (``*`` matches any",
        "site); *Runs after* lists the rules whose results it depends on.",
        "",
        "*Kind* distinguishes scheduled ``check`` rules (evaluated on every run",
        "where applicable) from event-driven ``diagnostic`` entries (emitted only",
        "when an entry, intake, model-input, or planner condition occurs, such as",
        "a missing file or a conflicting fix). *Problem codes* lists each rule's",
        "own domain problem codes; any rule may also report the shared execution",
        "codes ``validator.rule_failed`` or ``validator.rule_skipped``.",
        "",
        "These fields state each rule's declared policy in the catalogue.",
        "Built-in structural, forcing, model-compatibility, and scientific fix",
        "checks set the verdict of their own findings, which can differ for an",
        "individual finding; for example, a scientific fix that was applied is",
        "reported as an applied update. The description of each rule says what",
        "it reports.",
        "",
    ])
    lines.extend(_heading("Rule summary", "-"))
    lines.extend(_render_summary(groups, catalogue))
    for title, rule_ids in groups:
        lines.extend(_heading(title, "-"))
        for rule_id in rule_ids:
            lines.extend(_render_rule(rule_id, catalogue[rule_id], functions))
    lines.extend(_render_problem_codes_glossary(catalogue))
    return "\n".join(lines).rstrip() + "\n"


def main(argv: list[str] | None = None) -> int:
    """Write the rulebook or verify that the tracked copy is current."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--check",
        action="store_true",
        help="exit 1 if the tracked rulebook differs from the catalogue",
    )
    args = parser.parse_args(argv)
    rendered = render_rulebook()
    if args.check:
        if (
            not REFERENCE_PATH.is_file()
            or REFERENCE_PATH.read_text(encoding="utf-8") != rendered
        ):
            print(
                f"stale validation rulebook: {REFERENCE_PATH}; run python {GENERATOR}",
                file=sys.stderr,
            )
            return 1
    else:
        REFERENCE_PATH.write_text(rendered, encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
