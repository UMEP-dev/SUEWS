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
from types import UnionType
from typing import Annotated, Union, get_args, get_origin

from pydantic import BaseModel

from supy.data_model.core.config import SUEWSConfig
from supy.data_model.validation.catalogue import (
    CANONICAL_BLOCKING_TABLE,
    DEFAULT_RULE_ORDER,
    RuleMetadata,
    RulesRegistry,
    resolve_rule_execution_order,
)
from supy.data_model.validation.problem_codes import (
    CHECK_PASSED,
    PROBLEM_CODES,
    SHARED_EXECUTION_CODES,
)
from supy.data_model.validation.saved_state import saved_field

PROJECT_ROOT = Path(__file__).resolve().parents[1]
if str(PROJECT_ROOT / "docs") not in sys.path:
    sys.path.insert(0, str(PROJECT_ROOT / "docs"))
import rulebook_field_coverage  # ruff: ignore[module-import-not-at-top-of-file]

REFERENCE_PATH = PROJECT_ROOT / "docs/source/inputs/yaml/rulebook.rst"
RULEBOOK_DIR = PROJECT_ROOT / "docs/source/inputs/yaml/rulebook"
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
_SECTION_BUILDING_STEBBS = "``sites[*].properties.building_archetype`` and ``stebbs``"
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

_BLOCKING_CLASS_ORDER = {
    "invariant": 0,
    "experimental_feature": 1,
    "inactive_scheme": 2,
    "advisory": 3,
}

_BLOCKING_CLASS_LABELS = {
    "invariant": "Required",
    "experimental_feature": "Experimental",
    "inactive_scheme": "Inactive scheme",
    "advisory": "Advisory",
}

_BLOCKING_CLASS_BADGES = {
    "invariant": ":bdg-danger:`Required`",
    "experimental_feature": ":bdg-warning:`Experimental`",
    "inactive_scheme": ":bdg-secondary:`Inactive scheme`",
    "advisory": ":bdg-info:`Advisory`",
}

_BLOCKING_CLASS_LINK_BADGES = {
    "invariant": (
        ":bdg-danger:`Required;"
        " Errors from this rule block both public and dev modes. Warnings do not.`"
    ),
    "experimental_feature": (
        ":bdg-warning:`Experimental; Errors block public mode and warn in dev mode.`"
    ),
    "inactive_scheme": (
        ":bdg-secondary:`Inactive scheme;"
        " Parameters of a disabled scheme, never blocks.`"
    ),
    "advisory": (
        ":bdg-info:`Advisory; Guidance only. Errors do not block either mode.`"
    ),
}

_BADGE_LEGEND: tuple[tuple[str, str, str], ...] = (
    (
        "auto-fix",
        ":bdg-success-line:`auto-fix`",
        "Can apply a unique, non-physics fix automatically. Check ``applied_fix`` in your report to confirm whether a change was written.",
    ),
    (
        "suggest",
        ":bdg-primary-line:`suggest`",
        "Can propose a fix that changes physics or removes values. Applied only when you ask for it: ``suews validate --accept`` applies the suggestions that you name, and ``--science-fixes apply`` applies them all. Check ``applied_fix`` in your report.",
    ),
    (
        "choose",
        ":bdg-secondary-line:`choose`",
        "Several possible fixes exist. Review the report and choose the setting manually.",
    ),
    (
        "run-ready",
        ":bdg-secondary-line:`run-ready`",
        "Also checks run-time inputs (forcing data, run period, restart files, or simulation backend), not just the YAML file.",
    ),
)

_BLOCKING_CLASS_MEANINGS = {
    "invariant": "Must hold in every mode; violations would crash or invalidate a run.",
    "experimental_feature": "Use of an experimental scheme.",
    "inactive_scheme": "Parameters of a scheme that is switched off.",
    "advisory": "Scientific guidance; never blocks a run.",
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


def _format_codes(meta: RuleMetadata) -> str:
    if meta.codes:
        return ", ".join(f":term:`{code}`" for code in meta.codes)
    if meta.kind == "diagnostic":
        return "none (shared execution codes only)"
    return "none"


def _unwrap_models(annotation: object) -> list[type[BaseModel]]:
    """Extract referenced Pydantic model classes from a field annotation."""
    if isinstance(annotation, type) and issubclass(annotation, BaseModel):
        # Unwrap RefValue[T] / FlexibleRefValue[T] generic wrappers via __pydantic_generic_metadata__.
        meta = getattr(annotation, "__pydantic_generic_metadata__", None) or {}
        if annotation.__name__.startswith((
            "RefValue",
            "FlexibleRefValue",
        )) and meta.get("args"):
            out: list[type[BaseModel]] = []
            for arg in meta["args"]:
                out.extend(_unwrap_models(arg))
            if out:
                return out
        return [annotation]
    origin = get_origin(annotation)
    if origin is Annotated:
        args = get_args(annotation)
        return _unwrap_models(args[0]) if args else []
    if origin in (Union, UnionType):
        out = []
        for arg in get_args(annotation):
            if arg is not type(None):
                out.extend(_unwrap_models(arg))
        return out
    if origin in (list, tuple, set, frozenset):
        out = []
        for arg in get_args(annotation):
            if arg is not Ellipsis:
                out.extend(_unwrap_models(arg))
        return out
    if origin is dict:
        args = get_args(annotation)
        return _unwrap_models(args[1]) if len(args) == 2 else []
    return []


def _resolve_config_anchor(path: str) -> tuple[str, str | None, bool] | None:
    """Resolve a dotted YAML path to ``(docstem, field, is_exact)`` in 4.8.

    Returns the exact ``(docstem, field, True)`` when the leaf maps to a unique
    ``.. input:option::`` anchor, ``(docstem, field, False)`` when falling back
    to the deepest unambiguous parent anchor (e.g. ``land_cover.*.<leaf>`` or
    renamed legacy names), or ``None`` if no segment resolves.
    """
    raw_parts = [part for part in path.split(".") if part]
    current: type[BaseModel] = SUEWSConfig
    last_exact: tuple[str, str | None] = (current.__name__.lower(), None)

    for idx, raw in enumerate(raw_parts):
        # Strip index suffix such as sites[0] or sites[*].
        seg = raw.split("[", 1)[0] if "[" in raw else raw
        if seg == "*":
            # Wildcard across a list/dict (e.g. sites.*) keeps current model;
            # wildcard across distinct fields (e.g. land_cover.*) stops at parent.
            if idx > 0 and current.__name__ == "LandCover":
                return (*last_exact, False)
            continue

        field_info = current.model_fields.get(seg)
        if field_info is None:
            return (*last_exact, False) if last_exact[1] is not None else None

        docstem = current.__name__.lower()
        last_exact = (docstem, seg)
        is_last = idx == len(raw_parts) - 1 or all(
            p in ("*", "[*]") for p in raw_parts[idx + 1 :]
        )
        if is_last:
            return (docstem, seg, True)

        sub_models = _unwrap_models(field_info.annotation)
        if len(sub_models) == 1:
            current = sub_models[0]
        elif sub_models:
            next_seg = raw_parts[idx + 1].split("[", 1)[0]
            matching = [m for m in sub_models if next_seg in m.model_fields]
            if len(matching) == 1:
                current = matching[0]
            else:
                return (*last_exact, False)
        else:
            return (*last_exact, False)

    return (*last_exact, False) if last_exact[1] is not None else None


def _display_path(path: str) -> str:
    """Normalise site wildcard notation to ``sites[*]`` for reader consistency."""
    return path.replace("sites.*.", "sites[*].").replace("sites.*", "sites[*]")


def _format_config_path(path: str) -> str:
    shown = _display_path(path)
    resolved = _resolve_config_anchor(path)
    if resolved is None:
        return f"``{shown}``"
    docstem, field, is_exact = resolved
    if is_exact and field is not None:
        return f":input:option:`{shown} <{docstem}.{field}>`"
    if field is not None:
        return f"``{shown}`` (see :input:option:`{field} <{docstem}.{field}>`)"
    return f"``{shown}`` (see :ref:`{docstem}`)"


def _format_config_paths(paths: Iterable[str]) -> str:
    items = [_format_config_path(path) for path in paths]
    return ", ".join(items) if items else "none"


#: Longest run of settings listed one by one for a single configuration block.
_MAX_LISTED_PER_BLOCK = 4


def _block_of(path: str) -> str:
    """Return the block a reader finds *path* under, or *path* for a lone scalar."""
    parts = path.split(".")
    depth = 4 if parts[:3] == ["sites", "*", "properties"] else 3
    return ".".join(parts[: depth if parts[0] == "sites" else 2])


def _format_read_settings(paths: Iterable[str]) -> str:
    """List the settings a rule reads, counting them where a block has many."""
    blocks: dict[str, list[str]] = {}
    for path in paths:
        blocks.setdefault(_block_of(path), []).append(path)
    items: list[str] = []
    for block, members in blocks.items():
        if len(members) <= _MAX_LISTED_PER_BLOCK:
            items.extend(map(_format_config_path, members))
        else:
            items.append(f"{_format_config_path(block)} ({len(members)} settings)")
    return ", ".join(items)


_SENTENCE_END = re.compile(r"(?<!e\.g)(?<!i\.e)\.(?:\s|$)")


def _first_sentence(description: str) -> str:
    """Return the first sentence of a rendered description for summary tables."""
    first_para = description.split("\n\n", 1)[0]
    flat = " ".join(first_para.split())
    # Skip periods inside inline code spans (``...``) such as ``model.control``.
    for match in _SENTENCE_END.finditer(flat):
        prefix = flat[: match.start() + 1]
        if prefix.count("``") % 2 == 0:
            return prefix
    return flat


def _fix_badge_key(meta: RuleMetadata) -> str | None:
    if meta.fix == "none":
        return None
    if meta.fix == "multiple":
        return "choose"
    return "suggest" if meta.requires_consent() else "auto-fix"


def _fix_badge(meta: RuleMetadata) -> str | None:
    key = _fix_badge_key(meta)
    if key == "choose":
        return ":bdg-secondary-line:`choose; Several possible fixes, choose manually.`"
    if key == "suggest":
        return (
            ":bdg-primary-line:`suggest;"
            " Can propose a fix. Applied only with --accept or --science-fixes apply.`"
        )
    if key == "auto-fix":
        return (
            ":bdg-success-line:`auto-fix;"
            " Can apply a unique non-physics fix automatically. Check applied_fix.`"
        )
    return None


def _run_ready_badge(meta: RuleMetadata) -> str | None:
    if meta.level != "run_ready":
        return None
    return (
        ":bdg-secondary-line:`run-ready;"
        " Also checks forcing data, run period, or backend availability.`"
    )


def _trait_badges(meta: RuleMetadata) -> list[str]:
    """Return outline badges describing fix capability and run-ready scope."""
    return [b for b in (_fix_badge(meta), _run_ready_badge(meta)) if b is not None]


def _rule_badges(meta: RuleMetadata) -> str:
    return " ".join([
        _BLOCKING_CLASS_LINK_BADGES[meta.blocking_class],
        *_trait_badges(meta),
    ])


def _clean_when(when_description: str) -> str:
    """Strip a leading 'when ' so '*Applies when:*' never reads 'when when ...'."""
    text = when_description.strip().rstrip(".")
    if text.lower().startswith("when "):
        text = text[5:].strip()
    return text


def _continued_runs(meta: RuleMetadata) -> list[str]:
    """Say what the rule does for a run that continues from a saved state."""
    if "sites.*.initial_states" in meta.writes:
        text = [
            "*Continued runs:* no starting value is set when a run",
            ":ref:`continues from a saved state <validation-rulebook-saved-states>`.",
        ]
    elif any(
        map(saved_field, (*meta.reads, *meta.judges_alone, *meta.judges_together))
    ):
        text = [
            "*Continued runs:* when a run continues from a saved state, the starting",
            "values judged are :ref:`those of the saved state",
            "<validation-rulebook-saved-states>`.",
        ]
    else:
        return []
    return ["", *text]


def _render_rule(
    rule_id: str,
    meta: RuleMetadata,
    functions: Mapping[str, Callable],
    *,
    heading_marker: str = "~",
) -> list[str]:
    lines = [f".. _{_label(rule_id)}:", ""]
    lines.extend(_heading(_rule_title(rule_id), heading_marker))
    # Keep Rule ID visible for Cmd+F/report lookup; the heading permalink already
    # provides the anchor, so avoid a redundant self-link.
    lines.extend([
        ".. container:: rulebook-meta",
        "",
        f"   {_rule_badges(meta)}  Rule ID: ``{rule_id}``",
        "",
    ])
    when_clean = _clean_when(meta.when_description)
    if when_clean.lower() != "always":
        lines.extend([f"*Applies when:* {when_clean}.", ""])
    lines.extend(_description(rule_id, meta, functions).splitlines())
    lines.extend(_continued_runs(meta))

    # Show only concise, user-facing cross-references with clickable tooltip
    # pills explaining each row (omit internal catalogue metadata).
    refs: list[str] = []
    if meta.codes:
        refs.append(
            ":bdg-secondary-line:`Problem codes;"
            " Codes this rule can emit in a validation report. Click a code for details.` "
            + _format_codes(meta)
        )
    if meta.reads:
        refs.append(
            ":bdg-secondary-line:`YAML settings;"
            " YAML paths read by this rule. Click any path to open its reference.` "
            + _format_read_settings(meta.reads)
        )
    if meta.writes:
        refs.append(
            ":bdg-secondary-line:`May update;"
            " YAML paths this rule can change when a fix is applied.` "
            + _format_config_paths(meta.writes)
        )
    if refs:
        lines.extend(["", ".. container:: rulebook-refs", ""])
        for entry in refs:
            lines.extend([f"   {entry}", ""])
    else:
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
    (("properties.z",), _SECTION_SITE_PROPS),
    (("properties.irrigation",), _SECTION_IRRIGATION),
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
    return (
        _SECTION_PHYSICS
        if _match_any(meta.writes, ("model.physics",))
        else _SECTION_WHOLE
    )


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
            meta.category == "MODEL_OPTIONS"
            and _match_any(
                (*meta.judges_alone, *meta.judges_together), ("model.physics",)
            ),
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


_READINESS_VERDICT_MEANINGS: tuple[tuple[str, str], ...] = (
    (
        "run_ready",
        "The YAML configuration and all run-time checks (forcing data, run period, restart files, backend) passed without blocking errors. Ready to simulate.",
    ),
    (
        "config_runnable",
        "The YAML configuration is valid and passed without blocking errors. Run-time checks (such as forcing data) were skipped or not requested (for example during ``--dry-run`` without ``--forcing on``).",
    ),
    (
        "cannot_run",
        "At least one blocking error or ``needs_input`` finding remains. Fix those items and re-run validation.",
    ),
    (
        "incomplete",
        "A rule could not finish running. Check the error message before relying on the rest of the report.",
    ),
    (
        "partial",
        "Only part of the configuration checks ran, and those found no blocking error. ``suews validate`` is not expected to end this way. If it does, do not treat the configuration as passed.",
    ),
)


def _render_policy_tables(
    class_counts: Mapping[str, int], used_badge_keys: set[str]
) -> list[str]:
    lines = [
        ".. _validation-rulebook-levels:",
        "",
        *_heading("Blocking levels", "-"),
        "Running ``suews validate config.yml`` uses the **public** mode by default.",
        "To run experimental schemes while treating them as warnings instead of",
        "errors, pass ``suews validate --mode dev config.yml``.",
        "",
        "Each rule carries a default blocking level. Only **errors** emitted by a",
        "rule can block; non-blocking warnings from the same rule never stop a run.",
        "Counts include both configuration checks and diagnostics.",
        "",
        ".. list-table:: Blocking levels",
        "   :header-rows: 1",
        "   :widths: 18 44 12 13 13",
        "   :class: rulebook-table",
        "",
        "   * - Level",
        "     - What it means",
        "     - Rules",
        "     - Blocks in ``public``",
        "     - Blocks in ``dev``",
    ]
    for blocking_class, by_profile in CANONICAL_BLOCKING_TABLE.items():
        count = class_counts.get(blocking_class, 0)
        if count == 0:
            continue
        lines.extend([
            f"   * - {_BLOCKING_CLASS_BADGES[blocking_class]}",
            f"     - {_BLOCKING_CLASS_MEANINGS[blocking_class]}",
            f"     - {count}",
            f"     - {_yes_no(by_profile['public'])}",
            f"     - {_yes_no(by_profile['dev'])}",
        ])

    visible_badges = [row for row in _BADGE_LEGEND if row[0] in used_badge_keys]
    if visible_badges:
        lines.extend([
            "",
            ".. _validation-rulebook-badges:",
            "",
            *_heading("Fix and readiness badges", "-"),
            "Outline badges appear beside a rule's title when it can propose or",
            "apply a fix, or when it also inspects run-time inputs beyond the YAML",
            "file. Hover over or click any badge on a rule page to open a short",
            "explanation in place without leaving the page.",
            "",
            ".. list-table:: Fix and readiness badges",
            "   :header-rows: 1",
            "   :widths: 20 80",
            "   :class: rulebook-table",
            "",
            "   * - Badge",
            "     - Meaning",
        ])
        for _, badge_rst, meaning in visible_badges:
            lines.extend([
                f"   * - {badge_rst}",
                f"     - {meaning}",
            ])

    lines.extend([
        "",
        ".. _validation-rulebook-verdicts:",
        "",
        *_heading("Can I run this configuration?", "-"),
        "The overall **readiness verdict** at the top of a validation report",
        "(``# Readiness:``) tells you whether the configuration can run:",
        "",
    ])
    lines.extend(
        f"- ``{verdict}``: {meaning}"
        for verdict, meaning in _READINESS_VERDICT_MEANINGS
    )
    lines.extend([
        "",
        *_heading("What should I do about a finding?", "-"),
        "Each individual entry in a report also carries a **finding verdict**",
        "describing the next step:",
        "",
    ])
    lines.extend(
        f"- ``{verdict}``: {meaning}." for verdict, meaning in _VERDICT_MEANINGS
    )
    lines.append("")
    return lines


# Sub-pages under docs/source/inputs/yaml/rulebook/.
# Each check page maps to one or more entries in _SECTION_ORDER; when
# section_labels maps a section key to a shorter heading, that shorter heading
# is rendered inside the page (avoiding repeated ``sites[*].`` prefixes).
_CHECK_PAGES: tuple[dict[str, object], ...] = (
    {
        "slug": "model",
        "label": "validation-rulebook-model",
        "title": "Configuration and model checks",
        "summary_caption": "Configuration and model checks",
        "intro": (
            "Scheduled checks covering the overall YAML structure together "
            "with ``model.control`` and ``model.physics``."
        ),
        "sections": (_SECTION_WHOLE, _SECTION_CONTROL, _SECTION_PHYSICS),
        "section_labels": {},
    },
    {
        "slug": "site",
        "label": "validation-rulebook-site",
        "title": "Site checks",
        "summary_caption": "Site checks",
        "intro": (
            "Scheduled checks for each site entry. Unless stated otherwise, "
            "all paths on this page live under ``sites[*]``."
        ),
        "sections": (
            _SECTION_SITE_PROPS,
            _SECTION_IRRIGATION,
            _SECTION_VERTICAL_LAYERS,
            _SECTION_INITIAL_STATES,
        ),
        "section_labels": {
            _SECTION_SITE_PROPS: "``properties``",
            _SECTION_IRRIGATION: "``properties.irrigation``",
            _SECTION_VERTICAL_LAYERS: "``properties.vertical_layers``",
            _SECTION_INITIAL_STATES: "``initial_states``",
        },
    },
    {
        "slug": "land-cover",
        "label": "validation-rulebook-land-cover",
        "title": "Land cover checks",
        "summary_caption": "Land cover checks",
        "intro": (
            "Scheduled checks covering ``sites[*].properties.land_cover`` "
            "and related surface-level inputs."
        ),
        "sections": (_SECTION_LAND_COVER,),
        "section_labels": {},
    },
    {
        "slug": "building",
        "label": "validation-rulebook-building",
        "title": "Building and STEBBS checks",
        "summary_caption": "Building and STEBBS checks",
        "intro": (
            "Scheduled checks covering "
            "``sites[*].properties.building_archetype`` and "
            "``sites[*].properties.stebbs``."
        ),
        "sections": (_SECTION_BUILDING_STEBBS,),
        "section_labels": {},
    },
)

# Event-driven diagnostics grouped by diagnostic origin (not execution order).
# Maintained explicitly here with a completeness check below so no catalogue
# entry can be silently dropped or duplicated.
_DIAGNOSTIC_GROUPS: tuple[tuple[str, tuple[str, ...]], ...] = (
    (
        "Reading the configuration file",
        (
            "file_not_found",
            "read_error",
            "yaml_parse_error",
            "yaml_not_mapping",
            "invalid_document",
            "spelling_clash",
            "normalisation_error",
        ),
    ),
    (
        "Schema version",
        (
            "schema_version",
            "schema_converted",
            "older_schema_validation",
        ),
    ),
    (
        "Building the model configuration",
        (
            "invalid_field_value",
            "invalid_model_state",
            "site_structure",
            "default_applied",
            "profile_key_error",
            "senescence_state_error",
            "non_null_value_error",
        ),
    ),
    (
        "Run period and initialisation",
        (
            "simulation_bounds",
            "seasonal_bounds_unavailable",
            "validation_initialization",
        ),
    ),
    (
        "Automatic fixes",
        (
            "accepted_suggestion",
            "patch_conflict",
            "fix_oscillation",
            "fix_round_cap",
            "apply_patches",
            "apply_science_suggestions",
            "fix_loop_fingerprint",
        ),
    ),
    (
        "Validator internals",
        (
            "validation_summary",
            "cleanup_warning",
            "pipeline_exception",
        ),
    ),
)

_PAGE_LABELS: tuple[str, ...] = (
    "validation_rulebook",
    "validation-rulebook-reading",
    "validation-rulebook-levels",
    "validation-rulebook-badges",
    "validation-rulebook-verdicts",
    "validation-rulebook-saved-states",
    "validation-rulebook-fields",
    *(str(spec["label"]) for spec in _CHECK_PAGES),
    rulebook_field_coverage.PAGE_LABEL,
    "validation-rulebook-diagnostics",
    "validation-problem-codes",
)


# Plain-English display titles for every shipped validation rule (Sentence case,
# unique, ASCII-only). Machine ``rule_id`` values and ``validation-rule-*``
# anchors stay unchanged for JSON/CLI report compatibility.
_RULE_TITLES: dict[str, str] = {
    # --- model.rst (19)
    "schema_completeness": "Configuration completeness",
    "site_gridiv_unique": "Unique site identifiers",
    "pydantic_model": "Field types and value limits",
    "output_stream_chunk": "Output interval and clocks",
    "output_provisional_groups": "Provisional output groups",
    "output_frequency_timestep": "Output frequency and timestep",
    "output_daylight_timezone": "Output time zone and daylight saving",
    "net_radiation_observed_ldown_sample_forcing": "Observed longwave radiation forcing",
    "forcing_data": "Forcing files readable and valid",
    "run_period": "Forcing covers the run period",
    "restart_readiness": "Restart and streaming output settings",
    "physics_params": "Required physics options",
    "option_dependencies": "Compatible physics options",
    "physics_scheme_fields_present": "Physics scheme fields set",
    "heat_roughness_without_buildings": "Heat roughness option without buildings",
    "experimental_features": "Experimental schemes in use",
    "backend_readiness": "Simulation engine available",
    "critical_physics_nulls": "Physics options not left empty",
    "disabled_scheme_nullification": "Unused STEBBS and CO2 inputs",
    # --- site.rst (24)
    "anthropogenic_emission_inputs_present": "Anthropogenic emission inputs",
    "traffic_rate_basis": "Traffic rate basis",
    "co2_parameters_present": "Metabolism, vehicle and CO2 values",
    "geographic": "Site location",
    "snow_parameter_order": "Snow parameter limits",
    "site_required_scheme_fields": "Site fields needed by schemes",
    "roughness_length_order": "Roughness length below displacement height",
    "dls_schedule_mismatch": "Daylight saving dates",
    "conductance_parameters_present": "Surface conductance parameters",
    "forcing_height": "Forcing measurement height",
    "forcing_height_above_roughness": "Forcing height above roughness",
    "forcing_height_above_computed_roughness": "Forcing height above computed roughness",
    "dls_timezone_fix": "Site time zone from location",
    "active_scheme_nulls": "Empty values read by active schemes",
    "hourly_profile_complete": "Complete hourly profiles",
    "irrigation_weekday_flags": "Water use weekdays",
    "irrigation": "Irrigation season window",
    "irrigation_engine_inputs_present": "Usable irrigation inputs",
    "vertical_layer_dimensions": "Vertical layer dimensions",
    "vegetation_albedo_range": "Vegetation albedo limits",
    "snow_initial_states_range": "Initial snow state limits",
    "veg_albedo": "Initial vegetation albedo set",
    "initial_state_temperatures": "Initial temperatures from climate",
    "seasonal_lai_albedo": "Seasonal initial LAI and albedo",
    "soilstore_initialisation": "Initial soil water store",
    # --- land-cover.rst (28)
    "forced_rsl_canopy": "Canopy for the forced RSL profile",
    "macdonald_roughness_length": "Roughness length of the MacDonald method",
    "macdonald_tree_frontal_area": "Tree frontal area for the MacDonald method",
    "rsl_building_frontal_area": "Building frontal area for RSL",
    "dyohm_storage_inputs": "DyOHM building inputs",
    "spartacus_inputs_present": "SPARTACUS inputs",
    "spartacus_direct_albedo": "Direct-beam albedo multipliers",
    "ehc_facet_inputs_present": "EHC facet and layer inputs",
    "thermal_layers_positive": "Positive thermal layer values",
    "land_cover": "Land cover fractions and parameters",
    "deciduous_porosity_range": "Deciduous tree porosity limits",
    "water_distribution_routing": "Water routing between surfaces",
    "soil_depth_capacity": "Non-zero soil depth",
    "vegetation_lai_max_positive": "Positive maximum LAI",
    "vegetation_lai_min_positive": "Leaf area above zero",
    "drainage_coefficients": "Drainage coefficients",
    "drainage_blocks_present": "Drainage settings present",
    "land_cover_parameters_present": "Consistent LAI parameters",
    "soil_observation_consistency": "Observed soil moisture coverage",
    "surface_inputs_present": "Soil, height and leaf area inputs",
    "ohm_coefficients_present": "OHM coefficients",
    "storage_capacity_present": "Water storage capacity",
    "biogenic_co2_inputs_present": "Biogenic CO2 inputs",
    "snow_block_present": "Snow settings present",
    "snow_engine_inputs_present": "Snow model inputs",
    "site_scheme_scalars_present": "Usable scheme site values",
    "morphology": "Building and tree morphology",
    "land_cover_sum_kernel": "Surface fractions sum to one",
    "land_cover_fraction_fix": "Surface fraction rounding fix",
    # --- building.rst (19)
    "spartacus_geometry": "SPARTACUS geometry",
    "building_tree_heights_agree": "Building and tree heights agree",
    "building_facet_water_agree": "Building and layer water values agree",
    "archetype_properties": "Building radiation properties",
    "occupants_metabolism": "Occupancy and metabolism",
    "daylight_control": "Daylight control settings",
    "internal_shading": "Internal window shading",
    "stebbs_props": "Hot water flow profile",
    "ten_minute_profile_keys": "Ten-minute profile time keys",
    "stebbs_blocks_present": "STEBBS blocks present",
    "stebbs_ten_minute_profiles_complete": "Complete ten-minute profiles",
    "stebbs_required_parameters": "Required STEBBS inputs",
    "same_surface_property_uniform": "Uniform wall and roof layers",
    "setpoint": "Heating and cooling setpoints",
    "rcmethod": "Material inputs for heat capacity",
    "same_albedo": "Facet albedos not checked",
    "same_emissivity": "Facet emissivities not checked",
    "rcmethod_capacity_fix": "External heat capacity fix",
    "setpoint_cleanup": "Clear unused setpoint inputs",
    "wwr_wall_window_cleanup": "Unused window or external-wall inputs",
    # --- diagnostics.rst (33)
    "file_not_found": "Configuration file not found",
    "read_error": "Configuration file unreadable",
    "yaml_parse_error": "Invalid YAML syntax",
    "yaml_not_mapping": "YAML top level not a mapping",
    "invalid_document": "Disallowed YAML document features",
    "spelling_clash": "Conflicting field spellings",
    "normalisation_error": "Configuration form not recognised",
    "schema_version": "Unsupported schema version",
    "schema_converted": "Older schema converted",
    "older_schema_validation": "Errors against an older schema",
    "invalid_field_value": "Invalid field value",
    "invalid_model_state": "Inconsistent in-memory configuration",
    "site_structure": "Malformed sites section",
    "default_applied": "Default value applied",
    "profile_key_error": "Invalid profile time keys",
    "senescence_state_error": "Invalid leaf senescence state",
    "non_null_value_error": "Required value left empty",
    "simulation_bounds": "Invalid start or end time",
    "seasonal_bounds_unavailable": "Start season unknown",
    "validation_initialization": "Checks could not start",
    "accepted_suggestion": "Suggestion to accept not found or not applied",
    "patch_conflict": "Conflicting automatic fixes",
    "fix_oscillation": "Automatic fixes repeating",
    "fix_round_cap": "Automatic fix limit reached",
    "apply_patches": "Failure applying fixes",
    "apply_science_suggestions": "Failure applying chosen suggestions",
    "fix_loop_fingerprint": "Failure tracking fix progress",
    "validation_summary": "Validation summary message",
    "cleanup_warning": "Temporary files not removed",
    "pipeline_exception": "Unexpected validator error",
}


def _rule_title(rule_id: str) -> str:
    return _RULE_TITLES[rule_id]


def _rule_link(rule_id: str) -> str:
    return f":ref:`{_rule_title(rule_id)} <{_label(rule_id)}>`"


def _validate_rule_titles(catalogue: Mapping[str, RuleMetadata]) -> None:
    expected = set(catalogue)
    actual = set(_RULE_TITLES)
    if expected != actual:
        missing = sorted(expected - actual)
        extra = sorted(actual - expected)
        raise ValueError(f"_RULE_TITLES mismatch: missing={missing}, extra={extra}")
    normalised = [" ".join(title.lower().split()) for title in _RULE_TITLES.values()]
    if len(normalised) != len(set(normalised)):
        raise ValueError("duplicate normalised display title in _RULE_TITLES")


def _sort_rule_ids(
    rule_ids: Iterable[str], catalogue: Mapping[str, RuleMetadata]
) -> list[str]:
    return sorted(
        rule_ids,
        key=lambda rid: (
            _BLOCKING_CLASS_ORDER[catalogue[rid].blocking_class],
            _rule_title(rid).lower(),
        ),
    )


def _generated_header() -> list[str]:
    return [
        ":doc-source: generated",
        f":doc-generator: {GENERATOR}",
        "",
    ]


def _render_summary(
    rule_ids: list[str],
    catalogue: Mapping[str, RuleMetadata],
    functions: Mapping[str, Callable],
    *,
    caption: str,
    summary_column: str = "What it checks",
    item_noun: str = "rules",
) -> list[str]:
    # Omit redundant summary tables for single-rule sections.
    if len(rule_ids) < 2:
        return []
    # Use the list-table caption rather than a repeated H2 title because
    # conf.py enables autosectionlabel without document prefixes.
    # Keep Level strictly for blocking levels; place fix and run-ready outline
    # badges in the Rule cell. Omit the Level column when every row shares the
    # same blocking level and state it once above the table.
    levels = {catalogue[rid].blocking_class for rid in rule_ids}
    uniform_level = next(iter(levels)) if len(levels) == 1 else None
    lines: list[str] = []
    if uniform_level is not None:
        lines.extend([
            f"All {item_noun} in this section are {_BLOCKING_CLASS_LINK_BADGES[uniform_level]}.",
            "",
            f".. list-table:: {caption}",
            "   :header-rows: 1",
            "   :widths: 30 70",
            "   :class: rulebook-table",
            "",
            "   * - Rule",
            f"     - {summary_column}",
        ])
    else:
        lines.extend([
            f".. list-table:: {caption}",
            "   :header-rows: 1",
            "   :widths: 28 58 14",
            "   :class: rulebook-table",
            "",
            "   * - Rule",
            f"     - {summary_column}",
            "     - Level",
        ])
    for rule_id in rule_ids:
        meta = catalogue[rule_id]
        summary = _first_sentence(_description(rule_id, meta, functions))
        traits = _trait_badges(meta)
        rule_cell = _rule_link(rule_id)
        if traits:
            rule_cell = f"{rule_cell} {' '.join(traits)}"
        lines.extend([
            f"   * - {rule_cell}",
            f"     - {summary}",
        ])
        if uniform_level is None:
            lines.append(f"     - {_BLOCKING_CLASS_LINK_BADGES[meta.blocking_class]}")
    lines.append("")
    return lines


# Problem codes grouped into 6 thematic H2 sections covering all 21 domains.
# Domain H3 titles use ``<domain>`` codes to avoid autosectionlabel collisions
# with existing headings such as Output, Irrigation, and Land cover.
_PROBLEM_CODE_GROUPS: tuple[tuple[str, tuple[str, ...]], ...] = (
    ("File and configuration codes", ("document", "config")),
    ("Field and value codes", ("field", "value", "scheme", "profile")),
    ("Run, forcing and output codes", ("forcing", "output", "run", "runtime")),
    (
        "Site and surface codes",
        (
            "site",
            "geography",
            "land_cover",
            "irrigation",
            "soil_observation",
            "initial_state",
            "vertical_layers",
        ),
    ),
    ("Building and radiation codes", ("building", "spartacus", "stebbs")),
    ("Validator operation codes", ("validator",)),
)


def _domain_label(domain: str) -> str:
    return f"validation-codes-{domain.replace('_', '-')}"


# Paths that are either site-identification boilerplate or whole-section
# containers; omit them from auto-derived "Related settings" on problem codes
# so readers are not sent to unrelated fields like sites[*].name.
_BROAD_RELATED_PATHS = frozenset({
    "model",
    "model.control",
    "model.physics",
    "sites",
    "sites.*.name",
    "sites.*.gridiv",
    "sites.*.properties",
    "sites.*.properties.land_cover",
    "sites.*.properties.irrigation",
    "sites.*.properties.vertical_layers",
    "sites.*.properties.building_archetype",
    "sites.*.properties.stebbs",
    "sites.*.initial_states",
})

_FORCING_AND_PERIOD = (
    "model.control.end_time",
    "model.control.forcing",
    "model.control.start_time",
)

_EXPLICIT_RELATED_PATHS: dict[str, tuple[str, ...]] = {
    "site.duplicate_gridiv": ("sites.*.gridiv",),
    "forcing.timestep_mismatch": ("model.control.tstep", "model.control.forcing"),
    "forcing.height_below_canopy": ("sites.*.properties.z",),
    "forcing.height_unchecked": ("sites.*.properties.z",),
    "forcing.height_unusual": ("sites.*.properties.z",),
    "forcing.invalid": _FORCING_AND_PERIOD,
    "forcing.runtime_warning": _FORCING_AND_PERIOD,
    "field.unused_value": (
        "model.physics.stebbs",
        "sites.*.properties.anthropogenic_emissions.co2",
    ),
}

_MAX_INLINE_REPORTERS = 6


def _setting_group(path: str) -> str:
    """Return the named block *path* sits in, or *path* itself."""
    parts = path.split(".")
    if parts[:3] == ["sites", "*", "initial_states"]:
        return ".".join(parts[:3])
    depth = 4 if parts[0] == "sites" else 3
    return ".".join(parts[:depth])


def _focused_paths(paths: Iterable[str], max_items: int) -> Iterable[str]:
    """Return the settings themselves if few, else one path per block they sit in."""
    settings = [
        path for path in dict.fromkeys(paths) if path not in _BROAD_RELATED_PATHS
    ]
    if len(settings) <= max_items:
        return settings
    groups: dict[str, list[str]] = {}
    for path in settings:
        groups.setdefault(_setting_group(path), []).append(path)
    return [
        members[0] if len(members) == 1 else group
        for group, members in groups.items()
        if group not in _BROAD_RELATED_PATHS
    ]


def _related_settings(
    code: str,
    reporting_rules: Iterable[str],
    catalogue: Mapping[str, RuleMetadata],
    *,
    max_items: int = 3,
) -> list[str]:
    """Return up to *max_items* focused 4.8 config links for a problem code."""
    if code.startswith(("runtime.", "validator.", "document.")):
        return []
    seen: dict[tuple[str, str], str] = {}
    candidate_paths: Iterable[str]
    if code in _EXPLICIT_RELATED_PATHS:
        candidate_paths = _EXPLICIT_RELATED_PATHS[code]
    else:
        gathered: list[str] = []
        for rid in reporting_rules:
            meta = catalogue.get(rid)
            if meta is None:
                continue
            gathered.extend((*meta.reads, *meta.writes))
        candidate_paths = _focused_paths(gathered, max_items)
    for path in candidate_paths:
        resolved = _resolve_config_anchor(path)
        if resolved is None:
            continue
        docstem, field, is_exact = resolved
        if is_exact and field is not None:
            seen.setdefault((docstem, field), path)
    if not 1 <= len(seen) <= max_items:
        return []
    return [
        f":input:option:`{_display_path(path)} <{docstem}.{field}>`"
        for (docstem, field), path in sorted(seen.items(), key=lambda kv: kv[1])
    ]


def _render_problem_codes_page(
    catalogue: Mapping[str, RuleMetadata],
) -> list[str]:
    owners: dict[str, list[str]] = {code: [] for code in PROBLEM_CODES}
    for rule_id, meta in sorted(catalogue.items()):
        for code in meta.codes:
            owners.setdefault(code, []).append(rule_id)

    by_domain: dict[str, list[str]] = {}
    for code in sorted(PROBLEM_CODES):
        domain, _, _ = code.partition(".")
        by_domain.setdefault(domain, []).append(code)

    mapped_domains = [d for _, doms in _PROBLEM_CODE_GROUPS for d in doms]
    if len(mapped_domains) != len(set(mapped_domains)):
        raise ValueError("duplicate domain in _PROBLEM_CODE_GROUPS")
    if set(mapped_domains) != set(by_domain):
        missing = sorted(set(by_domain) - set(mapped_domains))
        extra = sorted(set(mapped_domains) - set(by_domain))
        raise ValueError(
            f"_PROBLEM_CODE_GROUPS mismatch: missing={missing}, extra={extra}"
        )

    lines = [
        *_generated_header(),
        ".. _validation-problem-codes:",
        "",
        *_heading("Problem codes", "="),
        f"Every finding in a validation report carries one of the {len(PROBLEM_CODES)}",
        "lowercase ``domain.problem`` codes below (for example ``field.missing``).",
        "Prefixes are grouped by topic below for easier browsing. The shared code",
        ":term:`validator.rule_failed` can be emitted if any rule fails to run,",
        "and :term:`validator.check_passed` is a passing marker rather than an error.",
        "",
        ".. grid:: 1 2 3 3",
        "   :gutter: 2",
        "   :class-container: rulebook-domain-index",
        "",
    ]
    for group_title, domains in _PROBLEM_CODE_GROUPS:
        short_title = group_title.removesuffix(" codes")
        lines.extend([
            "   .. grid-item::",
            "",
            f"      **{short_title}**",
            "",
        ])
        for domain in domains:
            lines.append(f"      - :ref:`{domain} <{_domain_label(domain)}>`")
        lines.append("")

    for group_title, domains in _PROBLEM_CODE_GROUPS:
        lines.extend(_heading(group_title, "-"))
        for domain in domains:
            lines.extend([
                f".. _{_domain_label(domain)}:",
                "",
                *_heading(f"``{domain}`` codes", "~"),
                ".. glossary::",
                "",
            ])
            for code in by_domain[domain]:
                meaning = _SINGLE_BACKTICK.sub(
                    r"``\1``", " ".join(PROBLEM_CODES[code].split())
                )
                lines.append(f"   {code}")
                lines.append(f"      {meaning}")
                lines.append("")
                if code in SHARED_EXECUTION_CODES:
                    lines.append("      *Reported by:* any rule (shared failure code)")
                elif code == CHECK_PASSED:
                    lines.append("      *Status:* passing check marker (not an error)")
                else:
                    rids = sorted(owners[code], key=lambda r: _rule_title(r).lower())
                    if rids:
                        refs = [_rule_link(rid) for rid in rids]
                        if len(refs) <= _MAX_INLINE_REPORTERS:
                            lines.append(f"      *Reported by:* {', '.join(refs)}")
                        else:
                            lines.append(
                                f"      *Reported by:* {len(refs)} rules. Use ``yaml_path``"
                                " and ``rule_id`` in your report to jump directly to the"
                                " field and rule."
                            )
                            lines.extend([
                                "",
                                f"      .. dropdown:: Show all {len(refs)} reporting rules",
                                "",
                                f"         {', '.join(refs)}",
                            ])
                        related = _related_settings(code, rids, catalogue)
                        if related:
                            lines.append("")
                            lines.append(
                                f"      *Related settings:* {', '.join(related)}"
                            )
                    else:
                        lines.append("      *Reported by:* none")
                lines.append("")
    return lines


def _render_reading_page(
    class_counts: Mapping[str, int], used_badge_keys: set[str]
) -> list[str]:
    lines = [
        *_generated_header(),
        ".. _validation-rulebook-reading:",
        "",
        *_heading("Reading the rulebook", "="),
        "Every entry in the rulebook explains what the validator checks, when it",
        "applies, and which YAML fields or problem codes it relates to. This page",
        "explains the blocking levels, badges, and report verdicts you will see.",
        "",
    ]
    lines.extend(_render_policy_tables(class_counts, used_badge_keys))
    lines.extend([
        ".. _validation-rulebook-saved-states:",
        "",
        *_heading("Runs that continue from a saved state", "-"),
        "When a run continues from a saved state, the checks on starting values judge",
        "the values in the saved state, because those are the ones the run starts",
        "from. The starting values in the configuration are not judged for that run.",
        "",
        "This holds whenever a saved state is given and fits the configuration, for",
        "every rule marked *Continued runs*. Each grid is judged on its own",
        "saved state. A saved state that does not fit the grids, time step or number",
        "of layers is refused by the restart check instead, and no starting values are",
        "judged.",
        "",
        "These rules report only errors about a saved value. Their warnings and notes",
        "are left out, because an earlier run reached the value, and so are the fixes",
        "that set starting values.",
        "",
        "The starting values in the configuration must still be ones a configuration",
        "can hold, or it cannot be loaded: an ``alb_id`` between ``alb_min`` and",
        "``alb_max``, for example.",
        "",
        ".. _validation-rulebook-fields:",
        "",
        *_heading("Lines shown under each rule", "-"),
        "- :bdg-secondary-line:`Problem codes`: clickable ``domain.problem`` codes",
        "  that this rule can emit in your report.",
        "- :bdg-secondary-line:`YAML settings`: configuration paths this rule reads",
        "  (``sites[*]`` stands for each entry in the ``sites`` list, such as",
        "  ``sites[0]`` in a report). Where a rule reads many settings of one block,",
        "  the block is named with their number. Click any path to open the",
        "  :doc:`YAML Configuration Reference <../config-reference/index>`.",
        "- :bdg-secondary-line:`May update`: configuration paths this rule can",
        "  change when a fix is applied.",
        "",
        "These summaries describe each rule's default policy. An individual finding's",
        "text in your report always states what happened for your specific file.",
        "",
    ])
    return lines


def _render_check_page(
    spec: Mapping[str, object],
    groups_by_section: Mapping[str, list[str]],
    catalogue: Mapping[str, RuleMetadata],
    functions: Mapping[str, Callable],
) -> list[str]:
    sections = spec["sections"]
    section_labels = spec["section_labels"]
    assert isinstance(sections, tuple)
    assert isinstance(section_labels, dict)
    page_groups: list[tuple[str, list[str]]] = [
        (
            section_labels.get(sec, sec),
            _sort_rule_ids(groups_by_section[sec], catalogue),
        )
        for sec in sections
        if groups_by_section.get(sec)
    ]
    single_group = len(sections) == 1
    lines = [
        *_generated_header(),
        f".. _{spec['label']}:",
        "",
        *_heading(str(spec["title"]), "="),
        str(spec["intro"]),
        "",
    ]
    if single_group:
        rule_ids = page_groups[0][1]
        lines.extend(
            _render_summary(
                rule_ids,
                catalogue,
                functions,
                caption=f"{spec['summary_caption']} ({_plural(len(rule_ids), 'rule', 'rules')})",
            )
        )
        for rule_id in rule_ids:
            lines.extend(
                _render_rule(rule_id, catalogue[rule_id], functions, heading_marker="-")
            )
    else:
        for title, rule_ids in page_groups:
            lines.extend(_heading(title, "-"))
            plain_title = title.replace("``", "")
            lines.extend(
                _render_summary(
                    rule_ids,
                    catalogue,
                    functions,
                    caption=f"{plain_title} ({_plural(len(rule_ids), 'rule', 'rules')})",
                )
            )
            for rule_id in rule_ids:
                lines.extend(
                    _render_rule(
                        rule_id, catalogue[rule_id], functions, heading_marker="~"
                    )
                )
    return lines


def _render_diagnostics_page(
    diagnostic_ids: list[str],
    catalogue: Mapping[str, RuleMetadata],
    functions: Mapping[str, Callable],
) -> list[str]:
    mapped = [rid for _, rids in _DIAGNOSTIC_GROUPS for rid in rids]
    if len(mapped) != len(set(mapped)):
        seen: set[str] = set()
        dups = sorted({rid for rid in mapped if rid in seen or seen.add(rid)})
        raise ValueError(f"duplicate diagnostics in _DIAGNOSTIC_GROUPS: {dups}")
    expected = set(diagnostic_ids)
    actual = set(mapped)
    if expected != actual:
        missing = sorted(expected - actual)
        extra = sorted(actual - expected)
        raise ValueError(
            f"_DIAGNOSTIC_GROUPS mismatch: missing={missing}, extra={extra}"
        )

    page_groups = [
        (title, _sort_rule_ids(rids, catalogue)) for title, rids in _DIAGNOSTIC_GROUPS
    ]
    lines = [
        *_generated_header(),
        ".. _validation-rulebook-diagnostics:",
        "",
        *_heading("Entry and validator diagnostics", "="),
        "Event-driven diagnostic entries emitted when a file, schema, intake,",
        "or planner condition occurs. Groups below reflect where a diagnostic",
        "originates, not an execution order.",
        "",
    ]
    for title, rule_ids in page_groups:
        lines.extend(_heading(title, "-"))
        lines.extend(
            _render_summary(
                rule_ids,
                catalogue,
                functions,
                caption=f"{title} ({_plural(len(rule_ids), 'diagnostic', 'diagnostics')})",
                summary_column="What it reports",
                item_noun="diagnostics",
            )
        )
        for rule_id in rule_ids:
            lines.extend(
                _render_rule(rule_id, catalogue[rule_id], functions, heading_marker="~")
            )
    return lines


def _render_landing_page() -> list[str]:
    # Pure landing page with no H2 headings so Sphinx toctrees neither skip a
    # section level nor leave trailing prose beneath the sub-page links.
    return [
        *_generated_header(),
        ".. _validation_rulebook:",
        "",
        *_heading("Validation rulebook", "="),
        "Use this rulebook to look up messages from ``suews validate`` (see",
        ":ref:`validation` for how to run the validator). Each finding in a",
        "report carries three identifiers:",
        "",
        "- **Problem code** (``domain.problem``, such as ``field.missing``): the",
        "  kind of problem. Look it up in :ref:`Problem codes <validation-problem-codes>`.",
        "- **Rule ID** (such as ``schema_completeness``): the rule that reported it.",
        "  Use the site search box (or browse the pages below and find by ``Rule ID``).",
        "- **YAML path** (such as ``sites[0].gridiv``): the location in your",
        "  configuration file to inspect or edit.",
        "",
        "New to validation reports? Start with",
        ":ref:`Reading the rulebook <validation-rulebook-reading>` for blocking",
        "levels, badges, and what each verdict means.",
        "",
        "To see every check on one setting, and the settings that have none, use",
        f":ref:`{rulebook_field_coverage.PAGE_TITLE} <{rulebook_field_coverage.PAGE_LABEL}>`.",
        "",
        ".. toctree::",
        "   :maxdepth: 1",
        "   :caption: Guide",
        "",
        "   rulebook/reading-the-rulebook",
        "",
        ".. toctree::",
        "   :maxdepth: 1",
        "   :caption: Configuration checks",
        "",
        "   rulebook/model",
        "   rulebook/site",
        "   rulebook/land-cover",
        "   rulebook/building",
        "   rulebook/field-coverage",
        "",
        ".. toctree::",
        "   :maxdepth: 1",
        "   :caption: Diagnostics and codes",
        "",
        "   rulebook/diagnostics",
        "   rulebook/problem-codes",
        "",
    ]


def _plural(count: int, singular: str, plural: str) -> str:
    return f"{count} {singular if count == 1 else plural}"


def _format_page(lines: list[str]) -> str:
    return "\n".join(lines).rstrip() + "\n"


def render_rulebook() -> dict[Path, str]:
    """Return the complete deterministic mapping of rulebook RST paths to content."""
    catalogue = _catalogue()
    _validate_rule_titles(catalogue)
    functions = _shipped_rule_functions()
    groups = _grouped(catalogue)
    groups_by_section = dict(groups)
    class_counts: dict[str, int] = {}
    used_badge_keys: set[str] = set()
    for meta in catalogue.values():
        class_counts[meta.blocking_class] = class_counts.get(meta.blocking_class, 0) + 1
        fk = _fix_badge_key(meta)
        if fk is not None:
            used_badge_keys.add(fk)
        if meta.level == "run_ready":
            used_badge_keys.add("run-ready")

    assigned_sections = [
        sec
        for spec in _CHECK_PAGES
        for sec in spec["sections"]  # type: ignore[attr-defined]
    ]
    if len(assigned_sections) != len(set(assigned_sections)):
        raise ValueError("duplicate section assigned in _CHECK_PAGES")
    expected_check_sections = [
        sec for sec in _SECTION_ORDER if sec != _SECTION_DIAGNOSTICS
    ]
    if set(assigned_sections) != set(expected_check_sections):
        missing = sorted(set(expected_check_sections) - set(assigned_sections))
        extra = sorted(set(assigned_sections) - set(expected_check_sections))
        raise ValueError(
            f"_CHECK_PAGES section mismatch: missing={missing}, extra={extra}"
        )

    diagnostic_ids = groups_by_section.get(_SECTION_DIAGNOSTICS, [])

    pages: dict[Path, str] = {
        REFERENCE_PATH: _format_page(_render_landing_page()),
        RULEBOOK_DIR / "reading-the-rulebook.rst": _format_page(
            _render_reading_page(class_counts, used_badge_keys)
        ),
    }
    for spec in _CHECK_PAGES:
        pages[RULEBOOK_DIR / f"{spec['slug']}.rst"] = _format_page(
            _render_check_page(spec, groups_by_section, catalogue, functions)
        )
    pages[RULEBOOK_DIR / "field-coverage.rst"] = _format_page([
        *_generated_header(),
        *rulebook_field_coverage.render_field_coverage_page(catalogue, _rule_link),
    ])
    pages[RULEBOOK_DIR / "diagnostics.rst"] = _format_page(
        _render_diagnostics_page(diagnostic_ids, catalogue, functions)
    )
    pages[RULEBOOK_DIR / "problem-codes.rst"] = _format_page(
        _render_problem_codes_page(catalogue)
    )
    return pages


def _check_pages(rendered: Mapping[Path, str]) -> int:
    stale: list[Path] = []
    for path, content in rendered.items():
        if not path.is_file() or path.read_text(encoding="utf-8") != content:
            stale.append(path)
    extras: list[Path] = []
    if RULEBOOK_DIR.is_dir():
        extras = sorted(p for p in RULEBOOK_DIR.glob("*.rst") if p not in rendered)
    if stale or extras:
        for path in stale:
            print(
                f"stale validation rulebook: {path}; run python {GENERATOR}",
                file=sys.stderr,
            )
        for path in extras:
            print(
                f"unexpected leftover rulebook page: {path}; run python {GENERATOR}",
                file=sys.stderr,
            )
        return 1
    return 0


def _write_pages(rendered: Mapping[Path, str]) -> None:
    RULEBOOK_DIR.mkdir(parents=True, exist_ok=True)
    for path, content in rendered.items():
        path.write_text(content, encoding="utf-8")
    for leftover in sorted(p for p in RULEBOOK_DIR.glob("*.rst") if p not in rendered):
        leftover.unlink()


def main(argv: list[str] | None = None) -> int:
    """Write the rulebook pages or verify that the tracked copies are current."""
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--check",
        action="store_true",
        help="exit 1 if the tracked rulebook pages differ from the catalogue",
    )
    args = parser.parse_args(argv)
    rendered = render_rulebook()
    if args.check:
        return _check_pages(rendered)
    _write_pages(rendered)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
