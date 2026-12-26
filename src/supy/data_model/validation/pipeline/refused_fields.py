"""Find the missing-value errors that a refused field kept back (gh#3158).

The model asks which values a site needs only once every field reads. One
refused field, such as an unknown name in an unrelated block, therefore hides
the errors for missing values, and only the structure check's warnings are
left. :func:`missing_values_behind` sets the refused fields aside in a copy and
asks again.

It does so only where the refused field cannot matter to the question: a field
that decides which values are needed (a physics option, a surface fraction), or
a whole block, leaves the warnings as they are.
"""

from __future__ import annotations

from collections.abc import Collection, Mapping, Sequence
import dataclasses
from functools import lru_cache
import logging
import re
from typing import Any

from pydantic import ValidationError

from ...core._yaml_io import detached_copy
from ..catalogue.required_input_rules import REQUIRED_INPUT_RULES
from ..catalogue.rules_core import RulesRegistry, ValidationContext
from ..problem_codes import ABSENT_FIELD_CODES
from ..read_conditions import compile_activation_graph, pattern_of
from ..required_fields import (
    BIOGENIC_CO2_ENH_FIELDS,
    BIOGENIC_CO2_ENH_SURFACE,
    BIOGENIC_CO2_SURFACES,
)
from .report_schema import SEVERITY_ERROR, Issue

logger_supy = logging.getLogger("SuPy.data_model.validation")

#: Setting a field aside can bring up another refusal: an outdated name whose
#: value is also wrong, or a block that cannot do without the field.
_MAX_ATTEMPTS = 5

#: A site identifier no user writes, for a site whose own one is refused.
_FREE_GRIDIV = 1_000_000_000

#: ``store_max`` stands in for ``store_cap``; ``drain_eq`` says whether it is read.
_DECIDES_CAPACITY = frozenset({"store_max", "drain_eq"})

_PROPERTIES = "sites.*.properties"

#: Values that decide whether others are needed without being a source of the
#: read conditions: the shading mode asks for the shading inputs, the number of
#: layers for their roofs and walls, and a biogenic coefficient that is left
#: out makes the kernel read those of another surface.
_DECIDING_BESIDE_SOURCES = (
    f"{_PROPERTIES}.stebbs.internal_shading",
    f"{_PROPERTIES}.vertical_layers.nlayer",
    *(
        f"{_PROPERTIES}.land_cover.{surface}.{name}"
        for surface in BIOGENIC_CO2_SURFACES
        for name in ("alpha_bio_co2", "beta_bio_co2", "theta_bio_co2")
    ),
    *(
        f"{_PROPERTIES}.land_cover.{BIOGENIC_CO2_ENH_SURFACE}.{name}"
        for name in BIOGENIC_CO2_ENH_FIELDS
    ),
)

#: The chain of ``(container, key, path)`` that leads to one entry.
Trail = list[tuple[Any, Any, str]]


@lru_cache(maxsize=1)
def _deciding() -> frozenset[str]:
    """Return the patterns of the fields that decide whether others are needed.

    A drainage equation decides about the capacity beside it alone, which is
    then left open (``_note_lost_capacity``).
    """
    return frozenset(
        field
        for field in (*compile_activation_graph().sources, *_DECIDING_BESIDE_SOURCES)
        if field.rpartition(".")[2] not in _DECIDES_CAPACITY
    )


@lru_cache(maxsize=1)
def _blocks() -> frozenset[str]:
    """Return the patterns of the schema's blocks, which hold fields of their own."""
    return frozenset(
        re.sub(r"(\.\*)+$", "", pattern.rpartition(".")[0])
        for pattern in compile_activation_graph().nodes
    )


def _decides(path: str) -> bool:
    """Return whether the entry at *path* is, or holds, a deciding field."""
    pattern = pattern_of(path)
    return any(f"{field}.".startswith(f"{pattern}.") for field in _deciding())


def _find_key(node: Mapping[Any, Any], part: Any) -> Any:
    """Return the key of *node* that pydantic names as *part*, or None."""
    if part in node:
        return part
    return next((key for key in node if str(key) == str(part)), None)


def _trail(document: Any, loc: Sequence[Any]) -> tuple[Trail, bool]:
    """Follow a pydantic error location through *document*.

    Gives the levels found, and whether the last part of *loc* was among them.
    Parts that name no key, such as the member of a union that pydantic tried,
    are passed over.
    """
    trail: Trail = []
    node, path, found = document, "", False
    for part in loc:
        found = False
        if isinstance(node, Mapping):
            key = _find_key(node, part)
            if key is None:
                continue
            path = f"{path}.{key}" if path else str(key)
        elif isinstance(node, list):
            key = part
            if not isinstance(key, int) or not 0 <= key < len(node):
                continue
            path = f"{path}[{key}]"
        else:
            break
        trail.append((node, key, path))
        node, found = node[key], True
    return trail, found


def _entry_refused(
    document: Any, err: Mapping[str, Any]
) -> tuple[str, Any, Any, str] | None:
    """Return the kind of a refusal, and the container, key and path it is about.

    A value is refused as a whole, whether pydantic names the value, its
    ``value`` wrapper or one entry of its list.
    """
    kind = err["type"]
    trail, found = _trail(document, err["loc"])
    if kind in {"extra_forbidden", "invalid_key"}:
        return ("unknown", *trail[-1]) if found else None
    if kind == "missing":
        # The last level found is the block that lacks the field, or the wrapper
        # that lacks its ``value``.
        lacks = "no_value" if err["loc"][-1] == "value" else "missing"
        return (lacks, *trail[-1]) if trail and not found else None
    while trail and (trail[-1][1] == "value" or isinstance(trail[-1][0], list)):
        trail.pop()
    if not trail:
        return None
    container, key, path = trail[-1]
    value = container[key]
    if key == "properties" and isinstance(value, dict) and "timezone" in value:
        # The check on the time zone is reported for the block around it.
        return "value", value, "timezone", f"{path}.timezone"
    return "value", container, key, path


class _ReadableCopy:
    """A copy of a document that loses the fields the model refused."""

    def __init__(self, document: Mapping[str, Any]) -> None:
        self.document = detached_copy(document)
        #: Entries that the copy cannot speak for: values written under an
        #: outdated name, and blocks that went along with a refused field.
        self._unspoken: set[str] = set()
        #: The blocks that lost a field.
        self._reduced: set[str] = set()

    def set_aside(self, errors: Sequence[Mapping[str, Any]]) -> bool:
        """Take the fields that *errors* name out of the copy.

        Returns False when one of them may decide which values are needed, or
        cannot be taken out.
        """
        if any(err["loc"][:2] == ("model", "physics") for err in errors):
            return False
        if not all(err["loc"] for err in errors):
            return self._drop_unknown_root_names()
        # pydantic names a field once for each type that it tried.
        entries: dict[str, tuple[str, Any, Any, str]] = {}
        for err in errors:
            entry = _entry_refused(self.document, err)
            if entry is None:
                return False
            entries.setdefault(entry[-1], entry)
        # A block that lacks a field comes last: it may be one that has just
        # lost it.
        drops = {
            "unknown": self._drop_unknown_name,
            "value": self._drop_value,
            "no_value": self._drop_without_value,
            "missing": self._drop_reduced_block,
        }
        ordered = sorted(entries.values(), key=lambda entry: entry[0] == "missing")
        return all(drops[kind](*entry) for kind, *entry in ordered)

    def _drop(self, container: dict[Any, Any], key: Any, path: str) -> bool:
        if _decides(path):
            return False
        del container[key]
        self._reduced.add(path[: -len(str(key)) - 1])
        if key in _DECIDES_CAPACITY:
            self._note_lost_capacity(path[: -len(str(key)) - 1])
        if pattern_of(path) == "sites.*.gridiv":
            container[key] = _FREE_GRIDIV + len(self._reduced)
        return True

    def _note_lost_capacity(self, parent: str) -> None:
        """Leave ``store_cap`` open where what decides about it was set aside."""
        if parent.endswith(".storage_drain_params"):
            self._unspoken.add(f"{parent}.store_cap")

    def _drop_value(self, container: dict[Any, Any], key: Any, path: str) -> bool:
        return pattern_of(path) not in _blocks() and self._drop(container, key, path)

    def _drop_without_value(
        self, container: dict[Any, Any], key: Any, path: str
    ) -> bool:
        """Drop a wrapper that holds only a ``ref``; the refusal names it already."""
        self._unspoken.add(path)
        return self._drop_value(container, key, path)

    def _drop_reduced_block(
        self, container: dict[Any, Any], key: Any, path: str
    ) -> bool:
        """Drop a block that cannot do without the field just set aside."""
        self._unspoken.add(path)
        return path in self._reduced and self._drop(container, key, path)

    def _drop_unknown_name(
        self, container: dict[Any, Any], key: Any, path: str
    ) -> bool:
        """Drop an unknown name, or put an outdated one right.

        An unknown name may be the misspelt name of a block, or of a deciding
        field that its own block lacks.
        """
        from ...core.config import (  # ruff: ignore[import-outside-top-level]
            _legacy_yaml_key_suggestion,
        )

        parent = path[: -len(str(key)) - 1]
        value = container.pop(key)
        current = _legacy_yaml_key_suggestion(key)
        if current is None:
            if not container.keys() >= _DECIDES_CAPACITY:
                self._note_lost_capacity(parent)
            pattern = pattern_of(parent)
            lacking = (
                field.rpartition(".")[2]
                for field in _deciding()
                if field.rpartition(".")[0] == pattern
            )
            is_block = isinstance(value, (Mapping, list)) and "value" not in value
            return not is_block and all(name in container for name in lacking)
        if current in container:
            return not _decides(f"{parent}.{current}")
        container[current] = value
        self._unspoken.add(f"{parent}.{current}")
        return True

    def _drop_unknown_root_names(self) -> bool:
        from ...core.config import (  # ruff: ignore[import-outside-top-level]
            SUEWSConfig,
        )

        unknown = [
            key
            for key in self.document
            if key not in SUEWSConfig.model_fields and not str(key).startswith("_")
        ]
        values = [self.document.pop(key) for key in unknown]
        return bool(unknown) and not any(isinstance(v, (Mapping, list)) for v in values)

    def lost_part_of(self, path: str) -> bool:
        """Return whether a field was set aside in the block at *path*."""
        return any(f"{block}.".startswith(f"{path}.") for block in self._reduced)

    def speaks_for(self, path: str) -> bool:
        """Return whether what is missing at *path* in the copy is so in the document."""
        return not any(f"{path}.".startswith(f"{known}.") for known in self._unspoken)


def _rule_findings(err: Mapping[str, Any]) -> Sequence[Any]:
    """Return the findings of a check that ran on a model whose fields all read."""
    from ...core.field_errors import (  # ruff: ignore[import-outside-top-level]
        StructuredRuleError,
    )

    cause = err.get("ctx", {}).get("error")
    return cause.findings if isinstance(cause, StructuredRuleError) else ()


def _ask(
    document: dict[str, Any], *, yaml_path: str | None, entry_prepared: bool
) -> tuple[list[Issue], list[Mapping[str, Any]]]:
    """Return what the model says about *document*: its findings, and its refusals.

    Loading asks for some of the values, the handoff to the engine for the
    others.
    """
    from ...core.config import SUEWSConfig  # ruff: ignore[import-outside-top-level]
    from ..readiness import (  # ruff: ignore[import-outside-top-level]
        _check_config_engine_contract,
    )
    from .consistency_checks import (  # ruff: ignore[import-outside-top-level]
        pydantic_envelope_error,
    )

    try:
        prepared, _ = SUEWSConfig._prepare_raw_input(
            document, yaml_path=yaml_path, _entry_prepared=entry_prepared
        )
        config = SUEWSConfig._validate_raw_mapping(prepared)
        return _check_config_engine_contract(config, None), []
    except ValidationError as exc:
        errors = exc.errors()
    refused = [err for err in errors if not _rule_findings(err)]
    found = [
        Issue(
            phase="C",
            severity=SEVERITY_ERROR,
            code=finding.code,
            _envelope_error=pydantic_envelope_error(err["type"]),
            message=finding.message,
            yaml_path=finding.path,
            site_index=finding.site_index,
            category="CONFIG_CONSISTENCY",
            verdict="needs_input",
            rule_id=finding.rule_id,
        )
        for err in errors
        for finding in _rule_findings(err)
    ]
    return found, refused


def _each_value(document: Mapping[str, Any], block: Issue) -> list[Issue]:
    """Name one by one what is missing in a *block* that also has a wrong value.

    The rule is asked about the document as written. It still names the block
    if the wrong value is not one that the rule asks for.
    """
    results, _ = RulesRegistry(rule_ids=(block.rule_id,)).run_validation_with_records(
        ValidationContext(detached_copy(document), gaps_are_missing=True)
    )
    return [
        dataclasses.replace(
            block, code=result.code, message=result.message, yaml_path=result.path
        )
        for result in results
        if f"{result.path}.".startswith(f"{block.yaml_path}.")
    ]


def missing_values_behind(
    document: dict[str, Any],
    refusal: ValidationError,
    missing_paths: Collection[str],
    *,
    yaml_path: str | None,
    entry_prepared: bool,
) -> list[Issue]:
    """Return the missing-value errors that a refused field kept back.

    Only the *missing_paths* that the structure check named in the document as
    written are kept, because setting a field aside can itself make another
    value look missing. The required-input rules name a block of which every
    value is missing instead of its values.
    """

    def was_missing(issue: Issue) -> bool:
        if issue.rule_id not in REQUIRED_INPUT_RULES:
            return issue.yaml_path in missing_paths
        return any(f"{path}.".startswith(f"{issue.yaml_path}.") for path in missing_paths)

    refused = [err for err in refusal.errors() if not _rule_findings(err)]
    if not missing_paths or not refused:
        return []
    readable = _ReadableCopy(document)
    try:
        for _ in range(_MAX_ATTEMPTS):
            if not readable.set_aside(refused):
                return []
            found, refused = _ask(
                readable.document, yaml_path=yaml_path, entry_prepared=entry_prepared
            )
            if not refused:
                break
        else:
            return []
    except (ValueError, TypeError, AttributeError, KeyError):
        # The document is refused already; the copy only adds to that report.
        logger_supy.debug(
            "The copy without refused fields did not build", exc_info=True
        )
        return []
    return [
        named
        for issue in found
        if issue.code in ABSENT_FIELD_CODES and was_missing(issue)
        for named in (
            _each_value(document, issue)
            if issue.yaml_path not in missing_paths
            and issue.rule_id in REQUIRED_INPUT_RULES
            and readable.lost_part_of(issue.yaml_path)
            else [issue]
        )
        if readable.speaks_for(named.yaml_path)
    ]
