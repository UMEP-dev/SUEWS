"""Three-valued pre-execution rule applicability over schema read conditions.

Before any validation rule body or scientific fix planner runs, the validator
decides each rule's applicability in three values (gh#2666):

- ``"applies"``: the rule's schema read conditions, switch dependencies and
  declared guards all allow it to run;
- ``"does_not_apply"``: the schema read conditions or declared guards show
  that the rule does not apply to this configuration (recorded as
  ``not_applicable`` with no ``blocked_by``);
- ``"unknown"``: one or more switches the rule depends on carry an invalid or
  unreadable value (recorded as ``blocked`` with ``blocked_by`` naming each
  switch as written, while each invalid switch is reported once as a blocking
  configuration error).

Schema read conditions come from :func:`~.read_conditions.compile_activation_graph`
evaluated on :func:`~.source_values.source_view`; switch validity is judged by
the data model itself via :func:`~.source_values.read_source` and the physics
name/family resolvers, so nothing here duplicates model switch tables.
"""

from __future__ import annotations

from collections.abc import Mapping, Sequence
from contextlib import suppress
from dataclasses import dataclass
from enum import Enum
from functools import lru_cache
from types import MappingProxyType
from typing import TYPE_CHECKING, Any, Literal

from pydantic import ValidationError

from ..core.field_errors import InvalidFieldValue
from ..core.field_names import raw_reader_renames
from ..core.model import (
    DEPRECATED_STEBBS_SWITCHES,
    REQUIRED_PHYSICS_OPTIONS,
    REQUIRED_STEBBS_SWITCHES,
    classify_inactive_stebbs_switch,
)
from ..core.physics_families import (
    PHYSICS_ENUM_FIELDS,
    PHYSICS_PUBLIC_KEY_ALIASES,
    STEBBS_PUBLIC_KEY_ALIASES,
    coerce_nested_to_flat,
    find_spelling_clashes,
    flatten_physics_in_config,
)
from ..core.physics_orthogonal import (
    SpellingClashError,
    coerce_orthogonal_to_flat,
    fold_storage_heat_ohm_inc_qf,
    storage_heat_qf_paths,
)
from ..core.physics_written import find_boolean_options
from ..core.read_when import IRRIGATION_WEEKDAYS
from ..core.type import Reference, is_bool_scalar_or_wrapped
from .core.yaml_helpers import (
    _parse_stebbs_enabled_value,
    _unwrap_enum_scalar,
    is_ref_only,
    model_mapping,
    read_section,
    read_stebbs_master,
)
from .read_conditions import (
    ALWAYS,
    _plain,
    _sources_of,
    absent_field_code,
    compile_activation_graph,
)
from .source_values import NLAYER, REFUSED, _holders, read_source, source_view


def thaw_for_source_view(value: Any) -> Any:
    """Return a mutable copy with read-only views and ``RefValue`` wrappers unpacked.

    Converts read-only mappings and tuples into plain dicts and lists, and
    turns ``RefValue`` instances into plain ``{"value": ...}`` mappings.
    """
    if isinstance(value, (dict, list)) and type(value) not in {dict, list}:
        from .pipeline.document import (  # ruff: ignore[import-outside-top-level]
            _reject_unsupported_collection_hooks,
        )

        _reject_unsupported_collection_hooks(value)
    if isinstance(value, Mapping):
        return {k: thaw_for_source_view(v) for k, v in value.items()}
    if isinstance(value, (list, tuple)):
        return [thaw_for_source_view(item) for item in value]
    if value is None or type(value) in {bool, int, float, str, bytes}:
        return value
    from .pipeline.document import (  # ruff: ignore[import-outside-top-level]
        _copy_snapshot_leaf,
        canonical_wrapper,
    )

    reference = canonical_wrapper(value)
    if reference is not value:
        return thaw_for_source_view(reference)
    return value.value if isinstance(value, Enum) else _copy_snapshot_leaf(value)


_thaw_copy = thaw_for_source_view


@lru_cache(maxsize=1)
def _source_slice_trie() -> dict[str, Any]:
    """Build a path trie over ``model.physics`` and all read-condition source paths."""
    graph = compile_activation_graph()
    trie: dict[str, Any] = {}
    for pattern in sorted(set(graph.sources) | {NLAYER} | {"model.physics"}):
        parts = pattern.split(".")
        cursor: dict[str, Any] = trie
        for idx, part in enumerate(parts):
            is_last = idx == len(parts) - 1
            existing = cursor.get(part)
            if existing is True:
                break
            if is_last:
                cursor[part] = True
            else:
                if not isinstance(existing, dict):
                    existing = {}
                    cursor[part] = existing
                cursor = existing
    return trie


def _slice_with_trie(node: Any, trie: Any) -> Any:
    """Extract and thaw only the sub-paths present in *trie*, preserving non-block nodes."""
    if trie is True:
        return thaw_for_source_view(node)
    if "*" in trie:
        if isinstance(node, (list, tuple)):
            sub_trie = trie["*"]
            return [_slice_with_trie(item, sub_trie) for item in node]
        return thaw_for_source_view(node)
    if model_mapping(node) is not None:
        return {
            key: _slice_with_trie(node[key], sub_trie)
            for key, sub_trie in trie.items()
            if key in node
        }
    return thaw_for_source_view(node)


def extract_source_slice(data: Any) -> Any:
    """Return a mutable copy of *data* containing only ``model.physics`` and source paths.

    Avoids deep-copying unrelated configuration sections (hourly/ten-minute
    profiles, archetypes, thermal layers) when preparing input for
    :func:`source_view` and :func:`inspect_switches`, while preserving every
    non-block node along those paths verbatim.
    """
    return _slice_with_trie(data, _source_slice_trie())


def _unwrap_entry(entry: Any) -> Any:
    """Unwrap a ``{value: X}`` / ``{value: X, ref: ...}`` mapping to ``X``."""
    from .rules.typed_view import valid_wrapper_metadata  # ruff: ignore[import-outside-top-level]

    entry = thaw_for_source_view(entry)
    if (
        isinstance(entry, Mapping)
        and "value" in entry
        and valid_wrapper_metadata(entry)
    ):
        return entry["value"]
    return entry


if TYPE_CHECKING:
    from .catalogue.rules_core import RuleMetadata
    from .rules.typed_view import TypedConfigView

__all__ = [
    "ApplicabilityValue",
    "RuleApplicability",
    "SwitchInspection",
    "canonical_switch_path",
    "capture_written_paths",
    "capture_written_switch_paths",
    "decide_catalogue_applicability",
    "decide_rule_applicability",
    "display_switch_path",
    "extract_source_slice",
    "hold_boolean_options",
    "inspect_switches",
    "thaw_for_source_view",
]

ApplicabilityValue = Literal["applies", "does_not_apply", "unknown"]

_TOP_LEVEL_PHYSICS_SWITCHES: tuple[str, ...] = tuple(
    dict.fromkeys((*REQUIRED_PHYSICS_OPTIONS, "ehc_surface_coupling", "laimethod"))
)

_STEBBS_SUBORDINATE_SWITCHES: tuple[str, ...] = (
    *REQUIRED_STEBBS_SWITCHES,
    *DEPRECATED_STEBBS_SWITCHES,
)

_REQUIRED_PHYSICS_SWITCH_PATHS: frozenset[str] = frozenset({
    *(f"model.physics.{opt}" for opt in REQUIRED_PHYSICS_OPTIONS),
    *(f"model.physics.stebbs.{opt}" for opt in REQUIRED_STEBBS_SWITCHES),
})

_CONDITIONALLY_GATED_SWITCHES: frozenset[str] = frozenset({
    "model.physics.ohm_inc_qf",
    "model.physics.ehc_surface_coupling",
})

_VERTICAL_LAYER_SPARTACUS_PATH = "sites[0].properties.spartacus"


def _is_true(value: Any) -> bool:
    return value is True


def _is_nonzero_code(value: Any) -> bool:
    return isinstance(value, int) and not isinstance(value, bool) and value != 0


# Rules that apply when any one of their switches is on (gh#2993). For each,
# the switches and what "on" means for each, tested on the switch's value in
# the source view, reduced to a code or boolean as the activation graph
# compares it. One valid switch known to be on decides that the
# rule applies even if another of its switches is invalid; the rule body
# checks each switch on its own, and the invalid switch is still reported
# once as a blocking configuration error.
_ANY_SWITCH_ON_RULES: Mapping[str, Mapping[str, Any]] = MappingProxyType({
    "experimental_features": MappingProxyType({
        "model.physics.stebbs.enabled": _is_true,
        "model.physics.snow_use": _is_nonzero_code,
    }),
})


@dataclass(frozen=True, slots=True)
class RuleApplicability:
    """Three-valued applicability decision for one rule before its body runs."""

    value: ApplicabilityValue
    blocked_by: tuple[str, ...] = ()

    def __post_init__(self) -> None:
        """Validate value/blocked_by invariants."""
        object.__setattr__(self, "blocked_by", tuple(self.blocked_by))
        if self.value not in {"applies", "does_not_apply", "unknown"}:
            raise ValueError(f"Invalid applicability value {self.value!r}")
        if self.value == "unknown" and not self.blocked_by:
            raise ValueError("unknown applicability must name at least one switch path")
        if self.value != "unknown" and self.blocked_by:
            raise ValueError("blocked_by is only set when applicability is unknown")


@dataclass(frozen=True, slots=True)
class SwitchInspection:
    """Pre-evaluated source view and invalid-switch map for one configuration."""

    src_view: Any
    written_paths: Mapping[str, str]
    switch_errors: Mapping[str, InvalidFieldValue]
    null_switch_errors: Mapping[str, InvalidFieldValue]
    site_count: int
    always_report: frozenset[str] = frozenset()

    @classmethod
    def of_model(cls, model: Any) -> "SwitchInspection":
        """Read the switches from a built model, which refused invalid ones."""
        return cls(
            src_view=model,
            written_paths={},
            switch_errors={},
            null_switch_errors={},
            site_count=len(model.sites),
        )


def capture_written_paths(raw_data: Any) -> dict[str, str]:
    """Record how public aliases and folded physics switches were written at entry.

    Walks every model node in *raw_data* through the field-name ledger so any
    public alias authored in a current-schema document maps from its canonical
    dotted path to the path as the user wrote it (gh#2681).
    """
    from ..core import field_names as ledger  # ruff: ignore[import-outside-top-level]

    written = capture_written_switch_paths(raw_data)
    if not isinstance(raw_data, Mapping):
        return written
    for owner, where, node in ledger.nodes(raw_data):
        if not isinstance(node, Mapping):
            continue
        aliases = ledger.public_aliases(owner)
        if not aliases:
            continue
        for public_key, internal_key in aliases.items():
            if public_key in node and internal_key not in node:
                canonical = f"{where}.{internal_key}" if where else internal_key
                authored = f"{where}.{public_key}" if where else public_key
                written.setdefault(canonical, authored)
    return written


def capture_written_switch_paths(raw_data: Any) -> dict[str, str]:
    """Record how aliased or folded physics switches were written before normalisation."""
    physics = read_section(raw_data, "model", "physics").mapping
    if physics is None:
        return {}

    written: dict[str, str] = {}
    for public_key, internal_key in PHYSICS_PUBLIC_KEY_ALIASES.items():
        if public_key in physics and internal_key not in physics:
            written[f"model.physics.{internal_key}"] = f"model.physics.{public_key}"
        elif internal_key in physics:
            written[f"model.physics.{internal_key}"] = f"model.physics.{internal_key}"

    current_qf, legacy_qf, flat_qf = storage_heat_qf_paths(physics)
    if not flat_qf and (current_qf or legacy_qf):
        written["model.physics.ohm_inc_qf"] = f"model.physics.{(current_qf + legacy_qf)[0]}"

    stebbs = read_stebbs_master(physics).block
    if stebbs is not None:
        for public_key, internal_key in STEBBS_PUBLIC_KEY_ALIASES.items():
            if public_key in stebbs and internal_key not in stebbs:
                written[f"model.physics.stebbs.{internal_key}"] = (
                    f"model.physics.stebbs.{public_key}"
                )
            elif internal_key in stebbs:
                written[f"model.physics.stebbs.{internal_key}"] = (
                    f"model.physics.stebbs.{internal_key}"
                )
    return written


_PUBLIC_TO_CANONICAL_SWITCH_PATHS: Mapping[str, str] = MappingProxyType({
    **{
        f"model.physics.{public_key}": f"model.physics.{internal_key}"
        for public_key, internal_key in PHYSICS_PUBLIC_KEY_ALIASES.items()
    },
    **{
        f"model.physics.stebbs.{public_key}": f"model.physics.stebbs.{internal_key}"
        for public_key, internal_key in STEBBS_PUBLIC_KEY_ALIASES.items()
    },
    "model.physics.storage_heat.ohm.include_qf": "model.physics.ohm_inc_qf",
})


def canonical_switch_path(path: str) -> str:
    """Return the canonical switch path corresponding to *path* (folding public aliases)."""
    return _PUBLIC_TO_CANONICAL_SWITCH_PATHS.get(path, path)


def hold_boolean_options(
    document: Any, choices: Mapping[str, InvalidFieldValue] | None = None
) -> tuple[Any, dict[str, InvalidFieldValue]]:
    """Leave ambiguous switches unset in a private copy before folding names.

    Omitting a switch would select its default, and leaving the boolean in
    place would let a dependent check read it as 0 or 1. Keep the error at
    the authored leaf, keyed by the switch the checks depend on.
    """
    if choices is None:
        choices = find_boolean_options(document)
    if not choices:
        return document, {}
    # Copy just the mappings on the way to a rejected switch, never the sites.
    working = dict(document)
    errors = {}
    for path, error in choices.items():
        block = working
        *parents, key = path.split(".")
        for parent in parents:
            block[parent] = dict(block[parent])
            block = block[parent]
        block[key] = None
        errors[canonical_switch_path(path)] = error
    return working, errors


def display_switch_path(path: str, written_paths: Mapping[str, str]) -> str:
    """Return the user-written display path for *path* given *written_paths*."""
    return _display_switch_path(canonical_switch_path(path), written_paths)


def _display_switch_path(canonical_path: str, written_paths: Mapping[str, str]) -> str:
    """Return the user-written path for *canonical_path*."""
    if canonical_path in written_paths:
        return written_paths[canonical_path]
    return canonical_path


def _is_explicit_null(entry: Any) -> bool:
    """Return True for explicit ``None``, ``{"value": None}``, or ref-only mappings."""
    from .rules.typed_view import validate_ref_tree  # ruff: ignore[import-outside-top-level]

    if not validate_ref_tree(entry):
        return False
    if entry is None:
        return True
    if isinstance(entry, Mapping):
        if is_ref_only(entry):
            return True
        if "value" in entry and entry["value"] is None:
            return True
    return False


def _switch_code(value: Any, path: str) -> str:
    """Name a refused selector value (:func:`~.rules.site_kernels.switch_value_code`)."""
    from .rules.site_kernels import switch_value_code  # ruff: ignore[import-outside-top-level]

    return switch_value_code(_unwrap_enum_scalar(value), path)


def _scheme_body_code(candidate: Any, path: str) -> str:
    """Name what is wrong with a scheme body written under a scheme name (gh#2870).

    A body such as ``{narp: null}`` or ``{ohm: {include_qf: null}}`` names a
    known scheme and leaves one of its settings empty, which is an absent
    field, not an unknown scheme; a body that is not a mapping (``{narp: [1]}``,
    ``{ohm: "x"}``) is ``value.wrong_type``. Only a token the scheme does not
    know (``{narp: {ldown: "bogus"}}``) keeps the selector's own code.
    """
    if not isinstance(candidate, Mapping):
        return _switch_code(candidate, path)
    for scheme, body in candidate.items():
        body_path = f"{path}.{scheme}"
        if body is None:
            return absent_field_code(body_path)
        if not isinstance(body, Mapping):
            return "value.wrong_type"
        for name, setting in body.items():
            setting = _unwrap_enum_scalar(setting)
            if setting is None:
                return absent_field_code(f"{body_path}.{name}")
    return _switch_code(candidate, path)


def _describe_refused_source(
    pattern: str, raw: Any, written_path: str
) -> InvalidFieldValue:
    """Build an :class:`InvalidFieldValue` naming *written_path* using the model's refusal."""
    (parent, block), (owner, name) = _holders(pattern)
    try:
        held = owner.__pydantic_validator__.validate_assignment(
            owner.model_construct(), name, raw
        )
        parent.__pydantic_validator__.validate_assignment(
            parent.model_construct(), block, held
        )
    except ValidationError as exc:
        from ..core.field_errors import (  # ruff: ignore[import-outside-top-level]
            one_error_for_each_value,
        )
        from .pipeline.consistency_checks import (  # ruff: ignore[import-outside-top-level]
            validation_error_code,
        )

        errors = one_error_for_each_value(exc.errors())
        detail = errors[0]["msg"] if errors else str(exc)
        if errors and errors[0]["type"] == "enum":
            # Pydantic lists the numbers of the options, which a file may not use.
            detail = f"needs the name of an option, got {_unwrap_enum_scalar(raw)!r}"
        # One written value, one code: named as the model check names it,
        # whichever branch of the field's type refused it (gh#2870).
        return InvalidFieldValue(
            written_path,
            detail,
            code=validation_error_code(
                exc, written_path, value=_unwrap_enum_scalar(raw)
            ),
        )
    return InvalidFieldValue(
        written_path,
        f"invalid or unreadable value {_unwrap_enum_scalar(raw)!r}.",
        code=_switch_code(raw, written_path),
    )


def _without_ohm_option(entry: Any) -> Any:
    """Return *entry* without ``ohm.include_qf``, and name that option if it is wrong."""
    try:
        return fold_storage_heat_ohm_inc_qf(
            {"storage_heat": entry}, "ModelPhysics", legacy_nested=False
        )["storage_heat"]
    except InvalidFieldValue:
        raise
    except (TypeError, ValueError):  # What is wrong with the scheme is said below.
        return entry


def _check_physics_enum_entry(
    pattern: str,
    leaf: str,
    raw_entry: Any,
    written_path: str,
) -> InvalidFieldValue | None:
    """Validate one non-null physics switch entry via name/family resolvers and the model."""
    from .rules.typed_view import selector_tree_valid  # ruff: ignore[import-outside-top-level]

    if not selector_tree_valid(raw_entry):
        return _describe_refused_source(pattern, raw_entry, written_path)
    if leaf in REQUIRED_STEBBS_SWITCHES and is_bool_scalar_or_wrapped(raw_entry):
        return InvalidFieldValue(
            written_path,
            f"{leaf} cannot be a boolean, got {_unwrap_entry(raw_entry)!r}.",
            code=_switch_code(raw_entry, written_path),
        )
    candidate = raw_entry
    if leaf in PHYSICS_ENUM_FIELDS:
        try:
            if leaf == "storage_heat":
                candidate = _without_ohm_option(candidate)
            candidate = coerce_orthogonal_to_flat(leaf, candidate)
            candidate = coerce_nested_to_flat(leaf, candidate)
        except InvalidFieldValue as exc:
            inner = exc.path.removeprefix(pattern) if leaf == "storage_heat" else ""
            return InvalidFieldValue(written_path + inner, str(exc), code=exc.code)
        except (TypeError, ValueError) as exc:
            return InvalidFieldValue(
                written_path,
                str(exc),
                code=_scheme_body_code(candidate, written_path),
            )
    if read_source(pattern, candidate) is REFUSED:
        return _describe_refused_source(pattern, candidate, written_path)
    return None


def _check_stebbs_enabled_entry(raw_entry: Any) -> InvalidFieldValue | None:
    """Validate ``model.physics.stebbs.enabled`` and return an error if unreadable."""
    written_path = "model.physics.stebbs.enabled"
    if _is_explicit_null(raw_entry):
        return InvalidFieldValue(
            written_path,
            "model.physics.stebbs.enabled expects a boolean value.",
            code=absent_field_code(written_path),
        )
    if isinstance(raw_entry, Mapping) and not (
        "value" in raw_entry and set(raw_entry) <= {"value", "ref"}
    ):
        return InvalidFieldValue(
            written_path,
            "model.physics.stebbs.enabled expects a boolean value.",
            code="value.wrong_type",
        )
    inner = _unwrap_entry(raw_entry)
    try:
        _parse_stebbs_enabled_value(inner)
    except InvalidFieldValue as exc:
        return exc
    except ValueError as exc:
        from .rules.site_kernels import boolean_value_code  # ruff: ignore[import-outside-top-level]

        return InvalidFieldValue(
            written_path, str(exc), code=boolean_value_code(inner, written_path)
        )
    if read_source(written_path, raw_entry) is REFUSED:
        from .rules.site_kernels import boolean_value_code  # ruff: ignore[import-outside-top-level]

        return InvalidFieldValue(
            written_path,
            "model.physics.stebbs.enabled expects a boolean value.",
            code=boolean_value_code(inner, written_path),
        )
    return None


def _read_old_names(physics: dict[str, Any]) -> None:
    """Give *physics* each option that it holds under an old name its name of today.

    The model check reports the old name. Its value is still what the file asks
    for, so what else is needed follows from it and not from the default. A
    value that the option does not take says nothing, and the default stands.
    """
    sources = compile_activation_graph().sources
    for old, name in raw_reader_renames("ModelPhysics").items():
        if old not in physics or name in physics:
            continue
        path = f"model.physics.{name}"
        if (
            read_stebbs_master({name: physics[old]}).shape == "legacy_scalar"
            if name == "stebbs"
            else path in sources and read_source(path, physics[old]) is not REFUSED
        ):
            physics[name] = physics[old]


def _prepare_read_doc(
    working: Mapping[str, Any],
) -> tuple[dict[str, Any], bool]:
    """Return a mutable copy for ``source_view`` plus whether legacy scalar STEBBS was projected."""
    read_doc = _thaw_copy(working)
    if not isinstance(read_doc, dict):
        return {}, False
    section = read_section(read_doc, "model", "physics")
    if section.rejected:
        read_doc["model"] = {"physics": REFUSED}
    elif section.mapping is not None:
        physics = read_doc["model"]["physics"]
        _read_old_names(physics)
        master = read_stebbs_master(physics)
        if master.shape == "legacy_scalar":
            physics["stebbs"] = {"enabled": master.code != 0}
            return read_doc, True
        if master.shape in {
            "mixed_malformed_block",
            "unreadable_nested_enabled",
            "unreadable_legacy_scalar",
        }:
            physics["stebbs"] = REFUSED
    return read_doc, False


def _inspect_physics_switches(
    physics: Mapping[str, Any],
    effective_written: Mapping[str, str],
    switch_errors: dict[str, InvalidFieldValue],
    null_switch_errors: dict[str, InvalidFieldValue],
    always_report: set[str],
) -> None:
    """Inspect top-level and nested STEBBS physics switches."""
    for leaf in _TOP_LEVEL_PHYSICS_SWITCHES:
        if leaf not in physics:
            continue
        canonical = f"model.physics.{leaf}"
        written = _display_switch_path(canonical, effective_written)
        raw_entry = physics[leaf]
        if _is_explicit_null(raw_entry):
            null_err = InvalidFieldValue(
                written,
                f"{written} has null value and cannot be evaluated.",
                code=absent_field_code(canonical),
            )
            if canonical in _REQUIRED_PHYSICS_SWITCH_PATHS:
                null_switch_errors[canonical] = null_err
            else:
                switch_errors[canonical] = null_err
            continue
        err = _check_physics_enum_entry(canonical, leaf, raw_entry, written)
        if err is not None:
            switch_errors[canonical] = err

    raw_stebbs = read_stebbs_master(physics).block
    if raw_stebbs is not None:
        _inspect_stebbs_switches(
            raw_stebbs,
            effective_written,
            switch_errors,
            null_switch_errors,
            always_report,
        )


def _inspect_stebbs_switches(
    raw_stebbs: Mapping[str, Any],
    effective_written: Mapping[str, str],
    switch_errors: dict[str, InvalidFieldValue],
    null_switch_errors: dict[str, InvalidFieldValue],
    always_report: set[str],
) -> None:
    """Inspect switches inside a nested ``model.physics.stebbs`` block."""
    enabled = raw_stebbs.get("enabled", False)
    err = _check_stebbs_enabled_entry(enabled)
    if err is not None:
        switch_errors["model.physics.stebbs.enabled"] = err
    elif not _parse_stebbs_enabled_value(_unwrap_entry(enabled)):
        _inspect_inactive_stebbs_switches(
            raw_stebbs, effective_written, switch_errors, always_report
        )
        return

    for leaf in _STEBBS_SUBORDINATE_SWITCHES:
        if leaf not in raw_stebbs:
            continue
        canonical = f"model.physics.stebbs.{leaf}"
        written = _display_switch_path(canonical, effective_written)
        raw_entry = raw_stebbs[leaf]
        if _is_explicit_null(raw_entry):
            if leaf in DEPRECATED_STEBBS_SWITCHES:
                continue
            null_switch_errors[canonical] = InvalidFieldValue(
                written,
                f"{written} has null value and cannot be evaluated.",
                code=absent_field_code(canonical),
            )
            continue
        err = _check_physics_enum_entry(canonical, leaf, raw_entry, written)
        if err is not None:
            switch_errors[canonical] = err


def _inspect_inactive_stebbs_switches(
    raw_stebbs: Mapping[str, Any],
    effective_written: Mapping[str, str],
    switch_errors: dict[str, InvalidFieldValue],
    always_report: set[str],
) -> None:
    """Record invalid disabled selectors independently of consuming rules."""
    for leaf in _STEBBS_SUBORDINATE_SWITCHES:
        if leaf not in raw_stebbs:
            continue
        raw_entry = thaw_for_source_view(raw_stebbs[leaf])
        try:
            state, _ = classify_inactive_stebbs_switch(leaf, raw_entry)
            if isinstance(raw_entry, Mapping) and raw_entry.get("ref") is not None:
                Reference.model_validate(raw_entry["ref"], extra="forbid")
        except ValidationError:
            state = "invalid"
        if state in {"selector", "placeholder"}:
            continue
        canonical = f"model.physics.stebbs.{leaf}"
        written = _display_switch_path(canonical, effective_written)
        reason = "cannot be a boolean" if state == "boolean" else "is invalid"
        switch_errors[canonical] = InvalidFieldValue(
            written,
            f"{written} {reason}, got {_unwrap_enum_scalar(raw_entry)!r}.",
            code=_switch_code(raw_entry, written),
        )
        always_report.add(canonical)


def publish_unconditional_switch_errors(
    inspection: SwitchInspection, invalid_out: dict[str, InvalidFieldValue]
) -> None:
    """Publish disabled-selector errors once, keyed by the written path."""
    for canonical in sorted(inspection.always_report):
        error = inspection.switch_errors[canonical]
        invalid_out.setdefault(error.path, error)


def _inspect_site_irrigation_switches(
    sites: Sequence[Any],
    switch_errors: dict[str, InvalidFieldValue],
) -> None:
    """Inspect per-site ``irrigation.daywat.*`` weekday switches."""
    for site_idx, site in enumerate(sites):
        daywat = read_section(site, "properties", "irrigation", "daywat").mapping
        if not isinstance(daywat, Mapping):
            continue
        for day in IRRIGATION_WEEKDAYS:
            if day not in daywat:
                continue
            pattern = f"sites.*.properties.irrigation.daywat.{day}"
            concrete = f"sites[{site_idx}].properties.irrigation.daywat.{day}"
            raw_day = daywat[day]
            if read_source(pattern, raw_day) is REFUSED:
                switch_errors[concrete] = _describe_refused_source(
                    pattern, raw_day, concrete
                )


def flatten_valid_selectors(data):
    """Preserve refused selector trees so folding cannot discard bad outer metadata."""
    from .rules.typed_view import selector_tree_valid  # ruff: ignore[import-outside-top-level]

    physics = read_section(data, "model", "physics").mapping
    if not isinstance(physics, dict):
        return

    def refused(value):
        return isinstance(value, Mapping) and not selector_tree_valid(value)

    stebbs = physics.get("stebbs")
    nested = {}
    if isinstance(stebbs, dict) and "value" not in stebbs:
        nested = {
            key: value
            for key, value in stebbs.items()
            if (key in STEBBS_PUBLIC_KEY_ALIASES or key in _STEBBS_SUBORDINATE_SWITCHES)
            and refused(value)
        }
    storage = physics.get("storage_heat")
    ohm = storage.get("ohm") if isinstance(storage, dict) else None
    include = ohm.get("include_qf") if isinstance(ohm, dict) else None
    invalid_include = refused(include)
    invalid = {
        key: value
        for key, value in physics.items()
        if key != "stebbs" and refused(value)
    }
    # Check both spellings before masking either one.
    if (invalid or nested or invalid_include) and (clashes := find_spelling_clashes(data)):
        raise clashes[0][1]
    if invalid_include:
        # The OHM fold requires a scalar predicate to recognise the family.
        # Mask only that leaf and keep both levels of reference metadata.
        masked = {**storage, "ohm": {**ohm, "include_qf": False}}
        if not refused(masked):
            physics["storage_heat"] = masked
            invalid.pop("storage_heat", None)
    for key in invalid:
        del physics[key]
    for key in nested:
        del stebbs[key]
    try:
        flatten_physics_in_config(data)
    finally:
        for key, value in invalid.items():
            physics[PHYSICS_PUBLIC_KEY_ALIASES.get(key, key)] = value
        for key, value in nested.items():
            stebbs[STEBBS_PUBLIC_KEY_ALIASES.get(key, key)] = value
        if invalid_include:
            if "ohm_inc_qf" in physics:
                physics["ohm_inc_qf"] = include
            else:
                # An invalid family shape prevented the fold altogether.
                physics["storage_heat"] = storage


def inspect_switches(
    data: Any,
    *,
    written_paths: Mapping[str, str] | None = None,
    pre_normalised: bool = False,
) -> SwitchInspection:
    """Inspect every gating switch in *data* once, returning ``source_view`` and errors.

    ``switch_errors`` holds every present switch whose non-null value is invalid
    (plus explicit nulls on non-required switches such as ``stebbs.enabled``
    and ``irrigation.daywat.*``).
    ``null_switch_errors`` holds explicit nulls on ``REQUIRED_PHYSICS_OPTIONS``
    and ``REQUIRED_STEBBS_SWITCHES`` so schema-gated rules can still report
    ``unknown`` applicability while ``physics_params`` continues to report the
    null parameter itself.
    """
    if not isinstance(data, Mapping):
        return SwitchInspection(
            src_view=data,
            written_paths={},
            switch_errors={},
            null_switch_errors={},
            site_count=0,
        )

    effective_written = capture_written_switch_paths(data)
    if written_paths:
        effective_written.update(written_paths)

    # Entry has already checked the original schema. A migrated document
    # can still contain a legacy value that did not name any method.
    working = extract_source_slice(data)
    if not pre_normalised and not read_section(working, "model", "physics").rejected:
        with suppress(SpellingClashError, TypeError, ValueError):
            flatten_valid_selectors(working)

    read_doc, _ = _prepare_read_doc(working)
    src_view = source_view(read_doc)

    sites = working.get("sites")
    site_count = len(sites) if isinstance(sites, (list, tuple)) else 0

    always_report: set[str] = set()
    switch_errors: dict[str, InvalidFieldValue] = {}
    null_switch_errors: dict[str, InvalidFieldValue] = {}

    physics = read_section(working, "model", "physics").mapping
    if isinstance(physics, Mapping):
        _inspect_physics_switches(
            physics, effective_written, switch_errors, null_switch_errors, always_report
        )

    if isinstance(sites, (list, tuple)):
        _inspect_site_irrigation_switches(sites, switch_errors)

    return SwitchInspection(
        src_view=src_view,
        written_paths=effective_written,
        switch_errors=switch_errors,
        always_report=frozenset(always_report),
        null_switch_errors=null_switch_errors,
        site_count=site_count,
    )


def _concrete_source_path(source_pattern: str, site_idx: int) -> str:
    if "*" in source_pattern:
        return source_pattern.replace(".*", f"[{site_idx}]", 1)
    return source_pattern


def _collect_unknown_condition_sources(
    condition: Any,
    site_idx: int,
    inspection: SwitchInspection,
    extra_errors: dict[str, InvalidFieldValue],
) -> list[str]:
    """Return written switch paths that caused *condition* to evaluate to ``None``."""
    blocked: list[str] = []
    for source_pattern in sorted(_sources_of(condition)):
        concrete = _concrete_source_path(source_pattern, site_idx)
        if concrete in inspection.switch_errors:
            err = inspection.switch_errors[concrete]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)
        elif concrete in inspection.null_switch_errors:
            err = inspection.null_switch_errors[concrete]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)
        elif source_pattern in inspection.switch_errors:
            err = inspection.switch_errors[source_pattern]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)
        elif source_pattern in inspection.null_switch_errors:
            err = inspection.null_switch_errors[source_pattern]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)
    return blocked


def _evaluate_pattern_read_when(
    graph: Any,
    pattern: str,
    inspection: SwitchInspection,
    extra_errors: dict[str, InvalidFieldValue],
) -> tuple[bool, list[str]]:
    """Evaluate one schema ``read_when`` pattern across all applicable sites."""
    cond = graph.condition(pattern)
    if cond == ALWAYS:
        return True, []

    cond_sources = _sources_of(cond)
    if not any("*" in src for src in cond_sources):
        concrete = pattern.replace(".*", "[0]") if "*" in pattern else pattern
        state = graph.is_read(inspection.src_view, concrete)
        if state is True:
            return True, []
        if state is None:
            found = _collect_unknown_condition_sources(
                cond, 0, inspection, extra_errors
            )
            # Refused ancestry cannot authorise a rule. Only a diagnosed
            # selector creates a blocked-by notice.
            return False, found
        return False, []

    if inspection.site_count == 0:
        blocked: list[str] = []
        for src in sorted(s for s in cond_sources if "*" not in s):
            if src in inspection.switch_errors:
                err = inspection.switch_errors[src]
                blocked.append(err.path)
                extra_errors.setdefault(err.path, err)
        return False, blocked

    any_applies = False
    unknown_blocked: list[str] = []
    for site_idx in range(inspection.site_count):
        concrete = pattern.replace(".*", f"[{site_idx}]", 1)
        state = graph.is_read(inspection.src_view, concrete)
        if state is True:
            any_applies = True
        elif state is None:
            unknown_blocked.extend(
                _collect_unknown_condition_sources(
                    cond, site_idx, inspection, extra_errors
                )
            )
    return any_applies, unknown_blocked


def _evaluate_schema_read_when(
    meta: RuleMetadata,
    inspection: SwitchInspection,
    extra_errors: dict[str, InvalidFieldValue],
) -> RuleApplicability | None:
    """Evaluate ``meta.read_when_paths`` via ``compile_activation_graph()``.

    Returns
    -------
    RuleApplicability or None
        ``RuleApplicability("does_not_apply")`` when every target is unread,
        ``RuleApplicability("unknown", blocked_by=...)`` when any target's read
        condition cannot be decided due to an invalid switch, or ``None`` when
        at least one target is read.
    """
    if not meta.read_when_paths:
        return None

    graph = compile_activation_graph()
    any_applies = False
    unknown_blocked: list[str] = []

    for pattern in meta.read_when_paths:
        applies, blocked = _evaluate_pattern_read_when(
            graph, pattern, inspection, extra_errors
        )
        any_applies = any_applies or applies
        unknown_blocked.extend(blocked)

    # The irrigation window rule rechecks each site against the graph.
    # An unknown weekday at one site cannot hide another site's active window.
    if unknown_blocked and not (any_applies and meta.rule_id == "irrigation"):
        return RuleApplicability(
            "unknown", blocked_by=tuple(dict.fromkeys(unknown_blocked))
        )
    if not any_applies:
        return RuleApplicability("does_not_apply")

    # vertical_layer_dimensions checks geometry arrays under EHC and also
    # SPARTACUS facet/veg arrays when net_radiation selects SPARTACUS; when
    # EHC is active and net_radiation is invalid, SPARTACUS applicability is
    # unknown so the rule must be held back rather than guessing.
    if (
        meta.rule_id == "vertical_layer_dimensions"
        and graph.is_read(inspection.src_view, _VERTICAL_LAYER_SPARTACUS_PATH) is None
    ):
        sp_cond = graph.condition("sites.*.properties.spartacus")
        found = _collect_unknown_condition_sources(sp_cond, 0, inspection, extra_errors)
        if found:
            return RuleApplicability("unknown", blocked_by=tuple(dict.fromkeys(found)))

    return None


def _switch_is_inactive_for_rule(
    rule_id: str,
    sw_pattern: str,
    inspection: SwitchInspection,
) -> bool:
    """Return True when *sw_pattern* is inactive and should not block *rule_id*."""
    graph = compile_activation_graph()
    if (
        rule_id == "stebbs_blocks_present"
        and sw_pattern in {"model.physics.storage_heat", "model.physics.ehc_surface_coupling"}
        and graph.is_read(inspection.src_view, "model.physics.stebbs.capacitance") is True
    ):
        # Active STEBBS requires both blocks without reading shared temperatures.
        return True
    if sw_pattern in _CONDITIONALLY_GATED_SWITCHES:
        return graph.is_read(inspection.src_view, sw_pattern) is False
    if (
        rule_id == "physics_params"
        and sw_pattern.startswith("model.physics.stebbs.")
        and sw_pattern != "model.physics.stebbs.enabled"
    ):
        return (
            graph.is_read(inspection.src_view, "model.physics.stebbs.capacitance")
            is False
        )
    return False


def _resolve_guard_view(
    view: TypedConfigView | Mapping[str, Any],
    raw_mapping: Mapping[str, Any],
) -> TypedConfigView:
    """Guards can read fields beyond the activation graph, including output settings."""
    if not isinstance(view, Mapping):
        return view
    from .rules.typed_view import (  # ruff: ignore[import-outside-top-level]
        TypedConfigView as _TypedConfigView,
    )

    return _TypedConfigView.from_mapping(raw_mapping)


def _blocking_switches(meta, inspection, extra_errors):
    """Collect invalid active switches, retaining errors for independent branches."""
    blocked: list[str] = []
    blocked_switches = set()
    for sw_pattern in meta.switch_paths:
        if _switch_is_inactive_for_rule(meta.rule_id, sw_pattern, inspection):
            continue
        if "*" in sw_pattern:
            for site_idx in range(inspection.site_count):
                concrete = _concrete_source_path(sw_pattern, site_idx)
                if concrete in inspection.switch_errors:
                    err = inspection.switch_errors[concrete]
                    blocked.append(err.path)
                    extra_errors.setdefault(err.path, err)
        elif sw_pattern in inspection.switch_errors:
            blocked_switches.add(sw_pattern)
            err = inspection.switch_errors[sw_pattern]
            blocked.append(err.path)
            extra_errors.setdefault(err.path, err)

    if blocked and meta.rule_id == "disabled_scheme_nullification":
        # The planner checks each branch independently. Report every bad active
        # switch above, but skip the combined rule only if both branches fail.
        emissions = "model.physics.emissions"
        if emissions not in blocked_switches or blocked_switches == {emissions}:
            blocked.clear()
    if blocked and _any_valid_switch_on(meta.rule_id, blocked_switches, inspection):
        blocked.clear()
    return tuple(dict.fromkeys(blocked))


def _source_view_value(src_view: Any, path: str) -> Any:
    """Return the switch at dotted *path* as the activation graph compares it.

    The source-view state is reduced to a code or boolean; ``None`` when the
    path cannot be read.
    """
    node = src_view
    for segment in path.split("."):
        if not isinstance(node, Mapping) or segment not in node:
            return None
        node = node[segment]
    return _plain(node, path.rsplit(".", 1)[-1])


def _any_valid_switch_on(
    rule_id: str,
    blocked_switches: set[str],
    inspection: SwitchInspection,
) -> bool:
    """Report whether *rule_id* applies on any one switch and a valid one is known on."""
    on_tests = _ANY_SWITCH_ON_RULES.get(rule_id)
    if on_tests is None:
        return False
    return any(
        is_on(_source_view_value(inspection.src_view, path))
        for path, is_on in on_tests.items()
        if path not in blocked_switches and path not in inspection.switch_errors
    )


def _none_needed(meta: RuleMetadata, inspection: SwitchInspection) -> bool:
    """Return whether the run needs none of the values that *meta* asks for.

    False where that is open: what the rule waits for then says why. Sites that
    are not written as a list leave every need open. An option whose needs
    another rule reports does not count, unless the rule also judges numbers
    that the run does not need.
    """
    waits_for = meta.waits_for
    judges_more = getattr(waits_for, "usable", ())
    apart_from = () if judges_more else getattr(waits_for, "apart_from", ())
    source = inspection.src_view
    if isinstance(source, Mapping) and isinstance(source.get("sites"), Mapping):
        return False
    graph = compile_activation_graph()
    return all(
        graph.is_required(
            inspection.src_view,
            _concrete_source_path(pattern, site_idx),
            apart_from=apart_from,
        )
        is False
        for site_idx in range(inspection.site_count)
        for pattern in meta.needs
    )


def decide_rule_applicability(
    meta: RuleMetadata,
    view: TypedConfigView | Mapping[str, Any],
    *,
    inspection: SwitchInspection | None = None,
    written_paths: Mapping[str, str] | None = None,
    has_start_date: bool = True,
    requires_start_date: bool = False,
    invalid_out: dict[str, InvalidFieldValue] | None = None,
) -> RuleApplicability:
    """Decide one rule's applicability in three values before its body runs."""
    raw_mapping = view if isinstance(view, Mapping) else view.raw
    if inspection is None:
        inspection = inspect_switches(raw_mapping, written_paths=written_paths)
    extra_errors: dict[str, InvalidFieldValue] = (
        invalid_out if invalid_out is not None else {}
    )

    # 1. Schema read_when conditions (compiled activation graph).
    schema_decision = _evaluate_schema_read_when(meta, inspection, extra_errors)
    if schema_decision is not None:
        return schema_decision

    # 2. Structural start-date guard for season-dependent planners.
    if requires_start_date and not has_start_date:
        return RuleApplicability("does_not_apply")

    # 3. Declared switch dependencies.
    blocked = _blocking_switches(meta, inspection, extra_errors)
    # These guards can establish an independent obligation (another enabled
    # facet, or a field that must always be finite). Their bodies check
    # only known active fields and unconditional constraints.
    if blocked and meta.rule_id not in {
        "same_surface_property_uniform", "physics_scheme_fields_present"
    }:
        return RuleApplicability("unknown", blocked_by=blocked)

    # 4. The values that the rule asks for: none of them is needed at any site.
    if meta.needs and _none_needed(meta, inspection):
        return RuleApplicability("does_not_apply")

    # 5. Declared rule-specific guard predicate.
    if meta.when is not None:
        guard_view = _resolve_guard_view(view, raw_mapping)
        try:
            applies = bool(meta.when(guard_view))
        except InvalidFieldValue as exc:
            written = _display_switch_path(exc.path, inspection.written_paths)
            rewritten = (
                exc
                if written == exc.path
                else InvalidFieldValue(written, str(exc), code=exc.code)
            )
            extra_errors.setdefault(rewritten.path, rewritten)
            return RuleApplicability("unknown", blocked_by=(rewritten.path,))
        if not applies:
            return RuleApplicability("unknown" if blocked else "does_not_apply", blocked_by=blocked)

    return RuleApplicability("applies")


def decide_catalogue_applicability(
    rules: Sequence[tuple[str, RuleMetadata]],
    view: TypedConfigView | Mapping[str, Any],
    *,
    written_paths: Mapping[str, str] | None = None,
    has_start_date: bool = True,
    start_date_rules: frozenset[str] = frozenset(),
    pre_normalised: bool = False,
) -> tuple[dict[str, RuleApplicability], dict[str, InvalidFieldValue]]:
    """Decide applicability for every rule in *rules* before any rule body runs."""
    raw_mapping = view if isinstance(view, Mapping) else view.raw
    inspection = inspect_switches(
        raw_mapping,
        written_paths=written_paths,
        pre_normalised=pre_normalised,
    )
    cached_view: TypedConfigView | None = None if isinstance(view, Mapping) else view
    decisions: dict[str, RuleApplicability] = {}
    invalid_fields: dict[str, InvalidFieldValue] = {}
    for rule_id, meta in rules:
        rule_view: TypedConfigView | Mapping[str, Any] = raw_mapping
        if meta.when is not None:
            if cached_view is None:
                cached_view = _resolve_guard_view(raw_mapping, raw_mapping)
            rule_view = cached_view
        decisions[rule_id] = decide_rule_applicability(
            meta,
            rule_view,
            inspection=inspection,
            has_start_date=has_start_date,
            requires_start_date=(rule_id in start_date_rules),
            invalid_out=invalid_fields,
        )
    return decisions, invalid_fields
