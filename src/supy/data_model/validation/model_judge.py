"""Ask the rule catalogue whether a built configuration is acceptable.

``SUEWSConfig`` runs its cross-field checks when it is loaded and again at the
engine handoff. For a rule named here it does not check for itself: it hands
the catalogue the fields that rule declares in ``reads``, taken from the live
model, and refuses what the catalogue refuses. The rule therefore exists once
for ``suews validate``, the loader and ``run()``. One difference is intended:
a file's text ``"0.3"`` is a number, because the loader converts it, while text
assigned to a built model is not.
"""

from collections.abc import Collection, Iterator, Mapping
from dataclasses import dataclass, field as dataclass_field
from functools import cache
from math import isfinite
from numbers import Real
import re
from types import NoneType, UnionType
from typing import TYPE_CHECKING, Annotated, Any, Union, get_args, get_origin

import pandas as pd
from pydantic import BaseModel

from ..core.field_errors import InvalidFieldValue, RuleFinding
from ..core.hydro import BaseStorageParams
from ..core.surface import VerticalLayers
from ..core.type import RefValue, is_non_finite_value
from .catalogue import RulesRegistry, ValidationContext, ValidationResult
from .deciding_rules import REPLACED, judged_once
from .pipeline.document import deep_freeze
from .pipeline.report_schema import public_yaml_path
from .read_conditions import ReadConditionError, compile_activation_graph
from .rules.typed_view import model_integer

if TYPE_CHECKING:
    from ..core.config import SUEWSConfig


#: What the model asks about dates, output settings and the observed soil layer.
SCHEDULE_RULES = (
    "soil_observation_consistency",
    "geographic",
    "irrigation_weekday_flags",
    "irrigation",
    "output_frequency_timestep",
    "output_daylight_timezone",
)
#: What it asks about nulls, and about irrigation inputs without a default.
SCHEME_NULL_RULES = ("active_scheme_nulls", "irrigation_engine_inputs_present")
#: What it asks about the fields that every site must have.
SITE_RULES = ("geographic", "site_required_scheme_fields", "roughness_length_order")
#: What it asks about the inputs that the chosen schemes need together.
SCHEME_RULES = (
    "option_dependencies",
    "rsl_building_frontal_area",
    "dyohm_storage_inputs",
    "spartacus_geometry",
)
#: What it asks about each value that a scheme reads, and about the building
#: envelope whether or not a scheme reads it.
SCHEME_INPUT_RULES = (
    "physics_scheme_fields_present",
    "spartacus_inputs_present",
    "vertical_layer_dimensions",
    "building_envelope_layers",
    "site_scheme_scalars_present",
    "anthropogenic_emission_inputs_present",
)
#: What it asks about the ranges and orders of the values of the surfaces.
RANGE_RULES = (
    "soil_depth_capacity",
    "vegetation_lai_max_positive",
    "drainage_coefficients",
    "vegetation_albedo_range",
    "deciduous_porosity_range",
)

_INTERVALS = ("model.control.tstep", "model.control.output.freq")
_REMOVED = "was removed from the configuration"
_SITE = re.compile(r"sites\[(\d+)\]")


def _wanted_fields(rule_ids: Collection[str]) -> dict[str, Any]:
    """Nest the ``reads`` of *rule_ids* by name; an empty dict takes the whole value."""
    tree: dict[str, Any] = {}
    for rule_id in rule_ids:
        for path in RulesRegistry.get_metadata(rule_id).reads:
            node = tree
            for part in path.split("."):
                node = node.setdefault(part, {})
    return tree


@cache
def _kinds(owner: type[BaseModel], name: str) -> frozenset[Any]:
    """Return what the field *name* of *owner* takes.

    That is ``RefValue`` itself and what it holds, if the field takes one.
    """
    kinds, waiting = set(), [owner.model_fields[name].annotation]
    while waiting:
        kind = waiting.pop()
        parts = get_args(kind)
        if isinstance(kind, type) and issubclass(kind, RefValue):
            kinds.add(RefValue)
            parts = (kind.model_fields["value"].annotation,)
        if get_origin(kind) is Annotated:
            parts = parts[:1]
        if parts and get_origin(kind) in {Annotated, Union, UnionType, None}:
            waiting.extend(parts)
        else:
            kinds.add(kind)
    return frozenset(kinds)


class _NullBlock(str):
    """What is wrong with a null block: a fault only where the run needs the block."""

    __slots__ = ()


def _block_fault(value: Any, kinds: frozenset[Any]) -> str | None:
    """Return what is wrong with *value* where a block of settings belongs."""
    if (value is None and NoneType in kinds) or isinstance(value, list):
        return None  # `_LiveDocument` looks at a list
    if isinstance(value, BaseModel) and not isinstance(value, RefValue):
        return None
    wanted = (
        "list" if any(get_origin(k) is list for k in kinds) else "block of settings"
    )
    fault = f"must be a {wanted}, got a {type(value).__name__}"
    return _NullBlock(fault) if value is None else fault


def _value_fault(value: Any, kinds: frozenset[Any]) -> str | None:
    """Return what is wrong with *value* in a field that takes *kinds*."""
    if isinstance(value, RefValue) and RefValue in kinds:
        value = value.value
    if kinds & {int, float} and kinds <= {int, float, NoneType, RefValue}:
        if isinstance(value, bool) or not isinstance(value, (Real, NoneType)):
            # The text of a wrapper is only the value in it.
            shown = (
                f"RefValue({value!r})" if isinstance(value, RefValue) else repr(value)
            )
            return f"must be a number, got {shown}"
    elif value is pd.NA:
        return f"must be a value, got {value!r}"
    return None


def _fault(owner: BaseModel, name: str, *, is_block: bool) -> str | None:
    """Return what makes the field *name* of *owner* unreadable, if anything.

    A block of settings must be one and a number must be a number: nothing
    converts them between here and the engine.
    """
    if name not in type(owner).model_fields:
        return None
    if name not in owner.__dict__:
        return _REMOVED
    judge = _block_fault if is_block else _value_fault
    return judge(owner.__dict__[name], _kinds(type(owner), name))


def _holds_null(owner: BaseModel, name: str) -> bool:
    """Return whether *owner* has a null value in *name*, a field that takes one."""
    return isinstance(getattr(owner, name, None), RefValue) and RefValue in _kinds(
        type(owner), name
    )


@dataclass
class _LiveDocument:
    """The part of a model that some rules read, as a document.

    ``unreadable`` says, by path, what is wrong with a value of a kind that
    its field does not take. The rules look at a file that has been loaded and
    leave such values to the check of the field, but an assignment in Python
    is not checked, and the engine receives the value as it is.
    """

    unreadable: dict[str, str] = dataclass_field(default_factory=dict)

    def read(self, value: Any, wanted: Mapping[str, Any], path: str = "") -> Any:
        """Return the *wanted* part of *value*, with the values as they are."""
        if isinstance(value, RefValue) and not wanted:
            value = value.value
        if "*" in wanted and isinstance(value, (list, tuple)):
            return [
                self.read(item, wanted["*"], f"{path}[{index}]")
                for index, item in enumerate(value)
            ]
        if isinstance(value, BaseStorageParams) and value.is_placeholder():
            # The file has no such block; its defaults are not values of the user.
            return {}
        if wanted:
            return self._read_block(value, wanted, path)
        if isinstance(value, BaseModel):
            return value.model_dump(round_trip=True, warnings=False)
        try:
            return deep_freeze(value)
        except TypeError:
            return repr(value)

    def _read_block(self, value: Any, wanted: Mapping[str, Any], path: str) -> Any:
        if isinstance(value, Mapping):
            return {
                name: self.read(value.get(name), sub, f"{path}.{name}")
                for name, sub in wanted.items()
            }
        if value is None:
            return None
        if isinstance(value, RefValue) or not isinstance(value, BaseModel):
            self.unreadable[path] = (
                f"must be a block of settings, got a {type(value).__name__}"
            )
            return dict.fromkeys(wanted)
        block = {}
        for name, sub in wanted.items():
            place = f"{path}.{name}".lstrip(".")
            block[name] = self.read(getattr(value, name, None), sub, place)
            if block[name] is None and _holds_null(value, name):
                block[name] = {"value": None}  # as in a file: not a missing field
            fault = _fault(value, name, is_block=bool(sub))
            if fault is not None:
                self.unreadable[place] = fault
        if isinstance(value, VerticalLayers) and "veg_ext" in block:
            block["veg_ext"] = self.read(value.veg_ext_by_layer(), {}, path)
        return block


def model_context(
    config: "SUEWSConfig", rule_ids: Collection[str], live: _LiveDocument | None = None
) -> ValidationContext:
    """Return the live values that the rules *rule_ids* read in *config*."""
    document = (live or _LiveDocument()).read(config, _wanted_fields(rule_ids))
    return ValidationContext(document, model=config)


def _ask(config: "SUEWSConfig", rule_ids: Collection[str]) -> tuple[Any, Any, Any]:
    """Return what *rule_ids* say, the record of each, and the document they read."""
    live = _LiveDocument()
    context = model_context(config, rule_ids, live)
    results, records = RulesRegistry(rule_ids=rule_ids).run_validation_with_records(
        context
    )
    return results, records, live


def _is_read(config: "SUEWSConfig", path: str) -> bool:
    """Return whether the model reads the setting or block at *path*, if in doubt yes."""
    try:
        return compile_activation_graph().is_read(config, path) is not False
    except (KeyError, ReadConditionError):  # a block has no condition of its own
        return True


def _is_required(config: "SUEWSConfig", path: str) -> bool:
    """Return whether the run cannot do without the block at *path*, if in doubt yes."""
    try:
        return compile_activation_graph().is_required(config, path) is not False
    except (KeyError, ReadConditionError):  # a block has no condition of its own
        return True


def _non_finite_numbers(
    value: Any, path: str = "", *, needs_value: bool = False
) -> Iterator[tuple[str, float, bool]]:
    """Yield the place and value of each NaN or infinity below *value*.

    With each goes *needs_value*: whether the type of its field takes no null.
    """
    if isinstance(value, RefValue):
        value = value.value
    if isinstance(value, float):
        if not isfinite(value):
            yield path, value, needs_value
    elif isinstance(value, (list, tuple)):
        for index, item in enumerate(value):
            yield from _non_finite_numbers(item, f"{path}[{index}]")
    elif isinstance(value, Mapping):
        for name, item in value.items():
            yield from _non_finite_numbers(item, f"{path}.{name}")
    elif isinstance(value, BaseModel):
        never_null = getattr(type(value), "_non_optional_ref_fields", ())
        for name in type(value).model_fields:
            yield from _non_finite_numbers(
                getattr(value, name, None),
                f"{path}.{name}".lstrip("."),
                needs_value=name in never_null,
            )


def _null_is_refused(config: "SUEWSConfig", path: str, *, needs_value: bool) -> bool:
    """Return whether a null in place of the value at *path* would be refused.

    A field whose type takes no null refuses it as long as the model reads the field.
    """
    graph = compile_activation_graph()
    asks = graph.is_read if needs_value else graph.is_required
    while path:
        try:
            return asks(config, path) is not False
        except (KeyError, ReadConditionError):  # an hour of a profile, a list item
            path = re.sub(r"(\[\d+\]|\.?[^.\[\]]+)$", "", path)
    return True


def numbers_that_are_not_finite(config: "SUEWSConfig") -> list[RuleFinding]:
    """Return a refusal of each NaN and infinity in *config* that a run would refuse.

    A file may write them (``.nan``, ``.inf``) and a field takes them for
    numbers, but JSON has neither and the engine is given a null for each. So
    they are refused where a null would be, and left alone in a setting that
    the run does without.
    """
    findings = []
    for path, value, needs_value in _non_finite_numbers(config):
        if not _null_is_refused(config, path, needs_value=needs_value):
            continue
        site = _SITE.match(path)
        index = int(site.group(1)) if site else None
        place = public_yaml_path(path, site_index=index) or path
        findings.append(
            RuleFinding(
                rule_id=InvalidFieldValue.rule_id,
                code="value.not_finite",
                message=f"{place} needs a finite number, got {float(value)}",
                path=place,
                site_index=index,
            )
        )
    return findings


def _unread_findings(
    config: "SUEWSConfig",
    records: Collection[Any],
    unreadable: Mapping[str, str],
    named: set[str | None],
) -> list[RuleFinding]:
    """Return the values that no rule could judge though the model reads them."""
    findings = []
    for record in records:
        reads = RulesRegistry.get_metadata(record.rule_id).reads
        applies = record.status != "not_applicable"
        faults = {
            path: what
            for path, what in unreadable.items()
            # A removed field may be the one that decides whether a rule applies.
            if (applies or what == _REMOVED)
            and any(_is_read(config, place) for place in _reads_at(path, reads))
            and (not isinstance(what, _NullBlock) or _is_required(config, path))
        }
        for path in record.blocked_by or ():
            if path in _INTERVALS:
                value = config.model.control
                for name in path.split(".")[2:]:
                    value = getattr(value, name)
                value = getattr(value, "value", value)
                whole = model_integer(value) is not None
                need = "greater than 0" if whole else "a whole number of seconds"
                faults[path] = f"must be {need}, got {value!r}"
        for path, what in faults.items():
            if any(_within(place, path) for place in named if place):
                continue
            named.add(path)
            site = _SITE.match(path)
            findings.append(
                RuleFinding(
                    rule_id=record.rule_id,
                    code="value.wrong_type",
                    message=f"{path} {what}",
                    path=path,
                    site_index=int(site.group(1)) if site else None,
                )
            )
    return findings


def _reads_at(path: str, reads: Collection[str]) -> list[str]:
    """Return the *reads* of a rule at the field, or in the block, at *path*."""
    pattern = re.sub(r"\[\d+\]", ".*", path)
    return [
        path + read.removeprefix(pattern).replace(".*", "[0]")
        for read in reads
        if _within(read, pattern)
    ]


def _within(path: str, block: str) -> bool:
    return path == block or path.startswith((f"{block}.", f"{block}["))


def _place(result: ValidationResult) -> str | None:
    """Return the full path of what *result* is about."""
    path = result.path or result.parameter
    return public_yaml_path(path, site_index=result.site_index) or path


def _left_to_the_model(rule_ids: Collection[str]) -> list[str]:
    """Return those of *rule_ids* that nobody asks where a document is judged once.

    The others are asked on the document itself, or replaced by the rules.
    """
    return [
        rule_id
        for rule_id in rule_ids
        if rule_id not in REPLACED
        and RulesRegistry.get_metadata(rule_id).level == "run_ready"
    ]


def _holds_non_finite(value: Any) -> bool:
    """Return whether *value* is, or holds, a number that is infinite or not a number."""
    if isinstance(value, BaseModel):
        return any(map(_holds_non_finite, vars(value).values()))
    if isinstance(value, Mapping):
        return any(map(_holds_non_finite, value.values()))
    if isinstance(value, (list, tuple)):
        return any(map(_holds_non_finite, value))
    return is_non_finite_value(value)


def judge_model(
    config: "SUEWSConfig", rule_ids: Collection[str], *, at_handoff: bool = False
) -> list[RuleFinding]:
    """Return what the catalogue rules *rule_ids* refuse in *config*.

    The live values are judged, defaults included, because those are what the
    engine receives. A rule that crashes is a refusal too: the configuration
    has not been shown to be acceptable. At the engine handoff so is a value
    that the model reads and that is of a kind its field does not take; when a
    file is loaded, the check of the field has already looked at that. The end
    of the irrigation season is not held against the length of the year here:
    which year a run covers depends on its forcing, so ``run()`` and the
    report check that.
    """
    # A number that is infinite or none is a fault also where the run does not read it,
    # and so no rule tells of it. Loading can make one of what the file holds.
    if judged_once() and not _holds_non_finite(config):
        rule_ids = _left_to_the_model(rule_ids)
        if not rule_ids:
            return []
    results, records, live = _ask(config, rule_ids)
    refused = [
        r
        for r in results
        if r.status == "ERROR"
        # Text in a setting that nothing reads is kept until something does.
        and (r.rule_id != "invalid_field_value" or _is_read(config, _place(r)))
    ]
    findings = [_finding(r) for r in refused]
    if at_handoff:
        named = {_place(r) for r in refused}
        findings += _unread_findings(config, records, live.unreadable, named)
    return findings


def remarks_on_model(
    config: "SUEWSConfig", rule_ids: Collection[str]
) -> list[RuleFinding]:
    """Return what the catalogue rules *rule_ids* remark on *config* without refusing."""
    if judged_once():
        rule_ids = [rule_id for rule_id in rule_ids if rule_id not in REPLACED]
    results, _, _ = _ask(config, rule_ids)
    return [_finding(r) for r in results if r.status in {"WARNING", "INFO"}]


def _finding(result: ValidationResult) -> RuleFinding:
    return RuleFinding(
        rule_id=result.rule_id,
        code=result.code,
        message=result.message,
        path=_place(result),
        site_index=result.site_index,
        fix=result.suggested_value,
    )
