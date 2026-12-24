"""Ask the rule catalogue whether a built configuration is acceptable.

``SUEWSConfig`` runs its cross-field checks when it is loaded and again at the
engine handoff. For a rule named here it does not check for itself: it hands
the catalogue the fields that rule declares in ``reads``, taken from the live
model, and refuses what the catalogue refuses. The rule therefore exists once
for ``suews validate``, the loader and ``run()``. One difference is intended:
a file's text ``"0.3"`` is a number, because the loader converts it, while text
assigned to a built model is not.
"""

from collections.abc import Collection, Mapping
from dataclasses import dataclass, field as dataclass_field
from functools import cache
from numbers import Real
import re
from types import NoneType, UnionType
from typing import TYPE_CHECKING, Annotated, Any, Union, get_args, get_origin

from pydantic import BaseModel

from ..core.field_errors import RuleFinding
from ..core.hydro import StorageDrainParams
from ..core.type import RefValue
from .catalogue import RulesRegistry, ValidationContext, ValidationResult
from .pipeline.document import deep_freeze
from .pipeline.report_schema import public_yaml_path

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
def _takes_only_numbers(owner: type[BaseModel], name: str) -> bool:
    """Return whether the field *name* of *owner* is a number, null apart."""
    field = owner.model_fields.get(name)
    kinds, waiting = set(), [field.annotation if field else None]
    while waiting:
        kind = waiting.pop()
        parts = get_args(kind)
        if isinstance(kind, type) and issubclass(kind, RefValue):
            parts = (kind.model_fields["value"].annotation,)
        if get_origin(kind) is Annotated:
            parts = parts[:1]
        if parts and get_origin(kind) in {Annotated, Union, UnionType, None}:
            waiting.extend(parts)
        else:
            kinds.add(kind)
    return bool(kinds & {int, float}) and kinds <= {int, float, NoneType}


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
        if isinstance(value, StorageDrainParams) and value.is_placeholder():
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
        if isinstance(value, RefValue) or not isinstance(
            value, (BaseModel, Mapping, list, tuple, NoneType)
        ):
            self.unreadable[path] = f"must be a block of settings, got {value!r}"
            return dict.fromkeys(wanted)
        if isinstance(value, Mapping):
            return {
                name: self.read(value.get(name), sub, f"{path}.{name}".lstrip("."))
                for name, sub in wanted.items()
            }
        if not isinstance(value, BaseModel):
            return deep_freeze(value)
        block = {}
        for name, sub in wanted.items():
            place = f"{path}.{name}".lstrip(".")
            item = getattr(value, name, None)
            block[name] = self.read(item, sub, place)
            if name in type(value).model_fields and name not in value.__dict__:
                self.unreadable[place] = _REMOVED
            elif not sub and _takes_only_numbers(type(value), name):
                item = getattr(item, "value", item)
                if isinstance(item, Mapping):
                    item = item.get("value", item)
                if isinstance(item, bool) or not isinstance(item, (Real, NoneType)):
                    self.unreadable[place] = f"must be a number, got {item!r}"
        return block


def _ask(
    config: "SUEWSConfig", rule_ids: Collection[str]
) -> tuple[list[ValidationResult], list[RuleFinding]]:
    """Return what *rule_ids* say, and the values they could not judge."""
    live = _LiveDocument()
    context = ValidationContext(
        live.read(config, _wanted_fields(rule_ids)), model=config
    )
    results, records = RulesRegistry(rule_ids=rule_ids).run_validation_with_records(
        context
    )
    named = {_place(r) for r in results if r.status == "ERROR"}
    unread = []
    for record in records:
        applies = record.status != "not_applicable"
        reads = RulesRegistry.get_metadata(record.rule_id).reads
        faults = {
            path: what
            for path, what in live.unreadable.items()
            # A removed field may be the one that decides whether a rule applies.
            if (applies or what == _REMOVED)
            and any(_within(read, re.sub(r"\[\d+\]", ".*", path)) for read in reads)
        }
        for path in record.blocked_by or ():
            if path in _INTERVALS:
                value = config.model.control
                for name in path.split(".")[2:]:
                    value = getattr(value, name)
                value = getattr(value, "value", value)
                faults[path] = f"must be a whole number of seconds, got {value!r}"
        for path, what in faults.items():
            if any(_within(place, path) for place in named if place):
                continue
            named.add(path)
            site = _SITE.match(path)
            unread.append(
                RuleFinding(
                    rule_id=record.rule_id,
                    code="value.wrong_type",
                    message=f"{path} {what}",
                    path=path,
                    site_index=int(site.group(1)) if site else None,
                )
            )
    return results, unread


def _within(path: str, block: str) -> bool:
    return path == block or path.startswith((f"{block}.", f"{block}["))


def _place(result: ValidationResult) -> str | None:
    """Return the full path of what *result* is about."""
    path = result.path or result.parameter
    return public_yaml_path(path, site_index=result.site_index) or path


def judge_model(config: "SUEWSConfig", rule_ids: Collection[str]) -> list[RuleFinding]:
    """Return what the catalogue rules *rule_ids* refuse in *config*.

    The live values are judged, defaults included, because those are what the
    engine receives. A rule that crashes is a refusal too, and so is a value
    of a kind that its field does not take: the configuration has not been
    shown to be acceptable. The end of the irrigation season is not held
    against the length of the year here: which year a run covers depends on
    its forcing, so ``run()`` and the report check that.
    """
    results, unread = _ask(config, rule_ids)
    return [*(_finding(r) for r in results if r.status == "ERROR"), *unread]


def remarks_on_model(
    config: "SUEWSConfig", rule_ids: Collection[str]
) -> list[RuleFinding]:
    """Return what the catalogue rules *rule_ids* remark on *config* without refusing."""
    results, _ = _ask(config, rule_ids)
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
