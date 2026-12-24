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
from typing import TYPE_CHECKING, Any

from pydantic import BaseModel

from ..core.field_errors import RuleFinding
from ..core.hydro import StorageDrainParams
from ..core.type import RefValue
from .catalogue import RulesRegistry, ValidationContext, ValidationResult
from .pipeline.document import deep_freeze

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


def _wanted_fields(rule_ids: Collection[str]) -> dict[str, Any]:
    """Nest the ``reads`` of *rule_ids* by name; an empty dict takes the whole value."""
    tree: dict[str, Any] = {}
    for rule_id in rule_ids:
        for path in RulesRegistry.get_metadata(rule_id).reads:
            node = tree
            for part in path.split("."):
                node = node.setdefault(part, {})
    return tree


def _live(value: Any, wanted: Mapping[str, Any]) -> Any:
    """Return the *wanted* part of *value* as a document, values unconverted.

    A field that was deleted from the model reads as null. An object the rules
    cannot hold (``pandas.NA``) reads as its text, which is not a number, and in
    place of a block as a block whose fields are all null.
    """
    if isinstance(value, RefValue):
        value = value.value
    if "*" in wanted and isinstance(value, (list, tuple)):
        return [_live(item, wanted["*"]) for item in value]
    if wanted and isinstance(value, Mapping):
        return {k: _live(value.get(k), sub) for k, sub in wanted.items()}
    if isinstance(value, StorageDrainParams) and value.is_placeholder():
        # The file has no such block; its defaults are not values of the user.
        return {}
    if wanted and isinstance(value, BaseModel):
        return {k: _live(getattr(value, k, None), sub) for k, sub in wanted.items()}
    if isinstance(value, BaseModel):
        return value.model_dump(round_trip=True, warnings=False)
    try:
        return deep_freeze(value)
    except TypeError:
        return dict.fromkeys(wanted) if wanted else repr(value)


def _ask(config: "SUEWSConfig", rule_ids: Collection[str]) -> list[ValidationResult]:
    context = ValidationContext(_live(config, _wanted_fields(rule_ids)), model=config)
    results, _ = RulesRegistry(rule_ids=rule_ids).run_validation_with_records(context)
    return results


def judge_model(config: "SUEWSConfig", rule_ids: Collection[str]) -> list[RuleFinding]:
    """Return what the catalogue rules *rule_ids* refuse in *config*.

    The live values are judged, defaults included, because those are what the
    engine receives. A rule that crashes is a refusal too: the configuration
    has not been shown to be acceptable. The end of the irrigation season is
    not held against the length of the year here: which year a run covers
    depends on its forcing, so ``run()`` and the report check that.
    """
    return [
        RuleFinding(
            rule_id=result.rule_id,
            code=result.code,
            message=result.message,
            path=result.path or result.parameter,
            site_index=result.site_index,
            fix=result.suggested_value,
        )
        for result in _ask(config, rule_ids)
        if result.status == "ERROR"
    ]


def remarks_on_model(config: "SUEWSConfig", rule_ids: Collection[str]) -> list[str]:
    """Return what the catalogue rules *rule_ids* remark on *config* without refusing."""
    return [
        result.message
        for result in _ask(config, rule_ids)
        if result.status in {"WARNING", "INFO"}
    ]
