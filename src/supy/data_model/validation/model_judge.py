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
from .catalogue import RulesRegistry, ValidationContext
from .pipeline.document import deep_freeze

if TYPE_CHECKING:
    from ..core.config import SUEWSConfig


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

    A field that was deleted from the model reads as null, and an object the
    rules cannot hold (``pandas.NA``) as its text, which is not a number.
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
        return repr(value)


def judge_model(config: "SUEWSConfig", rule_ids: Collection[str]) -> list[RuleFinding]:
    """Return what the catalogue rules *rule_ids* refuse in *config*.

    The live values are judged, defaults included, because those are what the
    engine receives. A rule that crashes is a refusal too: the configuration
    has not been shown to be acceptable.
    """
    document = _live(config, _wanted_fields(rule_ids))
    results, _ = RulesRegistry(rule_ids=rule_ids).run_validation_with_records(
        ValidationContext(document, model=config)
    )
    return [
        RuleFinding(
            rule_id=result.rule_id,
            code=result.code,
            message=result.message,
            path=result.path or result.parameter,
            site_index=result.site_index,
            fix=result.suggested_value,
        )
        for result in results
        if result.status == "ERROR"
    ]
