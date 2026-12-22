"""Ask the rule catalogue whether a built configuration is acceptable.

``SUEWSConfig`` runs its cross-field checks when it is loaded and again at the
engine handoff. For a rule named here it does not check for itself: it hands
the catalogue the fields that rule declares in ``reads``, taken from the live
model, and refuses what the catalogue refuses. The rule therefore exists once,
and ``suews validate``, the loader and ``run()`` cannot disagree on it.
"""

from collections.abc import Collection
from typing import TYPE_CHECKING, Any

from ..core.field_errors import RuleFinding
from .catalogue import RulesRegistry, ValidationContext

if TYPE_CHECKING:
    from ..core.config import SUEWSConfig


def _selection(rule_ids: Collection[str]) -> dict[str, Any]:
    """Turn the ``reads`` of *rule_ids* into a ``model_dump(include=...)`` tree."""
    tree: dict[str, Any] = {}
    for rule_id in rule_ids:
        for path in RulesRegistry.get_metadata(rule_id).reads:
            *parents, leaf = path.replace("*", "__all__").split(".")
            node: Any = tree
            for part in parents:
                node = node.setdefault(part, {})
                if node is True:
                    # A shorter path already takes the whole block.
                    break
            else:
                node[leaf] = True
    return tree


def judge_model(config: "SUEWSConfig", rule_ids: Collection[str]) -> list[RuleFinding]:
    """Return what the catalogue rules *rule_ids* refuse in *config*.

    The live values are judged, defaults included, because those are what the
    engine receives. A rule that could not run (it crashed, or an input it
    reads has an invalid value) is a refusal too: the configuration has not
    been shown to be acceptable.
    """
    data = config.model_dump(
        include=_selection(rule_ids), round_trip=True, warnings=False
    )
    results, records = RulesRegistry(rule_ids=rule_ids).run_validation_with_records(
        ValidationContext(data, model=config)
    )
    findings = [
        RuleFinding(
            rule_id=result.rule_id,
            code=result.code,
            message=result.message,
            path=result.parameter,
            site_index=result.site_index,
        )
        for result in results
        if result.status == "ERROR"
    ]
    if not findings:
        findings = [
            RuleFinding(
                rule_id=record.rule_id,
                code="config.invalid_state",
                message=f"{record.rule_id} could not be checked: {record.blocked_by}",
            )
            for record in records
            if record.status in {"blocked", "incomplete"}
        ]
    return findings
