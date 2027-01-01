"""Say which columns of the forcing the chosen options need (``value_uses``).

The forcing registry states it once (``requirement_rules``). Here each rule of it becomes
a condition on the options of ``model.physics``, so that the field graph ties them to the
columns and a validation rule can ask for it.
"""

from __future__ import annotations

from typing import TYPE_CHECKING

from ..forcing import FORCING_REGISTRY
from .physics_families import canonical_physics_name
from .read_when import is_in, read_when
from .value_use import Each, ValueUse

if TYPE_CHECKING:
    from ..forcing import RequirementRule

__all__ = ["NEEDS", "needs_of_options"]

#: Stands in front of the column in the name of each result.
NEEDS = "needs"


def _options(rule: RequirementRule) -> Each:
    """Return the options that make up a rule, as an input that is empty if it is not met."""
    met = [
        is_in(f".{field}", *(canonical_physics_name(field, code) for code in codes))
        for field, codes in rule.conditions.items()
    ]
    return Each(".{each}", tuple(rule.conditions), read_when(met))


def needs_of_options() -> tuple[ValueUse, ...]:
    """Return ``needs.X`` for each column X: how many of the chosen options need it.

    It is 0 where none does, so a rule asks for ``model.physics.needs.qn > 0``.
    """
    return tuple(
        ValueUse(
            f"@{NEEDS}.{column}",
            {f"options_{n}": _options(rule) for n, rule in enumerate(rules)},
            by="forcing_kernels:how_many",
            at="src/supy/data_model/forcing/variables.py:_FORCING_REQUIREMENT_RULES",
            unit="1",
        )
        for column, rules in FORCING_REGISTRY.asked_for.items()
    )
