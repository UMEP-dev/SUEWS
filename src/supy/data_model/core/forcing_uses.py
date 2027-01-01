"""Tie the forcing to the configuration by calculated values (``value_uses``).

The forcing registry states it once (``requirement_rules``). Here each rule of it becomes
a condition on the options of ``model.physics``, so that the field graph ties them to the
columns and a validation rule can ask for it.

A site has values that are worked out from the hours with sunshine in the forcing file
and the place and clock of the site.
"""

from __future__ import annotations

from typing import TYPE_CHECKING

from ..forcing import FORCING_REGISTRY
from .physics_families import canonical_physics_name
from .read_when import is_in, read_when
from .value_use import STEP, TIME, Each, ValueUse

if TYPE_CHECKING:
    from ..forcing import RequirementRule

__all__ = ["NEEDS", "needs_of_options", "sunshine_at_night"]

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


def sunshine_at_night() -> tuple[ValueUse, ...]:
    """Return the uses ``sunshine_at_night.X`` of a site, for one forcing file.

    They say how many hours with sunshine fall at night, and when the first one ends, by
    the clock of the file. Both come from ``when``, so the night is worked out once.
    """
    clock = "src/suews/src/suews_util_time.f95:SUEWS_cal_clock"
    when = "@sunshine_at_night.when"
    reads = {
        "clock": "model.control.forcing.timestamp_reference",
        "lat": ".lat",
        "lng": ".lng",
        "timezone": ".timezone",
        "when": "@forcing.sunshine.when",
    }
    by = "forcing_kernels:when_at_night"
    return (
        ValueUse(when, reads, by=by, at=clock, unit=STEP),
        *(
            ValueUse(
                f"@sunshine_at_night.{name}",
                {"when": when},
                by=f"forcing_kernels:{name}_of",
                at=clock,
                unit=unit,
            )
            for name, unit in {"hours": "1", "first": TIME}.items()
        ),
    )
