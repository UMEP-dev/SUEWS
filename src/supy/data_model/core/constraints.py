"""Declare comparisons between local fields and read their inclusive bounds."""

from dataclasses import dataclass
from typing import Literal


@dataclass(frozen=True)
class Compare[T]:
    """A relation between local names on a model or bound fields in a plan."""

    left: T
    op: Literal["<"]
    right: T


def _field_bounds(model, field_name: str) -> tuple[float | None, float | None]:
    """Return the ``ge``/``le`` bounds declared on a data-model field."""
    lower = upper = None
    for item in model.model_fields[field_name].metadata:
        lower = getattr(item, "ge", lower)
        upper = getattr(item, "le", upper)
    return lower, upper
