"""Declare comparisons between local fields and read their numeric bounds."""

from collections.abc import Iterator
from dataclasses import dataclass
from typing import Literal


@dataclass(frozen=True)
class Compare[T]:
    """A relation between local names on a model or bound fields in a plan."""

    left: T
    op: Literal["<"]
    right: T


def _declared_bounds(model, field_name: str) -> Iterator[tuple[str, float | None]]:
    """Yield the model's numeric limits in metadata order, including repeats."""
    for item in model.model_fields[field_name].metadata:
        for key in ("ge", "le", "gt", "lt"):
            if hasattr(item, key):
                yield key, getattr(item, key)


def _field_bounds(model, field_name: str) -> tuple[float | None, float | None]:
    """Keep the last inclusive limits for the converter's existing clipping policy."""
    limits = dict(_declared_bounds(model, field_name))
    return limits.get("ge"), limits.get("le")
