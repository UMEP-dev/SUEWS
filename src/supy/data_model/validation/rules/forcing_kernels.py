"""Steps for the rules that hold the forcing against the configuration."""

from __future__ import annotations

from collections.abc import Mapping
from typing import Any

__all__ = ["how_many"]


def how_many(**options: Mapping[str, Any]) -> int:
    """Return how many options there are in all groups together."""
    return sum(map(len, options.values()))
