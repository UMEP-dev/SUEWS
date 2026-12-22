"""Pytest marker expressions of the CI test tiers.

Every CI test lane runs the expression ``ci_tiers.py LANE TIER`` prints, and
the core-test guard (``scripts/suews/check_core_guard.py``) judges a lane by
the same table. Only the physics step inside the wheel build spells its
expressions out (``.github/actions/build-suews/action.yml``), because
cibuildwheel takes one command string; ``test/tooling/test_core_guard.py``
fails when that copy differs from ``PHYSICS_TIERS``.
"""

from __future__ import annotations

from collections.abc import Iterable
import sys

AXES = ("tooling", "unit", "native", "physics")

PHYSICS_TIERS: dict[str, str] = {
    "smoke": "physics and smoke and not (medium or slow)",
    "core": "physics and (smoke or core) and not slow",
    "cfg": "physics and (smoke or cfg) and not slow",
    # Smoke, plus test_sample_output_exact.py, which the lane adds by node id.
    "physics-core": "physics and smoke and not (medium or slow)",
    "standard": "physics and (core or not slow)",
    "physics-full": "physics",
    "all": "physics",
}


def _standard_axis_tiers(axis: str) -> dict[str, str]:
    """Return the marker expressions for one non-physics axis."""
    return {
        "smoke": f"{axis} and smoke and not (medium or slow) and not qgis",
        "core": f"{axis} and (smoke or core) and not slow and not qgis",
        "cfg": f"{axis} and (smoke or cfg) and not slow and not qgis",
        "physics-core": f"{axis} and (core or not slow) and not qgis",
        "standard": f"{axis} and (core or not slow) and not qgis",
        "physics-full": f"{axis} and (core or not slow) and not qgis",
        "all": axis,
    }


ABI3_SMOKE_EXPRESSION = "smoke_bridge and not (medium or slow) and not qgis"
ABI3_SMOKE_TIERS: dict[str, str] = dict.fromkeys(PHYSICS_TIERS, ABI3_SMOKE_EXPRESSION)

LANE_TIERS: dict[str, dict[str, str]] = {
    "tooling": _standard_axis_tiers("tooling"),
    "unit": _standard_axis_tiers("unit"),
    "native": _standard_axis_tiers("native"),
    "physics": PHYSICS_TIERS,
    "os_compat": _standard_axis_tiers("os_compat"),
    "abi3_smoke": ABI3_SMOKE_TIERS,
}

# The tiers that may merge: they run every core test. A manual run can also ask
# for smoke, core or cfg, which leave some of them out.
READY_TIERS = ("physics-core", "standard", "physics-full")


def tier_expression(lane: str, tier: str) -> str:
    """Return the marker expression ``lane`` runs at ``tier``."""
    if lane not in LANE_TIERS:
        raise ValueError(f"unknown test lane {lane!r}; expected {list(LANE_TIERS)}")
    if tier not in PHYSICS_TIERS:
        raise ValueError(f"unknown test tier {tier!r}; expected {list(PHYSICS_TIERS)}")
    return LANE_TIERS[lane][tier]


def matches(expression: str, markers: Iterable[str]) -> bool:
    """Evaluate a pytest ``-m`` expression against a test's marker names."""
    # Deferred import so layout jobs without pytest installed can still import ci_tiers.
    from _pytest.mark.expression import (  # ruff: ignore[import-outside-top-level, import-private-name]
        Expression,
    )

    names = set(markers)
    return Expression.compile(expression).evaluate(
        lambda name, /, **_kwargs: name in names
    )


def main(argv: list[str] | None = None) -> int:
    """Print the marker expression for ``LANE TIER``."""
    args = sys.argv[1:] if argv is None else argv
    try:
        lane, tier = args
        print(tier_expression(lane, tier))
    except ValueError as exc:
        print(f"ci_tiers.py LANE TIER: {exc}", file=sys.stderr)
        return 2
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
