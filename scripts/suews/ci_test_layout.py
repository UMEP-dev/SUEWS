#!/usr/bin/env python3
"""Lay out the test jobs of one platform's wheel: lane cells and physics shards.

Called by the ``layout`` job in ``.github/workflows/build-wheels-reusable.yml``
with that call's inputs; writes one JSON value per line to ``$GITHUB_OUTPUT``
and to stdout:

``native_cells``
    The ``native`` jobs on the build Python, one per shard.
``abi3_smoke_cells``
    One smoke job for each other Python that installs the same wheel.
``os_compat_cells``
    The ``os_compat`` job on the build Python, when the call asks for it.
``physics_shards``
    The shard labels (``K-of-N``) of the separate physics jobs, or one empty
    label when the physics tests stay inside the wheel job.
``effective_split_tests``
    Whether the physics tests run in jobs of their own.
"""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import sys

if __package__:
    from .ci_tiers import PHYSICS_TIERS
else:
    sys.path.insert(0, str(Path(__file__).resolve().parent))
    from ci_tiers import PHYSICS_TIERS

# Tiers so small that a shard could come out empty, which pytest reports as
# exit code 5.
UNSHARDED_TIERS = ("smoke", "core", "cfg")

# ``physics-core`` is full-size on the other lanes but about 50 s of physics,
# so its physics tests stay inside the wheel job as well.
WHEEL_JOB_PHYSICS_TIERS = (*UNSHARDED_TIERS, "physics-core")


def shard_labels(count: int) -> list[str]:
    """Return ``["1-of-N", ..., "N-of-N"]``, or ``[""]`` for one shard."""
    if count <= 1:
        return [""]
    return [f"{k}-of-{count}" for k in range(1, count + 1)]


def lane_cells(
    lane: str, pythons: list[str], tier: str, shards: int = 1
) -> list[dict[str, str]]:
    """Return the job cells of one wheel lane."""
    return [
        {"python_version": python, "shard": label, "tier": tier, "lane": lane}
        for python in pythons
        for label in shard_labels(shards)
    ]


def physics_shards(split_tests: bool, tier: str, count: int) -> list[str]:
    """Return the physics shard labels; ``[""]`` keeps physics in the wheel job.

    A split layout has at least two shards: a single physics job would upload
    its metrics under the wheel job's artefact name (#2284).
    """
    if not split_tests or tier in WHEEL_JOB_PHYSICS_TIERS:
        return [""]
    return shard_labels(max(count, 2))


def layout(args: argparse.Namespace) -> dict[str, object]:
    """Return every output of the ``layout`` job by name."""
    build_python = args.full_python
    smoke_pythons = [
        p for p in dict.fromkeys(args.abi3_smoke_python) if p != build_python
    ]
    native_shards = 1 if args.tier in UNSHARDED_TIERS else args.native_shards
    shards = physics_shards(args.split_tests, args.tier, args.physics_shards)
    return {
        "native_cells": lane_cells("native", [build_python], args.tier, native_shards),
        "abi3_smoke_cells": lane_cells("abi3_smoke", smoke_pythons, args.tier),
        "os_compat_cells": lane_cells(
            "os_compat", [build_python] if args.include_os_compat else [], args.tier
        ),
        "physics_shards": shards,
        "effective_split_tests": shards != [""],
    }


def python_tags(raw: str) -> list[str]:
    """Parse a JSON array of Python tags."""
    tags = json.loads(raw)
    if not isinstance(tags, list) or not all(isinstance(tag, str) for tag in tags):
        raise ValueError(f"expected a JSON array of Python tags, got {raw!r}")
    return tags


def main(argv: list[str] | None = None) -> int:
    """Write the layout to ``$GITHUB_OUTPUT`` and stdout."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("--tier", required=True, choices=tuple(PHYSICS_TIERS))
    parser.add_argument(
        "--full-python", required=True, help="The Python the wheel is built on"
    )
    parser.add_argument(
        "--abi3-smoke-python",
        type=python_tags,
        default=[],
        help='JSON array of Python tags for the abi3_smoke lane, e.g. ["cp315"]',
    )
    parser.add_argument("--native-shards", type=int, default=1)
    parser.add_argument("--physics-shards", type=int, default=1)
    parser.add_argument("--split-tests", action="store_true")
    parser.add_argument("--include-os-compat", action="store_true")
    args = parser.parse_args(argv)

    lines = [
        f"{name}={json.dumps(value, separators=(',', ':'))}"
        for name, value in layout(args).items()
    ]
    output = os.environ.get("GITHUB_OUTPUT")
    if output:
        with Path(output).open("a", encoding="utf-8") as stream:
            stream.write("\n".join(lines) + "\n")
    print("\n".join(lines))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
