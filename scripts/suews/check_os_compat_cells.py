#!/usr/bin/env python3
"""Fail when a call plans ``os_compat`` but its layout gives it no ``os_compat`` cell.

Run by the ``layout`` job in ``.github/workflows/build-wheels-reusable.yml``
straight after the layout step, on the ``os_compat_cells`` value that step
emitted: the same value the ``os_compat_tests`` job reads. An empty list skips
``os_compat_tests`` while the reusable workflow still succeeds, and the build
gate judges the ``os_compat`` lane by that workflow's result, so without this
check a planned cell that the layout dropped reads as a passed lane (#2728).

The check reads the emitted string rather than recomputing the layout, so a
change to ``ci_test_layout.py`` or to the step that calls it cannot silence it.

The cells carry no platform: ``test-wheel-lane-reusable.yml`` runs every cell
on every platform of the call. One ``os_compat`` cell therefore covers all of
the call's platforms, and a list without one leaves every platform uncovered.
"""

from __future__ import annotations

import argparse
import json

OS_COMPAT_LANE = "os_compat"


def _parse_json_list(raw: str, label: str) -> list:
    """Parse ``raw`` as a JSON array, or raise ``ValueError`` naming ``label``."""
    try:
        value = json.loads(raw)
    except json.JSONDecodeError as exc:
        raise ValueError(f"{label} is not valid JSON ({exc}): {raw!r}") from None
    if not isinstance(value, list):
        raise ValueError(f"{label} must be a JSON array, got {raw!r}")
    return value


def _parse_run_os_compat(raw: str) -> bool:
    """Accept only the two values a boolean workflow input renders to."""
    if raw not in {"true", "false"}:
        raise ValueError(f"--run-os-compat must be 'true' or 'false', got {raw!r}")
    return raw == "true"


def platform_label(platform: object) -> str:
    """Render a ``[runner, platform_name, arch]`` triple as ``"win AMD64 (windows-2025)"``."""
    if (
        isinstance(platform, list)
        and len(platform) == 3
        and all(isinstance(part, str) for part in platform)
    ):
        runner, name, arch = platform
        return f"{name} {arch} ({runner})"
    return json.dumps(platform)


def missing_os_compat_platforms(buildplat: list, cells: list) -> list:
    """Return the platforms of ``buildplat`` that no ``os_compat`` cell covers.

    Every cell runs on every platform of the call, so either one ``os_compat``
    cell covers them all or none of them is covered.
    """
    if any(
        isinstance(cell, dict) and cell.get("lane") == OS_COMPAT_LANE for cell in cells
    ):
        return []
    return list(buildplat)


def check(run_os_compat: str, buildplat_json: str, cells_json: str) -> list[str]:
    """Return the labels of the planned platforms left without an ``os_compat`` cell.

    Raises ``ValueError`` on input that cannot be judged, so a broken wiring
    fails rather than passes. An empty ``cells_json`` counts as no cell.
    """
    if not _parse_run_os_compat(run_os_compat):
        return []
    buildplat = _parse_json_list(buildplat_json, "--buildplat")
    if not buildplat:
        raise ValueError("--buildplat lists no platform although os_compat is planned")
    cells = _parse_json_list(cells_json, "--cells") if cells_json.strip() else []
    return [
        platform_label(platform)
        for platform in missing_os_compat_platforms(buildplat, cells)
    ]


def main(argv: list[str] | None = None) -> int:
    """Exit 0 when every planned platform has an ``os_compat`` cell, 1 when not, 2 on bad input."""
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument(
        "--run-os-compat",
        required=True,
        help="The call's run_os_compat input ('true' or 'false')",
    )
    parser.add_argument(
        "--buildplat",
        required=True,
        help="The call's buildplat_json input (JSON array of [runner, platform_name, arch])",
    )
    parser.add_argument(
        "--cells",
        required=True,
        help="The os_compat_cells the layout step emitted (JSON array; empty counts as none)",
    )
    args = parser.parse_args(argv)

    try:
        missing = check(args.run_os_compat, args.buildplat, args.cells)
    except ValueError as exc:
        print(f"::error::[X] os_compat layout check: {exc}")
        return 2

    if args.run_os_compat != "true":
        print("[OK] os_compat: not planned for this call")
        return 0
    if missing:
        message = (
            "os_compat is planned for "
            + ", ".join(missing)
            + " but the layout emitted no os_compat cell, so os_compat_tests would"
            " be skipped while this workflow still succeeds"
        )
        print(f"::error::[X] {message}")
        return 1
    planned = ", ".join(platform_label(p) for p in json.loads(args.buildplat))
    print(f"[OK] os_compat: a cell is laid out for {planned}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
