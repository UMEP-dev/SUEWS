"""Importing supy must leave ``UserWarning`` and ``FutureWarning`` visible to callers.

``supy.util.converter.table.table`` once ran a blanket
``warnings.filterwarnings("ignore")`` at import time, which silenced every warning
in the importing process (the ``suews`` CLI imports it at start-up), including
user-facing ``UserWarning`` and ``FutureWarning`` raised by supy itself and by the
caller's own code. Pytest restores the filters around each test, so the leak was
invisible inside the suite; the check therefore runs in a fresh interpreter with
Python's default filters.
"""

from __future__ import annotations

import json
import os
import subprocess
import sys
import textwrap

import pytest

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-API")]

_PROBE = textwrap.dedent(
    """
    import json
    import warnings

    import supy  # noqa: F401
    import supy.util.converter  # noqa: F401
    import supy.util.converter.table.table  # noqa: F401

    def _emit(category):
        with warnings.catch_warnings(record=True) as caught:
            # Keep the filters the imports left behind; only route output here.
            warnings.warn_explicit(
                "probe", category, "user_code.py", 1, module="user_code"
            )
        return [w.category.__name__ for w in caught]

    print(json.dumps({
        "UserWarning": _emit(UserWarning),
        "FutureWarning": _emit(FutureWarning),
    }))
    """
)


def test_importing_supy_keeps_user_and_future_warnings_visible() -> None:
    """``UserWarning`` and ``FutureWarning`` still reach callers after importing supy."""
    env = {k: v for k, v in os.environ.items() if k != "PYTHONWARNINGS"}
    result = subprocess.run(
        [sys.executable, "-c", _PROBE],
        capture_output=True,
        text=True,
        env=env,
        check=True,
        timeout=120,
    )
    report = json.loads(result.stdout.strip().splitlines()[-1])
    assert report["UserWarning"] == ["UserWarning"], report
    assert report["FutureWarning"] == ["FutureWarning"], report
