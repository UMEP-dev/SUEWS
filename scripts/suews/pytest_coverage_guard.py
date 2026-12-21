"""Pytest plugin guarding coverage shard completeness beyond exit code.

The repository's default ``pytest-timeout`` method (``thread``) terminates the
xdist worker process on timeout, which ``scripts.suews.pytest_ci_metrics``
detects through ``workers_lost``. This plugin closes the remaining per-shard
blind spots when ``pytest`` exits ``0`` or ``1``:

- **Signal-based ``pytest-timeout`` failures** (including inside ``xfail``,
  ``setup``, or ``teardown``): captured in the worker's
  ``pytest_runtest_makereport`` hook from the original exception and forwarded
  to the controller via ``report.user_properties``.
- **Fixture ``setup`` / ``teardown`` failures**: recorded separately so a
  broken shared fixture skipping test bodies fails closed while ordinary
  ``call``-phase assertion failures remain eligible.
- **Missing ``pytest-cov`` worker acknowledgements**: ``pytest_testnodedown``
  records any worker that finished normally without returning
  ``cov_worker_node_id`` in ``workeroutput``.

Load this plugin alongside ``scripts.suews.pytest_ci_metrics`` and set
``SUEWS_COVERAGE_GUARD_JSON=<path>`` so the controller writes the guard JSON;
``scripts/suews/coverage_shards.py stage`` fails closed if any list is non-empty.
"""

from __future__ import annotations

import json
import os
from pathlib import Path
import re
from typing import Any

import pytest

GUARD_ENV_VAR = "SUEWS_COVERAGE_GUARD_JSON"
GUARD_SCHEMA_VERSION = 1
_TIMEOUT_PROP = "suews_pytest_timeout"
_FIXTURE_ERROR_PROP = "suews_fixture_error"
_TIMEOUT_EXCTEXT_RE = re.compile(r"Timeout \(>[\d.]+s\) from pytest-timeout\.")


def _is_pytest_timeout(exc: BaseException | None) -> bool:
    """Whether ``exc`` or any exception linked to it is pytest-timeout's failure.

    Both links are followed: ``raise ... from cause`` sets ``__cause__`` but
    leaves the timeout that was being handled in ``__context__``.
    """
    seen: set[int] = set()
    pending: list[BaseException] = [exc] if exc is not None else []
    while pending:
        current = pending.pop()
        if id(current) in seen:
            continue
        seen.add(id(current))
        if isinstance(current, pytest.fail.Exception) and _TIMEOUT_EXCTEXT_RE.fullmatch(
            str(current).strip()
        ):
            return True
        pending.extend(
            link for link in (current.__cause__, current.__context__) if link is not None
        )
    return False


class _CoverageWorkerTimeoutMarker:
    """Worker-side (or serial) hook attaching timeout and fixture-error evidence."""

    @staticmethod
    @pytest.hookimpl(hookwrapper=True)
    def pytest_runtest_makereport(
        item: pytest.Item, call: pytest.CallInfo[Any]
    ):
        del item
        outcome = yield
        report = outcome.get_result()
        excinfo = call.excinfo
        if excinfo is None:
            return
        # Only pytest-timeout's own failure (signal method) counts: a Failed
        # exception whose message is exactly "Timeout (>Ns) from pytest-timeout.".
        # An ordinary failure whose text merely quotes that line (e.g. inner
        # pytest output) does not. The chain is walked so a timeout followed by
        # another exception (say, raised in a `finally:`) is still seen.
        if _is_pytest_timeout(excinfo.value):
            report.user_properties.append((_TIMEOUT_PROP, True))
        if call.when in {"setup", "teardown"} and not excinfo.errisinstance(
            (pytest.skip.Exception, pytest.xfail.Exception)
        ):
            report.user_properties.append((_FIXTURE_ERROR_PROP, True))


class _CoverageShardGuard:
    """Controller-side collector of timeout, fixture-error, and worker-ack defects."""

    def __init__(self, output_path: Path, *, cov_active: bool) -> None:
        self._output_path = output_path
        self._cov_active = cov_active
        self._timed_out: set[str] = set()
        self._fixture_errors: set[str] = set()
        self._missing_cov_workers: set[str] = set()

    def pytest_runtest_logreport(self, report: pytest.TestReport) -> None:
        props = getattr(report, "user_properties", ()) or ()
        is_timeout = (_TIMEOUT_PROP, True) in props
        if is_timeout:
            self._timed_out.add(report.nodeid)
        is_fixture_error = (_FIXTURE_ERROR_PROP, True) in props or (
            report.failed and report.when in {"setup", "teardown"}
        )
        if is_fixture_error:
            self._fixture_errors.add(report.nodeid)

    @pytest.hookimpl(optionalhook=True)
    def pytest_testnodedown(self, node: Any, error: object | None) -> None:
        if error is not None or not self._cov_active:
            return
        output = getattr(node, "workeroutput", None)
        if not isinstance(output, dict) or "cov_worker_node_id" not in output:
            self._missing_cov_workers.add(str(node.gateway.id))

    def pytest_sessionfinish(
        self, session: pytest.Session, exitstatus: int
    ) -> None:
        del session, exitstatus
        self._output_path.parent.mkdir(parents=True, exist_ok=True)
        payload = {
            "schema_version": GUARD_SCHEMA_VERSION,
            "timed_out_nodes": sorted(self._timed_out),
            "fixture_error_nodes": sorted(self._fixture_errors),
            "missing_cov_workers": sorted(self._missing_cov_workers),
        }
        self._output_path.write_text(
            json.dumps(payload, indent=2, sort_keys=True) + "\n",
            encoding="utf-8",
        )


def pytest_configure(config: pytest.Config) -> None:
    """Register the timeout marker on workers and the collector on the controller."""
    raw_path = os.environ.get(GUARD_ENV_VAR, "").strip()
    if not raw_path:
        return
    config.pluginmanager.register(
        _CoverageWorkerTimeoutMarker(),
        name="suews_coverage_timeout_marker",
    )
    if hasattr(config, "workerinput"):
        return
    cov_active = bool(config.pluginmanager.hasplugin("_cov"))
    config.pluginmanager.register(
        _CoverageShardGuard(Path(raw_path), cov_active=cov_active),
        name="suews_coverage_shard_guard",
    )
