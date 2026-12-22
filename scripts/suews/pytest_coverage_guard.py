"""Pytest plugin guarding coverage shard completeness beyond exit code.

When ``pytest`` exits ``0`` or ``1``, ``scripts.suews.pytest_ci_metrics``
already certifies the session (no collection errors, no lost xdist workers).
This plugin records the two remaining defects that would leave a shard's
coverage silently thinner:

- **Fixture ``setup`` / ``teardown`` failures**: a broken shared fixture can
  stop many test bodies running while the session still exits ``1``. They are
  recorded separately from ordinary ``call``-phase assertion failures, which
  remain eligible.
- **Missing ``pytest-cov`` worker acknowledgements**: ``pytest_testnodedown``
  records any worker that finished normally without returning
  ``cov_worker_node_id`` in ``workeroutput``.

Test timeouts are not a category of their own. The suite's default
``pytest-timeout`` method (``thread``) ends the xdist worker process, which
``pytest_ci_metrics`` reports as a lost worker. A test that opts into the
``signal`` method and times out in its ``call`` phase is an ordinary failure:
the coverage of what it ran is kept, as for any assertion failure. A signal
timeout in ``setup`` or ``teardown`` is a fixture failure like any other.

Load this plugin alongside ``scripts.suews.pytest_ci_metrics`` and set
``SUEWS_COVERAGE_GUARD_JSON=<path>`` so the controller writes the guard JSON;
``scripts/suews/coverage_shards.py stage`` fails closed if any list is non-empty.
"""

from __future__ import annotations

import json
import os
from pathlib import Path
from typing import Any

import pytest

GUARD_ENV_VAR = "SUEWS_COVERAGE_GUARD_JSON"
# 2: the `timed_out_nodes` list was dropped (signal timeouts count as ordinary
# failures).
GUARD_SCHEMA_VERSION = 2
_FIXTURE_ERROR_PROP = "suews_fixture_error"


class _CoverageWorkerFixtureMarker:
    """Worker-side (or serial) hook attaching fixture-error evidence."""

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
        if call.when in {"setup", "teardown"} and not excinfo.errisinstance(
            (pytest.skip.Exception, pytest.xfail.Exception)
        ):
            report.user_properties.append((_FIXTURE_ERROR_PROP, True))


class _CoverageShardGuard:
    """Controller-side collector of fixture-error and worker-ack defects."""

    def __init__(self, output_path: Path, *, cov_active: bool) -> None:
        self._output_path = output_path
        self._cov_active = cov_active
        self._fixture_errors: set[str] = set()
        self._missing_cov_workers: set[str] = set()

    def pytest_runtest_logreport(self, report: pytest.TestReport) -> None:
        props = getattr(report, "user_properties", ()) or ()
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
            "fixture_error_nodes": sorted(self._fixture_errors),
            "missing_cov_workers": sorted(self._missing_cov_workers),
        }
        self._output_path.write_text(
            json.dumps(payload, indent=2, sort_keys=True) + "\n",
            encoding="utf-8",
        )


def pytest_configure(config: pytest.Config) -> None:
    """Register the fixture marker on workers and the collector on the controller."""
    raw_path = os.environ.get(GUARD_ENV_VAR, "").strip()
    if not raw_path:
        return
    config.pluginmanager.register(
        _CoverageWorkerFixtureMarker(),
        name="suews_coverage_fixture_marker",
    )
    if hasattr(config, "workerinput"):
        return
    cov_active = bool(config.pluginmanager.hasplugin("_cov"))
    config.pluginmanager.register(
        _CoverageShardGuard(Path(raw_path), cov_active=cov_active),
        name="suews_coverage_shard_guard",
    )
