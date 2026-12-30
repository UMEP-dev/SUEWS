"""A rule table cannot show which warnings reach other callers during validation."""

import logging
from threading import Event, Thread, current_thread

from edited_sample import sample_with
import pytest

import supy
from supy._check import check_forcing
from supy.data_model import SUEWSConfig
from supy.data_model.validation.pipeline import refused_fields

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]

_TIMEOUT = 30


@pytest.fixture
def logger(caplog):
    """SuPy does not propagate records to the root logger."""
    log = logging.getLogger("SuPy")
    log.addHandler(caplog.handler)
    try:
        yield log
    finally:
        log.removeHandler(caplog.handler)


@pytest.mark.parametrize("forcing", ["off", "on"], ids=["phase-c", "forcing"])
def test_overlapping_validations_keep_warnings(
    sample_yaml_path, forcing, monkeypatch, logger, caplog
):
    """A enters first and leaves first, so B used to restore A's muted level."""
    sample = sample_yaml_path.resolve()
    serial = supy.validate_config(sample, forcing=forcing).to_dict()
    # The first validation can import modules that initialise the logger.
    caplog.set_level(logging.WARNING, logger=logger.name)
    reports = []

    def validate():
        reports.append(supy.validate_config(sample, forcing=forcing).to_dict())
        logger.warning("worker finished")

    workers = {Thread(target=validate): (Event(), Event()) for _ in range(2)}
    original = check_forcing if forcing == "on" else SUEWSConfig._prepare_raw_input

    def pause(*args, **kwargs):
        # Readiness also calls these functions. Only phase A passes fix=False
        # explicitly, and phase C prepares the sample with its source path.
        if kwargs.get("fix") is False or (
            kwargs.get("_entry_prepared") and kwargs.get("yaml_path") == str(sample)
        ):
            entered, release = workers[current_thread()]
            logger.warning("inside the check")
            entered.set()
            assert release.wait(_TIMEOUT), "validation was not released"
        return original(*args, **kwargs)

    if forcing == "on":
        monkeypatch.setattr("supy._check.check_forcing", pause)
    else:
        monkeypatch.setattr(SUEWSConfig, "_prepare_raw_input", staticmethod(pause))

    try:
        for worker, (entered, _) in workers.items():
            worker.start()
            assert entered.wait(_TIMEOUT), "validation did not reach the check"
        logger.warning("during both checks")
        for worker, (_, release) in workers.items():
            release.set()
            worker.join(_TIMEOUT)
            assert not worker.is_alive(), "validation did not finish"
        logger.warning("after both checks")
    finally:
        for entered, release in workers.values():
            entered.set()
            release.set()
        for worker in workers:
            if worker.ident is not None:
                worker.join(_TIMEOUT)
        assert not any(worker.is_alive() for worker in workers)

    assert reports == [serial, serial]
    assert "inside the check" not in caplog.messages
    assert {"during both checks", "after both checks"} <= set(caplog.messages)
    assert logger.level == logging.WARNING
    assert caplog.messages.count("worker finished") == 2


def test_refused_field_recheck_is_quiet(monkeypatch, logger, caplog):
    caplog.set_level(logging.WARNING, logger=logger.name)
    height = "sites[0].properties.land_cover.bldgs.bldgh"
    sample = sample_with({height: ..., "model.control.zzz_note": 1})
    recheck = refused_fields._ask

    def observe(*args, **kwargs):
        refused_fields.logger_supy.warning("checking the copy")
        return recheck(*args, **kwargs)

    monkeypatch.setattr(refused_fields, "_ask", observe)
    report = supy.validate_config(sample, forcing="off")
    logger.warning("after the refusal")

    assert any(issue.yaml_path == height for issue in report.errors)
    assert "checking the copy" not in caplog.messages
    assert "after the refusal" in caplog.messages
