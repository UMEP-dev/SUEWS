"""A validator collecting problems must leave other callers' messages alone."""

from concurrent.futures import ThreadPoolExecutor
from importlib.resources import files
import logging

from edited_sample import sample_with
import pytest

from supy import validate_config
from supy.data_model import SUEWSConfig
from supy.data_model.validation.pipeline import consistency_checks
from supy.data_model.validation.pipeline.consistency_checks import validate_phase_c
from supy.data_model.validation.pipeline.structure_checks import validate_forcing_data

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-VALID")]


@pytest.mark.parametrize("stage", ["model", "forcing"])
def test_quiet_check_keeps_other_threads_audible(stage, monkeypatch, caplog):
    logger = logging.getLogger("SuPy")

    def interrupted(*_args, **_kwargs):
        logger.warning("already in the report")
        with ThreadPoolExecutor(max_workers=1) as pool:
            pool.submit(logger.warning, "another simulation").result()
        raise ValueError("this input could not be checked")

    logger.addHandler(caplog.handler)
    try:
        with caplog.at_level(logging.WARNING, logger=logger.name):
            if stage == "model":
                monkeypatch.setattr(SUEWSConfig, "_prepare_raw_input", interrupted)
                result = validate_phase_c(sample_with({}))
                assert any("this input" in issue.message for issue in result.issues)
            else:
                monkeypatch.setattr("supy._check.check_forcing", interrupted)
                sample = files("supy") / "sample_data" / "sample_config.yml"
                errors, _ = validate_forcing_data(str(sample))
                assert any("this input" in message for message in errors)
            logger.warning("after the failed check")
    finally:
        logger.removeHandler(caplog.handler)

    assert "already in the report" not in caplog.messages
    assert "another simulation" in caplog.messages
    assert "after the failed check" in caplog.messages


def test_rechecking_a_missing_value_beside_a_refused_field_is_quiet(monkeypatch, caplog):
    logger = logging.getLogger("SuPy")
    height = "sites[0].properties.land_cover.bldgs.bldgh"
    sample = sample_with({height: ..., "model.control.zzz_note": 1})
    recheck = consistency_checks.missing_values_behind

    def observed_recheck(*args, **kwargs):
        # Other preparation steps can log the same schema version at INFO.
        logger.info("checking the copy without the refused field")
        return recheck(*args, **kwargs)

    monkeypatch.setattr(consistency_checks, "missing_values_behind", observed_recheck)
    logger.addHandler(caplog.handler)
    try:
        with caplog.at_level(logging.INFO, logger=logger.name):
            report = validate_config(sample, forcing="off")
    finally:
        logger.removeHandler(caplog.handler)

    errors = {
        (issue.code, issue.yaml_path)
        for issue in report.issues
        if issue.severity == "ERROR"
    }
    assert ("field.missing", height) in errors
    assert ("field.unknown", "model.control.zzz_note") in errors
    assert "checking the copy without the refused field" not in caplog.messages


def test_nested_check_cannot_relax_the_outer_limit(monkeypatch, caplog):
    logger = logging.getLogger("SuPy")

    def interrupted(*_args, **_kwargs):
        logger.critical("inner failure")
        raise ValueError("invalid model input")

    def nested_check(*_args, **_kwargs):
        validate_phase_c(sample_with({}))
        logger.critical("outer failure")
        raise ValueError("invalid forcing input")

    monkeypatch.setattr(SUEWSConfig, "_prepare_raw_input", interrupted)
    monkeypatch.setattr("supy._check.check_forcing", nested_check)
    sample = files("supy") / "sample_data" / "sample_config.yml"
    logger.addHandler(caplog.handler)
    try:
        errors, _ = validate_forcing_data(str(sample))
        logger.critical("after both checks")
    finally:
        logger.removeHandler(caplog.handler)

    assert any("invalid forcing input" in message for message in errors)
    assert "inner failure" not in caplog.messages
    assert "outer failure" not in caplog.messages
    assert "after both checks" in caplog.messages
