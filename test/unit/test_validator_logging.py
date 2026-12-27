"""A validator collecting problems must leave other callers' messages alone."""

from concurrent.futures import ThreadPoolExecutor
from importlib.resources import files
import logging

from edited_sample import sample_with
import pytest

from supy.data_model import SUEWSConfig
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
