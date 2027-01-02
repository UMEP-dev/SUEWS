"""One validation check builds each document into a model once (gh#2867).

A check asks the loader for a ``SUEWSConfig`` in the search for missing values,
in engine-contract planning, in the consistency check and in runtime readiness.
When they pass the same input, the loader builds it once and answers the later
requests from memory
(``shared_build``); and readiness, which has just had the loader build its
model, no longer has the exit gate rebuild it (``exit_gate.just_built``).
These tests pin what is shared, what is not, and that reports do not change.
"""

from __future__ import annotations

from contextlib import contextmanager
import copy
from importlib.resources import files

from pydantic import ValidationError
import pytest
from validator_parity_corpus import write_case
import yaml

from supy.data_model.core import SUEWSConfig, exit_gate, shared_build
from supy.data_model.validation import readiness
from supy.data_model.validation.engine import ValidationEngine

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]


@pytest.fixture(scope="module")
def _sample_raw() -> dict:
    sample = files("supy").joinpath("sample_data", "sample_config.yml")
    return yaml.safe_load(sample.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def _sample_config(_sample_raw) -> SUEWSConfig:
    return SUEWSConfig.from_dict(copy.deepcopy(_sample_raw))


def _prepared(raw: dict) -> dict:
    prepared, _ = SUEWSConfig._prepare_raw_input(copy.deepcopy(raw))
    return prepared


def _count_builds(monkeypatch) -> list:
    """Record each model the loader actually builds (not answered from memory)."""
    builds: list = []
    original = SUEWSConfig._build_from_raw_mapping.__func__

    def counting(cls, config_data):
        builds.append(config_data)
        return original(cls, config_data)

    monkeypatch.setattr(SUEWSConfig, "_build_from_raw_mapping", classmethod(counting))
    return builds


def _count_snapshot_validations(monkeypatch) -> list:
    calls: list = []
    original = SUEWSConfig._validate_snapshot.__func__

    def counting(cls, data):
        calls.append(data)
        return original(cls, data)

    monkeypatch.setattr(SUEWSConfig, "_validate_snapshot", classmethod(counting))
    return calls


def test_run_check_builds_the_unchanged_document_once(_sample_config, monkeypatch):
    """Planning, consistency and readiness share one build; the gate adds none."""
    builds = _count_builds(monkeypatch)
    snapshots = _count_snapshot_validations(monkeypatch)
    readiness.clear_simulation_validation_cache()

    readiness.validate_simulation_config_catalogue(_sample_config)

    assert len(builds) == 1
    assert snapshots == []


def test_outside_a_check_every_request_is_built(_sample_raw, monkeypatch):
    builds = _count_builds(monkeypatch)

    first = SUEWSConfig._validate_raw_mapping(_prepared(_sample_raw))
    second = SUEWSConfig._validate_raw_mapping(_prepared(_sample_raw))

    assert len(builds) == 2
    assert first is not second


def test_same_input_in_one_scope_returns_the_same_model(_sample_raw, monkeypatch):
    builds = _count_builds(monkeypatch)
    later = _prepared(_sample_raw)

    with shared_build.one_build_per_document():
        first = SUEWSConfig._validate_raw_mapping(_prepared(_sample_raw))
        second = SUEWSConfig._validate_raw_mapping(later)

    assert len(builds) == 1
    assert second is first
    # The loader replaces the raw sub-trees of its input with the validated
    # sub-models; a remembered build does the same to the caller's input.
    assert later["model"] is first.model
    assert later["sites"] == list(first.sites)


def test_gate_revalidation_inside_a_scope_builds_afresh(_sample_raw, monkeypatch):
    """The exit gate's own re-validation never takes a remembered model."""
    builds = _count_builds(monkeypatch)

    with shared_build.one_build_per_document():
        first = SUEWSConfig._validate_raw_mapping(_prepared(_sample_raw))
        token = exit_gate.REVALIDATING.set(True)
        try:
            second = SUEWSConfig._validate_raw_mapping(_prepared(_sample_raw))
        finally:
            exit_gate.REVALIDATING.reset(token)

    assert len(builds) == 2
    assert second is not first


def test_different_input_in_one_scope_is_built_again(_sample_raw, monkeypatch):
    builds = _count_builds(monkeypatch)
    changed = copy.deepcopy(_sample_raw)
    changed["sites"][0]["properties"]["lat"]["value"] = 52.0

    with shared_build.one_build_per_document():
        first = SUEWSConfig._validate_raw_mapping(_prepared(_sample_raw))
        second = SUEWSConfig._validate_raw_mapping(_prepared(changed))

    assert len(builds) == 2
    assert second is not first


def test_refused_input_is_built_once_and_refused_again(_sample_raw, monkeypatch):
    """Every caller gets the same errors, and its input in the same state."""
    builds = _count_builds(monkeypatch)
    bad = copy.deepcopy(_sample_raw)
    bad["sites"][0]["properties"]["lat"]["value"] = "not a number"

    inputs = [_prepared(bad), _prepared(bad)]
    refusals = []

    with shared_build.one_build_per_document():
        for data in inputs:
            with pytest.raises(ValidationError) as refusal:
                SUEWSConfig._validate_raw_mapping(data)
            refusals.append(refusal.value)

    assert len(builds) == 1
    assert refusals[0].errors() == refusals[1].errors()
    assert inputs[1]["model"] is inputs[0]["model"]
    assert inputs[1]["sites"] == inputs[0]["sites"]


@pytest.mark.parametrize("latitude", [51.5, "not a number"])
def test_steps_of_a_check_share_the_loader_build(_sample_raw, monkeypatch, latitude):
    """From the search for missing values on, the loader builds once.

    It does so whether it accepts or refuses the document. Where it refuses, the
    search also builds the plain model, which is not counted here.
    """
    builds = _count_builds(monkeypatch)
    data = copy.deepcopy(_sample_raw)
    data["sites"][0]["properties"]["lat"]["value"] = latitude

    ValidationEngine().validate(data)

    assert len(builds) == 1


def test_gate_still_revalidates_while_exempting_another_object(_sample_raw):
    """``just_built`` exempts one object, inside its block only."""
    fresh = SUEWSConfig.from_dict(copy.deepcopy(_sample_raw))
    changed = SUEWSConfig.from_dict(copy.deepcopy(_sample_raw))
    changed.sites[0].properties.lat.value = 1.0e9

    with exit_gate.just_built(fresh):
        assert not exit_gate.should_revalidate(fresh)
        assert exit_gate.should_revalidate(changed)
        with pytest.raises(ValueError):
            changed.revalidate()
    assert exit_gate.should_revalidate(fresh)


@contextmanager
def _no_exemption(_model):
    yield


@pytest.mark.parametrize(
    "case", ["sample", "all_sfr_zero", "legacy_spellings", "typo_and_sfr"]
)
def test_report_is_the_same_with_and_without_sharing(case, tmp_path, monkeypatch):
    """Sharing the build changes how often the model is built, not the report."""
    path = write_case(case, tmp_path)

    shared = ValidationEngine().validate(str(path), mode="public").to_dict()
    monkeypatch.setattr(shared_build, "recall", lambda _data: (None, None))
    monkeypatch.setattr(exit_gate, "just_built", _no_exemption)
    unshared = ValidationEngine().validate(str(path), mode="public").to_dict()

    assert shared == unshared
