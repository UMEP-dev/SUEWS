"""Work the validator repeats on every check is done once, with the same results (gh#2863).

``SUEWSSimulation.run()`` validates its configuration on every call, so the
validator's fixed costs are paid once per simulation. Three of them depend
only on their inputs and are now kept: the daylight saving scan of a year, the
read-only snapshot of a model class's field declarations, and the reading of
profile keys that are already canonical. These tests check that each kept
result equals a fresh one and is not reused once its inputs change.
"""

from datetime import datetime
from importlib.resources import files

import annotated_types
from pydantic import BaseModel, Field
from pydantic.fields import FieldInfo
import pytest
import pytz

from supy.data_model.core import profile
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.profile import (
    normalise_hourly_profile_mapping,
    normalise_ten_minute_profile_mapping,
)
from supy.data_model.validation.core import yaml_helpers
from supy.data_model.validation.core.yaml_helpers import DLSCheck
from supy.data_model.validation.rules import readonly_model

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-VALID")]


class _CountingTZ:
    """A real timezone that counts its daily localisations."""

    def __init__(self, name: str) -> None:
        self._tz = pytz.timezone(name)
        self.calls = 0

    def localize(self, dt: datetime, is_dst: bool | None = None) -> datetime:
        self.calls += 1
        return self._tz.localize(dt, is_dst=is_dst)


def test_dst_year_scan_is_reused_for_the_same_timezone_and_year(monkeypatch):
    """A second check of the same place and year does not scan the year again."""
    counting = _CountingTZ("Europe/London")
    monkeypatch.setattr(yaml_helpers.pytz, "timezone", lambda _name: counting)

    first = DLSCheck(lat=51.5, lng=-0.1, year=2012).inspect_dst_schedule()
    calls_after_first = counting.calls
    second = DLSCheck(lat=51.5, lng=-0.1, year=2012).inspect_dst_schedule()

    assert calls_after_first == 367  # 31 Dec 2011 plus the 366 days of 2012
    assert counting.calls == calls_after_first
    assert second == first
    assert (first.start, first.end, first.utc_offset_hours) == (85, 302, 0)


def test_dst_year_scan_reads_a_new_timezone_object_and_year_afresh(monkeypatch):
    """The kept scan is keyed by the timezone object and year, not by the name."""
    first_tz = _CountingTZ("Europe/London")
    monkeypatch.setattr(yaml_helpers.pytz, "timezone", lambda _name: first_tz)
    DLSCheck(lat=51.5, lng=-0.1, year=2012).inspect_dst_schedule()
    DLSCheck(lat=51.5, lng=-0.1, year=2013).inspect_dst_schedule()
    assert first_tz.calls == 367 + 366

    other_tz = _CountingTZ("Europe/London")
    monkeypatch.setattr(yaml_helpers.pytz, "timezone", lambda _name: other_tz)
    DLSCheck(lat=51.5, lng=-0.1, year=2012).inspect_dst_schedule()
    assert other_tz.calls == 367


def test_dst_year_scan_failure_is_not_kept(monkeypatch):
    """A scan that fails is reported incomplete every time, then succeeds once fixed."""
    counting = _CountingTZ("Europe/London")
    fail = {"on": True}
    real_localize = counting.localize

    def _localize(dt, is_dst=None):
        if fail["on"] and (dt.month, dt.day) == (3, 25):
            raise RuntimeError("simulated localisation failure")
        return real_localize(dt, is_dst=is_dst)

    monkeypatch.setattr(counting, "localize", _localize)
    monkeypatch.setattr(yaml_helpers.pytz, "timezone", lambda _name: counting)

    assert (
        DLSCheck(lat=51.5, lng=-0.1, year=2012).inspect_dst_schedule().scan_complete
        is False
    )
    fail["on"] = False
    schedule = DLSCheck(lat=51.5, lng=-0.1, year=2012).inspect_dst_schedule()
    assert schedule.scan_complete is True
    assert (schedule.start, schedule.end) == (85, 302)


def test_field_declaration_snapshot_is_kept_until_a_declaration_changes():
    """The frozen field declarations are reused, and rebuilt once a field is redeclared."""

    class _Probe(BaseModel):
        value: int = Field(default=1, description="first")

    first = readonly_model._freeze_model_fields(_Probe)
    assert readonly_model._freeze_model_fields(_Probe) is first
    assert first["value"].default == 1

    _Probe.__pydantic_fields__["value"] = FieldInfo.from_annotated_attribute(
        int, Field(default=2, description="second")
    )
    second = readonly_model._freeze_model_fields(_Probe)
    assert second is not first
    assert (second["value"].default, second["value"].description) == (2, "second")
    assert (first["value"].default, first["value"].description) == (1, "first")


def test_field_declaration_snapshot_sees_a_new_default_factory():
    """A field whose default factory is redeclared is frozen afresh."""

    class _Probe(BaseModel):
        items: list[int] = Field(default_factory=list)

    first = readonly_model._freeze_model_fields(_Probe)
    assert first["items"].is_required is False
    _Probe.__pydantic_fields__["items"].default_factory = None
    second = readonly_model._freeze_model_fields(_Probe)
    assert second is not first
    assert second["items"].is_required is True


_FIELD_DECLARATION_CHANGES = [
    ("annotation", lambda: float),
    ("default", lambda: 2),
    ("alias", lambda: "renamed"),
    ("title", lambda: "Probe"),
    ("description", lambda: "second"),
    ("deprecated", lambda: "no longer read"),
    ("metadata", lambda: [annotated_types.Ge(0)]),
    ("json_schema_extra", lambda: {"unit": "m"}),
]


@pytest.mark.parametrize(
    ("attribute", "new_value"),
    _FIELD_DECLARATION_CHANGES,
    ids=[name for name, _ in _FIELD_DECLARATION_CHANGES],
)
def test_field_declaration_snapshot_sees_each_declaration_part(attribute, new_value):
    """Replacing any declaration part the snapshot reads, on the same field, rebuilds it."""

    class _Probe(BaseModel):
        value: int = Field(default=1, description="first")

    first = readonly_model._freeze_model_fields(_Probe)
    setattr(_Probe.__pydantic_fields__["value"], attribute, new_value())
    second = readonly_model._freeze_model_fields(_Probe)
    assert second is not first
    assert second == readonly_model._build_frozen_model_fields(_Probe)


def test_kept_declarations_of_the_configuration_classes_equal_fresh_ones():
    """After a proxy over the sample configuration, every kept snapshot equals a fresh one."""
    config = SUEWSConfig.from_yaml(
        str(files("supy") / "sample_data" / "sample_config.yml")
    )
    readonly_model.ReadOnlyModelProxy(config)
    readonly_model.ReadOnlyModelProxy(config)
    kept = list(readonly_model._FROZEN_FIELDS_CACHE.items())
    assert any(model_cls is SUEWSConfig for model_cls, _ in kept)
    for model_cls, (_sources, frozen) in kept:
        assert frozen == readonly_model._build_frozen_model_fields(model_cls), model_cls


@pytest.mark.parametrize(
    ("normalise", "mapping", "expected_keys"),
    [
        (
            normalise_hourly_profile_mapping,
            {"3": 0.3, "1": 0.1, "2": 0.2},
            ["1", "2", "3"],
        ),
        (
            normalise_hourly_profile_mapping,
            {"3": 0.3, 1: 0.1, "02": 0.2},
            ["1", "2", "3"],
        ),
        (normalise_ten_minute_profile_mapping, {"144": 1.0, "10": 0.5}, ["10", "144"]),
    ],
)
def test_profile_mapping_keys_are_ordered_the_same_with_or_without_canonical_keys(
    normalise, mapping, expected_keys
):
    """Canonical keys skip the per-key checks but come back in the same numeric order."""
    result = normalise(mapping)
    assert list(result) == expected_keys
    assert sorted(result.values()) == sorted(mapping.values())


@pytest.mark.parametrize(
    ("normalise", "mapping"),
    [
        (normalise_hourly_profile_mapping, {str(h): h / 10 for h in (24, 3, 1, 12)}),
        (normalise_ten_minute_profile_mapping, {str(s): s for s in (144, 7, 70, 1)}),
        (normalise_hourly_profile_mapping, {}),
    ],
)
def test_profile_mapping_fast_path_equals_the_full_path(
    normalise, mapping, monkeypatch
):
    """With the canonical-key fast path switched off, the result is the same."""
    fast = normalise(mapping)
    monkeypatch.setattr(profile, "_canonical_step_keys", lambda _max_step: frozenset())
    full = normalise(mapping)
    assert fast == full
    assert list(fast) == list(full)


@pytest.mark.parametrize(
    ("normalise", "mapping"),
    [
        (normalise_hourly_profile_mapping, {"1": 0.1, "01": 0.2}),
        (normalise_hourly_profile_mapping, {"1": 0.1, "25": 0.2}),
        (normalise_ten_minute_profile_mapping, {"1": 0.1, "145": 0.2}),
    ],
)
def test_profile_mapping_with_any_non_canonical_key_is_still_checked(
    normalise, mapping
):
    """One collision or out-of-range key among canonical ones is still refused."""
    with pytest.raises(ValueError):
        normalise(mapping)
