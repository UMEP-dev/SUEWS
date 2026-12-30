"""Guard the temporal-profiles page and generated table against data-model drift."""

from __future__ import annotations

from fractions import Fraction
import importlib.util
from pathlib import Path
import re
import subprocess
import sys
import typing

from pydantic import BaseModel
import pytest

from supy.data_model.core import profile
from supy.data_model.core.site import SiteProperties

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-SCHEMA")]

PROJECT_ROOT = Path(__file__).resolve().parents[2]
GENERATOR = PROJECT_ROOT / "docs" / "generate_temporal_profiles_rst.py"
PAGE = PROJECT_ROOT / "docs" / "source" / "inputs" / "yaml" / "temporal-profiles.rst"
FRAGMENT = (
    PROJECT_ROOT
    / "docs"
    / "source"
    / "inputs"
    / "yaml"
    / "_generated"
    / "temporal_profiles_table.rst.inc"
)

PROFILE_CLASSES = {
    cls.__name__: cls
    for cls in (
        profile.DayProfile,
        profile.WeeklyProfile,
        profile.HourlyProfile,
        profile.DayNightHourlyProfile,
        profile.TenMinuteProfile,
        profile.HeatingSetpointProfile,
        profile.CoolingSetpointProfile,
    )
}

_BASE_PROFILE_CLASSES = (
    profile.DayProfile,
    profile.WeeklyProfile,
    profile.HourlyProfile,
    profile.TenMinuteProfile,
)

ABBREVIATIONS = {
    "heat.": "anthropogenic_emissions.heat.",
    "co2.": "anthropogenic_emissions.co2.",
}

_INCLUDE_RE = re.compile(r"^\.\. include::\s+(\S+)\s*$", re.MULTILINE)
ROW_RE = re.compile(
    r"^   \* - ``([a-z0-9_.]+)``.*\n(?:       .*\n)?     - (\w+)$", re.MULTILINE
)


def _load_generator():
    spec = importlib.util.spec_from_file_location(
        "generate_temporal_profiles_rst", GENERATOR
    )
    assert spec is not None
    assert spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def _resolve_includes(page_path: Path) -> str:
    text = page_path.read_text(encoding="utf-8")

    def _replace(match: re.Match[str]) -> str:
        included = page_path.parent / match.group(1)
        assert included.is_file(), f"missing included fragment: {included}"
        return included.read_text(encoding="utf-8")

    return _INCLUDE_RE.sub(_replace, text)


def _models_in(annotation) -> list[type[BaseModel]]:
    """Return the pydantic model classes named anywhere in an annotation."""
    if isinstance(annotation, type) and issubclass(annotation, BaseModel):
        return [annotation]
    found: list[type[BaseModel]] = []
    for arg in typing.get_args(annotation):
        found.extend(_models_in(arg))
    return found


def _profile_fields(
    model: type[BaseModel],
    prefix: str = "",
    seen: frozenset[type[BaseModel]] | None = None,
) -> set:
    active_seen = frozenset() if seen is None else seen
    if model in active_seen:
        return set()
    next_seen = active_seen | {model}
    result = set()
    for name, field in model.model_fields.items():
        path = f"{prefix}{name}"
        for sub in _models_in(field.annotation):
            if issubclass(sub, _BASE_PROFILE_CLASSES):
                result.add((path, sub.__name__))
            else:
                result |= _profile_fields(sub, f"{path}.", next_seen)
    return result


def _expand_path(path: str) -> str:
    for short, full in ABBREVIATIONS.items():
        if path.startswith(short):
            return full + path[len(short) :]
    return path


def _parse_table_rows(resolved_text: str) -> dict[str, tuple[str, str, str]]:
    """Parse ``path -> (class_name, treatment, default_text)`` from table text."""
    marker = ".. list-table:: Profile-typed fields"
    assert marker in resolved_text
    after_marker = resolved_text.split(marker, 1)[1]
    table_lines: list[str] = []
    for line in after_marker.splitlines():
        if line and not line.startswith(" "):
            break
        table_lines.append(line)
    table_section = "\n".join(table_lines)
    row_blocks = re.split(r"(?m)^   \* - ", table_section)[1:]
    # Drop the header row ("Field / Class / Use and value treatment / Default").
    data_blocks = row_blocks[1:]
    parsed: dict[str, tuple[str, str, str]] = {}
    for block in data_blocks:
        cells = re.split(r"(?m)^     - ", block)
        assert len(cells) == 4, f"expected 4 table cells, got {len(cells)}: {block!r}"
        field_cell, class_cell, treatment_cell, default_cell = (
            cell.strip() for cell in cells
        )
        path_match = re.match(r"``([a-z0-9_.]+)``", field_cell)
        assert path_match is not None, f"could not parse field path from {field_cell!r}"
        full_path = _expand_path(path_match.group(1))
        assert full_path not in parsed, f"duplicate field row: {full_path}"
        parsed[full_path] = (class_cell, treatment_cell, default_cell)
    return parsed


def _resolve_site_attr(site: SiteProperties, path: str) -> object:
    obj: object = site
    for part in path.split("."):
        obj = getattr(obj, part)
    return obj


def _parse_day_type_values(default_text: str) -> tuple[float, float]:
    if " / " in default_text:
        wd_str, hol_str = (part.strip() for part in default_text.split(" / ", 1))
        return float(Fraction(wd_str)), float(Fraction(hol_str))
    value = float(Fraction(default_text))
    return value, value


def _assert_live_default_matches(
    live_prof: object, default_text: str, path: str
) -> None:
    if default_text == "none":
        days = isinstance(live_prof, profile.DayProfile)
        assert live_prof is None or (
            days and live_prof.working_day is live_prof.holiday is None
        ), path
        return

    if isinstance(live_prof, profile.DayProfile):
        expected_wd, expected_hol = _parse_day_type_values(default_text)
        assert live_prof.working_day == pytest.approx(expected_wd), path
        assert live_prof.holiday == pytest.approx(expected_hol), path
        return

    if isinstance(live_prof, profile.WeeklyProfile):
        expected = float(Fraction(default_text))
        for day in (
            "monday",
            "tuesday",
            "wednesday",
            "thursday",
            "friday",
            "saturday",
            "sunday",
        ):
            assert getattr(live_prof, day) == pytest.approx(expected), (path, day)
        return

    if isinstance(
        live_prof,
        (
            profile.HourlyProfile,
            profile.DayNightHourlyProfile,
            profile.TenMinuteProfile,
        ),
    ):
        expected_by_day = dict(
            zip(("working_day", "holiday"), _parse_day_type_values(default_text))
        )
        for day_type, expected in expected_by_day.items():
            day_map = getattr(live_prof, day_type)
            assert isinstance(day_map, dict) and day_map, (path, day_type)
            for slot_val in day_map.values():
                assert slot_val == pytest.approx(expected), (path, day_type)
        return

    raise AssertionError(f"Unexpected profile type for {path}: {type(live_prof)!r}")


def test_temporal_profiles_page_is_ascii() -> None:
    page_text = PAGE.read_text(encoding="utf-8")
    fragment_text = FRAGMENT.read_text(encoding="utf-8")
    page_text.encode("ascii")
    fragment_text.encode("ascii")
    assert page_text.startswith(":doc-source: hand-written\n")
    assert ".. include:: _generated/temporal_profiles_table.rst.inc" in page_text
    assert fragment_text.startswith(
        ".. generated by docs/generate_temporal_profiles_rst.py -- do not edit by hand\n"
    )


def test_temporal_profiles_fragment_is_current() -> None:
    generator = _load_generator()
    rendered = generator.render_temporal_profiles_table()
    assert FRAGMENT.read_text(encoding="utf-8") == rendered, (
        "stale temporal profiles table; run python docs/generate_temporal_profiles_rst.py"
    )


@pytest.mark.e2e
def test_check_mode_reports_current_temporal_profiles() -> None:
    result = subprocess.run(
        [sys.executable, str(GENERATOR), "--check"],
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode == 0, result.stderr


@pytest.mark.e2e
def test_check_mode_reports_diff_when_stale(tmp_path: Path) -> None:
    stale = tmp_path / "temporal_profiles_table.rst.inc"
    stale.write_text(".. stale\n", encoding="utf-8")
    result = subprocess.run(
        [sys.executable, str(GENERATOR), "--check", "--output", str(stale)],
        capture_output=True,
        text=True,
        check=False,
    )
    assert result.returncode != 0
    assert "--- " in result.stderr
    assert "+++ generated" in result.stderr
    assert "@@" in result.stderr


@pytest.mark.parametrize("name", sorted(PROFILE_CLASSES))
def test_profile_class_docstrings_link_to_page(name: str) -> None:
    assert ":doc:`/inputs/yaml/temporal-profiles`" in (
        PROFILE_CLASSES[name].__doc__ or ""
    )


def test_temporal_profiles_table_matches_data_model() -> None:
    resolved = _resolve_includes(PAGE)
    row_pairs = {(_expand_path(path), cls) for path, cls in ROW_RE.findall(resolved)}
    assert row_pairs, "no field rows parsed from the profile table"
    expected_fields = _profile_fields(SiteProperties)
    assert row_pairs == expected_fields

    parsed_rows = _parse_table_rows(resolved)
    assert {(path, vals[0]) for path, vals in parsed_rows.items()} == expected_fields

    default_site = SiteProperties()
    for path, (cls_name, treatment, default_text) in parsed_rows.items():
        assert treatment, f"empty treatment text for {path}"
        live_prof = _resolve_site_attr(default_site, path)
        if live_prof is not None:
            assert type(live_prof).__name__ == cls_name
        _assert_live_default_matches(live_prof, default_text, path)


def test_collector_rejects_unregistered_profile_subclass() -> None:
    generator = _load_generator()

    class CustomHourlyProfile(profile.HourlyProfile):
        pass

    class DummyContainer(BaseModel):
        custom: CustomHourlyProfile

    with pytest.raises(ValueError, match="unregistered profile subclass"):
        generator._collect_profile_fields(DummyContainer)


def test_default_formatting_and_verification_round_trip_edge_cases() -> None:
    generator = _load_generator()

    uniform_day = profile.DayProfile(working_day=1.0 / 24.0, holiday=1.0 / 24.0)
    assert generator._format_default(uniform_day, "day") == "1/24"
    _assert_live_default_matches(uniform_day, "1/24", "day")

    split_hourly = profile.HourlyProfile(
        working_day={str(h): 1.0 for h in range(1, 25)},
        holiday={str(h): 2.0 for h in range(1, 25)},
    )
    assert generator._format_default(split_hourly, "hourly") == "1 / 2"
    _assert_live_default_matches(split_hourly, "1 / 2", "hourly")

    high_precision_day = profile.DayProfile(working_day=1.234567, holiday=1.234567)
    formatted = generator._format_default(high_precision_day, "precision")
    assert formatted == "1.234567"
    _assert_live_default_matches(high_precision_day, formatted, "precision")
