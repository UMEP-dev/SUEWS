"""The setpoint profile split never replaces a value the user wrote (gh#2711).

Before schema 2026.4 `HeatingSetpointTemperature` / `CoolingSetpointTemperature`
could hold a day profile. `suews convert` moves such a profile to the
`*Profile` sibling and selects the scheduled setpoint method. These tests pin
that the conversion stops, naming both values, when the destination profile
or a non-scheduled setpoint method is already set, and that an existing
scheduled method is kept with its reference.
"""

from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.table_converter import convert_table_cmd
from supy.util.converter.yaml_upgrade import YamlUpgradeError, upgrade_yaml

pytestmark = [pytest.mark.unit, pytest.mark.cfg, pytest.mark.contract("C-MIGRATE")]

REPO_ROOT = Path(__file__).resolve().parent.parent.parent
PRE_SPLIT_FIXTURE = (
    REPO_ROOT / "test" / "fixtures" / "release_configs" / "2026.1.28.yml"
)
PRE_SPLIT_RELEASE = "2026.1.28"

SETPOINT_FIELDS = ("HeatingSetpointTemperature", "CoolingSetpointTemperature")


def _pre_split_config() -> dict:
    """Return the vendored 2026.1.28 configuration (profile-shaped setpoints)."""
    return yaml.safe_load(PRE_SPLIT_FIXTURE.read_text(encoding="utf-8"))


def _archetype(cfg: dict) -> dict:
    return cfg["sites"][0]["properties"]["building_archetype"]


def _write(cfg: dict, path: Path) -> Path:
    path.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return path


def _flat_profile(value: float) -> dict:
    hours = {str(hour): value for hour in range(1, 25)}
    return {"working_day": dict(hours), "holiday": dict(hours)}


@pytest.mark.parametrize("field", SETPOINT_FIELDS)
def test_existing_destination_profile_stops_conversion(field: str, tmp_path: Path):
    """An explicit `*Profile` is never replaced by the profile being moved."""
    # ARRANGE
    cfg = _pre_split_config()
    arch = _archetype(cfg)
    assert "working_day" in arch[field]
    arch[field + "Profile"] = _flat_profile(23.5)
    source = _write(cfg, tmp_path / "source.yml")
    upgraded = tmp_path / "upgraded.yml"

    # ACT
    with pytest.raises(YamlUpgradeError) as excinfo:
        upgrade_yaml(
            input_path=source, output_path=upgraded, from_ver=PRE_SPLIT_RELEASE
        )

    # ASSERT: both values are named and nothing is written
    message = str(excinfo.value)
    assert f"{field}Profile" in message
    assert "23.5" in message
    assert repr(arch[field]["working_day"]["1"]) in message
    assert not upgraded.exists()


@pytest.mark.parametrize("method", [0, 1])
def test_non_scheduled_setpoint_method_stops_conversion(method: int, tmp_path: Path):
    """A setpoint method other than scheduled is never replaced by 2."""
    # ARRANGE
    cfg = _pre_split_config()
    cfg["model"]["physics"]["setpointmethod"] = {"value": method}
    source = _write(cfg, tmp_path / "source.yml")
    upgraded = tmp_path / "upgraded.yml"

    # ACT
    with pytest.raises(YamlUpgradeError) as excinfo:
        upgrade_yaml(
            input_path=source, output_path=upgraded, from_ver=PRE_SPLIT_RELEASE
        )

    # ASSERT: the existing method and the scheduled value are both named
    message = str(excinfo.value)
    assert f"setpointmethod is {method}" in message
    assert "setpointmethod 2 (scheduled)" in message
    assert not upgraded.exists()


def test_existing_scheduled_method_is_kept_with_reference(tmp_path: Path):
    """An explicit scheduled method keeps its option and reference."""
    # ARRANGE
    cfg = _pre_split_config()
    reference = {"ID": "setpoint method reference", "DOI": "test doi"}
    cfg["model"]["physics"]["setpointmethod"] = {"value": 2, "ref": reference}
    source = _write(cfg, tmp_path / "source.yml")
    upgraded = tmp_path / "upgraded.yml"

    # ACT
    upgrade_yaml(input_path=source, output_path=upgraded, from_ver=PRE_SPLIT_RELEASE)

    # ASSERT: the entry reaches its current home, by name
    payload = yaml.safe_load(upgraded.read_text(encoding="utf-8"))
    setpoint = payload["model"]["physics"]["stebbs"]["setpoint"]
    assert setpoint == {"value": "scheduled", "ref": reference}
    arch = _archetype(payload)
    assert "profile_setpoint_temperature_heating_air" in arch
    assert "profile_setpoint_temperature_cooling_air" in arch


ISSUE_REPRO_YAML = """\
schema_version: '2025.12'
model:
  physics:
    setpointmethod: {value: 0}
sites:
- properties:
    building_archetype:
      HeatingSetpointTemperature:
        working_day: {'1': 18}
        holiday: {'1': 18}
      HeatingSetpointTemperatureProfile:
        working_day: {'1': 23}
        holiday: {'1': 23}
"""


def test_cli_reports_conflict_from_issue_reproduction(tmp_path: Path):
    """`suews convert` on the gh#2711 reproduction fails and writes nothing."""
    # ARRANGE
    source = tmp_path / "in.yml"
    source.write_text(ISSUE_REPRO_YAML, encoding="utf-8")
    out = tmp_path / "out.yml"

    # ACT
    result = CliRunner().invoke(
        convert_table_cmd,
        ["--input", str(source), "--output", str(out), "-f", PRE_SPLIT_RELEASE]
    )

    # ASSERT
    assert result.exit_code == 1, result.output
    assert "HeatingSetpointTemperatureProfile" in result.output
    assert "already set" in result.output
    assert not out.exists()
