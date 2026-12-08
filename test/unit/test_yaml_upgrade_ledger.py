"""The YAML converter reads the field-name ledger (#2690).

Two steps join master's version steps in ``upgrade_yaml``: before any step,
a file that spells one field more than one way is refused; after the steps,
any old spelling they left is renamed to its name today by the ledger. The
version steps themselves are unchanged, so for every release sample the
rename meets nothing.
"""

from __future__ import annotations

from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.table_converter import convert_table_cmd
from supy.data_model.core import field_names
from supy.data_model.core.field_names import SpellingClashError
from supy.util.converter.yaml_upgrade import (
    YamlSpellingClashError,
    YamlUpgradeError,
    upgrade_yaml,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE")]

REPO_ROOT = Path(__file__).resolve().parent.parent.parent
RELEASES = REPO_ROOT / "test" / "fixtures" / "release_configs"

# The seven old names the converter left as written on master when the
# file's label was already past their rename (Ting Sun, 8 Dec 2026: honour
# them): old spelling -> name today.
SEVEN = {
    "Wallx1": "fraction_heat_capacity_wall_external",
    "Roofx1": "fraction_heat_capacity_roof_external",
    "DeepSoilTemperature": "temperature_air_annual_mean",
    "IndoorAirStartTemperature": "temperature_air_indoor_initial",
    "OutdoorAirStartTemperature": "temperature_air_outdoor_initial",
    "diagmethod": "roughness_sublayer",
    "localclimatemethod": "roughness_sublayer_level",
}


def _release_samples():
    return sorted(RELEASES.glob("*.yml")) + sorted(RELEASES.glob("schema_deltas/*.yml"))


def _from_ver(path: Path):
    """Unlabelled release samples need their tag, as `suews convert -f` does."""
    text = path.read_text(encoding="utf-8")
    return None if "schema_version" in text else path.stem


def _with_old_spelling(sample_yaml_path: Path, tmp_path: Path, old: str, new: str) -> Path:
    """Write the shipped sample with its first ``new:`` key spelled ``old``."""
    lines = sample_yaml_path.read_text(encoding="utf-8").splitlines(keepends=True)
    index = next(i for i, line in enumerate(lines) if line.lstrip().startswith(f"{new}:"))
    lines[index] = lines[index].replace(f"{new}:", f"{old}:", 1)
    source = tmp_path / f"{old}.yml"
    source.write_text("".join(lines), encoding="utf-8")
    return source


def _keys(node):
    """Every mapping key of *node*, in file order."""
    if isinstance(node, dict):
        for key, value in node.items():
            yield key
            yield from _keys(value)
    elif isinstance(node, list):
        for item in node:
            yield from _keys(item)


@pytest.mark.parametrize("sample", _release_samples(), ids=lambda p: p.name)
def test_the_ledger_rename_meets_nothing_in_a_release_sample(sample, tmp_path, capsys):
    """Master's version steps already rename every old spelling of a release.

    The output equals master's by construction only if the rename after the
    steps finds nothing to do; the converter logs every rename it makes, so
    an empty log pins that for every release sample.
    """
    upgrade_yaml(sample, tmp_path / "out.yml", from_ver=_from_ver(sample))

    assert "Renamed old field name" not in capsys.readouterr().err


@pytest.mark.parametrize(("old", "new"), sorted(SEVEN.items()))
def test_an_old_spelling_the_steps_leave_is_renamed(old, new, sample_yaml_path, tmp_path):
    """A current-labelled file that still writes an old name gets today's name."""
    source = _with_old_spelling(sample_yaml_path, tmp_path, old, new)
    written = yaml.safe_load(source.read_text(encoding="utf-8"))
    target = tmp_path / "out.yml"

    upgrade_yaml(source, target)

    converted = yaml.safe_load(target.read_text(encoding="utf-8"))
    keys = list(_keys(converted))
    assert old not in keys
    assert keys.count(new) == list(_keys(written)).count(new) + 1


def test_the_rename_keeps_the_key_place_and_value(sample_yaml_path, tmp_path):
    source = _with_old_spelling(sample_yaml_path, tmp_path, "diagmethod", "roughness_sublayer")
    physics_in = yaml.safe_load(source.read_text(encoding="utf-8"))["model"]["physics"]
    target = tmp_path / "out.yml"

    upgrade_yaml(source, target)

    physics_out = yaml.safe_load(target.read_text(encoding="utf-8"))["model"]["physics"]
    assert list(physics_out) == [
        "roughness_sublayer" if key == "diagmethod" else key for key in physics_in
    ]
    assert physics_out["roughness_sublayer"] == physics_in["diagmethod"]


def test_the_rename_is_logged(sample_yaml_path, tmp_path, capsys):
    source = _with_old_spelling(sample_yaml_path, tmp_path, "Wallx1", SEVEN["Wallx1"])

    upgrade_yaml(source, tmp_path / "out.yml")

    assert f"Wallx1 -> {SEVEN['Wallx1']}" in capsys.readouterr().err


def _clashing(sample_yaml_path: Path, tmp_path: Path) -> Path:
    """The shipped sample with ``diagmethod`` written beside ``roughness_sublayer``."""
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    physics = cfg["model"]["physics"]
    physics["diagmethod"] = physics["roughness_sublayer"]
    source = tmp_path / "clash.yml"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return source


def test_two_spellings_of_one_field_are_refused_before_any_step(sample_yaml_path, tmp_path):
    source = _clashing(sample_yaml_path, tmp_path)
    target = tmp_path / "out.yml"

    with pytest.raises(YamlSpellingClashError) as caught:
        upgrade_yaml(source, target)

    assert isinstance(caught.value, YamlUpgradeError)
    assert isinstance(caught.value, SpellingClashError)
    assert caught.value.clashes == field_names.find_spelling_clashes(
        yaml.safe_load(source.read_text(encoding="utf-8"))
    )
    assert not target.exists()


def test_a_clash_is_refused_whatever_the_label(sample_yaml_path, tmp_path):
    """The check reads the file as written, before the label picks the steps."""
    source = _clashing(sample_yaml_path, tmp_path)

    with pytest.raises(YamlSpellingClashError):
        upgrade_yaml(source, tmp_path / "out.yml", from_ver="2026.4.3")


def test_suews_convert_reports_the_clash_and_writes_nothing(sample_yaml_path, tmp_path):
    """The outer boundary: the command line names both spellings and fails."""
    source = _clashing(sample_yaml_path, tmp_path)
    target = tmp_path / "out.yml"

    result = CliRunner().invoke(convert_table_cmd, ["-i", str(source), "-o", str(target)])

    assert result.exit_code != 0
    assert "diagmethod" in result.output
    assert "roughness_sublayer" in result.output
    assert not target.exists()


def test_suews_convert_renames_a_left_old_spelling(sample_yaml_path, tmp_path):
    source = _with_old_spelling(sample_yaml_path, tmp_path, "localclimatemethod", "roughness_sublayer_level")
    target = tmp_path / "out.yml"

    result = CliRunner().invoke(convert_table_cmd, ["-i", str(source), "-o", str(target)])

    assert result.exit_code == 0, result.output
    keys = list(_keys(yaml.safe_load(target.read_text(encoding="utf-8"))))
    assert "localclimatemethod" not in keys
    assert "roughness_sublayer_level" in keys


@pytest.mark.parametrize(
    ("old", "new"),
    [("smdmethod", "soil_moisture"), ("soil_moisture_deficit", "soil_moisture")],
)
def test_a_field_only_a_handler_moves_is_left_as_written(old, new, sample_yaml_path, tmp_path):
    """A guarded rename is value-dependent, so the key rename never applies it.

    In a current-labelled file no version step runs, so the old spelling stays
    as master's converter leaves it, for the loader's own handling.
    """
    assert new in field_names.handler_names("ModelPhysics")
    source = _with_old_spelling(sample_yaml_path, tmp_path, old, new)
    target = tmp_path / "out.yml"

    upgrade_yaml(source, target)

    physics = yaml.safe_load(target.read_text(encoding="utf-8"))["model"]["physics"]
    assert old in physics
    assert new not in physics


def test_a_string_output_file_is_left_for_its_handler(sample_yaml_path, tmp_path):
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    control = cfg["model"]["control"]
    control.pop("output")
    control["output_file"] = "output.txt"
    source = tmp_path / "string_output.yml"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    target = tmp_path / "out.yml"

    upgrade_yaml(source, target)

    control_out = yaml.safe_load(target.read_text(encoding="utf-8"))["model"]["control"]
    assert control_out["output_file"] == "output.txt"
    assert "output" not in control_out
