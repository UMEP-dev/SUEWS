"""The YAML converter reads the field-name ledger (#2690).

Two steps run before master's version steps in ``upgrade_yaml``: a file that
spells one field more than one way is refused, then each old flat spelling
is renamed by the ledger to its name at the file's label, for the version
steps to carry on to today. The version steps themselves are unchanged, so
for every release sample the rename meets nothing.
"""

from __future__ import annotations

from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.table_converter import convert_table_cmd
from supy.data_model.core import field_names
from supy.data_model.core.config import SUEWSConfig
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


def _with_old_spelling(
    sample_yaml_path: Path, tmp_path: Path, old: str, new: str
) -> Path:
    """Write the shipped sample with its first ``new:`` key spelled ``old``."""
    lines = sample_yaml_path.read_text(encoding="utf-8").splitlines(keepends=True)
    index = next(
        i for i, line in enumerate(lines) if line.lstrip().startswith(f"{new}:")
    )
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
    """A release sample writes the names of its own label.

    The output equals master's by construction only if the rename before the
    steps finds nothing to do; the converter logs every rename it makes, so
    an empty log pins that for every release sample.
    """
    upgrade_yaml(sample, tmp_path / "out.yml", from_ver=_from_ver(sample))

    assert "Renamed old field name" not in capsys.readouterr().err


def _parent_of(node, key, path=()):
    """Return the path to the first mapping in *node* holding *key*."""
    if isinstance(node, dict):
        if key in node:
            return path
        children = node.items()
    elif isinstance(node, list):
        children = enumerate(node)
    else:
        return None
    for step, child in children:
        found = _parent_of(child, key, (*path, step))
        if found is not None:
            return found
    return None


def _at(node, path):
    for step in path:
        node = node[step]
    return node


@pytest.mark.parametrize(("old", "new"), sorted(SEVEN.items()))
def test_an_old_spelling_the_steps_leave_is_renamed_in_place(
    old, new, sample_yaml_path, tmp_path
):
    """A current-labelled file that still writes an old name gets today's name.

    The new key takes the old key's place in the same mapping, with the same
    value; no other key of that mapping changes.
    """
    source = _with_old_spelling(sample_yaml_path, tmp_path, old, new)
    written = yaml.safe_load(source.read_text(encoding="utf-8"))
    path = _parent_of(written, old)
    before = _at(written, path)
    target = tmp_path / "out.yml"

    upgrade_yaml(source, target)

    after = _at(yaml.safe_load(target.read_text(encoding="utf-8")), path)
    assert list(after) == [new if key == old else key for key in before]
    assert after[new] == before[old]
    assert old not in list(_keys(yaml.safe_load(target.read_text(encoding="utf-8"))))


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


def test_two_spellings_of_one_field_are_refused_before_any_step(
    sample_yaml_path, tmp_path
):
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

    result = CliRunner().invoke(
        convert_table_cmd, ["-i", str(source), "-o", str(target)]
    )

    assert result.exit_code != 0
    assert "diagmethod" in result.output
    assert "roughness_sublayer" in result.output
    assert not target.exists()


def test_suews_convert_renames_a_left_old_spelling(sample_yaml_path, tmp_path):
    source = _with_old_spelling(
        sample_yaml_path, tmp_path, "localclimatemethod", "roughness_sublayer_level"
    )
    target = tmp_path / "out.yml"

    result = CliRunner().invoke(
        convert_table_cmd, ["-i", str(source), "-o", str(target)]
    )

    assert result.exit_code == 0, result.output
    keys = list(_keys(yaml.safe_load(target.read_text(encoding="utf-8"))))
    assert "localclimatemethod" not in keys
    assert "roughness_sublayer_level" in keys


@pytest.mark.parametrize(
    ("old", "new"),
    [("smdmethod", "soil_moisture"), ("soil_moisture_deficit", "soil_moisture")],
)
def test_a_field_only_a_handler_moves_is_left_as_written(
    old, new, sample_yaml_path, tmp_path
):
    """A guarded rename is value-dependent, so the key rename never applies it.

    In a current-labelled file no version step runs, so the old spelling stays
    as master's converter leaves it, for the loader's own handling.
    """
    assert old in field_names.guarded_spellings("ModelPhysics")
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


def _write(cfg: dict, tmp_path: Path, name: str = "in.yml") -> Path:
    source = tmp_path / name
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return source


def _converted(cfg: dict, tmp_path: Path, **kwargs) -> dict:
    target = tmp_path / "out.yml"
    upgrade_yaml(_write(cfg, tmp_path), target, **kwargs)
    return yaml.safe_load(target.read_text(encoding="utf-8"))


def _folded_cases(cfg: dict) -> dict:
    """Spellings of folded fields, each in a current-labelled sample, keyed by case.

    Each case writes one field a fold moved into a block under a spelling
    the fold reads: flat beside its block, flat with no block, or as an old
    leaf inside the block.
    """
    physics = cfg["model"]["physics"]
    control = cfg["model"]["control"]
    capacitance = physics["stebbs"]["capacitance"]
    return {
        "flat beside its block": (
            ("model", "physics"),
            {
                **physics,
                "stebbs": {
                    k: v for k, v in physics["stebbs"].items() if k != "capacitance"
                },
                "rc_method": capacitance,
            },
        ),
        "flat with no block": (
            ("model", "physics"),
            {
                **{k: v for k, v in physics.items() if k != "stebbs"},
                "rc_method": capacitance,
            },
        ),
        "old leaf inside the block": (
            ("model", "physics"),
            {
                **physics,
                "stebbs": {
                    ("rcmethod" if k == "capacitance" else k): v
                    for k, v in physics["stebbs"].items()
                },
            },
        ),
        "flat beside an empty block": (
            ("model", "control"),
            {
                **{k: v for k, v in control.items() if k != "forcing"},
                "forcing": {},
                "forcing_file": control["forcing"]["file"],
            },
        ),
        "beside a wrapped switch": (
            ("model", "physics"),
            {**physics, "stebbs": {"value": 2}, "rc_method": capacitance},
        ),
    }


@pytest.mark.parametrize(
    "case",
    [
        "flat beside its block",
        "flat with no block",
        "old leaf inside the block",
        "flat beside an empty block",
        "beside a wrapped switch",
    ],
)
def test_a_spelling_of_a_folded_field_is_left_as_written(
    sample_yaml_path, tmp_path, case
):
    """The ledger pass renames keys only; it never moves a value into or out of a block.

    In a file labelled with today's schema no version step runs, so a
    spelling of a field a fold moved into a block (``rc_method`` ->
    ``stebbs.capacitance``, ``forcing_file`` -> ``forcing.file``) reaches
    the output exactly as written, for the loader's folds to read as on
    master. ``stebbs: {value: 2}`` (the old switch, wrapped) beside
    ``rc_method`` is the case a label-free move cannot settle.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    path, node = _folded_cases(cfg)[case]
    cfg[path[0]][path[1]] = node

    out, moved = field_names.rename_to_version(cfg)
    converted = _converted(cfg, tmp_path)

    assert out is cfg
    assert moved == ()
    assert converted[path[0]][path[1]] == node


def test_an_old_stebbs_switch_written_twice_is_refused_by_its_own_step(
    sample_yaml_path, tmp_path
):
    """The one key whose shape changed: ``stebbs`` was the 0/1/2 switch, now the block.

    Without the file's label the ledger cannot tell ``stebbs: {value: 1}``
    from a block, so the entry check reads it as the block and does not
    see the switch spelt twice; the converter's STEBBS step, which runs by
    the label, refuses it as on master.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    physics = cfg["model"]["physics"]
    physics["stebbs"] = {"value": 1}
    physics["stebbs_method"] = {"value": 1}
    cfg.pop("schema_version", None)
    assert field_names.find_spelling_clashes(cfg) == ()

    with pytest.raises(
        YamlUpgradeError, match="Multiple legacy STEBBS master aliases"
    ) as caught:
        upgrade_yaml(_write(cfg, tmp_path), tmp_path / "out.yml", from_ver="2026.4.3")
    assert not isinstance(caught.value, SpellingClashError)


def test_a_setpoint_profile_under_its_old_name_is_left(sample_yaml_path, tmp_path):
    """``HeatingSetpointTemperature`` once held a day profile; today's field holds a number.

    A day profile does not fit today's field (pydantic refuses it), so a
    file labelled past the rename keeps the old key and value rather than
    gain a mapping under a scalar field; the loader reports it.
    """
    profile = {"working_day": 20.0, "holiday": 18.0}
    today = "setpoint_temperature_heating_air"
    assert not field_names.fits_today("ArchetypeProperties", today, profile)
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    archetype = cfg["sites"][0]["properties"]["building_archetype"]
    archetype.pop(today)
    archetype["HeatingSetpointTemperature"] = profile

    out = _converted(cfg, tmp_path)["sites"][0]["properties"]["building_archetype"]

    assert out["HeatingSetpointTemperature"] == profile
    assert today not in out


def test_a_setpoint_number_under_its_old_name_is_renamed(sample_yaml_path, tmp_path):
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    archetype = cfg["sites"][0]["properties"]["building_archetype"]
    today = "setpoint_temperature_heating_air"
    value = archetype[today]
    cfg["sites"][0]["properties"]["building_archetype"] = {
        ("HeatingSetpointTemperature" if key == today else key): held
        for key, held in archetype.items()
    }

    out = _converted(cfg, tmp_path)["sites"][0]["properties"]["building_archetype"]

    assert out[today] == value
    assert "HeatingSetpointTemperature" not in out


def test_a_rename_inside_a_yaml_alias_renames_each_place_alone():
    """A mapping shared by a YAML alias is copied before any key moves.

    One place is an archetype, where ``Wallx1`` is an old spelling; the other
    is a key no class reads, which keeps the mapping as written. The input is
    left untouched.
    """
    shared = {"Wallx1": 0.5}
    document = {
        "sites": [{"properties": {"building_archetype": shared}, "note": shared}]
    }

    out, moved = field_names.rename_to_version(document)

    site = out["sites"][0]
    assert site["properties"]["building_archetype"] == {SEVEN["Wallx1"]: 0.5}
    assert site["note"] == {"Wallx1": 0.5}
    assert document["sites"][0]["properties"]["building_archetype"] == {"Wallx1": 0.5}
    assert moved == (
        ("sites[0].properties.building_archetype", "Wallx1", SEVEN["Wallx1"]),
    )


def test_a_recursive_yaml_alias_is_walked_to_an_end():
    """A document that refers back to itself still converts and is checked."""
    document = yaml.safe_load("model: &m\n  physics:\n    diagmethod: 1\n  self: *m\n")

    out, moved = field_names.rename_to_version(document)

    assert out["model"]["physics"] == {"roughness_sublayer": 1}
    assert out["model"]["self"] is document["model"]  # untouched: the input's own
    assert document["model"]["physics"] == {"diagmethod": 1}
    assert moved == (("model.physics", "diagmethod", "roughness_sublayer"),)
    assert field_names.find_spelling_clashes(document) == ()


def test_only_the_path_to_a_change_is_copied():
    """Copy on write: an untouched place is the input's own object, however shared."""
    shared = {"x": 1}
    document = {
        "model": {"physics": {"diagmethod": 1}, "control": shared},
        "sites": [shared, shared],
    }

    out, _ = field_names.rename_to_version(document)

    assert out is not document
    assert out["model"]["physics"] == {"roughness_sublayer": 1}
    assert out["model"]["control"] is shared
    assert out["sites"] is document["sites"]
    assert document["model"]["physics"] == {"diagmethod": 1}


def test_nothing_to_rename_returns_the_same_document():
    document = {"model": {"physics": {"roughness_sublayer": 1}}}

    out, moved = field_names.rename_to_version(document)

    assert out is document
    assert moved == ()


def test_a_root_clash_keeps_its_location():
    """A clash at the root is reported at the root even when another comes first."""
    spellings = field_names.spellings_by_age(
        "ModelPhysics", ["diagmethod", "roughness_sublayer"]
    )
    error = SpellingClashError(
        "model.physics",
        (
            field_names.SpellingClash("ModelPhysics", "f", spellings, "model.physics"),
            field_names.SpellingClash("ModelPhysics", "f", spellings, ""),
        ),
    )

    assert [clash.location for clash in error.clashes] == ["model.physics", ""]
    assert "at <root>:" in str(error)


def test_a_null_optional_value_is_renamed():
    """``null`` fits an optional field, so its old spelling is renamed like any value."""
    document = {"sites": [{"properties": {"stebbs": {"ApplianceProfile": None}}}]}

    out, moved = field_names.rename_to_version(document)

    assert out["sites"][0]["properties"]["stebbs"] == {"profile_appliance": None}
    assert moved == (
        ("sites[0].properties.stebbs", "ApplianceProfile", "profile_appliance"),
    )


def test_a_declined_move_returns_the_same_document():
    """``forcing: 0`` is no block, and the pass moves nothing into one: nothing is copied."""
    document = {"model": {"control": {"forcing": 0, "forcing_file": "a.txt"}}}

    out, moved = field_names.rename_to_version(document)

    assert out is document
    assert moved == ()
    assert document == {"model": {"control": {"forcing": 0, "forcing_file": "a.txt"}}}


def _two_values(cfg: dict, case: str) -> None:
    control = cfg["model"]["control"]
    if case == "forcing":
        control["forcing_file"] = {"value": "another_forcing.txt"}
    else:
        control["output_file"] = {"format": "txt"}


@pytest.mark.parametrize("case", ["forcing", "output"])
def test_a_folded_field_written_twice_with_two_values_is_refused(
    sample_yaml_path, tmp_path, case
):
    """``forcing_file`` beside ``forcing.file``, or ``output_file`` beside ``output``.

    The two spellings hold different values; the converter refuses the file
    and writes nothing, rather than let a step pick one.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    _two_values(cfg, case)
    target = tmp_path / "out.yml"

    with pytest.raises(
        YamlSpellingClashError, match="More than one spelling"
    ) as caught:
        upgrade_yaml(_write(cfg, tmp_path), target)

    assert caught.value.location == "model.control"
    assert not target.exists()


@pytest.mark.parametrize("case", ["forcing", "output"])
def test_suews_convert_refuses_a_folded_field_written_twice(
    sample_yaml_path, tmp_path, case
):
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    _two_values(cfg, case)
    target = tmp_path / "out.yml"

    result = CliRunner().invoke(
        convert_table_cmd, ["-i", str(_write(cfg, tmp_path)), "-o", str(target)]
    )

    assert result.exit_code != 0
    assert "More than one spelling" in result.output
    assert not target.exists()


def _renamed_in(path: Path, parent: tuple, key: str, old: str) -> dict:
    """The release sample at *path* with *key* under *parent* spelt *old*, in place."""
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    node = _at(cfg, parent[:-1])
    node[parent[-1]] = {
        (old if name == key else name): held for name, held in node[parent[-1]].items()
    }
    return cfg


def _upgraded(cfg: dict, tmp_path: Path, name: str, from_ver=None) -> dict:
    target = tmp_path / f"{name}.out.yml"
    upgrade_yaml(_write(cfg, tmp_path, f"{name}.yml"), target, from_ver=from_ver)
    return yaml.safe_load(target.read_text(encoding="utf-8"))


@pytest.mark.parametrize(
    ("key", "old"),
    [
        ("frontal_area_index", "faimethod"),
        ("roughness_sublayer", "diagmethod"),
        ("roughness_sublayer_level", "localclimatemethod"),
        ("soil_moisture_deficit", "smdmethod"),
    ],
)
def test_an_old_name_in_a_labelled_file_converts_as_the_label_s_name(
    key, old, tmp_path
):
    """The ledger renames to the name at the file's label, before the steps.

    The 2026.6.5 release sample is labelled 2026.5. Written under an older
    spelling, a field converts exactly as it does under its 2026.5 name: the
    version steps then carry the key and migrate the value
    (``faimethod: provided`` reaches ``frontal_area_index: observed``).
    """
    sample = RELEASES / "2026.6.5.yml"
    as_released = _upgraded(
        yaml.safe_load(sample.read_text(encoding="utf-8")), tmp_path, "released"
    )
    older = _upgraded(
        _renamed_in(sample, ("model", "physics"), key, old), tmp_path, "older"
    )

    assert older == as_released


def test_an_old_value_under_an_old_name_is_migrated_by_its_step(tmp_path):
    cfg = _renamed_in(
        RELEASES / "2026.6.5.yml",
        ("model", "physics"),
        "frontal_area_index",
        "faimethod",
    )
    cfg["model"]["physics"]["faimethod"] = "provided"

    physics = _upgraded(cfg, tmp_path, "provided")["model"]["physics"]

    assert physics["frontal_area_index"] == "observed"
    assert "faimethod" not in physics


def test_the_rename_targets_the_name_at_the_label_not_today():
    """At label 2026.4, ``diagmethod`` is ``rslmethod``; the 2026.4 steps rename it on."""
    document = {"model": {"physics": {"diagmethod": 1}}}

    out, moved = field_names.rename_to_version(document, "2026.4")

    assert out["model"]["physics"] == {"rslmethod": 1}
    assert moved == (("model.physics", "diagmethod", "rslmethod"),)


def test_a_spelling_newer_than_the_label_is_left_for_the_steps():
    """``frontal_area_index`` is a 2026.5 name; in a 2026.4 file the steps own it."""
    document = {"model": {"physics": {"frontal_area_index": "observed"}}}

    out, moved = field_names.rename_to_version(document, "2026.4")

    assert out is document
    assert moved == ()


def test_an_older_spelling_in_an_older_release_converts_as_the_release_name(
    tmp_path,
):
    """2026.4.3 writes ``rslmethod``; written as ``diagmethod`` it converts the same."""
    sample = RELEASES / "2026.4.3.yml"
    as_released = _upgraded(
        yaml.safe_load(sample.read_text(encoding="utf-8")),
        tmp_path,
        "released",
        from_ver="2026.4.3",
    )
    older = _upgraded(
        _renamed_in(sample, ("model", "physics"), "rslmethod", "diagmethod"),
        tmp_path,
        "older",
        from_ver="2026.4.3",
    )

    assert older == as_released


def test_an_unknown_key_inside_a_block_is_no_spelling(sample_yaml_path, tmp_path):
    """Identity comes only from recorded spellings, never from a key's prefix.

    ``forcing: {forcing_file: ...}`` is no spelling of ``forcing.file``, so
    the flat ``forcing_file`` beside it is not reported as a second spelling
    to remove; both reach the loader as written, which reports the unknown
    key.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    control = cfg["model"]["control"]
    control["forcing"] = {"forcing_file": "b.txt"}
    control["forcing_file"] = "a.txt"

    assert field_names.find_spelling_clashes(cfg) == ()
    out = _converted(cfg, tmp_path)["model"]["control"]
    assert out["forcing"] == {"forcing_file": "b.txt"}
    assert out["forcing_file"] == "a.txt"


def test_a_nested_physics_family_form_beside_its_flat_switch_is_left_to_the_loader(
    sample_yaml_path, tmp_path
):
    """The ledger records folds, not the physics families' nested forms.

    ``ohm_inc_qf`` beside ``storage_heat.ohm.include_qf`` is not seen by the
    clash check and is converted as written; the loader refuses the pair.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    physics = cfg["model"]["physics"]
    assert "ohm" in physics["storage_heat"]
    physics["ohm_inc_qf"] = 1

    assert field_names.find_spelling_clashes(cfg) == ()
    converted = _converted(cfg, tmp_path)
    assert converted["model"]["physics"]["ohm_inc_qf"] == 1

    with pytest.raises(ValueError, match="both flat 'ohm_inc_qf' and nested"):
        SUEWSConfig(**converted)
