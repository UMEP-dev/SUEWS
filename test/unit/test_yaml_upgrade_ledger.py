"""The YAML converter checks documents against the field-name ledger (#2690).

The ledger only checks; every rename is still done by master's version
steps (Ting Sun, 8 Dec 2026). Before those steps ``upgrade_yaml`` detaches
the document (no two places share a mapping or list) and refuses a file
that spells one field more than one way. A field a fold moved into a block
is left to the step that moves it and to the model.
"""

from __future__ import annotations

from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.table_converter import convert_table_cmd
from supy.data_model.core import field_names
from supy.data_model.core.field_names import SpellingClashError
from supy.util.converter import yaml_upgrade
from supy.util.converter.yaml_upgrade import (
    YamlSpellingClashError,
    YamlUpgradeError,
    upgrade_yaml,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE")]

REPO_ROOT = Path(__file__).resolve().parent.parent.parent
RELEASES = REPO_ROOT / "test" / "fixtures" / "release_configs"


def _release_samples():
    return sorted(RELEASES.glob("*.yml")) + sorted(RELEASES.glob("schema_deltas/*.yml"))


def _from_ver(path: Path):
    """Unlabelled release samples need their tag, as `suews convert -f` does."""
    text = path.read_text(encoding="utf-8")
    return None if "schema_version" in text else path.stem


def _write(cfg: dict, tmp_path: Path, name: str = "in.yml") -> Path:
    source = tmp_path / name
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return source


def _converted(cfg: dict, tmp_path: Path, **kwargs) -> dict:
    target = tmp_path / "out.yml"
    upgrade_yaml(_write(cfg, tmp_path), target, **kwargs)
    return yaml.safe_load(target.read_text(encoding="utf-8"))


# -- Release samples ---------------------------------------------------------


@pytest.mark.parametrize("sample", _release_samples(), ids=lambda p: p.name)
def test_a_release_sample_passes_the_checks_and_converts_as_without_them(
    sample, tmp_path, monkeypatch
):
    """Every shipped release sample passes, and the checks change no output.

    The output is compared with the same conversion run with the entry
    checks replaced by no-ops (a plain ``yaml.safe_load`` read), so any
    value the checks changed or dropped fails here. The version steps are
    master's, unchanged.
    """
    cfg = yaml.safe_load(sample.read_text(encoding="utf-8"))
    assert field_names.find_spelling_clashes(cfg) == ()

    checked = tmp_path / "checked.yml"
    upgrade_yaml(sample, checked, from_ver=_from_ver(sample))
    monkeypatch.setattr(yaml_upgrade, "_load_detached", yaml.safe_load)
    monkeypatch.setattr(yaml_upgrade, "_refuse_spelling_clashes", lambda cfg: None)
    plain = tmp_path / "plain.yml"
    upgrade_yaml(sample, plain, from_ver=_from_ver(sample))

    assert checked.read_text(encoding="utf-8") == plain.read_text(encoding="utf-8")


# -- Two spellings of one field ----------------------------------------------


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
    source = _clashing(sample_yaml_path, tmp_path)
    target = tmp_path / "out.yml"

    result = CliRunner().invoke(
        convert_table_cmd, ["-i", str(source), "-o", str(target)]
    )

    assert result.exit_code != 0
    assert "diagmethod" in result.output
    assert "roughness_sublayer" in result.output
    assert not target.exists()


def _forcing_twice(cfg: dict) -> None:
    cfg["model"]["control"]["forcing_file"] = {"value": "another_forcing.txt"}


def test_a_folded_field_written_twice_is_refused_as_a_clash(sample_yaml_path, tmp_path):
    """``forcing_file`` beside ``forcing.file``.

    ``forcing`` is a new key, so a mapping under it is the block and its
    ``file`` is read as ``forcing.file``; the file is refused as a clash
    (both spellings named) before any step, and nothing is written.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    _forcing_twice(cfg)
    target = tmp_path / "out.yml"

    with pytest.raises(
        YamlSpellingClashError, match="More than one spelling"
    ) as caught:
        upgrade_yaml(_write(cfg, tmp_path), target)

    assert caught.value.location == "model.control"
    assert not target.exists()


def test_suews_convert_refuses_a_folded_field_written_twice(sample_yaml_path, tmp_path):
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    _forcing_twice(cfg)
    target = tmp_path / "out.yml"

    result = CliRunner().invoke(
        convert_table_cmd, ["-i", str(_write(cfg, tmp_path)), "-o", str(target)]
    )

    assert result.exit_code != 0
    assert "More than one spelling" in result.output
    assert not target.exists()


@pytest.mark.parametrize(
    ("where", "old", "new"),
    [
        (("model", "control"), "output_file", "output"),
        (("model", "physics"), "soil_moisture_deficit", "soil_moisture"),
    ],
)
def test_two_spellings_a_guarded_event_joins_are_left_to_its_step(
    sample_yaml_path, tmp_path, monkeypatch, where, old, new
):
    """A guarded event joins different quantities, so the pair is no clash.

    A string ``output_file`` selects a format. ``soil_moisture_deficit``
    held a value that the guarded step maps, so neither is the same quantity
    as today's field. The check stays out of the way: the conversion is the
    same as with the check replaced by a no-op.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    node = cfg
    for step in where:
        node = node[step]
    assert new in node
    node[old] = "txt" if old == "output_file" else node[new]
    assert field_names.find_spelling_clashes(cfg) == ()

    checked = tmp_path / "checked.yml"
    upgrade_yaml(_write(cfg, tmp_path), checked)
    monkeypatch.setattr(yaml_upgrade, "_refuse_spelling_clashes", lambda cfg: None)
    plain = tmp_path / "plain.yml"
    upgrade_yaml(_write(cfg, tmp_path, "again.yml"), plain)
    assert checked.read_text(encoding="utf-8") == plain.read_text(encoding="utf-8")


def test_output_mapping_alias_is_a_clash_even_for_identical_blocks(
    sample_yaml_path, tmp_path
):
    """The entry scan distinguishes an aliased block from a format selector."""
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    control = cfg["model"]["control"]
    control["output_file"] = control["output"]
    assert field_names.find_spelling_clashes(cfg) == ()
    target = tmp_path / "checked.yml"
    with pytest.raises(YamlSpellingClashError, match="output_file") as caught:
        upgrade_yaml(_write(cfg, tmp_path), target)
    assert caught.value.location == "model.control"
    assert not target.exists()


def test_a_sensor_depth_beside_a_layer_depth_is_no_clash():
    """``depth`` (mm, where the sensor sits) and ``layer_depth`` (m, the layer it stands for)."""
    document = {
        "sites": [
            {"properties": {"soil_observation": {"depth": 50, "layer_depth": 0.2}}}
        ]
    }

    assert field_names.find_spelling_clashes(document) == ()


def test_an_old_stebbs_switch_written_twice_is_refused_by_its_own_step(
    sample_yaml_path, tmp_path
):
    """The one key whose shape changed: ``stebbs`` was the 0/1/2 switch, now the block.

    The entry clash check reads neither the STEBBS block nor the fields folded
    under it; in a 2026.4 file the 2026.4 -> 2026.5 ledger rename step refuses
    the flat switch written twice with a structured spelling-clash error.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    physics = cfg["model"]["physics"]
    physics["stebbs"] = {"value": 1}
    physics["stebbs_method"] = {"value": 1}
    cfg.pop("schema_version", None)
    assert field_names.find_spelling_clashes(cfg) == ()

    with pytest.raises(YamlSpellingClashError) as caught:
        upgrade_yaml(_write(cfg, tmp_path), tmp_path / "out.yml", from_ver="2026.4.3")
    assert caught.value.location == "model.physics"
    assert "stebbs" in str(caught.value)
    assert "stebbs_method" in str(caught.value)


@pytest.mark.parametrize(
    ("key", "value"),
    [
        ("stebbsmethod", {"value": 1}),
        ("stebbs_method", {"value": 1}),
        ("capacitance", {"value": 1}),
        ("rcmethod", {"value": 1}),
    ],
)
def test_the_stebbs_block_and_its_folded_fields_are_left_to_the_model(key, value):
    """The STEBBS fields are left out of the clash check, beside the block or not.

    ``stebbs`` names the block today and named the switch before the fold,
    so the ledger cannot tell from a key which one a mapping under it is.
    The converter's STEBBS step and the model judge these keys.
    """
    document = {
        "model": {"physics": {"stebbs": {"enabled": 1, "capacitance": 1}, key: value}}
    }

    assert field_names.find_spelling_clashes(document) == ()


def test_a_wrapped_stebbs_switch_is_not_read_as_a_spelling():
    """``stebbs: {value: 1}`` names no spelling the clash check reads."""
    document = {"model": {"physics": {"stebbs": {"value": 1}}}}

    assert field_names.find_spelling_clashes(document) == ()


def test_a_retired_field_spelt_twice_is_a_clash():
    """A rename before a retirement still joins the two spellings of the field."""
    node = {"BuildingType": "a", "building_type": "b"}
    clashes = field_names.find_spelling_clashes({
        "sites": [{"properties": {"building_archetype": node}}]
    })

    assert [clash.location for clash in clashes] == [
        "sites[0].properties.building_archetype"
    ]
    assert {spelling.spelling for spelling in clashes[0].spellings} == {
        "BuildingType",
        "building_type",
    }


def test_the_message_names_the_root_location():
    """The error's message formatting: a clash located at the root reads ``<root>``.

    No field of the root class has two recorded spellings today, so this is
    built by hand; it checks the message, not the check.
    """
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


def test_conflicting_schema_labels_refused_outside_ledger(sample_yaml_path, tmp_path):
    """The converter classifies metadata separately from spelling clashes."""
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    cfg["version"] = "2026.4"
    assert field_names.find_spelling_clashes(cfg) == ()
    with pytest.raises(YamlUpgradeError, match="Conflicting version metadata"):
        _converted(cfg, tmp_path)


@pytest.mark.parametrize(
    ("key", "other"),
    [("parameter_source", "parameters"), ("capacitance", "capacitance")],
)
def test_nothing_inside_the_stebbs_block_is_read(key, other):
    """The clash check does not enter ``stebbs``: the STEBBS step and the model judge it."""
    document = {"model": {"physics": {"stebbs": {key: "a", other: "b"}}}}

    assert field_names.find_spelling_clashes(document) == ()


def test_the_exclusion_is_model_physics_stebbs_only():
    """A site's ``properties.stebbs`` block is checked like any other node.

    Only ``model.physics.stebbs`` (the old switch, now the STEBBS block) is
    left out; the same two spellings of one STEBBS property are a clash in
    a site's block and are not read in the physics block.
    """
    node = {"DHWDensity": 1, "hot_water_density": 2}
    in_site = {"sites": [{"properties": {"stebbs": dict(node)}}]}
    in_physics = {"model": {"physics": {"stebbs": dict(node)}}}

    clashes = field_names.find_spelling_clashes(in_site)

    assert [(clash.owner, clash.location) for clash in clashes] == [
        ("StebbsProperties", "sites[0].properties.stebbs")
    ]
    assert {spelling.spelling for spelling in clashes[0].spellings} == set(node)
    assert field_names.find_spelling_clashes(in_physics) == ()


# -- YAML aliases -------------------------------------------------------------


def test_a_shared_anchor_is_detached_before_any_step(tmp_path):
    """A step that edits one place in place does not reach the other places.

    In the 2026.6.5 release sample (labelled 2026.5), ``forcing.file`` and
    ``frontal_area_index`` (the ``faimethod`` field) share one anchored
    mapping. A version step migrates the retired selector value
    ``provided`` to ``observed`` by editing that mapping in place; the
    forcing file keeps the value written for it (without the detach it
    became ``observed`` too).
    """
    text = (RELEASES / "2026.6.5.yml").read_text(encoding="utf-8")
    for old, new in (
        (
            "      file:\n        value: Kc_2012_data_60.txt\n",
            "      file: &shared\n        value: provided\n",
        ),
        ("    frontal_area_index: observed\n", "    frontal_area_index: *shared\n"),
    ):
        assert old in text
        text = text.replace(old, new, 1)
    source = tmp_path / "anchored.yml"
    source.write_text(text, encoding="utf-8")
    loaded = yaml.safe_load(text)
    assert (
        loaded["model"]["physics"]["frontal_area_index"]
        is (loaded["model"]["control"]["forcing"]["file"])
    )
    target = tmp_path / "out.yml"

    with pytest.raises(YamlUpgradeError, match="no release fits"):
        upgrade_yaml(source, target)
    assert not target.exists()
    upgrade_yaml(source, target, from_ver="2026.6.5")

    out = yaml.safe_load(target.read_text(encoding="utf-8"))
    assert out["model"]["physics"]["frontal_area_index"] == {"value": "observed"}
    assert out["model"]["control"]["forcing"]["file"] == {"value": "provided"}


def test_a_recursive_alias_is_refused(tmp_path):
    source = tmp_path / "loop.yml"
    source.write_text(
        "schema_version: '2026.5'\nmodel: &m\n  self: *m\n", encoding="utf-8"
    )
    target = tmp_path / "out.yml"

    with pytest.raises(YamlUpgradeError, match="recursive alias"):
        upgrade_yaml(source, target)
    assert not target.exists()


def test_an_alias_bomb_is_refused(tmp_path):
    """Nine levels of ten-fold aliases would expand to a billion entries."""
    lines = ["schema_version: '2026.5'", "a0: &a0 [x, x, x, x, x, x, x, x, x, x]"]
    for level in range(1, 10):
        refs = ", ".join([f"*a{level - 1}"] * 10)
        lines.append(f"a{level}: &a{level} [{refs}]")
    source = tmp_path / "bomb.yml"
    source.write_text("\n".join(lines) + "\n", encoding="utf-8")

    with pytest.raises(YamlUpgradeError, match="aliases expand to more than"):
        upgrade_yaml(source, tmp_path / "out.yml")


def test_a_merge_key_chain_is_measured_before_it_is_built(tmp_path):
    """Merge keys are expanded by the YAML constructor, so they are counted first."""
    lines = ["schema_version: '2026.5'", "m0: &m0 {k0: 1}"]
    lines += [f"m{i}: &m{i} {{<<: *m{i - 1}, k{i}: 1}}" for i in range(1, 3000)]
    source = tmp_path / "merges.yml"
    source.write_text("\n".join(lines) + "\n", encoding="utf-8")

    with pytest.raises(YamlUpgradeError, match="aliases expand to more than"):
        upgrade_yaml(source, tmp_path / "out.yml")


def test_loading_gives_each_alias_its_own_nodes():
    loaded = yaml_upgrade._load_detached("x: &s {v: [1]}\ny: *s\nz: {<<: *s}\n")

    assert loaded == {"x": {"v": [1]}, "y": {"v": [1]}, "z": {"v": [1]}}
    assert loaded["x"] is not loaded["y"]
    assert loaded["x"]["v"] is not loaded["z"]["v"]


def test_detaching_keeps_order_values_and_unshared_nodes():
    shared = {"b": [1, 2], "a": None}
    document = {"z": shared, "y": [shared, "s"], "x": 1.5}

    out = yaml_upgrade._detached(document)

    assert out == document
    assert list(out) == ["z", "y", "x"]
    assert out["z"] is not out["y"][0]
    assert out["z"]["b"] is not out["y"][0]["b"]


@pytest.mark.parametrize(
    ("schema_version", "key", "value"),
    [
        ("2025.10", "storageheatmethod", {"value": 3}),
        ("2026.5", "storage_heat", 3),
        ("2026.5", "storage_heat", 3.0),
        ("2026.5", "storage_heat", {"value": 3.0}),
        ("2026.5", "storage_heat", "S17"),
        ("2026.5", "storage_heat", {"value": "S17"}),
        ("2026.5", "storage_heat", {"anohm": {"value": 3}}),
        ("2026.5", "storage_heat", {"scheme": "anohm"}),
        ("2026.5", "storage_heat", {"scheme": "S17"}),
        ("2026.6.dev2", "storage_heat", {"scheme": {"value": 3}}),
        # AnOHM was retired in 2026.6.dev30 (gh#2907), so configurations
        # written after its revival are warned as well.
        ("2026.6.dev3", "storage_heat", 3),
        ("2026.6.dev29", "storage_heat", {"value": 3}),
    ],
)
def test_legacy_anohm_code_3_emits_converter_warning_and_advisory(
    tmp_path, capsys, schema_version, key, value
):
    doc = {
        "schema_version": schema_version,
        "model": {"physics": {key: value}},
        "sites": [],
    }
    # These synthetic handler probes do not claim to fit a complete release.
    # Select the exact release to test its advisory independently of inference.
    if schema_version == "2026.5":
        doc["schema_version"] = "2026.6.5"
    res = yaml_upgrade.to_current_schema(doc)
    advisories = [m for m in res.advisories if "storage heat method 3 (AnOHM)" in m]
    assert len(advisories) == 1
    assert "retired" in advisories[0]
    for successor in ("OHM (1)", "EHC (5)", "DyOHM (6)"):
        assert successor in advisories[0]

    src = tmp_path / "anohm.yml"
    dst = tmp_path / "out.yml"
    src.write_text(yaml.safe_dump(doc, sort_keys=False), encoding="utf-8")
    upgrade_yaml(src, dst)
    captured = capsys.readouterr()
    assert "storage heat method 3 (AnOHM)" in (captured.out + captured.err)


@pytest.mark.parametrize(
    ("schema_version", "key", "value"),
    [
        ("2026.5", "storage_heat", 1),
        ("2026.5", "storage_heat", 5),
        ("2026.5", "storage_heat", True),
        ("2026.5", "storage_heat", False),
        ("2026.5", "storage_heat", {"value": True}),
        ("2026.5", "storage_heat", 3.5),
    ],
)
def test_anohm_warning_does_not_fire_for_other_codes(
    schema_version, key, value
):
    doc = {
        "schema_version": schema_version,
        "model": {"physics": {key: value}},
        "sites": [],
    }
    # These synthetic handler probes do not claim to fit a complete release.
    # Select the exact release to test its advisory independently of inference.
    if schema_version == "2026.5":
        doc["schema_version"] = "2026.6.5"
    res = yaml_upgrade.to_current_schema(doc)
    assert not any("storage heat method 3 (AnOHM)" in msg for msg in res.advisories)
