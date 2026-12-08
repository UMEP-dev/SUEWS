"""The YAML converter checks documents against the field-name ledger (#2690).

The ledger only checks; every rename is still done by master's version
steps (Ting Sun, 8 Dec 2026). Before those steps ``upgrade_yaml`` detaches
the document (no two places share a mapping or list), refuses a file that
spells one field more than one way, and refuses a file that writes a
spelling the ledger records as replaced at or before the file's own label.
"""

from __future__ import annotations

from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.table_converter import convert_table_cmd
from supy.data_model.configuration.version import CURRENT_SCHEMA_VERSION
from supy.data_model.core import field_names
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_names import OldSpellingError, SpellingClashError
from supy.util.converter import yaml_upgrade
from supy.util.converter.yaml_upgrade import (
    YamlOldSpellingError,
    YamlSpellingClashError,
    YamlUpgradeError,
    upgrade_yaml,
)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE")]

REPO_ROOT = Path(__file__).resolve().parent.parent.parent
RELEASES = REPO_ROOT / "test" / "fixtures" / "release_configs"

# The seven old names master's converter left as written when the file's
# label was already past their rename; the converter now refuses them in
# such a file (Ting Sun, 8 Dec 2026, 11:29): old spelling -> name today.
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


def _label(path: Path) -> str:
    """The schema label ``upgrade_yaml`` reads a release sample under."""
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    tag = _from_ver(path) or str(cfg["schema_version"])
    return yaml_upgrade._resolve_package_to_schema(tag)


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


def _write(cfg: dict, tmp_path: Path, name: str = "in.yml") -> Path:
    source = tmp_path / name
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return source


def _converted(cfg: dict, tmp_path: Path, **kwargs) -> dict:
    target = tmp_path / "out.yml"
    upgrade_yaml(_write(cfg, tmp_path), target, **kwargs)
    return yaml.safe_load(target.read_text(encoding="utf-8"))


def _at(node, path):
    for step in path:
        node = node[step]
    return node


def _renamed_in(path: Path, parent: tuple, key: str, old: str) -> dict:
    """The release sample at *path* with *key* under *parent* spelt *old*, in place."""
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    node = _at(cfg, parent[:-1])
    node[parent[-1]] = {
        (old if name == key else name): held for name, held in node[parent[-1]].items()
    }
    return cfg


# -- Release samples ---------------------------------------------------------


@pytest.mark.parametrize("sample", _release_samples(), ids=lambda p: p.name)
def test_a_release_sample_passes_the_checks_and_converts_as_without_them(
    sample, tmp_path, monkeypatch
):
    """Every shipped release sample passes, and the checks change no output.

    The output is compared with the same conversion run with the three
    entry checks replaced by no-ops (a plain ``yaml.safe_load`` read), so
    any value the checks changed or dropped fails here. The version steps
    are master's, unchanged.
    """
    cfg = yaml.safe_load(sample.read_text(encoding="utf-8"))
    assert field_names.find_old_spellings(cfg, _label(sample)) == ()

    checked = tmp_path / "checked.yml"
    upgrade_yaml(sample, checked, from_ver=_from_ver(sample))
    monkeypatch.setattr(yaml_upgrade, "_load_detached", yaml.safe_load)
    monkeypatch.setattr(yaml_upgrade, "_refuse_spelling_clashes", lambda cfg: None)
    monkeypatch.setattr(yaml_upgrade, "_refuse_old_spellings", lambda cfg, v: None)
    plain = tmp_path / "plain.yml"
    upgrade_yaml(sample, plain, from_ver=_from_ver(sample))

    assert checked.read_text(encoding="utf-8") == plain.read_text(encoding="utf-8")


# -- Older than the label: refused -------------------------------------------


@pytest.mark.parametrize(("old", "new"), sorted(SEVEN.items()))
def test_an_old_name_in_a_current_file_is_refused(old, new, sample_yaml_path, tmp_path):
    """The seven names master left as written are refused, and nothing is written.

    The message names the spelling, where it sits, the file's label, the
    version that replaced it and today's name.
    """
    source = _with_old_spelling(sample_yaml_path, tmp_path, old, new)
    target = tmp_path / "out.yml"

    with pytest.raises(YamlOldSpellingError) as caught:
        upgrade_yaml(source, target)

    error = caught.value
    assert isinstance(error, YamlUpgradeError)
    assert isinstance(error, OldSpellingError)
    assert error.label == CURRENT_SCHEMA_VERSION
    [found] = error.spellings
    assert (found.spelling, found.name_today) == (old, new)
    message = str(error)
    assert f"labelled schema {CURRENT_SCHEMA_VERSION}" in message
    assert f".{old}' was replaced at schema {found.replaced_at}" in message
    assert f"today's name is '{new}'" in message
    assert not target.exists()


def test_the_message_names_the_version_to_convert_from(sample_yaml_path, tmp_path):
    source = _with_old_spelling(sample_yaml_path, tmp_path, "Wallx1", SEVEN["Wallx1"])

    with pytest.raises(YamlOldSpellingError) as caught:
        upgrade_yaml(source, tmp_path / "out.yml")

    [found] = caught.value.spellings
    assert (found.replaced_at, found.was_name_at) == ("2026.1", "2025.12")
    assert "it was the field's name at schema 2025.12" in str(caught.value)
    assert "suews convert -f 2025.12" in str(caught.value)


def test_a_spelling_replaced_at_the_lineage_root_has_no_version_to_convert_from():
    """``diagmethod`` was renamed before the oldest schema the converter reads."""
    document = {"model": {"physics": {"diagmethod": 1}}}

    [found] = field_names.find_old_spellings(document, CURRENT_SCHEMA_VERSION)
    message = str(OldSpellingError(CURRENT_SCHEMA_VERSION, (found,)))

    assert found.was_name_at is None
    assert "no schema the converter reads used it as the field's name" in message
    assert "suews convert -f" not in message
    assert "write today's name for it" in message


def test_a_spelling_only_a_collapsed_cycle_used_has_no_version_to_convert_from():
    """``control_daylight`` lived and was replaced inside the 2026.5 dev cycle.

    No schema the converter reads (2026.4, or 2026.5 after the cycle) used
    it as the name, so the message proposes no ``-f`` version.
    """
    document = {"sites": [{"properties": {"stebbs": {"control_daylight": 1}}}]}

    [found] = field_names.find_old_spellings(document, CURRENT_SCHEMA_VERSION)
    message = str(OldSpellingError(CURRENT_SCHEMA_VERSION, (found,)))

    assert (found.replaced_at, found.was_name_at) == ("2026.5", None)
    assert "suews convert -f" not in message


def test_a_guarded_spelling_is_never_offered_as_a_rename():
    """``soil_observation.depth`` (sensor depth, mm) is not today's ``layer_depth``.

    The ledger records a guard on that move, so the message routes the user
    to the conversion step that migrates the value instead of naming a key
    to write.
    """
    document = {"sites": [{"properties": {"soil_observation": {"depth": 300}}}]}

    [found] = field_names.find_old_spellings(document, CURRENT_SCHEMA_VERSION)
    message = str(OldSpellingError(CURRENT_SCHEMA_VERSION, (found,)))

    assert (found.guard, found.was_name_at) == ("soil_observed_contract", "2026.6.dev8")
    assert "cannot be renamed by hand" in message
    assert "today's name is" not in message
    assert "suews convert -f 2026.6.dev8" in message


def test_spellings_are_reported_in_file_order_with_the_oldest_version():
    document = {
        "model": {"physics": {"faimethod": "observed", "rslmethod": 1}},
        "sites": [{"properties": {"building_archetype": {"Wallx1": 0.5}}}],
    }

    found = field_names.find_old_spellings(document, CURRENT_SCHEMA_VERSION)
    message = str(OldSpellingError(CURRENT_SCHEMA_VERSION, found))

    assert [(old.location, old.spelling) for old in found] == [
        ("model.physics", "faimethod"),
        ("model.physics", "rslmethod"),
        ("sites[0].properties.building_archetype", "Wallx1"),
    ]
    assert "suews convert -f 2025.12" in message


@pytest.mark.parametrize(
    ("parent", "old", "today"),
    [
        (("model", "physics"), "faimethod", "frontal_area_index"),
        (("model", "physics"), "smdmethod", "soil_moisture"),
        (("model", "physics"), "soil_moisture_deficit", "soil_moisture"),
        (("model", "physics"), "rc_method", "stebbs.capacitance"),
        (("model", "physics"), "stebbs_method", "stebbs.enabled"),
        (("model", "control"), "forcing_file", "forcing.file"),
        (("model", "control"), "output_file", "output"),
    ],
)
def test_renamed_moved_and_folded_spellings_are_refused_past_their_event(
    parent, old, today
):
    """Value-dependent moves and folds are refused like renames when past the label."""
    document = {parent[0]: {parent[1]: {old: 1}}}

    [found] = field_names.find_old_spellings(document, CURRENT_SCHEMA_VERSION)

    assert (found.location, found.spelling, found.name_today) == (
        ".".join(parent),
        old,
        today,
    )


def test_an_old_name_in_an_older_release_is_refused(tmp_path):
    """2026.4.3 writes ``rslmethod``; ``diagmethod`` there is older than its label."""
    cfg = _renamed_in(
        RELEASES / "2026.4.3.yml", ("model", "physics"), "rslmethod", "diagmethod"
    )

    with pytest.raises(YamlOldSpellingError):
        _converted(cfg, tmp_path, from_ver="2026.4.3")


def test_suews_convert_reports_an_old_name_and_writes_nothing(
    sample_yaml_path, tmp_path
):
    """The outer boundary: the command line names the spelling and fails."""
    source = _with_old_spelling(
        sample_yaml_path, tmp_path, "localclimatemethod", "roughness_sublayer_level"
    )
    target = tmp_path / "out.yml"

    result = CliRunner().invoke(
        convert_table_cmd, ["-i", str(source), "-o", str(target)]
    )

    assert result.exit_code != 0
    assert "localclimatemethod" in result.output
    assert "roughness_sublayer_level" in result.output
    assert not target.exists()


# -- What passes -------------------------------------------------------------


def test_public_and_accepted_spellings_pass():
    """``snow`` is a public alias; ``DestinationWasteHeat`` a spelling the loader takes."""
    document = {
        "model": {"physics": {"snow": 1}},
        "sites": [{"properties": {"stebbs": {"DestinationWasteHeat": 1}}}],
    }

    assert field_names.find_old_spellings(document, CURRENT_SCHEMA_VERSION) == ()


def test_a_spelling_newer_than_the_label_is_left_as_on_master():
    """``frontal_area_index`` is a 2026.5 name; in a 2026.4 file the steps own it."""
    document = {"model": {"physics": {"frontal_area_index": "observed"}}}

    assert field_names.find_old_spellings(document, "2026.4") == ()


def test_a_name_replaced_in_the_2026_5_cycle_is_refused_in_a_2026_5_file(tmp_path):
    """A file labelled 2026.5 holds every name of that release.

    The dev cycle's files carried ``2026.5.devN`` labels, which the converter
    does not read, so a file labelled plain 2026.5 is refused when it writes
    a name the cycle replaced (``faimethod`` in the 2026.6.5 release sample).
    """
    sample = RELEASES / "2026.6.5.yml"
    older = _renamed_in(sample, ("model", "physics"), "frontal_area_index", "faimethod")

    with pytest.raises(YamlOldSpellingError) as caught:
        _converted(older, tmp_path)

    [found] = caught.value.spellings
    assert (found.spelling, found.replaced_at, found.was_name_at) == (
        "faimethod",
        "2026.5",
        "2026.4",
    )
    with pytest.raises(field_names.LedgerError):
        field_names.find_old_spellings(older, "not-a-version")


def test_an_old_leaf_inside_a_block_is_left_to_the_loader():
    """``stebbs: {rcmethod: ...}`` is no recorded spelling; the loader's block aliases read it."""
    document = {"model": {"physics": {"stebbs": {"rcmethod": 1}}}}

    assert field_names.find_old_spellings(document, CURRENT_SCHEMA_VERSION) == ()


def test_an_unknown_key_inside_a_block_is_no_spelling():
    """Identity comes only from recorded spellings, never from a key's prefix.

    ``forcing: {forcing_file: ...}`` is no spelling of ``forcing.file``: the
    flat ``forcing_file`` beside it is an old spelling, not a second one.
    """
    document = {"model": {"control": {"forcing": {"forcing_file": "b.txt"}}}}
    document["model"]["control"]["forcing_file"] = "a.txt"

    assert field_names.find_spelling_clashes(document) == ()
    found = field_names.find_old_spellings(document, CURRENT_SCHEMA_VERSION)
    assert [(old.location, old.spelling) for old in found] == [
        ("model.control", "forcing_file")
    ]


def test_a_nested_physics_family_form_beside_its_flat_switch_is_left_to_the_loader(
    sample_yaml_path, tmp_path
):
    """The ledger records folds, not the physics families' nested forms.

    ``ohm_inc_qf`` beside ``storage_heat.ohm.include_qf`` is seen by neither
    check and is converted as written; the loader refuses the pair.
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


def _two_values(cfg: dict, case: str) -> None:
    control = cfg["model"]["control"]
    if case == "forcing":
        control["forcing_file"] = {"value": "another_forcing.txt"}
    else:
        control["output_file"] = {"format": "txt"}


@pytest.mark.parametrize("case", ["forcing", "output"])
def test_a_folded_field_written_twice_is_refused_as_a_clash(
    sample_yaml_path, tmp_path, case
):
    """``forcing_file`` beside ``forcing.file``, or ``output_file`` beside ``output``.

    The clash check runs first, so the file is refused as a clash (both
    spellings named) rather than as an old spelling; nothing is written.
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


def test_an_old_stebbs_switch_written_twice_is_refused_by_its_own_step(
    sample_yaml_path, tmp_path
):
    """The one key whose shape changed: ``stebbs`` was the 0/1/2 switch, now the block.

    The ledger reads ``stebbs: {value: 1}`` as the block, so the entry check
    does not see the switch spelt twice; in a 2026.4 file the converter's
    STEBBS step refuses it, as on master.
    """
    cfg = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    physics = cfg["model"]["physics"]
    physics["stebbs"] = {"value": 1}
    physics["stebbs_method"] = {"value": 1}
    cfg.pop("schema_version", None)
    assert field_names.find_spelling_clashes(cfg) == ()
    assert field_names.find_old_spellings(cfg, "2026.4") == ()

    with pytest.raises(
        YamlUpgradeError, match="Multiple legacy STEBBS master aliases"
    ) as caught:
        upgrade_yaml(_write(cfg, tmp_path), tmp_path / "out.yml", from_ver="2026.4.3")
    assert not isinstance(caught.value, SpellingClashError)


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

    upgrade_yaml(source, target)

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
