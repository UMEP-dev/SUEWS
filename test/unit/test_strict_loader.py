"""The library entry reads only the current schema, strictly (gh#2690).

Every test goes through an outermost public route: ``SUEWSConfig.from_yaml``,
``SUEWSConfig.from_dict``, ``to_yaml`` or the ``suews validate``, ``run`` and
``convert`` commands. Older documents reach the current schema through the
converter alone (``to_current_schema``): a file or dict labelled with an
older ``schema_version`` is converted in memory with a notice, an unlabelled
one is read as current, and a label with no conversion route is refused.
"""

from __future__ import annotations

import contextlib
import copy
from importlib.resources import as_file, files
import logging
from pathlib import Path
import re

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.type import SITE_AIR_TEMPERATURE_FIELDS
from supy.util.converter.yaml_upgrade import upgrade_yaml

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-VALID", "C-MIGRATE", "C-ERROR"),
]

REPO_ROOT = Path(__file__).resolve().parents[2]
RELEASE_DIR = REPO_ROOT / "test" / "fixtures" / "release_configs"
SAMPLE_RESOURCE = files("supy") / "sample_data" / "sample_config.yml"
PROBE_KEY = "zz_probe_unknown_key"


_SAMPLE_CACHE = yaml.safe_load(SAMPLE_RESOURCE.read_text(encoding="utf-8"))


def _sample() -> dict:
    return copy.deepcopy(_SAMPLE_CACHE)


def _write(path: Path, data: dict) -> Path:
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return path


def _mapping_paths(node, path=()):
    """Yield the path of every mapping node below the root."""
    if isinstance(node, dict):
        if path:
            yield path
        for key, value in node.items():
            yield from _mapping_paths(value, (*path, key))
    elif isinstance(node, list):
        for index, value in enumerate(node):
            yield from _mapping_paths(value, (*path, index))


def _node(data, path):
    for part in path:
        data = data[part]
    return data


def _dump(config: SUEWSConfig) -> dict:
    dumped = config.model_dump(mode="json", exclude={"schema_version"})
    return {k: v for k, v in dumped.items() if not k.startswith("_")}


def test_current_sample_loads_through_every_route(tmp_path):
    """The shipped sample loads from a file and as a dict, with equal results."""
    with as_file(SAMPLE_RESOURCE) as sample_path:
        from_file = SUEWSConfig.from_yaml(str(sample_path))
    from_dict = SUEWSConfig.from_dict(_sample())

    assert from_file.schema_version == CURRENT_SCHEMA_VERSION
    assert _dump(from_file) == _dump(from_dict)


def test_unknown_key_refused_at_every_mapping_node():
    """An unknown key is refused at every mapping node of the sample.

    Each node gets its own probe key. A refusal names the probes it found;
    those are removed and the load repeated, because a block refused with a
    plain error (a readable physics form, a profile) hides what is wrong
    below it. Every probe must be named by some refusal, and the loop must
    end with no probe left.
    """
    sample = _sample()
    paths = list(_mapping_paths(sample))
    remaining = {f"{PROBE_KEY}_{index}": path for index, path in enumerate(paths)}
    rounds = 0
    while remaining:
        rounds += 1
        data = copy.deepcopy(sample)
        for probe, path in remaining.items():
            _node(data, path)[probe] = 1
        try:
            SUEWSConfig.from_dict(data)
        except ValueError as exc:
            message = str(exc)
        else:
            raise AssertionError(
                f"{len(remaining)} of {len(paths)} nodes accepted: "
                f"{list(remaining.values())[:10]}"
            )
        named = {probe for probe in remaining if re.search(rf"\b{probe}\b", message)}
        assert named, ("a refusal named no probe", message[:300])
        for probe in named:
            del remaining[probe]

    assert len(paths) > 1000
    assert rounds < len(paths) / 10


def test_unknown_key_refused_in_wrapped_stebbs_field():
    """A key beside a STEBBS field's ``value`` is refused too."""
    data = _sample()
    stebbs = data["sites"][0]["properties"]["stebbs"]
    stebbs["depth_ground"] = {"value": 2.0, PROBE_KEY: 123}

    with pytest.raises(ValueError, match=PROBE_KEY):
        SUEWSConfig.from_dict(data)


def test_unknown_top_level_key_refused():
    data = _sample()
    data[PROBE_KEY] = 1

    with pytest.raises(ValueError, match=PROBE_KEY):
        SUEWSConfig.from_dict(data)


def test_model_validate_refuses_nested_unknown_key():
    """Strictness is a property of every node, not of one entry function."""
    data = _sample()
    data["sites"][0]["properties"]["lat"]["ref"] = {PROBE_KEY: 1}

    with pytest.raises(Exception, match=PROBE_KEY):
        SUEWSConfig.model_validate(data)


def _with_old_physics_spelling(data: dict) -> dict:
    physics = data["model"]["physics"]
    physics.pop("net_radiation")
    physics["netradiationmethod"] = {"value": 3}
    return data


def test_old_spelling_in_current_labelled_file_refused_with_path(tmp_path):
    path = _write(tmp_path / "current.yml", _with_old_physics_spelling(_sample()))

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_yaml(str(path))

    message = str(excinfo.value)
    assert "model.physics.netradiationmethod" in message
    assert "extra_forbidden" in message


def test_old_spelling_in_unlabelled_file_refused_with_convert_hint(tmp_path):
    data = _with_old_physics_spelling(_sample())
    del data["schema_version"]
    path = _write(tmp_path / "unlabelled.yml", data)

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_yaml(str(path))

    message = str(excinfo.value)
    assert "model.physics.netradiationmethod" in message
    assert "suews-convert" in message
    assert "-f <release-tag>" in message
    assert "Cannot resolve configuration" not in message


def test_unlabelled_release_sample_requires_conversion(tmp_path):
    """Loaders refuse old unlabelled forms; the converter infers their source."""
    release = RELEASE_DIR / "2026.4.3.yml"
    assert "schema_version" not in yaml.safe_load(release.read_text(encoding="utf-8"))

    with pytest.raises(ValueError, match=r"suews-convert .* -f <release-tag>"):
        SUEWSConfig.from_yaml(str(release))

    converted = tmp_path / "converted.yml"
    upgrade_yaml(release, converted)
    assert (
        SUEWSConfig.from_yaml(str(converted)).schema_version == CURRENT_SCHEMA_VERSION
    )


@pytest.mark.parametrize(
    ("release", "label"),
    [
        ("2026.4.3", "2026.4"),
        ("2026.6.5", "2026.5"),
        ("2026.6.5", "2026.5.dev3"),
        ("2025.10.15", "0.1"),
    ],
)
def test_labelled_older_file_converted_in_memory_with_notice(
    tmp_path, caplog, release, label
):
    """A labelled older file loads as its converted copy does, with one notice."""
    source = RELEASE_DIR / f"{release}.yml"
    data = yaml.safe_load(source.read_text(encoding="utf-8"))
    data["schema_version"] = label
    labelled = _write(tmp_path / "labelled.yml", data)
    converted = tmp_path / "converted.yml"
    upgrade_yaml(source, converted, from_ver=release)

    if label == "0.1":
        with pytest.raises(ValueError, match=r"several releases fit.*-f <release tag>"):
            SUEWSConfig.from_yaml(str(labelled))
        return

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        loaded = SUEWSConfig.from_yaml(str(labelled))

    notices = [
        r.getMessage()
        for r in caplog.records
        if "converted in memory" in r.getMessage()
    ]
    assert len(notices) == 1
    assert f"schema {label}" in notices[0]
    assert "suews convert" in notices[0]
    assert loaded.schema_version == CURRENT_SCHEMA_VERSION
    assert _dump(loaded) == _dump(SUEWSConfig.from_yaml(str(converted)))


def test_converted_file_saves_without_bookkeeping(tmp_path):
    """A file converted on load saves as a plain current file and reloads."""
    data = _sample()
    data["schema_version"] = "2026.6.dev24"
    labelled = _write(tmp_path / "dev24.yml", data)
    saved = tmp_path / "saved.yml"

    SUEWSConfig.from_yaml(str(labelled)).to_yaml(str(saved))

    written = yaml.safe_load(saved.read_text(encoding="utf-8"))
    assert written["schema_version"] == CURRENT_SCHEMA_VERSION
    assert not [key for key in written if str(key).startswith("_")]
    assert SUEWSConfig.from_yaml(str(saved)).schema_version == CURRENT_SCHEMA_VERSION


def test_spartacus_direct_fraction_kept_through_conversion(tmp_path):
    """The release samples' SPARTACUS direct fraction (0.45) reaches model.physics."""
    source = RELEASE_DIR / "2026.6.5.yml"
    converted = tmp_path / "converted.yml"
    upgrade_yaml(source, converted, from_ver="2026.6.5")

    loaded = SUEWSConfig.from_yaml(str(converted))

    fraction = loaded.model.physics.sw_dn_direct_frac
    assert getattr(fraction, "value", fraction) == pytest.approx(0.45)


def test_forcing_file_value_form_converted(tmp_path):
    """``forcing_file: {value: ...}`` reaches ``forcing.file`` through the converter."""
    data = yaml.safe_load((RELEASE_DIR / "2026.4.3.yml").read_text(encoding="utf-8"))
    control = data["model"]["control"]
    control["forcing_file"] = {"value": "forcing_value_form.txt"}
    source = _write(tmp_path / "source.yml", data)
    converted = tmp_path / "converted.yml"

    upgrade_yaml(source, converted, from_ver="2026.4.3")
    loaded = SUEWSConfig.from_yaml(str(converted))

    forcing_file = loaded.model.control.forcing.file
    assert getattr(forcing_file, "value", forcing_file) == "forcing_value_form.txt"


def test_dict_with_older_label_is_converted_like_a_file():
    """A dict that names an older schema is converted as its file would be."""
    path = RELEASE_DIR / "2026.6.5.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    assert data["schema_version"] == "2026.5"

    from_dict = SUEWSConfig.from_dict(data)
    from_file = SUEWSConfig.from_yaml(str(path))

    assert from_dict.schema_version == CURRENT_SCHEMA_VERSION
    assert _dump(from_dict) == _dump(from_file)


def test_hdd_id_list_still_loads():
    """The twelve-value ``hdd_id`` list is the current form (the sample uses it)."""
    data = _sample()
    values = [float(i) for i in range(12)]
    data["sites"][0]["initial_states"]["hdd_id"] = values

    loaded = SUEWSConfig.from_dict(data)

    assert loaded.sites[0].initial_states.hdd_id.to_list() == values


def test_cli_validate_refuses_old_spelling(tmp_path):
    """``suews validate`` reaches the same strict loader."""
    path = _write(tmp_path / "current.yml", _with_old_physics_spelling(_sample()))

    result = CliRunner().invoke(
        cli, ["validate", "--dry-run", "--format", "json", str(path)]
    )

    assert result.exit_code != 0
    assert "model.physics.netradiationmethod" in result.output


def test_cli_run_refuses_old_spelling_before_running(tmp_path):
    """``suews run`` reaches the same strict loader and writes no output."""
    path = _write(tmp_path / "current.yml", _with_old_physics_spelling(_sample()))

    result = CliRunner().invoke(cli, ["run", str(path)])

    assert result.exit_code != 0
    assert "netradiationmethod" in result.output
    assert not list(tmp_path.rglob("*SUEWS*.txt"))


@pytest.mark.parametrize(
    ("release", "label"),
    [("2025.10.15", "0.1"), ("2026.6.5", "2026.5.dev3")],
)
def test_cli_convert_matches_in_memory_conversion(tmp_path, release, label):
    """``suews convert`` without ``-f`` reads the label as the loader does."""
    data = yaml.safe_load((RELEASE_DIR / f"{release}.yml").read_text(encoding="utf-8"))
    data["schema_version"] = label
    labelled = _write(tmp_path / "labelled.yml", data)
    out = tmp_path / "out.yml"

    result = CliRunner().invoke(cli, ["convert", "-i", str(labelled), "-o", str(out)])

    if label == "0.1":
        assert result.exit_code != 0
        assert "several releases fit" in result.output
        assert "-f <release tag>" in result.output
        assert not out.exists()
        return

    assert result.exit_code == 0, result.output
    written = yaml.safe_load(out.read_text(encoding="utf-8"))
    assert written["schema_version"] == CURRENT_SCHEMA_VERSION
    assert _dump(SUEWSConfig.from_yaml(str(out))) == _dump(
        SUEWSConfig.from_yaml(str(labelled))
    )


# Placements of an older spelling that the 2026.6.dev24 loader did not
# repair either (it read them as something else or refused them), as
# (parent key, older spelling): checked against master on 8 Dec 2026.
_NOT_LOADER_REPAIRS = {
    ("properties", "stebbs_method"),
    ("properties", "stebbsmethod"),
}


def _older_spellings_by_name() -> dict[str, list[str]]:
    """Every older spelling from the historical rename tables, keyed by today's name.

    Read from the committed ``harvest.json`` fixture rather than from the
    converter's own map of which class applies which table, so a table the
    converter leaves out still shows up as a failed load.
    """
    import json

    harvest_path = Path(__file__).parents[1] / "fixtures" / "field_names" / "harvest.json"
    harvest = json.loads(harvest_path.read_text(encoding="utf-8"))
    by_new: dict[str, set[str]] = {}
    for table, old, new, *_ in harvest["table_pairs"]:
        if not table.startswith("field_renames:") or "RENAME" not in table:
            continue
        if isinstance(old, str) and isinstance(new, str) and old != new:
            by_new.setdefault(new, set()).add(old)
    return {new: sorted(olds) for new, olds in by_new.items()}


def _with_loader_era_spellings(doc: dict, pick: int = 0) -> tuple[dict, list[str]]:
    """Put an older spelling in place of every name that has one, at every node."""
    by_new = _older_spellings_by_name()
    doc = copy.deepcopy(doc)
    # These two sat under ``stebbs`` until 2026.6.dev32 (#2932).
    props = doc["sites"][0]["properties"]
    for name in SITE_AIR_TEMPERATURE_FIELDS:
        props["stebbs"][name] = props.pop(name)
    done: list[str] = []

    def walk(node, parent, path):
        if isinstance(node, list):
            for index, item in enumerate(node):
                walk(item, parent, f"{path}[{index}]")
            return
        if not isinstance(node, dict):
            return
        for key in list(node):
            walk(node[key], key, f"{path}.{key}")
        for key in list(node):
            olds = [
                old
                for old in by_new.get(key, ())
                if old not in node and (parent, old) not in _NOT_LOADER_REPAIRS
            ]
            if olds:
                old = olds[pick if pick < len(olds) else -1]
                node[old] = node.pop(key)
                done.append(f"{path}.{key}<-{old}")

    walk(doc, None, "")
    return doc, done


def test_dev24_file_with_old_spellings_loads_as_current_sample():
    """A dev24-labelled file using the spellings that loader repaired loads unchanged."""
    current = _sample()
    expected = _dump(SUEWSConfig.from_dict(current))
    for pick in (0, -1):
        old, renamed = _with_loader_era_spellings(current, pick)
        old["schema_version"] = "2026.6.dev24"

        # > 300 before the 21 AnOHM land-cover fields were retired (gh#2907),
        # > 280, then > 270 before the fields that no calculation used (gh#3556).
        assert len(renamed) > 260
        assert any("vertical_layers.roofs[0].soil_store_capacity<-" in r for r in renamed)
        assert _dump(SUEWSConfig.from_dict(old)) == expected, pick


def test_dev24_file_with_old_spellings_refused_when_labelled_current():
    """The same spellings in a current-labelled file are refused, not repaired."""
    old, _ = _with_loader_era_spellings(_sample())

    with pytest.raises(ValueError, match="extra_forbidden"):
        SUEWSConfig.from_dict(old)


def test_cli_validate_converts_older_label_with_warning(tmp_path):
    """``suews validate`` checks a dev24-labelled file after the same conversion."""
    old, _ = _with_loader_era_spellings(_sample())
    old["schema_version"] = "2026.6.dev24"
    path = _write(tmp_path / "dev24.yml", old)

    result = CliRunner().invoke(
        cli, ["validate", "--dry-run", "--format", "json", str(path)]
    )

    assert result.exit_code == 0, result.output
    # The dry run gives the engine's notice (gh#2680).
    assert '"rule_id": "schema_version"' not in result.output
    assert '"rule_id": "schema_converted"' in result.output
    assert "converted in memory" in result.output


@pytest.mark.parametrize(
    ("label", "reason"),
    [("2099.1", "newer SUEWS"), ("1.0", "no SUEWS release")],
)
def test_unreadable_label_refused(tmp_path, label, reason):
    """A label with no conversion route is refused on load and by validate."""
    data = _sample()
    data["schema_version"] = label
    path = _write(tmp_path / "unreadable.yml", data)

    with pytest.raises(ValueError, match=reason):
        SUEWSConfig.from_yaml(str(path))

    result = CliRunner().invoke(
        cli, ["validate", "--dry-run", "--format", "json", str(path)]
    )
    assert result.exit_code != 0
    # The dry run gives the engine's refusal at the entry (gh#2680).
    assert '"rule_id": "schema_version"' in result.output
    assert reason in result.output


def test_to_yaml_writes_current_label(tmp_path):
    """A model built from a current dict saves with the current label."""
    config = SUEWSConfig.model_validate(_sample())
    saved = tmp_path / "saved.yml"

    config.to_yaml(str(saved))

    assert (
        yaml.safe_load(saved.read_text(encoding="utf-8"))["schema_version"]
        == CURRENT_SCHEMA_VERSION
    )


def test_converter_advice_reaches_the_notice(caplog):
    """Converter messages that need attention are shown with the load notice."""
    data = _sample()
    data["schema_version"] = "2026.6.dev20"
    data["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] += 2e-4

    with caplog.at_level(logging.WARNING, logger="SuPy"):
        # The off-sum fractions may be refused later; the notice comes first.
        with contextlib.suppress(ValueError):
            SUEWSConfig.from_dict(data)

    notices = [
        r.getMessage()
        for r in caplog.records
        if "converted in memory" in r.getMessage()
    ]
    assert len(notices) == 1
    assert "Surface fractions sum to 1.0002" in notices[0]
    assert "renamed" not in notices[0]


def test_malformed_sites_in_older_file_refused_plainly(tmp_path):
    """``sites: [null]`` in an older-labelled file gives a ValueError, not a crash."""
    data = _sample()
    data["schema_version"] = "2026.6.dev24"
    data["sites"] = [None]
    path = _write(tmp_path / "bad.yml", data)

    with pytest.raises(ValueError, match="sites must be a list of mappings"):
        SUEWSConfig.from_yaml(str(path))


def test_refusal_names_the_label_the_file_had(tmp_path):
    """A field retired before the current schema is refused naming the file's label."""
    data = _sample()
    data["schema_version"] = "2026.6.dev24"
    data["model"]["physics"]["zz_retired_switch"] = {"value": 1}
    path = _write(tmp_path / "dev24.yml", data)

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_yaml(str(path))

    message = str(excinfo.value)
    assert "zz_retired_switch" in message
    assert "2026.6.dev24" in message


def test_converter_rename_tables_name_live_model_classes():
    """Each class the dev24 -> dev25 step names is still a configuration class."""
    from supy.util.converter.yaml_upgrade import (
        _loader_rename_tables,
        _model_classes_in,
    )

    seen: set[str] = set()
    pending = [SUEWSConfig]
    while pending:
        cls = pending.pop()
        for base in cls.__mro__:
            seen.add(base.__name__)
        for info in getattr(cls, "model_fields", {}).values():
            for child in _model_classes_in(info.annotation):
                if child.__name__ not in seen:
                    pending.append(child)

    assert set(_loader_rename_tables()) <= seen


def test_model_validate_reads_a_mapping_as_current():
    """``model_validate`` strictly validates a mapping labelled current."""
    data = _sample()
    data["schema_version"] = CURRENT_SCHEMA_VERSION

    config = SUEWSConfig.model_validate(data)

    assert config.schema_version == CURRENT_SCHEMA_VERSION
    with pytest.raises(Exception, match="netradiationmethod"):
        SUEWSConfig.model_validate(_with_old_physics_spelling(data))


def test_model_validate_refuses_current_sample_stamped_2026_5():
    """The current sample contains physics fields absent from the June release."""
    data = _sample()
    assert "kdown_split_method" in data["model"]["physics"]
    data["schema_version"] = "2026.5"
    with pytest.raises(ValueError, match=r"no release fits.*2026\.6\.5"):
        SUEWSConfig.model_validate(data)


def test_dev24_forcing_file_beside_forcing_block_is_rejected():
    """Entry clashes are rejected before conversion can discard either spelling."""
    data = _sample()
    data["schema_version"] = "2026.6.dev24"
    data["model"]["control"]["forcing_file"] = {"value": "other.txt"}

    with pytest.raises(ValueError, match=r"forcing\.file.*forcing_file.*same field"):
        SUEWSConfig.from_dict(data)


def test_unknown_key_in_converted_file_is_not_sent_to_convert(tmp_path):
    """After an in-memory conversion an unknown key is named; convert is not suggested."""
    data = _sample()
    data["schema_version"] = "2026.6.dev24"
    data["sites"][0]["properties"]["lat"] = {
        "value": 51.5,
        "ref": {"desc": "x", "source": "me"},
    }
    path = _write(tmp_path / "dev24_unknown.yml", data)

    with pytest.raises(ValueError) as excinfo:
        SUEWSConfig.from_yaml(str(path))

    message = str(excinfo.value)
    assert "ref.source" in message
    assert "labelled 2026.6.dev24" in message
    assert "converting the file again keeps them" in message
    assert "Try: suews-convert" not in message


@pytest.mark.parametrize("route", ["upgrade_yaml", "convert", "migrate"])
@pytest.mark.parametrize(
    ("written", "from_ver", "named"),
    [
        ({"schema_version": "2026.6.dev30"}, None, "labelled 2026.6.dev30 and"),
        (
            {"schema_version": "2026.6.dev30"},
            CURRENT_SCHEMA_VERSION,
            "labelled 2026.6.dev30 and",
        ),
        ({}, "2026.6.dev30", "labelled (none; read as 2026.6.dev30) and"),
        (
            {},
            CURRENT_SCHEMA_VERSION,
            f"labelled (none; read as {CURRENT_SCHEMA_VERSION}) and",
        ),
        ({"config_version": "v1.0"}, None, "labelled (none) and"),
        (
            {"schema_version": CURRENT_SCHEMA_VERSION},
            "2026.6.dev30",
            "already declares the current schema version",
        ),
    ],
    ids=["old", "old-as-current", "none", "none-as-current", "legacy-key", "current"],
)
def test_migration_refusal_names_the_label_on_disk(
    tmp_path, route, written, from_ver, named
):
    """A migrated file that fails is described by its own label (gh#3057)."""
    data = _sample()
    data.pop("schema_version")
    data.update(written)
    data["sites"][0]["properties"][PROBE_KEY] = 1
    source = _write(tmp_path / "old.yml", data)
    target = tmp_path / "out" / "new.yml"
    target.parent.mkdir()

    if route == "upgrade_yaml":
        with pytest.raises(ValueError) as excinfo:
            upgrade_yaml(source, target, from_ver=from_ver)
        message = str(excinfo.value)
    else:
        if route == "convert":
            args = ["convert", "-i", str(source), "-o", str(target)]
            args += ["-f", from_ver] if from_ver else []
        else:
            args = ["schema", "migrate", "--output-dir", str(target.parent), str(source)]
            args += ["--from", from_ver] if from_ver else []
        result = CliRunner().invoke(cli, args)
        assert result.exit_code != 0
        message = result.output

    assert PROBE_KEY in message
    assert named in message
    if written.get("schema_version") != CURRENT_SCHEMA_VERSION:
        assert "already declares the current schema version" not in message
    assert list(target.parent.iterdir()) == []


@pytest.mark.parametrize("state", ["qn_surfs", "ustar"])
def test_migration_refusal_does_not_suggest_the_conversion_it_is(tmp_path, state):
    """A saved state an older file supplies is refused without "convert it first"."""
    data = _sample()
    data["schema_version"] = "2026.6.dev30"
    value = [5.0] * 7 if state == "qn_surfs" else 5.0
    data["sites"][0]["initial_states"][state] = value
    source = _write(tmp_path / "old.yml", data)

    with pytest.raises(ValueError, match=state) as excinfo:
        upgrade_yaml(source, tmp_path / "new.yml")

    assert "onvert the file" not in str(excinfo.value)


@pytest.mark.parametrize("label", ["2099.1", True, False, [], {}])
@pytest.mark.parametrize("route", ["model_validate", "constructor", "from_dict", "from_yaml"])
def test_explicit_bad_label_refused_on_every_loader(tmp_path, label, route):
    data = {"schema_version": label}
    reason = "newer SUEWS" if isinstance(label, str) else "schema_version must be"
    with pytest.raises(ValueError, match=reason):
        if route == "constructor":
            SUEWSConfig(**data)
        elif route == "from_yaml":
            SUEWSConfig.from_yaml(str(_write(tmp_path / "bad.yml", data)))
        else:
            getattr(SUEWSConfig, route)(data)
