"""The library entry reads only the current schema, strictly (gh#2690).

Every test goes through an outermost public route: ``SUEWSConfig.from_yaml``,
``SUEWSConfig.from_dict`` or the ``suews validate`` command. Older documents
reach the current schema through the converter alone: a file labelled with
an older ``schema_version`` is converted in memory at ``from_yaml`` with a
notice, an unlabelled file is read as current, and a dict is read as current.
"""

from __future__ import annotations

import copy
from importlib.resources import as_file, files
import logging
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.suews_cli import cli
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION
from supy.data_model.core.config import SUEWSConfig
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


def _sample() -> dict:
    return yaml.safe_load(SAMPLE_RESOURCE.read_text(encoding="utf-8"))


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


@pytest.mark.medium
def test_unknown_key_refused_at_every_mapping_node():
    """An unknown key is refused at every mapping node of the sample.

    One node at a time: a block refused with a plain error (a readable physics
    form, a profile) hides what is wrong below it, so injecting at every node
    at once would not show that each node refuses on its own.
    """
    sample = _sample()
    paths = list(_mapping_paths(sample))
    accepted = []
    for path in paths:
        data = copy.deepcopy(sample)
        _node(data, path)[PROBE_KEY] = 1
        try:
            SUEWSConfig.from_dict(data)
        except ValueError as exc:
            assert PROBE_KEY in str(exc), (path, str(exc)[:300])
        else:
            accepted.append(path)

    assert len(paths) > 1000
    assert not accepted, (
        f"{len(accepted)} of {len(paths)} nodes accepted: {accepted[:10]}"
    )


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


def test_unlabelled_release_sample_refused_until_converted(tmp_path):
    """An unlabelled 2026.4.3 sample is read as current; converting it loads it."""
    release = RELEASE_DIR / "2026.4.3.yml"
    assert "schema_version" not in yaml.safe_load(release.read_text(encoding="utf-8"))

    with pytest.raises(ValueError, match=r"suews-convert .* -f <release-tag>"):
        SUEWSConfig.from_yaml(str(release))

    converted = tmp_path / "converted.yml"
    upgrade_yaml(release, converted, from_ver="2026.4.3")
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


def test_dict_with_older_label_is_read_as_current():
    """``from_dict`` converts nothing, whatever the label says."""
    data = yaml.safe_load((RELEASE_DIR / "2026.6.5.yml").read_text(encoding="utf-8"))
    assert data["schema_version"] == "2026.5"

    with pytest.raises(ValueError):
        SUEWSConfig.from_dict(data)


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
