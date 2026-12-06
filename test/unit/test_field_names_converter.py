"""The YAML converter as the field-name ledger's first reader (#2690).

The converter's upgrade step takes its field renames from the ledger
(``supy.data_model.core.field_names``) instead of rename tables of its own.
The oracle is differential: every released sample configuration, taken from
its release tag's tree, is upgraded by the converter in this checkout, and the
result must hold the same data as what the converter it replaced produced
(``test/fixtures/release_configs/upgraded``, written by
``scripts/data_model/upgrade_release_fixtures.py`` before the switch), and the
loader must accept it.

"The same data" is exact except for one thing: the order of keys inside a
mapping. The old helpers renamed by popping a key and appending the new
spelling, table by table, so the order of keys in an upgraded mapping recorded
the order of the old tables' rows. The ledger applies its hops in its own row
order, so renamed keys can land in a different position. Key order in a YAML
mapping carries no meaning for the loader, so it is the only thing normalised
here; key sets, nesting, list order, scalar values and scalar types are all
compared exactly.
"""

import hashlib
import json
from pathlib import Path

import pytest
import yaml

from supy.data_model.configuration.version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
)
from supy.data_model.core import field_names
from supy.data_model.core.config import SUEWSConfig
from supy.util.converter.yaml_upgrade import upgrade_yaml

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE")]

_RELEASES = Path(__file__).parents[1] / "fixtures" / "release_configs"
_UPGRADED = _RELEASES / "upgraded"
_MANIFEST = json.loads((_UPGRADED / "manifest.json").read_text(encoding="utf-8"))
_TAGS = tuple(_MANIFEST["releases"])


def test_every_release_tag_with_a_sample_is_pinned():
    """The manifest covers the five formal releases that ship a YAML sample."""
    assert _TAGS == ("2025.10.15", "2025.11.20", "2026.1.28", "2026.4.3", "2026.6.5")
    assert {path.stem for path in _UPGRADED.glob("*.yml")} == set(_TAGS)
    assert {path.stem for path in _VARIANTS.glob("*.yml")} == {
        *_MANIFEST["variants"],
        *(f"{name}.input" for name in _MANIFEST["variants"]),
    }


@pytest.mark.parametrize("tag", _TAGS)
def test_the_release_fixture_is_the_tag_tree_sample(tag):
    """Each input is the sample from the release tag's tree, by its hash."""
    released = (_RELEASES / f"{tag}.yml").read_bytes()
    expected = _MANIFEST["releases"][tag]["sample_sha256"]
    assert hashlib.sha256(released).hexdigest() == expected


def _differences(pinned: object, fresh: object, where: str = "") -> list[str]:
    """List where *fresh* differs from *pinned*, ignoring only mapping key order."""
    if type(pinned) is not type(fresh):
        return [
            f"{where or '<root>'}: {type(pinned).__name__} != {type(fresh).__name__}"
        ]
    if isinstance(pinned, dict):
        found = [
            f"{where}/{key}: only in the pinned output"
            for key in pinned
            if key not in fresh
        ] + [
            f"{where}/{key}: only in the new output"
            for key in fresh
            if key not in pinned
        ]
        for key in pinned:
            if key in fresh:
                found += _differences(pinned[key], fresh[key], f"{where}/{key}")
        return found
    if isinstance(pinned, list):
        if len(pinned) != len(fresh):
            return [f"{where}: {len(pinned)} items != {len(fresh)} items"]
        found = []
        for index, (old, new) in enumerate(zip(pinned, fresh)):
            found += _differences(old, new, f"{where}[{index}]")
        return found
    return [] if pinned == fresh else [f"{where}: {pinned!r} != {fresh!r}"]


def _load(path: Path) -> object:
    return yaml.safe_load(path.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def upgraded(tmp_path_factory):
    """Each release sample upgraded by the converter in this checkout."""
    out_dir = tmp_path_factory.mktemp("upgraded")
    for tag in _TAGS:
        upgrade_yaml(_RELEASES / f"{tag}.yml", out_dir / f"{tag}.yml", from_ver=tag)
    return out_dir


@pytest.mark.parametrize("tag", _TAGS)
def test_the_converter_reproduces_the_pinned_upgrade(tag, upgraded):
    """Upgrading the release sample gives the pinned data (key order aside)."""
    pinned = _load(_UPGRADED / f"{tag}.yml")
    fresh = _load(upgraded / f"{tag}.yml")
    assert _differences(pinned, fresh) == []


def test_the_comparison_sees_a_renamed_or_retyped_value():
    """The comparison is blind to key order and to nothing else."""
    pinned = {"a": {"value": 1}, "b": [{"c": 1.0}]}
    assert _differences(pinned, {"b": [{"c": 1.0}], "a": {"value": 1}}) == []
    assert _differences(pinned, {"a": {"value": 1.0}, "b": [{"c": 1.0}]})
    assert _differences(pinned, {"a": {"value": True}, "b": [{"c": 1.0}]})
    assert _differences(pinned, {"a": {"valu": 1}, "b": [{"c": 1.0}]})
    assert _differences(pinned, {"a": {"value": 1}, "b": [{"c": 1.0}, {}]})


@pytest.mark.parametrize("tag", _TAGS)
def test_the_loader_accepts_the_pinned_upgrade(tag):
    """The pinned upgrade of every release loads under the current schema."""
    SUEWSConfig.from_yaml(_UPGRADED / f"{tag}.yml")


@pytest.mark.parametrize("tag", _TAGS)
def test_the_loader_accepts_the_new_upgrade(tag, upgraded):
    """What the converter in this checkout writes loads under the current schema."""
    SUEWSConfig.from_yaml(upgraded / f"{tag}.yml")


_VARIANTS = _UPGRADED / "variants"
_PASCAL_TO_SNAKE = {
    "InternalShading": "internal_shading",
    "ReductionFactorShading": "reduction_factor_shading",
    "TemperatureThresholdShading": "temperature_threshold_shading",
    "RadiationThresholdShading": "radiation_threshold_shading",
    "DestinationWasteHeat": "destination_waste_heat",
    "FractionConvectiveHeating": "fraction_convective_heating",
}


def _upgrade_variant(name: str, tmp_path: Path) -> Path:
    out = tmp_path / f"{name}.yml"
    upgrade_yaml(
        _VARIANTS / f"{name}.input.yml",
        out,
        from_ver=_MANIFEST["variants"][name]["from_ver"],
    )
    return out


def test_pascal_controls_in_a_released_file_upgrade_as_before(tmp_path):
    """A 2026.6.5 file with the STEBBS controls in PascalCase upgrades as before.

    No release sample holds these spellings, so the release oracle cannot see
    them; the old converter rewrote them to snake_case, and so must this one.
    """
    name = "pascal_controls_2026.6.5"
    fresh = _upgrade_variant(name, tmp_path)
    assert _differences(_load(_VARIANTS / f"{name}.yml"), _load(fresh)) == []
    stebbs = [site["properties"]["stebbs"] for site in _load(fresh)["sites"]]
    assert all(set(_PASCAL_TO_SNAKE.values()) <= set(block) for block in stebbs)
    SUEWSConfig.from_yaml(fresh)


def test_pascal_controls_in_a_dev3_file_are_now_renamed(tmp_path):
    """The one deliberate change: a file labelled before 2026.6.dev4 is rewritten too.

    The old converter rewrote the PascalCase spellings only on its 2026.5
    path, so a 2026.6.dev1 to dev3 file kept them. The ledger dates the
    rename at 2026.6.dev4, when the fields arrived, so upgrading any earlier
    file past it rewrites them. The pinned old output and the new output
    differ by exactly those six keys.
    """
    name = "pascal_controls_2026.6.dev3"
    pinned = _load(_VARIANTS / f"{name}.yml")
    fresh = _load(_upgrade_variant(name, tmp_path))
    old_block = pinned["sites"][0]["properties"]["stebbs"]
    assert set(_PASCAL_TO_SNAKE) <= set(old_block)
    expected = {
        _PASCAL_TO_SNAKE.get(key, key): value for key, value in old_block.items()
    }
    pinned["sites"][0]["properties"]["stebbs"] = expected
    assert _differences(pinned, fresh) == []


# Renames the converter applies in handler code rather than by reading the
# ledger, because the field moves to a new parent in the same step.
_APPLIED_BY_HANDLER_CODE = {
    ("OutputControl", "path", "dir"): (
        "output_file.path becomes output.dir in "
        "_apply_output_subobject_restructure, which moves the whole block"
    ),
}


def test_every_ledger_rename_is_read_by_the_converter(monkeypatch, tmp_path):
    """Upgrading the oldest release asks the ledger for every unguarded rename.

    The converter's handlers ask :func:`field_names.renames_between` (and, for
    Category 1, :func:`field_names.first_renames`) for each model class they
    own and each window of versions they cover. Spying on those calls while
    the oldest release sample (which passes through every handler) is
    upgraded gives the windows the converter reads; every unguarded rename
    the ledger records for a class the configuration can hold must fall in a
    window read for that class, or be named in ``_APPLIED_BY_HANDLER_CODE``.
    """
    windows: set[tuple[str, str, str]] = set()

    def spy(view):
        def read(owner, v_from, v_to):
            windows.add((owner, v_from, v_to))
            return view(owner, v_from, v_to)

        return read

    for name in ("renames_between", "first_renames"):
        monkeypatch.setattr(field_names, name, spy(getattr(field_names, name)))
    upgrade_yaml(_RELEASES / f"{_TAGS[0]}.yml", tmp_path / "out.yml", from_ver=_TAGS[0])

    first = next(iter(SCHEMA_VERSIONS))
    read = {
        (event.owner, event.old, event.new, event.at, cls)
        for cls, v_from, v_to in windows
        for event in field_names.step(v_from, v_to, cls)
    }
    unread = set()
    for cls in {cls for _, cls in field_names.containers()}:
        for event in field_names.step(first, CURRENT_SCHEMA_VERSION, cls):
            if event.kind != "rename" or event.guard is not None:
                continue
            if (event.owner, event.old, event.new, event.at, cls) in read:
                continue
            if (cls, event.old, event.new) in _APPLIED_BY_HANDLER_CODE:
                continue
            unread.add((cls, event.old, event.new, event.at))
    assert unread == set()
