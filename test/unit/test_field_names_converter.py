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
    assert {path.stem for path in _RELEASES.glob("*.yml")} == set(_TAGS)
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
        key_types = {(type(key), key) for key in pinned} ^ {
            (type(key), key) for key in fresh
        }
        if key_types:
            return [f"{where or '<root>'}: keys differ: {sorted(map(repr, key_types))}"]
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
    assert _differences({1: "x"}, {True: "x"})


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


def _renamed_in(block_of, renames):
    """Return a transform renaming keys of the mappings *block_of* selects."""

    def apply(cfg):
        for block in block_of(cfg):
            renamed = {renames.get(key, key): value for key, value in block.items()}
            block.clear()
            block.update(renamed)
        return cfg

    return apply


# Variants whose upgrade deliberately differs from the old converter's: name ->
# (why, transform from the old output to the new one). Every other variant
# must upgrade to the same data as before.
_CHANGED_VARIANTS = {
    "pascal_controls_2026.6.dev3": (
        "the old converter rewrote PascalCase STEBBS controls only on its 2026.5 "
        "path; the ledger dates the rename at 2026.6.dev4, so any earlier file is "
        "rewritten",
        _renamed_in(
            lambda cfg: [site["properties"]["stebbs"] for site in cfg["sites"]],
            _PASCAL_TO_SNAKE,
        ),
    ),
    "fused_physics_2026.5": (
        "the old converter's suffix step skipped the Category 1 hop for a "
        "2026.5 file; reading the whole 2026.4 -> 2026.5 window, the fused "
        "spelling is carried to its current name",
        _renamed_in(
            lambda cfg: [cfg["model"]["physics"]],
            {"netradiationmethod": "net_radiation"},
        ),
    ),
}


@pytest.mark.parametrize("name", sorted(_MANIFEST["variants"]))
def test_a_variant_upgrades_as_before_or_as_stated(name, tmp_path):
    """Hand-made inputs no release sample covers, pinned with the old converter.

    Each upgrades to the old converter's data, or, for a variant named in
    ``_CHANGED_VARIANTS``, to that data with exactly the stated change.
    """
    pinned = _load(_VARIANTS / f"{name}.yml")
    fresh = _load(_upgrade_variant(name, tmp_path))
    if name in _CHANGED_VARIANTS:
        _, change = _CHANGED_VARIANTS[name]
        assert _differences(pinned, fresh), f"{name}: the stated change is gone"
        pinned = change(pinned)
    assert _differences(pinned, fresh) == []


def test_the_old_converter_kept_the_values_the_variants_probe():
    """The pinned variants hold the old behaviour they are there to pin."""
    daylight = _load(_VARIANTS / "daylight_spellings_2026.6.5.yml")
    assert {
        site["properties"]["stebbs"]["daylight_control"]["value"]
        for site in daylight["sites"]
    } == {0}
    snow = _load(_VARIANTS / "snow_tau_spellings_2026.4.3.yml")
    assert {
        site["properties"]["snow"]["tau_cold_snow"]["value"] for site in snow["sites"]
    } == {0.02}
    pascal = _load(_VARIANTS / "pascal_controls_2026.6.5.yml")
    assert all(
        set(_PASCAL_TO_SNAKE.values()) <= set(site["properties"]["stebbs"])
        for site in pascal["sites"]
    )


def test_the_full_variants_load(tmp_path):
    """A variant built from a release sample still loads once upgraded."""
    for name in ("pascal_controls_2026.6.5", "daylight_spellings_2026.6.5"):
        SUEWSConfig.from_yaml(_upgrade_variant(name, tmp_path))


# Renames the converter applies in handler code rather than by reading the
# ledger, because the field moves to a new parent in the same step.
_APPLIED_BY_HANDLER_CODE = {
    ("OutputControl", "path", "dir"): (
        "output_file.path becomes output.dir in "
        "_apply_output_subobject_restructure, which moves the whole block"
    ),
}
# Hops renames_between leaves out because a later hop reverts them.
_ROUND_TRIPS = {
    ("StebbsProperties", "daylight_control", "control_daylight"): (
        "2026.5.dev11 renamed it and 2026.5.dev12 renamed it back"
    ),
}


def test_every_ledger_rename_is_read_by_the_converter(monkeypatch, tmp_path):
    """Upgrading the oldest release applies every unguarded rename the ledger holds.

    The converter's handlers ask :func:`field_names.renames_between` and, for
    Category 1, :func:`field_names.first_renames` for the renames of each
    model class they own. Spying on what those calls return while the oldest
    release sample (which passes through every handler) is upgraded gives
    the renames the converter was handed; every unguarded rename the ledger
    records for a class the configuration can hold must be among them, or be
    named in ``_APPLIED_BY_HANDLER_CODE`` or ``_ROUND_TRIPS``. Every owner of
    a rename must also be a class the configuration holds, or a base of one.
    """
    handed: set[tuple[str, str, str]] = set()

    def spy(view):
        def read(owner, *args):
            pairs = view(owner, *args)
            handed.update((owner, old, new) for old, new in pairs)
            return pairs

        return read

    for name in ("renames_between", "first_renames"):
        monkeypatch.setattr(field_names, name, spy(getattr(field_names, name)))
    upgrade_yaml(_RELEASES / f"{_TAGS[0]}.yml", tmp_path / "out.yml", from_ver=_TAGS[0])

    first = next(iter(SCHEMA_VERSIONS))
    classes = {cls for _, cls in field_names.containers()}
    covered = set().union(*(field_names._scope(cls) for cls in classes))
    renames = [
        event
        for event in field_names.step(first, CURRENT_SCHEMA_VERSION)
        if event.kind == "rename" and event.guard is None
    ]
    assert {event.owner for event in renames} <= covered
    unread = set()
    for cls in classes:
        for event in field_names.step(first, CURRENT_SCHEMA_VERSION, cls):
            if event.kind != "rename" or event.guard is not None:
                continue
            key = (cls, event.old, event.new)
            if key in handed or key in _APPLIED_BY_HANDLER_CODE:
                continue
            if (event.owner, event.old, event.new) in _ROUND_TRIPS:
                continue
            unread.add((cls, event.old, event.new, event.at))
    assert unread == set()
