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
the order of the old tables' rows. The ledger's rename keeps a renamed key in
its place, so renamed keys can land in a different position. Key order in a YAML
mapping carries no meaning for the loader, so it is the only thing normalised
here; key sets, nesting, list order, scalar values and scalar types are all
compared exactly.
"""

import ast
from copy import deepcopy
from functools import partial
import hashlib
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.schema_cli import cli as schema_cli
from supy.cmd.table_converter import convert_table_cmd
from supy.data_model.configuration.migration import SchemaMigrator
from supy.data_model.configuration.version import (
    CURRENT_SCHEMA_VERSION,
    SCHEMA_VERSIONS,
)
from supy.data_model.core import field_names
from supy.data_model.core.config import SUEWSConfig
from supy.util.converter import yaml_upgrade
from supy.util.converter.yaml_upgrade import SpellingClashError, upgrade_yaml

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
        "2026.5 file; a file labelled X takes every later rename and, for a "
        "release label that a development cycle collapsed into, the renames "
        "dated at it, so the fused spelling is carried to its current name",
        _renamed_in(
            lambda cfg: [cfg["model"]["physics"]],
            {"netradiationmethod": "net_radiation"},
        ),
    ),
    "fused_snow_2026.5": (
        "as for fused_physics_2026.5: the old converter's 2026.5 snow step "
        "left crwmax, which the loader then ignored",
        _renamed_in(
            lambda cfg: [site["properties"]["snow"] for site in cfg["sites"]],
            {"crwmax": "water_holding_capacity_max"},
        ),
    ),
}

# Variants the converter now refuses (Ting Sun, 6 Dec 2026: a document holds
# one spelling per field, and the error says which spelling is old): name ->
# (location, field, ((spelling, role, schema it was replaced at), ...)), the
# newer spelling first. The old converter kept one value silently for the
# daylight, tau and tank variants, and left both snow keys in place for the
# crwmax variant (pinned below).
_REFUSED_VARIANTS = {
    "daylight_spellings_2026.6.5": (
        "sites[0].properties.stebbs",
        "daylight_control",
        (("control_daylight", "newer", None), ("DaylightControl", "old", "2026.5")),
    ),
    "snow_tau_spellings_2026.4.3": (
        "sites[0].properties.snow",
        "tau_cold_snow",
        (("tau_cold_snow", "newer", None), ("tau_a", "old", "2026.5")),
    ),
    "tank_volume_spellings_2026.6.5": (
        "sites[0].properties.building_archetype",
        "volume_hot_water_tank",
        (
            ("water_tank_water_volume", "newer", None),
            ("WaterTankWaterVolume", "old", "2026.5"),
        ),
    ),
    "snow_crwmax_spellings_2026.5": (
        "sites[0].properties.snow",
        "water_holding_capacity_max",
        (("water_holding_capacity_max", "newer", None), ("crwmax", "old", "2026.5")),
    ),
}


@pytest.mark.parametrize("name", sorted(_MANIFEST["variants"]))
def test_a_variant_upgrades_as_before_or_as_stated(name, tmp_path):
    """Hand-made inputs no release sample covers, pinned with the old converter.

    Each upgrades to the old converter's data, or, for a variant named in
    ``_CHANGED_VARIANTS``, to that data with exactly the stated change.
    """
    if name in _REFUSED_VARIANTS:
        pytest.skip("refused instead: test_a_variant_with_two_spellings_is_refused")
    pinned = _load(_VARIANTS / f"{name}.yml")
    fresh = _load(_upgrade_variant(name, tmp_path))
    if name in _CHANGED_VARIANTS:
        _, change = _CHANGED_VARIANTS[name]
        assert _differences(pinned, fresh), f"{name}: the stated change is gone"
        pinned = change(pinned)
    assert _differences(pinned, fresh) == []


@pytest.mark.parametrize("name", sorted(_REFUSED_VARIANTS))
def test_a_variant_with_two_spellings_is_refused(name, tmp_path):
    """Two spellings of one field stop the upgrade, saying which one is old.

    The clash is checked as data: where it is, which field, and each
    spelling's role in the ledger with the schema an old spelling was
    replaced at.
    """
    with pytest.raises(SpellingClashError) as caught:
        _upgrade_variant(name, tmp_path)
    location, field, spellings = _REFUSED_VARIANTS[name]
    assert caught.value.location == location
    assert [
        (
            clash.field,
            tuple((s.spelling, s.role, s.changed_at) for s in clash.spellings),
        )
        for clash in caught.value.clashes
    ] == [(field, spellings)]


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
    tank = _load(_VARIANTS / "tank_volume_spellings_2026.6.5.yml")
    assert {
        site["properties"]["building_archetype"]["volume_hot_water_tank"]["value"]
        for site in tank["sites"]
    } == {10}
    assert all(
        "crwmax" in site["properties"]["snow"]
        for site in _load(_VARIANTS / "fused_snow_2026.5.yml")["sites"]
    )
    both = _load(_VARIANTS / "snow_crwmax_spellings_2026.5.yml")
    assert [
        (snow["crwmax"]["value"], snow["water_holding_capacity_max"]["value"])
        for snow in (site["properties"]["snow"] for site in both["sites"])
    ] == [(0.2, 0.25)] * len(both["sites"])
    pascal = _load(_VARIANTS / "pascal_controls_2026.6.5.yml")
    assert all(
        set(_PASCAL_TO_SNAKE.values()) <= set(site["properties"]["stebbs"])
        for site in pascal["sites"]
    )


def _clash_data(error):
    return [
        (clash.field, [(s.spelling, s.role, s.changed_at) for s in clash.spellings])
        for clash in error.clashes
    ]


def _write(tmp_path, cfg):
    source = tmp_path / "input.yml"
    source.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
    return source


def test_a_later_retired_field_spelt_twice_is_refused(tmp_path):
    """Two spellings of a field retired later are refused, not dropped.

    ``building_type`` is renamed from ``BuildingType`` and retired in the same
    collapsed 2026.5 window; the rename meets the newer key before the
    retirement drops anything.
    """
    source = _write(
        tmp_path,
        {
            "schema_version": "2026.5",
            "sites": [
                {
                    "properties": {
                        "building_archetype": {
                            "BuildingType": {"value": "A"},
                            "building_type": {"value": "B"},
                        }
                    }
                }
            ],
        },
    )
    with pytest.raises(SpellingClashError) as caught:
        upgrade_yaml(source, tmp_path / "out.yml")
    assert caught.value.location == "sites[0].properties.building_archetype"
    assert _clash_data(caught.value) == [
        (
            "building_type",
            [("building_type", "newer", None), ("BuildingType", "old", "2026.5")],
        )
    ]


def test_a_retired_field_spelt_twice_in_a_current_file_is_refused(tmp_path):
    """The drop of a retired field refuses two spellings too, at any label.

    A file labelled with the current schema takes no renames, but its retired
    keys are still dropped; both spellings of ``building_type`` would go.
    """
    source = _write(
        tmp_path,
        {
            "schema_version": CURRENT_SCHEMA_VERSION,
            "sites": [
                {
                    "properties": {
                        "building_archetype": {
                            "BuildingType": {"value": "A"},
                            "building_type": {"value": "B"},
                        }
                    }
                }
            ],
        },
    )
    with pytest.raises(SpellingClashError) as caught:
        upgrade_yaml(source, tmp_path / "out.yml")
    assert caught.value.location == "sites[0].properties.building_archetype"
    assert _clash_data(caught.value) == [
        (
            "building_type",
            [("building_type", "newer", None), ("BuildingType", "old", "2026.5")],
        )
    ]
    assert not (tmp_path / "out.yml").exists()


def test_three_spellings_of_one_field_are_named_in_one_clash(tmp_path):
    """A field written three ways is reported once, with one newest spelling."""
    source = _write(
        tmp_path,
        {
            "schema_version": "2026.4",
            "sites": [
                {
                    "properties": {
                        "building_archetype": {
                            "WaterTankWaterVolume": {"value": 1.0},
                            "water_tank_water_volume": {"value": 2.0},
                            "hot_water_tank_volume": {"value": 3.0},
                        }
                    }
                }
            ],
        },
    )
    with pytest.raises(SpellingClashError) as caught:
        upgrade_yaml(source, tmp_path / "out.yml")
    (clash,) = caught.value.clashes
    roles = [(s.spelling, s.role) for s in clash.spellings]
    assert roles[0] == ("hot_water_tank_volume", "newer")
    assert sorted(roles[1:]) == [
        ("WaterTankWaterVolume", "old"),
        ("water_tank_water_volume", "old"),
    ]
    message = str(caught.value)
    assert "remove 'water_tank_water_volume' and 'WaterTankWaterVolume'" in message or (
        "remove 'WaterTankWaterVolume' and 'water_tank_water_volume'" in message
    )


def test_an_intermediate_target_names_only_the_documents_spellings():
    """Migrating 2026.1 -> 2026.4 names the two spellings the file holds.

    The error must not recommend a name from a later schema: it says which of
    the file's own spellings is old.
    """
    cfg = {
        "schema_version": "2026.1",
        "sites": [
            {
                "properties": {
                    "stebbs": {
                        "DeepSoilTemperature": {"value": 10.0},
                        "AnnualMeanAirTemperature": {"value": 11.0},
                    }
                }
            }
        ],
    }
    with pytest.raises(SpellingClashError) as caught:
        SchemaMigrator().migrate(cfg, from_version="2026.1", to_version="2026.4")
    assert caught.value.location == "sites[0].properties.stebbs"
    assert _clash_data(caught.value) == [
        (
            "temperature_air_annual_mean",
            [
                ("AnnualMeanAirTemperature", "newer", None),
                ("DeepSoilTemperature", "old", "2026.4"),
            ],
        )
    ]
    assert "temperature_air_annual_mean" not in str(caught.value)


def test_spellings_that_never_meet_in_one_hop_are_refused():
    """Two spellings far apart in the field's history are refused at entry.

    Migrating 2026.1 -> 2026.4 renames ``DeepSoilTemperature`` once and stops;
    ``temperature_air_annual_mean`` is a later name of the same field, so no
    hop of this migration would reach it.
    """
    cfg = {
        "schema_version": "2026.1",
        "sites": [
            {
                "properties": {
                    "stebbs": {
                        "DeepSoilTemperature": {"value": 10.0},
                        "temperature_air_annual_mean": {"value": 11.0},
                    }
                }
            }
        ],
    }
    with pytest.raises(SpellingClashError) as caught:
        SchemaMigrator().migrate(cfg, from_version="2026.1", to_version="2026.4")
    assert _clash_data(caught.value) == [
        (
            "temperature_air_annual_mean",
            [
                ("temperature_air_annual_mean", "newer", None),
                ("DeepSoilTemperature", "old", "2026.4"),
            ],
        )
    ]


def test_a_spelling_renamed_earlier_in_the_upgrade_is_reported_as_written(tmp_path):
    """Across several renames the error names the file's spelling, not a hop's."""
    source = _write(
        tmp_path,
        {
            "schema_version": "2026.1",
            "sites": [
                {
                    "properties": {
                        "stebbs": {
                            "DeepSoilTemperature": {"value": 10.0},
                            "temperature_air_annual_mean": {"value": 11.0},
                        }
                    }
                }
            ],
        },
    )
    with pytest.raises(SpellingClashError) as caught:
        upgrade_yaml(source, tmp_path / "out.yml")
    [(_, spellings)] = _clash_data(caught.value)
    assert [spelling for spelling, _, _ in spellings] == [
        "temperature_air_annual_mean",
        "DeepSoilTemperature",
    ]


def test_two_flat_stebbs_spellings_raise_the_structured_error(tmp_path):
    """``rcmethod`` beside ``rc_method`` gives the clash data, like any field."""
    source = _write(
        tmp_path,
        {
            "schema_version": "2026.4",
            "model": {"physics": {"rcmethod": {"value": 1}, "rc_method": {"value": 2}}},
        },
    )
    with pytest.raises(SpellingClashError) as caught:
        upgrade_yaml(source, tmp_path / "out.yml")
    assert caught.value.location == "model.physics"
    assert _clash_data(caught.value) == [
        (
            "stebbs.capacitance",
            [("rc_method", "newer", None), ("rcmethod", "old", "2026.5")],
        )
    ]


@pytest.mark.parametrize("output_format", ["text", "json"])
def test_suews_convert_reports_two_spellings(output_format, tmp_path):
    """The refusal reaches the user through ``suews convert`` intact.

    The command exits with a user error and its output names the location,
    both spellings, which one is old and since when, and what to remove.
    """
    name = "tank_volume_spellings_2026.6.5"
    result = CliRunner().invoke(
        convert_table_cmd,
        [
            "-i",
            str(_VARIANTS / f"{name}.input.yml"),
            "-o",
            str(tmp_path / "out.yml"),
            "-f",
            _MANIFEST["variants"][name]["from_ver"],
            "--format",
            output_format,
        ],
    )
    assert result.exit_code == 1, result.output
    if output_format == "json":
        [error] = json.loads(result.stdout)["errors"]
        message = error["message"]
    else:
        message = result.stderr
    for part in (
        "sites[0].properties.building_archetype",
        "'water_tank_water_volume' (newer spelling)",
        "'WaterTankWaterVolume' (old spelling, replaced at schema 2026.5)",
        "remove 'WaterTankWaterVolume'",
    ):
        assert part in message
    assert not (tmp_path / "out.yml").exists()


def test_suews_schema_migrate_reports_two_spellings(tmp_path):
    """``suews schema migrate`` stops on the same refusal and writes nothing."""
    name = "tank_volume_spellings_2026.6.5"
    source = tmp_path / "in.yml"
    source.write_bytes((_VARIANTS / f"{name}.input.yml").read_bytes())
    result = CliRunner().invoke(
        schema_cli,
        ["--quiet", "migrate", str(source), "--output-dir", str(tmp_path / "out")],
    )
    assert result.exit_code == 1, result.output
    for part in (
        "sites[0].properties.building_archetype",
        "'water_tank_water_volume' (newer spelling)",
        "'WaterTankWaterVolume' (old spelling, replaced at schema 2026.5)",
        "remove 'WaterTankWaterVolume'",
    ):
        assert part in result.stderr
    out = tmp_path / "out"
    assert not out.exists() or not any(out.iterdir())


def test_the_layer_renames_reach_roofs_and_walls_only(tmp_path):
    """A fused surface key is renamed in roof and wall layers, not elsewhere.

    The roof and wall layers carry three surface fields of their own; the
    converter reaches them through the model tree. The same key in a mapping
    no class holding it sits in stays as written.
    """
    layer = {"wetthresh": {"value": 0.5}}
    source = _write(
        tmp_path,
        {
            "schema_version": "2026.4",
            "sites": [
                {
                    "properties": {
                        "vertical_layers": {
                            "roofs": [dict(layer)],
                            "walls": [dict(layer)],
                        },
                        "snow": dict(layer),
                    }
                }
            ],
        },
    )
    out = tmp_path / "out.yml"
    upgrade_yaml(source, out)
    props = _load(out)["sites"][0]["properties"]
    for kind in ("roofs", "walls"):
        assert props["vertical_layers"][kind] == [{"wet_threshold": {"value": 0.5}}]
    assert "wetthresh" in props["snow"]
    assert "wet_threshold" not in props["snow"]


def test_the_full_variants_load(tmp_path):
    """A variant built from a release sample still loads once upgraded."""
    SUEWSConfig.from_yaml(_upgrade_variant("pascal_controls_2026.6.5", tmp_path))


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


_LINEAGE = tuple(SCHEMA_VERSIONS)
# Labels whose development cycle was collapsed into them at release: a file
# carrying one may hold any spelling of that cycle.
_COLLAPSED_LABELS = {"2026.5"}
_START_LABELS = tuple(
    label
    for label in _LINEAGE
    if (label, CURRENT_SCHEMA_VERSION) in yaml_upgrade._HANDLERS
)


@pytest.mark.parametrize("label", _START_LABELS)
def test_a_file_takes_every_later_rename(label, monkeypatch, tmp_path):
    """Whatever its label, a file is carried through every later ledger rename.

    The handlers hand each ledger read a window of versions and the model
    classes it covers. Spying on those arguments while a document labelled
    *label* is upgraded gives, per class, the renames the converter applies
    to such a file whatever it holds; every unguarded ``rename`` and
    ``accept`` dated after *label* (and, for a collapsed release label, dated
    at it) for a class the configuration holds must be among them, or be
    named in ``_APPLIED_BY_HANDLER_CODE`` or ``_ROUND_TRIPS``.
    """
    calls = []
    plain, first = (
        yaml_upgrade._apply_ledger_renames,
        yaml_upgrade._apply_first_ledger_renames_strict,
    )

    def spy_plain(cfg, v_from, v_to, owners):
        calls.append((field_names.renames_between, v_from, v_to, owners, ()))
        return plain(cfg, v_from, v_to, owners)

    def spy_first(cfg, v_from, v_to, owners, ref):
        calls.append((field_names.first_renames, v_from, v_to, owners, (ref,)))
        return first(cfg, v_from, v_to, owners, ref)

    monkeypatch.setattr(yaml_upgrade, "_apply_ledger_renames", spy_plain)
    monkeypatch.setattr(yaml_upgrade, "_apply_first_ledger_renames_strict", spy_first)
    source = tmp_path / "in.yml"
    source.write_text(yaml.safe_dump({"schema_version": label}), encoding="utf-8")
    upgrade_yaml(source, tmp_path / "out.yml", from_ver=label)

    classes = {cls for _, cls in field_names.containers()}
    handed = {
        (cls, old, new)
        for view, v_from, v_to, owners, extra in calls
        for cls in classes & set(owners)
        for old, new in view(cls, v_from, v_to, *extra)
    }
    start = _LINEAGE.index(label)
    unread = set()
    for cls in classes:
        for event in field_names.step(_LINEAGE[0], CURRENT_SCHEMA_VERSION, cls):
            if event.kind not in {"rename", "accept"} or event.guard is not None:
                continue
            at = _LINEAGE.index(event.at)
            if at < start or (at == start and label not in _COLLAPSED_LABELS):
                continue
            key = (cls, event.old, event.new)
            if key in handed or key in _APPLIED_BY_HANDLER_CODE:
                continue
            if (event.owner, event.old, event.new) in _ROUND_TRIPS:
                continue
            unread.add((cls, event.old, event.new, event.at))
    assert unread == set()


def test_every_rename_owner_is_held_by_the_configuration():
    """Every class the ledger renames in is held by the tree, or is a base of one."""
    classes = {cls for _, cls in field_names.containers()}
    covered = set().union(*(field_names._scope(cls) for cls in classes))
    assert {
        event.owner
        for event in field_names.EVENTS
        if event.kind in {"rename", "accept"} and event.guard is None
    } <= covered


# One document per case: (label, path to the mapping, the spellings it
# holds, the clash data every route must report). Each runs in both key
# orders through every route that reads a labelled document.
_ENTRY_CASES = {
    "retired_field_at_current_label": (
        CURRENT_SCHEMA_VERSION,
        ("sites", 0, "properties", "building_archetype"),
        ("BuildingType", "building_type"),
        (
            "building_type",
            [("building_type", "newer", None), ("BuildingType", "old", "2026.5")],
        ),
    ),
    "adjacent_spellings": (
        "2026.4",
        ("sites", 0, "properties", "building_archetype"),
        ("WaterTankWaterVolume", "water_tank_water_volume"),
        (
            "volume_hot_water_tank",
            [
                ("water_tank_water_volume", "newer", None),
                ("WaterTankWaterVolume", "old", "2026.5"),
            ],
        ),
    ),
    "spellings_far_apart": (
        "2026.1",
        ("sites", 0, "properties", "stebbs"),
        ("DeepSoilTemperature", "temperature_air_annual_mean"),
        (
            "temperature_air_annual_mean",
            [
                ("temperature_air_annual_mean", "newer", None),
                ("DeepSoilTemperature", "old", "2026.4"),
            ],
        ),
    ),
    "public_alias_beside_current_name": (
        "2026.5",
        ("model", "physics"),
        ("snow_use", "snow"),
        ("snow_use", [("snow", "public", None), ("snow_use", "current", None)]),
    ),
    # A field a fold moved into the nested block, written there twice: the
    # block's keys are read as spellings of the class that holds the block.
    "folded_field_inside_its_block": (
        CURRENT_SCHEMA_VERSION,
        ("model", "physics", "stebbs"),
        ("rc_method", "capacitance"),
        (
            "stebbs.capacitance",
            [
                ("stebbs.capacitance", "newer", None),
                ("stebbs.rc_method", "old", "2026.5"),
            ],
        ),
    ),
}

# Where a case's clash is reported, when that is not the mapping it writes.
_ENTRY_LOCATIONS = {"folded_field_inside_its_block": "model.physics"}
_SOIL = Path(__file__).parents[1] / "fixtures" / "soil_observation"


def _entry_document(case: str, reverse: bool) -> dict:
    label, path, spellings, _ = _ENTRY_CASES[case]
    mapping = {
        spelling: {"value": index}
        for index, spelling in enumerate(reversed(spellings) if reverse else spellings)
    }
    for key in reversed(path):
        mapping = [mapping] if key == 0 else {key: mapping}
    return {"schema_version": label, **mapping}


def _convert_cli(tmp_path, source, outputs, *, forcing):
    """Run ``suews convert`` on *source*; return (exit code, stderr)."""
    args = ["-i", str(source), "-o", str(outputs[0])]
    if forcing:
        args += [
            "--forcing",
            str(_SOIL / "canonical.txt"),
            "--forcing-output",
            str(outputs[1]),
            "--manifest",
            str(outputs[2]),
        ]
    result = CliRunner().invoke(convert_table_cmd, args)
    return result.exit_code, result.stderr


@pytest.mark.parametrize("reverse", [False, True], ids=["written", "reversed"])
@pytest.mark.parametrize("case", sorted(_ENTRY_CASES))
@pytest.mark.parametrize(
    "route",
    [
        "upgrade_yaml",
        "upgrade_soil_observation",
        "upgrade_soil_observation_dry_run",
        "SchemaMigrator.migrate",
        "suews convert",
        "suews convert --forcing",
        "suews schema migrate",
    ],
)
def test_every_route_refuses_two_spellings_at_entry(route, case, reverse, tmp_path):
    """Each route refuses the document as written, whatever its label.

    The Python routes raise the same clash data for both key orders: the key
    order in a document never decides which spelling is kept. The routes
    that report only text (the dry run's error list and the three commands'
    error output) carry the full message of that same refusal. The paired
    YAML and forcing conversion refuses before it reads the forcing or makes
    any soil decision, and nothing is written.
    """
    cfg = _entry_document(case, reverse)
    *_, expected = _ENTRY_CASES[case]
    location = _ENTRY_LOCATIONS.get(case) or ".".join(
        f"{part}" if isinstance(part, str) else f"[{part}]"
        for part in _ENTRY_CASES[case][1]
    ).replace(".[", "[")
    outputs = [tmp_path / name for name in ("out.yml", "out.txt", "manifest.json")]
    with pytest.raises(SpellingClashError) as owner:
        yaml_upgrade.migrate_document(deepcopy(cfg), cfg["schema_version"])
    assert owner.value.location == location
    assert _clash_data(owner.value) == [expected]
    message = str(owner.value)
    source = _write(tmp_path, cfg)
    if route == "upgrade_soil_observation_dry_run":
        report = yaml_upgrade.upgrade_soil_observation(
            source, _SOIL / "canonical.txt", *outputs, dry_run=True
        )
        assert report["errors"] == [message]
    elif route.startswith("suews convert"):
        code, stderr = _convert_cli(
            tmp_path, source, outputs, forcing=route.endswith("--forcing")
        )
        assert code == 1
        assert message in stderr
    elif route == "suews schema migrate":
        result = CliRunner().invoke(
            schema_cli,
            ["--quiet", "migrate", str(source), "--output-dir", str(tmp_path / "out")],
        )
        assert result.exit_code == 1, result.output
        assert message in result.stderr
        out = tmp_path / "out"
        assert not out.exists() or not any(out.iterdir())
    else:
        with pytest.raises(SpellingClashError) as caught:
            if route == "upgrade_yaml":
                upgrade_yaml(source, outputs[0])
            elif route == "upgrade_soil_observation":
                yaml_upgrade.upgrade_soil_observation(
                    source, _SOIL / "canonical.txt", *outputs
                )
            else:
                SchemaMigrator().migrate(cfg)
        assert caught.value.location == location
        assert _clash_data(caught.value) == [expected]
    assert not any(path.exists() for path in outputs)


@pytest.mark.parametrize(
    "sites_first", [False, True], ids=["model_first", "sites_first"]
)
def test_every_clash_in_a_document_is_reported_in_document_order(sites_first, tmp_path):
    """One refusal lists each mapping's clashes, in the order the file holds them."""
    model = _entry_document("public_alias_beside_current_name", False)["model"]
    archetype = _entry_document("adjacent_spellings", False)["sites"][0]
    stebbs = _entry_document("spellings_far_apart", False)["sites"][0]
    sites = [
        archetype,
        {"properties": {**stebbs["properties"], **archetype["properties"]}},
    ]
    parts = {"sites": sites, "model": model}
    order = ("sites", "model") if sites_first else ("model", "sites")
    cfg = {"schema_version": "2026.1", **{key: parts[key] for key in order}}
    with pytest.raises(SpellingClashError) as caught:
        upgrade_yaml(_write(tmp_path, cfg), tmp_path / "out.yml")
    in_sites = [
        "sites[0].properties.building_archetype",
        "sites[1].properties.stebbs",
        "sites[1].properties.building_archetype",
    ]
    expected = (
        [*in_sites, "model.physics"] if sites_first else ["model.physics", *in_sites]
    )
    assert [clash.location for clash in caught.value.clashes] == expected
    assert caught.value.location == expected[0]


def test_a_folded_field_written_flat_and_nested_is_one_clash(tmp_path):
    """A field a fold moved into a block may not stay flat beside the block."""
    cfg = {
        "schema_version": CURRENT_SCHEMA_VERSION,
        "model": {
            "physics": {
                "rc_method": {"value": 1},
                "stebbs": {"enabled": {"value": True}, "capacitance": {"value": 2}},
            }
        },
    }
    for run in (
        lambda: upgrade_yaml(_write(tmp_path, cfg), tmp_path / "out.yml"),
        lambda: SchemaMigrator().migrate(cfg),
    ):
        with pytest.raises(SpellingClashError) as caught:
            run()
        assert caught.value.location == "model.physics"
        assert _clash_data(caught.value) == [
            (
                "stebbs.capacitance",
                [("stebbs.capacitance", "newer", None), ("rc_method", "old", "2026.5")],
            )
        ]


def test_the_nested_block_itself_is_not_a_spelling_of_its_switch():
    """``stebbs`` holding a block is the block, not the old master switch."""
    cfg = {
        "model": {
            "physics": {
                "stebbs": {"enabled": {"value": True}, "parameters": {"value": 1}},
                "snow_use": {"value": 0},
            },
            "control": {"forcing": {"file": {"value": "a.txt"}}},
        }
    }
    assert field_names.find_spelling_clashes(cfg) == ()


_CONVERTER = "util/converter/yaml_upgrade.py"
_STEP_OWNER = (_CONVERTER, "migrate_document")
# Each call that runs migration steps, and the top-level functions (module,
# name) it may sit in: the owner, and for applying a handler the converter's
# own wrappers that compose one step from several (``_with_*`` in that
# module only; a trailing ``*`` matches a name prefix).
_STEP_CALLS = {
    "_resolve_handler_chain": {_STEP_OWNER},
    "_refuse_spelling_clashes": {_STEP_OWNER},
    # The ledger's own refusal, wrapped once by the converter.
    "refuse_spelling_clashes": {(_CONVERTER, "_refuse_spelling_clashes")},
    "apply_migration_handler": {_STEP_OWNER, (_CONVERTER, "_with_*")},
}


def _allowed(module, function, rules):
    return any(
        module == rule_module
        and (
            function == rule or (rule.endswith("*") and function.startswith(rule[:-1]))
        )
        for rule_module, rule in rules
    )


def _steps_run_outside_the_owner(sources):
    """Return ``(file, line, call)`` for each step run outside its owner.

    *sources* holds ``(file name, source text)`` pairs. A registry entry
    (``_HANDLERS[...]``, ``migration_handlers[...]``) called directly counts
    as running a step anywhere.
    """
    found = []
    for name, text in sources:
        stack: list[str] = []

        def visit(node, stack=stack, name=name):
            is_def = isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef))
            if is_def:
                stack.append(node.name)
            if isinstance(node, ast.Call):
                func = node.func
                if isinstance(func, ast.Subscript):
                    held = func.value
                    held = (
                        held.id
                        if isinstance(held, ast.Name)
                        else getattr(held, "attr", "")
                    )
                    if held in {"_HANDLERS", "migration_handlers"}:
                        found.append((name, node.lineno, f"{held}[...]"))
                called = (
                    func.id
                    if isinstance(func, ast.Name)
                    else getattr(func, "attr", None)
                )
                if called in _STEP_CALLS and (
                    not stack or not _allowed(name, stack[0], _STEP_CALLS[called])
                ):
                    found.append((name, node.lineno, called))
            for child in ast.iter_child_nodes(node):
                visit(child)
            if is_def:
                stack.pop()

        visit(ast.parse(text, name))
    return found


def test_only_migrate_document_runs_the_migration_steps():
    """No code but ``migrate_document`` runs a migration step on a document.

    Read from every module under ``src/supy``: the handler chain
    (``_resolve_handler_chain``) and the clash check are reached only from
    ``migrate_document`` (the ledger's own check only through the converter's
    wrapper of it); a step is applied (``apply_migration_handler``)
    only there, or inside the wrappers that compose one step from several
    (``_with_*`` in ``yaml_upgrade``); a function is known by its module and
    name, so a namesake in another module is not allowed; no registry entry
    is called directly.
    So every route that migrates a document goes through the one function
    that checks it first.
    """
    src = Path(__file__).parents[2] / "src" / "supy"
    sources = [
        (path.relative_to(src).as_posix(), path.read_text(encoding="utf-8"))
        for path in sorted(src.rglob("*.py"))
    ]
    assert len(sources) > 100
    assert _steps_run_outside_the_owner(sources) == []


def test_the_guard_finds_a_route_that_runs_the_steps_itself():
    """The source check fails on each way a route could bypass the owner."""
    route = (
        "def route(cfg, migrator):\n"
        "    field_names.refuse_spelling_clashes(cfg)\n"
        "    _refuse_spelling_clashes(cfg)\n"
        "    for _, handler in yaml_upgrade._resolve_handler_chain('a', 'b'):\n"
        "        cfg = apply_migration_handler(handler, cfg)\n"
        "    cfg = _HANDLERS['a', 'b'](cfg)\n"
        "    return migrator.migration_handlers['a', 'b'](cfg)\n"
        "def migrate_document(cfg):\n"
        "    return apply_migration_handler(None, cfg)\n"
    )
    wrapper = (
        "def _with_other_delta(handler):\n"
        "    def run(cfg):\n"
        "        return apply_migration_handler(handler, cfg)\n"
        "    return run\n"
        "def _compose(handler):\n"
        "    return apply_migration_handler(handler, {})\n"
    )
    found = _steps_run_outside_the_owner([
        ("route.py", route + wrapper),
        (_CONVERTER, wrapper),
    ])
    assert [(name, call) for name, _, call in found] == [
        ("route.py", "refuse_spelling_clashes"),
        ("route.py", "_refuse_spelling_clashes"),
        ("route.py", "_resolve_handler_chain"),
        ("route.py", "apply_migration_handler"),
        ("route.py", "_HANDLERS[...]"),
        ("route.py", "migration_handlers[...]"),
        ("route.py", "apply_migration_handler"),
        ("route.py", "apply_migration_handler"),
        ("route.py", "apply_migration_handler"),
        (_CONVERTER, "apply_migration_handler"),
    ]


@pytest.mark.parametrize("reverse", [False, True], ids=["path_first", "dir_first"])
def test_an_old_output_block_spelling_its_directory_twice_is_refused(reverse, tmp_path):
    """``output_file`` holding ``path`` and ``dir`` keeps neither silently.

    The block is still written under its old key, so the check walks it as
    the output block it becomes. Before this change the converter kept
    ``dir`` and dropped ``path`` without a word.
    """
    block = {"path": "old-dir", "dir": "new-dir"}
    if reverse:
        block = dict(reversed(block.items()))
    cfg = {"schema_version": "2026.4", "model": {"control": {"output_file": block}}}
    with pytest.raises(SpellingClashError) as caught:
        upgrade_yaml(_write(tmp_path, cfg), tmp_path / "out.yml")
    assert caught.value.location == "model.control.output_file"
    assert _clash_data(caught.value) == [
        ("dir", [("dir", "newer", None), ("path", "old", "2026.5")])
    ]
    code, stderr = _convert_cli(
        tmp_path, _write(tmp_path, cfg), [tmp_path / "cli.yml"], forcing=False
    )
    assert code == 1
    assert str(caught.value) in stderr
    assert not (tmp_path / "out.yml").exists()
    assert not (tmp_path / "cli.yml").exists()


def test_an_old_output_block_moves_with_its_keys_in_place(tmp_path):
    """One spelling each: the block moves to ``output`` and ``path`` to ``dir``."""
    cfg = {
        "schema_version": "2026.4",
        "model": {"control": {"output_file": {"format": "txt", "path": "out-dir"}}},
    }
    upgrade_yaml(_write(tmp_path, cfg), tmp_path / "out.yml")
    control = yaml.safe_load((tmp_path / "out.yml").read_text(encoding="utf-8"))[
        "model"
    ]["control"]
    assert "output_file" not in control
    assert list(control["output"].items()) == [("format", "txt"), ("dir", "out-dir")]


@pytest.mark.parametrize("label", ["2026.4", CURRENT_SCHEMA_VERSION])
def test_a_wrapped_switch_is_a_spelling_not_a_block(label, tmp_path):
    """``stebbs: {value: 1}`` is the old switch, so it clashes with ``stebbs_method``.

    A second clash in the same node is reported with it, so the refusal is
    complete.
    """
    cfg = {
        "schema_version": label,
        "model": {
            "physics": {
                "stebbs": {"value": 1},
                "stebbs_method": {"value": 2},
                "snow_use": {"value": 0},
                "snow": {"value": 0},
            }
        },
    }
    for run in (
        lambda: upgrade_yaml(_write(tmp_path, cfg), tmp_path / "out.yml"),
        lambda: SchemaMigrator().migrate(deepcopy(cfg)),
    ):
        with pytest.raises(SpellingClashError) as caught:
            run()
        assert caught.value.location == "model.physics"
        assert _clash_data(caught.value) == [
            (
                "stebbs.enabled",
                [("stebbs", "newer", None), ("stebbs_method", "old", "2026.5")],
            ),
            ("snow_use", [("snow", "public", None), ("snow_use", "current", None)]),
        ]
    holds = partial(field_names.holds_block, "ModelPhysics", "stebbs")
    assert not holds({"value": 1, "ref": {"desc": "x"}})
    assert not holds({"value": 0, "units": "1"})
    assert holds({"enabled": {"value": True}})
    assert holds({"rcmethod": {"value": 1}})
    assert not field_names.holds_block("ModelPhysics", "snow_use", {"enabled": 1})


def test_a_switch_written_with_units_upgrades_as_the_release_sample_does(tmp_path):
    """``stebbsmethod: {value: 0, units: "1"}`` is the switch, not a block.

    The 2026.4.3 release sample with only its STEBBS switch given a
    ``units`` key upgrades to the pinned upgrade of that sample, and the
    loader accepts it (the rule the fold applied before the ledger: a
    mapping is a block when it holds a field the fold moved there).
    """
    cfg = _load(_RELEASES / "2026.4.3.yml")
    switch = cfg["model"]["physics"]["stebbsmethod"]
    cfg["model"]["physics"]["stebbsmethod"] = {**switch, "units": "1"}
    upgrade_yaml(_write(tmp_path, cfg), tmp_path / "out.yml", from_ver="2026.4.3")
    fresh = _load(tmp_path / "out.yml")
    assert _differences(_load(_UPGRADED / "2026.4.3.yml"), fresh) == []
    SUEWSConfig.from_yaml(tmp_path / "out.yml")


@pytest.mark.parametrize(
    "step",
    [
        lambda node: field_names.rename_key(
            node, "ModelPhysics", "rcmethod", "rc_method", "model.physics"
        ),
        lambda node: field_names.drop_key(
            node, "ModelPhysics", "rcmethod", "model.physics"
        ),
    ],
    ids=["rename_key", "drop_key"],
)
def test_a_step_refuses_what_the_document_check_reports(step):
    """The rename and drop steps group spellings as ``node_clashes`` does.

    A flat ``rcmethod`` beside a ``stebbs`` block holding ``capacitance`` is
    one field spelt twice; each step, called on its own, refuses it with the
    clash the document check reports and leaves the mapping unchanged.
    """
    node = {"rcmethod": {"value": 1}, "stebbs": {"capacitance": {"value": 2}}}
    before = deepcopy(node)
    (reported,) = field_names.node_clashes(node, "ModelPhysics", "model.physics")
    with pytest.raises(field_names.SpellingClashError) as caught:
        step(node)
    assert caught.value.clashes == (reported,)
    assert node == before


def test_the_output_move_leaves_another_place_of_a_yaml_alias_alone(tmp_path):
    """A mapping a YAML alias puts at two places is renamed at one only."""
    source = tmp_path / "in.yml"
    source.write_text(
        "schema_version: '2026.4'\n"
        "model:\n"
        "  control:\n"
        "    output_file: &dest {path: old-dir}\n"
        "metadata: *dest\n",
        encoding="utf-8",
    )
    upgrade_yaml(source, tmp_path / "out.yml")
    for document in (
        SchemaMigrator().migrate(_load(source), from_version="2026.4"),
        _load(tmp_path / "out.yml"),
    ):
        assert document["model"]["control"]["output"] == {"dir": "old-dir"}
        assert document["metadata"] == {"path": "old-dir"}


@pytest.mark.parametrize(
    "block_first", [True, False], ids=["block_first", "block_last"]
)
def test_a_clash_inside_a_block_keeps_its_place_in_the_file(block_first):
    """A nested block's clash comes before a later clash of the node around it."""
    stebbs = {"parameter_source": {"value": 1}, "parameters": {"value": 1}}
    snow = {"snow": {"value": 0}, "snow_use": {"value": 0}}
    physics = {"stebbs": stebbs, **snow} if block_first else {**snow, "stebbs": stebbs}
    clashes = field_names.find_spelling_clashes({"model": {"physics": physics}})
    places = ["model.physics.stebbs", "model.physics"]
    assert [clash.location for clash in clashes] == (
        places if block_first else places[::-1]
    )


_TSV = Path(__file__).parents[2] / "src" / "supy" / "data_model" / "core"


def _code_move_rows():
    """Return ``(owner, old, new, guard)`` for each ledger event moved by code."""
    text = (_TSV / "field_names.tsv").read_text(encoding="utf-8").splitlines()
    header = text[0].split("\t")
    rows = [dict(zip(header, line.split("\t"))) for line in text[1:] if line]
    return {
        (row["owner"], row["old"], row["new"]): row["guard"] or None
        for row in rows
        if row["source"].startswith("code move")
    }


# Each ledger event that handler code moves, the converter handler that
# moves it, and a document holding two spellings of the field at the place
# that handler reads.
_CODE_MOVES = {
    ("ModelControl", "forcing_file", "forcing.file"): (
        yaml_upgrade._apply_forcing_subobject_restructure,
        {"control": {"forcing_file": "a.txt", "forcing": {"file": "b.txt"}}},
        "model.control",
    ),
    ("ModelControl", "output_file", "output"): (
        yaml_upgrade._apply_output_subobject_restructure,
        {"control": {"output_file": {"dir": "a"}, "output": {"dir": "b"}}},
        "model.control",
    ),
    ("OutputControl", "path", "dir"): (
        yaml_upgrade._apply_output_subobject_restructure,
        {"control": {"output_file": {"path": "a", "dir": "b"}}},
        "model.control.output_file",
    ),
    ("ModelPhysics", "stebbs", "stebbs.enabled"): (
        yaml_upgrade._apply_stebbs_physics_fold,
        {"physics": {"stebbs": {"value": 1}, "stebbs_method": {"value": 2}}},
        "model.physics",
    ),
}
# Value-dependent moves that stay handler code under a named guard; the
# entry check is what refuses their two spellings.
_GUARDED_MOVES = {("SoilObservationConfig", "depth", "layer_depth")}


def test_every_code_move_is_listed():
    """Each ledger event moved by handler code has a refusal case here."""
    rows = _code_move_rows()
    assert set(rows) == set(_CODE_MOVES) | _GUARDED_MOVES
    assert all(rows[key] for key in _GUARDED_MOVES)


@pytest.mark.parametrize("event", sorted(_CODE_MOVES), ids="-".join)
def test_a_code_move_never_chooses_between_two_values(event):
    """Called on its own, the handler refuses two spellings and changes nothing."""
    handler, model, location = _CODE_MOVES[event]
    cfg = {"model": deepcopy(model)}
    with pytest.raises(SpellingClashError) as caught:
        handler(cfg)
    assert caught.value.location == location
    assert cfg == {"model": model}


def test_the_old_switch_beside_a_block_of_other_fields_moves_into_it(tmp_path):
    """``stebbs_method`` beside ``stebbs: {capacitance: ...}`` is not a clash.

    The block sets other fields, so the switch is folded into it rather than
    renamed onto it.
    """
    cfg = {
        "schema_version": "2026.5",
        "model": {
            "physics": {
                "stebbs_method": {"value": 1},
                "stebbs": {"capacitance": {"value": 1}},
            }
        },
    }
    upgrade_yaml(_write(tmp_path, cfg), tmp_path / "out.yml")
    physics = yaml.safe_load((tmp_path / "out.yml").read_text(encoding="utf-8"))[
        "model"
    ]["physics"]
    assert "stebbs_method" not in physics
    assert physics["stebbs"] == {
        "capacitance": {"value": 1},
        "enabled": {"value": True},
        "parameters": {"value": 1},
    }


def test_a_spelling_the_collapsed_label_renamed_is_still_renamed(tmp_path):
    """A 2026.5 file may hold spellings renamed during that cycle."""
    cfg = {
        "schema_version": "2026.5",
        "model": {"physics": {"snowuse": {"value": 0}}},
    }
    upgrade_yaml(_write(tmp_path, cfg), tmp_path / "out.yml")
    physics = yaml.safe_load((tmp_path / "out.yml").read_text(encoding="utf-8"))[
        "model"
    ]["physics"]
    assert "snowuse" not in physics


def test_the_message_keeps_interleaved_clashes_in_file_order():
    """Clashes at one place, then another, then the first again stay in order."""
    physics = {
        "snow": {"value": 0},
        "snow_use": {"value": 0},
        "stebbs": {"parameter_source": {"value": 1}, "parameters": {"value": 1}},
        "netradiationmethod": {"value": 3},
        "net_radiation": {"value": 3},
    }
    clashes = field_names.find_spelling_clashes({"model": {"physics": physics}})
    assert [clash.location for clash in clashes] == [
        "model.physics",
        "model.physics.stebbs",
        "model.physics",
    ]
    text = str(field_names.SpellingClashError(clashes[0].location, clashes))
    described = [field_names._describe_clash(clash) for clash in clashes]
    assert text == (
        f"More than one spelling of a field at model.physics: {described[0]}; "
        f"More than one spelling of a field at model.physics.stebbs: {described[1]}; "
        f"More than one spelling of a field at model.physics: {described[2]}."
    )
