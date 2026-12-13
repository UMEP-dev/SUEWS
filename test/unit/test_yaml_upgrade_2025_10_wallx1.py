"""Upgrading a 2025.10.15 configuration propagates Wallx1 to both wall and roof (#2742).

In release 2025.10.15, ``building_archetype.Wallx1`` populated
``weighting_factor_heatcapacity_wallroof`` for walls and roof together and no
``Roofx1`` field existed. Upgrading via the ``2025.10`` lineage preserves that
value on both ``fraction_heat_capacity_wall_external`` and
``fraction_heat_capacity_roof_external``, without altering ``2025.12``
(2025.11.20) upgrades or overwriting an explicit ``Roofx1``.
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from supy.data_model.configuration.migration import SchemaMigrator
from supy.util.converter.yaml_upgrade import (
    SoilMigrationContext,
    YamlUpgradeError,
    to_current_schema,
    upgrade_yaml,
)

pytestmark = [
    pytest.mark.unit,
    pytest.mark.cfg,
    pytest.mark.contract("C-MIGRATE"),
]

_REPO_ROOT = Path(__file__).resolve().parents[2]
_FIXTURE_2025_10 = _REPO_ROOT / "test" / "fixtures" / "release_configs" / "2025.10.15.yml"
_FIXTURE_2025_11 = _REPO_ROOT / "test" / "fixtures" / "release_configs" / "2025.11.20.yml"


def _archetype(cfg: dict) -> dict:
    return cfg["sites"][0]["properties"]["building_archetype"]


def test_2025_10_15_fixture_propagates_wallx1_to_wall_and_roof_in_memory():
    """to_current_schema copies 2025.10 Wallx1=0.2 to both wall and roof fractions."""
    # ARRANGE
    raw = yaml.safe_load(_FIXTURE_2025_10.read_text(encoding="utf-8"))
    raw["schema_version"] = "2025.10"
    assert _archetype(raw)["Wallx1"]["value"] == pytest.approx(0.2)
    assert "Roofx1" not in _archetype(raw)

    # ACT
    converted = to_current_schema(raw)
    arch = _archetype(converted.document)

    # ASSERT
    assert converted.source_label == "2025.10"
    assert arch["fraction_heat_capacity_wall_external"]["value"] == pytest.approx(0.2)
    assert arch["fraction_heat_capacity_roof_external"]["value"] == pytest.approx(0.2)
    assert any("Wallx1" in msg and "Roofx1" in msg for msg in converted.advisories)


def test_2025_10_15_fixture_propagates_wallx1_via_upgrade_yaml(tmp_path):
    """upgrade_yaml on 2025.10.15 writes 0.2 to both wall and roof fractions."""
    # ARRANGE
    out_path = tmp_path / "upgraded_2025_10.yml"

    # ACT
    upgrade_yaml(
        _FIXTURE_2025_10,
        out_path,
        from_ver="2025.10.15",
    )
    upgraded = yaml.safe_load(out_path.read_text(encoding="utf-8"))
    arch = _archetype(upgraded)

    # ASSERT
    assert arch["fraction_heat_capacity_wall_external"]["value"] == pytest.approx(0.2)
    assert arch["fraction_heat_capacity_roof_external"]["value"] == pytest.approx(0.2)


@pytest.mark.parametrize("entry_point", ["upgrade_yaml", "schema_migrator"])
def test_2025_10_observed_soil_context_preserves_wall_and_roof(tmp_path, entry_point):
    """Both public routes forward soil evidence through the Wallx1 wrapper."""
    raw = yaml.safe_load(_FIXTURE_2025_10.read_text(encoding="utf-8"))
    raw["schema_version"] = "2025.10"
    raw["model"]["physics"]["smdmethod"] = {"value": 1}
    for surface in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
        raw["sites"][0]["properties"]["land_cover"][surface].update(
            soildepth={"value": 200.0},
            soilstorecap={"value": 80.0},
            soil_field_capacity={"value": 0.6},
        )
    raw["sites"][0]["properties"]["soil_observation"] = {
        "depth": 200.0,
        "bulk_density": 1.25,
        "soil_not_rocks": 0.8,
    }
    context = SoilMigrationContext(
        layer_bounds={0: (0, 0.2)},
        original_method=1,
        forcing_manifest={
            "completed": True,
            "original_method": 1,
            "source_unit": "m3 m-3",
            "input_sha256": "a" * 64,
            "output_sha256": "b" * 64,
        },
    )
    input_path = tmp_path / "observed_2025_10.yml"
    output_path = tmp_path / "upgraded.yml"
    input_path.write_text(yaml.safe_dump(raw), encoding="utf-8")

    def convert(migration_context=None):
        if entry_point == "schema_migrator":
            return SchemaMigrator().migrate(raw, migration_context=migration_context)
        upgrade_yaml(input_path, output_path, migration_context=migration_context)
        return yaml.safe_load(output_path.read_text(encoding="utf-8"))

    with pytest.raises(YamlUpgradeError, match="must be converted together"):
        convert()
    assert not output_path.exists()

    upgraded = convert(context)
    assert upgraded["model"]["physics"]["soil_moisture"]["value"] == "observed"
    soil = upgraded["sites"][0]["properties"]["soil_observation"]
    assert soil["layer_top"] == pytest.approx(0.0)
    assert soil["layer_depth"] == pytest.approx(0.2)
    assert soil["bulk_density"] == pytest.approx(1250.0)
    assert "depth" not in soil
    arch = _archetype(upgraded)
    assert arch["fraction_heat_capacity_wall_external"]["value"] == pytest.approx(0.2)
    assert arch["fraction_heat_capacity_roof_external"]["value"] == pytest.approx(0.2)


def test_2025_10_wallx1_refvalue_is_deep_copied_without_aliasing():
    """Propagating a RefValue Wallx1 preserves ref and avoids shared mutable dicts."""
    # ARRANGE
    raw = yaml.safe_load(_FIXTURE_2025_10.read_text(encoding="utf-8"))
    raw["schema_version"] = "2025.10"
    _archetype(raw)["Wallx1"] = {"value": 0.25, "ref": {"desc": "site measurement"}}

    # ACT
    converted = to_current_schema(raw)
    arch = _archetype(converted.document)
    wall = arch["fraction_heat_capacity_wall_external"]
    roof = arch["fraction_heat_capacity_roof_external"]

    # ASSERT
    assert wall == {"value": 0.25, "ref": {"desc": "site measurement"}}
    assert roof == {"value": 0.25, "ref": {"desc": "site measurement"}}
    assert wall is not roof
    assert wall["ref"] is not roof["ref"]


def test_2025_10_explicit_roofx1_is_not_overwritten():
    """An explicit Roofx1 present on a 2025.10 input is preserved untouched."""
    # ARRANGE
    raw = yaml.safe_load(_FIXTURE_2025_10.read_text(encoding="utf-8"))
    raw["schema_version"] = "2025.10"
    _archetype(raw)["Wallx1"] = {"value": 0.2}
    _archetype(raw)["Roofx1"] = {"value": 0.7}

    # ACT
    converted = to_current_schema(raw)
    arch = _archetype(converted.document)

    # ASSERT
    assert arch["fraction_heat_capacity_wall_external"]["value"] == pytest.approx(0.2)
    assert arch["fraction_heat_capacity_roof_external"]["value"] == pytest.approx(0.7)


def test_2025_12_upgrade_does_not_copy_wallx1_to_roof():
    """2025.11.20 (2025.12 schema) already separated Wallx1 and Roofx1."""
    # ARRANGE
    raw = yaml.safe_load(_FIXTURE_2025_11.read_text(encoding="utf-8"))
    raw["schema_version"] = "2025.12"
    assert _archetype(raw)["Wallx1"]["value"] == pytest.approx(0.2)
    assert "Roofx1" not in _archetype(raw)

    # ACT
    converted = to_current_schema(raw, from_ver="2025.11.20")
    arch = _archetype(converted.document)

    # ASSERT
    assert converted.source_label == "2025.12"
    assert arch["fraction_heat_capacity_wall_external"]["value"] == pytest.approx(0.2)
    assert "fraction_heat_capacity_roof_external" not in arch
