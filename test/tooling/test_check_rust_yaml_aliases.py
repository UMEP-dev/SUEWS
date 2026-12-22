"""Tests for scripts/lint/check_rust_yaml_aliases.py.

Verifies that the Rust YAML alias audit derives its expected post-2026.4
mappings directly from ``src/supy/data_model/core/field_names.tsv`` without
importing ``supy`` or reading ``field_renames.py``, checks both
``FIELD_RENAMES`` and ``FIELD_COMPAT_ALIASES`` in
``src/suews_bridge/src/field_renames.rs``, flags legacy Rust parameter struct
identifiers, verifies ``PHYSICS_FAMILIES`` parity, and returns exit code 2 on
missing or malformed inputs.
"""

from __future__ import annotations

import importlib.util
from pathlib import Path
import re
import sys

import pytest

pytestmark = [pytest.mark.tooling, pytest.mark.contract("C-STRICT", "C-TOOLING")]

REPO_ROOT = Path(__file__).resolve().parents[2]
SCRIPT_PATH = REPO_ROOT / "scripts" / "lint" / "check_rust_yaml_aliases.py"
SCRIPT_SPEC = importlib.util.spec_from_file_location(
    "check_rust_yaml_aliases", SCRIPT_PATH
)
assert SCRIPT_SPEC is not None
assert SCRIPT_SPEC.loader is not None
check_rust_yaml_aliases = importlib.util.module_from_spec(SCRIPT_SPEC)
sys.modules[SCRIPT_SPEC.name] = check_rust_yaml_aliases
SCRIPT_SPEC.loader.exec_module(check_rust_yaml_aliases)

LIVE_LEDGER = REPO_ROOT / "src" / "supy" / "data_model" / "core" / "field_names.tsv"
LIVE_RUST_REGISTRY = REPO_ROOT / "src" / "suews_bridge" / "src" / "field_renames.rs"
LIVE_PY_FAMILIES = (
    REPO_ROOT / "src" / "supy" / "data_model" / "core" / "physics_families.py"
)


def _cli_args(
    *,
    ledger: Path = LIVE_LEDGER,
    rust_registry: Path = LIVE_RUST_REGISTRY,
    python_families: Path = LIVE_PY_FAMILIES,
    rust_root: Path = REPO_ROOT,
) -> list[str]:
    return [
        "--ledger",
        str(ledger),
        "--rust-registry",
        str(rust_registry),
        "--python-families",
        str(python_families),
        "--rust-root",
        str(rust_root),
    ]


def _copy_rust_registry(tmp_path: Path, transform) -> Path:
    original = LIVE_RUST_REGISTRY.read_text(encoding="utf-8")
    updated = transform(original)
    assert updated != original, "fixture transform did not alter field_renames.rs"
    dest = tmp_path / "field_renames.rs"
    dest.write_text(updated, encoding="utf-8")
    return dest


def test_live_repository_passes(capsys) -> None:
    rc = check_rust_yaml_aliases.main(_cli_args())
    captured = capsys.readouterr()

    assert rc == 0, captured.err
    assert "192 roots / 347 effective (new, old) alias pairs match" in captured.out
    assert "all use canonical identifiers" in captured.out
    assert not captured.err


def test_missing_alias_in_rust_fails(tmp_path: Path, capsys) -> None:
    rust_copy = _copy_rust_registry(
        tmp_path,
        lambda text: text.replace(
            '("net_radiation_method", "netradiationmethod"),',
            "",
            1,
        ),
    )

    rc = check_rust_yaml_aliases.main(_cli_args(rust_registry=rust_copy))
    captured = capsys.readouterr()

    assert rc == 1
    assert "net_radiation_method" in captured.err


def test_retired_or_extra_alias_in_rust_fails(tmp_path: Path, capsys) -> None:
    rust_copy = _copy_rust_registry(
        tmp_path,
        lambda text: text.replace(
            '("net_radiation_method", "netradiationmethod"),',
            '("net_radiation_method", "netradiationmethod"),\n'
            '    ("building_type", "BuildingType"),',
            1,
        ),
    )

    rc = check_rust_yaml_aliases.main(_cli_args(rust_registry=rust_copy))
    captured = capsys.readouterr()

    assert rc == 1
    assert "building_type" in captured.err


def test_field_renames_requires_exact_case_root(tmp_path: Path, capsys) -> None:
    rust_copy = _copy_rust_registry(
        tmp_path,
        lambda text: text.replace(
            '("thickness_wall_outer", "WallextThickness"),',
            '("thickness_wall_outer", "wallextthickness"),',
            1,
        ),
    )

    rc = check_rust_yaml_aliases.main(_cli_args(rust_registry=rust_copy))
    captured = capsys.readouterr()

    assert rc == 1
    assert "thickness_wall_outer" in captured.err
    assert "WallextThickness" in captured.err


@pytest.mark.parametrize(
    ("canonical_key", "pascal_root"),
    [
        (
            "profile_setpoint_temperature_heating_air",
            "HeatingSetpointTemperatureProfile",
        ),
        ("power_density_lighting", "LightingPowerDensity"),
    ],
)
def test_exact_pascal_bridge_root_rejected_when_lowercased_on_canonical_key(
    tmp_path: Path,
    capsys,
    canonical_key: str,
    pascal_root: str,
) -> None:
    pattern = re.compile(
        rf'(\(\s*"{re.escape(canonical_key)}"\s*,\s*"){re.escape(pascal_root)}(")'
    )
    rust_copy = _copy_rust_registry(
        tmp_path,
        lambda text: pattern.sub(rf"\g<1>{pascal_root.lower()}\g<2>", text, count=1),
    )

    rc = check_rust_yaml_aliases.main(_cli_args(rust_registry=rust_copy))
    captured = capsys.readouterr()

    assert rc == 1
    assert canonical_key in captured.err
    assert pascal_root in captured.err


def test_duplicate_in_field_renames_fails(tmp_path: Path, capsys) -> None:
    rust_copy = _copy_rust_registry(
        tmp_path,
        lambda text: text.replace(
            '("net_radiation", "netradiationmethod"),',
            '("net_radiation", "netradiationmethod"),\n'
            '    ("net_radiation", "netradiationmethod"),',
            1,
        ),
    )

    rc = check_rust_yaml_aliases.main(_cli_args(rust_registry=rust_copy))
    captured = capsys.readouterr()

    assert rc == 1
    assert "duplicate key in FIELD_RENAMES" in captured.err
    assert "net_radiation" in captured.err


def test_conflicting_target_between_rust_tables_fails(tmp_path: Path, capsys) -> None:
    rust_copy = _copy_rust_registry(
        tmp_path,
        lambda text: text.replace(
            '("net_radiation_method", "netradiationmethod"),',
            '("net_radiation_method", "netradiationmethod"),\n'
            '    ("net_radiation", "emissionsmethod"),',
            1,
        ),
    )

    rc = check_rust_yaml_aliases.main(_cli_args(rust_registry=rust_copy))
    captured = capsys.readouterr()

    assert rc == 1
    assert "Conflicting targets between FIELD_RENAMES and FIELD_COMPAT_ALIASES" in (
        captured.err
    )
    assert "net_radiation" in captured.err


def test_never_current_dev3_intermediate_excluded(tmp_path: Path, capsys) -> None:
    ledger = tmp_path / "field_names.tsv"
    ledger.write_text(
        "# minimal ledger fixture\n"
        "owner\tat\tkind\told\tnew\tguard\treason\tref\tsource\tnote\n"
        "StebbsProperties\t2026.5\trename\tDHWWaterVolume\tdhw_water_volume\t\t\t"
        '#1334\tSCHEMA_VERSIONS["2026.5.dev3"]\t\n'
        "StebbsProperties\t2026.5\trename\tdhw_water_volume\thot_water_volume\t\t\t"
        "#1337\ttable\t\n"
        "StebbsProperties\t2026.5\trename\thot_water_volume\tvolume_hot_water\t\t\t"
        "#1392\ttable\t\n",
        encoding="utf-8",
    )
    rust_reg = tmp_path / "field_renames.rs"
    rust_reg.write_text(
        "pub const FIELD_RENAMES: &[(&str, &str)] = &[\n"
        '    ("hot_water_volume", "DHWWaterVolume"),\n'
        "];\n"
        "pub const FIELD_COMPAT_ALIASES: &[(&str, &str)] = &[\n"
        '    ("volume_hot_water", "dhwwatervolume"),\n'
        "];\n"
        "pub const PHYSICS_FAMILIES_RS: &[(&str, &[(&str, FamilyCodes)])] = &[\n"
        '    ("net_radiation", &[("obs", &[0])]),\n'
        "];\n",
        encoding="utf-8",
    )
    py_families = tmp_path / "physics_families.py"
    py_families.write_text(
        "PHYSICS_FAMILIES: dict[str, dict[str, frozenset[int]]] = {\n"
        '    "net_radiation": {\n'
        '        "obs": frozenset({0}),\n'
        "    },\n"
        "}\n",
        encoding="utf-8",
    )

    rc = check_rust_yaml_aliases.main(
        _cli_args(
            ledger=ledger,
            rust_registry=rust_reg,
            python_families=py_families,
            rust_root=tmp_path,
        )
    )
    captured = capsys.readouterr()

    assert rc == 0, captured.err
    assert "1 roots / 2 effective (new, old) alias pairs match" in captured.out


def test_rust_struct_legacy_identifiers_flagged_and_single_word_occupants_clean(
    tmp_path: Path, capsys
) -> None:
    soil_rs = tmp_path / "src" / "suews_bridge" / "src" / "soil.rs"
    soil_rs.parent.mkdir(parents=True, exist_ok=True)
    soil_rs.write_text(
        "pub struct Demo {\n    pub occupants: f64,\n    pub soil_depth: f64,\n}\n",
        encoding="utf-8",
    )

    rc_clean = check_rust_yaml_aliases.main(_cli_args(rust_root=tmp_path))
    assert rc_clean == 0, capsys.readouterr().err
    capsys.readouterr()

    soil_rs.write_text(
        "pub struct Demo {\n"
        "    pub occupants: f64,\n"
        "    pub soildepth: f64,\n"
        "    pub maxheatingpower: f64,\n"
        "}\n",
        encoding="utf-8",
    )

    rc_dirty = check_rust_yaml_aliases.main(_cli_args(rust_root=tmp_path))
    captured = capsys.readouterr()

    assert rc_dirty == 1
    assert "'soildepth' -> should be 'soil_depth'" in captured.err
    assert "'maxheatingpower' -> should be 'max_power_heating_system_air'" in (
        captured.err
    )
    assert "occupants" not in captured.err


def test_physics_families_drift_fails(tmp_path: Path, capsys) -> None:
    rust_copy = _copy_rust_registry(
        tmp_path,
        lambda text: text.replace(
            '("observed", &[0]),',
            '("observed", &[99]),',
            1,
        ),
    )

    rc = check_rust_yaml_aliases.main(_cli_args(rust_registry=rust_copy))
    captured = capsys.readouterr()

    assert rc == 1
    assert "PHYSICS_FAMILIES" in captured.err


def test_missing_or_malformed_inputs_exit_2(tmp_path: Path, capsys) -> None:
    missing = tmp_path / "does_not_exist"

    assert check_rust_yaml_aliases.main(_cli_args(ledger=missing)) == 2
    assert "missing Python field-name ledger" in capsys.readouterr().err

    assert check_rust_yaml_aliases.main(_cli_args(rust_registry=missing)) == 2
    assert "missing Rust registry file" in capsys.readouterr().err

    assert check_rust_yaml_aliases.main(_cli_args(python_families=missing)) == 2
    assert "missing Python families file" in capsys.readouterr().err

    empty_rust = tmp_path / "empty_field_renames.rs"
    empty_rust.write_text("// no constants here\n", encoding="utf-8")
    assert check_rust_yaml_aliases.main(_cli_args(rust_registry=empty_rust)) == 2
    assert "could not locate FIELD_RENAMES" in capsys.readouterr().err

    bad_ledger = tmp_path / "bad_ledger.tsv"
    bad_ledger.write_text("owner\tbad_col\nModelPhysics\tx\n", encoding="utf-8")
    assert check_rust_yaml_aliases.main(_cli_args(ledger=bad_ledger)) == 2
    assert "missing required columns" in capsys.readouterr().err


def test_pre_rust_bridge_2025_11_excluded_while_post_2026_4_audited(
    tmp_path: Path, capsys
) -> None:
    """Ledger rows at 2025.11 are pre-Rust-bridge; post-2026.4 rows remain audited."""
    ledger = tmp_path / "field_names.tsv"
    ledger.write_text(
        "owner\tat\tkind\told\tnew\tguard\treason\tref\tsource\tnote\n"
        "ArchetypeProperties\t2025.11\trename\tLegacyNovField\tNovField\t\t\t"
        "#2825\tschema 2025.11.20\t\n"
        "ModelPhysics\t2026.5\trename\tnetradiationmethod\tnet_radiation_method\t\t\t"
        "#1256\ttable\t\n",
        encoding="utf-8",
    )
    rust_reg = tmp_path / "field_renames.rs"
    rust_reg.write_text(
        "pub const FIELD_RENAMES: &[(&str, &str)] = &[\n"
        '    ("net_radiation_method", "netradiationmethod"),\n'
        "];\n"
        "pub const FIELD_COMPAT_ALIASES: &[(&str, &str)] = &[\n"
        "];\n"
        "pub const PHYSICS_FAMILIES_RS: &[(&str, &[(&str, FamilyCodes)])] = &[\n"
        '    ("net_radiation", &[("obs", &[0])]),\n'
        "];\n",
        encoding="utf-8",
    )
    py_families = tmp_path / "physics_families.py"
    py_families.write_text(
        "PHYSICS_FAMILIES: dict[str, dict[str, frozenset[int]]] = {\n"
        '    "net_radiation": {\n'
        '        "obs": frozenset({0}),\n'
        "    },\n"
        "}\n",
        encoding="utf-8",
    )
    args = _cli_args(
        ledger=ledger,
        rust_registry=rust_reg,
        python_families=py_families,
        rust_root=tmp_path,
    )

    assert check_rust_yaml_aliases.main(args) == 0, capsys.readouterr().err
    out = capsys.readouterr().out
    assert "1 roots / 1 effective (new, old) alias pairs match" in out

    # Dropping the post-2026.4 Rust entry still fails the audit.
    rust_reg.write_text(
        "pub const FIELD_RENAMES: &[(&str, &str)] = &[];\n"
        "pub const FIELD_COMPAT_ALIASES: &[(&str, &str)] = &[];\n"
        "pub const PHYSICS_FAMILIES_RS: &[(&str, &[(&str, FamilyCodes)])] = &[\n"
        '    ("net_radiation", &[("obs", &[0])]),\n'
        "];\n",
        encoding="utf-8",
    )
    rc_missing = check_rust_yaml_aliases.main(args)
    assert rc_missing == 1
    assert "net_radiation_method" in capsys.readouterr().err
