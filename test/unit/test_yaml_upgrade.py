"""
Tests for `supy.util.converter.yaml_upgrade` and the unified
`suews-convert` CLI (#1304).

Covers:
  * auto-detect path: no `-f/--from`, source schema read from the file
  * explicit-override path: `-f/--from` supplied, disagreement warning
  * missing-signature path: no schema_version in file, no `-f/--from` -> error
  * round-trip: upgrade then parse under the current validator
  * CLI wiring: `suews-convert` auto-dispatches YAML input to the upgrader
    via the shared `-i/-o/-f` flag set.
"""

from copy import deepcopy
from importlib.resources import files
import json
from pathlib import Path

from click.testing import CliRunner
import pytest
import yaml

from supy.cmd.table_converter import convert_table_cmd
from supy.data_model.configuration import CURRENT_SCHEMA_VERSION
from supy.data_model.configuration.frozen_schema import matching_releases
from supy.data_model.configuration.migration import SchemaMigrator
from supy.data_model.configuration.version import SCHEMA_VERSIONS
from supy.data_model.core.config import SUEWSConfig
from supy.data_model.core.field_names import bridge_renames
from supy.util.converter import yaml_upgrade
from supy.util.converter.yaml_upgrade import (
    YamlUpgradeError,
    to_current_schema,
    upgrade_soil_observation,
    upgrade_yaml,
)

CO2PARAMS_RENAMES = bridge_renames("CO2Params", own_only=True)

pytestmark = [pytest.mark.unit, pytest.mark.contract("C-MIGRATE")]

REPO_ROOT = Path(__file__).resolve().parent.parent.parent
RELEASE_FIXTURE = (
    REPO_ROOT / "test" / "fixtures" / "release_configs" / "2026.4.3.yml"
)
PRE_DRIFT_FIXTURE = (
    REPO_ROOT / "test" / "fixtures" / "release_configs" / "2026.1.28.yml"
)


@pytest.fixture(scope="session")
def _warmed_frozen_schema_validators() -> None:
    """Compile frozen release matchers once per worker in setup, not in a test's call phase."""
    matching_releases({}, None)


@pytest.fixture
def release_yaml(tmp_path: Path) -> Path:
    """Copy the vendored 2026.4.3 fixture into a writable scratch location."""
    destination = tmp_path / "source.yml"
    destination.write_text(RELEASE_FIXTURE.read_text(encoding="utf-8"), encoding="utf-8")
    return destination


@pytest.fixture
def signed_yaml(tmp_path: Path, sample_yaml_path: Path) -> Path:
    """Use the shipped current schema, without relabelling historical inputs."""
    target = tmp_path / "signed.yml"
    target.write_text(sample_yaml_path.read_text(encoding="utf-8"), encoding="utf-8")
    return target


@pytest.mark.cfg
def test_dev9_upgrade_preserves_storage_capacity_inputs(sample_yaml_path, tmp_path):
    payload = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    payload["schema_version"] = "2026.6.dev9"
    surfaces = payload["sites"][0]["properties"]["land_cover"]
    paved = surfaces["paved"]["storage_drain_params"]
    paved["store_max"] = {"value": 0.48, "ref": {"desc": "Maximum source"}}
    paved["store_cap"] = {"value": 2.0, "ref": {"desc": "Capacity source"}}
    surfaces["bldgs"]["storage_drain_params"]["store_cap"] = 0.0
    del surfaces["grass"]["storage_drain_params"]["store_cap"]
    source = tmp_path / "old.yml"
    output = tmp_path / "upgraded.yml"
    source.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")

    upgrade_yaml(source, output)

    payload["schema_version"] = CURRENT_SCHEMA_VERSION
    assert yaml.safe_load(output.read_text(encoding="utf-8")) == payload


@pytest.mark.cfg
def test_dev5_upgrade_keeps_provisional_output_switch_off(
    sample_yaml_path: Path, tmp_path: Path
):
    """The dev6 stamp preserves content and leaves provisional groups opt-in."""
    payload = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    payload["schema_version"] = "2026.6.dev5"
    payload["model"]["control"]["output"] = {"format": "txt", "groups": ["BEERS"]}
    source = tmp_path / "dev5.yml"
    output = tmp_path / "dev6.yml"
    source.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")

    upgrade_yaml(input_path=source, output_path=output)

    migrated = yaml.safe_load(output.read_text(encoding="utf-8"))
    assert migrated.pop("schema_version") == CURRENT_SCHEMA_VERSION
    payload.pop("schema_version")
    assert migrated == payload
    with pytest.warns(UserWarning, match="names provisional group"):
        config = SUEWSConfig.from_yaml(str(output))
    assert config.model.control.output.include_provisional is False


@pytest.mark.parametrize("explicit_controls", [False, True])
def test_dev3_stebbs_controls_upgrade_preserves_content(
    sample_yaml_path: Path, tmp_path: Path, explicit_controls: bool
):
    """Upgrade older YAMLs without losing values or requiring new controls."""
    payload = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    payload["schema_version"] = "2026.6.dev3"
    controls = {
        "internal_shading": 2,
        "reduction_factor_shading": 0.4,
        "temperature_threshold_shading": 24.0,
        "radiation_threshold_shading": 200.0,
        "destination_waste_heat": 1,
        "fraction_convective_heating": 0.6,
    }
    stebbs = payload["sites"][0]["properties"]["stebbs"]
    for name, value in controls.items():
        if explicit_controls:
            stebbs[name] = {"value": value}
        else:
            stebbs.pop(name, None)
    source = tmp_path / "dev3.yml"
    output = tmp_path / "dev4.yml"
    source.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")

    upgrade_yaml(input_path=source, output_path=output)

    migrated = yaml.safe_load(output.read_text(encoding="utf-8"))
    assert migrated.pop("schema_version") == CURRENT_SCHEMA_VERSION
    payload.pop("schema_version")
    assert migrated == payload
    config = SUEWSConfig.from_yaml(str(output))
    expected = controls if explicit_controls else {
        "internal_shading": 0,
        "reduction_factor_shading": None,
        "temperature_threshold_shading": None,
        "radiation_threshold_shading": None,
        "destination_waste_heat": 0,
        "fraction_convective_heating": 1.0,
    }
    for name, value in expected.items():
        assert getattr(config.sites[0].properties.stebbs, name) == pytest.approx(value)


@pytest.mark.cfg
class TestYamlUpgradeModule:
    """Behaviour of `upgrade_yaml` at the Python-API level."""

    def test_auto_detect_uses_schema_version_field(
        self, signed_yaml: Path, tmp_path: Path, capsys
    ):
        """With a signed YAML, auto-detect should read the field, not prompt."""
        # ARRANGE
        out = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(input_path=signed_yaml, output_path=out)

        # ASSERT
        captured = capsys.readouterr().err
        assert f"Detected schema version from file: {CURRENT_SCHEMA_VERSION}" in captured
        assert out.exists()
        reloaded = yaml.safe_load(out.read_text(encoding="utf-8"))
        assert reloaded["schema_version"] == CURRENT_SCHEMA_VERSION

    # The upgrade handler carries pre-rename spellings by design.
    @pytest.mark.filterwarnings("default::DeprecationWarning:supy")
    def test_upgraded_yaml_parses_under_current_validator(
        self, signed_yaml: Path, tmp_path: Path
    ):
        """Upgraded output must survive SUEWSConfig.from_yaml."""
        # ARRANGE
        out = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(input_path=signed_yaml, output_path=out)

        # ASSERT
        reloaded = SUEWSConfig.from_yaml(str(out))
        assert reloaded.name is not None

    def test_dev2_co2params_renames_preserve_all_values(self, tmp_path: Path, capsys):
        """The dev2 -> dev3 handler must migrate every gh#1688 field."""
        legacy_co2 = {
            "co2pointsource": {"value": 4.0},
            "ef_umolco2perj": {"value": 1.159},
            "enef_v_jkm": {"value": 4.1e6},
            "fcef_v_kgkm": {"working_day": 0.285, "holiday": 0.275},
            "frfossilfuel_heat": {"value": 0.7},
            "frfossilfuel_nonheat": {"value": 0.3},
            "maxfcmetab": {"value": 280.0},
            "maxqfmetab": {"value": 175.0},
            "minfcmetab": {"value": 120.0},
            "minqfmetab": {"value": 75.0},
            "trafficrate": {"working_day": 0.02, "holiday": 0.01},
            "trafficunits": {"value": 1.0},
            "traffprof_24hr": {"working_day": {"1": 0.5}},
            "humactivity_24hr": {"holiday": {"24": 1.0}},
            "ref": {"desc": "unchanged"},
        }
        payload = {
            "schema_version": "2026.6.dev2",
            "sites": [{"properties": {"anthropogenic_emissions": {"co2": legacy_co2}}}],
        }
        source = tmp_path / "dev2.yml"
        output = tmp_path / "dev3.yml"
        source.write_text(yaml.safe_dump(payload, sort_keys=False), encoding="utf-8")

        upgrade_yaml(input_path=source, output_path=output)

        migrated = yaml.safe_load(output.read_text(encoding="utf-8"))
        migrated_co2 = migrated["sites"][0]["properties"]["anthropogenic_emissions"][
            "co2"
        ]
        for old_name, new_name in CO2PARAMS_RENAMES.items():
            assert old_name not in migrated_co2
            assert migrated_co2[new_name] == legacy_co2[old_name]
        assert migrated_co2["ref"] == legacy_co2["ref"]
        assert migrated["schema_version"] == CURRENT_SCHEMA_VERSION

        log = capsys.readouterr().err
        for old_name, new_name in CO2PARAMS_RENAMES.items():
            assert f"renamed {old_name!r} -> {new_name!r}" in log

    def test_explicit_override_respected(
        self, signed_yaml: Path, tmp_path: Path, capsys
    ):
        """When `from_ver` is supplied, the CLI should log it was used."""
        # ARRANGE
        out = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(
            input_path=signed_yaml,
            output_path=out,
            from_ver=CURRENT_SCHEMA_VERSION,
        )

        # ASSERT
        captured = capsys.readouterr().err
        assert f"Using user-supplied --from={CURRENT_SCHEMA_VERSION}" in captured

    def test_explicit_override_warns_on_disagreement(
        self, signed_yaml: Path, tmp_path: Path, capsys
    ):
        """Disagreement between `--from-ver` and file signature -> warn."""
        # ARRANGE
        out = tmp_path / "upgraded.yml"

        # ACT
        # `2026.4.3` resolves to the current schema via _PACKAGE_TO_SCHEMA;
        # mutate the signature to '9.9' to force disagreement.
        cfg = yaml.safe_load(signed_yaml.read_text(encoding="utf-8"))
        cfg["schema_version"] = "9.9"
        signed_yaml.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")

        # The override (CURRENT) will clash with '9.9' in the file.
        with pytest.raises(YamlUpgradeError):
            # source schema stays at CURRENT, target is CURRENT -> no handler
            # needed; but disagreement warning should still fire first.
            upgrade_yaml(
                input_path=signed_yaml,
                output_path=out,
                from_ver="unknown-release",
            )

        captured = capsys.readouterr().err
        assert "WARNING" in captured
        assert "disagrees with file signature 9.9" in captured

    def test_raises_on_old_and_new_key_conflict(self, tmp_path: Path):
        """Upgrade should not silently drop one side of an old/new key clash."""
        source = tmp_path / "conflict.yml"
        target = tmp_path / "upgraded.yml"
        payload = {
            "schema_version": "2026.4",
            "model": {
                "physics": {
                    "snowuse": {"value": 0},
                    "snow_use": {"value": "enabled"},
                }
            },
        }
        source.write_text(
            yaml.safe_dump(payload, sort_keys=False),
            encoding="utf-8",
        )

        with pytest.raises(YamlUpgradeError, match=r"(?=.*'snowuse')(?=.*'snow_use')^More than one spelling of a field"):
            upgrade_yaml(input_path=source, output_path=target)

    @pytest.mark.parametrize(
        "flat_key",
        ["capacitance", "outer_cap_fraction", "rcmethod", "rc_method"],
    )
    def test_raises_on_nested_and_flat_stebbs_physics_conflict(
        self,
        tmp_path: Path,
        flat_key: str,
    ):
        """Upgrade should match runtime/Rust by rejecting ambiguous STEBBS forms."""
        source = tmp_path / "mixed-stebbs.yml"
        target = tmp_path / "upgraded.yml"
        payload = {
            # 2026.4 is the nearest real pre-fold schema; the
            # (2026.4 -> 2026.5) handler runs the STEBBS physics fold that
            # rejects a flat switch beside the nested stebbs object.
            "schema_version": "2026.4",
            "model": {
                "physics": {
                    "stebbs": {
                        "enabled": {"value": True},
                        "capacitance": {"value": "provided"},
                    },
                    flat_key: {"value": 0},
                }
            },
        }
        source.write_text(
            yaml.safe_dump(payload, sort_keys=False),
            encoding="utf-8",
        )

        with pytest.raises(YamlUpgradeError, match="flat STEBBS physics switches"):
            upgrade_yaml(input_path=source, output_path=target)

    @pytest.mark.parametrize("schema_version", ["2026.4"])
    @pytest.mark.parametrize(
        "left,right",
        [
            ("capacitance", "outer_cap_fraction"),
            ("outer_cap_fraction", "rcmethod"),
            ("rcmethod", "rc_method"),
            ("setpoint", "setpointmethod"),
        ],
    )
    def test_raises_on_duplicate_nested_stebbs_leaf_aliases(
        self,
        tmp_path: Path,
        schema_version: str,
        left: str,
        right: str,
    ):
        """Upgrade should reject aliases duplicated inside nested ``stebbs``."""
        source = tmp_path / "duplicate-nested-stebbs-leaves.yml"
        target = tmp_path / "upgraded.yml"
        payload = {
            "schema_version": schema_version,
            "model": {
                "physics": {
                    "stebbs": {
                        "enabled": {"value": True},
                        left: {"value": 1},
                        right: {"value": 2},
                    }
                }
            },
        }
        source.write_text(
            yaml.safe_dump(payload, sort_keys=False),
            encoding="utf-8",
        )

        # Either the nested-leaf collision is caught by the STEBBS fold, or
        # a fused/snake legacy pair (e.g. rcmethod/rc_method) is caught one
        # stage earlier by the Category 1 rename conflict guard. Both reject
        # the ambiguous input rather than silently resolving it.
        with pytest.raises(
            YamlUpgradeError,
            match=r"Multiple nested STEBBS|Both '\w+' \(deprecated\)",
        ):
            upgrade_yaml(input_path=source, output_path=target)

    @pytest.mark.parametrize(
        "schema_version",
        ["2026.4"],
    )
    @pytest.mark.parametrize(
        "left,right",
        [
            ("outer_cap_fraction", "rcmethod"),
            ("outer_cap_fraction", "rc_method"),
            ("capacitance", "rcmethod"),
            ("setpoint", "setpointmethod"),
        ],
    )
    def test_raises_on_duplicate_flat_stebbs_leaf_aliases(
        self,
        tmp_path: Path,
        schema_version: str,
        left: str,
        right: str,
    ):
        """Upgrade should reject flat aliases that target the same nested leaf."""
        source = tmp_path / "duplicate-stebbs-leaves.yml"
        target = tmp_path / "upgraded.yml"
        payload = {
            "schema_version": schema_version,
            "model": {
                "physics": {
                    "stebbs": {"value": 1},
                    left: {"value": 1},
                    right: {"value": 2},
                }
            },
        }
        source.write_text(
            yaml.safe_dump(payload, sort_keys=False),
            encoding="utf-8",
        )

        from supy.util.converter.yaml_upgrade import YamlSpellingClashError

        with pytest.raises(YamlSpellingClashError) as excinfo:
            upgrade_yaml(input_path=source, output_path=target)
        assert excinfo.value.location == "model.physics"
        assert left in str(excinfo.value)
        assert right in str(excinfo.value)

    @pytest.mark.parametrize("schema_version", ["2026.4"])
    def test_raises_on_duplicate_stebbs_master_aliases(
        self,
        tmp_path: Path,
        schema_version: str,
    ):
        """Upgrade should reject multiple spellings of the STEBBS master toggle."""
        from supy.util.converter.yaml_upgrade import YamlSpellingClashError

        source = tmp_path / "duplicate-stebbs-master.yml"
        target = tmp_path / "upgraded.yml"
        payload = {
            "schema_version": schema_version,
            "model": {
                "physics": {
                    "stebbsmethod": {"value": 0},
                    "stebbs_method": {"value": 1},
                }
            },
        }
        source.write_text(
            yaml.safe_dump(payload, sort_keys=False),
            encoding="utf-8",
        )

        with pytest.raises(YamlSpellingClashError) as excinfo:
            upgrade_yaml(input_path=source, output_path=target)
        assert excinfo.value.location == "model.physics"
        assert "stebbs_method" in str(excinfo.value)
        assert "stebbsmethod" in str(excinfo.value)

    @pytest.mark.parametrize("schema_version", ["2026.4"])
    def test_raises_on_stebbs_master_alias_beside_canonical_key(
        self,
        tmp_path: Path,
        schema_version: str,
    ):
        """Upgrade should reject canonical ``stebbs`` plus a master alias."""
        from supy.util.converter.yaml_upgrade import YamlSpellingClashError

        source = tmp_path / "mixed-stebbs-master.yml"
        target = tmp_path / "upgraded.yml"
        payload = {
            "schema_version": schema_version,
            "model": {
                "physics": {
                    "stebbs": {"value": 0},
                    "stebbs_method": {"value": 1},
                }
            },
        }
        source.write_text(
            yaml.safe_dump(payload, sort_keys=False),
            encoding="utf-8",
        )

        with pytest.raises(YamlSpellingClashError) as excinfo:
            upgrade_yaml(input_path=source, output_path=target)
        assert excinfo.value.location == "model.physics"
        assert "stebbs" in str(excinfo.value)
        assert "stebbs_method" in str(excinfo.value)

    @pytest.mark.parametrize(
        "schema_version,master_key",
        [
            ("2026.4", "stebbsmethod"),
            ("2026.4", "stebbs_method"),
        ],
    )
    def test_single_legacy_stebbs_master_alias_folds(
        self,
        tmp_path: Path,
        schema_version: str,
        master_key: str,
    ):
        """Upgrade should still accept one legacy spelling of the master toggle."""
        source = tmp_path / "single-stebbs-master.yml"
        target = tmp_path / "upgraded.yml"
        payload = {
            "schema_version": schema_version,
            "model": {"physics": {master_key: {"value": 2}}},
        }
        source.write_text(
            yaml.safe_dump(payload, sort_keys=False),
            encoding="utf-8",
        )

        upgrade_yaml(input_path=source, output_path=target)

        reloaded = yaml.safe_load(target.read_text(encoding="utf-8"))
        stebbs = reloaded["model"]["physics"]["stebbs"]
        assert stebbs["enabled"]["value"] is True
        assert "parameters" not in stebbs
        assert "parameter_source" not in stebbs
        assert master_key not in reloaded["model"]["physics"]

    @pytest.mark.usefixtures("_warmed_frozen_schema_validators")
    def test_missing_signature_raises_error_message_points_at_from_flag(
        self, release_yaml: Path, tmp_path: Path
    ):
        """The error when no signature is present must point at the `-f` flag."""
        # ARRANGE
        cfg = yaml.safe_load(release_yaml.read_text(encoding="utf-8"))
        for key in ("schema_version", "version", "config_version"):
            cfg.pop(key, None)
        cfg["unknown_section"] = True
        release_yaml.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
        out = tmp_path / "upgraded.yml"

        # ACT / ASSERT
        with pytest.raises(YamlUpgradeError) as excinfo:
            upgrade_yaml(input_path=release_yaml, output_path=out)
        assert "-f <release tag>" in str(excinfo.value)

    @staticmethod
    @pytest.mark.usefixtures("_warmed_frozen_schema_validators")
    def test_missing_signature_resolved_by_content(
        release_yaml: Path, tmp_path: Path
    ):
        """An unlabelled release sample selects its unique frozen shape."""
        # ARRANGE: strip any version hints from the fixture
        cfg = yaml.safe_load(release_yaml.read_text(encoding="utf-8"))
        for key in ("schema_version", "version", "config_version"):
            cfg.pop(key, None)
        release_yaml.write_text(yaml.safe_dump(cfg, sort_keys=False), encoding="utf-8")
        out = tmp_path / "upgraded.yml"

        # ACT / ASSERT
        upgrade_yaml(input_path=release_yaml, output_path=out)
        assert yaml.safe_load(out.read_text(encoding="utf-8"))["schema_version"] == CURRENT_SCHEMA_VERSION


@pytest.mark.cfg
class TestSuewsConvertYamlPath:
    """Unified `suews-convert` CLI routing for YAML inputs."""

    def test_help_describes_yaml_input(self):
        """Root `suews-convert --help` must advertise the YAML upgrade path."""
        # ARRANGE / ACT
        runner = CliRunner()
        result = runner.invoke(convert_table_cmd, ["--help"])

        # ASSERT
        assert result.exit_code == 0
        assert ".yml" in result.output
        assert "YAML" in result.output or "cross-release" in result.output

    @pytest.mark.filterwarnings("default::DeprecationWarning:supy")
    def test_yaml_input_end_to_end(self, signed_yaml: Path, tmp_path: Path):
        """`suews-convert -i old.yml -o new.yml` routes via `upgrade_yaml`."""
        # ARRANGE
        out = tmp_path / "upgraded.yml"
        runner = CliRunner()

        # ACT
        result = runner.invoke(
            convert_table_cmd,
            [
                "--input",
                str(signed_yaml),
                "--output",
                str(out),
            ],
        )

        # ASSERT
        assert result.exit_code == 0, result.output
        assert out.exists()
        SUEWSConfig.from_yaml(str(out))  # must still parse

    def test_yaml_input_json_format_emits_envelope(
        self, signed_yaml: Path, tmp_path: Path
    ):
        """`suews convert --format json` emits a parseable envelope.

        The `upgrade_yaml` helper writes progress lines to stderr via its
        `_log()` helper. We assert that stdout alone is a clean envelope —
        which is what real users see when piping `suews convert --format
        json | jq`. Click <8.3 defaults to mixing the two
        streams in `CliRunner.invoke().stdout`; pass `mix_stderr=False`
        explicitly to get genuine separation, falling back gracefully on
        Click >=8.3 where the kwarg has been removed because the streams
        are always separate.
        """
        # ARRANGE
        out = tmp_path / "upgraded.yml"
        try:
            runner = CliRunner(mix_stderr=False)
        except TypeError:
            runner = CliRunner()

        # ACT
        result = runner.invoke(
            convert_table_cmd,
            [
                "--input",
                str(signed_yaml),
                "--output",
                str(out),
                "--format",
                "json",
            ],
        )

        # ASSERT
        assert result.exit_code == 0, result.output
        envelope = json.loads(result.stdout)
        assert envelope["status"] == "success"
        assert envelope["data"]["input_type"] == "yaml"
        assert envelope["data"]["output"] == str(out)
        assert envelope["data"]["output_exists"] is True
        assert out.exists()

    def test_yaml_input_with_explicit_from(self, tmp_path: Path):
        """`suews-convert -f <release-tag>` drives the upgrade path for YAML."""
        # ARRANGE
        assert PRE_DRIFT_FIXTURE.exists()
        out = tmp_path / "upgraded.yml"
        runner = CliRunner()

        # ACT
        result = runner.invoke(
            convert_table_cmd,
            [
                "--input",
                str(PRE_DRIFT_FIXTURE),
                "--output",
                str(out),
                "--from",
                "2026.1.28",
            ],
        )

        # ASSERT
        assert result.exit_code == 0, result.output
        SUEWSConfig.from_yaml(str(out))

    def test_bare_invocation_shows_help(self):
        """`suews-convert` with no flags should exit cleanly showing help."""
        # ARRANGE / ACT
        runner = CliRunner()
        result = runner.invoke(convert_table_cmd, [])

        # ASSERT: the command prints help and exits 0 when no flags are given.
        assert result.exit_code == 0
        assert "-i" in result.output
        assert ".yml" in result.output


@pytest.mark.cfg
class TestIdentityPathReleaseTags:
    """`-f <release-tag>` must resolve for every post-split identity-path fixture.

    Regression for the bug where release tag `2026.4.3` was missing from
    `_PACKAGE_TO_SCHEMA`: passing it through `-f` bypasses auto-detect, so
    the resolver returned the raw tag and the registry lookup failed
    with a "no handler registered" error. Older release tags
    (`2025.10.15`, `2025.11.20`) are covered by
    `TestPre2026_1ReleaseTagMigration` because they need real cleanup.
    """

    @pytest.mark.parametrize(
        "release_tag",
        ["2026.4.3"],
    )
    def test_identity_release_tag_upgrades_cleanly(
        self, release_tag: str, tmp_path: Path
    ):
        """Each identity-path release tag must map to the current schema."""
        # ARRANGE
        fixture = (
            REPO_ROOT
            / "test"
            / "fixtures"
            / "release_configs"
            / f"{release_tag}.yml"
        )
        assert fixture.exists(), fixture
        upgraded = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(
            input_path=fixture,
            output_path=upgraded,
            from_ver=release_tag,
        )

        # ASSERT
        payload = yaml.safe_load(upgraded.read_text(encoding="utf-8"))
        assert payload["schema_version"] == CURRENT_SCHEMA_VERSION
        SUEWSConfig.from_yaml(str(upgraded))


@pytest.mark.cfg
class TestPre2026_1ReleaseTagMigration:
    """Handler behaviour for 2025.10.15 / 2025.11.20 release YAMLs.

    Both releases predate the Nov 2025 STEBBS clean-up that renamed
    `Wallx1`/`Roofx1` to `*OuterCapFrac` and removed
    `DHWVesselEmissivity`, as well as the later #1240 / #1242 / #1261
    schema deltas. Before this was wired up, those tags were mapped
    straight to `CURRENT_SCHEMA_VERSION` and the deprecated fields were
    silently dropped by Pydantic `extra="ignore"` on `StebbsProperties`.
    """

    @pytest.mark.parametrize(
        "release_tag", ["2025.10.15", "2025.11.20"]
    )
    def test_pre_2026_1_release_migrates_stebbs_renames(
        self, release_tag: str, tmp_path: Path
    ):
        """Wallx1/Roofx1 -> *OuterCapFrac rename must survive the upgrade."""
        # ARRANGE
        fixture = (
            REPO_ROOT
            / "test"
            / "fixtures"
            / "release_configs"
            / f"{release_tag}.yml"
        )
        assert fixture.exists(), fixture
        source_text = fixture.read_text(encoding="utf-8")
        upgraded = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(
            input_path=fixture,
            output_path=upgraded,
            from_ver=release_tag,
        )

        # ASSERT: stamped version and rename propagated, with the stale
        # source key gone.
        payload = yaml.safe_load(upgraded.read_text(encoding="utf-8"))
        assert payload["schema_version"] == CURRENT_SCHEMA_VERSION
        arch = payload["sites"][0]["properties"]["building_archetype"]
        stebbs = payload["sites"][0]["properties"]["stebbs"]
        if "Wallx1" in source_text:
            assert "Wallx1" not in arch
            # dev6 -> dev7 (Rule 2 reorder): wall_outer_heat_capacity_fraction
            # -> fraction_heat_capacity_wall_external (fraction_* category prefix
            # leads for non-physical fields).
            assert "fraction_heat_capacity_wall_external" in arch
        if "Roofx1" in source_text:
            assert "Roofx1" not in arch
            assert "fraction_heat_capacity_roof_external" in arch
        # DHWVesselEmissivity was removed during the Nov 2025 clean-up.
        assert "DHWVesselEmissivity" not in stebbs
        # The volume bounds were removed in #1242.
        assert "MinimumVolumeOfDHWinUse" not in stebbs
        assert "MaximumVolumeOfDHWinUse" not in stebbs

    @pytest.mark.parametrize(
        "release_tag", ["2025.10.15", "2025.11.20"]
    )
    def test_pre_2026_1_release_upgrades_and_validates(
        self, release_tag: str, tmp_path: Path
    ):
        """Upgrader output for older releases must parse under the current validator."""
        # ARRANGE
        fixture = (
            REPO_ROOT
            / "test"
            / "fixtures"
            / "release_configs"
            / f"{release_tag}.yml"
        )
        upgraded = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(
            input_path=fixture,
            output_path=upgraded,
            from_ver=release_tag,
        )

        # ASSERT
        SUEWSConfig.from_yaml(str(upgraded))

    @pytest.mark.parametrize(
        "release_tag", ["2025.10.15", "2025.11.20"]
    )
    def test_scalar_only_release_keeps_setpoint_constant(
        self, release_tag: str, tmp_path: Path
    ):
        """Scalar-only YAMLs (2025.10.15 / 2025.11.20, no *Profile siblings)
        must not be flipped to setpointmethod=SCHEDULED; otherwise Phase B
        validation nulls the scalars and heating/cooling fall back to off
        defaults (gh#1304).
        """
        # ARRANGE
        fixture = (
            REPO_ROOT
            / "test"
            / "fixtures"
            / "release_configs"
            / f"{release_tag}.yml"
        )
        upgraded = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(
            input_path=fixture,
            output_path=upgraded,
            from_ver=release_tag,
        )

        # ASSERT: scalar setpoints preserved, no *Profile synthesised,
        # setpointmethod NOT forced to SCHEDULED (stays at its default of
        # CONSTANT=0 so the user's scalars drive the run).
        payload = yaml.safe_load(upgraded.read_text(encoding="utf-8"))
        arch = payload["sites"][0]["properties"]["building_archetype"]
        assert isinstance(arch.get("setpoint_temperature_heating_air"), dict)
        assert arch["setpoint_temperature_heating_air"].get("value") is not None
        assert isinstance(arch.get("setpoint_temperature_cooling_air"), dict)
        assert arch["setpoint_temperature_cooling_air"].get("value") is not None
        assert "profile_setpoint_temperature_heating_air" not in arch
        assert "profile_setpoint_temperature_cooling_air" not in arch
        physics = payload.get("model", {}).get("physics", {})
        # gh#1456: setpoint method now lives under model.physics.stebbs.setpoint.
        stebbs_phys = physics.get("stebbs", {})
        setpointmethod = stebbs_phys.get("setpoint") if isinstance(stebbs_phys, dict) else None
        # Either absent (use enum default CONSTANT=0) or explicitly 0/1.
        if setpointmethod is not None:
            value = (
                setpointmethod.get("value")
                if isinstance(setpointmethod, dict)
                else setpointmethod
            )
            assert value in (0, 1), (
                f"setpointmethod must not be flipped to SCHEDULED=2 for "
                f"scalar-only {release_tag} YAMLs; got {value!r}"
            )


@pytest.mark.cfg
class TestPreSetpointSplitMigration:
    """Handler behaviour for the gh#1261 STEBBS setpoint split (release 2026.1.28)."""

    def test_pre_drift_fixture_upgrades_to_current_schema(self, tmp_path: Path):
        """The vendored 2026.1.28 fixture must upgrade cleanly under the handler."""
        # ARRANGE
        assert PRE_DRIFT_FIXTURE.exists(), PRE_DRIFT_FIXTURE
        upgraded = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(
            input_path=PRE_DRIFT_FIXTURE,
            output_path=upgraded,
            from_ver="2026.1.28",
        )

        # ASSERT: stamped schema version + renamed profile fields present
        payload = yaml.safe_load(upgraded.read_text(encoding="utf-8"))
        assert payload["schema_version"] == CURRENT_SCHEMA_VERSION
        arch = payload["sites"][0]["properties"]["building_archetype"]
        stebbs = payload["sites"][0]["properties"]["stebbs"]
        assert "profile_setpoint_temperature_heating_air" in arch
        assert "profile_setpoint_temperature_cooling_air" in arch
        assert isinstance(arch["setpoint_temperature_heating_air"], dict)
        assert "value" in arch["setpoint_temperature_heating_air"]
        # Profile intent is preserved by defaulting setpoint to "scheduled"
        # (key was renamed from fused `setpointmethod` to `setpoint` in #1321;
        # gh#1456 then folded it under model.physics.stebbs.setpoint)
        assert payload["model"]["physics"]["stebbs"]["setpoint"] == "scheduled"
        # #1240 rename lives under the stebbs sub-tree, not building_archetype.
        assert "DeepSoilTemperature" not in stebbs
        # #2932 then moved the field to properties.
        assert "temperature_air_annual_mean" not in stebbs
        assert "temperature_air_annual_mean" in payload["sites"][0]["properties"]
        # #1242 drop: DHW volume bounds removed from the schema entirely.
        assert "MinimumVolumeOfDHWinUse" not in stebbs
        assert "MaximumVolumeOfDHWinUse" not in stebbs

    def test_upgraded_pre_drift_fixture_validates(self, tmp_path: Path):
        """Running the handler's output through SUEWSConfig.from_yaml must succeed."""
        # ARRANGE
        upgraded = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(
            input_path=PRE_DRIFT_FIXTURE,
            output_path=upgraded,
            from_ver="2026.1.28",
        )

        # ASSERT
        SUEWSConfig.from_yaml(str(upgraded))


@pytest.mark.cfg
class TestNoSilentFieldDrops:
    """Every STEBBS field in a source release fixture must be accounted for.

    `StebbsProperties` sets no `extra=` on its Pydantic config, so the
    default `extra="ignore"` policy silently swallows unknown fields.
    Without this guard, a new schema rename/removal on master would slip
    through the upgrade path and users would see their values vanish with
    no log trace. For each vendored pre-drift fixture, assert every
    stebbs-scoped key from the source either survives to the upgraded
    output or is explicitly logged as renamed/dropped.
    """

    @pytest.mark.parametrize(
        "release_tag", ["2025.10.15", "2025.11.20", "2026.1.28"]
    )
    def test_every_stebbs_key_is_either_preserved_renamed_or_logged(
        self,
        release_tag: str,
        tmp_path: Path,
        capsys: pytest.CaptureFixture[str],
    ):
        # ARRANGE
        fixture = (
            REPO_ROOT
            / "test"
            / "fixtures"
            / "release_configs"
            / f"{release_tag}.yml"
        )
        source = yaml.safe_load(fixture.read_text(encoding="utf-8"))
        source_stebbs_keys: set[str] = set()
        for site in source.get("sites", []):
            for section in ("building_archetype", "stebbs"):
                container = site.get("properties", {}).get(section, {}) or {}
                source_stebbs_keys.update(container.keys())

        upgraded = tmp_path / "upgraded.yml"

        # ACT
        upgrade_yaml(
            input_path=fixture,
            output_path=upgraded,
            from_ver=release_tag,
        )
        captured = capsys.readouterr()
        log = captured.err

        upgraded_payload = yaml.safe_load(upgraded.read_text(encoding="utf-8"))
        upgraded_keys: set[str] = set()
        for site in upgraded_payload.get("sites", []):
            for section in ("building_archetype", "stebbs"):
                container = site.get("properties", {}).get(section, {}) or {}
                upgraded_keys.update(container.keys())

        # ASSERT: each source key is preserved, appears in a rename log,
        # or appears in a drop log. Anything else indicates a silent drop
        # via Pydantic extra="ignore" and needs a new handler entry.
        missing_without_log: list[str] = []
        for key in source_stebbs_keys:
            if key in upgraded_keys:
                continue
            if f"renamed {key!r}" in log:
                continue
            if f"dropped {key!r}" in log:
                continue
            if f"split {key!r}" in log:
                continue
            missing_without_log.append(key)

        assert not missing_without_log, (
            f"Fields removed from upgraded YAML without a migration log entry: "
            f"{sorted(missing_without_log)}. Add a handler delta in "
            f"src/supy/util/converter/yaml_upgrade.py."
        )


def test_forcing_file_string_migrates_to_forcing_subobject():
    """gh#1372: forcing_file: 'x.txt' -> forcing: {file: 'x.txt'}."""
    from supy.util.converter.yaml_upgrade import _apply_forcing_subobject_restructure

    cfg = {
        "schema_version": "2026.5.dev6",
        "model": {"control": {"forcing_file": "forcing.txt"}},
    }
    out = _apply_forcing_subobject_restructure(cfg)
    assert "forcing_file" not in out["model"]["control"]
    assert out["model"]["control"]["forcing"] == {"file": "forcing.txt"}


def test_forcing_file_refvalue_migrates_to_forcing_subobject():
    """RefValue-wrapped forcing_file ({value: ...}) is preserved under .file."""
    from supy.util.converter.yaml_upgrade import _apply_forcing_subobject_restructure

    cfg = {
        "schema_version": "2026.5.dev6",
        "model": {"control": {"forcing_file": {"value": "forcing.txt"}}},
    }
    out = _apply_forcing_subobject_restructure(cfg)
    assert out["model"]["control"]["forcing"] == {"file": {"value": "forcing.txt"}}


def test_forcing_file_list_migrates_to_forcing_subobject():
    """List-of-paths forcing_file is preserved under .file."""
    from supy.util.converter.yaml_upgrade import _apply_forcing_subobject_restructure

    cfg = {
        "schema_version": "2026.5.dev6",
        "model": {"control": {"forcing_file": ["a.txt", "b.txt"]}},
    }
    out = _apply_forcing_subobject_restructure(cfg)
    assert out["model"]["control"]["forcing"] == {"file": ["a.txt", "b.txt"]}


def test_forcing_both_keys_are_refused():
    """If both ``forcing_file`` and ``forcing.file`` exist, the step refuses
    the spelling clash and leaves the input unchanged (gh#2690)."""
    from supy.util.converter.yaml_upgrade import (
        YamlSpellingClashError,
        _apply_forcing_subobject_restructure,
    )

    cfg = {
        "schema_version": "2026.5.dev6",
        "model": {
            "control": {
                "forcing": {"file": "new.txt"},
                "forcing_file": "legacy.txt",
            },
        },
    }
    with pytest.raises(YamlSpellingClashError) as excinfo:
        _apply_forcing_subobject_restructure(cfg)
    assert excinfo.value.location == "model.control"
    assert cfg["model"]["control"]["forcing"] == {"file": "new.txt"}
    assert cfg["model"]["control"]["forcing_file"] == "legacy.txt"


class TestOutputSubobjectRestructure:
    """gh#1372 follow-up: dev7 -> dev8 lifts output_file -> output."""

    def _migrate(self, cfg: dict) -> dict:
        # The dev7 -> current handler was collapsed into the 2026.5 release
        # schema; the output_file -> output lift it performed lives in
        # _apply_output_subobject_restructure, which is the unit under test.
        from supy.util.converter.yaml_upgrade import (
            _apply_output_subobject_restructure,
        )
        return _apply_output_subobject_restructure(cfg)

    def test_dict_form_lifts_and_renames_path(self):
        cfg = {
            "schema_version": "2026.5.dev7",
            "model": {
                "control": {
                    "output_file": {
                        "format": "txt",
                        "freq": 3600,
                        "groups": ["SUEWS"],
                        "path": "./legacy_out",
                    },
                },
            },
        }
        out = self._migrate(cfg)
        assert "output_file" not in out["model"]["control"]
        result = out["model"]["control"]["output"]
        assert result["format"] == "txt"
        assert result["freq"] == 3600
        assert result["groups"] == ["SUEWS"]
        assert result["dir"] == "./legacy_out"
        assert "path" not in result

    def test_dict_form_already_uses_dir(self):
        cfg = {
            "schema_version": "2026.5.dev7",
            "model": {
                "control": {
                    "output_file": {
                        "format": "parquet",
                        "freq": 1800,
                        "dir": "./already_dir",
                    },
                },
            },
        }
        out = self._migrate(cfg)
        assert out["model"]["control"]["output"]["dir"] == "./already_dir"
        assert "path" not in out["model"]["control"]["output"]

    def test_string_form_dropped(self):
        cfg = {
            "schema_version": "2026.5.dev7",
            "model": {"control": {"output_file": "output.txt"}},
        }
        out = self._migrate(cfg)
        assert "output_file" not in out["model"]["control"]
        # No `output` synthesised - the migrator drops the string form;
        # the data-model default_factory re-installs OutputControl() at load.
        assert "output" not in out["model"]["control"]

    def test_already_migrated_is_idempotent(self):
        cfg = {
            "schema_version": "2026.5.dev8",
            "model": {
                "control": {
                    "output": {"format": "parquet", "dir": "./out"},
                },
            },
        }
        out = self._migrate(cfg)
        assert out["model"]["control"]["output"] == {
            "format": "parquet",
            "dir": "./out",
        }

    def test_both_keys_output_wins(self):
        cfg = {
            "schema_version": "2026.5.dev7",
            "model": {
                "control": {
                    "output": {"format": "parquet", "dir": "./new"},
                    "output_file": {"format": "txt", "path": "./old"},
                },
            },
        }
        out = self._migrate(cfg)
        assert "output_file" not in out["model"]["control"]
        assert out["model"]["control"]["output"]["dir"] == "./new"
        assert out["model"]["control"]["output"]["format"] == "parquet"


class TestSoilSchemaMigration:
    """Active legacy configurations cannot be stamped without forcing evidence."""

    @pytest.mark.parametrize("method", [1, 2, "1", "2", "observed", "SMDMethod.OBSERVED_GRAVIMETRIC"])
    @pytest.mark.parametrize("wrapped", [False, True])
    def test_active_refusal_is_transactional(self, tmp_path, method, wrapped):
        from copy import deepcopy

        from supy.data_model.configuration.migration import (
            SchemaMigrator,
            migrate_config_file,
        )
        from supy.util.converter.yaml_upgrade import (
            SOIL_MIGRATION_MESSAGE,
            YamlUpgradeError,
        )
        cfg = {"schema_version": "2026.6.dev5", "model": {"physics": {
            "soil_moisture_deficit": {"value": method} if wrapped else method}}, "sites": []}
        before = deepcopy(cfg)
        with pytest.raises(YamlUpgradeError, match=SOIL_MIGRATION_MESSAGE):
            SchemaMigrator().migrate(cfg)
        assert cfg == before
        source, dest = tmp_path / "old.yml", tmp_path / "new.yml"
        source.write_text(yaml.safe_dump(cfg), encoding="utf-8")
        original = source.read_bytes()
        dest.write_text("existing output", encoding="utf-8")
        for operation in (lambda: upgrade_yaml(source, dest), lambda: migrate_config_file(str(source), str(dest))):
            with pytest.raises(YamlUpgradeError, match=SOIL_MIGRATION_MESSAGE):
                operation()
            assert source.read_bytes() == original
            assert dest.read_text(encoding="utf-8") == "existing output"

    @pytest.mark.parametrize("method", [0, "modelled", {"value": 0}, {"value": "modelled"}])
    def test_modelled_unattended_idempotent(self, method, capsys):
        from supy.data_model.configuration.migration import SchemaMigrator
        cfg = {
            "schema_version": "2026.6.dev5",
            "model": {"physics": {"soil_moisture_deficit": method, "emissions": 0}},
            "sites": [
                {
                    "properties": {
                        "lat": 51.5,
                        "lng": -0.1,
                        "alt": 40.0,
                        "timezone": 0,
                        "surfacearea": 100.0,
                        "z": 40.0,
                        "z0m_in": 1.0,
                        "zdm_in": 5.0,
                        "pipecapacity": 100.0,
                        "runofftowater": 0.1,
                        "soil_observation": {"depth": 200, "smcap": 0.4},
                    }
                }
            ],
        }
        migrator = SchemaMigrator()
        result = migrator.migrate(cfg)
        assert result["schema_version"] == CURRENT_SCHEMA_VERSION
        assert "soil_moisture_deficit" not in result["model"]["physics"]
        assert "soil_observation" not in result["sites"][0]["properties"]
        assert migrator.migrate(result) == result
        output = capsys.readouterr()
        assert "Sensor saturation capacity is retired" in output.err + output.out


def test_dev5_soil_converter_drops_legacy_zero_radiation_fields_once(tmp_path, capsys):
    """Pre-dev9 active soil upgrade strips seven-zero radiation fields and refuses non-zero."""
    fixtures = REPO_ROOT / "test" / "fixtures" / "soil_observation"
    legacy_yml = fixtures / "legacy_method1.yml"
    legacy_txt = fixtures / "legacy_method1.txt"
    out_yml = tmp_path / "upgraded.yml"
    out_txt = tmp_path / "upgraded.txt"
    manifest = tmp_path / "manifest.json"

    report = upgrade_soil_observation(
        legacy_yml, legacy_txt, out_yml, out_txt, manifest,
        layer_top=0, layer_depth=0.2,
    )
    assert report["completed"] is True
    upgraded = yaml.safe_load(out_yml.read_text(encoding="utf-8"))
    assert upgraded["schema_version"] == CURRENT_SCHEMA_VERSION
    states = upgraded["sites"][0]["initial_states"]
    assert "qn_surfs" not in states
    assert "dqndt_surf" not in states
    for veg in ("evetr", "dectr", "grass"):
        assert "wu" not in states[veg]
    SUEWSConfig.model_validate(upgraded)
    notice = capsys.readouterr().err
    assert notice.count("dropped sites[0].initial_states.qn_surfs") == 1
    assert notice.count("dropped sites[0].initial_states.dqndt_surf") == 1
    for veg in ("evetr", "dectr", "grass"):
        assert notice.count(f"dropped sites[0].initial_states.{veg}.wu") == 1

    nonzero_src = tmp_path / "nonzero.yml"
    raw = yaml.safe_load(legacy_yml.read_text(encoding="utf-8"))
    raw["sites"][0]["initial_states"]["qn_surfs"] = [1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
    nonzero_src.write_text(yaml.safe_dump(raw), encoding="utf-8")
    bad_outputs = [tmp_path / name for name in ("bad.yml", "bad.txt", "bad.json")]
    with pytest.raises(YamlUpgradeError, match="complete checkpoint"):
        upgrade_soil_observation(
            nonzero_src, legacy_txt, *bad_outputs,
            layer_top=0, layer_depth=0.2,
        )
    assert all(not path.exists() for path in bad_outputs)

    nonzero_wu_src = tmp_path / "nonzero_wu.yml"
    raw_wu = yaml.safe_load(legacy_yml.read_text(encoding="utf-8"))
    raw_wu["sites"][0]["initial_states"]["evetr"]["wu"]["wu_total"] = {"value": 2.0}
    nonzero_wu_src.write_text(yaml.safe_dump(raw_wu), encoding="utf-8")
    bad_wu_outputs = [tmp_path / name for name in ("bad_wu.yml", "bad_wu.txt", "bad_wu.json")]
    with pytest.raises(YamlUpgradeError, match="complete checkpoint"):
        upgrade_soil_observation(
            nonzero_wu_src, legacy_txt, *bad_wu_outputs,
            layer_top=0, layer_depth=0.2,
        )
    assert all(not path.exists() for path in bad_wu_outputs)


@pytest.mark.parametrize("destination", ["2026.6.dev9", CURRENT_SCHEMA_VERSION])
def test_pre_dev9_routes_refuse_active_method_two_transactionally(destination):
    from copy import deepcopy

    from packaging.version import Version

    from supy.data_model.configuration.migration import SchemaMigrator
    from supy.util.converter.yaml_upgrade import (
        _HANDLERS,
        SOIL_MIGRATION_MESSAGE,
        YamlUpgradeError,
    )
    for source, target in _HANDLERS:
        if target != CURRENT_SCHEMA_VERSION or Version(source) >= Version("2026.6.dev9"):
            continue
        cfg = {"schema_version": source, "model": {"physics": {
            "soil_moisture_deficit": {"value": 2}}}, "sites": []}
        before = deepcopy(cfg)
        # This partial handler witness is not a complete release document.
        explicit_source = {"2025.11": "2025.11.20", "2026.5": "2026.6.5"}.get(source, source)
        with pytest.raises(YamlUpgradeError, match=SOIL_MIGRATION_MESSAGE):
            SchemaMigrator().migrate(cfg, from_version=explicit_source, to_version=destination)
        assert cfg == before


def test_dev18_to_dev19_advisory_for_asymmetric_irrigation_preserves_keys(capsys):
    """2026.6.dev18 -> 2026.6.dev19 logs an advisory for asymmetric schedules without rotating keys."""
    migrator = SchemaMigrator()
    asymmetric_daywat = {
        "monday": 0.0,
        "tuesday": 0.0,
        "wednesday": 1.0,
        "thursday": 0.0,
        "friday": 0.0,
        "saturday": 0.0,
        "sunday": 0.0,
    }
    cfg = {
        "schema_version": "2026.6.dev18",
        "sites": [
            {
                "properties": {
                    "irrigation": {
                        "daywat": deepcopy(asymmetric_daywat),
                        "daywatper": {"sunday": 1.0},
                    }
                }
            }
        ],
    }

    migrated = migrator.migrate(cfg, to_version="2026.6.dev19")
    err = capsys.readouterr().err
    assert migrated["schema_version"] == "2026.6.dev19"
    assert (
        migrated["sites"][0]["properties"]["irrigation"]["daywat"] == asymmetric_daywat
    )
    assert migrated["sites"][0]["properties"]["irrigation"]["daywatper"] == {
        "sunday": 1.0
    }
    assert (
        "sites[0].properties.irrigation.daywat has an asymmetric weekday schedule"
        in err
    )
    assert (
        "sites[0].properties.irrigation.daywatper has an asymmetric weekday schedule"
        in err
    )

    # Re-migrating an already-dev19 config is idempotent and does not repeat the advisory.
    remigrated = migrator.migrate(migrated, to_version="2026.6.dev19")
    err_repeat = capsys.readouterr().err
    assert remigrated == migrated
    assert "asymmetric weekday schedule" not in err_repeat


def test_dev18_to_dev19_uniform_irrigation_is_silent(capsys):
    """Uniform or omitted irrigation weekday schedules emit no dev19 advisory."""
    migrator = SchemaMigrator()
    uniform = dict.fromkeys(
        ("monday", "tuesday", "wednesday", "thursday", "friday", "saturday", "sunday"),
        0.5,
    )
    cfg = {
        "schema_version": "2026.6.dev18",
        "sites": [
            {
                "properties": {
                    "irrigation": {
                        "daywat": uniform,
                        "daywatper": {"monday": 0, "tuesday": 0.0},
                    }
                }
            },
            {"properties": {}},
        ],
    }

    migrated = migrator.migrate(cfg, to_version="2026.6.dev19")
    err = capsys.readouterr().err
    assert migrated["schema_version"] == "2026.6.dev19"
    assert migrated["sites"][0]["properties"]["irrigation"]["daywat"] == uniform
    assert "asymmetric weekday schedule" not in err


@pytest.mark.parametrize("source_version", ["2026.5", "2026.6.dev17"])
def test_chained_pre_dev18_to_dev19_preserves_dev18_boundary_and_logs_advisory(
    source_version, capsys
):
    """Chained pre-dev18 -> dev19 runs dev19 advisory, while targeting dev18 does not."""
    migrator = SchemaMigrator()
    cfg = {
        "schema_version": source_version,
        "model": {"physics": {"storage_heat": 5}},
        "sites": [
            {
                "properties": {
                    "irrigation": {
                        "daywat": {"monday": 1.0, "sunday": 0.0},
                    }
                }
            }
        ],
    }

    to_dev18 = migrator.migrate(deepcopy(cfg), to_version="2026.6.dev18")
    err_18 = capsys.readouterr().err
    assert to_dev18["schema_version"] == "2026.6.dev18"
    assert "ehc_surface_coupling omitted with storage_heat=5" in err_18
    assert "asymmetric weekday schedule" not in err_18

    to_dev19 = migrator.migrate(deepcopy(cfg), to_version="2026.6.dev19")
    err_19 = capsys.readouterr().err
    assert to_dev19["schema_version"] == "2026.6.dev19"
    assert to_dev19["sites"][0]["properties"]["irrigation"]["daywat"] == {
        "monday": 1.0,
        "sunday": 0.0,
    }
    assert "ehc_surface_coupling omitted with storage_heat=5" in err_19
    assert (
        "sites[0].properties.irrigation.daywat has an asymmetric weekday schedule"
        in err_19
    )


def test_dev19_to_dev20_normalises_ten_minute_profile_keys_and_is_idempotent(capsys):
    """2026.6.dev19 -> 2026.6.dev20 normalises valid integer/zero-padded 10-min keys."""
    migrator = SchemaMigrator()
    cfg = {
        "schema_version": "2026.6.dev19",
        "sites": [
            {
                "properties": {
                    "building_archetype": {
                        "profile_metabolism": {
                            "working_day": {1: 0.1, "02": 0.2, "0144": 0.3},
                            "holiday": {"1": 0.4, "144": 0.5},
                        },
                        "profile_setpoint_temperature_heating_air": {
                            "working_day": {"001": 20.0, 72: 21.0},
                            "holiday": None,
                        },
                    },
                    "stebbs": {
                        "profile_appliance": {
                            "working_day": {"1": 0.5},
                            "holiday": {144: 0.9},
                        },
                    },
                }
            }
        ],
    }
    original = deepcopy(cfg)

    migrated = migrator.migrate(cfg, to_version="2026.6.dev20")
    err = capsys.readouterr().err
    assert cfg == original
    assert migrated["schema_version"] == "2026.6.dev20"
    arch = migrated["sites"][0]["properties"]["building_archetype"]
    assert arch["profile_metabolism"]["working_day"] == {
        "1": 0.1,
        "2": 0.2,
        "144": 0.3,
    }
    assert arch["profile_metabolism"]["holiday"] == {"1": 0.4, "144": 0.5}
    assert arch["profile_setpoint_temperature_heating_air"]["working_day"] == {
        "1": 20.0,
        "72": 21.0,
    }
    assert arch["profile_setpoint_temperature_heating_air"]["holiday"] is None
    assert migrated["sites"][0]["properties"]["stebbs"]["profile_appliance"][
        "holiday"
    ] == {"144": 0.9}
    assert (
        "sites[0].properties.building_archetype.profile_metabolism.working_day" in err
    )
    assert (
        "sites[0].properties.building_archetype.profile_setpoint_temperature_heating_air.working_day"
        in err
    )
    assert "sites[0].properties.stebbs.profile_appliance.holiday" in err
    assert "profile_metabolism.holiday" not in err

    # Re-migrating an already-canonical dev20 config is idempotent and silent.
    remigrated = migrator.migrate(migrated, to_version="2026.6.dev20")
    err_repeat = capsys.readouterr().err
    assert remigrated == migrated
    assert err_repeat == ""


@pytest.mark.parametrize(
    ("bad_day_map", "expected_fragment"),
    [
        ({"+1": 0.5}, "Invalid 10-minute profile key '+1'"),
        ({"0": 0.5}, "Invalid 10-minute profile key '0'"),
        ({"145": 0.5}, "Invalid 10-minute profile key '145'"),
        ({True: 0.5}, "Invalid 10-minute profile key True"),
        ({"1": 0.1, "01": 0.2}, "Duplicate 10-minute profile key '1'"),
        ({1: 0.1, "01": 0.2}, "Duplicate 10-minute profile key '1'"),
    ],
)
def test_dev19_to_dev20_rejects_malformed_and_colliding_ten_minute_keys_transactionally(
    bad_day_map, expected_fragment, capsys
):
    """Malformed or colliding 10-minute profile keys fail dev20 migration without mutating input."""
    migrator = SchemaMigrator()
    cfg = {
        "schema_version": "2026.6.dev19",
        "sites": [
            {
                "properties": {
                    "building_archetype": {
                        "profile_metabolism": {"working_day": {1: 0.5}},
                    },
                    "stebbs": {
                        "profile_flow_hot_water": {"working_day": deepcopy(bad_day_map)},
                    },
                }
            }
        ],
    }
    before = deepcopy(cfg)

    with pytest.raises(
        YamlUpgradeError, match=r"profile_flow_hot_water\.working_day"
    ) as exc_info:
        migrator.migrate(cfg, to_version="2026.6.dev20")

    assert expected_fragment in str(exc_info.value)
    assert cfg == before
    assert capsys.readouterr().err == ""


@pytest.mark.parametrize("source_version", ["2026.6.5", "2026.6.dev18"])
def test_chained_pre_dev19_to_dev20_preserves_dev19_boundary(source_version, capsys):
    """Chained pre-dev19 -> dev20 runs dev20 normalisation, while targeting dev19 does not."""
    migrator = SchemaMigrator()
    cfg = {
        "schema_version": source_version,
        "sites": [
            {
                "properties": {
                    "irrigation": {
                        "daywat": {"monday": 1.0, "sunday": 0.0},
                    },
                    "building_archetype": {
                        "profile_setpoint_temperature_cooling_air": {
                            "working_day": {"01": 25.0, 144: 26.0},
                        },
                    },
                }
            }
        ],
    }

    to_dev19 = migrator.migrate(deepcopy(cfg), to_version="2026.6.dev19")
    err_19 = capsys.readouterr().err
    assert to_dev19["schema_version"] == "2026.6.dev19"
    assert (
        to_dev19["sites"][0]["properties"]["building_archetype"][
            "profile_setpoint_temperature_cooling_air"
        ]["working_day"]
        == {"01": 25.0, 144: 26.0}
    )
    assert "asymmetric weekday schedule" in err_19
    assert "profile_setpoint_temperature_cooling_air" not in err_19

    to_dev20 = migrator.migrate(deepcopy(cfg), to_version="2026.6.dev20")
    err_20 = capsys.readouterr().err
    assert to_dev20["schema_version"] == "2026.6.dev20"
    assert (
        to_dev20["sites"][0]["properties"]["building_archetype"][
            "profile_setpoint_temperature_cooling_air"
        ]["working_day"]
        == {"1": 25.0, "144": 26.0}
    )
    assert "asymmetric weekday schedule" in err_20
    assert "profile_setpoint_temperature_cooling_air.working_day" in err_20


def test_dev20_self_target_normalises_and_rejects_and_dev19_stays_unchanged(capsys):
    """Same-version dev20 -> dev20 enforces 10-min key rules, while dev19 -> dev19 does not."""
    migrator = SchemaMigrator()
    non_canonical_dev20 = {
        "schema_version": "2026.6.dev20",
        "sites": [
            {
                "properties": {
                    "building_archetype": {
                        "profile_metabolism": {
                            "working_day": {1: 0.25, "0144": 0.75},
                        },
                    },
                }
            }
        ],
    }
    migrated = migrator.migrate(non_canonical_dev20, to_version="2026.6.dev20")
    err = capsys.readouterr().err
    assert migrated["sites"][0]["properties"]["building_archetype"][
        "profile_metabolism"
    ]["working_day"] == {"1": 0.25, "144": 0.75}
    assert (
        "sites[0].properties.building_archetype.profile_metabolism.working_day" in err
    )

    for bad_map, expected in (
        ({"+1": 0.5}, "Invalid 10-minute profile key '+1'"),
        ({"1": 0.1, "01": 0.2}, "Duplicate 10-minute profile key '1'"),
    ):
        invalid_dev20 = {
            "schema_version": "2026.6.dev20",
            "sites": [
                {
                    "properties": {
                        "stebbs": {
                            "profile_appliance": {"holiday": deepcopy(bad_map)},
                        },
                    }
                }
            ],
        }
        before = deepcopy(invalid_dev20)
        with pytest.raises(
            YamlUpgradeError, match=r"profile_appliance\.holiday"
        ) as exc_info:
            migrator.migrate(invalid_dev20, to_version="2026.6.dev20")
        assert expected in str(exc_info.value)
        assert invalid_dev20 == before

    # Same-version dev19 -> dev19 preserves pre-dev20 behaviour without rewriting keys.
    dev19_cfg = {
        "schema_version": "2026.6.dev19",
        "sites": [
            {
                "properties": {
                    "building_archetype": {
                        "profile_metabolism": {"working_day": {"01": 0.5}},
                    },
                }
            }
        ],
    }
    same_dev19 = migrator.migrate(dev19_cfg, to_version="2026.6.dev19")
    assert same_dev19["sites"][0]["properties"]["building_archetype"][
        "profile_metabolism"
    ]["working_day"] == {"01": 0.5}
    assert capsys.readouterr().err == ""


def test_dev8_observed_soil_migration_does_not_leak_dev20_profile_validation():
    """Observed-soil dev8 -> dev9 validation preserves pre-dev20 keys for <=dev19 and raises YamlUpgradeError for dev20."""
    from importlib.resources import as_file, files  # noqa: PLC0415

    from supy.util.converter.yaml_upgrade import SoilMigrationContext  # noqa: PLC0415

    with as_file(files("supy") / "sample_data" / "sample_config.yml") as path_cfg:
        base_cfg = yaml.safe_load(path_cfg.read_text(encoding="utf-8"))

    dev8 = deepcopy(base_cfg)
    dev8["schema_version"] = "2026.6.dev8"
    dev8["model"]["physics"].pop("soil_moisture", None)
    dev8["model"]["physics"]["soil_moisture_deficit"] = 1
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
        dev8["sites"][0]["properties"]["land_cover"][surf].update(
            soil_depth=200.0,
            soil_store_capacity=80.0,
            soil_field_capacity=0.6,
        )
    dev8["sites"][0]["properties"]["soil_observation"] = {
        "depth": 200.0,
        "bulk_density": 1.25,
        "soil_not_rocks": 0.8,
    }
    bad_wd = dev8["sites"][0]["properties"]["building_archetype"][
        "profile_metabolism"
    ]["working_day"]
    val_1 = bad_wd.pop("1")
    bad_wd["+1"] = val_1

    ctx = SoilMigrationContext(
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
    migrator = SchemaMigrator()

    # Historical target dev19 preserves pre-dev20 key behaviour without leaking dev20 validation.
    to_dev19 = migrator.migrate(
        deepcopy(dev8), to_version="2026.6.dev19", migration_context=ctx
    )
    assert to_dev19["schema_version"] == "2026.6.dev19"
    assert (
        "+1"
        in to_dev19["sites"][0]["properties"]["building_archetype"][
            "profile_metabolism"
        ]["working_day"]
    )

    # Targeting dev20 reaches the dev20 migration delta and raises YamlUpgradeError (not Pydantic ValidationError).
    with pytest.raises(
        YamlUpgradeError, match=r"profile_metabolism\.working_day.*Invalid 10-minute profile key '\+1'"
    ):
        migrator.migrate(
            deepcopy(dev8), to_version="2026.6.dev20", migration_context=ctx
        )


def test_schema_migrate_cli_writes_normalised_output_on_same_version_dev20(
    tmp_path: Path,
):
    """``suews schema migrate`` writes normalised output when same-version dev20 keys change."""
    from importlib.resources import as_file, files  # ruff: ignore[import-outside-top-level]

    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.suews_cli import cli  # ruff: ignore[import-outside-top-level]

    with as_file(files("supy") / "sample_data" / "sample_config.yml") as path_cfg:
        base_cfg = yaml.safe_load(path_cfg.read_text(encoding="utf-8"))

    # 1. Same-version dev20 with valid zero-padded and integer 10-minute keys -> writes output.
    non_canonical = deepcopy(base_cfg)
    non_canonical["schema_version"] = "2026.6.dev20"
    wd = non_canonical["sites"][0]["properties"]["building_archetype"][
        "profile_metabolism"
    ]["working_day"]
    expected_vals = {"1": wd.pop("1"), "2": wd.pop("2"), "144": wd.pop("144")}
    wd[1] = expected_vals["1"]
    wd["02"] = expected_vals["2"]
    wd["0144"] = expected_vals["144"]

    src_path = tmp_path / "dev20_noncanonical.yml"
    src_text = yaml.safe_dump(non_canonical, sort_keys=False)
    src_path.write_text(src_text, encoding="utf-8")

    # Dry-run reports migration/normalisation without writing output.
    runner = CliRunner()
    dry_res = runner.invoke(
        cli,
        [
            "schema",
            "migrate",
            "--target-version",
            "2026.6.dev20",
            "--dry-run",
            str(src_path),
        ],
    )
    assert dry_res.exit_code == 0, dry_res.output
    assert "Would migrate" in dry_res.output
    assert not src_path.with_suffix(".migrated.yml").exists()

    # Live run writes <name>.migrated.yml with canonical keys and leaves input untouched.
    run_res = runner.invoke(
        cli,
        ["schema", "migrate", "--target-version", "2026.6.dev20", str(src_path)],
    )
    assert run_res.exit_code == 0, run_res.output
    assert src_path.read_text(encoding="utf-8") == src_text
    out_path = src_path.with_suffix(".migrated.yml")
    assert out_path.exists()
    out_wd = yaml.safe_load(out_path.read_text(encoding="utf-8"))["sites"][0][
        "properties"
    ]["building_archetype"]["profile_metabolism"]["working_day"]
    assert all(isinstance(k, str) for k in out_wd)
    assert "02" not in out_wd
    assert "0144" not in out_wd
    for key, val in expected_vals.items():
        assert out_wd[key] == pytest.approx(val)

    # 2. Re-migrating the normalised dev20 config is an idempotent no-op skip (no file written).
    canonical_path = tmp_path / "dev20_canonical.yml"
    canonical_path.write_text(out_path.read_text(encoding="utf-8"), encoding="utf-8")
    skip_res = runner.invoke(
        cli,
        ["schema", "migrate", "--target-version", "2026.6.dev20", str(canonical_path)],
    )
    assert skip_res.exit_code == 0, skip_res.output
    assert "Skipped" in skip_res.output
    assert not canonical_path.with_suffix(".migrated.yml").exists()

    # 3. Same-version dev20 with colliding 10-minute keys exits nonzero and writes nothing.
    colliding_cfg = deepcopy(base_cfg)
    colliding_cfg["schema_version"] = "2026.6.dev20"
    colliding_cfg["sites"][0]["properties"]["stebbs"]["profile_appliance"][
        "working_day"
    ]["01"] = 0.99
    bad_path = tmp_path / "dev20_colliding.yml"
    bad_path.write_text(yaml.safe_dump(colliding_cfg, sort_keys=False), encoding="utf-8")
    bad_res = runner.invoke(
        cli,
        [
            "schema",
            "--quiet",
            "migrate",
            "--target-version",
            "2026.6.dev20",
            str(bad_path),
        ],
    )
    assert bad_res.exit_code == 1
    assert not bad_path.with_suffix(".migrated.yml").exists()


@pytest.mark.filterwarnings("default::DeprecationWarning:supy")
def test_dev20_migration_and_cli_cover_legacy_ten_minute_profile_aliases(
    tmp_path: Path,
):
    """dev20 migration, CLI migrate, and dev8->dev9 observed-soil shim cover legacy 10-minute profile aliases."""
    from importlib.resources import as_file, files  # ruff: ignore[import-outside-top-level]

    from click.testing import CliRunner  # ruff: ignore[import-outside-top-level]

    from supy.cmd.suews_cli import cli  # ruff: ignore[import-outside-top-level]
    from supy.util.converter.yaml_upgrade import (  # ruff: ignore[import-outside-top-level]
        SoilMigrationContext,
    )

    with as_file(files("supy") / "sample_data" / "sample_config.yml") as path_cfg:
        base_cfg = yaml.safe_load(path_cfg.read_text(encoding="utf-8"))

    migrator = SchemaMigrator()
    runner = CliRunner()

    # 1. dev19 -> dev20 and same-version dev20 CLI reject collisions under legacy MetabolismProfile.
    legacy_dup = deepcopy(base_cfg)
    legacy_dup["schema_version"] = "2026.6.dev19"
    arch = legacy_dup["sites"][0]["properties"]["building_archetype"]
    met = arch.pop("profile_metabolism")
    met["working_day"]["01"] = 0.99
    arch["MetabolismProfile"] = met
    with pytest.raises(
        YamlUpgradeError,
        match=r"MetabolismProfile\.working_day.*Duplicate 10-minute profile key '1'",
    ):
        migrator.migrate(deepcopy(legacy_dup), to_version="2026.6.dev20")

    legacy_dup["schema_version"] = "2026.6.dev20"
    dup_cli_path = tmp_path / "legacy_dup_dev20.yml"
    dup_cli_path.write_text(yaml.safe_dump(legacy_dup, sort_keys=False), encoding="utf-8")
    dup_cli_res = runner.invoke(
        cli,
        ["schema", "--quiet", "migrate", "--target-version", "2026.6.dev20", str(dup_cli_path)],
    )
    assert dup_cli_res.exit_code == 1
    assert not dup_cli_path.with_suffix(".migrated.yml").exists()

    # 2. Same-version dev20 CLI normalises valid zero-padded keys under legacy hot_water_flow_profile.
    legacy_valid = deepcopy(base_cfg)
    legacy_valid["schema_version"] = "2026.6.dev20"
    stebbs = legacy_valid["sites"][0]["properties"]["stebbs"]
    hw = stebbs.pop("profile_flow_hot_water")
    val_1 = hw["working_day"].pop("1")
    hw["working_day"]["01"] = val_1
    stebbs["hot_water_flow_profile"] = hw
    valid_cli_path = tmp_path / "legacy_valid_dev20.yml"
    valid_cli_path.write_text(
        yaml.safe_dump(legacy_valid, sort_keys=False), encoding="utf-8"
    )
    valid_cli_res = runner.invoke(
        cli,
        ["schema", "migrate", "--target-version", "2026.6.dev20", str(valid_cli_path)],
    )
    assert valid_cli_res.exit_code == 0, valid_cli_res.output
    out_hw = yaml.safe_load(
        valid_cli_path.with_suffix(".migrated.yml").read_text(encoding="utf-8")
    )["sites"][0]["properties"]["stebbs"]["hot_water_flow_profile"]["working_day"]
    assert "01" not in out_hw
    assert out_hw["1"] == pytest.approx(val_1)

    # 3. Conflicting aliases (canonical + legacy) fail dev20 migration explicitly.
    conflict_cfg = deepcopy(base_cfg)
    conflict_cfg["schema_version"] = "2026.6.dev19"
    conflict_cfg["sites"][0]["properties"]["building_archetype"][
        "MetabolismProfile"
    ] = deepcopy(
        conflict_cfg["sites"][0]["properties"]["building_archetype"][
            "profile_metabolism"
        ]
    )
    from supy.util.converter.yaml_upgrade import YamlSpellingClashError

    with pytest.raises(
        YamlSpellingClashError, match=r"profile_metabolism.*MetabolismProfile"
    ):
        migrator.migrate(conflict_cfg, to_version="2026.6.dev20")

    # 4. Observed-soil dev8 -> dev19 preserves legacy alias MetabolismProfile with "+1", while dev20 rejects it.
    dev8 = deepcopy(base_cfg)
    dev8["schema_version"] = "2026.6.dev8"
    dev8["model"]["physics"].pop("soil_moisture", None)
    dev8["model"]["physics"]["soil_moisture_deficit"] = 1
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
        dev8["sites"][0]["properties"]["land_cover"][surf].update(
            soil_depth=200.0,
            soil_store_capacity=80.0,
            soil_field_capacity=0.6,
        )
    dev8["sites"][0]["properties"]["soil_observation"] = {
        "depth": 200.0,
        "bulk_density": 1.25,
        "soil_not_rocks": 0.8,
    }
    dev8_arch = dev8["sites"][0]["properties"]["building_archetype"]
    dev8_met = dev8_arch.pop("profile_metabolism")
    dev8_met["working_day"]["+1"] = dev8_met["working_day"].pop("1")
    dev8_arch["MetabolismProfile"] = dev8_met

    ctx = SoilMigrationContext(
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
    to_dev19 = migrator.migrate(
        deepcopy(dev8), to_version="2026.6.dev19", migration_context=ctx
    )
    assert (
        "+1"
        in to_dev19["sites"][0]["properties"]["building_archetype"][
            "MetabolismProfile"
        ]["working_day"]
    )
    with pytest.raises(
        YamlUpgradeError,
        match=r"MetabolismProfile\.working_day.*Invalid 10-minute profile key '\+1'",
    ):
        migrator.migrate(
            deepcopy(dev8), to_version="2026.6.dev20", migration_context=ctx
        )


def test_dev20_to_dev21_land_cover_and_dst_advisories_and_same_version(capsys) -> None:
    """2026.6.dev20 -> 2026.6.dev21 logs non-mutating advisories for off-sum sfr and half-DST."""
    from importlib.resources import as_file, files  # ruff: ignore[import-outside-top-level]

    with as_file(files("supy") / "sample_data" / "sample_config.yml") as path_cfg:
        base_cfg = yaml.safe_load(path_cfg.read_text(encoding="utf-8"))

    migrator = SchemaMigrator()

    # 1. Clean dev20 config upgrades silently to dev21.
    clean = deepcopy(base_cfg)
    clean["schema_version"] = "2026.6.dev20"
    capsys.readouterr()
    upgraded = migrator.migrate(clean, to_version="2026.6.dev21")
    clean_err = capsys.readouterr().err
    assert upgraded["schema_version"] == "2026.6.dev21"
    assert "2026.6.dev21" not in clean_err

    # 2. Off-sum land cover (> 1e-4) and half-specified DST log advisories without mutating values.
    affected = deepcopy(base_cfg)
    affected["schema_version"] = "2026.6.dev20"
    affected["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"] += 2e-4
    orig_paved = affected["sites"][0]["properties"]["land_cover"]["paved"]["sfr"]["value"]
    affected["sites"][0]["properties"]["anthropogenic_emissions"]["startdls"] = {
        "value": 85
    }
    affected["sites"][0]["properties"]["anthropogenic_emissions"]["enddls"] = None

    capsys.readouterr()
    migrated_affected = migrator.migrate(affected, to_version="2026.6.dev21")
    messages = capsys.readouterr().err
    assert migrated_affected["schema_version"] == "2026.6.dev21"
    assert (
        migrated_affected["sites"][0]["properties"]["land_cover"]["paved"]["sfr"][
            "value"
        ]
        == orig_paved
    )
    assert (
        migrated_affected["sites"][0]["properties"]["anthropogenic_emissions"][
            "enddls"
        ]
        is None
    )
    assert "Surface fractions sum to" in messages
    assert "only one of startdls/enddls is specified" in messages

    # 3. Same-version dev21 -> dev21 runs the advisory non-mutating check too,
    #    while historical target dev19 -> dev20 stays silent on dev21 policies.
    capsys.readouterr()
    same_ver = migrator.migrate(migrated_affected, to_version="2026.6.dev21")
    same_msgs = capsys.readouterr().err
    assert same_ver["schema_version"] == "2026.6.dev21"
    assert "Surface fractions sum to" in same_msgs
    assert "only one of startdls/enddls is specified" in same_msgs

    hist = deepcopy(affected)
    hist["schema_version"] = "2026.6.dev19"
    capsys.readouterr()
    to_dev20 = migrator.migrate(hist, to_version="2026.6.dev20")
    hist_msgs = capsys.readouterr().err
    assert to_dev20["schema_version"] == "2026.6.dev20"
    assert "2026.6.dev21" not in hist_msgs


def _unwrap_opt_val(val):
    if hasattr(val, "value"):
        return val.value
    if isinstance(val, dict) and "value" in val:
        return val["value"]
    return val


def test_building_layer_split_schema_null_rejection_and_df_state_roundtrip() -> None:
    """gh#2085: RoofLayer and WallLayer own their optical fields as non-optional RefValues."""
    from supy.data_model.core.surface import (
        BuildingLayer,
        RoofLayer,
        VerticalLayers,
        WallLayer,
    )

    assert "roof_albedo_dir_mult_fact" not in BuildingLayer.model_fields
    assert "wall_specular_frac" not in BuildingLayer.model_fields
    assert "roof_albedo_dir_mult_fact" in RoofLayer.model_fields
    assert "wall_specular_frac" not in RoofLayer.model_fields
    assert "wall_specular_frac" in WallLayer.model_fields
    assert "roof_albedo_dir_mult_fact" not in WallLayer.model_fields

    assert _unwrap_opt_val(RoofLayer().roof_albedo_dir_mult_fact) == pytest.approx(1.0)
    assert _unwrap_opt_val(WallLayer().wall_specular_frac) == pytest.approx(0.0)
    for bad in (None, {"value": None}):
        with pytest.raises(ValueError, match="roof_albedo_dir_mult_fact"):
            RoofLayer(roof_albedo_dir_mult_fact=bad)
        with pytest.raises(ValueError, match="wall_specular_frac"):
            WallLayer(wall_specular_frac=bad)

    vl = VerticalLayers(
        roofs=[
            RoofLayer(roof_albedo_dir_mult_fact=1.15),
            RoofLayer(roof_albedo_dir_mult_fact=1.35),
            RoofLayer(roof_albedo_dir_mult_fact=1.55),
        ],
        walls=[
            WallLayer(wall_specular_frac=0.05),
            WallLayer(wall_specular_frac=0.25),
            WallLayer(wall_specular_frac=0.45),
        ],
    )
    vl_df = vl.to_df_state(1)
    assert [
        list(vl_df.columns).count(("roof_albedo_dir_mult_fact", f"(0, {i})"))
        for i in range(3)
    ] == [1, 1, 1]
    assert [
        list(vl_df.columns).count(("wall_specular_frac", f"(0, {i})"))
        for i in range(3)
    ] == [1, 1, 1]
    assert [
        float(vl_df["roof_albedo_dir_mult_fact", f"(0, {i})"].loc[1])
        for i in range(3)
    ] == [pytest.approx(v) for v in (1.15, 1.35, 1.55)]
    assert [
        float(vl_df["wall_specular_frac", f"(0, {i})"].loc[1]) for i in range(3)
    ] == [pytest.approx(v) for v in (0.05, 0.25, 0.45)]
    vl_rt = VerticalLayers.from_df_state(vl_df, 1)
    assert [_unwrap_opt_val(r.roof_albedo_dir_mult_fact) for r in vl_rt.roofs] == [
        pytest.approx(v) for v in (1.15, 1.35, 1.55)
    ]
    assert [_unwrap_opt_val(w.wall_specular_frac) for w in vl_rt.walls] == [
        pytest.approx(v) for v in (0.05, 0.25, 0.45)
    ]


def test_cross_facet_optical_keys_strip_with_deprecation_warning() -> None:
    """gh#2085: legacy cross-facet keys load with DeprecationWarning without mutating input."""
    import warnings

    from supy.data_model.core.surface import RoofLayer, WallLayer

    with warnings.catch_warnings(record=True) as caught_roof:
        warnings.simplefilter("always")
        roof_obj = RoofLayer(
            wall_specular_frac={"value": 0.4}, roof_albedo_dir_mult_fact=1.2
        )
    assert _unwrap_opt_val(roof_obj.roof_albedo_dir_mult_fact) == pytest.approx(1.2)
    # One warning, which names the line that gave the key.
    assert [(w.category, w.filename) for w in caught_roof] == [
        (DeprecationWarning, __file__)
    ]
    assert "wall_specular_frac" in str(caught_roof[0].message)

    raw_wall = {"roof_albedo_dir_mult_fact": 0.9, "wall_specular_frac": {"value": 0.3}}
    with warnings.catch_warnings(record=True) as caught_wall:
        warnings.simplefilter("always")
        wall_obj = WallLayer.model_validate(raw_wall)
    assert _unwrap_opt_val(wall_obj.wall_specular_frac) == pytest.approx(0.3)
    assert "roof_albedo_dir_mult_fact" in raw_wall
    assert [(w.category, w.filename) for w in caught_wall] == [
        (DeprecationWarning, __file__)
    ]
    assert "roof_albedo_dir_mult_fact" in str(caught_wall[0].message)


def test_dev21_to_dev22_migrates_and_phase_a_normalises_cross_facet_keys(
    tmp_path: Path, capsys: pytest.CaptureFixture[str]
) -> None:
    """gh#2085: dev22 migration logs and drops cross-facet keys while preserving dev21."""

    from supy.data_model.configuration.migration import SchemaMigrator
    from supy.data_model.core import SUEWSConfig
    from supy.data_model.validation.pipeline.structure_checks import (
        find_extra_parameters_from_schema,
    )

    sample_path = REPO_ROOT / "src" / "supy" / "sample_data" / "sample_config.yml"
    standard_cfg = yaml.safe_load(sample_path.read_text(encoding="utf-8"))
    legacy_cfg = deepcopy(standard_cfg)
    legacy_cfg["schema_version"] = "2026.6.dev21"
    legacy_cfg["sites"][0]["properties"]["vertical_layers"]["roofs"][0][
        "wall_specular_frac"
    ] = {"value": 0.25}
    legacy_cfg["sites"][0]["properties"]["vertical_layers"]["walls"][1][
        "roof_albedo_dir_mult_fact"
    ] = {"value": 1.35}

    assert not find_extra_parameters_from_schema(legacy_cfg)

    # A dict labelled dev21 is converted on load (gh#2690); the converter's
    # dev22 step drops the keys and says so in the load notice.
    from supy.util.converter.yaml_upgrade import to_current_schema

    advisories = to_current_schema(deepcopy(legacy_cfg)).advisories
    assert any(
        "wall_specular_frac" in message or "roof_albedo_dir_mult_fact" in message
        for message in advisories
    )
    loaded = SUEWSConfig.from_dict(deepcopy(legacy_cfg))
    dumped = loaded.model_dump(exclude_none=True, mode="json")
    assert "wall_specular_frac" not in dumped["sites"][0]["properties"]["vertical_layers"]["roofs"][0]
    assert "roof_albedo_dir_mult_fact" not in dumped["sites"][0]["properties"]["vertical_layers"]["walls"][1]

    migrator = SchemaMigrator()
    capsys.readouterr()

    stayed_dev21 = migrator.migrate(deepcopy(legacy_cfg), to_version="2026.6.dev21")
    assert "wall_specular_frac" in stayed_dev21["sites"][0]["properties"]["vertical_layers"]["roofs"][0]
    assert "roof_albedo_dir_mult_fact" in stayed_dev21["sites"][0]["properties"]["vertical_layers"]["walls"][1]

    migrated = migrator.migrate(deepcopy(legacy_cfg), to_version="2026.6.dev22")
    err_log = capsys.readouterr().err
    assert migrated["schema_version"] == "2026.6.dev22"
    assert "wall_specular_frac" not in migrated["sites"][0]["properties"]["vertical_layers"]["roofs"][0]
    assert "roof_albedo_dir_mult_fact" not in migrated["sites"][0]["properties"]["vertical_layers"]["walls"][1]
    assert "dropped 'wall_specular_frac'" in err_log
    assert "dropped 'roof_albedo_dir_mult_fact'" in err_log

    stale_dev22 = deepcopy(legacy_cfg)
    stale_dev22["schema_version"] = "2026.6.dev22"
    cleaned_dev22 = migrator.migrate(stale_dev22, to_version="2026.6.dev22")
    clean_log = capsys.readouterr().err
    assert "dropped 'wall_specular_frac'" in clean_log
    assert "dropped 'roof_albedo_dir_mult_fact'" in clean_log
    assert migrator.migrate(deepcopy(cleaned_dev22), to_version="2026.6.dev22") == cleaned_dev22
    assert not capsys.readouterr().err

    old_yml = tmp_path / "dev21_cross_facet.yml"
    new_yml = tmp_path / "dev22_clean.yml"
    old_yml.write_text(yaml.safe_dump(legacy_cfg, sort_keys=False), encoding="utf-8")
    upgrade_yaml(old_yml, new_yml)
    SUEWSConfig.from_yaml(str(new_yml))


def test_validation_cleans_cross_facet_keys_and_preserves_owning_values(
    tmp_path: Path,
) -> None:
    """gh#2085: the updated YAML drops cross-facet keys without losing owning values."""
    from supy.data_model.core import SUEWSConfig
    from supy.data_model.validation import validate_config

    sample_path = REPO_ROOT / "src" / "supy" / "sample_data" / "sample_config.yml"
    legacy_cfg = yaml.safe_load(sample_path.read_text(encoding="utf-8"))
    legacy_cfg["sites"][0]["properties"]["vertical_layers"]["roofs"][0][
        "roof_albedo_dir_mult_fact"
    ] = {"value": 1.25}
    legacy_cfg["sites"][0]["properties"]["vertical_layers"]["roofs"][0][
        "wall_specular_frac"
    ] = {"value": 0.45}
    legacy_cfg["sites"][0]["properties"]["vertical_layers"]["walls"][1][
        "wall_specular_frac"
    ] = {"value": 0.35}
    legacy_cfg["sites"][0]["properties"]["vertical_layers"]["walls"][1][
        "roof_albedo_dir_mult_fact"
    ] = {"value": 0.85}

    user_yml = tmp_path / "cross_facet.yml"
    updated_yml = tmp_path / "updated_cross_facet.yml"
    user_yml.write_text(yaml.safe_dump(legacy_cfg, sort_keys=False), encoding="utf-8")

    validate_config(str(user_yml), forcing="off", write_outputs=True)

    updated_doc = yaml.safe_load(updated_yml.read_text(encoding="utf-8"))
    vlayers = updated_doc["sites"][0]["properties"]["vertical_layers"]
    assert "wall_specular_frac" not in vlayers["roofs"][0]
    assert "roof_albedo_dir_mult_fact" not in vlayers["walls"][1]
    assert _unwrap_opt_val(vlayers["roofs"][0]["roof_albedo_dir_mult_fact"]) == pytest.approx(1.25)
    assert _unwrap_opt_val(vlayers["walls"][1]["wall_specular_frac"]) == pytest.approx(0.35)
    SUEWSConfig.from_yaml(str(updated_yml))


@pytest.mark.parametrize(
    ("facet", "field", "null_val"),
    [
        ("roofs", "roof_albedo_dir_mult_fact", None),
        ("roofs", "roof_albedo_dir_mult_fact", {"value": None}),
        ("walls", "wall_specular_frac", None),
        ("walls", "wall_specular_frac", {"value": None}),
    ],
)
def test_historical_observed_soil_preserves_optical_null_while_dev22_rejects(
    tmp_path: Path, facet: str, field: str, null_val
) -> None:
    """gh#2085: dev8->dev9..dev21 keeps pre-dev22 owning nulls while dev22 raises YamlUpgradeError."""
    from supy.data_model.configuration.migration import SchemaMigrator
    from supy.util.converter.yaml_upgrade import SoilMigrationContext, YamlUpgradeError

    sample_path = REPO_ROOT / "src" / "supy" / "sample_data" / "sample_config.yml"
    dev8 = yaml.safe_load(sample_path.read_text(encoding="utf-8"))
    dev8["schema_version"] = "2026.6.dev8"
    dev8["model"]["physics"].pop("soil_moisture", None)
    dev8["model"]["physics"]["soil_moisture_deficit"] = 1
    for surf in ("paved", "bldgs", "evetr", "dectr", "grass", "bsoil"):
        dev8["sites"][0]["properties"]["land_cover"][surf].update(
            soil_depth=200.0,
            soil_store_capacity=80.0,
            soil_field_capacity=0.6,
        )
    dev8["sites"][0]["properties"]["soil_observation"] = {
        "depth": 200.0,
        "bulk_density": 1.25,
        "soil_not_rocks": 0.8,
    }
    dev8["sites"][0]["properties"]["vertical_layers"][facet][0][field] = deepcopy(null_val)

    ctx = SoilMigrationContext(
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
    migrator = SchemaMigrator()

    for hist_target in ("2026.6.dev9", "2026.6.dev21"):
        to_hist = migrator.migrate(deepcopy(dev8), to_version=hist_target, migration_context=ctx)
        assert to_hist["sites"][0]["properties"]["vertical_layers"][facet][0][field] == null_val

    with pytest.raises(YamlUpgradeError, match=rf"{facet}\[0\]\.{field}: explicit null is disallowed"):
        migrator.migrate(deepcopy(dev8), to_version="2026.6.dev22", migration_context=ctx)

    for src_ver in ("2026.6.dev21", "2026.6.dev22"):
        null_cfg = deepcopy(dev8)
        null_cfg["schema_version"] = src_ver
        null_cfg["model"]["physics"].pop("soil_moisture_deficit", None)
        null_cfg["model"]["physics"]["soil_moisture"] = "modelled"
        null_cfg["sites"][0]["properties"].pop("soil_observation", None)
        with pytest.raises(YamlUpgradeError, match=rf"{facet}\[0\]\.{field}: explicit null is disallowed"):
            migrator.migrate(deepcopy(null_cfg), to_version="2026.6.dev22")
        in_yml = tmp_path / f"{src_ver}_{facet}_{field}.yml"
        out_yml = tmp_path / f"{src_ver}_{facet}_{field}_out.yml"
        in_yml.write_text(yaml.safe_dump(null_cfg, sort_keys=False), encoding="utf-8")
        with pytest.raises(YamlUpgradeError, match=rf"{facet}\[0\]\.{field}: explicit null is disallowed"):
            upgrade_yaml(in_yml, out_yml)


def test_dev22_to_dev23_advisory_preserves_lai_values_and_stays_silent_for_observed(
    tmp_path: Path, capsys
) -> None:
    """gh#2346: 2026.6.dev22 -> 2026.6.dev23 preserves LAI values, logs advisory for modelled LAI, and is idempotent."""
    from supy.data_model.configuration.migration import SchemaMigrator
    from supy.data_model.core import SUEWSConfig

    sample_path = REPO_ROOT / "src" / "supy" / "sample_data" / "sample_config.yml"
    legacy_cfg = yaml.safe_load(sample_path.read_text(encoding="utf-8"))
    legacy_cfg["schema_version"] = "2026.6.dev22"
    legacy_cfg["sites"][0]["properties"]["land_cover"]["dectr"]["lai"]["lai_power"][
        "growth_gdd"
    ] = {"value": 0.001}
    legacy_cfg["sites"][0]["initial_states"]["dectr"]["sdd_id"] = {"value": -450.0}

    migrator = SchemaMigrator()
    capsys.readouterr()

    # Historical target 2026.6.dev22 must not emit the dev23 advisory.
    stayed_dev22 = migrator.migrate(deepcopy(legacy_cfg), to_version="2026.6.dev22")
    assert "2026.6.dev23" not in capsys.readouterr().err
    assert stayed_dev22["schema_version"] == "2026.6.dev22"

    # Upgrading dev22 -> dev23 preserves values unchanged and emits the advisory.
    migrated = migrator.migrate(deepcopy(legacy_cfg), to_version="2026.6.dev23")
    err = capsys.readouterr().err
    assert migrated["schema_version"] == "2026.6.dev23"
    assert (
        migrated["sites"][0]["properties"]["land_cover"]["dectr"]["lai"]["lai_power"][
            "growth_gdd"
        ]
        == {"value": 0.001}
    )
    assert migrated["sites"][0]["initial_states"]["dectr"]["sdd_id"] == {"value": -450.0}
    assert "2026.6.dev23 computes modelled LAI from daily GDD/SDD increments" in err

    # Re-migrating an already-dev23 config is idempotent and does not repeat the advisory.
    remigrated = migrator.migrate(deepcopy(migrated), to_version="2026.6.dev23")
    assert remigrated == migrated
    assert "2026.6.dev23" not in capsys.readouterr().err

    # Observed LAI mode emits no dev23 advisory (including case/whitespace and wrapped forms).
    for obs_selector in ("observed", " OBSERVED ", {"value": " Observed "}, {"value": 0}, 0):
        observed_cfg = deepcopy(legacy_cfg)
        observed_cfg["model"]["physics"]["leaf_area_index"] = obs_selector
        migrated_obs = migrator.migrate(observed_cfg, to_version="2026.6.dev23")
        assert migrated_obs["schema_version"] == "2026.6.dev23"
        assert "2026.6.dev23" not in capsys.readouterr().err

    # File-level upgrade_yaml produces a valid current-schema SUEWSConfig.
    in_yml = tmp_path / "dev22_lai.yml"
    out_yml = tmp_path / "dev23_lai.yml"
    in_yml.write_text(yaml.safe_dump(legacy_cfg, sort_keys=False), encoding="utf-8")
    upgrade_yaml(in_yml, out_yml)
    loaded = SUEWSConfig.from_yaml(str(out_yml))
    assert loaded.schema_version == CURRENT_SCHEMA_VERSION


class TestDaylightControlRenameLogging:
    """A forward migration logs each rename once, in one direction (gh#2555).

    The 2026.5 handler runs the dev10 -> dev11 rename layer
    (``daylight_control`` -> ``control_daylight``) straight before the
    dev11 -> dev12 layer that reverts it. Applying the reverted edge
    renamed the field and renamed it back, so a migration from a
    2026.5-labelled file logged two contradictory rename lines.
    """

    _FIXTURE = REPO_ROOT / "test" / "fixtures" / "release_configs" / "2026.6.5.yml"

    @staticmethod
    def _stebbs_blocks(payload: dict) -> list[dict]:
        return [
            site["properties"]["stebbs"]
            for site in payload["sites"]
            if isinstance(site.get("properties", {}).get("stebbs"), dict)
        ]

    def test_schema_migrate_cli_does_not_log_daylight_control_round_trip(
        self, tmp_path: Path
    ):
        from supy.cmd.suews_cli import cli as suews_cli_root

        source = yaml.safe_load(self._FIXTURE.read_text(encoding="utf-8"))
        assert source["schema_version"] == "2026.5"
        source_values = [
            block["daylight_control"] for block in self._stebbs_blocks(source)
        ]
        assert source_values, "fixture has no stebbs.daylight_control"
        config = tmp_path / "config.yml"
        config.write_text(self._FIXTURE.read_text(encoding="utf-8"), encoding="utf-8")
        out_dir = tmp_path / "migrated"

        result = CliRunner().invoke(
            suews_cli_root, ["schema", "migrate", str(config), "-o", str(out_dir)]
        )

        assert result.exit_code == 0, result.output
        assert "control_daylight" not in result.stderr
        migrated = yaml.safe_load(
            (out_dir / "config.yml").read_text(encoding="utf-8")
        )
        assert [
            block["daylight_control"] for block in self._stebbs_blocks(migrated)
        ] == source_values
        assert all(
            "control_daylight" not in block for block in self._stebbs_blocks(migrated)
        )

    def test_convert_cli_does_not_log_daylight_control_round_trip(self, tmp_path: Path):
        """``suews convert`` reaches the same handler through ``upgrade_yaml``."""
        from supy.cmd.suews_cli import cli as suews_cli_root

        source = yaml.safe_load(self._FIXTURE.read_text(encoding="utf-8"))
        source_values = [
            block["daylight_control"] for block in self._stebbs_blocks(source)
        ]
        assert source_values, "fixture has no stebbs.daylight_control"
        out_path = tmp_path / "converted.yml"

        result = CliRunner().invoke(
            suews_cli_root,
            ["convert", "-i", str(self._FIXTURE), "-o", str(out_path)],
        )

        assert result.exit_code == 0, result.output
        assert "control_daylight" not in result.stderr
        converted = yaml.safe_load(out_path.read_text(encoding="utf-8"))
        assert [
            block["daylight_control"] for block in self._stebbs_blocks(converted)
        ] == source_values
        assert all(
            "control_daylight" not in block for block in self._stebbs_blocks(converted)
        )

    def test_dev9_spelling_is_renamed_once_to_daylight_control(
        self, capsys: pytest.CaptureFixture[str]
    ):
        cfg = yaml.safe_load(self._FIXTURE.read_text(encoding="utf-8"))
        for block in self._stebbs_blocks(cfg):
            block["control_daylight"] = block.pop("daylight_control")

        migrated = SchemaMigrator().migrate(cfg, from_version="2026.5")

        log_lines = [
            line
            for line in capsys.readouterr().err.splitlines()
            if "daylight" in line
        ]
        assert log_lines == [
            "[yaml-upgrade]   renamed 'control_daylight' -> 'daylight_control'"
        ] * len(self._stebbs_blocks(cfg))
        for block in self._stebbs_blocks(migrated):
            assert block["daylight_control"] == {"value": 1}
            assert "control_daylight" not in block

    def test_block_with_both_spellings_is_refused(self):
        """A document spelling one field two ways is refused by the migrator (gh#2690)."""
        from supy.util.converter.yaml_upgrade import YamlSpellingClashError

        cfg = yaml.safe_load(self._FIXTURE.read_text(encoding="utf-8"))
        for block in self._stebbs_blocks(cfg):
            block["daylight_control"] = {"value": 1}
            block["control_daylight"] = {"value": 0}

        with pytest.raises(YamlSpellingClashError) as excinfo:
            SchemaMigrator().migrate(cfg, from_version="2026.5")
        message = str(excinfo.value)
        assert "daylight_control" in message
        assert "control_daylight" in message


# --- The 2025.10 label (gh#2733) at the public entry points -----------------

RELEASE_CONFIGS = REPO_ROOT / "test" / "fixtures" / "release_configs"


def test_label_2025_10_converts_in_memory_to_current():
    """A 2025.10.15 file labelled ``"2025.10"`` converts through ``to_current_schema``."""
    data = yaml.safe_load(
        (RELEASE_CONFIGS / "2025.10.15.yml").read_text(encoding="utf-8")
    )
    data["schema_version"] = "2025.10"

    result = to_current_schema(data)

    assert result.source_label == "2025.10"
    assert result.document["schema_version"] == CURRENT_SCHEMA_VERSION


def test_unquoted_label_2025_10_is_refused_not_misread():
    """Unquoted YAML reads ``2025.10`` as 2025.1, which names no schema: refused."""
    data = yaml.safe_load("schema_version: 2025.10\nsites: []\n")
    assert data["schema_version"] == 2025.1

    with pytest.raises(YamlUpgradeError, match="no SUEWS release used that schema"):
        to_current_schema(data)


@pytest.mark.parametrize("release_tag", ["2025.10.15", "2025.11.20"])
def test_label_0_1_agrees_with_either_release_that_wrote_it(
    release_tag, tmp_path, capsys
):
    """``--from`` naming either release that wrote ``0.1`` raises no disagreement warning."""
    data = yaml.safe_load(
        (RELEASE_CONFIGS / f"{release_tag}.yml").read_text(encoding="utf-8")
    )
    data["schema_version"] = "0.1"
    labelled = tmp_path / "labelled.yml"
    labelled.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")

    upgrade_yaml(labelled, tmp_path / "out.yml", from_ver=release_tag)

    assert "disagrees with file signature" not in capsys.readouterr().err


@pytest.mark.parametrize(
    "metadata",
    [
        {"version": "2025.8.1"},
        {"config_version": "v1.0"},
        {"version": "2025.8.1", "config_version": "v1.0"},
    ],
)
def test_legacy_metadata_consumed_before_strict_reload(sample_yaml_path, tmp_path, metadata):
    document = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    document.pop("schema_version")
    document.update(metadata)
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    source.write_text(yaml.safe_dump(document), encoding="utf-8")
    upgrade_yaml(source, target)
    result = yaml.safe_load(target.read_text(encoding="utf-8"))
    assert metadata.keys().isdisjoint(result)
    assert SchemaMigrator().migrate(document) == result
    assert SUEWSConfig.from_dict(result).schema_version == CURRENT_SCHEMA_VERSION
    assert SUEWSConfig.from_yaml(str(target)).schema_version == CURRENT_SCHEMA_VERSION


def test_dev28_to_dev29_migration_preserves_complete_and_rejects_omitted_coordinate(
    sample_yaml_path, tmp_path
):
    """dev28 -> dev29 migration advances complete configs and rejects omitted coordinates."""
    complete = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    complete["schema_version"] = "2026.6.dev28"
    src_ok, dst_ok = tmp_path / "dev28_ok.yml", tmp_path / "dev29_ok.yml"
    src_ok.write_text(yaml.safe_dump(complete, sort_keys=False), encoding="utf-8")

    upgrade_yaml(src_ok, dst_ok)
    upgraded = yaml.safe_load(dst_ok.read_text(encoding="utf-8"))
    assert upgraded["schema_version"] == CURRENT_SCHEMA_VERSION
    before_props = complete["sites"][0]["properties"]
    after_props = upgraded["sites"][0]["properties"]
    for scalar in (
        "lat",
        "lng",
        "alt",
        "timezone",
        "surfacearea",
        "z",
        "z0m_in",
        "zdm_in",
        "pipecapacity",
        "runofftowater",
    ):
        assert after_props[scalar] == before_props[scalar]
    assert SUEWSConfig.from_yaml(str(dst_ok)).schema_version == CURRENT_SCHEMA_VERSION

    missing_lng = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    missing_lng["schema_version"] = "2026.6.dev28"
    missing_lng["sites"][0]["properties"].pop("lng")
    src_bad, dst_bad = tmp_path / "dev28_bad.yml", tmp_path / "dev29_bad.yml"
    src_bad.write_text(yaml.safe_dump(missing_lng, sort_keys=False), encoding="utf-8")

    with pytest.raises(ValueError, match=r"Required field 'lng' is missing"):
        upgrade_yaml(src_bad, dst_bad)
    assert not dst_bad.exists()


@pytest.mark.parametrize(
    "missing",
    [
        ("bsoil", "sfr"),
        ("paved", "emis"),
        ("bldgs", "alb"),
        ("water", "alb"),
        ("grass", "alb_max"),
        ("dectr", "porosity_min_deciduous"),
    ],
)
def test_dev34_upgrade_fills_in_no_value_of_a_land_cover(
    sample_yaml_path, tmp_path, missing
):
    """A complete file changes in its label only; one that used a default stops."""
    complete = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    land_cover = complete["sites"][0]["properties"]["land_cover"]
    land_cover["water"]["sfr"] = 0.01
    land_cover["paved"]["sfr"] = land_cover["paved"]["sfr"]["value"] - 0.01
    complete["schema_version"] = "2026.6.dev34"
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    source.write_text(yaml.safe_dump(complete, sort_keys=False), encoding="utf-8")
    upgrade_yaml(source, target)
    upgraded = yaml.safe_load(target.read_text(encoding="utf-8"))
    assert upgraded == {**complete, "schema_version": CURRENT_SCHEMA_VERSION}

    surface, field = missing
    del land_cover[surface][field]
    source.write_text(yaml.safe_dump(complete, sort_keys=False), encoding="utf-8")
    refused = tmp_path / "refused.yml"
    with pytest.raises(ValueError, match=rf"land_cover\.{surface}\.{field}"):
        upgrade_yaml(source, refused)
    assert not refused.exists()


@pytest.mark.parametrize(("version", "written"), [("dev22", 0.0), ("dev23", None)])
def test_only_a_file_older_than_the_leaf_thresholds_is_given_none(
    sample_yaml_path, tmp_path, version, written
):
    """They came with dev23: before, no file could say that it has no threshold."""
    old = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    old["schema_version"] = f"2026.6.{version}"
    lai = old["sites"][0]["properties"]["land_cover"]["grass"]["lai"]
    del lai["gdd_base"], lai["sdd_base"]
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    source.write_text(yaml.safe_dump(old, sort_keys=False), encoding="utf-8")
    if written is None:
        with pytest.raises(ValueError, match=r"land_cover\.grass\.lai\.gdd_base"):
            upgrade_yaml(source, target)
        return
    upgrade_yaml(source, target)
    upgraded = yaml.safe_load(target.read_text(encoding="utf-8"))
    lai = upgraded["sites"][0]["properties"]["land_cover"]["grass"]["lai"]
    assert lai["gdd_base"] == lai["sdd_base"] == written


@pytest.mark.parametrize("alias", ["rst", " T19 ", " rSt\t", "t19"])
@pytest.mark.parametrize("wrapped", [False, True])
def test_dev31_upgrade_rewrites_only_the_roughness_sublayer_value(
    sample_yaml_path, tmp_path, alias, wrapped
):
    """The saved file keeps the wrapper, reference and all unrelated content."""
    document = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    document["schema_version"] = "2026.6.dev30"
    ref = {"desc": "Original method name", "ID": alias.strip()}
    document["model"]["physics"]["roughness_sublayer"] = (
        {"value": alias, "ref": ref} if wrapped else alias
    )
    source, target = tmp_path / "old.yml", tmp_path / "new.yml"
    source.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")

    upgrade_yaml(source, target)

    expected = deepcopy(document)
    expected["schema_version"] = CURRENT_SCHEMA_VERSION
    expected["model"]["physics"]["roughness_sublayer"] = (
        {"value": "HF08", "ref": ref} if wrapped else "HF08"
    )
    assert yaml.safe_load(target.read_text(encoding="utf-8")) == expected
    assert to_current_schema(document).document == expected
    assert yaml.safe_load(source.read_text(encoding="utf-8")) == document


@pytest.mark.parametrize("value", [0, 1, 2, "HF08", "most", "variable"])
@pytest.mark.parametrize("wrapped", [False, True])
def test_dev31_preserves_other_roughness_sublayer_values(value, wrapped):
    """Other codes and names keep their option; dev33 then writes it by name."""
    entry = {"value": value, "ref": {"desc": "Site choice"}} if wrapped else value
    document = {
        "schema_version": "2026.6.dev30",
        "model": {"physics": {"roughness_sublayer": entry}},
    }
    expected = {**deepcopy(document), "schema_version": "2026.6.dev32"}
    assert SchemaMigrator().migrate(document, to_version="2026.6.dev32") == expected
    name = {0: "most", 1: "HF08", 2: "variable"}.get(value, value)
    expected["schema_version"] = CURRENT_SCHEMA_VERSION
    expected["model"]["physics"]["roughness_sublayer"] = (
        {**entry, "value": name} if wrapped else name
    )
    assert SchemaMigrator().migrate(document) == expected


def test_dev31_upgrade_from_legacy_version_metadata(sample_yaml_path):
    """The pre-release metadata route also crosses the name change."""
    document = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    del document["schema_version"]
    document["config_version"] = "v1.0"
    document["model"]["physics"]["roughness_sublayer"] = "rst"

    upgraded = SchemaMigrator().migrate(document)

    assert upgraded["model"]["physics"]["roughness_sublayer"] == "HF08"
    assert upgraded["schema_version"] == CURRENT_SCHEMA_VERSION
    assert "config_version" not in upgraded


def test_dev31_upgrade_from_released_yaml_preserves_dev30_target(tmp_path):
    """The released 2026.5 input forms still identify the old selector."""
    release = RELEASE_FIXTURE.with_name("2026.6.5.yml")
    document = yaml.safe_load(release.read_text(encoding="utf-8"))
    old = {"value": " t19 ", "ref": {"desc": "Original selection"}}
    document["model"]["physics"]["roughness_sublayer"] = deepcopy(old)
    source, target = tmp_path / "release.yml", tmp_path / "current.yml"
    source.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")

    with pytest.warns(UserWarning, match="2026.6.dev30"):
        historical = SchemaMigrator().migrate(document, to_version="2026.6.dev30")
    assert historical["model"]["physics"]["roughness_sublayer"] == old
    upgrade_yaml(source, target)
    upgraded = yaml.safe_load(target.read_text(encoding="utf-8"))
    assert upgraded == SchemaMigrator().migrate(historical)
    assert upgraded["model"]["physics"]["roughness_sublayer"] == {
        **old,
        "value": "HF08",
    }


def test_dev31_observed_soil_upgrade_renames_roughness_sublayer_once(tmp_path, capsys):
    """Intermediate validation must see HF08 before the real dev31 step."""
    fixtures = REPO_ROOT / "test" / "fixtures" / "soil_observation"
    legacy = fixtures / "legacy_method1.yml"
    document = yaml.safe_load(legacy.read_text(encoding="utf-8"))
    physics = document["model"]["physics"]
    del physics["roughness_sublayer"]
    physics["rslmethod"] = "RST"
    source, target = tmp_path / "legacy.yml", tmp_path / "upgraded.yml"
    source.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")

    upgrade_soil_observation(
        source,
        fixtures / "legacy_method1.txt",
        target,
        tmp_path / "forcing.txt",
        tmp_path / "manifest.json",
        layer_top=0,
        layer_depth=0.2,
    )

    physics = yaml.safe_load(target.read_text(encoding="utf-8"))["model"]["physics"]
    assert physics["roughness_sublayer"] == "HF08"
    assert "rslmethod" not in physics
    assert capsys.readouterr().err.count("HF08") == 1


@pytest.mark.parametrize("entry", ["rst", {"value": " T19 "}])
def test_current_upgrade_refuses_retired_roughness_sublayer_names(
    sample_yaml_path, tmp_path, entry
):
    """A current label must never opt into the legacy rewrite."""
    document = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    document["model"]["physics"]["roughness_sublayer"] = entry
    source, target = tmp_path / "current.yml", tmp_path / "copy.yml"
    source.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")

    with pytest.raises(ValueError, match="roughness_sublayer"):
        upgrade_yaml(source, target)
    assert not target.exists()
    with pytest.raises(ValueError, match="roughness_sublayer"):
        SchemaMigrator().migrate(document)


_SITE_AIR_TEMPERATURES = (
    "temperature_air_annual_mean",
    "temperature_air_month_mean_diffmax",
)


def _dev31_document(sample_yaml_path, **stebbs):
    """Return the sample as dev31 wrote it, with *stebbs* set in that block."""
    document = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    document["schema_version"] = "2026.6.dev31"
    properties = document["sites"][0]["properties"]
    for name in _SITE_AIR_TEMPERATURES:
        properties["stebbs"][name] = properties.pop(name)
    properties["stebbs"].update(stebbs)
    return document


@pytest.mark.parametrize(
    "storage_heat,entry",
    [
        *((method, 16.3) for method in ("ohm", "ehc", "dyohm")),
        ("dyohm", {"value": 16.3, "ref": {"desc": "CRU"}}),
        # OHM reads neither value, so a null one is still valid once moved.
        ("ohm", None),
        ("ohm", {"value": None}),
    ],
)
def test_dev32_moves_site_air_temperatures_as_written(
    sample_yaml_path, storage_heat, entry, capsys
):
    """Only the location changes, whatever the value and the selected scheme."""
    document = _dev31_document(
        sample_yaml_path, **{name: deepcopy(entry) for name in _SITE_AIR_TEMPERATURES}
    )
    document["model"]["physics"]["storage_heat"] = storage_heat
    expected = deepcopy(document)
    expected["schema_version"] = CURRENT_SCHEMA_VERSION
    properties = expected["sites"][0]["properties"]
    for name in _SITE_AIR_TEMPERATURES:
        properties[name] = properties["stebbs"].pop(name)

    assert SchemaMigrator().migrate(document) == expected
    log = capsys.readouterr().err
    for name in _SITE_AIR_TEMPERATURES:
        assert (
            f"'sites[0].properties.stebbs.{name}' -> 'sites[0].properties.{name}'"
            in log
        )


def test_dev32_moves_site_air_temperatures_at_every_site():
    """Sites without the block, or with a null one, are left alone."""
    moved = {"temperature_air_annual_mean": 5.0}
    document = {
        "schema_version": "2026.6.dev31",
        "sites": [
            {"properties": {"stebbs": None}},
            {"properties": {}},
            {"properties": {"stebbs": {**moved, "temperature_air_indoor_initial": 20}}},
        ],
    }
    assert SchemaMigrator().migrate(document) == {
        "schema_version": CURRENT_SCHEMA_VERSION,
        "sites": [
            {"properties": {"stebbs": None}},
            {"properties": {}},
            {"properties": {"stebbs": {"temperature_air_indoor_initial": 20}, **moved}},
        ],
    }


@pytest.mark.parametrize("name", _SITE_AIR_TEMPERATURES)
def test_dev32_refuses_two_different_site_air_temperatures(sample_yaml_path, name):
    """An equal value at both places is one value; two values need the author."""
    document = _dev31_document(sample_yaml_path, **{name: {"value": 9.0}})
    properties = document["sites"][0]["properties"]
    properties[name] = 9
    migrated = SchemaMigrator().migrate(document)["sites"][0]["properties"]
    assert migrated[name] == 9
    assert name not in migrated["stebbs"]

    ref = {"desc": "CRU"}
    properties["stebbs"][name] = {"value": 9.0, "ref": ref}
    migrated = SchemaMigrator().migrate(document)["sites"][0]["properties"]
    assert migrated[name] == {"value": 9.0, "ref": ref}

    properties[name] = 11.0
    with pytest.raises(YamlUpgradeError, match=rf"stebbs\.{name} .* different values"):
        SchemaMigrator().migrate(document)


def test_dev32_drops_only_an_equal_deep_soil_temperature(sample_yaml_path):
    """The saved copy of the annual mean goes; a different one is not guessed at."""
    document = _dev31_document(
        sample_yaml_path, temperature_air_annual_mean=16.3, deep_soil_temperature=16.3
    )
    properties = SchemaMigrator().migrate(document)["sites"][0]["properties"]
    assert properties["temperature_air_annual_mean"] == 16.3
    assert "deep_soil_temperature" not in properties["stebbs"]

    # As the dev31 loader read them: a numeric string, and the default mean.
    stebbs = document["sites"][0]["properties"]["stebbs"]
    stebbs["temperature_air_annual_mean"] = "16.3"
    SchemaMigrator().migrate(document)
    del stebbs["temperature_air_annual_mean"]
    stebbs["deep_soil_temperature"] = 10.0
    properties = SchemaMigrator().migrate(document)["sites"][0]["properties"]
    assert "temperature_air_annual_mean" not in properties

    stebbs["deep_soil_temperature"] = 5.0
    with pytest.raises(YamlUpgradeError, match="deep_soil_temperature is not an input"):
        SchemaMigrator().migrate(document)


def test_dev32_upgrade_from_released_yaml_preserves_dev31_target():
    """A released file crosses the move; the dev31 target keeps the old place."""
    release = RELEASE_FIXTURE.with_name("2026.6.5.yml")
    document = yaml.safe_load(release.read_text(encoding="utf-8"))
    stebbs = document["sites"][0]["properties"]["stebbs"]
    for name, value in zip(_SITE_AIR_TEMPERATURES, (16.3, 7.4), strict=True):
        assert name in stebbs
        stebbs[name] = {"value": value}

    with pytest.warns(UserWarning, match="2026.6.dev31"):
        historical = SchemaMigrator().migrate(document, to_version="2026.6.dev31")
    old = historical["sites"][0]["properties"]
    assert old["stebbs"]["temperature_air_annual_mean"] == {"value": 16.3}
    assert "temperature_air_annual_mean" not in old

    upgraded = SchemaMigrator().migrate(document)
    new = upgraded["sites"][0]["properties"]
    assert [new[name] for name in _SITE_AIR_TEMPERATURES] == [
        {"value": 16.3},
        {"value": 7.4},
    ]
    assert not set(_SITE_AIR_TEMPERATURES) & set(new["stebbs"])
    assert upgraded == SchemaMigrator().migrate(historical)


@pytest.mark.parametrize("name", _SITE_AIR_TEMPERATURES)
def test_current_label_refuses_a_site_air_temperature_under_stebbs(
    sample_yaml_path, tmp_path, name
):
    """A current label must never opt into the move."""
    document = _dev31_document(sample_yaml_path)
    document["schema_version"] = CURRENT_SCHEMA_VERSION
    source, target = tmp_path / "current.yml", tmp_path / "copy.yml"
    source.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")

    with pytest.raises(ValueError, match=rf"stebbs\.{name}"):
        upgrade_yaml(source, target)
    assert not target.exists()


def _null_wall_specular(properties):
    properties["vertical_layers"]["walls"][0]["wall_specular_frac"] = None


def _roof_key_on_wall(properties):
    wall = properties["vertical_layers"]["walls"][0]
    wall["roof_albedo_dir_mult_fact"] = {"value": 0.1}


def _fractional_irrigation_day(properties):
    properties["irrigation"]["ie_start"] = {"value": 20.5}


def _off_scale_population_profile(properties):
    heat = properties["anthropogenic_emissions"]["heat"]
    heat["popprof_24hr"]["working_day"]["1"] = 0.2


@pytest.mark.parametrize(
    ("fault", "expected", "refused"),
    [
        (_null_wall_specular, "wall_specular_frac: explicit null is disallowed", True),
        (_roof_key_on_wall, "walls[0]: dropped 'roof_albedo_dir_mult_fact'", False),
        (_fractional_irrigation_day, "irrigation.ie_start must be an integer day", True),
        (_off_scale_population_profile, "outside the kernel's [1.0, 2.0]", True),
    ],
)
def test_every_older_label_gets_the_earlier_checks(
    sample_yaml_path, fault, expected, refused
):
    """Each label's route to the current schema reports four known faults (gh#3055).

    The route of each label is run directly, because a release label such as
    ``2026.5`` is first matched by content, which the current sample does not fit.
    """
    document = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    fault(document["sites"][0]["properties"])

    skipped = []
    for label in SCHEMA_VERSIONS:
        document["schema_version"] = label
        with yaml_upgrade.capture_upgrade_log() as log:
            try:
                yaml_upgrade._HANDLERS[label, CURRENT_SCHEMA_VERSION](deepcopy(document))
                report, stopped = "\n".join(log), False
            except YamlUpgradeError as exc:
                report, stopped = str(exc), True
        if expected not in report or stopped is not refused:
            skipped.append(label)
    assert not skipped


def test_dev24_file_is_refused_like_its_neighbours(sample_yaml_path, tmp_path):
    """Loading and ``upgrade_yaml()`` refuse the same fault under each label (gh#3055)."""
    document = yaml.safe_load(sample_yaml_path.read_text(encoding="utf-8"))
    _null_wall_specular(document["sites"][0]["properties"])
    source = tmp_path / "source.yml"
    for label in ("2026.6.dev23", "2026.6.dev24", "2026.6.dev25"):
        document["schema_version"] = label
        source.write_text(yaml.safe_dump(document, sort_keys=False), encoding="utf-8")
        with pytest.raises(YamlUpgradeError, match="explicit null is disallowed"):
            to_current_schema(document)
        with pytest.raises(YamlUpgradeError, match="explicit null is disallowed"):
            upgrade_yaml(source, tmp_path / "upgraded.yml")


def test_converter_judges_nothing_from_an_area_that_is_not_given(capsys) -> None:
    """The missing fraction is for the validator to ask for, not one to assume."""
    # ARRANGE
    sample = files("supy") / "sample_data" / "sample_config.yml"
    cfg = yaml.safe_load(sample.read_text(encoding="utf-8"))
    cfg["schema_version"] = "2026.6.dev34"
    grass = cfg["sites"][0]["properties"]["land_cover"]["grass"]
    del grass["sfr"]
    capsys.readouterr()

    # ACT
    with pytest.raises(ValueError, match=r"grass\.sfr needs a number in every run"):
        SchemaMigrator().migrate(deepcopy(cfg), to_version=CURRENT_SCHEMA_VERSION)
    messages = capsys.readouterr().err

    # ASSERT
    assert "Surface fractions sum to" not in messages
    grass["soil_depth"] = {"value": 0.0}
    yaml_upgrade.validate_active_soil_depth_raw(cfg)
